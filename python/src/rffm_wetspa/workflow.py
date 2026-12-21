"""One-command calibration of a basin: reference, sensitivity, calibration and validation.

:func:`calibrate_basin` chains the steps of a first calibration (issue #20) so that a
private basin such as project1 can be calibrated on the machine that holds its data,
with one command and a report at the end:

1. **Inputs.** With a second set of station tables for the validation period (for
   project1 ``P_2.txt``, ``PET_2.txt`` and ``Q_2.txt``), the two sets are joined into one
   continuous series in ``<output>/inputs/``, so the validation years follow the
   calibration years without a cold start. The calibration period runs from the start of
   the first set (after ``warmup_days``) to its end, the validation period over the
   second set.
2. **Reference.** The configuration's own parameters, semi- and fully distributed.
3. **Sensitivity.** Morris screening of the calibrated parameters with the fast
   semi-distributed model over the calibration period
   (:mod:`rffm_wetspa.calibration.sensitivity`).
4. **Calibration.** The semi-distributed model over the a-priori ranges, then optionally
   the distributed model within narrowed ranges (``distributed_budget``).
5. **Validation.** The calibrated parameters, semi- and fully distributed, over both
   periods.

Everything is written to ``<output>``: ``report.md`` (the tables to read),
``report.json``, ``sensitivity.json``, ``calibration.json``, ``wetspa.json`` (the working
configuration), ``calibrated.json`` (it with the calibrated parameters) and ``runs/``.
"""

from __future__ import annotations

import json
import math
import time
from collections.abc import Callable, Sequence
from dataclasses import dataclass
from datetime import datetime, timedelta
from pathlib import Path

from rffm_wetspa import calibration as cal
from rffm_wetspa import metrics
from rffm_wetspa.calibration.calibrate import Period, _window
from rffm_wetspa.calibration.sensitivity import MEASURE_LABELS, morris
from rffm_wetspa.config import WetSpaConfig
from rffm_wetspa.runner import find_executable, run

#: Measures reported per period, in report order (AM, NSE, NSH, NSL, KGE, PBIAS).
REPORT_MEASURES = ("am", "nse", "nse_high", "log_nse", "kge", "pbias")
TABLE_KEYS = ("precip_file", "pet_file", "temp_file", "obs_discharge_file")


@dataclass
class Table:
    header: str
    rows: list[str]
    times: list[datetime]


def read_table(path: Path) -> Table:
    """A station table: one header line, then ``year month day hour v1 ... vN`` rows."""
    lines = [ln for ln in Path(path).read_text().splitlines() if ln.strip()]
    if len(lines) < 2:
        raise ValueError(f"{path}: no data rows")
    times = []
    for i, ln in enumerate(lines[1:], start=2):
        f = ln.split()
        try:
            y, m, d, h = (int(float(v)) for v in f[:4])
            times.append(datetime(y, m, d) + timedelta(hours=h))
        except (ValueError, IndexError) as exc:
            raise ValueError(f"{path}, line {i}: expected year month day hour values") from exc
    return Table(lines[0], lines[1:], times)


def _columns(t: Table) -> int:
    return len(t.rows[0].split())


def join_tables(first: Path, second: Path, out: Path, steps: int, dt_hours: int) -> Path:
    """Write the first `steps` rows of `first` followed by `second` to `out`.

    The second table must start one time step after the last row kept from the first and
    have the same number of columns (stations).
    """
    a, b = read_table(first), read_table(second)
    if len(a.rows) < steps:
        raise ValueError(f"{first}: {len(a.rows)} rows, the precipitation table has {steps}")
    if _columns(a) != _columns(b):
        raise ValueError(f"{second} has {_columns(b) - 4} stations, {first} has {_columns(a) - 4}")
    expected = a.times[steps - 1] + timedelta(hours=dt_hours)
    if b.times[0] != expected:
        raise ValueError(
            f"{second} starts at {b.times[0]:%Y-%m-%d %H:%M}, expected {expected:%Y-%m-%d %H:%M}"
            f" (one step after {first}); the two periods must be continuous"
        )
    out.parent.mkdir(parents=True, exist_ok=True)
    out.write_text("\n".join([a.header, *a.rows[:steps], *b.rows]) + "\n")
    return out


def find_validation_table(path: Path, suffix: str) -> Path | None:
    """``P.txt`` → ``P_2.txt`` for suffix ``_2`` (case-insensitive), or None."""
    want = (path.stem + suffix + path.suffix).lower()
    for p in path.parent.iterdir():
        if p.name.lower() == want:
            return p
    return None


def prepare_inputs(
    cfg: WetSpaConfig, validation_suffix: str | None, folder: Path, warmup_days: float
) -> tuple[WetSpaConfig, Period, Period | None]:
    """The working configuration and the calibration and validation periods."""
    precip = read_table(cfg.precip_file)
    steps = len(precip.rows)
    start = precip.times[0] + timedelta(days=warmup_days)
    if start > precip.times[-1]:
        raise ValueError("the warm-up is longer than the calibration tables")
    calibration = (start, precip.times[-1])
    if not validation_suffix:
        return cfg, calibration, None
    update = {}
    for key in TABLE_KEYS:
        path = getattr(cfg, key)
        if path is None:
            continue
        second = find_validation_table(Path(path), validation_suffix)
        if second is None:
            raise FileNotFoundError(
                f"no validation table for {path} (looked for {path.stem}{validation_suffix}"
                f"{path.suffix})"
            )
        update[key] = join_tables(Path(path), second, folder / Path(path).name, steps, cfg.dt_hours)
    joined_by_source = {Path(getattr(cfg, k)): v for k, v in update.items()}
    gauges = []
    for g in cfg.gauges:  # observed discharge at inner gauges: joined too, or left out
        obs = None
        if g.obs_file is not None:
            src = Path(g.obs_file)
            obs = joined_by_source.get(src)
            second = None if obs else find_validation_table(src, validation_suffix)
            if obs is None and second is not None:
                obs = join_tables(src, second, folder / f"{g.name}-{src.name}", steps, cfg.dt_hours)
                joined_by_source[src] = obs
        gauges.append(g.model_copy(update={"obs_file": obs}))
    update["gauges"] = gauges
    joined = read_table(update["precip_file"])
    validation = (joined.times[steps], joined.times[-1])
    return cfg.model_copy(update=update), calibration, validation


def _scores(times: Sequence[datetime], sim, obs, period: Period | None) -> dict | None:
    if period is None:
        return None
    try:
        s, o = _window(times, period, sim, obs)
        full = metrics.summary(s, o)
    except ValueError as exc:
        return {"error": str(exc)}
    return {k: full[k] for k in REPORT_MEASURES}


def _evaluate_run(
    name: str, cfg: WetSpaConfig, out: Path, calibration: Period, validation: Period | None, exe
) -> dict:
    res = run(cfg.model_copy(update={"output_dir": out, "maps": []}), executable=exe)
    ts = res.discharge
    sim, obs = ts["q_m3s"], ts["q_obs_m3s"]
    return {
        "name": name,
        "model": cfg.model,
        "output_dir": str(out),
        "seconds": round(res.runtime_seconds, 1),
        "calibration": _scores(ts.times, sim, obs, calibration),
        "validation": _scores(ts.times, sim, obs, validation),
    }


def _fmt(v: object) -> str:
    if isinstance(v, (int, float)) and math.isfinite(v):
        return f"{v:.3f}"
    return "–"


def _fit_table(runs: list[dict], validation: bool) -> str:
    periods = [("calibration", "Cal")] + ([("validation", "Val")] if validation else [])
    head = ["Run", "Model"] + [
        f"{label} {MEASURE_LABELS[m]}" for _, label in periods for m in REPORT_MEASURES
    ]
    lines = ["| " + " | ".join(head) + " |", "|" + "---|" * len(head)]
    for r in runs:
        cells = [r["name"], r["model"]]
        for key, _ in periods:
            sc = r[key] or {}
            cells += [_fmt(sc.get(m)) for m in REPORT_MEASURES]
        lines.append("| " + " | ".join(cells) + " |")
    return "\n".join(lines)


def _period_text(p: Period | None) -> str:
    return "–" if p is None else f"{p[0]:%Y-%m-%d} – {p[1]:%Y-%m-%d}"


def report_markdown(report: dict) -> str:
    cal_p, val_p = report["periods"]["calibration"], report["periods"]["validation"]
    lines = [
        f"# Calibration of {report['title']}",
        "",
        f"Generated {report['generated']} by `rffm-wetspa calibrate-basin` in "
        f"{report['seconds'] / 60:.1f} min.",
        "",
        f"* Calibration period: {cal_p} (after {report['warmup_days']:g} warm-up days)",
        f"* Validation period: {val_p}",
        f"* Calibrated parameters: {', '.join(f'`{n}`' for n in report['parameters'])}",
        f"* Method: {report['method']}, objective {report['objective']}, "
        f"{report['budget']} runs (semi-distributed)"
        + (
            f", then {report['distributed_budget']} runs distributed"
            if report["distributed_budget"]
            else ""
        ),
        "",
        "AM is the aggregated measure, NSH the Nash-Sutcliffe efficiency of high flows and "
        "NSL that of log flows (low flows); see `metrics.py`.",
        "",
        "## Goodness of fit",
        "",
        report["fit_table"],
        "",
        "## Calibrated parameters",
        "",
        "| Parameter | Lower | Upper | Reference | Calibrated |",
        "|---|---|---|---|---|",
    ]
    for p in report["parameter_table"]:
        lines.append(
            f"| `{p['name']}` | {p['lower']:.4g} | {p['upper']:.4g} | "
            f"{p['reference']:.4g} | {p['calibrated']:.4g} |"
        )
    sens = report.get("sensitivity")
    if sens:
        lines += [
            "",
            "## Sensitivity (Morris)",
            "",
            f"{sens['trajectories']} trajectories × ({len(report['parameters'])} + 1) = "
            f"{sens['runs']} semi-distributed runs ({sens['failed_runs']} failed), "
            f"{sens['levels']} levels; ranked by μ* of "
            f"{MEASURE_LABELS[sens['rank_by']]}. μ* is the mean absolute change of the "
            "measure over the whole parameter range, σ shows interactions and "
            "non-linearity.",
            "",
            report["sensitivity_table"],
        ]
    css = report.get("composite_sensitivity")
    if css:
        lines += [
            "",
            "## Local sensitivity at the optimum",
            "",
            "Composite scaled sensitivities and 95 % confidence intervals from the "
            "Jacobian at the calibrated values (least-squares objectives only).",
            "",
            "| Rank | Parameter | Value | 95 % interval | CSS |",
            "|---|---|---|---|---|",
        ]
        for p in sorted(css, key=lambda p: p["rank"]):
            lines.append(
                f"| {p['rank']} | `{p['name']}` | {p['value']:.4g} | "
                f"{p['ci_lower']:.4g} – {p['ci_upper']:.4g} | {p['sensitivity']:.3g} |"
            )
    return "\n".join(lines) + "\n"


def calibrate_basin(
    config_path: Path,
    output: Path,
    validation_suffix: str | None = None,
    warmup_days: float = 365.0,
    calibration: Period | None = None,
    validation: Period | None = None,
    params: Sequence[str] | None = None,
    ranges: dict[str, tuple[float, float]] | None = None,
    method: str = "dds",
    objective: str = "nse",
    budget: int = 300,
    distributed_budget: int = 0,
    trajectories: int = 10,
    levels: int = 4,
    rank_by: str = "am",
    distributed: bool = True,
    workers: int = 1,
    seed: int | None = 1,
    executable: Path | None = None,
    log: Callable[[str], None] = print,
) -> dict:
    """Run the whole workflow and write the report; returns ``report.json``'s content."""
    started = time.monotonic()
    exe = Path(executable or find_executable()).resolve()
    output = Path(output).resolve()
    output.mkdir(parents=True, exist_ok=True)
    base = WetSpaConfig.load(config_path)
    cfg, cal_p, val_p = prepare_inputs(base, validation_suffix, output / "inputs", warmup_days)
    cal_p, val_p = calibration or cal_p, validation or val_p
    if cfg.obs_discharge_file is None:
        raise ValueError("calibration needs obs_discharge_file in the configuration")
    cfg = cfg.model_copy(update={"maps": [], "quiet": True, "output_dir": output / "runs"})
    cfg.save(output / "wetspa.json")
    log(f"calibration {_period_text(cal_p)}, validation {_period_text(val_p)}")

    models = ["semi", "distributed"] if distributed else ["semi"]
    runs = []
    for model in models:
        log(f"reference run ({model}) ...")
        runs.append(
            _evaluate_run(
                "reference",
                cfg.model_copy(update={"model": model}),
                output / "runs" / f"reference-{model}",
                cal_p,
                val_p,
                exe,
            )
        )

    names = list(params or cal.DEFAULT_PARAMETERS)
    specs = cal.parameter_specs(names, ranges or {}, cfg.parameters, cfg.dt_hours)
    semi = cfg.model_copy(update={"model": "semi"})

    log(f"sensitivity: {trajectories * (len(specs) + 1)} semi-distributed runs ...")
    sim = cal.WetSpaSimulator(semi, executable=exe, workdir=output / "runs" / "sensitivity")
    sens = morris(sim, specs, trajectories, levels, cal_p, seed, workers, rank_by)
    (output / "sensitivity.json").write_text(json.dumps(sens.to_dict(), indent=2) + "\n")
    log("sensitivity ranking: " + ", ".join(sens.ranking()))

    log(f"calibration: {method}, {budget} semi-distributed runs ...")
    obj = cal.Objective(objective)
    kwargs = dict(
        objective=obj,
        calibration=cal_p,
        validation=val_p,
        seed=seed,
        workers=workers,
        auto_lambda=objective.startswith("boxcox"),
    )
    sim = cal.WetSpaSimulator(semi, executable=exe, workdir=output / "runs" / "calibration")
    result = cal.calibrate(sim, specs, method, budget=budget, **kwargs)  # type: ignore[arg-type]
    stages = [result.to_dict()]
    if distributed and distributed_budget > 0:
        log(f"calibration: {method}, {distributed_budget} distributed runs ...")
        narrowed = cal.narrow_ranges(specs, result.parameters)
        dist = cfg.model_copy(update={"model": "distributed"})
        sim = cal.WetSpaSimulator(dist, executable=exe, workdir=output / "runs" / "calibration")
        result = cal.calibrate(sim, narrowed, method, budget=distributed_budget, **kwargs)  # type: ignore[arg-type]
        stages.append(result.to_dict())
    (output / "calibration.json").write_text(
        json.dumps({"stages": stages}, indent=2, default=str) + "\n"
    )
    calibrated = cal.calibrated_config(cfg, result)
    calibrated.save(output / "calibrated.json")

    for model in models:
        log(f"validation run ({model}) ...")
        runs.append(
            _evaluate_run(
                "calibrated",
                calibrated.model_copy(update={"model": model}),
                output / "runs" / f"calibrated-{model}",
                cal_p,
                val_p,
                exe,
            )
        )

    report = {
        "title": cfg.title,
        "generated": datetime.now().strftime("%Y-%m-%d %H:%M"),
        "config": str(Path(config_path).resolve()),
        "executable": str(exe),
        "warmup_days": warmup_days,
        "periods": {"calibration": _period_text(cal_p), "validation": _period_text(val_p)},
        "parameters": names,
        "method": method,
        "objective": objective,
        "budget": budget,
        "distributed_budget": distributed_budget if distributed else 0,
        "parameter_table": [
            {
                "name": s.name,
                "lower": s.lower,
                "upper": s.upper,
                "reference": getattr(cfg.parameters, s.name),
                "calibrated": result.parameters[s.name],
            }
            for s in specs
        ],
        "runs": runs,
        "fit_table": _fit_table(runs, val_p is not None),
        "sensitivity": sens.to_dict(),
        "sensitivity_table": sens.markdown(),
        "composite_sensitivity": (
            [p.__dict__ for p in result.analysis.parameters] if result.analysis else None
        ),
        "seconds": round(time.monotonic() - started, 1),
    }
    (output / "report.json").write_text(json.dumps(report, indent=2, default=str) + "\n")
    (output / "report.md").write_text(report_markdown(report))
    log(f"wrote {output / 'report.md'}")
    return report
