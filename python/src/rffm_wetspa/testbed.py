"""Testbeds: several basins run with fixed parameter sets and scored per period (issue #10).

A testbed folder in the repository (``testbeds/dmip2``) holds ``testbed.json``: the
periods, the parameter sets with their source, and per basin the set to use and the
published scores to compare with. ``baseline.json`` next to it holds the scores of the
last accepted run. The basins themselves (grids and forcing, ``<data>/<basin>/run/`` as
``rffm-maps package`` writes them) are too large for the repository and are kept elsewhere.

``run_testbed`` runs every basin with the chosen model variants and scores the outlet and
all interior gauges in each period. ``compare`` finds changes against the baseline, and
``targets`` puts the outlet scores next to the published ones.
"""

from __future__ import annotations

import json
from collections.abc import Callable, Sequence
from concurrent.futures import ThreadPoolExecutor
from datetime import datetime, timedelta
from pathlib import Path
from typing import Any

from rffm_wetspa import metrics
from rffm_wetspa.config import WetSpaConfig
from rffm_wetspa.results import TimeSeries
from rffm_wetspa.runner import run

VARIANTS = ("semi", "distributed")
SCORES = ("am", "nse", "nse_high", "log_nse", "kge", "rmod", "pbias")
#: A gauge is scored in a period when at least this share of its steps has an observation.
MIN_COVERAGE = 0.5
CATEGORIES = [name for _, name in metrics.AM_CATEGORIES] + ["very poor"]  # best first


def load(folder: str | Path) -> dict[str, Any]:
    """``testbed.json`` of a testbed folder, checked."""
    path = Path(folder) / "testbed.json"
    bed = json.loads(path.read_text(encoding="utf-8"))
    for name, basin in bed["basins"].items():
        if basin["parameters"] not in bed["parameter_sets"]:
            raise ValueError(f"{path}: {name}: unknown parameter set {basin['parameters']!r}")
    for name in bed["periods"]:
        _period(bed, name)
    return bed


def _period(bed: dict[str, Any], name: str) -> tuple[datetime, datetime]:
    """First instant and end (exclusive) of a period given as two inclusive dates."""
    first, last = (datetime.fromisoformat(d) for d in bed["periods"][name])
    if last < first:
        raise ValueError(f"period {name} ends before it starts")
    return first, last + timedelta(days=1)


def score(series: TimeSeries, first: datetime, end: datetime) -> dict[str, Any] | None:
    """Scores over [first, end), or None with too few observations."""
    keep = [i for i, t in enumerate(series.times) if first <= t < end]
    sim = [series["q_m3s"][i] for i in keep]
    obs = [series["q_obs_m3s"][i] for i in keep]
    valid = sum(o is not None and o >= 0 for o in obs)  # NaN compares false
    if not keep or valid < max(2, MIN_COVERAGE * len(keep)):
        return None
    s = metrics.summary(sim, obs)
    return {**{k: s[k] for k in SCORES}, "am_category": s["am_category"], "observed": valid}


def run_basin(
    bed: dict[str, Any], name: str, variant: str, data: Path, output: Path
) -> dict[str, Any]:
    """Run one basin and score all its gauges: ``{gauge: {period: scores or None}}``."""
    basin = bed["basins"][name]
    path = data / name / "run" / "wetspa.json"
    if not path.is_file():
        raise FileNotFoundError(f"no {path}: the packaged basin (rffm-maps package)")
    cfg = WetSpaConfig.load(path)
    values = bed["parameter_sets"][basin["parameters"]]["values"]
    cfg = cfg.model_copy(
        update={
            "model": variant,
            "output_dir": output / f"{name}-{variant}",
            "parameters": type(cfg.parameters)(**{**cfg.parameters.model_dump(), **values}),
        }
    )
    result = run(cfg)
    periods = {p: _period(bed, p) for p in bed["periods"]}
    return {
        gauge: {p: score(series, *span) for p, span in periods.items()}
        for gauge, series in result.gauges.items()
        if "q_obs_m3s" in series.columns
    }


def run_testbed(
    bed: dict[str, Any],
    data: str | Path,
    output: str | Path,
    basins: Sequence[str] | None = None,
    variants: Sequence[str] = ("semi",),
    workers: int = 1,
    log: Callable[[str], None] = lambda _: None,
) -> dict[str, Any]:
    """Results as ``{variant: {basin: {gauge: {period: scores}}}}``."""
    names = list(basins or bed["basins"])
    if unknown := set(names) - set(bed["basins"]):
        raise ValueError(f"unknown basins: {', '.join(sorted(unknown))}")
    jobs = [(v, n) for v in variants for n in names]

    def one(job: tuple[str, str]) -> dict[str, Any]:
        scores = run_basin(bed, job[1], job[0], Path(data), Path(output))
        log(f"{job[1]} ({job[0]}) done")
        return scores

    with ThreadPoolExecutor(max_workers=max(1, workers)) as pool:
        done = list(pool.map(one, jobs))
    out: dict[str, Any] = {v: {} for v in variants}
    for (variant, name), scores in zip(jobs, done, strict=True):
        out[variant][name] = scores
    return out


def compare(results: dict[str, Any], baseline: dict[str, Any], tolerance: float) -> list[str]:
    """Differences of the basins that ran from the baseline (relative, absolute below 1)."""
    diffs = []
    for variant, basins in results.items():
        for name, gauges in basins.items():
            base = baseline.get(variant, {}).get(name)
            if base is None:
                diffs.append(f"{variant}.{name}: not in the baseline")
                continue
            for gauge in sorted(set(gauges) | set(base)):
                new_g, old_g = gauges.get(gauge, {}), base.get(gauge, {})
                for period in sorted(set(new_g) | set(old_g)):
                    where = f"{variant}.{name}.{gauge}.{period}"
                    new, old = new_g.get(period), old_g.get(period)
                    if new is None or old is None:
                        if new is not old:
                            diffs.append(f"{where}: scored only in {'baseline' if old else 'new'}")
                        continue
                    for key in sorted(set(new) | set(old)):
                        a, b = new.get(key), old.get(key)
                        if isinstance(a, int | float) and isinstance(b, int | float):
                            if abs(a - b) > tolerance * max(1.0, abs(b)):
                                diffs.append(f"{where}.{key}: {a:.6g} vs baseline {b:.6g}")
                        elif a != b:
                            diffs.append(f"{where}.{key}: {a!r} vs baseline {b!r}")
    return diffs


def targets(bed: dict[str, Any], results: dict[str, Any]) -> list[dict[str, Any]]:
    """Outlet AM next to the published AM; ``met``: same category or better."""
    rows = []
    for variant, basins in results.items():
        for name, gauges in basins.items():
            for period, published in bed["basins"][name].get("published_am", {}).items():
                got = gauges.get(name, {}).get(period)
                if got is None:
                    continue
                want = metrics.am_category(published)
                rows.append(
                    {
                        "model": variant,
                        "basin": name,
                        "period": period,
                        "published_am": published,
                        "published_category": want,
                        "am": got["am"],
                        "am_category": got["am_category"],
                        "met": CATEGORIES.index(got["am_category"]) <= CATEGORIES.index(want),
                    }
                )
    return rows


def report_markdown(bed: dict[str, Any], results: dict[str, Any], diffs: list[str] | None) -> str:
    lines = [f"# {bed['title']}", ""]
    if diffs is not None:
        lines += [f"**{len(diffs)} differences from the baseline**" if diffs else "Same as the "
                  "baseline.", ""]  # fmt: skip
        lines += [f"* {d}" for d in diffs[:50]] + ([""] if diffs else [])
    rows = targets(bed, results)
    if rows:
        lines += ["## Published scores", "", "| Model | Basin | Period | Published AM | AM | Met |",
                  "|---|---|---|---|---|---|"]  # fmt: skip
        lines += [
            f"| {r['model']} | {r['basin']} | {r['period']} | {r['published_am']:.3f} "
            f"({r['published_category']}) | {r['am']:.3f} ({r['am_category']}) "
            f"| {'yes' if r['met'] else 'no'} |"
            for r in rows
        ]
        lines.append("")
    lines += ["## Scores", "", "| Model | Basin | Gauge | Period | AM | Category | NSE | NSH | NSL "
              "| PBIAS % |", "|---|---|---|---|---|---|---|---|---|---|"]  # fmt: skip
    for variant, basins in results.items():
        for name, gauges in basins.items():
            for gauge, periods in gauges.items():
                for period, s in periods.items():
                    head = f"| {variant} | {name} | {gauge} | {period} | "
                    if s is None:
                        lines.append(head + "– | too few observations | – | – | – | – |")
                        continue
                    lines.append(
                        head + f"{s['am']:.3f} | {s['am_category']} | {s['nse']:.3f} "
                        f"| {s['nse_high']:.3f} | {s['log_nse']:.3f} | {s['pbias']:+.1f} |"
                    )
    return "\n".join(lines) + "\n"
