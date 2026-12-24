"""Reference runs of a test basin, and their comparison with a baseline (issue #19).

A basin folder (WetSpa docs: parameterization.md) has ``run/wetspa.json`` (written by
``rffm-maps package``) and ``scenarios/<name>.json`` extending it. One command runs the
base configuration and any scenarios, and writes ``reference.json`` next to each run's
outputs with:

* the configuration as run, the model version and the executable's SHA-256;
* every input file (grids, station tables) with its size and SHA-256;
* the evaluation after a warm-up: scores at the outlet and at each gauge with
  observations, mean annual water balance, and discharge statistics.

``compare`` checks a reference against a baseline: the numbers of the evaluation, water
balance and discharge must agree within a relative tolerance. Used as the regression
baseline for model changes and as the starting point for calibration.
"""

from __future__ import annotations

import hashlib
import json
import math
import platform
import subprocess
from dataclasses import dataclass
from datetime import UTC, datetime, timedelta
from pathlib import Path
from typing import Any

from rffm_wetspa import __version__, metrics
from rffm_wetspa.config import GRID_KEYS, WetSpaConfig
from rffm_wetspa.gridded import header_path
from rffm_wetspa.results import TimeSeries
from rffm_wetspa.runner import RunResult, find_executable, run

SCHEMA = 1
BALANCE_FLUXES = (
    "rain_mm",
    "interception_mm",
    "infiltration_mm",
    "et_mm",
    "percolation_mm",
    "surface_runoff_mm",
    "interflow_mm",
    "groundwater_flow_mm",
    "total_runoff_mm",
)
COMPARED = ("evaluation", "balance", "discharge")


@dataclass
class ReferenceRun:
    name: str  # "base" or the scenario name
    config_file: Path
    result: RunResult
    record: dict[str, Any]
    path: Path  # reference.json


def configurations(basin: Path, scenarios: list[str] | None, all_scenarios: bool) -> list:
    """(name, config file) to run: the base run, then the scenarios asked for."""
    basin = Path(basin)
    if basin.is_file():  # a single configuration, e.g. one imported from a legacy project
        if scenarios or all_scenarios:
            raise ValueError("scenarios need a basin folder, not a configuration file")
        return [("base", basin)]
    base = basin / "run" / "wetspa.json"
    if not base.is_file():
        raise FileNotFoundError(f"no {base}: package the basin first (rffm-maps package)")
    out = [("base", base)]
    folder = basin / "scenarios"
    names = list(scenarios or [])
    if all_scenarios:
        names += sorted(p.stem for p in folder.glob("*.json") if p.stem not in names)
    for name in names:
        path = folder / f"{name}.json"
        if not path.is_file():
            raise FileNotFoundError(f"no scenario {path}")
        out.append((name, path))
    return out


def run_reference(
    basin: str | Path,
    scenarios: list[str] | None = None,
    all_scenarios: bool = False,
    warmup_days: float = 0.0,
    executable: Path | None = None,
) -> list[ReferenceRun]:
    """Run the basin's configurations and write ``reference.json`` for each."""
    basin = Path(basin).resolve()
    exe = Path(executable or find_executable()).resolve()
    root = basin if basin.is_dir() else basin.parent
    runs = []
    for name, path in configurations(basin, scenarios, all_scenarios):
        cfg = WetSpaConfig.load(path)
        result = run(cfg, executable=exe)
        record = build_record(name, path, cfg, result, exe, root, warmup_days)
        out = result.output_dir / "reference.json"
        out.write_text(json.dumps(_clean(record), indent=2) + "\n")
        runs.append(ReferenceRun(name, path, result, record, out))
    return runs


def build_record(
    name: str,
    config_file: Path,
    cfg: WetSpaConfig,
    result: RunResult,
    executable: Path,
    root: Path,
    warmup_days: float,
) -> dict[str, Any]:
    discharge = result.discharge
    start = discharge.times[0] + timedelta(days=warmup_days) if discharge.times else None
    return {
        "schema": SCHEMA,
        "basin": root.name,
        "scenario": name,
        "config_file": _rel(config_file, root),
        "created": datetime.now(UTC).strftime("%Y-%m-%dT%H:%M:%SZ"),
        "model": {
            "core": result.summary.get("version") or result.summary.get("model_version"),
            "rffm_wetspa": __version__,
            "executable": str(executable),
            "executable_sha256": _sha256(executable),
            "git": _git_describe(Path(__file__).parent),
            "platform": platform.platform(),
        },
        "config": cfg.model_dump(mode="json", exclude_none=True),
        "inputs": _inputs(cfg, root),
        "run": result.summary,
        "runtime_s": round(result.runtime_seconds, 2),
        "evaluation": evaluate(result, start, warmup_days),
        "balance": water_balance(result.balance, start),
        "discharge": discharge_stats(discharge, start),
    }


def _window(ts: TimeSeries, start: datetime | None, end: datetime | None = None) -> list[int]:
    return [
        i
        for i, t in enumerate(ts.times)
        if (start is None or t >= start) and (end is None or t <= end)
    ]


def _scores(sim: list[float], obs: list[float]) -> dict[str, Any]:
    try:
        return metrics.summary(sim, obs)
    except ValueError as exc:
        return {"error": str(exc)}


def evaluate(
    result: RunResult, start: datetime | None, warmup_days: float, end: datetime | None = None
) -> dict[str, Any]:
    q = result.discharge
    keep = _window(q, start, end)
    out: dict[str, Any] = {
        "warmup_days": warmup_days,
        "period": [str(q.times[keep[0]]), str(q.times[keep[-1]])] if keep else None,
        "steps": len(keep),
        "outlet": None,
        "gauges": {},
    }
    if "q_obs_m3s" in q.columns:
        out["outlet"] = _scores([q["q_m3s"][i] for i in keep], [q["q_obs_m3s"][i] for i in keep])
    for gname, g in result.gauges.items():
        if "q_obs_m3s" in g.columns:
            idx = _window(g, start, end)
            out["gauges"][gname] = _scores(
                [g["q_m3s"][i] for i in idx], [g["q_obs_m3s"][i] for i in idx]
            )
    return out


def water_balance(balance: TimeSeries, start: datetime | None) -> dict[str, float]:
    """Mean annual totals (mm/yr) of the catchment fluxes over the evaluation period."""
    keep = _window(balance, start)
    if len(keep) < 2:
        return {}
    step = balance.times[1] - balance.times[0]
    years = len(keep) * step.total_seconds() / (365.25 * 86400)
    out = {
        f"{c.removesuffix('_mm')}_mm_per_year": sum(balance[c][i] for i in keep) / years
        for c in BALANCE_FLUXES
        if c in balance.columns
    }
    gw = balance.columns.get("groundwater_storage_mm")
    if gw:
        out["groundwater_storage_change_mm"] = gw[keep[-1]] - gw[keep[0]]
    return out


def discharge_stats(q: TimeSeries, start: datetime | None) -> dict[str, Any]:
    keep = _window(q, start)
    flows = [q["q_m3s"][i] for i in keep]
    if not flows:
        return {}
    peak = max(range(len(flows)), key=flows.__getitem__)
    out = {
        "mean_m3s": sum(flows) / len(flows),
        "max_m3s": flows[peak],
        "time_of_max": str(q.times[keep[peak]]),
        "min_m3s": min(flows),
    }
    for c in ("qs_m3s", "qi_m3s", "qg_m3s"):
        if c in q.columns:
            out[f"mean_{c}"] = sum(q[c][i] for i in keep) / len(keep)
    return out


def baseline(record: dict[str, Any]) -> dict[str, Any]:
    """The part of a reference kept as a regression baseline (no paths, no timings)."""
    keep = ("schema", "basin", "scenario", *COMPARED)
    out = {k: record[k] for k in keep if k in record}
    out["model"] = {"core": record.get("model", {}).get("core")}
    return _clean(out)


def compare(new: dict[str, Any], baseline: dict[str, Any], tolerance: float = 1e-6) -> list[str]:
    """Differences between two references: numbers off by more than ``tolerance``
    (relative, or absolute below 1), and values or keys present in only one of them."""
    diffs: list[str] = []
    for section in COMPARED:
        diffs += compare_values(new.get(section), baseline.get(section), section, tolerance)
    return diffs


def compare_values(new: Any, baseline: Any, where: str, tolerance: float = 1e-6) -> list[str]:
    """Differences between two nested values; ``where`` names them in the messages."""
    diffs: list[str] = []

    def walk(a: Any, b: Any, where: str) -> None:
        if isinstance(a, dict) and isinstance(b, dict):
            for key in sorted(set(a) | set(b)):
                if key not in a or key not in b:
                    diffs.append(f"{where}.{key}: only in {'baseline' if key in b else 'new'}")
                else:
                    walk(a[key], b[key], f"{where}.{key}")
        elif _number(a) and _number(b):
            if a is None or b is None:
                if (a is None) != (b is None):
                    diffs.append(f"{where}: {a} vs baseline {b}")
            elif abs(a - b) > tolerance * max(1.0, abs(b)):
                diffs.append(f"{where}: {a:.10g} vs baseline {b:.10g}")
        elif a != b:
            diffs.append(f"{where}: {a!r} vs baseline {b!r}")

    walk(new, baseline, where)
    return diffs


def _number(v: Any) -> bool:
    return v is None or (isinstance(v, int | float) and not isinstance(v, bool))


def _inputs(cfg: WetSpaConfig, root: Path) -> list[dict[str, Any]]:
    files: list[Path] = sorted(Path(cfg.grid_dir).glob("*.asc"))
    for p in (cfg.precip_file, cfg.pet_file, cfg.temp_file, cfg.obs_discharge_file):
        if p is not None:
            files.append(Path(p))
    for key in GRID_KEYS:
        if (p := getattr(cfg, key)) is not None:
            files += [Path(p), header_path(p)]
    files += [Path(g.obs_file) for g in cfg.gauges if g.obs_file is not None]
    seen, out = set(), []
    for f in files:
        if f in seen or not f.is_file():
            continue
        seen.add(f)
        out.append({"path": _rel(f, root), "bytes": f.stat().st_size, "sha256": _sha256(f)})
    return out


def _rel(path: Path, root: Path) -> str:
    try:
        return str(Path(path).resolve().relative_to(root))
    except ValueError:
        return str(path)


def _sha256(path: Path) -> str:
    h = hashlib.sha256()
    with open(path, "rb") as fh:
        for chunk in iter(lambda: fh.read(1 << 20), b""):
            h.update(chunk)
    return h.hexdigest()


def _git_describe(where: Path) -> str | None:
    try:
        out = subprocess.run(
            ["git", "-C", str(where), "describe", "--always", "--dirty", "--tags"],
            capture_output=True,
            text=True,
            timeout=10,
        )
    except (OSError, subprocess.SubprocessError):
        return None
    return out.stdout.strip() or None if out.returncode == 0 else None


def _clean(v: Any) -> Any:
    """NaN and infinity as null, so reference.json is strict JSON."""
    if isinstance(v, float) and not math.isfinite(v):
        return None
    if isinstance(v, dict):
        return {k: _clean(x) for k, x in v.items()}
    if isinstance(v, list | tuple):
        return [_clean(x) for x in v]
    return v
