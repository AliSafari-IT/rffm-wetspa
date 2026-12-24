"""Results bundle: one small JSON file with what the website shows of a finished run (#36).

``build_bundle`` reads the outputs of an earlier ``rffm-wetspa run``; it never runs the
model. The file is meant to leave the machine, so it holds no local paths, and observed
discharge only when asked for. Goodness-of-fit scores are included either way. The format
is described in WetSpa docs: io-spec.md, "Results bundle". ``build_calibration_bundle`` does the
same for the output folder of ``rffm-wetspa calibrate-basin`` (#38).
"""

from __future__ import annotations

import json
from datetime import UTC, datetime, timedelta
from pathlib import Path
from typing import Any

from rffm_wetspa import __version__
from rffm_wetspa.config import PATH_KEYS, WetSpaConfig
from rffm_wetspa.reference import _clean, evaluate
from rffm_wetspa.runner import RunResult, WetSpaError

FORMAT = "rffm-results"
SCHEMA = 1
CALIBRATION_FORMAT = "rffm-calibration"
CALIBRATION_SCHEMA = 1
DISCHARGE = ("q_m3s", "qs_m3s", "qi_m3s", "qg_m3s")
BALANCE = (
    "rain_mm",
    "et_mm",
    "surface_runoff_mm",
    "interflow_mm",
    "groundwater_flow_mm",
)
# Namelist lines that may differ without changing the results: paths (a run in Docker sees
# other ones), the title and the console output.
_NOT_COMPARED = (*PATH_KEYS, "title", "quiet", "gauge_obs_file")


def build_bundle(
    config: WetSpaConfig,
    include_observed: bool = False,
    warmup_days: float = 0.0,
    period: tuple[datetime, datetime] | None = None,
) -> dict[str, Any]:
    """The bundle of the run whose outputs are in ``config.output_dir``.

    ``warmup_days`` are left out of the scores, not of the series. With a ``period`` only
    its time steps are scored.
    """
    if warmup_days < 0:
        raise ValueError("warm-up days must be >= 0")
    out = Path(config.output_dir)
    _check_outputs(config, out)
    summary = json.loads((out / "run.json").read_text())
    result = RunResult(out, summary.get("runtime_seconds", 0.0), summary)
    q, balance = result.discharge, result.balance
    if not q.times:
        raise WetSpaError(f"{out / 'discharge.csv'} has no time steps")

    start, end = period or (q.times[0] + timedelta(days=warmup_days), None)
    evaluation = evaluate(result, start, warmup_days, end)
    scores = evaluation["outlet"]
    if scores is None or "error" in scores:  # no observations, or too few to score
        metrics = None
    else:
        start, end = (datetime.fromisoformat(t) for t in evaluation["period"])
        metrics = {
            "start": _iso(start),
            "end": _iso(end),
            "warmup_days": warmup_days,
            "scores": scores,
        }

    discharge = {name: _rounded(q[name]) for name in DISCHARGE}
    if include_observed:
        if "q_obs_m3s" not in q.columns:
            raise WetSpaError("the run has no observed discharge at the outlet to include")
        discharge["q_obs_m3s"] = [None if v < 0 else v for v in _rounded(q["q_obs_m3s"])]

    return _clean(
        {
            "format": FORMAT,
            "schema": SCHEMA,
            "created": datetime.now(UTC).strftime("%Y-%m-%dT%H:%M:%SZ"),
            "generator": f"rffm-wetspa {__version__}",
            "basin": {
                "name": config.title,
                "cells": summary["cells"],
                "subbasins": summary["subbasins"],
                "area_km2": _area_km2(config, summary["cells"]),
            },
            "model": {
                "name": summary["model"],
                "version": summary["version"],
                "variant": config.model,
                "routing": config.routing,
                "runoff_scheme": config.runoff_scheme,
                "drainage_exponent": config.drainage_exponent,
                "legacy_compat": config.legacy_compat,
            },
            "dt_hours": config.dt_hours,
            "parameters": config.parameters.model_dump(exclude_none=True),
            "time": [_iso(t) for t in q.times],
            "rain_mm": _rounded(q["rain_mm"]),
            "discharge": discharge,
            "balance_mm": {name: round(sum(balance[name]), 3) for name in BALANCE},
            "metrics": metrics,
        }
    )


def build_calibration_bundle(folder: str | Path, include_observed: bool = False) -> dict[str, Any]:
    """The bundle of a finished ``calibrate-basin`` in its output folder.

    Keys are picked one by one, because the report also holds local paths.
    """
    folder = Path(folder)
    report_file, base_file = folder / "report.json", folder / "wetspa.json"
    # wetspa.json is written first and the report last, so an older report is left over.
    if not (report_file.is_file() and base_file.is_file()):
        raise WetSpaError(f"no finished calibration in {folder}")
    if report_file.stat().st_mtime < base_file.stat().st_mtime:
        raise WetSpaError(f"the last calibration in {folder} did not finish")
    report = json.loads(report_file.read_text())
    if "period_limits" not in report:
        raise WetSpaError(f"the calibration in {folder} is from an older version: run it again")

    stages = []
    if report["budget"]:
        stages = json.loads((folder / "calibration.json").read_text())["stages"]
        name, model = "calibrated", stages[-1]["model"]
    else:
        name, model = "reference", "semi"
    config = WetSpaConfig.load(folder / ("calibrated.json" if stages else "wetspa.json"))
    config = config.model_copy(
        update={"model": model, "maps": [], "output_dir": folder / "runs" / f"{name}-{model}"}
    )
    # Scored over the calibration period only: one score over both periods would hide a
    # poor validation. The scores of each period are in "runs".
    start, end = (datetime.fromisoformat(t) for t in report["period_limits"]["calibration"])
    results = build_bundle(config, include_observed, report["warmup_days"], (start, end))
    return _clean(
        {
            "format": CALIBRATION_FORMAT,
            "schema": CALIBRATION_SCHEMA,
            "created": results["created"],
            "generator": results["generator"],
            "title": report["title"],
            "settings": {
                k: report[k]
                for k in ("method", "objective", "budget", "distributed_budget", "warmup_days")
            },
            # An older report was never stopped early.
            "stopped_early": report.get("stopped_early", False),
            "search_runs": report.get("search_runs"),
            "periods": report["period_limits"],
            "parameters": report["parameter_table"],
            "runs": [
                {k: r[k] for k in ("name", "model", "calibration", "validation")}
                for r in report["runs"]
            ],
            "sensitivity": {
                k: report["sensitivity"][k]
                for k in ("method", "trajectories", "runs", "failed_runs", "rank_by", "parameters")
            },
            "stages": [
                {k: s[k] for k in ("model", "objective", "objective_value", "runs", "trace")}
                for s in stages
            ],
            "seconds": report["seconds"],
            "results": results,
        }
    )


def write_bundle(bundle: dict[str, Any], path: str | Path) -> None:
    text = json.dumps(bundle, separators=(",", ":"), allow_nan=False)
    Path(path).write_text(text + "\n", encoding="utf-8")


def _check_outputs(config: WetSpaConfig, out: Path) -> None:
    """The outputs must be there and come from this configuration, not an earlier one."""
    names = ("config.nml", "run.json", "discharge.csv", "balance.csv")
    missing = [n for n in names if not (out / n).is_file()]
    if missing:
        raise WetSpaError(
            f"no finished run in {out} (missing {', '.join(missing)}): run `rffm-wetspa run` first"
        )
    # The runner writes config.nml first, so older results are left over from another run.
    if (out / "discharge.csv").stat().st_mtime < (out / "config.nml").stat().st_mtime:
        raise WetSpaError(f"the last run in {out} did not finish: run the model again")
    if _settings((out / "config.nml").read_text()) != _settings(config.to_namelist()):
        raise WetSpaError(
            f"the outputs in {out} come from other settings than this configuration: "
            "run the model again"
        )


def _settings(namelist: str) -> list[str]:
    """The namelist's lines without those that do not change the results."""
    kept = []
    for line in namelist.splitlines():
        text = line.strip().rstrip(",")
        name = text.split("=")[0].split("(")[0].strip()
        if text and name not in _NOT_COMPARED:
            kept.append(text)
    return kept


def _area_km2(config: WetSpaConfig, cells: int) -> float | None:
    """Catchment area from the cell size of the subbasin grid (m); None without the grid."""
    grids = Path(config.grid_dir)
    if not grids.is_dir():
        return None
    for path in grids.iterdir():
        if path.name.lower() == "watershed.asc":
            with open(path) as fh:
                for _ in range(6):
                    parts = fh.readline().split()
                    if len(parts) == 2 and parts[0].lower() == "cellsize":
                        return _significant(cells * float(parts[1]) ** 2 / 1e6)
    return None


def _iso(t: datetime) -> str:
    return t.strftime("%Y-%m-%dT%H:%M")


def _significant(v: float) -> float:
    return float(f"{v:.6g}")


def _rounded(values: list[float]) -> list[float]:
    """Six significant digits: enough for charts, and a third of the size."""
    return [_significant(v) for v in values]
