"""DMIP2 Oklahoma testbed: the model against the published WetSpa results (issue #10).

The five parent basins of the second Distributed Model Intercomparison Project and their
interior gauges, run with the parameters Safari & De Smedt (2014, J. Hydroinform. 16(4),
doi:10.2166/hydro.2013.216) calibrated for the original WetSpa (their Table 4), and
scored over the paper's periods against its Tables 7 and 8. Nothing is calibrated here.

A testbed folder holds one basin folder per parent basin (WetSpa docs: parameterization.md),
``<testbed>/<basin>/run/wetspa.json``, made by ``rffm-maps dmip2 project`` and
``rffm-maps package`` of rffm-data-pipeline. :func:`run_testbed` writes the scenarios
``published`` (distributed) and ``published_semi``, runs them, and writes ``testbed.json``
and ``report.html``, a page with the scores and hydrographs.
"""

from __future__ import annotations

import json
import math
from collections.abc import Sequence
from datetime import datetime, timedelta
from pathlib import Path
from typing import Any

from rffm_wetspa import metrics
from rffm_wetspa.config import WetSpaConfig
from rffm_wetspa.reference import compare_values
from rffm_wetspa.results import TimeSeries, read_gauges
from rffm_wetspa.runner import find_executable, run

SCHEMA = 1
DOI = "10.2166/hydro.2013.216"

#: Periods of the paper, [start, end). 1995-10-01 to 1996-09-30 is the warm-up.
PERIODS: dict[str, tuple[datetime, datetime]] = {
    "calibration": (datetime(1996, 10, 1), datetime(2002, 10, 1)),
    "validation": (datetime(2002, 10, 1), datetime(2006, 10, 1)),
}

BASIN_NAMES = {
    "talo2": "Illinois River at Tahlequah",
    "sloa4": "Illinois River at Siloam Springs",
    "eldo2": "Baron Fork River at Eldon",
    "tifm7": "Elk River at Tiff City",
    "bluo2": "Blue River at Blue",
}

#: Table 4, original WetSpa, hourly: m1..m6. ``p_max`` in mm/h and ``kg`` in 1/h.
PUBLISHED_PARAMETERS: dict[str, dict[str, float]] = {
    basin: dict(zip(("k_run", "p_max", "k_ep", "g_max", "ki", "kg"), values, strict=True))
    for basin, values in {
        "talo2": (6.33, 144.3, 0.942, 300.0, 2.48, 0.00268),
        "sloa4": (5.22, 79.8, 0.943, 300.0, 5.66, 0.00139),
        "eldo2": (14.17, 181.3, 0.938, 86.0, 3.42, 0.00108),
        "tifm7": (15.79, 291.6, 0.839, 17.0, 3.54, 0.00012),
        "bluo2": (11.32, 190.8, 0.764, 113.0, 13.36, 0.00034),
    }.items()
}

#: AM of the original WetSpa, (calibration, validation), Tables 7 and 8, by parent basin.
#: The interior gauges were simulated with the parameters of the parent. None: no data.
PUBLISHED_AM: dict[str, dict[str, tuple[float | None, float | None]]] = {
    "talo2": {
        "talo2": (0.87, 0.74),
        "caves": (0.64, 0.26),
        "elmsp": (0.66, 0.36),
        "knso2": (0.41, 0.54),
        "savoy": (0.76, 0.54),
        "sloa4": (0.78, 0.57),
        "sprin": (0.42, 0.47),
        "wsilo": (0.38, 0.33),
        "wtto2": (0.83, 0.72),
    },
    "sloa4": {
        "sloa4": (0.82, 0.60),
        "caves": (0.67, 0.29),
        "elmsp": (0.68, 0.40),
        "savoy": (0.78, 0.54),
    },
    "eldo2": {"eldo2": (0.70, 0.69), "dutch": (0.46, 0.53), "peach": (0.62, 0.17)},
    "tifm7": {"tifm7": (0.63, 0.54), "lanag": (0.43, 0.64), "powel": (0.53, 0.49)},
    "bluo2": {"bluo2": (0.66, 0.58), "connr": (None, 0.52)},
}

#: Categories the paper gives that its rounded AM does not (0.70 is "good" by the limits).
PUBLISHED_CATEGORY = {("eldo2", "eldo2", "calibration"): "very good"}

SCENARIOS = {"distributed": "published", "semi": "published_semi"}
#: Share of the period's hours a gauge needs with observations to be scored.
MIN_COVERAGE = 0.5
SCORES = ("am", "nse", "nse_high", "log_nse", "rmod", "pbias")


def basins_in(testbed: Path) -> list[str]:
    """The parent basins present in a testbed folder, in the paper's order."""
    found = [b for b in PUBLISHED_PARAMETERS if (testbed / b / "run" / "wetspa.json").is_file()]
    if not found:
        raise FileNotFoundError(
            f"no DMIP2 basin in {testbed}: expected <basin>/run/wetspa.json for one of "
            + ", ".join(PUBLISHED_PARAMETERS)
        )
    return found


def write_scenario(folder: Path, basin: str, model: str, drainage_exponent: str = "table") -> Path:
    """``scenarios/published[_semi].json``: the basin with the paper's parameters."""
    path = folder / "scenarios" / f"{SCENARIOS[model]}.json"
    path.parent.mkdir(parents=True, exist_ok=True)
    data = {
        "extends": "../run/wetspa.json",
        "title": f"DMIP2 {basin}, published parameters, {model}",
        "model": model,
        "drainage_exponent": drainage_exponent,
        "parameters": PUBLISHED_PARAMETERS[basin],
    }
    path.write_text(json.dumps(data, indent=2) + "\n")
    return path


def score_period(series: TimeSeries, start: datetime, end: datetime) -> dict[str, Any] | None:
    """Scores over [start, end), or None when they cannot be computed.

    That is when too few hours have observations, or when the observed or the simulated
    flow is constant over them: the correlation, and so AM, is then undefined.
    """
    idx = [i for i, t in enumerate(series.times) if start <= t < end]
    sim = [series["q_m3s"][i] for i in idx]
    obs = [series["q_obs_m3s"][i] for i in idx]
    pairs = [
        (a, b)
        for a, b in zip(sim, obs, strict=True)
        if not math.isnan(a) and not math.isnan(b) and b >= 0
    ]
    valid = sum(1 for v in obs if not math.isnan(v) and v >= 0)
    if not idx or valid < 2:
        return None
    coverage = valid / len(idx)
    if coverage < MIN_COVERAGE:
        return None
    if any(len(set(flows)) < 2 for flows in zip(*pairs, strict=True)):
        return None
    s = metrics.summary(sim, obs)
    return {**{k: s[k] for k in SCORES}, "category": s["am_category"], "coverage": coverage}


def published(parent: str, gauge: str, period: str) -> dict[str, Any] | None:
    pair = PUBLISHED_AM[parent].get(gauge)
    am = pair[list(PERIODS).index(period)] if pair else None
    if am is None:
        return None
    category = PUBLISHED_CATEGORY.get((parent, gauge, period), metrics.am_category(am))
    return {"am": am, "category": category}


def evaluate(basin: str, gauges: dict[str, TimeSeries]) -> dict[str, Any]:
    """{gauge: {period: {simulated, published}}} for the gauges with observations."""
    out: dict[str, Any] = {}
    for name, series in gauges.items():
        if "q_obs_m3s" not in series.columns:
            continue
        out[name] = {
            period: {
                "simulated": score_period(series, start, end),
                "published": published(basin, name, period),
            }
            for period, (start, end) in PERIODS.items()
        }
    if basin not in out:
        raise ValueError(f"{basin}: the run has no gauge {basin!r} with observed discharge")
    return out


def daily_means(series: TimeSeries) -> dict[str, Any]:
    """Daily mean flows for the page; a day needs 18 h of observations."""
    days: list[datetime] = []
    sim: list[float] = []
    obs: list[float | None] = []
    start = PERIODS["calibration"][0]
    bucket: dict[datetime, tuple[list[float], list[float]]] = {}
    for t, s, o in zip(series.times, series["q_m3s"], series["q_obs_m3s"], strict=True):
        if t < start:
            continue
        day = bucket.setdefault(datetime(t.year, t.month, t.day), ([], []))
        day[0].append(s)
        if not math.isnan(o) and o >= 0:
            day[1].append(o)
    for d, (s, o) in bucket.items():
        days.append(d)
        sim.append(round(sum(s) / len(s), 2))
        obs.append(round(sum(o) / len(o), 2) if len(o) >= 18 else None)
    if any(b - a != timedelta(days=1) for a, b in zip(days, days[1:], strict=False)):
        raise ValueError("the simulated series has gaps")
    return {"start": f"{days[0]:%Y-%m-%d}" if days else None, "simulated": sim, "observed": obs}


def run_testbed(
    testbed: str | Path,
    basins: Sequence[str] | None = None,
    model: str = "distributed",
    executable: Path | None = None,
    reuse: bool = False,
    log=print,
    drainage_exponent: str = "table",
) -> dict[str, Any]:
    """Run the basins with the published parameters and score them.

    ``reuse`` scores the outputs of an earlier run instead of running again.
    ``drainage_exponent`` is that of the configuration (WetSpa docs: io-spec.md).
    """
    testbed = Path(testbed).resolve()
    present = basins_in(testbed)
    names = list(basins or present)
    if missing := [b for b in names if b not in present]:
        raise FileNotFoundError(f"{testbed} has no basin {', '.join(missing)}")
    result: dict[str, Any] = {"schema": SCHEMA, "model": model, "doi": DOI, "basins": {}}
    result["drainage_exponent"] = drainage_exponent
    result["periods"] = {
        k: [f"{a:%Y-%m-%d}", f"{b - timedelta(days=1):%Y-%m-%d}"] for k, (a, b) in PERIODS.items()
    }
    daily: dict[str, Any] = {}
    for basin in names:
        path = write_scenario(testbed / basin, basin, model, drainage_exponent)
        cfg = WetSpaConfig.load(path)
        if cfg.dt_hours != 1:
            raise ValueError(f"{basin}: the published parameters are for hourly steps")
        if reuse:
            gauges = read_gauges(Path(cfg.output_dir) / "gauges.csv")
        else:
            log(f"{basin}: running the {model} model ...")
            gauges = run(cfg, executable=Path(executable or find_executable())).gauges
        scores = evaluate(basin, gauges)
        result["basins"][basin] = {
            "name": BASIN_NAMES[basin],
            "parameters": PUBLISHED_PARAMETERS[basin],
            "gauges": scores,
        }
        daily[basin] = daily_means(gauges[basin])
        for period in PERIODS:
            log(f"  {period}: {describe(scores[basin][period])}")
    result["targets_met"], result["targets"] = targets(result)
    return {"result": result, "daily": daily}


def describe(entry: dict[str, Any]) -> str:
    def one(v):
        return "no data" if v is None else f"AM {v['am']:.2f} ({v['category']})"

    return f"{one(entry['simulated'])}, paper {one(entry['published'])}"


def targets(result: dict[str, Any]) -> tuple[int, int]:
    """Parent-basin results in the paper's AM category or better: (met, total)."""
    rank = [name for _, name in metrics.AM_CATEGORIES] + ["very poor"]
    met = total = 0
    for basin, b in result["basins"].items():
        for entry in b["gauges"][basin].values():
            if entry["published"] is None:
                continue
            total += 1
            sim = entry["simulated"]
            if sim and rank.index(sim["category"]) <= rank.index(entry["published"]["category"]):
                met += 1
    return met, total


def compare(new: dict[str, Any], baseline: dict[str, Any], tolerance: float) -> list[str]:
    """Differences of the simulated scores from a baseline, for the baseline's basins."""
    if new["model"] != baseline["model"]:
        return [f"model: {new['model']!r} vs baseline {baseline['model']!r}"]
    old = baseline.get("drainage_exponent", "table")
    if new["drainage_exponent"] != old:
        return [f"drainage_exponent: {new['drainage_exponent']!r} vs baseline {old!r}"]
    diffs = []
    for basin, b in baseline["basins"].items():
        if basin not in new["basins"]:
            diffs.append(f"{basin}: only in baseline")
            continue
        diffs += compare_values(new["basins"][basin]["gauges"], b["gauges"], basin, tolerance)
    return diffs


def write_outputs(data: dict[str, Any], folder: str | Path) -> tuple[Path, Path]:
    """``testbed.json`` and ``report.html`` in ``folder``."""
    folder = Path(folder)
    folder.mkdir(parents=True, exist_ok=True)
    js, html = folder / "testbed.json", folder / "report.html"
    js.write_text(json.dumps(data["result"], indent=2, allow_nan=False) + "\n")
    template = (Path(__file__).parent / "dmip2_report.html").read_text(encoding="utf-8")
    payload = json.dumps(data, separators=(",", ":"), allow_nan=False).replace("<", "\\u003c")
    html.write_text(template.replace("__DATA__", payload), encoding="utf-8")
    return js, html
