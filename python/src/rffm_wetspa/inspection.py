"""Input check: what a modeler should know about a basin's data before a calibration (#44).

``inspect_basin`` reads the configuration's station tables and grids. It never runs the
model and never changes a file. The result is meant to leave the machine, so it holds no
folder names, and measured values only as monthly values and only when asked for. The
format is described in docs/io-spec.md, "Input check".
"""

from __future__ import annotations

import hashlib
import json
import math
from collections import Counter, defaultdict
from collections.abc import Callable, Iterable, Sequence
from dataclasses import dataclass, field
from datetime import UTC, datetime, timedelta
from itertools import groupby, pairwise
from pathlib import Path
from typing import Any

from rffm_wetspa import __version__
from rffm_wetspa.config import GRID_KEYS, PATH_KEYS, WetSpaConfig
from rffm_wetspa.gridded import header_path
from rffm_wetspa.parameters import GLOBAL_PARAMETERS
from rffm_wetspa.reference import _clean, _inputs
from rffm_wetspa.workflow import find_validation_table, number, row_time

FORMAT = "rffm-inspection"
SCHEMA = 1

ERROR, WARNING = "error", "warning"

#: Days in a row with the same value that deserve a look. Zero does not count for rain and
#: flow: dry spells and dry rivers are normal.
SAME_VALUE_DAYS = {"precipitation": 5, "evaporation": 45, "temperature": 10, "flow": 20}
#: A year of a series is compared with other series only with this many different values:
#: two stations can both be dry for a year, or share a constant.
MIN_DIFFERENT = 10
#: A lasting change of the yearly mean flow: at least this ratio, this many standard
#: deviations of the years around their own mean, and this many years on both sides.
#: In simulated rivers whose yearly flow varies by 40 % this finds a doubling in about 8 of
#: 10 records, and warns without a cause in about 1 of 10. A warning costs one tick.
JUMP_RATIO, JUMP_DEVIATIONS, JUMP_YEARS = 1.5, 1.5, 3
#: Share of a month's or a year's steps that must have a value for its mean or total.
MIN_SHARE = 0.8

REQUIRED_GRIDS = (
    "watershed link runoff_co fieldcap porosity conductivity poreindex depression interc_max "
    "interc_min residual rootdepth slope wiltingpoint t0_h delta_h"
).split()

NAMES = {
    "precipitation": "rainfall",
    "evaporation": "evaporation",
    "temperature": "temperature",
    "flow": "measured flow",
}


@dataclass
class Series:
    """A station table, with NaN for values that are missing."""

    table: str  # key of NAMES
    label: str  # for messages, e.g. "rainfall" or "measured flow at gauge upper"
    times: list[datetime] = field(default_factory=list)
    columns: list[list[float]] = field(default_factory=list)
    gauge: str | None = None

    def where(self, station: int) -> str:
        if self.table == "flow":
            return self.label
        return f"{self.label} station {station + 1}"


class _Findings(list):
    def add(
        self,
        severity: str,
        code: str,
        message: str,
        *,
        table: str | None = None,
        station: int | None = None,
        start: datetime | None = None,
        end: datetime | None = None,
    ) -> None:
        self.append(
            {
                "severity": severity,
                "code": code,
                "message": message,
                "table": table,
                "station": None if station is None else station + 1,
                "start": _iso(start),
                "end": _iso(end),
            }
        )


def inspect_basin(
    config: WetSpaConfig, validation_suffix: str | None = None, monthly: bool = False
) -> dict[str, Any]:
    """The input check of ``config``.

    With ``validation_suffix`` each table is followed by its validation table (``P.txt`` by
    ``P_2.txt``), as ``calibrate-basin`` joins them. ``monthly`` adds the monthly values.
    """
    found = _Findings()
    files: list[Path] = []
    step = timedelta(hours=config.dt_hours)

    def read(table: str, path: Path | None, label: str, gauge: str | None = None) -> Series | None:
        if path is None:
            return None
        parts = [Path(path)]
        if validation_suffix:
            second = None
            if parts[0].parent.is_dir():
                second = find_validation_table(parts[0], validation_suffix)
            if second is None and gauge is None:
                name = f"{parts[0].stem}{validation_suffix}{parts[0].suffix}"
                found.add(
                    ERROR,
                    "missing_file",
                    f"The {label} table of the validation period, {name}, was not found.",
                    table=table,
                )
            elif second is not None:
                parts.append(second)
        series = Series(table, label, gauge=gauge)
        for part in parts:
            if not part.is_file():
                found.add(
                    ERROR,
                    "missing_file",
                    f"The {label} table {part.name} was not found.",
                    table=table,
                )
                return None
            files.append(part)
            if not _read_into(series, part, found):
                return None
        return series

    precip = read("precipitation", config.precip_file, NAMES["precipitation"])
    others = [
        read("evaporation", config.pet_file, NAMES["evaporation"]),
        read("temperature", config.temp_file, NAMES["temperature"]),
        read("flow", config.obs_discharge_file, NAMES["flow"]),
    ]
    flow = others[-1]
    if config.obs_discharge_file is None:
        found.add(
            ERROR,
            "no_measured_flow",
            "The settings name no table with measured flow. A calibration needs one.",
            table="flow",
        )
    seen = {config.obs_discharge_file}
    for g in config.gauges:
        if g.obs_file not in seen:  # a gauge at the outlet can share the outlet's table
            seen.add(g.obs_file)
            others.append(read("flow", g.obs_file, f"measured flow at gauge {g.name}", g.name))
    series = [s for s in (precip, *others) if s is not None]

    # With gridded forcing the table only gives the time steps.
    if precip is not None and config.precip_grid_file is not None:
        precip.columns = []
    good_dates = {id(s) for s in series if _check_dates(s, step, found)}
    if precip is not None:
        for s in series[1:]:
            _check_same_dates(precip, s, good_dates, found)
    for s in series:
        _check_values(s, config.dt_hours, found)
    _check_copies(series, found)
    if flow is not None:
        _check_flow(flow, found)
    grid = _check_grids(config, found, files)

    found.sort(key=lambda f: f["severity"] != ERROR)
    report = {
        "format": FORMAT,
        "schema": SCHEMA,
        "created": datetime.now(UTC).strftime("%Y-%m-%dT%H:%M:%SZ"),
        "generator": f"rffm-wetspa {__version__}",
        "basin": {
            "name": config.title,
            "start": _iso(precip.times[0]) if precip else None,
            "end": _iso(precip.times[-1]) if precip else None,
            "steps": len(precip.times) if precip else None,
            "dt_hours": config.dt_hours,
            "stations": {
                name: len(s.columns) if (s := _find(series, name)) else 0
                for name in ("precipitation", "evaporation", "temperature")
            },
            "gridded": [k.removesuffix("_grid_file") for k in GRID_KEYS if getattr(config, k)],
            "measured_flow": flow is not None,
            "gauges": [g.name for g in config.gauges],
            "temperature": config.temp_file is not None or config.temp_grid_file is not None,
            "snow": config.parameters.snow,
            "grid": grid,
        },
        "model": config.model,
        "parameters": _parameters(config),
        "findings": list(found),
        "fingerprint": _fingerprint(config, files, validation_suffix),
        "monthly": _monthly(series, flow, config.dt_hours) if monthly else None,
    }
    return _clean(report)


def _find(series: Iterable[Series], table: str) -> Series | None:
    return next((s for s in series if s.table == table and s.gauge is None), None)


def _read_into(series: Series, path: Path, found: _Findings) -> bool:
    """Append the rows of ``path``; False after an unreadable row."""

    def bad(message: str) -> bool:
        found.add(ERROR, "unreadable_table", message, table=series.table)
        return False

    # The first number of columns counts, as for the model.
    stations = len(series.columns) or None
    try:
        lines = path.read_text().splitlines()
    except (OSError, UnicodeDecodeError):
        return bad(f"The {series.label} table {path.name} cannot be read as text.")
    rows = [(n, ln.split()) for n, ln in enumerate(lines, start=1) if ln.strip()][1:]
    if not rows:
        return bad(f"The {series.label} table {path.name} has no rows with values.")
    for n, parts in rows:
        try:
            time = row_time(parts)
            values = [number(v) for v in parts[4:]]
        except (ValueError, IndexError, OverflowError):
            return bad(
                f"Line {n} of the {series.label} table {path.name} is not a date (year, month, "
                "day, hour) followed by numbers."
            )
        if stations is None:
            stations = len(values)
            series.columns = [[] for _ in values]
        if not values or len(values) != stations:
            return bad(
                f"Line {n} of the {series.label} table {path.name} has {len(values)} values, "
                f"the lines before it {stations}."
                if values
                else f"Line {n} of the {series.label} table {path.name} has no values."
            )
        series.times.append(time)
        for column, v in zip(series.columns, values, strict=True):
            column.append(v)
    return True


# -- the checks ---------------------------------------------------------------------------


def _check_dates(s: Series, step: timedelta, found: _Findings) -> bool:
    """Missing, repeated and unordered dates; True when there are none."""
    problems: dict[str, list[tuple[datetime, datetime]]] = defaultdict(list)
    for a, b in pairwise(s.times):
        if b == a:
            problems["repeated"].append((b, b))
        elif b < a:
            problems["order"].append((b, b))
        elif b - a != step:
            problems["missing"].append((a, b))
    if problems["missing"]:
        gaps = problems["missing"]
        n = sum(max(1, round((b - a) / step) - 1) for a, b in gaps)
        found.add(
            ERROR,
            "dates_missing",
            f"The {s.label} table misses {_count(n, 'time step')} in "
            f"{_count(len(gaps), 'place')}. The first is after {_text(gaps[0][0])}.",
            table=s.table,
            start=gaps[0][0],
            end=gaps[-1][1],
        )
    for key, code, words in (
        ("repeated", "dates_repeated", "has the same date twice"),
        ("order", "dates_out_of_order", "goes back in time"),
    ):
        if problems[key]:
            first, last = problems[key][0][0], problems[key][-1][0]
            found.add(
                ERROR,
                code,
                f"The {s.label} table {words} in {_count(len(problems[key]), 'place')}. "
                f"The first is at {_text(first)}.",
                table=s.table,
                start=min(first, last),
                end=max(first, last),
            )
    return not any(problems.values())


def _check_same_dates(precip: Series, s: Series, good: set[int], found: _Findings) -> None:
    a, b = precip.times, s.times
    if (a[0], a[-1]) != (b[0], b[-1]):
        found.add(
            ERROR,
            "periods_differ",
            f"The {s.label} table runs from {_text(b[0])} to {_text(b[-1])}, the rainfall table "
            f"from {_text(a[0])} to {_text(a[-1])}.",
            table=s.table,
            start=b[0],
            end=b[-1],
        )
    elif a != b and id(precip) in good and id(s) in good:
        t = next(y for x, y in zip(a, b, strict=False) if x != y)
        found.add(
            ERROR,
            "periods_differ",
            f"The dates of the {s.label} and rainfall tables differ from {_text(t)}.",
            table=s.table,
            start=t,
            end=b[-1],
        )


#: Flow values that mean "not measured". The model skips every negative flow.
_MISSING_FLOW = {-1.0, -9.0, -99.0, -999.0, -9999.0, -99.9, -999.9, -9999.9, -99.99, -999.99}


def _check_values(s: Series, dt_hours: int, found: _Findings) -> None:
    for j, column in enumerate(s.columns):
        if s.table == "flow":
            column[:] = [math.nan if v in _MISSING_FLOW else v for v in column]
        else:
            nan = [i for i, v in enumerate(column) if math.isnan(v)]
            if nan:
                found.add(
                    ERROR,
                    "values_missing",
                    f"The {s.where(j)} has no value at {_count(len(nan), 'time step')}. "
                    f"The first is {_text(s.times[nan[0]])}. The model needs every value.",
                    table=s.table,
                    station=j,
                    start=s.times[nan[0]],
                    end=s.times[nan[-1]],
                )
        if s.table != "temperature":
            below = [i for i, v in enumerate(column) if v < 0]
            if below:
                found.add(
                    ERROR,
                    "values_negative",
                    f"The {s.where(j)} is below zero at {_count(len(below), 'time step')}. "
                    f"The first is {_text(s.times[below[0]])}.",
                    table=s.table,
                    station=j,
                    start=s.times[below[0]],
                    end=s.times[below[-1]],
                )
                for i in below:
                    column[i] = math.nan
        _check_same_value(s, j, dt_hours, found)


def _check_same_value(s: Series, j: int, dt_hours: int, found: _Findings) -> None:
    limit = max(2, math.ceil(SAME_VALUE_DAYS[s.table] * 24 / dt_hours))
    zero_counts = s.table in ("evaporation", "temperature")
    runs, i = [], 0
    for value, group in groupby(s.columns[j]):
        n = sum(1 for _ in group)
        if n >= limit and not math.isnan(value) and (value != 0 or zero_counts):
            runs.append((n, i))
        i += n
    if runs:
        n, i = max(runs, key=lambda r: r[0])
        start, end = s.times[i], s.times[i + n - 1]
        more = f" This happens {len(runs)} times in all." if len(runs) > 1 else ""
        found.add(
            WARNING,
            "same_value_repeated",
            f"The {s.where(j)} keeps the same value from {_text(start)} to {_text(end)}.{more}",
            table=s.table,
            station=j,
            start=start,
            end=end,
        )


def _check_copies(series: Sequence[Series], found: _Findings) -> None:
    """Stations with the same values, compared year by year to find partial copies too."""
    same: dict[tuple, list[tuple[int, int]]] = defaultdict(list)
    for k, s in enumerate(series):
        for j, column in enumerate(s.columns):
            years: dict[int, list[float]] = defaultdict(list)
            for t, v in zip(s.times, column, strict=True):
                years[t.year].append(v)
            for year, values in years.items():
                if len(set(values)) >= MIN_DIFFERENT:
                    same[(year, tuple(values))].append((k, j))
    pairs: dict[tuple, list[int]] = defaultdict(list)
    for (year, _), members in same.items():
        for other in members[1:]:
            pairs[(members[0], other)].append(year)
    for ((k1, j1), (k2, j2)), years in sorted(pairs.items()):
        a, b = series[k1], series[k2]
        # One evaporation or temperature record for several stations is common practice.
        usual = k1 == k2 and a.table in ("evaporation", "temperature")
        first, last = min(years), max(years)
        when = f"in {first}" if first == last else f"in {len(years)} years, {first} to {last}"
        times = [t for t in b.times if first <= t.year <= last]
        found.add(
            WARNING if usual else ERROR,
            "same_series",
            f"The {b.where(j2)} has exactly the same values as the {a.where(j1)} {when}.",
            table=b.table,
            station=j2,
            start=min(times),
            end=max(times),
        )


def _check_flow(flow: Series, found: _Findings) -> None:
    values, times = flow.columns[0], flow.times
    missing = [math.isnan(v) for v in values]
    if all(missing):
        found.add(
            ERROR,
            "no_measured_flow",
            "The table with measured flow has no measured values. A calibration needs them.",
            table="flow",
        )
        return
    if any(missing):
        i, longest = 0, (0, 0)
        for gap, group in groupby(missing):
            n = sum(1 for _ in group)
            if gap:
                longest = max(longest, (n, -i))
            i += n
        n, i = longest[0], -longest[1]
        found.add(
            WARNING,
            "flow_gaps",
            f"Measured flow is missing at {_count(sum(missing), 'time step')} of {len(values)}. "
            f"The longest gap runs from {_text(times[i])} to {_text(times[i + n - 1])}.",
            table="flow",
            start=times[i],
            end=times[i + n - 1],
        )
    jump = _flow_jump(times, values)
    if jump:
        year, ratio = jump
        change = (
            f"about {ratio:.1f} times as high as before"
            if ratio > 1
            else f"about {100 * (1 - ratio):.0f} % lower than before"
        )
        found.add(
            WARNING,
            "flow_jump",
            f"Measured flow from {year} on is on average {change}. Check if the gauge, its "
            "rating curve or the basin changed.",
            table="flow",
            start=next(t for t in times if t.year == year),
            end=times[-1],
        )


def _flow_jump(times: Sequence[datetime], values: Sequence[float]) -> tuple[int, float] | None:
    """The first year of a lasting change of the yearly mean flow, and the ratio."""
    years: dict[int, list[float]] = defaultdict(list)
    for t, v in zip(times, values, strict=True):
        years[t.year].append(v)
    full = max(len(v) for v in years.values())
    means = []
    for year in sorted(years):
        known = [v for v in years[year] if not math.isnan(v)]
        if len(known) >= MIN_SHARE * full:
            means.append((year, sum(known) / len(known)))
    best = None
    for k in range(JUMP_YEARS, len(means) - JUMP_YEARS + 1):
        a, b = [m for _, m in means[:k]], [m for _, m in means[k:]]
        ma, mb = sum(a) / len(a), sum(b) / len(b)
        if min(ma, mb) <= 0:
            continue
        spread = sum((v - ma) ** 2 for v in a) + sum((v - mb) ** 2 for v in b)
        deviation = math.sqrt(spread / (len(means) - 2))
        if best is None or spread < best[0]:
            best = (spread, means[k][0], mb / ma, abs(mb - ma), deviation)
    if best is None:
        return None
    _, year, ratio, difference, deviation = best
    if max(ratio, 1 / ratio) >= JUMP_RATIO and difference >= JUMP_DEVIATIONS * deviation:
        return year, ratio
    return None


def _check_grids(config: WetSpaConfig, found: _Findings, files: list[Path]) -> dict | None:
    """Missing grids; the size of the basin from ``watershed.asc``."""
    for key in GRID_KEYS:
        path = getattr(config, key)
        if path is not None:
            missing = [p.name for p in (Path(path), header_path(path)) if not p.is_file()]
            for name in missing:
                found.add(ERROR, "missing_file", f"The grid file {name} was not found.")
    folder = Path(config.grid_dir)
    grids = {p.name.lower(): p for p in folder.iterdir()} if folder.is_dir() else {}
    needed = list(REQUIRED_GRIDS)
    if config.routing == "river":
        needed += ["t0_s", "delta_s"]
    if config.parameters.k_ss < 0:
        needed.append("moisture")
    if config.precip_grid_file is None:
        needed.append("thiessen_p")
    if config.pet_grid_file is None:
        needed.append("thiessen_e")
    if config.parameters.snow and config.temp_grid_file is None:
        needed.append("thiessen_t")
    missing = [f"{n}.asc" for n in needed if f"{n}.asc" not in grids]
    if missing:
        words = "grid was" if len(missing) == 1 else "grids were"
        found.add(ERROR, "missing_file", f"The {words} not found: {', '.join(missing)}.")
    watershed = grids.get("watershed.asc")
    if watershed is None:
        return None
    try:
        return _grid_size(watershed)
    except (ValueError, KeyError, OSError):
        found.add(ERROR, "unreadable_grid", "The grid watershed.asc cannot be read.")
        return None


def _grid_size(path: Path) -> dict[str, Any]:
    header: dict[str, float] = {}
    counts: Counter[str] = Counter()
    with open(path) as fh:
        for line in fh:
            parts = line.split()
            if len(parts) == 2 and parts[0][:1].isalpha():
                header[parts[0].lower()] = float(parts[1])
            else:
                counts.update(parts)
    nodata = header.get("nodata_value")
    cells: Counter[int] = Counter()
    for text, n in counts.items():
        value = float(text)
        if value > 0 and value != nodata:
            cells[round(value)] += n
    size = header["cellsize"]
    return {
        "rows": int(header["nrows"]),
        "columns": int(header["ncols"]),
        "cell_size_m": size,
        "cells": cells.total(),
        "subbasins": len(cells),
        "area_km2": float(f"{cells.total() * size**2 / 1e6:.6g}"),
    }


# -- parameters, fingerprint and monthly values ---------------------------------------------


def _parameters(config: WetSpaConfig) -> list[dict[str, Any]]:
    out = []
    for p in GLOBAL_PARAMETERS:
        value = getattr(config.parameters, p.name)
        if value is None:
            continue
        lower, upper = p.bounds(config.dt_hours)
        out.append(
            {
                "name": p.name,
                "unit": p.unit,
                "meaning": p.meaning,
                "value": value,
                "lower": lower,
                "upper": upper,
                "log": p.log,
                "calibrated": p.calibrated,
            }
        )
    return out


def _fingerprint(config: WetSpaConfig, files: Iterable[Path], suffix: str | None) -> str:
    """One SHA-256 over the contents of all input files and the settings.

    File names count, folders do not: the same basin in another folder is the same.
    """
    settings = config.model_dump(
        mode="json", exclude={*PATH_KEYS, "title", "quiet", "maps", "write_uh", "gauges"}
    )
    settings["gauges"] = [(g.name, g.subbasin) for g in config.gauges]
    settings["validation_suffix"] = suffix
    known = {e["path"]: e["sha256"] for e in _inputs(config, Path(config.grid_dir))}
    contents = [(Path(path).name, sha) for path, sha in known.items()]
    for path in files:  # the validation tables, which the configuration does not name
        contents.append((path.name, hashlib.sha256(path.read_bytes()).hexdigest()))
    text = json.dumps([settings, sorted(set(contents))], sort_keys=True)
    return hashlib.sha256(text.encode()).hexdigest()


def _monthly(series: Sequence[Series], flow: Series | None, dt_hours: int) -> dict[str, Any]:
    """Monthly totals of rain and evaporation (mean of the stations) and mean flow."""
    tables = {
        "precipitation_mm": (_find(series, "precipitation"), sum),
        "evaporation_mm": (_find(series, "evaporation"), sum),
        "flow_m3s": (flow, None),
    }
    months = sorted({(t.year, t.month) for s, _ in tables.values() if s for t in s.times})
    out: dict[str, Any] = {"months": [f"{y:04d}-{m:02d}" for y, m in months]}
    for name, (s, total) in tables.items():
        if s is None or not s.columns:
            out[name] = None
            continue
        stations = [_by_month(s.times, c, dt_hours, total) for c in s.columns]
        values = []
        for month in months:
            known = [v for st in stations if (v := st.get(month)) is not None]
            values.append(float(f"{sum(known) / len(known):.4g}") if known else None)
        out[name] = values
    return out


def _by_month(
    times: Sequence[datetime], values: Sequence[float], dt_hours: int, total: Callable | None
) -> dict[tuple[int, int], float]:
    groups: dict[tuple[int, int], list[float]] = defaultdict(list)
    sizes: Counter[tuple[int, int]] = Counter()
    for t, v in zip(times, values, strict=True):
        sizes[(t.year, t.month)] += 1
        if not math.isnan(v):
            groups[(t.year, t.month)].append(v)
    out = {}
    for month, known in groups.items():
        if len(known) >= MIN_SHARE * sizes[month]:
            mean = sum(known) / len(known)
            # The total is that of all the month's steps in the table.
            out[month] = mean * sizes[month] if total else mean
    return out


def _iso(t: datetime | None) -> str | None:
    return None if t is None else t.strftime("%Y-%m-%dT%H:%M")


def _text(t: datetime) -> str:
    return t.strftime("%Y-%m-%d" if (t.hour, t.minute) == (0, 0) else "%Y-%m-%d %H:%M")


def _count(n: int, noun: str) -> str:
    return f"{n} {noun}" + ("" if n == 1 else "s")
