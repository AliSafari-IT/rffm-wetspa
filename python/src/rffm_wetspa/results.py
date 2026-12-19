"""Readers for WetSpa outputs (pure Python, no numpy needed)."""

from __future__ import annotations

import csv
from dataclasses import dataclass, field
from datetime import datetime
from pathlib import Path


@dataclass
class TimeSeries:
    """A table of time-indexed columns, e.g. discharge.csv or balance.csv."""

    times: list[datetime]
    columns: dict[str, list[float]] = field(default_factory=dict)

    def __getitem__(self, name: str) -> list[float]:
        return self.columns[name]

    def __len__(self) -> int:
        return len(self.times)


def read_timeseries(path: str | Path) -> TimeSeries:
    with open(path, newline="") as fh:
        reader = csv.reader(fh)
        header = next(reader)
        names = [h.strip() for h in header[1:]]
        ts = TimeSeries(times=[], columns={n: [] for n in names})
        for row in reader:
            if not row:
                continue
            ts.times.append(datetime.fromisoformat(row[0].strip()))
            for n, v in zip(names, row[1:], strict=True):
                ts.columns[n].append(float(v))
    return ts


_GAUGE_SUFFIXES = ("_q_obs_m3s", "_qs_m3s", "_qi_m3s", "_qg_m3s", "_q_m3s")


def split_gauges(ts: TimeSeries) -> dict[str, TimeSeries]:
    """Split gauges.csv into one series per gauge, with the columns of discharge.csv
    (qs_m3s, qi_m3s, qg_m3s, q_m3s and, when observed, q_obs_m3s)."""
    out: dict[str, TimeSeries] = {}
    for col, values in ts.columns.items():
        for suffix in _GAUGE_SUFFIXES:
            if col.endswith(suffix):
                name = col[: -len(suffix)]
                out.setdefault(name, TimeSeries(times=ts.times)).columns[suffix[1:]] = values
                break
        else:
            raise ValueError(f"unexpected gauges.csv column {col!r}")
    return out


def read_gauges(path: str | Path) -> dict[str, TimeSeries]:
    """Read gauges.csv as {gauge name: series}."""
    return split_gauges(read_timeseries(path))


@dataclass
class Grid:
    """An ESRI ASCII grid; `values[row][col]`, row 0 is the northern edge."""

    ncols: int
    nrows: int
    xll: float
    yll: float
    cellsize: float
    nodata: float
    values: list[list[float]]

    def valid(self) -> list[float]:
        return [v for row in self.values for v in row if v != self.nodata]


def read_grid(path: str | Path) -> Grid:
    header: dict[str, float] = {}
    values: list[float] = []
    with open(path) as fh:
        for line in fh:
            parts = line.split()
            if not parts:
                continue
            if parts[0][0].isalpha() and len(header) < 6:
                header[parts[0].lower()] = float(parts[1])
            else:
                values.extend(float(v) for v in parts)
    ncols, nrows = int(header["ncols"]), int(header["nrows"])
    if len(values) != ncols * nrows:
        raise ValueError(f"{path}: expected {ncols * nrows} values, found {len(values)}")
    rows = [values[i * ncols : (i + 1) * ncols] for i in range(nrows)]
    return Grid(
        ncols=ncols,
        nrows=nrows,
        xll=header.get("xllcorner", header.get("xllcenter", 0.0)),
        yll=header.get("yllcorner", header.get("yllcenter", 0.0)),
        cellsize=header["cellsize"],
        nodata=header.get("nodata_value", -9999.0),
        values=rows,
    )


def write_grid(path: str | Path, grid: Grid) -> None:
    with open(path, "w") as fh:
        fh.write(f"ncols         {grid.ncols}\n")
        fh.write(f"nrows         {grid.nrows}\n")
        fh.write(f"xllcorner     {grid.xll}\n")
        fh.write(f"yllcorner     {grid.yll}\n")
        fh.write(f"cellsize      {grid.cellsize:g}\n")
        fh.write(f"NODATA_value  {grid.nodata:g}\n")
        for row in grid.values:
            fh.write(" ".join(f"{v:.6g}" for v in row) + "\n")
