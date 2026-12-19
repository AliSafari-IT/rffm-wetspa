"""Synthetic catchments for tests and demonstrations.

`make_basin` writes a small but complete WetSpa input set: every parameter grid,
the travel-time grids for routing, Thiessen polygons and station series. The
catchment drains south: three subbasins side by side, each with a river running
north-south to the southern edge. Values are random but reproducible (`seed`) and
deliberately include the edge cases of the model: urban cells, cells without
depression storage, a water body without root zone and cells near saturation.
"""

from __future__ import annotations

import math
import random
from dataclasses import dataclass
from datetime import datetime, timedelta
from pathlib import Path

from rffm_wetspa.config import Parameters, WetSpaConfig
from rffm_wetspa.results import Grid, write_grid

NODATA = -9999.0


@dataclass
class SyntheticBasin:
    root: Path
    config: WetSpaConfig
    nrows: int
    ncols: int
    nsteps: int


def _grid(nrows: int, ncols: int, values: list[list[float]], cellsize: float) -> Grid:
    return Grid(ncols, nrows, 150000.0, 200000.0, cellsize, NODATA, values)


def make_basin(
    root: str | Path,
    nrows: int = 18,
    ncols: int = 24,
    nsteps: int = 200,
    dt_hours: int = 24,
    snow: bool = False,
    seed: int = 7,
    start: datetime = datetime(2001, 10, 1),
    cellsize: float = 100.0,
) -> SyntheticBasin:
    """Write a synthetic catchment under `root` and return a ready-to-run config."""
    rnd = random.Random(seed)
    root = Path(root).resolve()
    gdir = root / "grids"
    gdir.mkdir(parents=True, exist_ok=True)
    nsubs = 3
    width = ncols // nsubs

    def blank() -> list[list[float]]:
        return [[NODATA] * ncols for _ in range(nrows)]

    g = {
        name: blank()
        for name in (
            "watershed runoff_co fieldcap porosity conductivity poreindex depression interc_max "
            "interc_min residual rootdepth slope wiltingpoint thiessen_p thiessen_e thiessen_t "
            "elevation link t0_h delta_h t0_s delta_s moisture"
        ).split()
    }
    centre = [s * width + width // 2 for s in range(nsubs)]
    for r in range(nrows):
        for c in range(ncols):
            # catchment = rows 1..nrows-1, trimmed corners
            if r == 0 or (r < 3 and (c < 2 or c > ncols - 3)) or c >= nsubs * width:
                continue
            sub = min(c // width, nsubs - 1) + 1
            g["watershed"][r][c] = sub
            dist_river = abs(c - centre[sub - 1])
            dist_outlet = (nrows - 1 - r) + dist_river
            elev = 50.0 + 4.0 * (nrows - r) + 1.5 * dist_river + rnd.uniform(0, 1)
            g["elevation"][r][c] = elev
            slope_pct = 2.0 + 6.0 * dist_river / width + rnd.uniform(0, 3)
            g["slope"][r][c] = slope_pct

            kind = rnd.random()
            urban = kind < 0.08
            water = (r, c) == (nrows - 2, centre[0])
            sandy = c % 7 < 3
            g["porosity"][r][c] = 0.40 if sandy else 0.46
            g["fieldcap"][r][c] = 0.17 if sandy else 0.31
            g["wiltingpoint"][r][c] = 0.07 if sandy else 0.15
            g["residual"][r][c] = 0.03 if sandy else 0.06
            g["conductivity"][r][c] = 21.0 if sandy else 3.4  # mm/h
            g["poreindex"][r][c] = 4.6 if sandy else 6.0
            g["rootdepth"][r][c] = 0.0 if water else rnd.choice([0.4, 0.6, 1.0])
            if urban:
                g["runoff_co"][r][c] = round(rnd.uniform(0.6, 0.9), 3)
                g["interc_max"][r][c] = 0.0
                g["interc_min"][r][c] = 0.0
                g["depression"][r][c] = 0.05
            else:
                g["runoff_co"][r][c] = 1.0 if water else round(rnd.uniform(0.1, 0.5), 3)
                g["interc_max"][r][c] = round(rnd.uniform(0.5, 2.5), 3)
                g["interc_min"][r][c] = round(rnd.uniform(0.05, 0.4), 3)
                g["depression"][r][c] = 0.0 if kind > 0.92 else round(rnd.uniform(0.5, 4.0), 3)
            g["thiessen_p"][r][c] = 1 if c < ncols // 2 else 2
            g["thiessen_e"][r][c] = 1
            g["thiessen_t"][r][c] = 1 if r < nrows // 2 else 2
            g["moisture"][r][c] = round(rnd.uniform(0.5, 0.8), 3)
            # travel times (h): to the outlet and to the subbasin river
            g["t0_h"][r][c] = round(1.5 + 2.2 * dist_outlet + rnd.uniform(0, 1), 3)
            g["delta_h"][r][c] = round(0.6 + 0.35 * g["t0_h"][r][c], 3)
            g["t0_s"][r][c] = round(0.4 + 1.1 * dist_river + rnd.uniform(0, 0.5), 3)
            g["delta_s"][r][c] = round(0.3 + 0.35 * g["t0_s"][r][c], 3)
            # Rivers are three cells wide so that the river network is not tiny compared with
            # the travel times (the legacy model caps cell IUHs at the number of river cells).
            if dist_river <= 1:
                g["link"][r][c] = sub

    for name, values in g.items():
        write_grid(gdir / f"{name}.asc", _grid(nrows, ncols, values, cellsize))

    # ---- station series -------------------------------------------------------------
    step = timedelta(hours=dt_hours)
    times = [start + i * step for i in range(nsteps)]
    per_day = 24 / dt_hours

    def write_series(name: str, columns: list[list[float]], header: str = "") -> Path:
        path = root / name
        with open(path, "w") as fh:
            ncol = len(columns)
            fh.write(
                header or ("year\tmonth\tday\thour\t" + "\t".join(map(str, range(1, ncol + 1))))
            )
            fh.write("\n")
            for i, t in enumerate(times):
                vals = "\t".join(f"{col[i]:.3f}" for col in columns)
                fh.write(f"{t.year}\t{t.month}\t{t.day}\t{t.hour}\t{vals}\n")
        return path

    storm = 0.0
    p1, p2 = [], []
    for _ in times:
        if rnd.random() < 0.25 / per_day:
            storm = rnd.expovariate(1 / 15.0) / per_day
        else:
            storm *= 0.4
        p1.append(storm if storm > 0.05 else 0.0)
        p2.append(max(0.0, (storm * rnd.uniform(0.7, 1.3)) if storm > 0.05 else 0.0))
    pet = [
        max(
            0.0, (2.5 + 2.0 * math.sin(2 * math.pi * (t.timetuple().tm_yday - 100) / 365)) / per_day
        )
        for t in times
    ]
    t_base = [
        5.0 + 10.0 * math.sin(2 * math.pi * (t.timetuple().tm_yday - 110) / 365) for t in times
    ]
    temp1 = [v + rnd.uniform(-3, 3) for v in t_base]
    temp2 = [v - 2.0 + rnd.uniform(-3, 3) for v in t_base]
    precip = write_series("P.txt", [p1, p2])
    pet_file = write_series("PET.txt", [pet])
    temp_file = write_series("T.txt", [temp1, temp2])
    qobs = [0.4 + 0.02 * sum(p1[max(0, i - 5) : i + 1]) for i in range(nsteps)]
    q_file = write_series("Q.txt", [qobs], header="year\tmonth\tday\thour\tq")

    params = Parameters(
        ki=1.6,
        kg=0.012,
        k_ss=0.95,
        k_ep=1.1,
        g0=20.0,
        g_max=300.0,
        k_run=2.5,
        p_max=60.0 / per_day,
        gws_exp=1.0,
        **({"t0": 0.0, "k_snow": 3.0, "k_rain": 0.02} if snow else {}),
    )
    end = times[-1]
    cfg = WetSpaConfig(
        title=f"synthetic-{nrows}x{ncols}-dt{dt_hours}",
        grid_dir=gdir,
        precip_file=precip,
        pet_file=pet_file,
        temp_file=temp_file if snow else None,
        obs_discharge_file=q_file,
        output_dir=root / "output",
        dt_hours=dt_hours,
        parameters=params,
        quiet=True,
        maps=[
            {"variable": "runoff", "start": times[0], "end": end},
            {"variable": "moisture", "start": times[len(times) // 2], "end": end},
            {"variable": "evapotranspiration", "start": times[0], "end": end},
        ],
    )
    cfg.save(root / "config.json")
    return SyntheticBasin(root=root, config=cfg, nrows=nrows, ncols=ncols, nsteps=nsteps)
