"""Synthetic catchments for tests and demonstrations.

`make_basin` writes a small but complete WetSpa input set: every parameter grid,
the travel-time grids for routing, Thiessen polygons and station series. With
`layout="parallel"` (default) the catchment drains south through three subbasins side
by side, each with a river running to the southern edge. With `layout="nested"` two
tributary subbasins in the north (1 west, 2 east) drain into subbasin 3 in the south,
whose river collects them and leaves at the middle of the southern edge, so gauges at
the outlets of 1, 2 and 3 are nested. Values are random but reproducible (`seed`) and
deliberately include the edge cases of the model: urban cells, cells without
depression storage, a water body without root zone and cells near saturation.
"""

from __future__ import annotations

import math
import random
from dataclasses import dataclass
from datetime import datetime, timedelta
from pathlib import Path
from typing import Literal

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
    layout: Literal["parallel", "nested"] = "parallel",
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
    # nested layout: tributary rivers at columns cw and ce, collector along row rb,
    # main river down column mid
    rb, mid, cw, ce = nrows // 2, ncols // 2, ncols // 4, (3 * ncols) // 4
    water_cell = (nrows - 2, centre[0] if layout == "parallel" else mid - 2)

    def place(r: int, c: int) -> tuple[int, int, int, bool]:
        """Subbasin, distance to its river, flow distance to the outlet, river cell."""
        if layout == "parallel":
            sub = min(c // width, nsubs - 1) + 1
            dist_river = abs(c - centre[sub - 1])
            # Rivers are three cells wide so that the river network is not tiny compared
            # with the travel times (the legacy model caps cell IUHs at the number of
            # river cells).
            return sub, dist_river, (nrows - 1 - r) + dist_river, dist_river <= 1
        main = nrows - 1 - rb  # length of the main river below the collector
        if r < rb:
            sub, col = (1, cw) if c < mid else (2, ce)
            dist_river = abs(c - col)
            return sub, dist_river, dist_river + (rb - r) + abs(col - mid) + main, c == col
        on_collector = r == rb and cw <= c <= ce
        dist_river = 0 if on_collector else abs(c - mid)
        if on_collector:
            return 3, 0, abs(c - mid) + main, True
        return 3, dist_river, dist_river + (nrows - 1 - r), c == mid

    for r in range(nrows):
        for c in range(ncols):
            # catchment = rows 1..nrows-1, trimmed corners
            if r == 0 or (r < 3 and (c < 2 or c > ncols - 3)) or c >= nsubs * width:
                continue
            sub, dist_river, dist_outlet, is_river = place(r, c)
            g["watershed"][r][c] = sub
            elev = 50.0 + 4.0 * (nrows - r) + 1.5 * dist_river + rnd.uniform(0, 1)
            g["elevation"][r][c] = elev
            slope_pct = 2.0 + 6.0 * dist_river / width + rnd.uniform(0, 3)
            g["slope"][r][c] = slope_pct

            kind = rnd.random()
            urban = kind < 0.08
            water = (r, c) == water_cell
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
            if is_river:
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
        title=f"synthetic-{layout}-{nrows}x{ncols}-dt{dt_hours}",
        grid_dir=gdir,
        precip_file=precip,
        pet_file=pet_file,
        temp_file=temp_file if snow else None,
        obs_discharge_file=q_file,
        output_dir=root / "output",
        dt_hours=dt_hours,
        routing="river" if layout == "nested" else "outlet",
        gauges=(
            [
                {"name": "west", "subbasin": 1},
                {"name": "east", "subbasin": 2},
                {"name": "outlet", "subbasin": 3, "obs_file": q_file},
            ]
            if layout == "nested"
            else []
        ),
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


def make_basin_folder(
    root: str | Path, nsteps: int = 730, dt_hours: int = 24, seed: int = 7
) -> Path:
    """A synthetic basin in the standard layout (parameterization.md), for reference runs.

    ``run/`` holds the grids, tables and ``wetspa.json`` with relative paths, as
    ``rffm-maps package`` writes them, and ``scenarios/`` two scenarios that extend it:
    ``semi`` (the semi-distributed model) and ``dry`` (PET raised by 20 %).
    """
    root = Path(root).resolve()
    run_dir = root / "run"
    basin = make_basin(run_dir, nsteps=nsteps, dt_hours=dt_hours, seed=seed, layout="nested")
    cfg = basin.config

    def rel(p: Path | None) -> Path | None:
        return None if p is None else Path(p).resolve().relative_to(run_dir)

    cfg = cfg.model_copy(
        update={
            "title": "synthetic",
            "grid_dir": rel(cfg.grid_dir),
            "precip_file": rel(cfg.precip_file),
            "pet_file": rel(cfg.pet_file),
            "temp_file": rel(cfg.temp_file),
            "obs_discharge_file": rel(cfg.obs_discharge_file),
            "output_dir": Path("output"),
            "maps": [],
            "gauges": [g.model_copy(update={"obs_file": rel(g.obs_file)}) for g in cfg.gauges],
        }
    )
    cfg.save(run_dir / "wetspa.json")
    (run_dir / "config.json").unlink(missing_ok=True)
    scenarios = root / "scenarios"
    scenarios.mkdir(parents=True, exist_ok=True)
    base = "../run/wetspa.json"
    (scenarios / "semi.json").write_text(f'{{"extends": "{base}", "model": "semi"}}\n')
    k_ep = round(cfg.parameters.k_ep * 1.2, 6)
    (scenarios / "dry.json").write_text(
        f'{{"extends": "{base}", "parameters": {{"k_ep": {k_ep}}}}}\n'
    )
    return root
