# rffm-wetspa

**WetSpa** (*Water and Energy Transfer between Soil, Plants and Atmosphere*) is a
grid-based distributed hydrological model. It turns rainfall, potential
evapotranspiration and temperature over a catchment into river discharge, together with
maps of runoff, recharge, soil moisture and evapotranspiration.

This repository holds the model as used by the **RFFM (River Flow & Flood Modelling)
Platform**, where WetSpa provides the inflow hydrographs that drive the hydraulic flood
models. It has three parts:

| Part | What it is |
|---|---|
| [`core/`](core) | The model: modern Fortran 2008, no interactive prompts, runs on Linux, macOS and Windows |
| [`python/`](python) | `rffm_wetspa`: a typed configuration, a runner, output readers, metrics, and a legacy-project importer |
| [`legacy/`](legacy) | The original WetSpa code and data, kept unchanged for reference |

The new core reproduces the original fully distributed model exactly when
`legacy_compat` is on. By default it also fixes defects found in the original code
(see [docs/legacy-review.md](docs/legacy-review.md)).

## Quick start

Build the model, then run it on a small synthetic catchment:

```bash
cmake -S core -B build -DCMAKE_BUILD_TYPE=Release && cmake --build build -j && ctest --test-dir build
```

```bash
pip install -e "python[dev]"
```

```bash
rffm-wetspa synthetic demo && rffm-wetspa run demo/config.json
```

Outputs go to `demo/output/` (`discharge.csv`, `balance.csv`, `maps/`, `run.json`).
`rffm-wetspa run` finds the executable in `build/`, on `PATH`, or through
`RFFM_WETSPA_BIN`.

To run an existing WetSpa project (`ArcView/ASCii` + `Model/Input`):

```bash
rffm-wetspa import-legacy path/to/project -o project.json
```

```bash
rffm-wetspa run project.json
```

From Python:

```python
from rffm_wetspa import WetSpaConfig, run

cfg = WetSpaConfig.load("project.json")
result = run(cfg.model_copy(update={"dt_hours": 24, "routing": "river"}))
print(result.summary["runtime_seconds"], max(result.discharge["q_m3s"]))
```

With Docker (no local compiler needed):

```bash
docker build -t rffm-wetspa . && docker run --rm -v "$PWD/demo:/data" rffm-wetspa rffm-wetspa run /data/config.json
```

## Documentation

* [docs/architecture.md](docs/architecture.md): processes, code layout, data flow, how to extend the model.
* [docs/io-spec.md](docs/io-spec.md): configuration, input grids and tables, outputs (the contract with the platform).
* [docs/legacy-review.md](docs/legacy-review.md): review of the original code and the defects found.
* [docs/benchmarks.md](docs/benchmarks.md): run time and fit on a full-size test basin.
* [docs/science-roadmap.md](docs/science-roadmap.md): plan for calibration, high-flow and baseflow improvements and DMIP2 validation, from the WetSpa DMIP2 studies.
* [python/README.md](python/README.md): the Python API.

## Development

| Check | Command |
|---|---|
| Fortran unit tests | `ctest --test-dir build --output-on-failure` |
| Python lint and tests | `cd python && ruff check . ../tools && pytest` |
| Regression against the legacy model (needs `gfortran`) | `python tools/legacy_harness/run_regression.py --wetspa build/wetspa` |

CI runs all of them on every pull request. Work on a branch and open a pull request to
`master`; keep `legacy_compat` results identical to the legacy model unless a change is
reviewed as a deliberate model change.
