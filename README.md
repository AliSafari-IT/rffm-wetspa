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

## Project roadmap

The RFFM Platform is built **model first**. Each stage builds on the one before it, and
the user interface comes last: it presents results of a model that has been set up,
calibrated and evaluated, rather than being the starting point. The finished frontend will
be deployed to **[rffm.cloud](https://rffm.cloud)** on our VPS.

Progress is tracked on the
[RFFM Platform Roadmap](https://github.com/users/AliSafari-IT/projects/13) board, where every
issue of the five repositories has a **Stage** (1–8 below) next to its Priority and
Status. The time-based milestones (Phase 1–4) say *when*; the stages say *in which
order*.

| Stage | Goal | Key issues |
|---|---|---|
| **1. Model selection** | The platform's model selector offers WetSpa as its first model; fix the version and options it offers | ✓ [#16](https://github.com/AliSafari-IT/rffm-wetspa/issues/16) why WetSpa · [#17](https://github.com/AliSafari-IT/rffm-wetspa/issues/17) WetSpa options · [engine#7](https://github.com/AliSafari-IT/rffm-simulation-engine/issues/7) model registry · [#2](https://github.com/AliSafari-IT/rffm-wetspa/issues/2), [#3](https://github.com/AliSafari-IT/rffm-wetspa/issues/3) · hydraulic solvers [engine#1](https://github.com/AliSafari-IT/rffm-simulation-engine/issues/1) |
| **2. Data preparation** | Climate data and terrain raster maps, quality-controlled and aligned | [pipeline#8](https://github.com/AliSafari-IT/rffm-data-pipeline/issues/8) dataset inventory · [pipeline#9](https://github.com/AliSafari-IT/rffm-data-pipeline/issues/9) QA/QC and alignment · [pipeline#6](https://github.com/AliSafari-IT/rffm-data-pipeline/issues/6) terrain rasters and WetSpa grids · [pipeline#7](https://github.com/AliSafari-IT/rffm-data-pipeline/issues/7) DMIP2 data · [#7](https://github.com/AliSafari-IT/rffm-wetspa/issues/7) gridded rainfall · [pipeline#20](https://github.com/AliSafari-IT/rffm-data-pipeline/issues/20) water balance · [pipeline#21](https://github.com/AliSafari-IT/rffm-data-pipeline/issues/21) readiness check · [pipeline#22](https://github.com/AliSafari-IT/rffm-data-pipeline/issues/22) model package · [pipeline#23](https://github.com/AliSafari-IT/rffm-data-pipeline/issues/23) grid check · [pipeline#24](https://github.com/AliSafari-IT/rffm-data-pipeline/issues/24) IDW |
| **3. Model setup** | Parameterization, scripted runs, first calibration | [#18](https://github.com/AliSafari-IT/rffm-wetspa/issues/18) parameterization · [#19](https://github.com/AliSafari-IT/rffm-wetspa/issues/19) reference runs · [#4](https://github.com/AliSafari-IT/rffm-wetspa/issues/4) calibration tooling · [#20](https://github.com/AliSafari-IT/rffm-wetspa/issues/20) calibrate project1 · [#10](https://github.com/AliSafari-IT/rffm-wetspa/issues/10) DMIP2 testbed · [#6](https://github.com/AliSafari-IT/rffm-wetspa/issues/6) gauges · [#8](https://github.com/AliSafari-IT/rffm-wetspa/issues/8), [#9](https://github.com/AliSafari-IT/rffm-wetspa/issues/9) optional schemes · [#31](https://github.com/AliSafari-IT/rffm-wetspa/issues/31) temperature lapse rate |
| **4. Model execution** | Scenario runs, job orchestration, performance | [engine#2](https://github.com/AliSafari-IT/rffm-simulation-engine/issues/2), [engine#3](https://github.com/AliSafari-IT/rffm-simulation-engine/issues/3), [engine#6](https://github.com/AliSafari-IT/rffm-simulation-engine/issues/6) · [api#1](https://github.com/AliSafari-IT/rffm-backend-api/issues/1), [api#3](https://github.com/AliSafari-IT/rffm-backend-api/issues/3), [api#6](https://github.com/AliSafari-IT/rffm-backend-api/issues/6), [api#7](https://github.com/AliSafari-IT/rffm-backend-api/issues/7) project workspace · [#5](https://github.com/AliSafari-IT/rffm-wetspa/issues/5) performance |
| **5. Results evaluation** | Criteria, validation against observations, uncertainty | [#21](https://github.com/AliSafari-IT/rffm-wetspa/issues/21) criteria · [#11](https://github.com/AliSafari-IT/rffm-wetspa/issues/11) nested validation · [#12](https://github.com/AliSafari-IT/rffm-wetspa/issues/12) events · [#13](https://github.com/AliSafari-IT/rffm-wetspa/issues/13) uncertainty · [#14](https://github.com/AliSafari-IT/rffm-wetspa/issues/14) benchmark |
| **6. Visualization** | Dashboard with map, chart and scenario views | [ui#2](https://github.com/AliSafari-IT/rffm-frontend-ui/issues/2) wireframes · [ui#3](https://github.com/AliSafari-IT/rffm-frontend-ui/issues/3) maps · [ui#6](https://github.com/AliSafari-IT/rffm-frontend-ui/issues/6) charts · [ui#7](https://github.com/AliSafari-IT/rffm-frontend-ui/issues/7) scenario comparison · [ui#19](https://github.com/AliSafari-IT/rffm-frontend-ui/issues/19) project workspace · [api#4](https://github.com/AliSafari-IT/rffm-backend-api/issues/4) result services · [#15](https://github.com/AliSafari-IT/rffm-wetspa/issues/15) NetCDF/COG |
| **7. Reporting** | Findings, project report, journal manuscript | [#22](https://github.com/AliSafari-IT/rffm-wetspa/issues/22) · [#23](https://github.com/AliSafari-IT/rffm-wetspa/issues/23) · [#24](https://github.com/AliSafari-IT/rffm-wetspa/issues/24) |
| **8. Sharing** | Website with results explorer at rffm.cloud, posts, presentations | [ui#8](https://github.com/AliSafari-IT/rffm-frontend-ui/issues/8) rffm.cloud · [#25](https://github.com/AliSafari-IT/rffm-wetspa/issues/25) · [#26](https://github.com/AliSafari-IT/rffm-wetspa/issues/26) |

**Working rules**

* Take issues in stage order. A later-stage issue starts early only when an earlier stage
  needs it; for example, the gauge outputs (#6) were needed to set up and evaluate the
  DMIP2 basins.
* Each stage ends with a short review of its findings. Priorities of the next stages are
  adjusted on the board before work on them starts.
* Model changes (stages 3 and 5) must keep the legacy regression green and are judged on
  the test basins with the stage-5 criteria before they become defaults.

The scientific background of stages 3–5 is in
[docs/science-roadmap.md](docs/science-roadmap.md).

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

Pack a finished run into one file for the results explorer on the website (observed
discharge stays out unless you add `--include-observed`):

```bash
rffm-wetspa bundle demo/config.json -o results.json
```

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
* [docs/parameterization.md](docs/parameterization.md): distributed lookup tables, global parameters (a-priori values, ranges, which are calibrated) and the basin and scenario configuration layout.
* [docs/reference-runs.md](docs/reference-runs.md): one command per test basin that runs the model, records inputs, configuration and model version, scores the fit, and compares it with a regression baseline.
* [docs/dmip2.md](docs/dmip2.md): the DMIP2 testbed: the model with the published WetSpa parameters against the 2014 paper, with a report page.
* [docs/acceptance-criteria.md](docs/acceptance-criteria.md): the scores a model must reach, for flood forecasting and for water balance, with the [evaluation report template](docs/evaluation-report-template.md).
* [docs/benchmarks.md](docs/benchmarks.md): run time and fit on a full-size test basin.
* [docs/calibration.md](docs/calibration.md): automatic calibration of the semi- or fully distributed model: PEST-style GML, DDS, SCE-UA, differential evolution and Latin hypercube, the Box-Cox + ARIMA objective, and comparing methods; Morris sensitivity analysis and the one-command `calibrate-basin` workflow (reference, sensitivity, calibration, validation report) with `tools/calibrate_project1.sh`.
* [docs/science-roadmap.md](docs/science-roadmap.md): plan for calibration, high-flow and baseflow improvements and DMIP2 validation, from the WetSpa DMIP2 studies.
* [docs/references/](docs/references/README.md): papers behind the model and its calibration, with summaries.
* [python/README.md](python/README.md): the Python API.

## Development

| Check | Command |
|---|---|
| Fortran unit tests | `ctest --test-dir build --output-on-failure` |
| Python lint and tests | `cd python && ruff check . ../tools && pytest` |
| Regression against the legacy model (needs `gfortran`) | `python tools/legacy_harness/run_regression.py --wetspa build/wetspa`, and with `--model semi` for the semi-distributed model |

CI runs all of them on every pull request. Work on a branch and open a pull request to
`master`; keep `legacy_compat` results identical to the legacy model unless a change is
reviewed as a deliberate model change.
