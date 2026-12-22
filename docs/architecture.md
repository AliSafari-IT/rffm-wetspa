# Architecture

WetSpa is a **distributed hydrological (rainfall-runoff) model**. In the RFFM Platform it
turns rainfall, evapotranspiration and temperature over a catchment into river
discharge hydrographs, plus maps of runoff, recharge, soil moisture and ET. Those
hydrographs are the upstream boundary conditions of the hydraulic models
(HEC-RAS, LISFLOOD-FP) run by `rffm-simulation-engine`.

```
            rffm-data-pipeline                       rffm-backend-api
  DEM, soil, land use, stations ──► WetSpa grids     scenario: parameters,
  P / PET / T series            ──► station tables   periods, routing, maps
                     │                                        │
                     ▼                                        ▼
               ┌──────────────────── rffm-wetspa ─────────────────────┐
               │  rffm_wetspa (Python)                                │
               │   WetSpaConfig ─► config.nml ─► wetspa (Fortran) ─┐  │
               │   results / metrics ◄── discharge.csv, balance.csv ┘ │
               └──────────────────────────────────────────────────────┘
                     │ hydrographs                         │ maps, metrics
                     ▼                                     ▼
        rffm-simulation-engine (boundary conditions)   rffm-frontend-ui
```

## Layout

| Path | Contents |
|---|---|
| `core/src/wetspa_kinds.f90` | Kinds and constants |
| `core/src/wetspa_processes.f90` | Cell processes: one `pure`-style step per cell, no I/O, no globals |
| `core/src/wetspa_iuh.f90` | Unit hydrographs (cell and river) |
| `core/src/wetspa_network.f90` | River network topology from `link` and `t0_h` (for gauges) |
| `core/src/wetspa_calendar.f90` | Day of year (Gregorian, or legacy rule) |
| `core/src/wetspa_io.f90` | ESRI ASCII grids, station tables, file helpers |
| `core/src/wetspa_gridded.f90` | Gridded forcing: the file format, and which forcing cell lies under each model cell |
| `core/src/wetspa_config.f90` | Namelist configuration and validation |
| `core/src/wetspa_model.f90` | Driver: load, cell loop, groundwater and routing, outputs |
| `core/app/main.f90` | `wetspa <config.nml>` (non-interactive, exit code 0/1/2) |
| `core/test/` | Fortran unit tests (`ctest`) |
| `python/src/rffm_wetspa/` | Config model, runner, readers, metrics, legacy importer, synthetic basins, CLI |
| `tools/legacy_harness/` | Regression against the legacy code |
| `legacy/` | Original code and data, unchanged |

## Data flow inside the core

1. **Load** (`load_cells`): read every grid, convert soil properties to mm over the root
   depth and conductivity to mm per time step, select active cells, and pack them
   (row-major order) into arrays of `cell_params_t`. Grids are then freed.
2. **Unit hydrographs**: one cell IUH per active cell (from `t0_h/delta_h` for routing
   `outlet`, `t0_s/delta_s` for `river`) and one river IUH per stream link.
3. **Forcing** (`load_forcing`): station tables; each cell reads its station through the
   Thiessen codes, or forcing grids. The forcing cells over the catchment then take the
   place of the stations, and the rest of the model does not change (see io-spec.md,
   [Gridded forcing](io-spec.md#gridded-forcing)). Step 0 is a warm-up step without forcing (legacy convention).
4. **Cell loop**: for each cell, for each step: `cell_step` → route surface runoff and
   interflow with the cell IUH → accumulate catchment and subbasin series and maps.
5. **Groundwater and river routing**: per step and subbasin, reservoir outflow and
   evaporation, routed with the river IUH (and, for `river` routing, the subbasin
   surface runoff and interflow).
6. **Gauges** (optional, `routing = river`): the subbasin flows are also routed to each
   gauge with unit hydrographs built from travel times to the gauge (see io-spec.md).
7. **Outputs**: `discharge.csv`, `balance.csv`, `gauges.csv`, `maps/*.asc`, `run.json`.

The cell loop is the hot spot (cells × steps). Cells are independent apart from the
legacy carry-over values, so the loop can be parallelised over cells (OpenMP) in the
corrected mode; that is tracked as a follow-up.

## Two modes

| | `legacy_compat = .false.` (default) | `legacy_compat = .true.` |
|---|---|---|
| Purpose | Production runs in RFFM | Reproduce published / calibrated legacy results |
| Defects of [legacy-review.md](legacy-review.md) | Fixed (9 and 20 per #2) | Reproduced |
| Water balance | Closes per cell (unit-tested) | As legacy |
| Verified by | Unit tests, end-to-end tests | Regression against the legacy binary |

Parameters calibrated with the legacy model should be re-checked (and, if needed,
recalibrated) before being used in the corrected mode.

## Semi-distributed model

`model = 'semi'` (#3) lumps each subbasin into one store. It is the first step of the
calibration workflow decided in #17: about as many times faster than the distributed
model as a subbasin has cells, so wide parameter ranges can be searched before the
distributed model is calibrated within the narrowed ranges.

**Corrected mode** runs the distributed machinery on an aggregated grid, so a
parameter means the same in both variants:

* one cell per subbasin, with the plain mean of the converted parameters of its
  active cells (soil stores in mm, conductivity per step, k_imp);
* forcing per subbasin: station series weighted by the share of the subbasin's cells
  in each Thiessen polygon;
* the subbasin IUH: the cell IUHs weighted by runoff coefficient and normalised (to
  the basin outlet for `outlet` routing, to the subbasin river for `river` routing);
* the subbasin cell stands for its cell count in the routed area, the catchment
  averages and the groundwater recharge, so groundwater reservoirs, river routing and
  gauges are those of the distributed model;
* maps: the subbasin value is painted on all its cells.

Soil evaporation comes from the pervious part only, es·(1 − k_imp), as in the legacy
semi-distributed program; in corrected mode this also applies to distributed cells
with k_imp > 0 that are not urban.

**Legacy mode** reproduces the legacy chain `Mean_SP.f90` → `RelDir_VMM_Subbasins_P_PET_T.f90`
→ `WetSpa_SemiDist.f90` (module `wetspa_semi`), including what differs from the
corrected mode:

| | Legacy semi-distributed | Corrected semi-distributed |
|---|---|---|
| Mean parameters | Raw grids, single precision, rounded as in `Mean_SP.txt`; all cells with a runoff coefficient ≥ 0 | Converted parameters of the active cells, double precision |
| Impervious fraction | Share of urban cells × one catchment value (urban cell with the lowest runoff coefficient) | Mean k_imp of the cells (per-cell rule of #2) |
| Interflow, groundwater | Ki and Kg scaled per subbasin by (S/S̄)² and (S/S̄)^GWS_Exp; linear reservoir | Distributed rules: Kg scaled by slope, reservoir exponent GWS_Exp |
| Initial soil moisture (k_ss < 0) | Sum (not mean) of `moisture.asc` over the subbasin | Mean |
| Gauges, maps | None | As distributed |

GWS_Exp therefore means different things: a slope-scaling exponent in the legacy
semi-distributed model, the reservoir exponent everywhere else. Parameters from legacy
semi-distributed calibrations should be re-checked before use.

## Model options (decided in #17)

These options are offered when WetSpa is picked in the platform's model selector
(see the README roadmap, stage 1).

| Option | Decision |
|---|---|
| Variants | **Both** (`model = 'semi'` or `'distributed'`). Semi-distributed (subbasin-lumped, #3, implemented) and fully distributed. They are used as a two-step calibration workflow: calibrate the fast semi-distributed model first to narrow the parameter ranges, then calibrate the fully distributed model within those ranges (#4). Calibrating the distributed model from wide ranges takes far longer |
| Mode | **Corrected** is the only mode in the UI. `legacy_compat` stays available through the API and CLI to reproduce old studies, and for the regression tests |
| Routing | **`river`** is the default, so gauges and nested evaluation work without extra steps; `outlet` remains selectable |
| Optional schemes | Antecedent runoff (#8) and Boussinesq recession (#9) are **hidden in the UI** and marked experimental in the API/CLI until the stage-5 evaluation on the test basins shows they improve results |
| Time step | Hourly for flood events and small basins, daily for long-term water balance; both offered |
| k_imp (defect 20) | Corrected mode: **per cell**, from an imperviousness grid when given, else from the land-use table. Legacy mode keeps the running maximum (#2, implemented) |
| IUH length (defect 9) | Corrected mode: **no cap**; each IUH is cut where 99.9 % of its volume has arrived and rescaled to 1, so no water is lost. Legacy mode keeps the cap (#2, implemented) |

## Extending the model

* **A new process or equation**: add it to `wetspa_processes.f90` as a separate
  procedure called from `cell_step`, with a parameter in `global_params_t` or
  `cell_params_t`, a switch in the namelist, and a unit test. Keep the legacy path as
  the default until the change is reviewed.
* **New inputs**: add a reader in `wetspa_io.f90` and a source in `load_forcing`; the cell
  loop only sees `rain`, `pet` and `temp` per cell and step. Another format for gridded
  forcing (e.g. NetCDF) only touches `open_gridded` and `read_gridded` in
  `wetspa_gridded.f90`.
* **New outputs**: accumulate in the cell or groundwater loop and write in
  `write_outputs`; add the column to [io-spec.md](io-spec.md) and the Python readers.
