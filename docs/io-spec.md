# Input / output specification

This is the contract between WetSpa and the rest of the RFFM Platform:
`rffm-data-pipeline` produces the inputs, `rffm-backend-api` sets the configuration,
`rffm-simulation-engine` and `rffm-frontend-ui` consume the outputs.

## Configuration

JSON for the Python interface (`WetSpaConfig`), rendered to a Fortran namelist for the
executable. Relative paths in a JSON file are relative to that file.

```json
{
  "title": "dender-2021",
  "grid_dir": "grids",
  "precip_file": "P.txt",
  "pet_file": "PET.txt",
  "temp_file": "T.txt",
  "obs_discharge_file": "Q.txt",
  "output_dir": "output",
  "dt_hours": 24,
  "model": "distributed",
  "routing": "river",
  "legacy_compat": false,
  "parameters": {"ki": 1.55, "kg": 0.0131, "k_ss": 1.02, "k_ep": 1.18, "g0": 8.7,
                 "g_max": 390.3, "t0": 0.0, "k_snow": -1, "k_rain": 0, "k_run": 2.31,
                 "p_max": 500, "gws_exp": 1.0},
  "maps": [{"variable": "runoff", "start": "2001-01-01T00:00", "end": "2001-12-31T00:00"}],
  "gauges": [{"name": "tahlequah", "subbasin": 7, "obs_file": "Q_talo2.txt"},
             {"name": "watts", "subbasin": 4}]
}
```

| Key | Meaning |
|---|---|
| `dt_hours` | Model time step, whole hours ≥ 1; must match the station tables |
| `model` | `distributed` (default): every grid cell. `semi`: one lumped store per subbasin, for fast first calibrations (see architecture.md, [Semi-distributed model](architecture.md#semi-distributed-model)). Same inputs and outputs; maps show each subbasin's value on its cells. With `legacy_compat` it has no gauges or maps |
| `routing` | `river` (default): cell IUH to the subbasin river, then river IUH; needed for gauges. `outlet`: cell IUH straight to the outlet (the original default; legacy projects keep their own choice when imported) |
| `runoff_scheme` | `original` (default): C·(θ/θs)^α. `antecedent`: once the antecedent effective rainfall CPe exceeds `m7`, pervious cells use 1 − exp(−PI/`m8`), PI in mm/h (science-roadmap.md, package 6). Not allowed with `legacy_compat` |
| `drainage_exponent` | Exponent of the unsaturated conductivity, for percolation and interflow. `table` (default): the value p of `poreindex.asc`, as the legacy model. `brooks_corey`: 3 + 2/B = 3 + 2p (thesis Eq. 3.6; see dmip2.md), which drains a soil near field capacity far less. Not allowed with `legacy_compat` |
| `legacy_compat` | Reproduce the legacy model exactly (see legacy-review.md) |
| `precip_grid_file`, `pet_grid_file`, `temp_grid_file` | Optional forcing grids, each instead of the station values and the Thiessen grid of that variable. See [Gridded forcing](#gridded-forcing). Not allowed with `legacy_compat` |
| `write_uh` | Also write `uh_cell.txt` and `uh_river.txt` |
| `quiet` | No progress messages on stdout |
| `gauges[]` | Discharge gauges, each at the outlet of a subbasin: `name` (letters, digits, `_`), `subbasin` (link id) and an optional `obs_file` (observed m³/s, station-table format, one column). Needs `routing: river`. See [Gauges](#gauges) |
| `maps[]` | `variable`: `runoff`, `interflow`, `recharge`, `evapotranspiration` (sums, mm) or `moisture` (mean relative saturation, -) over `start`..`end` |

### Global parameters

A-priori values, ranges per time step and the parameters calibrated by default are in
[parameterization.md](parameterization.md) (source: `rffm_wetspa.parameters`).

| Name | Unit | Meaning | Typical range (daily step) | Hourly step, where it differs |
|---|---|---|---|---|
| `ki` | - | Interflow scaling factor | 0.5 – 100 | 0.1 – 25 |
| `kg` | 1/step | Groundwater recession coefficient | 0.0001 – 0.1 | 0.000001 – 0.01 |
| `k_ss` | - | Initial soil moisture / field capacity; < 0 uses `moisture.asc` | 0.5 – 1.2 | |
| `k_ep` | - | PET correction factor | 0.5 – 1.5 | 0.75 – 1.25 |
| `g0` | mm | Initial groundwater storage | 0 – 200 | |
| `g_max` | mm | Maximum groundwater storage | 50 – 2000 | 50 – 300 |
| `t0` | °C | Snowmelt threshold temperature | -2 – 2 | |
| `k_snow` | mm/°C/day | Degree-day coefficient; < 0 disables snow | 1 – 6 | |
| `k_rain` | 1/°C/day | Rain-on-snow melt coefficient | 0 – 0.05 | |
| `k_run` | - | Runoff exponent at low rainfall intensity | 1 – 8 | 1 – 25 |
| `p_max` | mm/step | Intensity at which the exponent reaches 1 | 10 – 500 | 10 – 200 |
| `gws_exp` | - | Groundwater outflow exponent (1 = linear reservoir) | 1 – 2 | |
| `m7` | mm | CPe threshold, `antecedent` scheme only (required there) | 1 – 5 | |
| `m8` | mm/h | Rainfall-intensity scaling, `antecedent` scheme only (required there) | 0.02 – 500 | |
| `cpe_reset_hours` | h | CPe is emptied after this many hours without rain | 24 (default) | |

## Grids

ESRI ASCII grids (`.asc`), all with the same extent and cell size, in `grid_dir`. Names
are lower case (the legacy spellings, e.g. `FieldCap.asc`, are accepted). Cells outside
the catchment carry `NODATA_value` (or any negative value). Row 1 is the northern edge.

| File | Unit | Content | Produced from |
|---|---|---|---|
| `watershed.asc` | id | Subbasin id 1..N; ≤ 0 outside | DEM, outlet, stream network |
| `link.asc` | id | River-link id (= subbasin id) on river cells; ≤ 0 elsewhere | Stream network |
| `runoff_co.asc` | - | Potential runoff coefficient | Land use, soil, slope |
| `porosity.asc`, `fieldcap.asc`, `wiltingpoint.asc`, `residual.asc` | m³/m³ | Soil water contents | Soil texture |
| `conductivity.asc` | mm/h | Saturated hydraulic conductivity | Soil texture |
| `poreindex.asc` | - | Pore index p of the soil table, equal to 1/B (B: Brooks-Corey pore-size distribution index); see `drainage_exponent` | Soil texture |
| `rootdepth.asc` | m | Root depth (0: no soil store) | Land use |
| `interc_min.asc`, `interc_max.asc` | mm | Interception capacity range (0 max: urban/bare) | Land use (LAI) |
| `depression.asc` | mm | Depression storage capacity | Land use, slope |
| `slope.asc` | % | Terrain slope | DEM |
| `thiessen_p.asc`, `thiessen_e.asc`, `thiessen_t.asc` | id | Station column for P, PET, T (T only with snow); not needed for a variable with [gridded forcing](#gridded-forcing) | Station locations |
| `t0_h.asc`, `delta_h.asc` | h | Mean and std. dev. of travel time to the outlet | DEM, flow velocity |
| `t0_s.asc`, `delta_s.asc` | h | Same, to the subbasin river (routing `river`) | DEM, flow velocity |
| `moisture.asc` | - | Initial relative saturation (only when `k_ss < 0`) | Previous run / estimate |
| `imperviousness.asc` | - | Optional, corrected mode only: impervious fraction 0–1 per cell (not percent); nodata or < 0 falls back to the land-use table. Any cell with a value > 0 uses the impervious runoff formula | Imperviousness map, e.g. Copernicus HRL |

## Gauges

A gauge sits at the outlet of a subbasin and measures everything draining through it.
Delineate the subbasins at the gauge locations (the data pipeline uses the gauges as
pour points), so that each gauge is at the downstream end of its stream link.

The river network is derived from `link.asc` and `t0_h.asc`; no flow-direction grid is
needed. A link's outlet is its river cell with the smallest `t0_h`. The link drains into
the link of the neighbouring river cell (8 neighbours) with the smallest `t0_h` below
that of the outlet. This needs `t0_h` to decrease downstream along the rivers, as it
does when computed from flow paths. A cycle is reported as an error.

Each subbasin upstream of a gauge is routed to it with a river unit hydrograph built
from the travel times of its river cells to the gauge. These are the travel times to the
catchment outlet minus those of the gauge cell: the mean `t0_h` and the variance
`delta_h²` both accumulate along the flow path. A gauge on the outlet subbasin therefore
reproduces `discharge.csv` up to the travel time from that link's outlet to the
catchment edge.

## Station tables

Whitespace- or tab-separated text, one header line, then one row per time step:
`year month day hour v1 v2 ... vN`, where column `vk` is station `k` of the Thiessen
grid. P and PET in mm per time step, T in °C, observed discharge (one column) in m³/s;
negative observed values mean missing. The precipitation table defines the number of
steps; the other tables must have at least as many rows.

## Gridded forcing

Radar, reanalysis, NWP or interpolated fields can replace the stations, per variable
(#7): `precip_grid_file` and `pet_grid_file` in mm per time step, `temp_grid_file` in °C
(read only with snow). Variables without a grid file keep their station table.

```json
{"precip_file": "tables/P.txt", "precip_grid_file": "tables/P_idw.bsq", "pet_file": "tables/PET.txt"}
```

* **Time steps** always come from `precip_file`, because the grid files hold no dates.
  With `precip_grid_file` only its `year month day hour` columns are read. Each grid file
  must have exactly one band per row of that table, in the same order.
* **`pet_file`** and **`temp_file`** may be left out when their grid file is given. When
  both are given, the grid is used.
* **Format**: the ESRI band-sequential files `rffm-maps forcing` writes for `idw`:
  `<name>.bsq`, 32-bit little-endian floats, north row first, with `<name>.hdr` next to
  it (`NROWS`, `NCOLS`, `NBANDS`, `NBITS 32`, `PIXELTYPE FLOAT`, `BYTEORDER I`,
  `LAYOUT BSQ`, `ULXMAP`/`ULYMAP` = centre of the upper left cell, `XDIM`, `YDIM`,
  `NODATA`, optionally `SKIPBYTES`). GDAL and QGIS open them. NetCDF is not read.
* **Grid**: any cell size and extent that covers the catchment, in the coordinates of the
  model grids. Each model cell takes the value of the forcing cell its centre lies in,
  without interpolation. The header holds no coordinate system, so the model can only
  detect a mismatch when cells fall outside the forcing grid.
* **Checks**: the run stops when an active cell has no value (nodata, NaN) in any step,
  when precipitation or PET is negative, and when the file size does not match the header.
* **Semi-distributed model**: each subbasin gets the mean over its cells.
* **Size**: the distributed model keeps steps × forcing cells over the catchment × 8 bytes
  in memory per gridded variable, the file has steps × rows × columns × 4 bytes. Ten
  hourly years take 0.7 MB in memory per forcing cell: 70 MB for 100 radar cells, but
  35 GB for 50 000 model cells. Keep coarse products on their own grid.

`calibrate-basin --validation-suffix _2` also joins the grid files of the two periods
(`P.bsq` and `P_2.bsq`), and `reference` records their checksums.

## Outputs (in `output_dir`)

| File | Content |
|---|---|
| `discharge.csv` | `time, rain_mm, qs_m3s, qi_m3s, qg_m3s, q_m3s[, q_obs_m3s][, temp_c]`: catchment rainfall and outlet discharge (surface runoff, interflow, groundwater, total) |
| `balance.csv` | `time, rain_mm, interception_mm, soil_moisture_mm, infiltration_mm, et_mm, percolation_mm, surface_runoff_mm, interflow_mm, groundwater_flow_mm, total_runoff_mm, groundwater_storage_mm[, temp_c]`: catchment averages per step (storages are states) |
| `maps/<variable>_<n>.asc` | Requested maps, numbered per variable in configuration order |
| `gauges.csv` | With gauges: `time`, then per gauge `<name>_qs_m3s, <name>_qi_m3s, <name>_qg_m3s, <name>_q_m3s[, <name>_q_obs_m3s]` |
| `run.json` | Model version, variant (`distributed`/`semi`, the `model` key), grid cells, subbasins, steps, routing, runoff scheme, mode, NaN replacements, `flow_possible` (false when far more water left the catchment than fell as rain, so the parameters do not fit), runtime; with gauges also `downstream_subbasin` (receiving subbasin per subbasin, 0 = leaves the catchment) and `gauges` (name, subbasin, upstream subbasins, area in km²) |
| `uh_cell.txt`, `uh_river.txt` | Unit hydrographs (`write_uh`) |
| `config.nml`, `wetspa.log` | Exact configuration used and the console log (Python runner) |

`time` is ISO 8601 (`YYYY-MM-DDTHH:MM`), the end of the time step as given in the
input tables. Values are written with 15 significant digits.

## Results bundle

`rffm-wetspa bundle CONFIG -o results.json` packs a finished run into one small JSON file
that the results explorer of the website opens. It reads the files above and does not run
the model; it stops when they are missing or come from other settings than `CONFIG`.

The file is meant to be shared: it never holds local paths, and holds observed discharge
only with `--include-observed`. It does hold the run's `title` as the basin name, the
parameters and the scores. `--warmup-days N` leaves the first N days out of the scores.

| Key | Content |
|---|---|
| `format`, `schema` | `"rffm-results"` and `1`; `schema` changes only when a key is removed or changes meaning |
| `created`, `generator` | UTC time, and the package version that wrote the file |
| `basin` | `name` (the run's title), `cells`, `subbasins`, `area_km2` (null when the grids are not there) |
| `model` | `name`, `version`, `variant` (`distributed`/`semi`), `routing`, `runoff_scheme`, `drainage_exponent`, `legacy_compat` |
| `dt_hours` | Time step (h) |
| `parameters` | Global parameters of the run |
| `time` | `YYYY-MM-DDTHH:MM` per step, as in `discharge.csv` |
| `rain_mm` | Catchment rainfall per step |
| `discharge` | Outlet discharge per step (m³/s): `q_m3s` and its parts `qs_m3s`, `qi_m3s`, `qg_m3s`; with `--include-observed` also `q_obs_m3s` (null where missing) |
| `balance_mm` | Totals over the whole run: `rain_mm`, `et_mm`, `surface_runoff_mm`, `interflow_mm`, `groundwater_flow_mm` |
| `metrics` | null without usable observations, else `start` and `end` (the first and last scored step), `warmup_days` and `scores` (the measures of `rffm-wetspa evaluate`, for the outlet; null where undefined) |

Series have six significant digits. Gauges other than the outlet and maps are not included.

## Calibration bundle

`rffm-wetspa bundle-calibration FOLDER -o FILE` packs the output folder of a finished
`calibrate-basin` into one JSON file. It does not run the model. It stops when the last
calibration in the folder did not finish. Like a results bundle it never holds local
paths, and holds observed discharge only with `--include-observed`.

| Key | Content |
|---|---|
| `format`, `schema` | `"rffm-calibration"` and `1`; `schema` changes only when a key is removed or changes meaning |
| `created`, `generator`, `title` | UTC time, package version, and the title of the run |
| `settings` | `method`, `objective`, `budget`, `distributed_budget`, `warmup_days`; `budget` 0 means a sensitivity analysis without calibration |
| `stopped_early`, `search_runs` | Whether the search was ended with `--stop-file`, and how many model runs the search did (null from an older version) |
| `periods` | `calibration` and `validation`, each `[start, end]`; `validation` is null without one |
| `parameters` | List of `name`, `lower`, `upper`, `reference`, `calibrated` (null without a calibration) |
| `runs` | List of `name` (`reference`/`calibrated`), `model` (`semi`/`distributed`) and the scores in `calibration` and `validation`, AM first |
| `sensitivity` | Morris screening: `method`, `trajectories`, `runs`, `failed_runs`, `rank_by` and `parameters` |
| `stages` | One per calibration stage, empty without a calibration: `model`, `objective`, `objective_value`, `runs`, and `trace`, a list of `[model runs, best objective value]` |
| `seconds` | Duration of the whole calibration |
| `results` | A results bundle (above) of the calibrated run with the model of the last stage; of the semi-distributed reference run without a calibration. Its `metrics` cover the calibration period only; the scores of both periods are in `runs` |

The objective value is minimised: for `nse`, `log_nse`, `kge` and `am` it is 1 minus the
measure.

## Input check

`rffm-wetspa inspect wetspa.json -o inspection.json` reads the station tables and grids of a
basin and writes what a modeler should know before a calibration. It never runs the model and
never changes a file. With `--validation-suffix _2` the validation tables are checked too, as
one record with the first ones. The file never holds folder names, and holds measured values
only with `--monthly`. Exit code 0 means that the check was done, also when it found errors.

| Key | Content |
|---|---|
| `format`, `schema` | `"rffm-inspection"` and `1`; `schema` changes only when a key is removed or changes meaning |
| `created`, `generator` | UTC time and package version |
| `basin` | `name`, `start`, `end`, `steps`, `dt_hours`, `stations` (number per variable), `gridded` (variables given as grids), `measured_flow`, `gauges` (names), `temperature`, `snow`, and `grid`: `rows`, `columns`, `cell_size_m`, `cells`, `subbasins`, `area_km2` |
| `model` | `semi` or `distributed`, from the configuration |
| `parameters` | List of `name`, `unit`, `meaning`, `value` (in the configuration), `lower`, `upper` (suggested range for the time step of the basin), `range_source` (where that range comes from, in words), `log` and `calibrated` (part of the six that are calibrated by default) |
| `findings` | List, errors first: `severity` (`error` or `warning`), `code`, `message`, `table` (`precipitation`, `evaporation`, `temperature`, `flow` or null for grids), `station` (from 1, or null), `start`, `end` |
| `fingerprint` | SHA-256 over the contents and names of all input files and the settings. It changes when the data change, not when the folder moves |
| `monthly` | null without `--monthly`, else `months` (`YYYY-MM`), `precipitation_mm` and `evaporation_mm` (monthly totals, plain mean of the stations) and `flow_m3s` (monthly mean). A month with less than 80 % of its values is null; a variable given as grids is null as a whole |

An error should block a calibration. A warning can be right for the basin, and the modeler
decides.

| Code | Severity | Meaning |
|---|---|---|
| `missing_file` | error | A table or a required grid is not there |
| `unreadable_table`, `unreadable_grid` | error | A line or a grid cannot be read |
| `dates_missing`, `dates_repeated`, `dates_out_of_order` | error | The dates do not follow each other by one time step |
| `periods_differ` | error | A table does not have the dates of the rainfall table |
| `values_missing` | error | Rainfall, evaporation or temperature without a value |
| `values_negative` | error | Rainfall, evaporation or flow below zero. For flow, -1, -9, -99, -999 and -9999 (also with decimals, such as -99.9) mean "not measured" |
| `same_series` | error or warning | Two series have the same values in one or more whole years. A warning for stations of the evaporation or the temperature table, which often share one record |
| `no_measured_flow` | error | No measured flow at the outlet |
| `flow_gaps` | warning | Measured flow is missing at some time steps |
| `same_value_repeated` | warning | The same value for many days: 5 for rainfall and 20 for flow (zero not counted), 10 for temperature, 45 for evaporation |
| `parameter_out_of_range` | warning | Parameters in the settings have a value outside their usual range (docs/parameterization.md) |
| `flow_jump` | warning | The yearly mean flow changes by a factor of 1.5 or more and stays there, with at least 3 years on both sides |

## List of basins

`rffm-wetspa list-basins FOLDER -o basins.json` finds the settings files in a folder, so that a
person can choose a basin instead of typing its path. It reads only the settings files, never
the tables or the maps, and changes nothing.

A JSON file is a settings file when it has `grid_dir` and `precip_file`, or when it has
`extends`. Other JSON files are left out.

| Key | Content |
|---|---|
| `format`, `schema` | `"rffm-basins"` and `1`; `schema` changes only when a key is removed or changes meaning |
| `created`, `generator` | UTC time and package version |
| `settings` | List, the basins first: see below |
| `truncated` | True when a limit left files out |

Each of the `settings`:

| Key | Content |
|---|---|
| `path` | Of the settings file, relative to the folder, with forward slashes |
| `title` | From the settings file, or null |
| `kind` | `basin`; `scenario`: it has `extends`; `calibrated`: a `calibrated.json` that `calibrate-basin` wrote |
| `basin` | For a scenario and a calibrated one: the `path` of the basin with the same `grid_dir`, or null when that is not in the list |
| `second_tables` | The endings that `--validation-suffix` accepts, such as `_2`: every table of the basin has a second file with this ending. Empty for calibrated ones |
| `problem` | Why the file cannot be used, in one sentence, else null |

Limits: 5 folders deep, 5000 folders, 200 settings files of at most 1 MB, and the 20 newest
calibrations in each folder `calibrations`. Hidden folders and links are not followed.

## Progress file

`rffm-wetspa run --progress FILE` and `rffm-wetspa calibrate-basin --progress FILE` tell
another program how far they are. The file is always replaced as a whole, so a reader never
finds half of one.

During `run` it is looked after about once a second:

| Key | Content |
|---|---|
| `step` | `reading` (maps and tables), `simulation` (the cells or subbasins) or `writing` (routing is done, the results are written) |
| `model` | `semi` or `distributed` |
| `done`, `total` | Percent of the simulation that is finished, and 100; 0 in the other steps |
| `seconds_left` | Of the simulation, estimated from its speed so far; null while that is not known, and in the other steps |

During `calibrate-basin` it is replaced after every model run:

| Key | Content |
|---|---|
| `step` | `reference`, `sensitivity`, `calibration` or `validation` |
| `model` | `semi` or `distributed`; null in the `reference` and `validation` steps, also with `--semi-only` |
| `done`, `total` | Model runs of this step: finished, and planned. An optimiser can stop before its plan is used up. After a stop with `--stop-file`, `total` is lowered to the finished runs and those that still follow |
| `objective_value`, `am` | Best objective value so far, and the AM of that run; null outside the calibration step. With a Box-Cox objective both start again when λ has been estimated |
| `scores` | One `[objective value, AM]` for each run of the search, in the order in which the runs ended; null for what could not be computed, such as a failed run. The runs around the search, for example those for the statistics, have none |
| `scores_from` | Only with a Box-Cox objective: how many of the scores were made with the first λ. Their objective values do not compare with the later ones; their AM does |
| `best_parameters` | The values of the best run so far |
| `sensitivity` | After the sensitivity analysis: for each parameter its `name` and `am`, the mean change of AM over the whole range (μ*) |
| `warnings` | Texts for the user: values or ranges outside the usual range, and trial runs that gave impossible flow or stopped, with their parameter values. Also during `run` |
| `monthly` | Only with `--progress-monthly`: `months`, and the monthly mean flow `observed_m3s` and `simulated_m3s` of the best run so far; null for a month with less than 80 % of its values |

A key is left out until there is something to tell, and the last six stay until the end. All
of them are about the calibration period only: the validation period is not looked at before
the search has ended.

## Stop file

`rffm-wetspa calibrate-basin --stop-file FILE` looks for this file before every run of the
search. When somebody makes it, no new run begins; those going on still end. The best values
of the runs that were done are then handled as after a full search: statistics, validation
runs, report and `calibrated.json`. The report says that the search was stopped, and after how
many runs.

* The content of the file does not matter. It must not exist when the command starts.
* One run of the search must have succeeded first, so an earlier request waits for that.
* A request that comes after the end of the search changes nothing.
* With `--distributed-budget`, the second search does not begin after a request, also when it
  comes at the very end of the first one.
* With a Box-Cox objective, a stop before λ is known costs one or two runs more: λ is
  estimated from the best run, and that run is scored again with it.

## Failure file

Another program that starts `rffm-wetspa` can set the environment variable
`RFFM_FAILURE_FILE` to the path of a file. When the command stops with an error, it writes
there why, in words for a person who does not know the program:

| Key | Content |
|---|---|
| `what` | What went wrong |
| `todo` | What the user can do about it |
| `known` | false when the program did not foresee this problem |

There is no file after a success, after a wrong command line, or when the operating system
ended `rffm-wetspa` itself. The texts are in `rffm_wetspa.failures`.

## Exit codes

`0` success, `1` usage error, `2` invalid input or run error (message on stderr,
prefixed `wetspa: error:`).

`rffm-wetspa` itself: `0` success, `2` a problem that it can explain or a wrong command line
(prefixed `rffm-wetspa: error:`), `1` a mistake in the program, after a Python traceback.
