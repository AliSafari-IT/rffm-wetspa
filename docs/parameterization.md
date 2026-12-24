# Parameterization

How a WetSpa set-up gets its parameters (Stage 3, issue #18). There are two kinds, as
in the thesis (Safari, 2012) and in Safari & De Smedt (2015):

* **distributed parameters**, one value per grid cell, derived from soil texture, land
  use and terrain through lookup tables. They are not calibrated;
* **global parameters**, one value per catchment, set a priori or calibrated against
  observed discharge.

A third section fixes how configurations are stored per basin and scenario.

## Distributed parameters

The map preparation in rffm-data-pipeline (`rffm-maps prepare`, see its
[map-preparation.md](https://github.com/AliSafari-IT/rffm-data-pipeline/blob/main/docs/map-preparation.md))
derives every grid of [io-spec.md](io-spec.md) from three base maps. The lookup tables
replace the ArcView extension's `.dbf` tables and ship with the pipeline in
[`wetspa_tables/`](https://github.com/AliSafari-IT/rffm-data-pipeline/tree/main/src/rffm_data_pipeline/maps/recipes/wetspa_tables):

| Table | Key | Gives | Grids | Source |
|---|---|---|---|---|
| `soil_remap.csv` | USDA texture class 1–12 | Saturated conductivity, porosity, field capacity, residual moisture, wilting point, pore-size index | `conductivity`, `porosity`, `fieldcap`, `residual`, `wiltingpoint`, `poreindex` | WetSpa manual (2009), Table 3.1 |
| `landuse_remap.csv` | IGBP class 1–17 | Root depth, Manning's n, interception range, vegetated fraction, LAI range | `rootdepth`, `interc_max`, `interc_min`, and n for the travel times | WetSpa manual (2009), Table 3.2 |
| `landuse_reclass.csv` | IGBP class | Land-use group (forest, grass, crop, bare, urban, impervious) | index for the two tables below | Grouping after the manual, §3.1.3 |
| `runoff_coefficient.csv` | group × 100 + soil class | Potential runoff coefficient and its slope constant | `runoff_co` | WetSpa manual (2009), Tables 3.3–3.4 |
| `depression.csv` | group × 100 + soil class | Depression storage at near-zero slope | `depression` | WetSpa manual (2009), Table 3.6 |
| `radius.csv` | flood return period | Hydraulic radius from drained area, R = a·A^b | travel times `t0_*`, `delta_*` | WetSpa extension |

Rules:

* **Classes.** Land use must be in IGBP classes and soil in the 12 USDA texture classes.
  A dataset in other classes (CORINE, NLCD, the 1 km UMD classes of DMIP2, SSURGO or
  SoilGrids fractions) is reclassified first, and the mapping is kept with the basin data
  (see the gaps in the pipeline's
  [data-inventory.md](https://github.com/AliSafari-IT/rffm-data-pipeline/blob/main/docs/data-inventory.md)).
* **Project tables.** `rffm-maps tables FOLDER` copies the defaults for editing. A
  project uses them through `[wetspa] tables` in `maps.toml`; tables it leaves out come
  from the defaults. Legacy `.dbf` tables are read as they are.
* **Imperviousness.** Where an imperviousness map exists (for example the Copernicus
  HRL), `imperviousness.asc` overrides the land-use table's impervious share per cell in
  corrected mode.
* **Not calibrated.** Distributed parameters are fixed by the tables. Calibration only
  scales them through the global parameters (`ki` scales interflow, `k_ep` PET, and so
  on), which keeps the number of calibrated values small.

## Global parameters

[`rffm_wetspa.parameters`](../python/src/rffm_wetspa/parameters.py) is the single source
of the global parameters: the defaults of `Parameters` in the configuration and the
ranges of the calibration both come from it. `rffm-wetspa parameters [--dt-hours N]`
prints the table below for any step; `--json` prints the a-priori values as a
`parameters` object.

For a daily step:

| Name | Symbol | Unit | Meaning | A priori | Range | Calibrated | Source of the range |
|---|---|---|---|---|---|---|---|
| `ki` | m5 | - | Interflow scaling factor | 1 | 0.5 – 100 (log) | yes | Set for RFFM |
| `kg` | m6 | 1/step | Groundwater recession coefficient | 0.01 | 0.0001 – 0.1 (log) | yes | Set for RFFM |
| `k_ss` |  | - | Initial soil moisture / field capacity; < 0 uses moisture.asc | 1 | 0.5 – 1.2 |  | io-spec |
| `k_ep` | m3 | - | PET correction factor | 1 | 0.5 – 1.5 | yes | Set for RFFM, within the 0 to 2 of Shafii and De Smedt (2009), Table 1 |
| `g0` |  | mm | Initial groundwater storage | 10 | 0 – 200 |  | io-spec |
| `g_max` | m4 | mm | Maximum groundwater storage | 400 | 50 – 2000 | yes | Highest value: Shafii and De Smedt (2009), Table 1. Lowest value: set for RFFM |
| `t0` |  | °C | Snowmelt threshold temperature | 0 | -2 – 2 |  | io-spec |
| `k_snow` |  | mm/°C/day | Degree-day coefficient; < 0 disables snow | -1 | 1 – 6 |  | io-spec |
| `k_rain` |  | 1/°C/day | Rain-on-snow melt coefficient | 0 | 0 – 0.05 |  | io-spec |
| `k_run` | m1 | - | Runoff exponent at low rainfall intensity | 1 | 1 – 8 | yes | Highest value: daily WetSpa study of the Neka basin (InTech, chapter 38558). Lowest value: no effect of rainfall intensity |
| `p_max` | m2 | mm/step | Rainfall intensity at which the exponent reaches 1 | 100 | 10 – 500 (log) | yes | Highest value: Shafii and De Smedt (2009), Table 1. Lowest value: set for RFFM |
| `gws_exp` |  | - | Groundwater outflow exponent (1 = linear reservoir) | 1 | 1 – 2 |  | io-spec |
| `m7` |  | mm | CPe threshold, `antecedent` runoff scheme | – | 1 – 5 |  | thesis Eq. 4.14 |
| `m8` |  | mm/h | Rainfall-intensity scaling, `antecedent` runoff scheme | – | 0.02 – 500 (log) |  | thesis Eq. 4.14 |

For an hourly step:

| Name | Symbol | Unit | Meaning | A priori | Range | Calibrated | Source of the range |
|---|---|---|---|---|---|---|---|
| `ki` | m5 | - | Interflow scaling factor | 1 | 0.1 – 25 (log) | yes | Set for RFFM, wider than the 1 to 20 of Safari (2012), Table 4.2; Safari and De Smedt (2015), Table 3 |
| `kg` | m6 | 1/step | Groundwater recession coefficient | 0.0004187 | 0.000001 – 0.01 (log) | yes | Highest value: Safari (2012), Table 4.2; Safari and De Smedt (2015), Table 3. Lowest value: set for RFFM |
| `k_ss` |  | - | Initial soil moisture / field capacity; < 0 uses moisture.asc | 1 | 0.5 – 1.2 |  | io-spec |
| `k_ep` | m3 | - | PET correction factor | 1 | 0.75 – 1.25 | yes | Safari (2012), Table 4.2; Safari and De Smedt (2015), Table 3 |
| `g0` |  | mm | Initial groundwater storage | 10 | 0 – 200 |  | io-spec |
| `g_max` | m4 | mm | Maximum groundwater storage | 250 | 50 – 300 | yes | Safari (2012), Table 4.2; Safari and De Smedt (2015), Table 3 |
| `t0` |  | °C | Snowmelt threshold temperature | 0 | -2 – 2 |  | io-spec |
| `k_snow` |  | mm/°C/day | Degree-day coefficient; < 0 disables snow | -1 | 1 – 6 |  | io-spec |
| `k_rain` |  | 1/°C/day | Rain-on-snow melt coefficient | 0 | 0 – 0.05 |  | io-spec |
| `k_run` | m1 | - | Runoff exponent at low rainfall intensity | 1 | 1 – 25 | yes | Safari (2012), Table 4.2; Safari and De Smedt (2015), Table 3 |
| `p_max` | m2 | mm/step | Rainfall intensity at which the exponent reaches 1 | 100 | 10 – 200 (log) | yes | Safari (2012), Table 4.2; Safari and De Smedt (2015), Table 3 |
| `gws_exp` |  | - | Groundwater outflow exponent (1 = linear reservoir) | 1 | 1 – 2 |  | io-spec |
| `m7` |  | mm | CPe threshold, `antecedent` runoff scheme | – | 1 – 5 |  | thesis Eq. 4.14 |
| `m8` |  | mm/h | Rainfall-intensity scaling, `antecedent` runoff scheme | – | 0.02 – 500 (log) |  | thesis Eq. 4.14 |

* **A priori** is what a run uses when the configuration leaves a parameter out, and
  the first estimate for an ungauged basin. These are WetSpa's neutral values: no
  correction of PET (`k_ep = 1`) or interflow (`ki = 1`), runoff independent of rainfall
  intensity (`k_run = 1`), a linear groundwater reservoir (`gws_exp = 1`) and no snow
  (`k_snow < 0`). Regionalised values from calibrated basins replace them once the
  nested-basin work (#11) provides them.
* **Range** bounds calibration (`rffm-wetspa calibrate` and `pestpp`; `--range
  NAME=LOWER:UPPER` overrides it) and is the feasible space for ungauged estimates.
  "(log)" ranges are searched on the logarithm.
* **Calibrated** are the six parameters of the thesis, m1..m6. They are adjusted by
  default (`--params` chooses others). The rest stay at their a-priori value: `k_ss` and
  `g0` are initial states whose effect a warm-up year removes, the snow parameters only
  matter where snow is switched on, `gws_exp` stays linear unless a basin needs it, and
  `m7`, `m8` only exist in the `antecedent` runoff scheme.

### Time step

`kg` and `p_max` are defined per model step, so the same number means something else in a
daily and in an hourly model. `k_run` and `ki` have no time in their unit, but their fitted
values differ between hourly and daily studies. `k_ep` and `g_max` do not depend on the
step: their ranges differ only because the studies used other ranges.

* **Hourly** ranges are the bounds of the Illinois River calibration (Safari, 2012,
  Table 4.2; Safari & De Smedt, 2015, Table 3), with two wider ones set for RFFM: `ki` 0.1 –
  25 instead of 1 – 20, and a lowest `kg` of 0.000001 instead of 0.0001. The a-priori `g_max`
  is 250 mm (Safari, 2012, Table 3.4, uncalibrated), because 400 mm lies above the range.
* **Daily** ranges take their highest values from Shafii & De Smedt (2009, Hydrology and
  Earth System Sciences 13, 2137–2149, Table 1; Hornad basin) for `p_max` and `g_max`, and
  from a study of the Neka basin (InTech, chapter 38558) for `k_run`: Shafii & De Smedt stop
  at 5, but the Neka study searched up to 8 and found 7.86. The ranges of `ki` and `kg` were
  set for RFFM; Shafii & De Smedt used 0 – 10 and 0 – 0.05. The range of `k_ep` lies within
  their 0 – 2. Their lowest values are 0, which a search on the logarithm cannot use, so the
  lowest values were set for RFFM.
* **Other steps** have no published ranges. Below 24 hours the hourly ranges are used and
  above it the daily ones. `kg` is converted exactly for a linear reservoir,
  `kg_new = 1 − (1 − kg)^(new hours / hours)`, and `p_max` gets the wide 10 – 500.

The defaults of `Parameters` in a configuration are those of a daily step. A configuration
for another step states its own `kg` and `g_max`, as `rffm-maps package` does.

### Reference values

The hourly calibration of the Illinois River at Tahlequah (DMIP2, 2,454 km²; Safari &
De Smedt, 2015, Table 3) found m1 = `k_run` = 7.95, m2 = `p_max` = 23.7 mm/h, m3 =
`k_ep` = 1.028, m4 = `g_max` = 300 mm (at its upper bound there), m5 = `ki` = 6.39 and
m6 = `kg` = 0.00305 1/h. These values are a useful start for the neighbouring DMIP2
basins (#10), not for basins in another climate.

The five basins together do not all fit in the hourly ranges: Safari & De Smedt (2014,
Table 4) found `p_max` = 292 mm/h and `g_max` = 17 mm for the Elk River. Give a wider range
where a basin needs it.

## Configuration per basin and scenario

Every basin keeps its data, its derived inputs and its configurations together in one
folder. Private basins (project1) live outside the repositories, for example in
`testbasins/<basin>/` next to them, as the pipeline's regression scripts expect.

```
<basin>/
  maps.toml                 data preparation: [project], [inputs], [forcing], [package]
  data/ stations/ series/   raw inputs
  tables/                   project lookup tables (optional, rffm-maps tables)
  maps/ forcing/            derived: rffm-maps prepare, rffm-maps forcing
  run/                      rffm-maps package: wetspa.json, grids/, tables/, package.json
  run/output/               rffm-wetspa run run/wetspa.json
  scenarios/<name>.json     one file per scenario
  scenarios/output/<name>/  its results
  calibration/              calibration.json, pestpp/ …
```

* **One configuration per basin**: `run/wetspa.json`, written by `rffm-maps package`.
  It is regenerated, not edited: lasting changes to it go into `[package] config` in
  `maps.toml`.
* **One file per scenario**, which states only what differs from the basin's
  configuration:

  ```json
  {"extends": "../run/wetspa.json", "model": "semi", "parameters": {"k_ss": 1.2}}
  ```

  `WetSpaConfig.load` and every `rffm-wetspa` command read it: objects such as
  `parameters` are merged key by key, lists such as `gauges` and `maps` replace the
  base's, and relative paths are relative to the file that names them. Without its own
  `output_dir` a scenario writes to `scenarios/output/<name>/`, so it never overwrites
  the base run or another scenario. A scenario can extend another scenario.
* **Calibrated parameters** are a scenario too: copy the `parameters` of
  `calibration.json` (or of the configuration written by `--save-config`) into
  `scenarios/calibrated.json` with `"extends": "../run/wetspa.json"`. Validation runs
  and further scenarios then extend `calibrated.json`.
* **Names** of scenarios use lower-case letters, digits, `_` and `-`; the title of the
  run stays the basin's.

The reference runs of the test basins (#19) follow this layout.
