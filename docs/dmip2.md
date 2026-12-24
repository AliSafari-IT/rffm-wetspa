# DMIP2 testbed

The five parent basins of DMIP2 Oklahoma and their interior gauges, run with the
parameters published for WetSpa and compared with the published scores (issue #10).
Nothing is calibrated: it shows how close this model and today's public data come to the
paper, and it catches model changes that alter results on a real basin.

* **Paper**: Safari & De Smedt (2014), doi:10.2166/hydro.2013.216. Parameters from its
  Table 4 (original WetSpa), AM from Tables 7 (calibration) and 8 (validation).
* **Periods**: warm-up 1995-10-01 to 1996-09-30, calibration to 2002-09-30, validation to
  2006-09-30, hourly steps.
* **Target**: at each basin outlet, the AM category of the paper or a better one.

## Run it

Prepare each basin with rffm-data-pipeline (its `docs/dmip2.md`), so that the testbed
folder holds `<basin>/run/wetspa.json` for `talo2`, `sloa4`, `eldo2`, `tifm7`, `bluo2` or
some of them. `sloa4` can use the forcing folder of `talo2`, which contains it. Then:

```bash
rffm-wetspa dmip2 path/to/testbed                  # fully distributed, about an hour per large basin
rffm-wetspa dmip2 path/to/testbed --model semi     # semi-distributed, under a minute per basin
```

Open `path/to/testbed/report/<model>/report.html` in a browser: AM per gauge next to the
paper, the hydrograph of any year, all scores and the parameters used. `testbed.json` has
the same scores for programs. `--basin talo2` runs one basin, `--reuse` scores the last
run again. A gauge needs observations in at least half of a period's hours to be scored, and
an observed and a simulated flow that are not constant.

The five basins are in [testbasins/dmip2](../testbasins/dmip2/README.md), ready to run, and
run every week in CI against stored scores.

## Results, December 2026

AM at the basin outlets, 100 m cells:

| Basin | Period | Paper | Distributed | Semi-distributed |
|---|---|---|---|---|
| Illinois River at Tahlequah | calibration | 0.87 excellent | 0.57 good | 0.58 good |
| Illinois River at Tahlequah | validation | 0.74 very good | 0.53 poor | 0.56 good |
| Illinois River at Siloam Springs | calibration | 0.82 very good | 0.52 poor | 0.54 poor |
| Illinois River at Siloam Springs | validation | 0.60 good | 0.46 poor | 0.50 poor |
| Baron Fork River at Eldon | calibration | 0.70 very good | 0.47 poor | 0.47 poor |
| Baron Fork River at Eldon | validation | 0.69 good | 0.44 poor | 0.45 poor |
| Elk River at Tiff City | calibration | 0.63 good | 0.31 very poor | 0.32 very poor |
| Elk River at Tiff City | validation | 0.54 poor | 0.34 very poor | 0.35 very poor |
| Blue River at Blue | calibration | 0.66 good | 0.52 poor | 0.49 poor |
| Blue River at Blue | validation | 0.58 good | 0.49 poor | 0.47 poor |

The target is met for 0 of 10 distributed results and 0 of 10 semi-distributed ones. The
fully distributed model does not do better than the semi-distributed one. Volume
errors are within 35 %, except on the Elk River, where 59 % of the flow is missing.
The main problem is the flood peaks. At Eldon the distributed model gives a
highest hourly flow of 130 m³/s where 1 543 m³/s was observed, and surface runoff is
0.2 mm/yr. With the published exponent (m1 = 14.2) a soil near field capacity, about half
of saturation, sheds almost nothing, so most of the water leaves slowly, as groundwater flow.

What was checked, with the semi-distributed model (calibration / validation AM):

| Change | Tahlequah | Eldon |
|---|---|---|
| none | 0.58 / 0.56 | 0.47 / 0.45 |
| 30 m cells, as in the paper (steeper slopes) | 0.60 / 0.58 | 0.50 / 0.48 |
| silty clay loam everywhere, the main soil in the thesis | 0.59 / 0.64 | 0.48 / 0.56 |

* **Soil map.** The thesis (ch. 2) has silty clay loam on 79 % of the Illinois basin, 64 %
  of Baron Fork and 85 % of Elk River. The DMIP2 grid still online (`stxt`) has silt loam
  and sandy loam there. A finer soil holds more water and gives more surface runoff.
* **Interflow.** The thesis (Eq. 3.7) multiplies interflow by root depth over cell width.
  The legacy code and this model do not. Adding it nearly removes interflow and lowers the
  AM at Eldon, so it does not explain the low peaks.
* **Rainfall.** AORC replaces the DMIP2 radar rainfall, which is no longer online. Its
  effect has not been tested, but in the 12 largest floods at Eldon and at Tahlequah more
  rain fell than the river carried away, so rainfall is not the main cause.

## One parameter set for all basins

Safari & De Smedt (2015, J. Hydrol. Eng., Table 3) give another least-squares set for
Tahlequah: `k_run` 7.946, `p_max` 23.69, `k_ep` 1.0284, `g_max` 300, `ki` 6.39, `kg` 0.00305.
Run on all five basins, as a transferred set outside Tahlequah, it gives (AM and volume
error, default drainage; from pull request #42):

| Basin | Semi, calibration | Semi, validation | Distributed, calibration | Distributed, validation |
|---|---|---|---|---|
| Tahlequah | 0.72, +2 % | 0.73, +8 % | 0.69, +8 % | 0.69, +17 % |
| Siloam Springs | 0.60, +2 % | 0.56, +16 % | 0.58, +10 % | 0.52, +29 % |
| Eldon | 0.55, +4 % | 0.54, +20 % | 0.55, +5 % | 0.53, +21 % |
| Tiff City | 0.70, -6 % | 0.71, -2 % | 0.71, -3 % | 0.71, +1 % |
| Blue | 0.40, -21 % | 0.41, -15 % | 0.44, -18 % | 0.46, -7 % |

At Tahlequah that paper has 0.877 in calibration and 0.737 in validation. The set does better
than the 2014 parameters everywhere except on the Blue River. Peaks stay too low here too:
334 m³/s at Tahlequah where 985 m³/s was observed (semi-distributed, calibration).

## Soil drainage as in the thesis

The thesis (Eq. 3.6) gives the unsaturated conductivity the exponent 3 + 2/B. This model and
the legacy code use the pore index p of the soil table as the exponent. The table holds
1/B: its 12 values equal the regression of Cosby et al. (1984) for b, 3.10 + 0.157 clay% −
0.003 sand%, within 0.2. So the exponent of the thesis is 3 + 2p. With p, a silty clay loam
at field capacity still loses 2.9 mm a day; with 3 + 2p it loses 0.05 mm, stays wet, and
sheds water when it rains.

The option `"drainage_exponent": "brooks_corey"` (io-spec.md) turns this on, and
`rffm-wetspa dmip2 --drainage-exponent brooks_corey` runs the testbed with it. The default
is `table`, so existing results do not change. AM with the semi-distributed model,
calibration / validation, published parameters:

| Basin | Paper | As it is | Drainage only | Soil only | Both |
|---|---|---|---|---|---|
| Tahlequah | 0.87 / 0.74 | 0.58 / 0.56 | 0.49 / 0.48 | 0.59 / 0.64 | 0.85 / 0.81 |
| Siloam Springs | 0.82 / 0.60 | 0.54 / 0.50 | 0.46 / 0.49 | 0.59 / 0.60 | 0.85 / 0.80 |
| Eldon | 0.70 / 0.69 | 0.47 / 0.45 | 0.39 / 0.45 | 0.48 / 0.56 | 0.74 / 0.79 |
| Tiff City | 0.63 / 0.54 | 0.32 / 0.35 | 0.25 / 0.24 | 0.28 / 0.31 | 0.60 / 0.69 |
| Blue | 0.66 / 0.58 | 0.49 / 0.47 | 0.42 / 0.29 | 0.70 / 0.48 | 0.74 / 0.32 |

"Soil" is one class for the whole basin, the main one in the thesis: silty clay loam, or clay
for Blue River. Both changes together reach the paper's category in 8 of 10 results; the
option alone, on the soil map still online, makes the scores worse. The distributed model
gives the same at Eldon: 0.74 / 0.80.

## Real soil maps

Tested on 2026-12-24 with the semi-distributed model, published parameters and 100 m cells.
Sand and clay are averaged over 0 to 100 cm, close to the root depths of the model, before
the USDA class is taken. AM, calibration / validation; bold where the target is met:

| Basin | Paper | STATSGO (`stxt`), `table` | SSURGO, `table` | SSURGO, `brooks_corey` | SoilGrids, `table` | SoilGrids, `brooks_corey` |
|---|---|---|---|---|---|---|
| Tahlequah | 0.87 / 0.74 | 0.58 / 0.56 | 0.57 / 0.55 | 0.56 / 0.57 | 0.57 / 0.60 | 0.78 / **0.84** |
| Siloam Springs | 0.82 / 0.60 | 0.54 / 0.50 | 0.53 / 0.50 | 0.54 / **0.59** | 0.55 / 0.54 | **0.73** / **0.76** |
| Eldon | 0.70 / 0.69 | 0.47 / 0.45 | 0.46 / 0.44 | 0.43 / 0.53 | 0.49 / **0.57** | **0.76** / **0.76** |
| Tiff City | 0.63 / 0.54 | 0.32 / 0.35 | 0.30 / 0.32 | 0.32 / 0.34 | 0.29 / 0.30 | 0.52 / **0.59** |
| Blue | 0.66 / 0.58 | 0.49 / 0.47 | 0.46 / 0.46 | 0.54 / 0.35 | 0.40 / 0.39 | **0.62** / 0.31 |
| Target met | | 0 of 10 | 0 of 10 | 1 of 10 | 1 of 10 | 7 of 10 |

* **SSURGO** is the detailed USDA survey (`rffm-maps dmip2 ssurgo` in rffm-data-pipeline).
  It has silty clay loam on 13 % of the Tahlequah basin, 8 % of Eldon and 42 % of Tiff City,
  far less than the thesis (79, 64 and 85 %). Texture of the top 30 cm, of 30 to 100 cm, of the
  main soil component only, and the newer STATSGO2 polygons reach the target in 0, 4, 2 and 2 of
  10 results with `brooks_corey`.
* **SoilGrids** 2.0, a global 250 m prediction (files.isric.org), has silty clay loam on 72 %
  of Tahlequah and 85 % of Tiff City, close to the thesis, and clay loam on 64 % of Eldon. It has
  no data in towns (5 to 8 % of the Illinois basins), filled from the nearest cell.
* **Calibrated at Eldon** on SSURGO (six parameters, `dds` on AM, two seeds of 101 runs each),
  the two exponents are equally good: AM 0.64 / 0.64 and 0.64 / 0.61 with `brooks_corey`,
  0.65 / 0.62 and 0.65 / 0.58 with `table`.
* **Distributed** at Eldon on SSURGO: 0.54 / 0.62 with `brooks_corey`, 0.50 / 0.51 with
  `table`. The other basins were not run.

**Decision: the default stays `table`.** The exponent of the thesis is the standard one of
Brooks and Corey, but it only gives the published scores on a soil map that is mostly silty clay
loam or clay loam, which the field survey does not show. On the STATSGO map of the testbed it
lowers the mean AM from 0.47 to 0.40. SSURGO is the better map for new work; the stored test
basins keep STATSGO, so their baselines do not change.

Still open: which soil map the thesis used, and for what depth, Blue River in validation, 42 to
46 % of the flow missing on the Elk River, and low flows, which get worse at Tahlequah.
