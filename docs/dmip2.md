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
run again. A gauge needs observations in at least half of a period's hours to be scored.

One basin (Eldon) is in [testbasins/dmip2](../testbasins/dmip2/README.md) and runs every
week in CI against stored scores.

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
  The legacy code and this model do not, so `ki` may not mean the same in both.
* **Rainfall.** AORC replaces the DMIP2 radar rainfall, which is no longer online. Its
  effect has not been tested.

No single change tested closes the gap. Parameters calibrated on other maps and rainfall
do not carry over, so these basins need their own calibration before the model can be
judged against the paper.
