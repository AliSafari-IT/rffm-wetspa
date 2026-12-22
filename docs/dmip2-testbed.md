# DMIP2 testbed

The five DMIP2 parent basins in Oklahoma, Arkansas and Missouri with their interior gauges,
run hourly with fixed parameters and scored per period (issue #10, package 8 of
[science-roadmap.md](science-roadmap.md)). It shows whether a model change helps or hurts on
basins with published WetSpa results, and it runs as a weekly regression.

```bash
mkdir -p /tmp/dmip2 && for f in testbeds/dmip2/data/*.tar.xz; do tar -xJf $f -C /tmp/dmip2; done
export RFFM_WETSPA_BIN=$PWD/build/wetspa
rffm-wetspa testbed testbeds/dmip2 --data /tmp/dmip2 --workers 4            # semi, about 1 min
rffm-wetspa testbed testbeds/dmip2 --data /tmp/dmip2 --basin eldo2 --model distributed
```

The command exits with 1 when a score differs from `baseline.json`. It writes `report.md`,
`scores.json` and each run's outputs to `testbed-output/` (`-o`). When a model change is
meant to change results, run both models with `--save-baseline`, commit the new baseline and
say in the pull request what got better and worse. A distributed run takes 20 to 50 min per
basin when several run side by side, a semi-distributed one under a minute.

## Files

| `testbeds/dmip2/` | Content |
|---|---|
| `testbed.json` | Periods, parameter sets with their source, parameter set and published AM per basin, tolerance (relative, 1e-4) |
| `baseline.json` | Accepted scores per model variant, basin, gauge and period |
| `data/<basin>.tar.xz`, `SHA256SUMS` | `<basin>/run/` with the grids (100 m), hourly tables 1995-10 to 2006-09 and `wetspa.json` |

The workflow *DMIP2 testbed* runs all basins with both model variants every Saturday, on
demand, and on pull requests that touch `testbeds/dmip2/`. The reports are in the run's
summary.

## Set-up

* **Periods** as in DMIP2: warm-up 1995-10-01 to 1996-09-30, calibration 1996-10-01 to
  2002-09-30, validation 2002-10-01 to 2006-09-30.
* **Basins**: talo2, sloa4, eldo2, tifm7 and bluo2, with 12 different interior gauges. A gauge
  is scored in a period when at least half of its hours have an observation. caves and lanag
  never reach that; powel and connr only do in the validation period, peach only in the
  calibration period.
* **Data** from rffm-data-pipeline ([dmip2.md](https://github.com/AliSafari-IT/rffm-data-pipeline/blob/main/docs/dmip2.md)):
  AORC rainfall averaged on the 4 km HRAP cells, which are used as stations, so each model
  cell gets the value of its HRAP cell; the monthly evaporation of DMIP2 itself; USGS
  discharge; 3DEP terrain; ESA WorldCover 2021 land cover; STATSGO soil texture.
  `tools/pack_testbed_basin.py` packs a basin of `rffm-maps package`: it leaves out the
  temperature and initial-moisture inputs, which these runs do not read, and rounds grids to
  four significant digits.
* **Parameters**: all basins use the least-squares set of Safari & De Smedt (2015), Table 3,
  calibrated at Tahlequah (talo2). For the other four basins it is a transferred set, not
  their own: their calibrated values are in Safari & De Smedt (2014), which could not be read
  when the testbed was made. Adding them is a new entry in `parameter_sets` per basin plus
  its `published_am`.

Land cover: © ESA WorldCover project 2021 / Contains modified Copernicus Sentinel data (2021)
processed by ESA WorldCover consortium, CC BY 4.0, reclassified. The other sources are US
government data.

## First results (December 2026)

AM and volume error at the basin outlets:

| Basin | Semi, calibration | Semi, validation | Distributed, calibration | Distributed, validation |
|---|---|---|---|---|
| talo2 | 0.72 very good, +2 % | 0.73 very good, +8 % | 0.69 good, +8 % | 0.69 good, +17 % |
| sloa4 | 0.60 good, +2 % | 0.56 good, +16 % | 0.58 good, +10 % | 0.52 poor, +29 % |
| eldo2 | 0.55 good, +4 % | 0.54 poor, +20 % | 0.55 good, +5 % | 0.53 poor, +21 % |
| tifm7 | 0.70 good, -6 % | 0.71 very good, -2 % | 0.71 very good, -3 % | 0.71 very good, +1 % |
| bluo2 | 0.40 very poor, -21 % | 0.41 poor, -15 % | 0.44 poor, -18 % | 0.46 poor, -7 % |

**The published talo2 result is not reproduced.** The paper gives AM 0.877 (excellent) for
calibration and 0.737 (very good) for validation; the distributed model gives 0.69 (good) in
both. What the runs show (semi-distributed, calibration period):

* Water volumes are close. With PET from temperature instead of the DMIP2 evaporation, talo2
  had 27 % too much flow; with it, 2 %.
* Peaks are too low and late. The standard deviation of the simulated flow is 0.75 of the
  observed one at talo2 and 0.41 to 0.78 across the basins, the largest flow at talo2 is 334
  m³/s against 985 observed, and the best correlation comes at a shift of 6 to 12 hours.
* Almost no surface runoff forms: 0.2 of 31 m³/s at talo2. With `k_run` 7.9 and `p_max`
  23.7 mm/h, runoff needs high hourly intensities or wet soils.

The published values were calibrated with radar rainfall, a 30 m grid and 1 km soil and land
cover maps. This testbed has different rainfall, a 100 m grid and other soil and land cover
maps, so the same values need not fit. Which of these matters most has not been tested.
