# Reference runs

One command runs WetSpa for a test basin and records what was run and how well it fits
(Stage 3, issue #19). The results are the starting point for calibration (#20) and the
regression baseline for model changes: a change that alters the results of a basin must
say so by updating its baseline.

```bash
rffm-wetspa reference BASIN [--scenario NAME ...] [--all-scenarios] [--warmup-days D]
                            [--baseline FILE] [--save-baseline FILE]
rffm-wetspa compare-reference NEW/reference.json BASELINE.json [--tolerance 1e-6]
```

`BASIN` is a basin folder in the layout of [parameterization.md](parameterization.md):
`run/wetspa.json` (from `rffm-maps package`) and `scenarios/<name>.json`. A single
configuration file also works, for example one imported from a legacy project.

## What a run records

Each run writes `reference.json` next to its outputs (`run/output/`,
`scenarios/output/<name>/`):

| Key | Content |
|---|---|
| `scenario`, `config_file`, `config` | Which configuration ran, and all of it as the model saw it (after `extends`) |
| `model` | Core version (from `run.json`), rffm-wetspa version, executable path and SHA-256, `git describe` of the code, platform |
| `inputs` | Every grid and station table read: path relative to the basin, size, SHA-256 |
| `run`, `runtime_s` | The core's `run.json` (cells, subbasins, steps, gauges, ...) and the wall time |
| `evaluation` | After `--warmup-days`: the period, and the scores of [metrics](calibration.md) (NSE, log-NSE, NSH, KGE, PBIAS, RMSE, rmod, AM and its category, Durbin–Watson) at the outlet and at every gauge with observations |
| `balance` | Mean annual catchment fluxes over the same period (mm/yr: rain, interception, infiltration, ET, percolation, surface runoff, interflow, groundwater flow, total runoff) and the change in groundwater storage |
| `discharge` | Outlet discharge: mean, maximum and its time, minimum, mean of each component |

## Baselines

`--save-baseline FILE` keeps the base run's `evaluation`, `balance` and `discharge`
(no paths or timings). `--baseline FILE` or `compare-reference` compares a new run
with it: every number must agree within a relative tolerance (default 10⁻⁶, absolute
below 1), and every text value (period, AM category, time of the peak) must be the
same. The command exits with 1 and lists the differences otherwise.

When a model change is meant to change results, regenerate the baseline in the same
pull request and say why in its description.

## Test basins

| Basin | Where | Command | Baseline |
|---|---|---|---|
| synthetic | Generated: `rffm-wetspa synthetic DIR --basin` (nested, 3 subbasins, 730 daily steps; scenarios `semi` and `dry`) | `rffm-wetspa reference DIR --all-scenarios --warmup-days 180` | [`python/tests/data/reference_synthetic.json`](../python/tests/data/reference_synthetic.json), checked in CI on every push |
| project1 | Private, outside the repositories (`testbasins/project1/`) | `rffm-wetspa import-legacy path/to/project1 -o testbasins/project1/run/wetspa.json --output-dir output`, then `rffm-wetspa reference testbasins/project1 --warmup-days 365` | Kept with the basin data, never committed |
| DMIP2 Oklahoma | [`testbeds/dmip2/`](../testbeds/dmip2/), five parent basins with their interior gauges, hourly 1995–2006 | `rffm-wetspa testbed testbeds/dmip2 --data DIR`, see [dmip2-testbed.md](dmip2-testbed.md) | `testbeds/dmip2/baseline.json`, checked every week |

project1's legacy parameter set does not fit the observed discharge
([benchmarks.md](benchmarks.md)); its reference run documents that starting point, and
the calibrated set of #20 becomes `scenarios/calibrated.json`.
