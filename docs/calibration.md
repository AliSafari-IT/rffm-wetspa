# Calibration

`rffm_wetspa.calibration` calibrates the global parameters of either model variant,
semi-distributed (`model = "semi"`) or fully distributed (`model = "distributed"`),
against observed discharge at the outlet or at a gauge. The modeller chooses the
parameters, an objective and one or more methods; several methods run at the same budget
of model runs so that they can be compared on equal terms.

It replaces the PEST set-up of the legacy code (`legacy/*PEST*`) and implements the
calibration method of the thesis ([T] chapter 4, see [science-roadmap.md](science-roadmap.md)).
It is pure Python, like the rest of the package; the cost of a calibration is the model
runs.

## Methods

| `--method` | Algorithm | Search | Notes |
|---|---|---|---|
| `gml` | Gauss–Marquardt–Levenberg, the method of PEST | local | Least-squares objectives only. Jacobian by forward differences (1 % of each range, PEST's `derinc`), three Marquardt λ values tried per iteration. `--starts N` restarts from random points and keeps the best (the thesis used PEST's PD_MS2 driver for this; the PEST++ route below uses Sobol or Latin hypercube starts) |
| `dds` | Dynamically Dimensioned Search (Tolson & Shoemaker, 2007) | global | Good default for expensive models and small budgets |
| `sce` | Shuffled Complex Evolution, SCE-UA (Duan et al., 1992) | global | 2n+1 points per complex; stops early when the population has converged |
| `de` | Differential evolution, rand/1/bin (Storn & Price, 1997) | global | One generation is one parallel batch |
| `lhs` | Latin hypercube sample of the whole budget | global | Baseline for the others, and a sample for GLUE-type analyses |

All methods search each parameter scaled to [0, 1] within its bounds, on a log scale for
`ki`, `kg`, `p_max` and `m8`, as PEST's `partrans=log` does.

## Objectives

| `--objective` | Minimised | Least squares |
|---|---|---|
| `sse` | Σ (Qo − Qs)², PEST's default | yes |
| `nse` | 1 − NSE (same optimum as `sse`) | yes |
| `log_nse` | 1 − NSE of log flows (low flows) | no |
| `kge` | 1 − KGE | no |
| `am` | 1 − aggregated measure AM (Safari et al., 2012) | no |
| `boxcox` | Σ η², η the Box-Cox transformed residuals | yes |
| `boxcox_arima` | Σ ε², ε the ARIMA(p, d, q) disturbances of η | yes |

### Box-Cox + ARIMA ([T] §4.3)

Published as Safari & De Smedt (2015), *J. Hydrol. Eng.*, doi:10.1061/(ASCE)HE.1943-5584.0001141;
summary and PDF in [references/](references/README.md).

1. Discharges are Box-Cox transformed, q = ((Q + offset)^λ − 1)/λ, so that the residual
   variance does not grow with the flow. Without `--lambda`, λ is estimated as in the
   thesis: a first calibration with λ = 1 on 40 % of the budget, the maximum-likelihood
   λ of its residuals (profile likelihood with the Jacobian of the transform, [T]
   eq. 4.6–4.7), then a calibration with that λ from the first optimum.
2. An ARIMA(p, d, q) model (`--arima 2,1,0` by default, as in [T]) turns the transformed
   residuals into disturbances ε. Its coefficients φ and θ are calibrated **together with
   the model parameters**, between −0.99 and 0.99; φ starts from a least-squares AR fit
   to the residuals of the starting parameters.
3. Σ ε² is minimised from t = max(p, q) + d + 1 ([T] eq. 4.11).

The report gives the Durbin–Watson statistic of the final residuals (≈ 2 when they are
white noise), λ and the ARIMA coefficients.

## Results

For least-squares objectives the optimum is analysed as PEST does, at the cost of one
extra run per parameter: standard errors, linear 95 % confidence intervals, the
correlation matrix, and composite scaled sensitivities with their rank. These intervals
assume independent, homoscedastic residuals. With `sse` on discharge they are usually far
too narrow; the Box-Cox + ARIMA objective is what makes them meaningful (the tests show
both on a model with known parameters).

Every result also has NSE, log-NSE, NSH, KGE, PBIAS, RMSE, rmod, AM and its category for
the calibration period and, when given, the validation period, the number of runs, the
time taken and the trace of the best objective value against runs.

## Semi- then fully distributed

The workflow of #17: calibrate the fast semi-distributed model over the wide ranges,
narrow the ranges around its optimum (`narrow_ranges`, by default to a quarter of each
range), then calibrate the distributed model within them from that optimum.
`--two-stage` does this with the chosen method for both stages.

## Command line

```bash
rffm-wetspa calibrate project.json \
  --method gml --method dds --method sce \
  --objective boxcox_arima --arima 2,1,0 \
  --params k_run,p_max,k_ep,g_max,ki,kg --range kg=0.0001:0.01 \
  --calibration 1999-01-01..2009-12-31 --validation 2010-01-01..2014-12-31 \
  --budget 500 --workers 8 --starts 4 --seed 1 \
  -o calibration.json --save-config calibrated.json
```

Periods are inclusive; steps before the calibration period are a warm-up. `--model`
overrides the configuration's variant and `--target` names a gauge instead of the
outlet. Without `--params` the six parameters of the thesis are calibrated (m1 = `k_run`,
m2 = `p_max`, m3 = `k_ep`, m4 = `g_max`, m5 = `ki`, m6 = `kg`) within the ranges of
[parameterization.md](parameterization.md), converted to the model step.
`calibration.json` holds the comparison table and the full result of every method;
`--save-config` writes the configuration with the best parameters.

## Python

```python
from rffm_wetspa import WetSpaConfig
from rffm_wetspa.calibration import (
    Objective, WetSpaSimulator, calibrate, compare, comparison_table,
    narrow_ranges, parameter_specs,
)

cfg = WetSpaConfig.load("project.json")
specs = parameter_specs(["k_run", "p_max", "k_ep", "g_max", "ki", "kg"])
periods = dict(calibration=(start_cal, end_cal), validation=(start_val, end_val))

# compare methods on the semi-distributed model
semi = WetSpaSimulator(cfg.model_copy(update={"model": "semi"}))
results = compare(semi, specs, ["gml", "dds", "sce", "de"], "kge", budget=400,
                  workers=8, seed=1, **periods)
print(comparison_table(results))

# then the distributed model within narrowed ranges, thesis objective
best = max(results, key=lambda r: r.calibration["kge"])
dist = WetSpaSimulator(cfg.model_copy(update={"model": "distributed"}))
final = calibrate(dist, narrow_ranges(specs, best.parameters), "gml",
                  Objective("boxcox_arima", arima=(2, 1, 0)), budget=300,
                  auto_lambda=True, workers=8, starts=4, **periods)
```

Any function returning `(times, simulated, observed)` for a dict of parameter values can
stand in for `WetSpaSimulator`, so the same methods calibrate other models.

## PEST++ route

`rffm_wetspa.calibration.pestpp` and `rffm-wetspa pestpp` run the same problem with the
PEST++ suite, through pyEMU, instead of the built-in optimisers. This is the maintained
successor of the classic PEST + PD_MS2 set-up of the thesis. It needs
`pip install "rffm-wetspa[pestpp]"` (pyEMU, SciPy) and the PEST++ executables on `PATH`
(`get-pestpp :python`, installed with pyEMU).

| Step | What happens |
|---|---|
| Set-up (`--mode setup`) | A new folder with `rffm.pst` (written by pyEMU, version-2 control file), `params.tpl`, `sim.ins`, `forward_run.py` and `model.json`. Bounds and log transforms come from the parameter specs; derivative increments are 1 % |
| Residuals (`--objective`) | `sse` (discharge), `log`, `boxcox` (λ from `--lambda`, or estimated by maximum likelihood from the starting parameters), or `boxcox_arima`, where the forward run writes the ARIMA disturbances as observations with target 0 and φ, θ are PEST parameters in group `arima` |
| Multi-start GML (`--mode glm`) | `pestpp-glm` from `--starts` points: the specs' initial values, then a scrambled Sobol (`--sampler sobol`) or Latin hypercube (`lhs`) sample from `scipy.stats.qmc`. The trajectory with the lowest Φ wins |
| Parallel runs (`--workers N`) | Each pestpp run is a PANTHER master with N local workers over TCP/IP; the folder can also be copied to other machines and started as workers there |
| Ensemble (`--mode ies`) | `pestpp-ies` with `--reals` realisations and `--noptmax` iterations, for many parameters (fully distributed set-ups) or when the posterior parameter spread is needed. Reports the mean, standard deviation and 5/50/95 % quantiles of each parameter |

```bash
rffm-wetspa pestpp project.json --mode glm --objective boxcox_arima --arima 2,1,0 \
  --starts 8 --sampler sobol --workers 8 --calibration 1999-01-01..2009-12-31 \
  --directory pestpp-run -o pestpp.json --save-config calibrated.json
```

The PEST++ tests run in CI with the real executables (job *PEST++ route*): a twin
experiment where pestpp-glm recovers known parameters, a Box-Cox + ARIMA run with PANTHER
workers, a pestpp-ies ensemble and the command line.

## Not yet

* Predictive uncertainty ([T] §4.4, roadmap package 5) and multi-objective search.
