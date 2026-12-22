# Science roadmap: building on the WetSpa DMIP2 work

This plan carries the methods of the WetSpa DMIP2 studies into the RFFM version of the
model. Sources:

* **[T]** A. Safari (2012), *Study and development of a distributed hydrologic model,
  WetSpa, applied to the DMIP2 basins in Oklahoma, USA*, PhD thesis, VUB.
* **[J1]** Safari, De Smedt & Moreda (2012), WetSpa model application in DMIP2,
  *J. Hydrol.*, doi:10.1016/j.jhydrol.2009.04.001.
* **[J2]** Safari & De Smedt (2014), Improving WetSpa model to predict streamflows for
  gaged and ungaged catchments, *J. Hydroinform.* 16(4), doi:10.2166/hydro.2013.216.
* **[S]** Smith et al. (2012), Results of the DMIP 2 Oklahoma experiments, *J. Hydrol.*,
  doi:10.1016/j.jhydrol.2011.08.056.

Symbols: the papers call the global parameters m1…m6; in the code they are
`k_run` (m1), `p_max` (m2), `k_ep` (m3), `g_max` (m4), `ki` (m5) and `kg` (m6).

## Overview

| # | Work package | Source | Depends on | Status |
|---|---|---|---|---|
| 1 | Evaluation statistics (MB, rmod, NSL, NSH, AM and its categories, Durbin–Watson) | [J1] §3, [J2] Eq. 10–15 | – | **Done** (`rffm_wetspa.metrics`) |
| 2 | Outputs at several gauges (parent basin and interior points) | [J2], [T] ch. 3 | – | **Done** (`gauges`, `gauges.csv`), #6 |
| 3 | Event-based evaluation (peak size, peak timing, event volume) | [S], legacy `VMM_Evaluation_2018AM` | 1 | Issue #12 |
| 4 | Calibration: Box-Cox + ARIMA error model, multi-start search | [T] ch. 4 | 1 | Issue #4 |
| 5 | Predictive uncertainty (low, medium and high flows, largest peak) | [T] ch. 4.4 | 4 | Issue #13 |
| 6 | Runoff coefficient for high flows (antecedent effective rainfall) | [T] Eq. 4.14, [J2] Eq. 3 | – | **Implemented** (`runoff_scheme = 'antecedent'`); to be evaluated on DMIP2, #8 |
| 7 | Per-subbasin baseflow recession from Boussinesq | [T] ch. 5, [J2] Eq. 4–9 | 2 | Issue #9 |
| 8 | DMIP2 Oklahoma testbed: data, set-up, reproduction targets | [J1], [J2], [S] | 2, data pipeline | Running ([dmip2-testbed.md](dmip2-testbed.md)); talo2 does not reach the published AM yet, #10 |
| 9 | Nested-basin validation: calibrate parent, predict interior points as ungauged | [J2] | 2, 4, 8 | Issue #11 |
| 10 | Benchmarks against lumped models | [S] | 3, 8 | Issue #14 |

Suggested order: 2 → 4 → 8 → 6 and 7 (each tested on 8) → 9 → 3, 5, 10. Packages 6 and 7
change the model, so each is a new switch whose default stays the current behaviour
until the DMIP2 results confirm it.

## 1. Evaluation statistics (done)

`rffm-wetspa evaluate` and `metrics.summary` now report, besides NSE, log-NSE, KGE,
PBIAS and RMSE:

* `rmod` = r · min(σo, σs) / max(σo, σs), the modified correlation coefficient
  (McCuen & Snyder);
* `nse_high` (NSH), Nash–Sutcliffe weighted by (Qo + Q̄o), which stresses peaks;
* `am` = (rmod + NS + 1 − |MB|) / 3, with the categories from [J1]:
  excellent > 0.85, very good 0.70–0.85, good 0.55–0.70, poor 0.40–0.55, very poor < 0.40;
* `durbin_watson` for the residuals: about 2 when they are uncorrelated.

The platform should use AM and its categories as the headline score in reports and in the
UI, with NSH and NSL next to it for flood and low-flow use.

## 2. Outputs at several gauges (done)

Implemented as described below; see the Gauges section of io-spec.md. Gauges are at
subbasin outlets, so interior DMIP2 gauges need subbasins delineated at them.


Nested validation and per-subbasin recession both need discharge at more than one
location. Extend the configuration with a list of gauges (name and grid cell, or subbasin
id) and write one discharge column per gauge, routed from the cells upstream of it. The
river IUH already gives the travel time per link, so the change is in
`groundwater_and_routing` and the outputs. Observed series get one column per gauge.

## 3. Event-based evaluation

[S] scored DMIP2 models per event (runoff volume, peak flow, peak timing) against lumped
benchmarks, and the legacy `VMM_Evaluation_2018AM.f90` already selects peaks larger than
3× the mean flow. Port that to `rffm_wetspa.events`:

* detect events from observed discharge;
* report peak difference (%), peak timing error (h), and event volume and bias per event,
  with summaries.

For a flood platform these are the numbers operators look at first.

## 4. Calibration ([T] ch. 4)

The thesis method, published as Safari & De Smedt (2015, J. Hydrol. Eng., see
[references/](references/README.md)):

1. **Box-Cox** transform discharges, q = (Q^λ − 1)/λ, so that residuals do not grow with
   flow. λ is estimated by maximum likelihood ([T] Eq. 4.6–4.7), iterated with the model
   parameters; [T] found λ = 0.242.
2. Fit an **ARIMA(p, 1, 0)** error model to the transformed residuals
   ηt = qo,t − qs,t, giving white-noise disturbances εt. The AR parameters φ1…φp are
   calibrated together with the model parameters. [J2] used p = 1–3 depending on the
   basin.
3. **Minimise Σ εt²** from t = p + d + 1 with a local Gauss–Marquardt–Levenberg search
   (PEST), restarted from several points (PD_MS2 multi-search driver) to avoid local
   minima.
4. Check: Durbin–Watson of εt ≈ 2, εt roughly normal, and parameter confidence intervals
   and sensitivities ranked.

Implemented in `rffm_wetspa.calibration` (#4), see [calibration.md](calibration.md):
the Box-Cox + ARIMA objective with λ estimated by maximum likelihood, a PEST-style
Gauss–Marquardt–Levenberg search with random multi-start, DDS, SCE-UA, differential
evolution and Latin hypercube sampling as alternatives that can be compared at the same
budget, parallel runs, and a report with confidence intervals, sensitivities, λ, φ,
Durbin–Watson and the metrics of the calibration and validation periods. It needs no
NumPy or SciPy. The same problem also runs with PEST++ (pestpp-glm from Sobol or Latin
hypercube starts, PANTHER workers, pestpp-ies) through pyEMU.

## 5. Predictive uncertainty ([T] §4.4)

The thesis used PEST predictive analysis for four key predictions in the validation
period: mean of low flows, mean of medium flows, mean of high flows, and the largest
peak. It found the model systematically under-predicts the largest peak, which motivated
package 6.

Provide:

* linear (first-order, from the calibration Jacobian) predictive uncertainty for those
  four predictions;
* later, an ensemble from the parameter posterior.

For RFFM this produces the uncertainty bands on inflow hydrographs that the hydraulic
models and flood maps need.

## 6. Runoff coefficient for high flows ([T] Eq. 4.13–4.14, [J2] Eq. 1–3)

The original model caps the actual runoff coefficient at the potential coefficient C:
C_at = C · (θ/θs)^α. This is why peaks are underestimated. The modification: when the
antecedent effective rainfall CPe (rainfall on the surface minus interception,
evaporation and infiltration) of the previous step exceeds a threshold m7,

  C_at = 1 − exp(−PI_t / m8)

where PI_t is the rainfall intensity (mm/h) and m8 (mm/h) a scaling parameter. It does
not affect low flows ([T]). In [J2] it improved AM for all five parent basins and NSH
for 14 of 15 subbasins.

Implementation:

* new parameters `m7` (mm) and `m8` (mm/h);
* switch `runoff_scheme = 'original' | 'antecedent'`;
* new per-cell state `cpe`;
* unit tests: the scheme is identical to the original below m7, C_at → 1 for intense
  rain, and the water balance still closes.

**Status:** implemented as described below. CPe accumulates the rainfall excess of each
cell (surface water after interception, evaporation and infiltration, before depression
storage). The scheme applies to pervious cells only: impervious and no-soil cells keep a
coefficient of 1. It still needs evaluation on DMIP2 (package 8).

**Reset between events (decided 2026-12-19):** CPe is emptied once it has not rained for
`cpe_reset_hours` hours (default 24 h, configurable). The papers do not specify a reset.

## 7. Per-subbasin baseflow recession ([T] ch. 5, [J2] Eq. 4–9)

Today each subbasin's recession coefficient is kg scaled by its slope
(`kg_sub = kg · slope_sub / slope_mean`). [J2] found kg (m6) the most sensitive
parameter and showed that a value calibrated on the parent basin does not transfer to
interior subbasins.

The Boussinesq/Maillet solution gives, per subbasin,

  kg_sub = π² D / (4 L²) ≈ 2.467 D / L²,  with L = A / (2 l)

where:

* D = K·H/φ (m²/d) is the aquifer dissipation coefficient, a single calibrated parameter
  replacing kg;
* A is the subbasin area;
* l is the length of its perennial stream, computed from the `link` grid (river cells ×
  cell size, √2 for diagonal steps).

Implementation:

* switch `groundwater_scheme = 'slope' | 'boussinesq'` and parameter `d_aquifer`;
* this requires a linear reservoir (`gws_exp = 1`);
* write each subbasin's L, l and kg_sub to `run.json` so they can be checked.

## 8. DMIP2 Oklahoma testbed

The DMIP2 Oklahoma basins are the best-documented validation set for WetSpa: the thesis
gives calibrated parameters and AM values for 5 parent basins and 16 interior gauges
([J2] Tables 2–8). NWS still lists the data (hourly NEXRAD multisensor precipitation
4 km, DEMs, flow directions, soils, USGS hourly flows, NARR forcing) on its
[DMIP2 data page](https://www.weather.gov/owp/oh_hrl_dmip_2_data_link), but the precipitation
and terrain files are gone. The testbed uses public replacements; see
[dmip2-testbed.md](dmip2-testbed.md) for the set-up and the first results.

* **rffm-data-pipeline:** download and convert to WetSpa grids and station or grid forcing.
  This uses gridded forcing (issue #7, implemented), since the thesis forced the model with the
  4 km radar grid.
* **Periods:** warm-up 1995-10-01 to 1996-09-30; calibration 1996-10-01 to 2002-09-30;
  validation 2002-10-01 to 2006-09-30. Hourly steps.
* **Acceptance targets:**
  * with the thesis parameter sets, AM for the parent basins within the same category as
    [J2] Table 7, e.g. Illinois River at Tahlequah (TALO2) "excellent", AM 0.87;
  * the modified model (packages 6 and 7) improves AM for the parent basins, as in [J2].

## 9. Nested-basin validation (ungauged prediction)

Following [J2]:

* calibrate on the parent gauge only;
* run once and score every interior gauge without further tuning, reporting AM, NSH and
  NSL per gauge and by basin size.

The thesis found:

* calibrating the parent basin does not guarantee good subbasin results;
* performance drops for small subbasins (< 100 km²), so hourly radar rainfall matters
  there.

These runs become a standing regression suite. A model change counts as an improvement
only if the parent-basin AM holds and the interior gauges do not get worse on average.

## 10. Benchmarks against lumped models

DMIP2 judged distributed models by their improvement over lumped models (SAC-SMA and
GR4J, [S]). A small lumped benchmark on the same forcing would show where the
distributed model earns its cost, which is a useful argument for platform users.

## Model owner decisions

1. ~~How is CPe reset between events?~~ Decided: emptied after `cpe_reset_hours` dry hours.
2. Should `antecedent` and `boussinesq` become the defaults once the DMIP2 results
   confirm them, or stay options?
3. Is the thesis code for the modified model and the ARIMA/PEST scripts
   (`ARIMA_Modelling_All.bat`, `PD_MS2` set-ups) still available somewhere? The repository
   only contains drivers that call them, and having them would let the regression
   harness cover the modified model too.
