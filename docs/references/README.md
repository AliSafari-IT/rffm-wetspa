# References

Papers behind the model and its calibration. The PDFs are kept here for the project team.
Check each publisher's terms before sharing them outside this private repository.

## Safari & De Smedt (2015): Box-Cox + ARIMA calibration

Safari, A., De Smedt, F. (2015). Improving the confidence in hydrologic model calibration
and prediction by transformation of model residuals. *Journal of Hydrologic Engineering*
(ASCE), 04015001. doi:[10.1061/(ASCE)HE.1943-5584.0001141](https://doi.org/10.1061/(ASCE)HE.1943-5584.0001141).
PDF: [Safari_DeSmedt_2015_JHydrolEng_BoxCox_ARIMA.pdf](Safari_DeSmedt_2015_JHydrolEng_BoxCox_ARIMA.pdf).

The journal version of chapter 4 of the thesis ([T] in [science-roadmap.md](../science-roadmap.md)),
and the source of the `boxcox_arima` objective in [calibration.md](../calibration.md).

* **Set-up:** WetSpa on the Illinois River basin (DMIP2), 30 m grid, hourly steps,
  1996–2006. Calibration on 1996–2002, validation on 2002–2006, against the river flow at
  Tahlequah. The six global parameters m1–m6 were calibrated with PEST (GML), started from
  several points in the parameter space (Skahill & Doherty, 2006) to avoid local minima.
* **Problem:** with plain least squares the residuals grow with the flow
  (heteroscedastic) and are strongly autocorrelated at an hourly step. Both break the
  assumptions of ordinary least squares, so the parameter estimates, their confidence
  intervals and the prediction uncertainty are unreliable.
* **Method:**
  1. Box-Cox transform the observed and simulated discharge. λ is estimated by maximum
     likelihood, iterated with the model parameters; λ = 0.242 for this basin.
  2. Fit an ARIMA(2,1,0) model to the transformed residuals. The order was chosen from the
     autocorrelation and partial autocorrelation functions.
  3. Calibrate the WetSpa parameters and φ1, φ2 together by minimising the sum of the
     squared ARIMA disturbances. The Durbin–Watson statistic of the disturbances is then
     close to 2.
* **Findings:**
  * The fit statistics change little, but the parameter estimates get realistic
    confidence intervals, and the model prediction uncertainty is strongly reduced.
  * The baseflow recession coefficient m6 is the most sensitive parameter.
  * A reverse calibration (on 2002–2006, validated on 1996–2002) gives better scores,
    because the flow regimes of the two periods differ significantly.

In this repository: `Objective("boxcox_arima")` with `auto_lambda` in
`rffm_wetspa.calibration` (built-in optimisers), and `--objective boxcox_arima` in
`rffm-wetspa pestpp` (PEST++). There the ARIMA coefficients are PEST parameters and the
disturbances are observations with target 0, as in the paper.
