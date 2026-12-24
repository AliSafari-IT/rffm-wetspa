# Acceptance criteria

The scores a model must reach before its results are published (issue #21, approved
2026-12-24). A model is accepted per use: flood forecasting or water balance. Evaluations
follow the [report template](evaluation-report-template.md).

The metrics are those of `rffm_wetspa.metrics`. In the basis column, **own choice** means
that no published limit was found for that metric or use; review these first when results
from more basins are available.

## Parent gauge

All rules of a use must pass.

| Metric | Flood forecasting (hourly) | Water balance (daily) | Basis |
|---|---|---|---|
| AM, calibration | ≥ 0.70 | ≥ 0.55 | Categories of [1], [2]. **Own choice:** "good" is enough for water balance |
| AM, validation | ≥ 0.55 | ≥ 0.55 | **Own choice:** one category lower than calibration for floods |
| NSE, both periods | ≥ 0.50 | reported only | [4], lower limit of "satisfactory". **Own choice:** using it for hourly flow |
| NSH, both periods | ≥ 0.50 | reported only | **Own choice**, copied from NSE |
| PBIAS, calibration | within ±15 % | within ±15 % | [4], "satisfactory" |
| PBIAS, validation | within ±25 % | within ±25 % | [5], "satisfactory", for monthly flow. **Own choice:** the looser limit for validation |
| NSL, calibration | reported only | ≥ 0.50 | **Own choice**, copied from NSE |
| Events with peak error within ±20 % | ≥ 70 % of events | not used | ±20 %: studies citing [8]. **Own choice:** the 70 % share |
| Events with peak time error within ±3 h | ≥ 70 % of events | not used | ±3 h: one study citing [8]; others use 1 h or 2 h. **Own choice:** the 70 % share |
| KGE | reported only | reported only | [6] advises against fixed limits. Above −0.41 the model beats the mean flow |

The event rules need the event scores of issue #12. Until these exist, a model can be
accepted for floods only provisionally.

## Interior gauges

In each period at least two thirds of the scored interior gauges reach AM 0.40, counted over
all basins of the evaluation together. Any gauge below 0.40 is named in the report and its
flows are not used. A period without any scored interior gauge is "not assessed".

This is an **own choice**, set at the level of the published model, not an independent
standard. In Tables 7 and 8 of [3], 14 of 15 interior results reach 0.40 in calibration and
11 of 16 in validation, with a lowest AM of 0.17. Gauges under two parent basins count twice.

## The AM limits applied to DMIP2

The parent AM limits for floods, applied to the results in [dmip2.md](dmip2.md)
(calibration / validation, semi-distributed model):

| Parent basin | Paper | Default options | Thesis drainage and soil |
|---|---|---|---|
| Tahlequah | 0.87 / 0.74, pass | 0.58 / 0.56, fail | 0.85 / 0.81, pass |
| Siloam Springs | 0.82 / 0.60, pass | 0.54 / 0.50, fail | 0.85 / 0.80, pass |
| Eldon | 0.70 / 0.69, pass | 0.47 / 0.45, fail | 0.74 / 0.79, pass |
| Tiff City | 0.63 / 0.54, fail | 0.32 / 0.35, fail | 0.60 / 0.69, fail |
| Blue | 0.66 / 0.58, fail | 0.49 / 0.47, fail | 0.74 / 0.32, fail |

## Details of the scores

* **AM categories.** A limit belongs to the higher category: an AM of 0.70 is "very good".
* **NSL.** 1/100 of the mean observed flow is added to every flow before the logarithm, as
  [7] advises, so that a few zero flows do not decide the score. Before 2026-12-24 it was
  0.000001; older NSL values cannot be compared with new ones.
* **PBIAS** is positive when the model gives too much water. [5] uses the opposite sign.
* **Coverage.** The DMIP2 testbed scores a gauge only with observations in at least half of
  the period. Other commands do not check this yet, so the report must state it.

## Sources

1. Safari, De Smedt & Moreda (2012), J. Hydrol., doi:10.1016/j.jhydrol.2009.04.001. Not
   opened for this document; its categories are repeated in [2].
2. Safari & De Smedt (2015), J. Hydrol. Eng., see [references](references/README.md).
3. Safari & De Smedt (2014), J. Hydroinform. 16(4), doi:10.2166/hydro.2013.216. Values as
   stored in `rffm_wetspa.dmip2`.
4. Moriasi et al. (2015), Trans. ASABE 58(6), Table 9. Not opened; limits as given in the
   [HEC-HMS manual](https://www.hec.usace.army.mil/confluence/hmsdocs/hmsum/latest/hydrologic-simulation/viewing-calibration-results).
5. Moriasi et al. (2007), Trans. ASABE 50(3),
   [Table 4](https://swat.tamu.edu/media/1312/moriasimodeleval.pdf).
6. Knoben, Freer & Woods (2019), [HESS 23](https://hess.copernicus.org/articles/23/4323/2019/).
7. Pushpalatha et al. (2012), J. Hydrol. As cited by Santos et al. (2018),
   [HESS 22](https://hess.copernicus.org/articles/22/4583/2018/hess-22-4583-2018.html).
8. GB/T 22482-2008, Chinese standard for hydrological forecasting. Not opened; studies citing
   it use 20 % with [3 h](https://www.mdpi.com/2073-4441/17/8/1154/html),
   [2 h](https://www.frontiersin.org/articles/10.3389/frwa.2025.1617212/full) or
   [1 h](https://www.mdpi.com/2073-4441/17/15/2216).
