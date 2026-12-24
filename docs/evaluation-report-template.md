<!-- Evaluation report template. The limits are those of acceptance-criteria.md.
     Copy one file per basin set and per use. Replace every <...>. Write "not scored" and the
     reason where a value is missing; never leave out a gauge or an event that failed. -->
# Evaluation of <basin or testbed>: <flood forecasting | water balance>

**Verdict: <accepted | accepted with restrictions | provisionally accepted, event checks pending | not accepted> for <use>.**
<One sentence: which rule decided it, with its value and limit.>
<If restricted: gauges or flow ranges that must not be used.>

## 1. Run

| Item | Value |
|---|---|
| Report date, author | <...> |
| Model version (git commit) | <...> |
| Model type | <distributed / semi-distributed> |
| Options that differ from the defaults | <e.g. drainage_exponent, runoff_scheme> |
| Settings file, run file (`run.json`) | <paths> |
| Time step, cell size | <1 h / 24 h>, <m> |
| Forcing, soil, land use and discharge sources | <...> |
| Warm-up | <start> to <end>, not scored |
| Calibration period | <start> to <end> |
| Validation period | <start> to <end> |
| Parameters | <calibrated here / published, source>; calibrated on gauge <parent> only |
| Calibration objective and budget | <...> |
| Criteria version | <commit or date of the approved thresholds> |

## 2. Acceptance check

Keep only the rows of the use being judged. "Result" is the worst parent gauge.

| Rule | Period | Limit | Result | Pass? |
|---|---|---|---|---|
| Parent AM | calibration | ≥ 0.70 (flood), ≥ 0.55 (balance) | <...> | <yes/no> |
| Parent AM | validation | ≥ 0.55 | <...> | <yes/no> |
| Parent NSE | both | ≥ 0.50 (flood) | <...> | <yes/no> |
| Parent NSH | both | ≥ 0.50 (flood) | <...> | <yes/no> |
| Parent PBIAS | calibration | within ±15 % | <...> | <yes/no> |
| Parent PBIAS | validation | within ±25 % | <...> | <yes/no> |
| Parent NSL | calibration | ≥ 0.50 (balance) | <...> | <yes/no> |
| Events with peak error within ±20 % | both | ≥ 70 % (flood) | <n of N> | <yes/no> |
| Events with peak time error within ±3 h | both | ≥ 70 % (flood) | <n of N> | <yes/no> |
| Interior gauges with AM ≥ 0.40, all basins together | each | ≥ two thirds | <n of N> | <yes/no/not assessed> |

## 3. Scores per gauge

One row per parent basin, gauge and period, parent gauge first, then interior gauges by
decreasing area. A gauge that lies in two parent basins gets rows under both.

| Parent basin | Gauge | Role | Area (km²) | Period | Observed (%) | AM | Category | NSE | NSH | NSL | KGE | PBIAS (%) | Use allowed? |
|---|---|---|---|---|---|---|---|---|---|---|---|---|---|
| <basin> | <name> | parent | <...> | calibration | <...> | <...> | <...> | <...> | <...> | <...> | <...> | <...> | <yes/no> |
| <basin> | <name> | interior | <...> | validation | <...> | <...> | <...> | <...> | <...> | <...> | <...> | <...> | <yes/no> |

PBIAS is positive when the model gives too much water. Gauges observed in less than half of
the period are listed as "not scored".

## 4. Compared with a reference

| Gauge | Period | AM, reference | AM, this run | Change | Same category or better? |
|---|---|---|---|---|---|
| <name> | <...> | <...> | <...> | <...> | <yes/no> |

Reference: <published scores with table number (#10) | previous accepted run (#11) | lumped model (#14)>.
For a model change (#11): parent AM held <yes/no>; mean interior AM <before> to <after>.

## 5. Flood events (flood forecasting only, needs #12)

Events: observed peaks of at least 3 × the mean observed flow. Selection settings: <window, separation>.

| Gauge | Period | Observed peak, time | Peak (m³/s) | Simulated (m³/s) | Peak error (%) | Time error (h) | Volume error (%) |
|---|---|---|---|---|---|---|---|
| <name> | <...> | <...> | <...> | <...> | <...> | <...> | <...> |

Median absolute errors: peak <...> %, time <...> h, volume <...> %. Largest observed flood: <...>.

## 6. Water balance

| Term (mm/yr) | Calibration | Validation |
|---|---|---|
| Rainfall | <...> | <...> |
| Evapotranspiration | <...> | <...> |
| Surface runoff | <...> | <...> |
| Interflow | <...> | <...> |
| Groundwater flow | <...> | <...> |
| Simulated discharge | <...> | <...> |
| Observed discharge | <...> | <...> |

## 7. Figures

1. Observed and simulated hydrograph: whole period, and the largest flood.
2. Flow duration curve with a log axis.
3. AM against catchment area, interior gauges marked.

## 8. Limits and next steps

* Failed rules and the likely cause: <...>
* Known data problems: <...>
* Uncertainty: <not assessed | see #13>
* What must change before the next evaluation: <...>
