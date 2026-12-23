# Review of the legacy WetSpa code

This review covers the code as it was imported into this repository (now under
[`legacy/`](../legacy)). It records what the code does, how it is organised, and the
defects found while porting it. Each defect is reproduced by the new core when
`legacy_compat = .true.`, so published results can still be regenerated, and fixed in
the default (corrected) mode.

## What is in `legacy/`

| Group | Files | Status |
|---|---|---|
| Fully distributed model (2018) | `WetSpa_FullDist.f90`, `WetSpa_Module.f90` | **Ported** to `core/` |
| Semi-distributed model (2009–2018) | `WetSpa_SemiDist.f90` (= `RelDir_VMM_Model1_PEST.f90`), `model1.f90`, `VMM_Model1_2018.f90`, with `Mean_SP.f90` and `RelDir_VMM_Subbasins_P_PET_T.f90` | **Ported** (#3): `model = 'semi'`; legacy mode reproduces the chain (regression) |
| Fully distributed variants (2009–2018) | `model2.f90`, `VMM_Model2_2018*.f90`: despite the series names, "Model2" is the fully distributed model, "Model1" the semi-distributed one | Superseded by the 2018 port |
| Pre/post-processing | `iuh.f90`, `mean*.f90`, `Subbasins_P_PET_T*.f90`, `water_balance.f90`, `FloodFrequencyAnalysis.f90` | IUH ported; others not needed by the core |
| Calibration / evaluation | `*_PEST*.f90`, `Model_Evaluator.f90`, `CalVal_Evalu.f90`, `VMM_Evaluation*.f90` | Replaced by `rffm_wetspa.metrics` |
| Per-basin copies | `DeAA/`, `Molenbeek1/`, `Slovakia/`, `TestBasin/`, `Kerkebeek/`, ... | Copies of the same sources; reference only |
| Duplicates | `* - Copy.f90`, `* - kopie.f90`, `*_archived*.f90` | Reference only |
| Build/run scripts | `*.bat` (hard-coded `G:\`, `D:\` paths) | Replaced by CMake and the CLI |
| Data | `Temp_Model2/*.TXT` (≈80 MB grids as row/col/value text) | Reference only |

## Model processes

Per grid cell and time step, in this order (`core/src/wetspa_processes.f90`):

1. **Snow**: degree-day accumulation below `t0`, melt `k_snow*(T-t0) + k_rain*P*(T-t0)` above it.
2. **Interception**: seasonal capacity between `interc_min` and `interc_max`
   (sinusoid peaking in summer), evaporation at potential rate.
3. **Rainfall excess / infiltration**: runoff coefficient `C * (SM/porosity)^cp`, where
   `cp` depends on rainfall intensity (`k_run`, `p_max`); impervious fraction for urban
   cells; saturation excess above 90 % of porosity.
4. **Depression storage**: exponential filling, evaporation, infiltration of ponded water.
5. **Soil evaporation / transpiration**: potential rate scaled between wilting point
   and field capacity; reduced to 30 % on urban cells.
6. **Percolation** (groundwater recharge): Brooks-Corey `K * Se^n` above field capacity.
7. **Interflow**: `ki * slope * K * Se^n` above field capacity.

Per subbasin: a **groundwater reservoir** `Q = kg_sub * G^gws_exp` with
`kg_sub = kg * slope_sub / slope_mean`, and evaporation from groundwater.
**Routing** uses the first-passage-time IUH per cell (to the outlet, or to the subbasin
river then per river link) and per river link for groundwater flow.

## Structure and modularity of the legacy code

* One 117 kB module holds all state as ~250 global variables; the model routine is
  ~1300 lines with the physics inlined in a cell loop, I/O, progress bars and
  error handling interleaved.
* Behaviour is selected by side effects: the runtime-message switch also changes the
  physics (see bug 1), the IUH routine changes the routing choice (bug 2).
* Paths are Windows-only and derived from the current directory
  (`..\Model\Program` → `..\ArcView\ASCii`); files are found by fixed names.
* Interactive prompts (`Press return`, questionnaires that rewrite `Input.txt`) block
  unattended runs; the model shells out to `MD`, `Copy`, `Del` and `Model_Evaluator.exe`.
* No tests; many near-identical copies make it unclear which version is current.

The new core keeps the equations and their order but separates them into pure,
unit-testable procedures with explicit inputs and outputs (see
[architecture.md](architecture.md)).

## Defects found

Severity: **high** changes results noticeably in common set-ups; **medium** in specific
set-ups; **low** small effect or failure modes only.

| # | Defect | Severity | Effect |
|---|---|---|---|
| 1 | With runtime messages **ON**, all cells are put in subbasin 1 (`Watershed=1`, `nSubs=1`) and the program sleeps 19 s. | high | Groundwater is lumped into one reservoir only when messages are shown: results depend on a display switch. |
| 2 | The IUH routine overwrites the global routing choice (`LChoice` ends at 3). | high | On any run that computes the IUH files (the first run of a project), routing is always *cell → river → outlet*, whatever SimInfo says. Later runs honour it. |
| 3 | Snowmelt variable not reset when T > t0 and no snow is left. | high | The last melt amount (from any cell) is added to net rain on every warm step: water is created. **≈ +37 % discharge** on the synthetic snow test. |
| 4 | On frozen steps a `GOTO` skips adding the routed flow that arrives at that step. | medium | Water in transit from a cell is lost whenever that cell freezes. |
| 5 | Header of `thiessen_t.asc` is never skipped (header loop covers units 10–160, the file is unit 170). | medium | Snow runs crash unless the temperature Thiessen grid has no header. |
| 6 | Cells without depression capacity (`depression = 0`) drop their rainfall excess (`v_rs = 0`). | medium | Surface runoff from those cells vanishes. |
| 7 | Daily (Δt > 1 h) cell IUHs: the work buffers are never cleared between cells, and start/end indices carry over from the previous cell. | medium | Each cell's daily IUH is mixed with earlier cells'. |
| 8 | River IUHs are stored in an array sized by the longest *cell* IUH. | medium | When a river IUH is longer, ordinates are read beyond the array (undefined behaviour). Occurs with small river networks or long rivers. |
| 9 | Cell IUH length is capped at the *number of river cells*. | low | Truncates IUHs in catchments with few river cells; ordinates below 0.001 were also dropped, cutting the tail of broad IUHs. **Fixed in corrected mode (#2)**: no cap, each IUH ends where 99.9 % of its volume has arrived (analytic inverse-Gaussian CDF) and is rescaled to 1. On project1 this keeps on average 0.12 % (at most 0.8 %) of each cell's volume that was cut off. |
| 10 | Cells without a root zone (water bodies) are not converted to mm but still simulated. | medium | Their soil store mixes volume fractions with mm and can go negative. |
| 11 | Ponded water infiltrating replaces (instead of adding to) the infiltration of net rain. | low | Water lost when both happen in one step. |
| 12 | Full depression storage: the step's evaporation is not taken from the store. | low | Evaporation counted without leaving the store: water created. |
| 13 | Soil evaporation below the wilting point is negative. | low | Water created in very dry cells. |
| 14 | Interception storage can go negative when the seasonal capacity drops below it. | low | Small water creation. |
| 15 | Hourly IUHs are not renormalised after truncation; ordinates are rounded to 4 decimals by the intermediate `UH_*.txt` files. | low | A small part of routed volume is lost (< 0.1 % of discharge on the synthetic tests). |
| 16 | Leap years: any year divisible by 4 (incl. 1900), and once a leap year is seen February keeps 29 days. | low | Day-of-year shifts by one day; affects interception seasonality only. |
| 17 | NaN guards replace a NaN by an unrelated value (previous percolation of any cell; for interflow, the drainable water). | low | Only with parameters outside the feasible range. |
| 18 | Groundwater evaporation on the ET maps uses the date of the *last* time step for every step. | low | ET maps include groundwater ET outside the requested period. |
| 19 | With `nQ_sub > 0` and river routing, subbasin outflow adds interflow and groundwater into the surface-runoff series routed to the outlet. | medium | Double counting at the outlet. Not ported (subbasin outputs are redesigned, see roadmap). |
| 20 | `k_imp` (impervious fraction) is the running maximum of the runoff coefficient over the cells read so far. | medium | Order dependent. **Fixed in corrected mode (#2)**: per cell, from `imperviousness.asc` where given, else from the urban cell's own runoff coefficient. |
| 21 | With 11 parameters in `Input.txt`, `GWS_Exp` is undefined (0 in practice: constant groundwater outflow). | medium | The importer and the new core default it to 1 (linear reservoir, the WetSpa default). |
| 22 | Percolation and interflow are not limited by the water above field capacity. | high | With daily steps and permeable soils one step can drain the soil below field capacity, even below zero (water created; the runoff coefficient then becomes NaN, turned into 0 by `MAX`). |
| 23 | Soil evaporation is not limited by the water above the residual content. | low | Soil moisture can drop below the residual content. |
| 24 | The exponent of the runoff formula can drop below 1, and below 0, when a step has more rain than `p_max`. | high | On dry soil the runoff can then be many times the rain. Safari (2012), Eq. 3.3, keeps the exponent at 1 or more: α = max[1, …]. **Fixed in corrected mode**. |
| 25 | Groundwater outflow and evaporation are not limited by the water in the store. | high | With a high `kg` more leaves than there is. With a very small `g_max` and `gws_exp` above 1 the store changes sign and grows without end. **Fixed in corrected mode**. |

## How the port is verified

`tools/legacy_harness/run_regression.py` compiles the legacy sources on Linux (only
`\` path separators are changed, in a scratch copy), runs both models on synthetic
catchments, and compares every column of `Q_tot.txt`/`Balance.txt` with the new
`discharge.csv`/`balance.csv`. With `legacy_compat = .true.` all values agree within
the 4-decimal precision of the legacy output files for daily and hourly steps, both
routing modes, with and without snow. CI runs this on every pull request.

The harness works around defects 2, 5 and 8 so that the comparison is well defined
(it runs the legacy model twice, strips the `thiessen_t.asc` header and uses rivers
wide enough to stay inside the legacy array bounds).

`--model semi` does the same for the semi-distributed model: it runs `WetSpa_FullDist`
for the subbasin IUH files, then `Mean_SP`, `RelDir_VMM_Subbasins_P_PET_T` and
`WetSpa_SemiDist`, and compares with `model = 'semi'`. Those programs spell their paths
in mixed case, so the harness lowercases every file name in its copy and runs them in
a lowercase project tree; it also patches three Intel Fortran extensions that gfortran
rejects (an empty `Print*,`, an implicitly real `Q_exist`, a real hour column written
with an `I` edit). The same 8 cases agree within the precision of the legacy files.

Two legacy details only show up in the semi-distributed chain: every intermediate
file (`Mean_SP.txt`, `Subbasin_*.txt`, `UH_Sub_*.txt`) is rounded to its print format
and read back, and the IUH routine carries the daily aggregation range of one cell
into the start and end search of the next. Legacy mode reproduces both.
