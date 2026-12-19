# Benchmarks

## project1 test basin

A real catchment, used as the platform's first full-size test case. Its data are not in
this repository.

| | |
|---|---|
| Grid | 2188 × 1608 cells at 30 m; **1,998,167** active cells (1,798 km²), 14 subbasins |
| Period | 1999-01-01 – 2009-12-31, daily (`dt_hours = 24`, 4,018 steps) |
| Forcing | 7 rainfall/PET stations (Thiessen), no snow |
| Parameters | From the legacy `input.txt` (11-parameter format, origin of the calibration unknown); `gws_exp = 1` |
| Routing | `outlet` |
| Maps | runoff, interflow, recharge, moisture, evapotranspiration over the whole period |

### Performance

Release build (gfortran 14, `-O2`), one core of a laptop CPU, in Docker:

| Mode | Maps | Wall time | Per cell-step |
|---|---|---|---|
| corrected | 5 maps | 600 s (10.0 min) | 75 ns |
| legacy-compatible | none | 474 s (7.9 min) | 59 ns |

The run is serial: issue #5 tracks OpenMP parallelisation of the cell loop.

Semi-distributed model (`model = 'semi'`, #3), same setup:

| Mode | Maps | Wall time |
|---|---|---|
| corrected | 5 maps | 28 s |
| legacy-compatible | none | 47 s |

That is 15–20 times faster, and nearly all of it is reading the 2-million-cell grids.
The 14 subbasin stores themselves take well under a second, so a calibration loop
that keeps the loaded inputs in memory would run in seconds per trial. Legacy mode is
slower because it reads the parameter grids twice (Mean_SP emulation and conversion).

With the same (uncalibrated) parameter set, the semi-distributed model fits the
observed discharge no worse than the distributed one: corrected NSE 0.04, KGE 0.34,
PBIAS +4 %; legacy-compatible NSE 0.00, KGE 0.17, PBIAS −14 %. Calibration (#4)
starts from here.

### Water balance and fit

Mean annual values over the catchment (mm/yr):

| Term | corrected | legacy-compatible |
|---|---|---|
| Rainfall | 697.8 | 697.8 |
| Evapotranspiration | 475.4 | 463.9 |
| Surface runoff | 157.6 | 155.9 |
| Interflow | 2.9 | 3.0 |
| Groundwater flow | 66.7 | 79.0 |
| **Simulated discharge** | 227 (12.94 m³/s) | 238 (13.55 m³/s) |
| **Observed discharge** | 158 (9.04 m³/s) | 158 |

Against observed daily discharge at the outlet:

| Metric | corrected | legacy-compatible |
|---|---|---|
| NSE | −0.12 | −0.17 |
| log-NSE | 0.02 | 0.02 |
| KGE | 0.29 | 0.25 |
| PBIAS | +43 % | +50 % |

The parameter set in `input.txt` does not reproduce the observed discharge in either
mode. It overestimates volume, mainly through surface runoff, so the poor fit is not
caused by the corrections. The set was probably calibrated with an older model version
or different inputs (its 11-parameter format predates `GWS_Exp`). The basin needs
recalibration, tracked in issue #4.

### Reproduce

```bash
rffm-wetspa import-legacy path/to/project1 -o project1.json --output-dir out
```

```bash
rffm-wetspa run project1.json
```
