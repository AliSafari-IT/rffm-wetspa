# Benchmarks

## project1 test basin

A real catchment, used as the platform's first full-size test case. Its data are not in
this repository.

| | |
|---|---|
| Grid | 2188 × 1608 cells at 30 m; **1,998,167** active cells (1,798 km²), 14 subbasins |
| Period | 1999-01-01 – 2009-12-31, daily (`dt_hours = 24`, 4,018 steps) |
| Forcing | 7 rainfall/PET stations (Thiessen), no snow |
| Parameters | From the legacy `input.txt` (11-parameter format, calibrated with an older legacy version); `gws_exp = 1` |
| Routing | `outlet` |
| Maps | runoff, interflow, recharge, moisture, evapotranspiration over the whole period |

### Performance

Release build (gfortran 14, `-O2`), one core of a laptop CPU, in Docker:

| Mode | Wall time | Per cell-step |
|---|---|---|
| corrected | 600 s (10.0 min) | 75 ns |

The run is serial: issue #5 tracks OpenMP parallelisation of the cell loop.

### Water balance and fit (corrected mode)

Mean annual values over the catchment:

| Term | mm/yr |
|---|---|
| Rainfall | 697.8 |
| Evapotranspiration | 475.4 |
| Surface runoff | 157.6 |
| Interflow | 2.9 |
| Groundwater flow | 66.7 |
| **Simulated discharge** (12.94 m³/s) | 227 |
| **Observed discharge** (9.04 m³/s) | 158 |

Against observed daily discharge at the outlet: NSE −0.12, log-NSE 0.02, KGE 0.29,
PBIAS +43 %.

The legacy parameter set does not fit in corrected mode: it overestimates volume,
mainly through surface runoff. Recalibration is tracked in issue #4.

### Reproduce

```bash
rffm-wetspa import-legacy path/to/project1 -o project1.json --output-dir out
```

```bash
rffm-wetspa run project1.json
```
