# DMIP2 test basin for the scheduled regression

`eldo2.tar.xz` is the Baron Fork at Eldon, Oklahoma (808 km², 100 m cells, hourly from
1995-10-01 to 2006-09-30, interior gauges Dutch Mills and Peacheater Creek), packaged for
the model by rffm-data-pipeline (`rffm-maps dmip2 project`, `prepare`, `forcing`,
`package`; see its `docs/dmip2.md`). The temperature table is left out: snow is off.

The weekly workflow [`dmip2.yml`](../../.github/workflows/dmip2.yml) runs it with the
published WetSpa parameters and compares the scores with `baseline-semi.json` and
`baseline-distributed.json`. A deliberate model change updates them:

```bash
mkdir -p /tmp/testbed && tar -xJf testbasins/dmip2/eldo2.tar.xz -C /tmp/testbed
rffm-wetspa dmip2 /tmp/testbed --model semi --save-baseline testbasins/dmip2/baseline-semi.json
rffm-wetspa dmip2 /tmp/testbed --save-baseline testbasins/dmip2/baseline-distributed.json
```

All inputs are public: NOAA AORC v1.1 precipitation, USGS NWIS discharge and 3DEP
elevation, STATSGO soil texture and mean monthly evaporation from the DMIP2 pages, and ESA
WorldCover 2021 (© ESA WorldCover project, contains modified Copernicus Sentinel data,
CC BY 4.0), converted to WetSpa parameter grids.
