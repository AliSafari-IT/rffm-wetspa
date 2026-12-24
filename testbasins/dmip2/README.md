# DMIP2 test basins for the scheduled regression

The five parent basins of DMIP2 Oklahoma, 100 m cells, hourly from 1995-10-01 to 2006-09-30,
with their interior gauges:

| File | Basin | Interior gauges |
|---|---|---|
| `talo2.tar.xz` | Illinois River at Tahlequah | `wtto2`, `sloa4`, `savoy`, `elmsp`, `caves`, `knso2`, `sprin`, `wsilo` |
| `sloa4.tar.xz` | Illinois River at Siloam Springs | `savoy`, `elmsp`, `caves` |
| `eldo2.tar.xz` | Baron Fork River at Eldon | `dutch`, `peach` |
| `tifm7.tar.xz` | Elk River at Tiff City | `powel`, `lanag` |
| `bluo2.tar.xz` | Blue River at Blue | `connr` |

They are packaged for the model by rffm-data-pipeline (`rffm-maps dmip2 project`, `prepare`,
`forcing`, `package`; see its `docs/dmip2.md`). The temperature table is left out: snow is
off. To save space, all basins except Eldon also leave out the initial moisture grid, which
these runs do not read, and have grid values rounded to four significant digits.

The weekly workflow [`dmip2.yml`](../../.github/workflows/dmip2.yml) runs every basin with the
published WetSpa parameters and both models, and compares the scores with
`baseline-<basin>-<model>.json`. A deliberate model change updates them:

```bash
mkdir -p /tmp/testbed
for b in talo2 sloa4 eldo2 tifm7 bluo2; do
  tar -xJf testbasins/dmip2/$b.tar.xz -C /tmp/testbed
  for m in semi distributed; do
    rffm-wetspa dmip2 /tmp/testbed --basin $b --model $m -o /tmp/testbed/report/$b-$m \
      --save-baseline testbasins/dmip2/baseline-$b-$m.json
  done
done
```

Each job of the workflow also prints its `testbed.json`, which is the new baseline file.

All inputs are public: NOAA AORC v1.1 precipitation, USGS NWIS discharge and 3DEP
elevation, STATSGO soil texture and mean monthly evaporation from the DMIP2 pages, and ESA
WorldCover 2021 (© ESA WorldCover project, contains modified Copernicus Sentinel data,
CC BY 4.0), converted to WetSpa parameter grids.
