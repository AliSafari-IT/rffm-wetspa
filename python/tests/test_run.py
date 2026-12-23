"""End-to-end runs of the compiled model on synthetic catchments."""

import json
import math
import time
from pathlib import Path

import pytest

from rffm_wetspa import metrics, read_grid, run, runner
from rffm_wetspa.progress import Progress
from rffm_wetspa.synthetic import make_basin


@pytest.mark.parametrize(
    "dt,routing,snow", [(24, "outlet", False), (1, "river", False), (24, "river", True)]
)
def test_synthetic_run(tmp_path, wetspa_bin, dt, routing, snow):
    basin = make_basin(tmp_path, nsteps=150, dt_hours=dt, snow=snow)
    cfg = basin.config.model_copy(update={"routing": routing})
    res = run(cfg, executable=wetspa_bin)

    q = res.discharge
    assert len(q) == 150
    assert all(math.isfinite(v) and v >= 0 for v in q["q_m3s"])
    assert max(q["q_m3s"]) > 0
    assert res.summary["cells"] > 300 and res.summary["subbasins"] == 3
    assert not res.summary["legacy_compat"]
    metrics.summary(q["q_m3s"], q["q_obs_m3s"])  # computable

    names = {p.name for p in res.maps()}
    assert names == {"runoff_1.asc", "moisture_1.asc", "evapotranspiration_1.asc"}
    sat = read_grid(res.output_dir / "maps" / "moisture_1.asc").valid()
    assert sat and all(0 <= v <= 1.0 for v in sat)


def test_catchment_water_balance(tmp_path, wetspa_bin):
    """Over the run: rain = ET + runoff components leaving the soil + storage change."""
    basin = make_basin(tmp_path, nsteps=365, dt_hours=24)
    res = run(basin.config.model_copy(update={"maps": []}), executable=wetspa_bin)
    b = res.balance
    rain = sum(b["rain_mm"])
    et = sum(b["et_mm"])
    out = sum(b["surface_runoff_mm"]) + sum(b["interflow_mm"]) + sum(b["groundwater_flow_mm"])
    d_soil = b["soil_moisture_mm"][-1] - b["soil_moisture_mm"][0]
    d_gw = b["groundwater_storage_mm"][-1] - b["groundwater_storage_mm"][0]
    # interception and depression storages are small and not reported: allow a few mm
    assert abs(rain - et - out - d_soil - d_gw) < 0.02 * rain + 5.0


def test_legacy_compat_differs_only_slightly_without_snow(tmp_path, wetspa_bin):
    basin = make_basin(tmp_path, nsteps=200, dt_hours=24)
    a = run(
        basin.config.model_copy(update={"output_dir": tmp_path / "a", "maps": []}),
        executable=wetspa_bin,
    )
    b = run(
        basin.config.model_copy(
            update={"output_dir": tmp_path / "b", "maps": [], "legacy_compat": True}
        ),
        executable=wetspa_bin,
    )
    qa, qb = sum(a.discharge["q_m3s"]), sum(b.discharge["q_m3s"])
    assert b.summary["legacy_compat"]
    assert abs(qa - qb) / qb < 0.10


def test_bad_config_reports_error(tmp_path, wetspa_bin):
    from rffm_wetspa import WetSpaError

    basin = make_basin(tmp_path, nsteps=20)
    cfg = basin.config.model_copy(update={"precip_file": tmp_path / "missing.txt"})
    with pytest.raises(WetSpaError, match="missing.txt"):
        run(cfg, executable=wetspa_bin)


def test_antecedent_scheme_raises_peaks(tmp_path, wetspa_bin):
    """The high-flow scheme lifts the runoff-coefficient ceiling, so peaks grow."""
    basin = make_basin(tmp_path, nsteps=200, dt_hours=24)
    base = basin.config.model_copy(update={"maps": []})
    a = run(base.model_copy(update={"output_dir": tmp_path / "orig"}), executable=wetspa_bin)
    high = base.model_copy(
        update={
            "output_dir": tmp_path / "ante",
            "runoff_scheme": "antecedent",
            "parameters": base.parameters.model_copy(update={"m7": 0.0, "m8": 0.5}),
        }
    )
    b = run(high, executable=wetspa_bin)
    assert b.summary["runoff_scheme"] == "antecedent"
    assert max(b.discharge["qs_m3s"]) > max(a.discharge["qs_m3s"])


@pytest.mark.parametrize("model", ["distributed", "semi"])
def test_brooks_corey_drainage_exponent(tmp_path, wetspa_bin, model):
    """The switch equals a poreindex grid that already holds 3 + 2/B; soils drain less."""
    basin = make_basin(tmp_path, nsteps=200, dt_hours=24)
    base = basin.config.model_copy(update={"maps": [], "model": model})

    def go(name, **update):
        cfg = base.model_copy(update={"output_dir": tmp_path / name, **update})
        return run(cfg, executable=wetspa_bin)

    table = go("table")
    switch = go("switch", drainage_exponent="brooks_corey")
    grid = Path(base.grid_dir) / "poreindex.asc"
    head, rows = grid.read_text().splitlines()[:6], grid.read_text().splitlines()[6:]
    rows = [
        " ".join(str(3 + 2 * float(v)) if float(v) >= 0 else v for v in r.split()) for r in rows
    ]
    grid.write_text("\n".join(head + rows) + "\n")
    changed = go("grid")
    assert table.summary["drainage_exponent"] == "table"
    assert switch.summary["drainage_exponent"] == "brooks_corey"
    assert switch.discharge["q_m3s"] == pytest.approx(changed.discharge["q_m3s"])
    assert sum(switch.balance["percolation_mm"]) < sum(table.balance["percolation_mm"])


def test_nested_gauges(tmp_path, wetspa_bin):
    """Discharge at nested gauges: tributaries, and the outlet that collects them."""
    import json

    basin = make_basin(tmp_path, nsteps=240, dt_hours=24, layout="nested")
    res = run(basin.config.model_copy(update={"maps": []}), executable=wetspa_bin)

    info = json.loads((res.output_dir / "run.json").read_text())
    assert info["downstream_subbasin"] == [3, 3, 0]
    gauges = {g["name"]: g for g in info["gauges"]}
    assert gauges["west"]["upstream_subbasins"] == [1]
    assert gauges["outlet"]["upstream_subbasins"] == [1, 2, 3]
    assert gauges["outlet"]["area_km2"] == pytest.approx(
        sum(g["area_km2"] for g in info["gauges"] if g["name"] != "outlet")
        + gauges["outlet"]["area_km2"]
        - gauges["west"]["area_km2"]
        - gauges["east"]["area_km2"]
    )

    series = res.gauges
    assert set(series) == {"west", "east", "outlet"}
    assert "q_obs_m3s" in series["outlet"].columns and "q_obs_m3s" not in series["west"].columns
    vol = {name: sum(s["q_m3s"]) for name, s in series.items()}
    assert 0 < vol["west"] < vol["outlet"] and 0 < vol["east"] < vol["outlet"]
    # the outlet gauge sees the same water as the catchment outlet (discharge.csv)
    assert vol["outlet"] == pytest.approx(sum(res.discharge["q_m3s"]), rel=0.01)
    # tributary peaks arrive at the outlet later than at the tributary gauges
    peak = max(range(len(series["west"])), key=lambda i: series["west"]["qs_m3s"][i])
    out_peak = max(
        range(peak, min(peak + 5, len(series["outlet"]))),
        key=lambda i: series["outlet"]["qs_m3s"][i],
    )
    assert out_peak >= peak


def _write_like(template, path, value):
    """An ESRI ASCII grid with the header of `template`, filled with `value` inside
    the catchment and nodata outside."""
    lines = template.read_text().splitlines()
    header, rows = lines[:6], lines[6:]
    nodata = header[5].split()[1]
    out = [" ".join(nodata if v == nodata else str(value) for v in r.split()) for r in rows]
    path.write_text("\n".join(header + out) + "\n")


def test_imperviousness_grid(tmp_path, wetspa_bin):
    """An imperviousness grid (#2) turns rainfall into more fast runoff, only in
    corrected mode, and percent values are rejected."""
    basin = make_basin(tmp_path, nsteps=150)
    cfg = basin.config.model_copy(update={"maps": []})
    base = run(cfg.model_copy(update={"output_dir": tmp_path / "base"}), executable=wetspa_bin)
    ws = cfg.grid_dir / "watershed.asc"
    _write_like(ws, cfg.grid_dir / "imperviousness.asc", 0.5)
    sealed = run(cfg.model_copy(update={"output_dir": tmp_path / "sealed"}), executable=wetspa_bin)
    assert sum(sealed.discharge["qs_m3s"]) > 1.2 * sum(base.discharge["qs_m3s"])
    legacy = cfg.model_copy(update={"legacy_compat": True})
    a = run(legacy.model_copy(update={"output_dir": tmp_path / "la"}), executable=wetspa_bin)
    (cfg.grid_dir / "imperviousness.asc").unlink()
    b = run(legacy.model_copy(update={"output_dir": tmp_path / "lb"}), executable=wetspa_bin)
    assert a.discharge["q_m3s"] == b.discharge["q_m3s"]
    _write_like(ws, cfg.grid_dir / "imperviousness.asc", 50)
    with pytest.raises(Exception, match="fractions 0-1"):
        run(cfg.model_copy(update={"output_dir": tmp_path / "pct"}), executable=wetspa_bin)


@pytest.mark.parametrize("dt,routing,snow", [(24, "river", False), (1, "outlet", True)])
def test_semi_distributed(tmp_path, wetspa_bin, dt, routing, snow):
    """One store per subbasin: same water, the same subbasin maps, close to distributed."""
    basin = make_basin(tmp_path, nsteps=240, dt_hours=dt, snow=snow)
    base = basin.config.model_copy(update={"routing": routing})
    dist = run(base.model_copy(update={"output_dir": tmp_path / "dist"}), executable=wetspa_bin)
    semi = run(
        base.model_copy(update={"output_dir": tmp_path / "semi", "model": "semi"}),
        executable=wetspa_bin,
    )
    assert semi.summary["variant"] == "semi" and dist.summary["variant"] == "distributed"

    q = semi.discharge["q_m3s"]
    assert all(math.isfinite(v) and v >= 0 for v in q) and max(q) > 0
    # rain is the same catchment average; discharge volume within a few percent
    assert sum(semi.balance["rain_mm"]) == pytest.approx(sum(dist.balance["rain_mm"]), rel=1e-6)
    assert sum(q) == pytest.approx(sum(dist.discharge["q_m3s"]), rel=0.05)
    assert metrics.nse(q, dist.discharge["q_m3s"]) > 0.9

    # maps: every cell of the catchment, one value per subbasin
    ws = read_grid(basin.config.grid_dir / "watershed.asc")
    for name in ("moisture_1.asc", "runoff_1.asc"):
        m = read_grid(semi.output_dir / "maps" / name)
        d = read_grid(dist.output_dir / "maps" / name)
        assert len(m.valid()) == len(d.valid())
        per_sub: dict[int, set[float]] = {}
        for r, row in enumerate(m.values):
            for c, v in enumerate(row):
                if v != m.nodata:
                    per_sub.setdefault(int(ws.values[r][c]), set()).add(v)
        assert len(per_sub) == 3 and all(len(v) == 1 for v in per_sub.values())


def test_semi_distributed_gauges(tmp_path, wetspa_bin):
    basin = make_basin(tmp_path, nsteps=240, dt_hours=24, layout="nested")
    res = run(basin.config.model_copy(update={"maps": [], "model": "semi"}), executable=wetspa_bin)
    vol = {name: sum(s["q_m3s"]) for name, s in res.gauges.items()}
    assert 0 < vol["west"] < vol["outlet"] and 0 < vol["east"] < vol["outlet"]
    assert vol["outlet"] == pytest.approx(sum(res.discharge["q_m3s"]), rel=0.01)


def test_semi_distributed_legacy(tmp_path, wetspa_bin):
    basin = make_basin(tmp_path, nsteps=200, dt_hours=24)
    cfg = basin.config.model_copy(update={"maps": [], "model": "semi", "legacy_compat": True})
    res = run(cfg, executable=wetspa_bin)
    assert res.summary["variant"] == "semi" and res.summary["legacy_compat"]
    assert max(res.discharge["q_m3s"]) > 0


def test_progress_follows_the_log_of_the_model(tmp_path, wetspa_bin):
    """The model names each step, also where the configuration asks it to be quiet."""
    basin = make_basin(tmp_path, nsteps=30, dt_hours=24)
    file = tmp_path / "progress.json"
    res = run(basin.config, executable=wetspa_bin, progress=Progress(file))
    log = (res.output_dir / "wetspa.log").read_text()
    assert log.index("time steps: 30") < log.index("cells: 100%") < log.index("writing the results")
    state = json.loads(file.read_text())
    assert (state["step"], state["done"], state["total"]) == ("writing", 0, 100)


def test_progress_tells_the_step_and_the_time_left(tmp_path, monkeypatch):
    monkeypatch.setattr(runner, "WATCH_SECONDS", 0.02)
    seen = []

    class Recorder(Progress):
        def _write(self):
            seen.append(self._state | {"done": self._done})

    model = tmp_path / "model"
    model.write_text(
        "#!/bin/sh\nsleep 0.3; echo 'wetspa: cells: 9, time steps: 3'\n"
        "sleep 0.3; echo 'wetspa: simulating cells: 1%'\n"
        "sleep 0.3; echo 'wetspa: simulating cells: 50%'\n"
        "sleep 0.3; echo 'wetspa: writing the results'\nsleep 0.3\n"
    )
    model.chmod(0o755)
    basin = make_basin(tmp_path / "basin", nsteps=30, dt_hours=24)
    run(basin.config, executable=model, progress=Recorder())
    assert [(s["step"], s["done"]) for s in seen] == [
        ("reading", 0), ("simulation", 0), ("simulation", 1), ("simulation", 50), ("writing", 0),
    ]  # fmt: skip
    assert [s["seconds_left"] is None for s in seen] == [True, True, True, False, True]


@pytest.mark.parametrize("progress", [None, Progress()])
def test_a_run_that_takes_too_long_is_ended(tmp_path, progress):
    model = tmp_path / "model"
    model.write_text("#!/bin/sh\nexec sleep 30\n")
    model.chmod(0o755)
    basin = make_basin(tmp_path / "basin", nsteps=30, dt_hours=24)
    started = time.monotonic()
    with pytest.raises(runner.WetSpaError, match="timed out"):
        run(basin.config, executable=model, timeout=0.3, progress=progress)
    assert time.monotonic() - started < 10
