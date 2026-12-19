"""End-to-end runs of the compiled model on synthetic catchments."""

import math

import pytest

from rffm_wetspa import metrics, read_grid, run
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
