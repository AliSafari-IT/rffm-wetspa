from datetime import datetime
from pathlib import Path

import pytest
from pydantic import ValidationError

from rffm_wetspa.config import MapRequest, Parameters, WetSpaConfig


def make(**kw):
    base = dict(grid_dir="grids", precip_file="P.txt", pet_file="PET.txt")
    base.update(kw)
    return WetSpaConfig(**base)


def test_namelist_contains_all_groups():
    cfg = make(
        dt_hours=1,
        routing="river",
        parameters=Parameters(ki=2.5, kg=1e-5),
        maps=[
            MapRequest(variable="runoff", start=datetime(2000, 1, 1), end=datetime(2000, 2, 1, 6))
        ],
    )
    nml = cfg.to_namelist()
    assert "&run" in nml and "&parameters" in nml and "&maps" in nml
    assert "routing = 'river'" in nml
    assert "kg = 1e-05" in nml
    assert "map_start(1) = 2000010100, map_end(1) = 2000020106" in nml


def test_snow_requires_temperature():
    with pytest.raises(ValidationError, match="temp_file"):
        make(parameters=Parameters(k_snow=2.0))
    assert make(parameters=Parameters(k_snow=2.0), temp_file="T.txt").parameters.snow


def test_rejects_unknown_fields_and_bad_values():
    with pytest.raises(ValidationError):
        make(dt_hours=0)
    with pytest.raises(ValidationError):
        make(routing="sideways")
    with pytest.raises(ValidationError):
        WetSpaConfig.model_validate({"grid_dir": "g", "precip_file": "p", "pet_file": "e", "x": 1})


def test_map_period_order():
    with pytest.raises(ValidationError):
        MapRequest(variable="moisture", start=datetime(2001, 1, 2), end=datetime(2001, 1, 1))


def test_load_resolves_relative_paths(tmp_path: Path):
    make(output_dir="out").save(tmp_path / "cfg.json")
    cfg = WetSpaConfig.load(tmp_path / "cfg.json")
    assert cfg.grid_dir == tmp_path / "grids"
    assert cfg.output_dir == tmp_path / "out"


def test_antecedent_runoff_scheme():
    cfg = make(runoff_scheme="antecedent", parameters=Parameters(m7=3.0, m8=4.5))
    nml = cfg.to_namelist()
    assert "runoff_scheme = 'antecedent'" in nml
    assert "m7 = 3.0" in nml and "m8 = 4.5" in nml and "cpe_reset_hours = 24.0" in nml
    assert "m7" not in make().to_namelist()  # unset parameters are left to the core
    with pytest.raises(ValidationError, match="m7 and m8"):
        make(runoff_scheme="antecedent")
    with pytest.raises(ValidationError, match="legacy_compat"):
        make(runoff_scheme="antecedent", legacy_compat=True, parameters=Parameters(m7=1, m8=1))


def test_drainage_exponent():
    assert "drainage_exponent = 'table'" in make().to_namelist()
    cfg = make(drainage_exponent="brooks_corey")
    assert "drainage_exponent = 'brooks_corey'" in cfg.to_namelist()
    with pytest.raises(ValidationError, match="legacy_compat"):
        make(drainage_exponent="brooks_corey", legacy_compat=True)


def test_gauges():
    from rffm_wetspa.config import Gauge

    cfg = make(
        routing="river",
        gauges=[Gauge(name="up_1", subbasin=2), Gauge(name="down", subbasin=5, obs_file="q.txt")],
    )
    nml = cfg.to_namelist()
    assert "&gauges" in nml
    assert "gauge_name(1) = 'up_1', gauge_subbasin(1) = 2" in nml
    assert "gauge_obs_file(2) = 'q.txt'" in nml
    assert "gauge_obs_file(1)" not in nml
    with pytest.raises(ValidationError, match="routing 'river'"):
        make(routing="outlet", gauges=[Gauge(name="a", subbasin=1)])
    with pytest.raises(ValidationError, match="unique"):
        make(routing="river", gauges=[Gauge(name="a", subbasin=1), Gauge(name="a", subbasin=2)])
    with pytest.raises(ValidationError):
        Gauge(name="bad name", subbasin=1)


def test_gauge_obs_path_resolved(tmp_path: Path):
    from rffm_wetspa.config import Gauge

    make(routing="river", gauges=[Gauge(name="g", subbasin=1, obs_file="obs/q.txt")]).save(
        tmp_path / "cfg.json"
    )
    cfg = WetSpaConfig.load(tmp_path / "cfg.json")
    assert cfg.gauges[0].obs_file == tmp_path / "obs" / "q.txt"


def test_semi_distributed_model():
    from datetime import datetime

    from rffm_wetspa.config import Gauge, MapRequest

    assert "model = 'distributed'" in make().to_namelist()
    assert "model = 'semi'" in make(model="semi").to_namelist()
    make(model="semi", routing="river", gauges=[Gauge(name="a", subbasin=1)])
    with pytest.raises(ValidationError, match="no gauges or maps"):
        make(
            model="semi", legacy_compat=True, routing="river", gauges=[Gauge(name="a", subbasin=1)]
        )
    with pytest.raises(ValidationError, match="no gauges or maps"):
        make(
            model="semi",
            legacy_compat=True,
            maps=[
                MapRequest(variable="runoff", start=datetime(2001, 1, 1), end=datetime(2001, 2, 1))
            ],
        )
    with pytest.raises(ValidationError):
        make(model="lumped")
