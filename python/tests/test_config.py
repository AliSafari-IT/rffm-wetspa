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
