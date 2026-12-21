"""Global parameters (rffm_wetspa.parameters) and scenario configurations (extends)."""

import json
from pathlib import Path

import pytest

from rffm_wetspa import cli
from rffm_wetspa.calibration import DEFAULT_PARAMETERS, DEFAULT_RANGES, parameter_specs
from rffm_wetspa.config import Parameters, WetSpaConfig
from rffm_wetspa.parameters import (
    BY_NAME,
    CALIBRATED,
    GLOBAL_PARAMETERS,
    a_priori,
    markdown_table,
)

DOCS = Path(__file__).resolve().parents[2] / "docs"


def test_registry_covers_the_parameters_model():
    fields = set(Parameters.model_fields) - {"cpe_reset_hours"}  # a setting, not calibrated
    assert [p.name for p in GLOBAL_PARAMETERS] == [
        n for n in Parameters.model_fields if n in fields
    ]


def test_config_defaults_are_the_daily_a_priori_values():
    assert Parameters().model_dump(exclude_none=True, exclude={"cpe_reset_hours"}) == a_priori(24)


def test_a_priori_values_lie_in_their_ranges():
    for p in GLOBAL_PARAMETERS:
        if p.a_priori is None or p.name == "k_snow":  # k_snow < 0 switches snow off
            continue
        for dt in (1, 24):
            lo, hi = p.bounds(dt)
            assert lo <= p.value(dt) <= hi, (p.name, dt)


def test_recession_coefficient_is_converted_to_the_step():
    kg = BY_NAME["kg"]
    hourly = kg.value(1)
    assert 1 - (1 - hourly) ** 24 == pytest.approx(0.01)
    lo, hi = kg.bounds(1)
    assert hi == pytest.approx(0.0093, abs=1e-4)  # about the 0.01 1/h of the thesis
    assert kg.bounds(48)[1] == pytest.approx(1 - 0.8**2)
    assert a_priori(1)["kg"] == pytest.approx(hourly)
    assert a_priori(1)["ki"] == a_priori(24)["ki"]  # other parameters do not depend on dt


def test_calibrated_parameters_are_the_thesis_six():
    assert CALIBRATED == DEFAULT_PARAMETERS == ("k_run", "p_max", "k_ep", "g_max", "ki", "kg")
    assert DEFAULT_RANGES["k_run"].upper == 25.0  # includes the DMIP2 optimum m1 = 7.95
    specs = {s.name: s for s in parameter_specs(["kg", "ki"], dt_hours=1)}
    assert specs["kg"].upper == pytest.approx(BY_NAME["kg"].bounds(1)[1])
    assert specs["kg"].log and specs["ki"].upper == 20.0


def test_docs_table_matches_the_registry():
    text = (DOCS / "parameterization.md").read_text()
    assert markdown_table(24) in text


def test_cli_parameters(capsys):
    assert cli.main(["parameters", "--dt-hours", "1", "--json"]) == 0
    values = json.loads(capsys.readouterr().out)
    assert values["kg"] == pytest.approx(a_priori(1)["kg"])
    assert cli.main(["parameters"]) == 0
    assert "| `k_run` | m1 |" in capsys.readouterr().out


# -- scenarios ------------------------------------------------------------------------


def write(path: Path, data: dict) -> Path:
    path.parent.mkdir(parents=True, exist_ok=True)
    path.write_text(json.dumps(data))
    return path


@pytest.fixture
def basin(tmp_path):
    write(
        tmp_path / "run" / "wetspa.json",
        {
            "title": "basin",
            "grid_dir": "grids",
            "precip_file": "tables/P.txt",
            "pet_file": "tables/PET.txt",
            "obs_discharge_file": "tables/Q.txt",
            "parameters": {"ki": 2.0, "kg": 0.02},
            "gauges": [{"name": "outlet", "subbasin": 1, "obs_file": "tables/Q.txt"}],
        },
    )
    return tmp_path


def test_scenario_extends_the_base_run(basin):
    scenario = write(
        basin / "scenarios" / "wet_soils.json",
        {"extends": "../run/wetspa.json", "parameters": {"k_ss": 1.2}, "model": "semi"},
    )
    cfg = WetSpaConfig.load(scenario)
    run = basin / "run"
    assert cfg.grid_dir == run / "grids" and cfg.precip_file == run / "tables" / "P.txt"
    assert cfg.gauges[0].obs_file == run / "tables" / "Q.txt"
    assert (cfg.parameters.ki, cfg.parameters.kg, cfg.parameters.k_ss) == (2.0, 0.02, 1.2)
    assert cfg.model == "semi" and cfg.title == "basin"
    assert cfg.output_dir == basin / "scenarios" / "output" / "wet_soils"
    base = WetSpaConfig.load(run / "wetspa.json")
    assert base.output_dir == run / "output"


def test_scenario_paths_and_lists(basin):
    scenario = write(
        basin / "scenarios" / "s2.json",
        {
            "extends": "../run/wetspa.json",
            "precip_file": "P_future.txt",
            "output_dir": "out",
            "gauges": [{"name": "watts", "subbasin": 2}],
        },
    )
    cfg = WetSpaConfig.load(scenario)
    assert cfg.precip_file == basin / "scenarios" / "P_future.txt"
    assert cfg.output_dir == basin / "scenarios" / "out"
    assert [g.name for g in cfg.gauges] == ["watts"]  # lists replace


def test_scenario_errors(basin):
    a = write(basin / "a.json", {"extends": "b.json"})
    write(basin / "b.json", {"extends": "a.json"})
    with pytest.raises(ValueError, match="loops back"):
        WetSpaConfig.load(a)
    bad = write(basin / "c.json", {"extends": 3})
    with pytest.raises(ValueError, match="'extends' must be"):
        WetSpaConfig.load(bad)
