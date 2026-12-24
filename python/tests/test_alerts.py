"""Alerts about parameters outside their usual range and about impossible flow."""

import json
import sys

import pytest

from rffm_wetspa import cli
from rffm_wetspa.alerts import Trials, ranges_outside, values_outside
from rffm_wetspa.calibration import ParameterSpec, WetSpaSimulator
from rffm_wetspa.config import Parameters, WetSpaConfig
from rffm_wetspa.inspection import inspect_basin
from rffm_wetspa.runner import ImpossibleFlow, WetSpaError, run
from rffm_wetspa.synthetic import make_basin_folder
from rffm_wetspa.workflow import calibrate_basin


@pytest.fixture(scope="module")
def basin(tmp_path_factory):
    return make_basin_folder(tmp_path_factory.mktemp("alerts") / "basin", nsteps=500)


def _config(basin, **parameters):
    cfg = WetSpaConfig.load(basin / "run" / "wetspa.json")
    return cfg.model_copy(
        update={"parameters": cfg.parameters.model_copy(update=parameters), "maps": []}
    )


def test_only_values_that_are_used_are_looked_at(basin):
    assert values_outside(_config(basin)) is None
    # Snow is switched off, k_ss below 0 means a map, and m7 needs another runoff scheme.
    assert values_outside(_config(basin, k_rain=-1, t0=-9, k_ss=-1, m7=99)) is None
    text = values_outside(_config(basin, g_max=5, k_run=30))
    assert "k_run is 30 (usual: 1 to 8)" in text and "g_max is 5 (usual: 50 to 2000)" in text


def test_the_usual_range_follows_the_time_step(basin):
    hourly = _config(basin, kg=0.05).model_copy(update={"dt_hours": 1})
    assert "kg is 0.05" in values_outside(hourly)
    assert values_outside(_config(basin, kg=0.05)) is None


def test_the_input_check_tells_about_it(basin):
    found = [
        f for f in inspect_basin(_config(basin, g_max=5))["findings"] if "g_max" in f["message"]
    ]
    assert [(f["code"], f["severity"]) for f in found] == [("parameter_out_of_range", "warning")]


def test_a_chosen_range_beyond_the_usual_one_is_named():
    inside, wide = ParameterSpec("k_run", 1, 8), ParameterSpec("g_max", 1, 500)
    assert ranges_outside([inside], 24) is None
    assert "g_max from 1 to 500 (usual: 50 to 300)" in ranges_outside([wide], 1)
    text = ranges_outside([inside, wide], 24)
    assert "g_max from 1 to 500 (usual: 50 to 2000)" in text and "k_run" not in text


SPECS = [ParameterSpec("g_max", 0, 100), ParameterSpec("ki", 0, 10)]


def test_impossible_trials_are_told_with_their_values():
    told = []
    trials = Trials(SPECS, told.append)
    trials.ended({"g_max": 50, "ki": 1}, None)
    assert told == [] and trials.message() == ""
    for g_max, ki in ((5, 1), (10, 9), (8, 4)):
        trials.ended({"g_max": g_max, "ki": ki}, ImpossibleFlow("x"))
    trials.ended({"g_max": 90, "ki": 2}, WetSpaError("no such map"))
    assert len(told) == 4
    assert "3 of 5 trial runs gave impossible flow" in told[-1]
    assert "g_max 5 to 10; ki 1 to 9" in told[-1]
    # Only g_max explains them: ki failed at both ends of its range.
    assert "narrower range: g_max above 10." in told[-1]
    assert "1 of 5 trial runs stopped with an error" in told[-1] and "no such map" in told[-1]


@pytest.mark.parametrize("good", [(3, 4, 6, 50), ()])
def test_no_advice_without_evidence(good):
    trials = Trials(SPECS, lambda text: None)
    for g_max in good:  # as many runs worked with these values as failed
        trials.ended({"g_max": g_max, "ki": 5}, None)
    for g_max in (5, 7, 8):
        trials.ended({"g_max": g_max, "ki": 5}, ImpossibleFlow("x"))
    assert "impossible" in trials.message() and "narrower" not in trials.message()


@pytest.mark.parametrize("model", ["semi", "distributed"])
@pytest.mark.parametrize(
    "values",
    [
        # More groundwater left than there was, and the storage grew without end.
        {"g_max": 1, "gws_exp": 2, "kg": 0.2, "k_ep": 1.5, "g0": 200},
        # Rain just above p_max on dry soil gave more runoff than rain.
        {"k_run": 25, "p_max": 10},
    ],
)
def test_extreme_values_keep_the_flow_possible(basin, tmp_path, wetspa_bin, model, values):
    cfg = _config(basin, **values).model_copy(update={"model": model, "output_dir": tmp_path})
    res = run(cfg)
    assert res.possible
    storage = res.balance["groundwater_storage_mm"]
    assert min(storage) >= 0 and max(storage) < 1000
    assert min(res.balance["soil_moisture_mm"]) >= 0


def _more_water_than_rain(monkeypatch, when):
    def fake(config, **options):
        res = run(config, **options)
        res.summary["flow_possible"] = not when(config.parameters)
        return res

    # The package has a function with the name of this module.
    monkeypatch.setattr(sys.modules["rffm_wetspa.calibration.calibrate"], "run", fake)


def test_an_impossible_run_does_not_count(basin, tmp_path, wetspa_bin, monkeypatch):
    _more_water_than_rain(monkeypatch, lambda p: True)
    seen = []
    sim = WetSpaSimulator(
        _config(basin), workdir=tmp_path, on_trial=lambda values, error: seen.append(error)
    )
    with pytest.raises(ImpossibleFlow, match="more water than fell as rain"):
        sim({"ki": 2.0})
    assert isinstance(seen[0], ImpossibleFlow)


def test_a_calibration_tells_about_ranges_and_trials(basin, tmp_path, wetspa_bin, monkeypatch):
    from rffm_wetspa.progress import Progress

    _more_water_than_rain(monkeypatch, lambda p: p.g_max < 200)
    log, file = [], tmp_path / "progress.json"
    report = calibrate_basin(
        basin / "run" / "wetspa.json",
        tmp_path / "out",
        params=["g_max", "ki"],
        ranges={"g_max": (1, 500)},
        warmup_days=100,
        budget=12,
        trajectories=4,
        distributed=False,
        log=log.append,
        progress=Progress(file),
    )
    assert report["sensitivity"]["failed_runs"] > 0
    warnings = json.loads(file.read_text())["warnings"]
    assert "g_max from 1 to 500" in warnings[0]
    assert any(w.startswith("Sensitivity: ") and "impossible flow" in w for w in warnings)
    assert all(any(w in line for line in log) for w in warnings)


def test_a_model_run_tells_about_its_values(basin, tmp_path, wetspa_bin, capsys):
    cfg = _config(basin, g_max=5).model_copy(update={"output_dir": tmp_path / "out"})
    cfg.save(tmp_path / "wetspa.json")
    file = tmp_path / "progress.json"
    assert cli.main(["run", str(tmp_path / "wetspa.json"), "--progress", str(file)]) == 0
    assert (
        "warning: Parameter values outside their usual range: g_max is 5" in capsys.readouterr().out
    )
    assert "g_max is 5" in json.loads(file.read_text())["warnings"][0]


def test_usual_values_are_inside_their_range(basin):
    cfg = WetSpaConfig.load(basin / "run" / "wetspa.json")
    assert values_outside(cfg.model_copy(update={"parameters": Parameters()})) is None
