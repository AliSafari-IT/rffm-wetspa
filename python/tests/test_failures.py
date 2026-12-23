"""What the user reads when a command stops."""

import errno
import json
from datetime import datetime, timedelta

import pytest

from rffm_wetspa import cli
from rffm_wetspa.calibration import ParameterSpec, calibrate
from rffm_wetspa.calibration.sensitivity import morris
from rffm_wetspa.config import WetSpaConfig
from rffm_wetspa.failures import explain
from rffm_wetspa.runner import WetSpaError
from rffm_wetspa.synthetic import make_basin_folder
from rffm_wetspa.workflow import calibrate_basin

TIMES = [datetime(2002, 1, 1) + timedelta(days=i) for i in range(6)]
OBSERVED = [1.0, 2.0, 3.0, 2.0, 1.0, 1.5]


def _core(message):
    return WetSpaError(
        f"wetspa failed with exit code 2: wetspa: error: {message} | ERROR STOP 2", 2
    )


@pytest.mark.parametrize(
    ("error", "what", "todo", "known"),
    [
        (_core("P.txt has fewer rows than the precipitation file"), "fewer rows", "missing", True),
        (_core("grid soil.asc not found in maps"), "soil.asc not found", "name", True),
        (_core("something new"), "The model stopped: something new.", "Correct the maps", True),
        (WetSpaError("wetspa failed with exit code -9: ", -9), "memory is full", "fewer", True),
        (WetSpaError("wetspa failed with exit code -11: ", -11), "crashed", "log", False),
        (WetSpaError("wetspa failed with exit code 3: ", 3), "without a reason", "log", False),
        (MemoryError(), "out of memory", "fewer models", True),
        (OSError(errno.ENOSPC, "No space", "/a/b.csv"), "disk is full (/a/b.csv)", "room", True),
        (PermissionError(errno.EACCES, "denied", "/a"), "may not", "access", True),
        (FileNotFoundError(errno.ENOENT, "none", "/a/P.txt"), "not found (/a/P.txt)", "name", True),
        (FileNotFoundError("no validation table"), "No validation table.", "there", True),
        (ValueError("The period is too short."), "The period is too short.", "Correct", True),
        (OverflowError(34, "too large"), "does not know (OverflowError", "maintain RFFM", False),
    ],
)
def test_every_error_is_explained(error, what, todo, known):
    failure = explain(error)
    assert what in failure.what
    assert todo in failure.todo
    assert failure.known is known


def test_wrong_settings_are_named(tmp_path, monkeypatch):
    told = tmp_path / "failure.json"
    monkeypatch.setenv("RFFM_FAILURE_FILE", str(told))
    config = tmp_path / "wetspa.json"
    config.write_text('{"grid_dir": "maps", "precip_file": "P.txt", "dt_hours": 0,}')
    assert cli.main(["run", str(config)]) == 2
    assert "line 1" in json.loads(told.read_text())["what"]
    config.write_text('{"grid_dir": "maps", "precip_file": "P.txt", "dt_hours": 0}')
    assert cli.main(["run", str(config)]) == 2
    assert "dt_hours" in json.loads(told.read_text())["what"]


def test_an_unknown_problem_keeps_its_traceback(tmp_path, monkeypatch, capsys):
    def crash(*args, **kwargs):
        raise TypeError("a mistake in the program")

    told = tmp_path / "failure.json"
    monkeypatch.setenv("RFFM_FAILURE_FILE", str(told))
    monkeypatch.setattr(cli, "run", crash)
    config = make_basin_folder(tmp_path / "basin", nsteps=30) / "run" / "wetspa.json"
    assert cli.main(["run", str(config)]) == 1
    err = capsys.readouterr().err
    assert "Traceback" in err and "in crash" in err
    assert err.splitlines()[-1].startswith("rffm-wetspa: error: The program stopped on a problem")
    assert json.loads(told.read_text())["known"] is False


def _some_flows_are_absurd(values):
    """The squares of the highest flows are too large for a number."""
    factor = 1e200 if values["kg"] > 0.05 else values["kg"] * 10
    return TIMES, [v * factor for v in OBSERVED], OBSERVED


def test_a_trial_with_absurd_flows_is_left_out():
    specs = [ParameterSpec("kg", 0.01, 0.1, 0.02), ParameterSpec("ki", 1, 2)]
    sens = morris(_some_flows_are_absurd, specs, 10, seed=1)
    assert 0 < sens.failed_runs < sens.runs
    result = calibrate(_some_flows_are_absurd, specs, "lhs", "nse", 12, seed=1)
    assert result.parameters["kg"] <= 0.05


def test_when_no_trial_works_the_reason_is_told():
    def broken(values):
        raise _core("no active cells: check watershed.asc")

    specs = [ParameterSpec("kg", 0.01, 0.1, 0.02), ParameterSpec("ki", 1, 2)]
    with pytest.raises(WetSpaError, match="none of the 6 .* no active cells") as caught:
        morris(broken, specs, 2)
    assert "no active cells" in explain(caught.value).what
    with pytest.raises(WetSpaError, match="none of the 5 model runs of the search"):
        calibrate(broken, specs, "lhs", "nse", 5)


@pytest.mark.parametrize(
    ("name", "message"), [("k_snow", "snow is switched off"), ("m7", "does not use them")]
)
def test_parameters_the_basin_does_not_use_are_refused(tmp_path, monkeypatch, name, message):
    config = make_basin_folder(tmp_path / "basin", nsteps=700) / "run" / "wetspa.json"
    cfg = WetSpaConfig.load(config)
    if cfg.parameters.snow or cfg.runoff_scheme != "original":
        pytest.skip("the invented basin uses them")
    monkeypatch.setattr("rffm_wetspa.workflow.run", None)
    with pytest.raises(ValueError, match=message):
        calibrate_basin(
            config, tmp_path / "out", params=["kg", name], warmup_days=100, executable="none"
        )
