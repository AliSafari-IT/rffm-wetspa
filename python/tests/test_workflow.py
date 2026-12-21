"""Morris sensitivity analysis and the calibrate-basin workflow (issue #20)."""

import json
import math
from datetime import datetime, timedelta

import pytest

from rffm_wetspa import cli
from rffm_wetspa.calibration import ParameterSpec
from rffm_wetspa.calibration.sensitivity import MEASURES, morris, trajectories
from rffm_wetspa.config import WetSpaConfig
from rffm_wetspa.synthetic import make_basin_folder
from rffm_wetspa.workflow import find_validation_table, join_tables, read_table

# -- without the model ----------------------------------------------------------------


def test_trajectories_change_one_parameter_per_step():
    trajs = trajectories(3, 5, 4, seed=1)
    assert len(trajs) == 5
    for t in trajs:
        assert len(t) == 4
        changed = []
        for a, b in zip(t, t[1:], strict=False):
            diff = [j for j in range(3) if a[j] != b[j]]
            assert len(diff) == 1
            assert abs(abs(b[diff[0]] - a[diff[0]]) - 2 / 3) < 1e-12
            changed.append(diff[0])
            assert all(0.0 <= v <= 1.0 for v in b)
        assert sorted(changed) == [0, 1, 2]
    with pytest.raises(ValueError, match="even"):
        trajectories(3, 5, 3, seed=1)


def _toy_simulator(values):
    """Discharge that depends strongly on a, weakly on b and not at all on c."""
    times = [datetime(2000, 1, 1) + timedelta(days=i) for i in range(50)]
    obs = [1.0 + math.sin(i / 5) ** 2 for i in range(50)]
    sim = [o * (0.5 + values["a"]) + 0.05 * values["b"] for o in obs]
    return times, sim, obs


def test_morris_ranks_parameters_by_influence():
    specs = [ParameterSpec("c", 0, 1), ParameterSpec("b", 0, 1), ParameterSpec("a", 0, 1)]
    res = morris(_toy_simulator, specs, trajectories_count=6, seed=3, rank_by="nse")
    assert res.ranking() == ["a", "b", "c"]
    assert res.runs == 6 * 4 and res.failed_runs == 0
    c = next(p for p in res.parameters if p.name == "c")
    assert all(c.mu_star[m] == 0.0 for m in MEASURES)
    assert "| 1 | `a` |" in res.markdown()
    json.dumps(res.to_dict())


def _write(path, start, n, value=1.0, stations=2):
    rows = ["year month day hour " + " ".join(f"s{i}" for i in range(stations))]
    for i in range(n):
        t = start + timedelta(days=i)
        rows.append(f"{t.year} {t.month} {t.day} 0 " + " ".join([str(value)] * stations))
    path.write_text("\n".join(rows) + "\n")


def test_join_tables(tmp_path):
    a, b = tmp_path / "P.txt", tmp_path / "p_2.TXT"
    _write(a, datetime(2000, 1, 1), 12)
    _write(b, datetime(2000, 1, 11), 5, value=2.0)
    assert find_validation_table(a, "_2") == b
    assert find_validation_table(a, "_3") is None
    out = join_tables(a, b, tmp_path / "out" / "P.txt", 10, 24)
    t = read_table(out)
    assert len(t.rows) == 15 and t.times[10] == datetime(2000, 1, 11)
    with pytest.raises(ValueError, match="continuous"):
        join_tables(a, b, tmp_path / "x.txt", 12, 24)
    _write(b, datetime(2000, 1, 11), 5, stations=3)
    with pytest.raises(ValueError, match="stations"):
        join_tables(a, b, tmp_path / "x.txt", 10, 24)


# -- with the model ---------------------------------------------------------------------


def _split_basin(root, steps_first=730, steps=1095):
    """A synthetic basin whose tables are split into P.txt and P_2.txt etc."""
    make_basin_folder(root, nsteps=steps)
    cfg = WetSpaConfig.load(root / "run" / "wetspa.json")
    for path in (cfg.precip_file, cfg.pet_file, cfg.obs_discharge_file):
        lines = path.read_text().splitlines()
        path.write_text("\n".join(lines[: steps_first + 1]) + "\n")
        second = path.with_name(path.stem + "_2" + path.suffix)
        second.write_text("\n".join([lines[0], *lines[steps_first + 1 :]]) + "\n")
    return root / "run" / "wetspa.json"


def test_calibrate_basin_end_to_end(tmp_path, wetspa_bin, capsys):
    config = _split_basin(tmp_path / "basin")
    out = tmp_path / "calibration"
    code = cli.main(
        [
            "calibrate-basin",
            str(config),
            "-o",
            str(out),
            "--validation-suffix",
            "_2",
            "--budget",
            "12",
            "--distributed-budget",
            "4",
            "--trajectories",
            "2",
            "--workers",
            "2",
        ]
    )
    assert code == 0
    report = json.loads((out / "report.json").read_text())
    assert report["periods"] == {
        "calibration": "2002-10-01 – 2003-09-30",
        "validation": "2003-10-01 – 2004-09-29",
    }
    assert [(r["name"], r["model"]) for r in report["runs"]] == [
        ("reference", "semi"),
        ("reference", "distributed"),
        ("calibrated", "semi"),
        ("calibrated", "distributed"),
    ]
    for r in report["runs"]:
        for period in ("calibration", "validation"):
            assert set(r[period]) == set(MEASURES)
    # the semi-distributed calibration improves on the reference in its own period
    ref, calib = report["runs"][0], report["runs"][2]
    assert calib["calibration"]["nse"] >= ref["calibration"]["nse"]
    assert report["sensitivity"]["runs"] == 2 * 7
    md = (out / "report.md").read_text()
    assert "## Goodness of fit" in md and "Val NSL" in md and "## Sensitivity (Morris)" in md
    cfg = WetSpaConfig.load(out / "calibrated.json")
    assert cfg.precip_file == out / "inputs" / "P.txt"
    assert len(read_table(cfg.precip_file).rows) == 1095
    stages = json.loads((out / "calibration.json").read_text())["stages"]
    assert [s["model"] for s in stages] == ["semi", "distributed"]


def test_sensitivity_command(tmp_path, wetspa_bin, capsys):
    root = make_basin_folder(tmp_path / "basin", nsteps=200)
    out = tmp_path / "sensitivity.json"
    args = ["sensitivity", str(root / "run" / "wetspa.json"), "--model", "semi"]
    args += ["--params", "kg,k_ep", "--trajectories", "2", "-o", str(out)]
    assert cli.main(args) == 0
    data = json.loads(out.read_text())
    assert data["runs"] == 6 and sorted(data["ranking"]) == ["k_ep", "kg"]
    assert "AM μ* (σ)" in capsys.readouterr().out
