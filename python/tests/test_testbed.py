"""Testbeds: several basins with fixed parameters, scored per period (rffm_wetspa.testbed)."""

import json
import math
from datetime import datetime, timedelta
from pathlib import Path

import pytest

from rffm_wetspa import cli, metrics, testbed
from rffm_wetspa.parameters import BY_NAME
from rffm_wetspa.results import TimeSeries
from rffm_wetspa.synthetic import make_basin_folder

DMIP2 = Path(__file__).parents[2] / "testbeds" / "dmip2"


def test_dmip2_definition_and_baseline():
    bed = testbed.load(DMIP2)
    assert set(bed["basins"]) == {"talo2", "sloa4", "eldo2", "tifm7", "bluo2"}
    for s in bed["parameter_sets"].values():
        for name, value in s["values"].items():
            lower, upper = BY_NAME[name].bounds(1)
            assert lower <= value <= upper, name
    baseline = json.loads((DMIP2 / "baseline.json").read_text())
    for variant in testbed.VARIANTS:
        assert set(baseline[variant]) == set(bed["basins"])
        assert all(name in gauges for name, gauges in baseline[variant].items())


def test_score_window_and_coverage():
    t0 = datetime(2000, 1, 1)
    times = [t0 + timedelta(hours=h) for h in range(48)]
    obs = [float(h % 7) for h in range(48)]
    sim = [9e9] * 24 + obs[24:]  # only right on the second day
    ts = TimeSeries(times, {"q_m3s": sim, "q_obs_m3s": obs})
    day2 = (t0 + timedelta(days=1), t0 + timedelta(days=2))
    s = testbed.score(ts, *day2)
    assert s["am"] == pytest.approx(1.0) and s["observed"] == 24
    ts.columns["q_obs_m3s"] = [math.nan] * 37 + obs[37:]  # 11 of 24
    assert testbed.score(ts, *day2) is None
    ts.columns["q_obs_m3s"] = [math.nan] * 36 + obs[36:]  # 12 of 24
    assert testbed.score(ts, *day2) is not None


def test_compare_and_targets():
    base = {"semi": {"a": {"a": {"cal": {"am": 0.75, "am_category": "very good"}, "val": None}}}}
    assert testbed.compare(base, base, 1e-6) == []
    new = json.loads(json.dumps(base))
    new["semi"]["a"]["a"]["cal"]["am"] = 0.6
    new["semi"]["a"]["a"]["cal"]["am_category"] = "good"
    new["semi"]["b"] = {}
    diffs = testbed.compare(new, base, 1e-6)
    assert len(diffs) == 3 and "semi.b: not in the baseline" in diffs
    lost = {"semi": {"a": {}}}
    assert testbed.compare(lost, base, 1e-6) == ["semi.a.a.cal: scored only in baseline"]

    bed = {"title": "x", "basins": {"a": {"published_am": {"cal": 0.8}}, "b": {}}}
    assert metrics.am_category(0.8) == "very good"
    assert [r["met"] for r in testbed.targets(bed, base)] == [True]
    assert [r["met"] for r in testbed.targets(bed, new)] == [False]


def test_bad_definitions(tmp_path):
    bed = json.loads((DMIP2 / "testbed.json").read_text())
    bed["basins"]["talo2"]["parameters"] = "nope"
    (tmp_path / "testbed.json").write_text(json.dumps(bed))
    with pytest.raises(ValueError, match="unknown parameter set"):
        testbed.load(tmp_path)


@pytest.mark.needs_binary
def test_cli_baseline_round_trip(tmp_path, capsys):
    make_basin_folder(tmp_path / "data" / "syn", nsteps=400)
    folder = tmp_path / "bed"
    folder.mkdir()
    bed = {
        "title": "Synthetic",
        "periods": {
            "calibration": ["2000-07-01", "2000-10-31"],
            "validation": ["2000-11-01", "2000-12-31"],
        },
        "tolerance": 1e-6,
        "parameter_sets": {"p": {"values": {"k_ep": 1.1}}},
        "basins": {"syn": {"parameters": "p"}},
    }
    cfg = json.loads((tmp_path / "data/syn/run/wetspa.json").read_text())
    first = (tmp_path / "data/syn/run" / cfg["precip_file"]).read_text().splitlines()[1].split()
    year = int(first[0])
    for p in bed["periods"].values():
        p[:] = [d.replace("2000", str(year)) for d in p]
    (folder / "testbed.json").write_text(json.dumps(bed))
    args = ["testbed", str(folder), "--data", str(tmp_path / "data"), "-o", str(tmp_path / "out")]
    args += ["--model", "semi", "--model", "distributed", "--workers", "2"]
    assert cli.main(args) == 1  # no baseline yet
    assert cli.main([*args, "--save-baseline"]) == 0
    assert cli.main(args) == 0
    assert "Same as the baseline" in capsys.readouterr().out
    assert set(json.loads((folder / "baseline.json").read_text())) == {"semi", "distributed"}

    bed["parameter_sets"]["p"]["values"]["k_ep"] = 1.4
    (folder / "testbed.json").write_text(json.dumps(bed))
    assert cli.main(args) == 1
    assert "differences from the baseline" in (tmp_path / "out" / "report.md").read_text()
