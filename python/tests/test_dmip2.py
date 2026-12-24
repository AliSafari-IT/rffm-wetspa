"""DMIP2 testbed: published parameters, scoring against the paper, report (issue #10)."""

import json
import math
from datetime import datetime, timedelta

import pytest

from rffm_wetspa import cli, dmip2
from rffm_wetspa.config import WetSpaConfig
from rffm_wetspa.results import TimeSeries


def series(start, days, obs=lambda i: 5.0 + math.sin(i / 50), factor=1.0):
    times = [start + timedelta(hours=i) for i in range(days * 24)]
    q = [obs(i) for i in range(len(times))]
    return TimeSeries(times, {"q_m3s": [factor * v for v in q], "q_obs_m3s": list(q)})


def basin_folder(root, basin="eldo2", dt_hours=1):
    run = root / basin / "run"
    run.mkdir(parents=True)
    cfg = {"grid_dir": "grids", "precip_file": "P.txt", "pet_file": "E.txt", "dt_hours": dt_hours}
    (run / "wetspa.json").write_text(json.dumps(cfg))
    return root


def write_gauges(root, ts, basin="eldo2", scenario="published"):
    out = root / basin / "scenarios" / "output" / scenario
    out.mkdir(parents=True)
    rows = [f"time,{basin}_q_m3s,{basin}_q_obs_m3s"]
    for t, s, o in zip(ts.times, ts["q_m3s"], ts["q_obs_m3s"], strict=True):
        rows.append(f"{t:%Y-%m-%dT%H:%M},{s!r},{o!r}")
    (out / "gauges.csv").write_text("\n".join(rows) + "\n")


def test_published_values_cover_every_basin():
    assert set(dmip2.PUBLISHED_AM) == set(dmip2.PUBLISHED_PARAMETERS) == set(dmip2.BASIN_NAMES)
    assert dmip2.published("talo2", "talo2", "calibration") == {"am": 0.87, "category": "excellent"}
    assert dmip2.published("eldo2", "eldo2", "calibration")["category"] == "very good"
    assert dmip2.published("bluo2", "connr", "calibration") is None
    assert dmip2.published("bluo2", "unknown", "validation") is None


def test_score_period_needs_enough_observations():
    ts = series(datetime(1996, 10, 1), 10)
    start, end = datetime(1996, 10, 1), datetime(1996, 10, 11)
    full = dmip2.score_period(ts, start, end)
    assert full["am"] == pytest.approx(1.0) and full["category"] == "excellent"
    assert full["coverage"] == 1.0
    for i in range(130):  # more than half of 240 hours missing
        ts["q_obs_m3s"][i] = -999.0
    assert dmip2.score_period(ts, start, end) is None
    assert dmip2.score_period(ts, datetime(2010, 1, 1), datetime(2011, 1, 1)) is None


@pytest.mark.parametrize("column", ["q_m3s", "q_obs_m3s"])
def test_score_period_without_variation_has_no_scores(column):
    ts = series(datetime(1996, 10, 1), 10)
    ts[column][:] = [0.1] * 240
    assert dmip2.score_period(ts, datetime(1996, 10, 1), datetime(1996, 10, 11)) is None


def test_daily_means_skip_days_with_few_observations():
    ts = series(datetime(1996, 9, 30), 3, obs=lambda i: 2.0)
    for i in range(48, 48 + 7):
        ts["q_obs_m3s"][i] = -999.0
    d = dmip2.daily_means(ts)
    assert d == {"start": "1996-10-01", "simulated": [2.0, 2.0], "observed": [2.0, None]}


def test_testbed_scores_report_and_baseline(tmp_path, capsys):
    root = basin_folder(tmp_path / "testbed")
    write_gauges(root, series(datetime(1996, 10, 1), 3652, factor=1.05))
    args = ["dmip2", str(root), "--reuse"]
    saved = tmp_path / "baseline.json"
    assert cli.main([*args, "--save-baseline", str(saved)]) == 0
    assert "2 of 2 parent-basin results" in capsys.readouterr().out
    cfg = WetSpaConfig.load(root / "eldo2" / "scenarios" / "published.json")
    assert cfg.parameters.k_run == 14.17 and cfg.model == "distributed"
    result = json.loads((root / "report" / "distributed" / "testbed.json").read_text())
    entry = result["basins"]["eldo2"]["gauges"]["eldo2"]["calibration"]
    assert entry["simulated"]["pbias"] == pytest.approx(5.0)
    assert entry["published"]["am"] == 0.70
    other = [*args, "--drainage-exponent", "brooks_corey", "--baseline", str(saved)]
    assert cli.main(other) == 1
    assert "drainage_exponent: 'brooks_corey' vs baseline 'table'" in capsys.readouterr().out
    assert cli.main(args) == 0
    html = (root / "report" / "distributed" / "report.html").read_text()
    assert "__DATA__" not in html and "Baron Fork River at Eldon" in html

    assert cli.main([*args, "--baseline", str(saved)]) == 0
    result["basins"]["eldo2"]["gauges"]["eldo2"]["calibration"]["simulated"]["am"] -= 0.01
    saved.write_text(json.dumps(result))
    assert cli.main([*args, "--baseline", str(saved)]) == 1
    assert "eldo2.eldo2.calibration.simulated.am" in capsys.readouterr().out
    result["model"] = "semi"
    assert dmip2.compare({**result, "model": "distributed"}, result, 1e-6)


def test_testbed_errors(tmp_path):
    with pytest.raises(FileNotFoundError, match="no DMIP2 basin"):
        dmip2.basins_in(tmp_path)
    root = basin_folder(tmp_path / "daily", dt_hours=24)
    with pytest.raises(FileNotFoundError, match="has no basin talo2"):
        dmip2.run_testbed(root, ["talo2"])
    with pytest.raises(ValueError, match="hourly"):
        dmip2.run_testbed(root, reuse=True)
