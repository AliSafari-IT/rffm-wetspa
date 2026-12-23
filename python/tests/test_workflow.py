"""Morris sensitivity analysis and the calibrate-basin workflow (issue #20)."""

import json
import math
import re
from datetime import datetime, timedelta

import pytest

from rffm_wetspa import cli
from rffm_wetspa.calibration import ParameterSpec, SearchRun, calibrate
from rffm_wetspa.calibration.sensitivity import MEASURES, morris, trajectories
from rffm_wetspa.config import WetSpaConfig
from rffm_wetspa.progress import Progress
from rffm_wetspa.results import read_timeseries
from rffm_wetspa.synthetic import make_basin_folder
from rffm_wetspa.workflow import (
    calibrate_basin,
    check_periods,
    find_validation_table,
    join_tables,
    read_table,
)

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


def test_tables_are_read_as_the_model_reads_them(tmp_path):
    root = make_basin_folder(tmp_path / "basin", nsteps=60, dt_hours=1)
    cfg = WetSpaConfig.load(root / "run" / "wetspa.json")
    for path in (cfg.precip_file, cfg.obs_discharge_file):
        header, *rows = path.read_text().splitlines()
        fields = [r.split() for r in rows]
        rows = [" ".join([*f[:3], f"{f[3]}.5", "1.5D+00", *f[5:]]) for f in fields]
        path.write_text("\n".join([header, *rows]) + "\n")
    first = read_table(cfg.precip_file).times[0]
    assert first == datetime(2001, 10, 1, 0, 30)
    # exactly three steps
    check_periods(cfg, 0, (first, first + timedelta(hours=2)), None)


def test_progress_keeps_a_complete_file(tmp_path):
    path = tmp_path / "new" / "progress.json"
    progress = Progress(path)
    progress.start("calibration", 2, "semi")
    assert json.loads(path.read_text()) == {
        "step": "calibration",
        "model": "semi",
        "done": 0,
        "total": 2,
        "objective_value": None,
        "am": None,
    }
    progress.searched(SearchRun(0.4, math.nan, {"kg": 0.0123456}), best=True)
    for _ in range(3):
        progress.run_done()
    data = json.loads(path.read_text())
    assert (data["done"], data["total"]) == (3, 3)  # never more than 100 %
    assert (data["objective_value"], data["am"]) == (0.4, None)
    progress.start("validation", 1)
    data = json.loads(path.read_text())
    assert data["objective_value"] is None
    assert (data["scores"], data["best_parameters"]) == ([[0.4, None]], {"kg": 0.012346})
    assert [f.name for f in path.parent.iterdir()] == ["progress.json"]


def test_a_progress_file_that_cannot_be_written_stops_nothing(tmp_path):
    (tmp_path / "progress.json").mkdir()
    progress = Progress(tmp_path / "progress.json")
    progress.start("reference", 1)
    progress.run_done()
    (tmp_path / "file").touch()
    with pytest.raises(ValueError, match="cannot create the folder"):
        Progress(tmp_path / "file" / "progress.json")


@pytest.mark.parametrize(
    ("options", "message"),
    [
        ({"budget": 1}, "at least 2"),
        ({"budget": -5}, "at least 2"),
        ({"method": "gml", "objective": "am"}, "sum of squares"),
        ({"method": "gml", "budget": 5}, "at least 10"),
        ({"method": "gml", "budget": 9}, "at least 10"),
        # 40 % of the budget goes to the calibration that gives lambda
        ({"method": "gml", "objective": "boxcox", "budget": 24}, "at least 25"),
        ({"objective": "boxcox", "budget": 3}, "at least 4"),
        ({"budget": 0, "distributed_budget": 5}, "semi-distributed budget first"),
        ({"distributed_budget": 1}, "at least 2"),
    ],
)
def test_impossible_settings_are_refused_before_any_run(tmp_path, options, message):
    with pytest.raises(ValueError, match=message):
        calibrate_basin(tmp_path / "none.json", tmp_path / "out", executable="none", **options)
    assert not (tmp_path / "out").exists()


def _day(text, end=False):
    return datetime.fromisoformat(text) + timedelta(hours=23 * end, minutes=59 * end)


CAL = "2002-06-01..2003-05-31"


@pytest.mark.parametrize(
    ("options", "message"),
    [
        (["--calibration", "2003-06-01..2002-06-01"], "before it starts on 2003-06-01"),
        (["--calibration", CAL, "--validation", "2003-09-01..2003-07-01"], "validation .* before"),
        (["--calibration", "2001-06-01..2002-12-31"], "not inside the record"),
        (["--calibration", "2002-06-01..2005-01-01"], "2001-10-01 to 2003-08-31"),
        (["--calibration", CAL, "--validation", "2003-06-01..2003-09-01"], "validation .* record"),
        (["--calibration", "2001-12-01..2002-12-31"], "inside the warm-up of 100 days"),
        (
            ["--calibration", CAL, "--validation", "2003-05-31..2003-08-31"],
            "validation period starts on 2003-05-31, inside the calibration period, "
            "which ends on 2003-05-31",
        ),
        (
            ["--calibration", CAL, "--validation", "2002-02-01..2002-06-01"],
            "calibration period starts on 2002-06-01, inside the validation period",
        ),
        (["--calibration", "2002-06-01..2002-06-02"], "has 2 measured flow values"),
        (["--calibration", "2002-02-01..2002-02-28"], "has 0 measured flow values"),
        (["--params", ""], "at least one parameter"),
        (["--params", "kg,none"], "not a calibratable"),
        (["--range", "kg=0.2:0.1"], "kg"),
    ],
)
def test_wrong_setup_stops_before_the_first_run(tmp_path, monkeypatch, capsys, options, message):
    root = make_basin_folder(tmp_path / "basin", nsteps=700)
    config = root / "run" / "wetspa.json"
    q = WetSpaConfig.load(config).obs_discharge_file
    header, *rows = q.read_text().splitlines()
    february = ["2002", "2"]
    rows = [" ".join([*r.split()[:4], "-999"]) if r.split()[:2] == february else r for r in rows]
    q.write_text("\n".join([header, *rows]) + "\n")

    def no_run(*args, **kwargs):
        raise AssertionError("a model run was started")

    monkeypatch.setattr("rffm_wetspa.workflow.run", no_run)
    monkeypatch.setattr("rffm_wetspa.workflow.find_executable", lambda: "none")
    args = ["calibrate-basin", str(config), "-o", str(tmp_path / "out"), "--warmup-days", "100"]
    assert cli.main([*args, *options]) == 2
    assert re.search(message, capsys.readouterr().err)
    assert not (tmp_path / "out" / "wetspa.json").exists()


def test_right_periods_are_accepted(tmp_path):
    root = make_basin_folder(tmp_path / "basin", nsteps=700)
    cfg = WetSpaConfig.load(root / "run" / "wetspa.json")
    calibration = (_day("2002-01-09"), _day("2003-02-28", end=True))
    check_periods(cfg, 100, calibration, None)
    # up to the last day of the record, and a validation before the calibration
    check_periods(cfg, 100, calibration, (_day("2003-03-01"), _day("2003-08-31", end=True)))
    later = (_day("2003-01-01"), _day("2003-08-31", end=True))
    check_periods(cfg, 100, later, (_day("2002-02-01"), _day("2002-12-31", end=True)))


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
    assert cfg.model == "distributed"  # that of the last stage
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


class _Recorder(Progress):
    """Keeps every state that a reader of the file could see."""

    def __init__(self, path, **options):
        super().__init__(path, **options)
        self.seen = []

    def _write(self):
        super()._write()
        self.seen.append(json.loads(self._path.read_text()))

    def last(self, step, model=None):
        return [s for s in self.seen if (s["step"], s["model"]) == (step, model)][-1]


@pytest.mark.parametrize(
    ("method", "objective"), [("dds", "nse"), ("dds", "am"), ("gml", "boxcox_arima")]
)
def test_progress_counts_every_model_run(tmp_path, wetspa_bin, method, objective):
    config = _split_basin(tmp_path / "basin", 500, 700)
    progress = _Recorder(tmp_path / "progress.json", monthly=True)
    report = calibrate_basin(
        config,
        tmp_path / "out",
        validation_suffix="_2",
        warmup_days=100,
        method=method,
        objective=objective,
        budget=40 if method == "gml" else 10,
        trajectories=2,
        distributed=False,
        workers=2,
        progress=progress,
    )
    steps = list(dict.fromkeys(s["step"] for s in progress.seen))
    assert steps == ["reference", "sensitivity", "calibration", "validation"]
    for step, model in (("reference", None), ("sensitivity", "semi"), ("validation", None)):
        state = progress.last(step, model)
        assert state["done"] == state["total"]
    state = progress.last("calibration", "semi")
    stage = json.loads((tmp_path / "out" / "calibration.json").read_text())["stages"][0]
    assert state["done"] == stage["runs"] <= state["total"]
    if method == "dds":  # uses its whole budget, so the plan is exact
        assert state["done"] == state["total"]
    assert state["objective_value"] == pytest.approx(stage["objective_value"])
    assert state["am"] == pytest.approx(report["runs"][-1]["calibration"]["am"])

    # One score for each run of the search, and none for the runs around it.
    scores = state["scores"]
    if method == "dds":
        assert len(scores) == 10
    assert len(scores) < stage["runs"]
    assert min(f for f, _ in scores[state.get("scores_from", 0) :]) == pytest.approx(
        stage["objective_value"], rel=1e-4
    )
    assert ("scores_from" in state) == objective.startswith("boxcox")
    assert state["best_parameters"] == pytest.approx(stage["parameters"], rel=1e-4)
    mu = {p["name"]: p["mu_star"]["am"] for p in report["sensitivity"]["parameters"]}
    assert {p["name"]: p["am"] for p in state["sensitivity"]} == pytest.approx(mu, rel=1e-4)

    # The validation years start on 13 February 2003, and none of them is in the file.
    monthly = progress.seen[-1]["monthly"]
    assert (monthly["months"][0], monthly["months"][-1]) == ("2002-01", "2003-02")
    assert len(monthly["observed_m3s"]) == len(monthly["simulated_m3s"]) == 14
    assert progress.seen[-1]["scores"] == scores


def test_a_failed_run_of_the_search_has_a_score_too():
    seen = []

    class Watcher:
        def searched(self, run, best):
            seen.append((run.objective_value, best))

    def simulator(values):
        if values["kg"] > 0.05:
            raise ValueError("too high")
        times = [datetime(2002, 1, 1) + timedelta(days=i) for i in range(5)]
        return times, [values["kg"]] * 5, [0.01, 0.02, 0.03, 0.02, 0.01]

    result = calibrate(
        simulator,
        [ParameterSpec("kg", 0.01, 0.1, 0.02)],
        "lhs",
        "sse",
        12,
        watcher=Watcher(),
        analyse_result=False,
    )
    assert len(seen) == 12
    assert any(math.isinf(f) and not best for f, best in seen)
    assert [f for f, best in seen if best][-1] == result.objective_value


def _bundle(folder, out, *options):
    assert cli.main(["bundle-calibration", str(folder), "-o", str(out), *options]) == 0

    def fail(token):
        raise AssertionError(f"{token} is not strict JSON")

    return json.loads(out.read_text(), parse_constant=fail)


def test_calibration_bundle(tmp_path, wetspa_bin):
    config = _split_basin(tmp_path / "basin", 500, 700)
    out = tmp_path / "calibration"
    args = ["calibrate-basin", str(config), "-o", str(out), "--validation-suffix", "_2"]
    args += ["--warmup-days", "100", "--budget", "8", "--trajectories", "2", "--semi-only"]
    assert cli.main([*args, "--progress", str(tmp_path / "progress.json")]) == 0
    progress = json.loads((tmp_path / "progress.json").read_text())
    assert progress["step"] == "validation" and len(progress["scores"]) == 8
    assert "monthly" not in progress  # only when asked

    file = tmp_path / "results.json"
    data = _bundle(out, file)
    text = file.read_text()
    assert str(tmp_path) not in text
    for word in ("q_obs", "Q.txt", "output_dir", "executable"):
        assert word not in text

    assert (data["format"], data["schema"]) == ("rffm-calibration", 1)
    assert data["settings"]["budget"] == 8 and data["settings"]["objective"] == "nse"
    assert (data["stopped_early"], data["search_runs"]) == (False, 8)
    assert data["periods"]["calibration"] == ["2002-01-09T00:00", "2003-02-12T00:00"]
    assert data["periods"]["validation"] == ["2003-02-13T00:00", "2003-08-31T00:00"]
    assert [r["name"] for r in data["runs"]] == ["reference", "calibrated"]
    assert list(data["runs"][1]["validation"])[0] == "am"
    assert len(data["parameters"]) == 6 and data["parameters"][0]["calibrated"] is not None
    assert len(data["sensitivity"]["parameters"]) == 6
    trace = data["stages"][0]["trace"]
    assert trace[-1][1] == pytest.approx(data["stages"][0]["objective_value"])

    assert WetSpaConfig.load(out / "wetspa.json").model == "distributed"
    assert WetSpaConfig.load(out / "calibrated.json").model == "semi"

    results = data["results"]
    assert results["format"] == "rffm-results"
    # The scores are those of the report, for the calibration period alone.
    metrics = results["metrics"]
    assert [metrics["start"], metrics["end"]] == data["periods"]["calibration"]
    report = json.loads((out / "report.json").read_text())["runs"][1]
    for measure in MEASURES:
        assert metrics["scores"][measure] == pytest.approx(report["calibration"][measure])
        assert data["runs"][1]["validation"][measure] == report["validation"][measure]
    q = read_timeseries(out / "runs" / "calibrated-semi" / "discharge.csv")
    assert results["discharge"]["q_m3s"] == pytest.approx(q["q_m3s"], rel=1e-5)
    for p in data["parameters"]:
        assert results["parameters"][p["name"]] == p["calibrated"]

    observed = _bundle(out, file, "--include-observed")["results"]["discharge"]["q_obs_m3s"]
    assert len(observed) == 700

    # A later calibration in the same folder that did not finish.
    base = out / "wetspa.json"
    base.write_text(base.read_text())
    assert cli.main(["bundle-calibration", str(out), "-o", str(file)]) == 2
    assert cli.main(["bundle-calibration", str(tmp_path), "-o", str(file)]) == 2


def test_the_whole_joined_record_can_be_calibrated_without_a_validation(tmp_path, wetspa_bin):
    config = _split_basin(tmp_path / "basin", 300, 400)
    out = tmp_path / "calibration"
    args = ["calibrate-basin", str(config), "-o", str(out), "--validation-suffix", "_2"]
    args += ["--warmup-days", "50", "--budget", "2", "--trajectories", "2", "--semi-only"]
    args += ["--calibration", "2002-01-01..2002-11-04", "--no-validation"]
    assert cli.main([*args, "--validation", "2002-01-01..2002-02-01"]) == 2
    assert cli.main(args) == 0
    report = json.loads((out / "report.json").read_text())
    assert report["periods"] == {"calibration": "2002-01-01 – 2002-11-04", "validation": "–"}
    assert all(r["validation"] is None for r in report["runs"])


def test_sensitivity_without_calibration(tmp_path, wetspa_bin):
    root = make_basin_folder(tmp_path / "basin", nsteps=200)
    out = tmp_path / "calibration"
    args = ["calibrate-basin", str(root / "run" / "wetspa.json"), "-o", str(out)]
    args += ["--warmup-days", "50", "--budget", "0", "--trajectories", "2", "--semi-only"]
    assert cli.main(args) == 0
    assert not (out / "calibrated.json").exists()
    md = (out / "report.md").read_text()
    assert "Sensitivity analysis only" in md and "## Sensitivity (Morris)" in md
    data = _bundle(out, tmp_path / "results.json")
    assert [r["name"] for r in data["runs"]] == ["reference"]
    assert data["stages"] == [] and data["periods"]["validation"] is None
    assert all(p["calibrated"] is None for p in data["parameters"])
    assert data["results"]["parameters"]["k_run"] == data["parameters"][0]["reference"]


def _stop_after(runs, path):
    """A progress file whose reader asks to stop after so many runs of the search."""

    class Impatient(_Recorder):
        def searched(self, run, best):
            super().searched(run, best)
            if len(self._scores) == runs:
                path.touch()

    return Impatient


@pytest.mark.parametrize("objective", ["am", "nse", "boxcox_arima"])
def test_a_stopped_search_keeps_the_best_values(tmp_path, wetspa_bin, objective):
    config = _split_basin(tmp_path / "basin", 500, 700)
    stop = tmp_path / "stop"
    progress = _stop_after(4, stop)(tmp_path / "progress.json")
    out = tmp_path / "out"
    options = {"warmup_days": 100, "trajectories": 2, "distributed": False}
    report = calibrate_basin(
        config, out, "_2", objective=objective, budget=40, progress=progress, stop_file=stop,
        **options,
    )  # fmt: skip
    # The first of the two searches of Box-Cox was stopped; its best run is scored again.
    searched = 5 if objective == "boxcox_arima" else 4
    assert (report["stopped_early"], report["search_runs"]) == (True, searched)
    assert f"**Stopped early**, after {searched} of 40 runs" in (out / "report.md").read_text()
    state = progress.last("calibration", "semi")
    assert len(state["scores"]) == searched
    assert state["done"] == state["total"]  # the runs that still followed were announced
    stage = json.loads((out / "calibration.json").read_text())["stages"][0]
    assert min(f for f, _ in state["scores"][state.get("scores_from", 0) :]) == pytest.approx(
        stage["objective_value"], rel=1e-4
    )
    assert ("analysis" in stage) == (objective != "am")
    kept = WetSpaConfig.load(out / "calibrated.json").parameters
    assert {k: getattr(kept, k) for k in stage["parameters"]} == pytest.approx(stage["parameters"])
    assert report["runs"][-1]["calibration"]["am"] == pytest.approx(state["am"])
    with pytest.raises(ValueError, match="exists already"):
        calibrate_basin(config, out, "_2", stop_file=stop, **options)


def test_a_stop_after_the_last_run_changes_nothing(tmp_path, wetspa_bin):
    config = _split_basin(tmp_path / "basin", 500, 700)
    stop = tmp_path / "stop"
    report = calibrate_basin(
        config,
        tmp_path / "out",
        "_2",
        warmup_days=100,
        trajectories=2,
        distributed=False,
        budget=5,
        progress=_stop_after(5, stop)(tmp_path / "progress.json"),
        stop_file=stop,
    )
    assert stop.exists()
    assert (report["stopped_early"], report["search_runs"]) == (False, 5)
    assert "Stopped early" not in (tmp_path / "out" / "report.md").read_text()


def test_a_stop_after_the_first_search_prevents_the_distributed_one(tmp_path, wetspa_bin):
    config = _split_basin(tmp_path / "basin", 500, 700)
    stop = tmp_path / "stop"
    report = calibrate_basin(
        config,
        tmp_path / "out",
        "_2",
        warmup_days=100,
        trajectories=2,
        budget=5,
        distributed_budget=5,
        progress=_stop_after(5, stop)(tmp_path / "progress.json"),
        stop_file=stop,
    )
    assert (report["stopped_early"], report["search_runs"]) == (True, 5)
    stages = json.loads((tmp_path / "out" / "calibration.json").read_text())["stages"]
    assert [stage["model"] for stage in stages] == ["semi"]


def test_box_cox_begins_no_new_group_of_runs_after_a_stop(tmp_path, wetspa_bin):
    config = _split_basin(tmp_path / "basin", 500, 700)
    stop = tmp_path / "stop"
    report = calibrate_basin(
        config,
        tmp_path / "out",
        "_2",
        warmup_days=100,
        trajectories=2,
        distributed=False,
        method="lhs",
        objective="boxcox",
        budget=60,
        workers=3,
        progress=_stop_after(4, stop)(tmp_path / "progress.json"),
        stop_file=stop,
    )
    assert report["stopped_early"]
    assert report["search_runs"] <= 4 + 2 + 1  # those going on, and the best one with its λ
