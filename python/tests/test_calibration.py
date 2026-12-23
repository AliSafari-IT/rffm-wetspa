"""Calibration tooling: parameter scaling, objectives, optimisers and WetSpa runs."""

import json
import math
import random
from concurrent.futures import ThreadPoolExecutor
from datetime import datetime, timedelta

import pytest

from rffm_wetspa import run
from rffm_wetspa.calibration import (
    METHODS,
    Objective,
    ParameterSpec,
    WetSpaSimulator,
    arima_disturbances,
    boxcox,
    boxcox_lambda,
    calibrate,
    calibrated_config,
    compare,
    comparison_table,
    fit_ar,
    minimize,
    narrow_ranges,
    parameter_specs,
)
from rffm_wetspa.calibration.optimizers import STOPPED, Evaluation
from rffm_wetspa.cli import main
from rffm_wetspa.synthetic import make_basin

# ------------------------------------------------------------------------- parameters


def test_unit_scaling_round_trips():
    lin = ParameterSpec("k_ep", 0.8, 1.5)
    log = ParameterSpec("kg", 1e-4, 1e-2, log=True)
    assert lin.to_unit(1.15) == pytest.approx(0.5)
    assert log.from_unit(0.5) == pytest.approx(1e-3)  # geometric middle
    for s in (lin, log):
        for u in (0.0, 0.3, 1.0):
            assert s.to_unit(s.from_unit(u)) == pytest.approx(u)
        assert s.lower <= s.from_unit(1.0) <= s.upper


def test_spec_validation():
    with pytest.raises(ValueError):
        ParameterSpec("ki", 2, 1)
    with pytest.raises(ValueError):
        ParameterSpec("g0", 0, 10, log=True)
    with pytest.raises(ValueError):
        parameter_specs(["title"])
    with pytest.raises(ValueError, match="not calibrated"):
        parameter_specs(["ki"], {"kg": (0.001, 0.1)})


def test_parameter_specs_defaults_overrides_and_start():
    from rffm_wetspa.config import Parameters

    specs = parameter_specs(overrides={"kg": (1e-4, 1e-2)}, initial=Parameters(ki=3.0))
    by = {s.name: s for s in specs}
    assert list(by) == ["k_run", "p_max", "k_ep", "g_max", "ki", "kg"]
    assert (by["kg"].lower, by["kg"].upper, by["kg"].log) == (1e-4, 1e-2, True)
    assert by["ki"].start == 3.0


def test_narrow_ranges_keeps_the_optimum_inside():
    specs = [ParameterSpec("ki", 0.5, 10, log=True), ParameterSpec("k_ep", 0.8, 1.5)]
    narrowed = narrow_ranges(specs, {"ki": 9.9, "k_ep": 1.0}, 0.2)
    ki, kep = narrowed
    assert ki.upper == pytest.approx(10) and ki.lower > 0.5 and ki.lower <= 9.9
    assert kep.upper - kep.lower == pytest.approx(0.2 * 0.7)
    assert kep.lower <= 1.0 <= kep.upper and kep.start == 1.0


# ------------------------------------------------------------------------- objectives


def test_boxcox():
    assert boxcox(1.0, 0.5) == pytest.approx(0.0)
    assert boxcox(math.e, 0.0) == pytest.approx(1.0)
    assert boxcox(4.0, 1.0) == pytest.approx(3.0)


def test_arima_disturbances_recover_the_noise():
    rng = random.Random(1)
    eps = [rng.gauss(0, 1) for _ in range(500)]
    # ARIMA(2,1,0): differences follow an AR(2) process
    w = [0.0, 0.0]
    for e in eps[2:]:
        w.append(0.6 * w[-1] - 0.2 * w[-2] + e)
    eta = [0.0]
    for v in w[1:]:
        eta.append(eta[-1] + v)
    out = arima_disturbances(eta, 2, 1, 0, [0.6, -0.2], [])
    assert len(out) == len(eta) - 3  # k = max(p, q) + d
    assert out[5:] == pytest.approx(eps[8:], abs=1e-9)
    phi = fit_ar(eta, 2, d=1)
    assert phi == pytest.approx([0.6, -0.2], abs=0.1)


def test_arima_skips_gaps_and_ma_terms():
    eta = [1.0, 2.0, None, 4.0, 5.0, 6.0]
    out = arima_disturbances(eta, 1, 0, 1, [0.5], [0.3])
    # t=1: 2 - 0.5*1 = 1.5; t=2 gap; t=3 lag missing; t=4: 5 - 2 = 3; t=5: 6 - 2.5 - 0.9
    assert out == pytest.approx([1.5, 3.0, 2.6])


def test_objective_values():
    obs = [1.0, 2.0, 3.0, 4.0, -9999.0]
    assert Objective("nse").value(obs[:4] + [1.0], obs) == pytest.approx(0.0)
    assert Objective("sse").value([1.0, 2.0, 3.0, 5.0, 0.0], obs) == pytest.approx(1.0)
    assert Objective("kge").value([math.inf] * 5, obs) == math.inf
    assert Objective("boxcox_arima", arima=(1, 1, 1)).extra_names == ["phi1", "theta1"]
    assert not Objective("kge").least_squares
    with pytest.raises(ValueError):
        Objective("rmse")


# ------------------------------------------------------------------------- optimisers


def _quadratic(target, scale):
    def f(u):
        r = [(a - b) * w for a, b, w in zip(u, target, scale, strict=True)]
        return Evaluation(sum(v * v for v in r), r)

    return f


@pytest.mark.parametrize("method", sorted(METHODS))
def test_optimisers_find_the_minimum_within_budget(method):
    target = [0.3, 0.7, 0.55]
    res = minimize(_quadratic(target, [1, 3, 10]), 3, method, budget=400, seed=3)
    assert res.nfev <= 400
    assert res.f < (0.1 if method == "lhs" else 1e-2)
    assert [f for _, f in res.trace] == sorted((f for _, f in res.trace), reverse=True)


def test_gml_needs_least_squares_and_multistart_works():
    with pytest.raises(ValueError, match="least-squares"):
        minimize(lambda u: Evaluation(sum(u)), 2, "gml", 50)

    # two minima: a local one near 0.2 and the global one at 0.85
    def bimodal(u):
        x = u[0]
        r = [min(3 * (x - 0.2) + 0.5, 5 * (x - 0.85)) if x < 0.6 else 5 * (x - 0.85)]
        return Evaluation(r[0] ** 2, r)

    single = minimize(bimodal, 1, "gml", 200, x0=[0.1], seed=0)
    multi = minimize(bimodal, 1, "gml", 200, x0=[0.1], seed=0, starts=6)
    assert multi.f <= single.f
    assert multi.x[0] == pytest.approx(0.85, abs=0.02)


# ------------------------------------------------------- calibration of a toy model


def _toy():
    """Linear reservoir, observations with AR(1) errors in Box-Cox space."""
    rng = random.Random(3)
    n = 1200
    rain = [rng.expovariate(1 / 8) if rng.random() < 0.25 else 0.0 for _ in range(n)]
    times = [datetime(2000, 1, 1) + timedelta(days=i) for i in range(n)]

    def model(v):
        s, out = 50.0, []
        for r in rain:
            s += r / v["k_run"]
            q = v["kg"] * s
            s -= q
            out.append(q + 0.2)
        return out

    lam, eta, obs = 0.3, 0.0, []
    for q in model({"kg": 0.05, "k_run": 2.0}):
        eta = 0.8 * eta + rng.gauss(0, 0.05)
        obs.append((((q**lam - 1) / lam + eta) * lam + 1) ** (1 / lam))
    specs = [ParameterSpec("kg", 0.005, 0.5, log=True), ParameterSpec("k_run", 1, 5)]
    return (lambda v: (times, model(v), obs)), specs, times


def test_boxcox_arima_calibration_whitens_residuals_and_widens_intervals():
    sim, specs, times = _toy()
    cal, val = (times[0], times[799]), (times[800], times[-1])
    plain = calibrate(sim, specs, "gml", "sse", 200, cal, val)
    arima = calibrate(sim, specs, "gml", Objective("boxcox_arima", 0.3, arima=(1, 0, 0)), 200, cal)
    assert plain.validation["nse"] > 0.9
    assert plain.analysis.durbin_watson < 1.0  # autocorrelated residuals
    assert arima.analysis.durbin_watson == pytest.approx(2.0, abs=0.2)  # white noise
    assert arima.error_model["phi1"] == pytest.approx(0.8, abs=0.06)
    k_run = {p.name: p for p in arima.analysis.parameters}["k_run"]
    assert k_run.ci_lower <= 2.0 <= k_run.ci_upper
    width = {p.name: p.ci_upper - p.ci_lower for p in plain.analysis.parameters}
    assert k_run.ci_upper - k_run.ci_lower > width["k_run"]


def test_boxcox_lambda_estimate_and_auto_lambda():
    sim, specs, _ = _toy()
    times, q, obs = sim({"kg": 0.05, "k_run": 2.0})
    assert boxcox_lambda(q, obs) == pytest.approx(0.3, abs=0.1)
    res = calibrate(sim, specs, "gml", "boxcox", 200, auto_lambda=True, analyse_result=False)
    assert res.lambda_history[0] == 1.0
    assert res.objective["lambda"] == pytest.approx(0.3, abs=0.12)


def test_compare_runs_every_method_at_the_same_budget():
    sim, specs, _ = _toy()
    results = compare(sim, specs, ["dds", "sce", "de"], "kge", budget=120, seed=1)
    rows = comparison_table(results)
    assert [r["method"] for r in rows] == ["dds", "sce", "de"]
    assert all(r["runs"] <= 120 and r["cal_kge"] > 0.8 for r in rows)


# --------------------------------------------------- WetSpa runs (compiled model)


def _twin(tmp_path, wetspa_bin, model):
    """Synthetic basin whose 'observations' are a model run with known parameters."""
    basin = make_basin(tmp_path, nsteps=300)
    truth = {"ki": 3.0, "kg": 0.02, "k_ep": 1.1}
    cfg = basin.config.model_copy(update={"model": model, "maps": []})
    t = cfg.model_copy(
        update={
            "parameters": cfg.parameters.model_copy(update=truth),
            "output_dir": tmp_path / "truth",
        }
    )
    q = run(t, executable=wetspa_bin).discharge
    path = tmp_path / "Q_twin.txt"
    with open(path, "w") as fh:
        fh.write("year\tmonth\tday\thour\tq\n")
        for time, v in zip(q.times, q["q_m3s"], strict=True):
            fh.write(f"{time.year}\t{time.month}\t{time.day}\t{time.hour}\t{v:.6f}\n")
    return cfg.model_copy(update={"obs_discharge_file": path}), truth


@pytest.mark.parametrize("model", ["semi", "distributed"])
def test_gml_recovers_known_parameters(tmp_path, wetspa_bin, model):
    cfg, truth = _twin(tmp_path, wetspa_bin, model)
    specs = parameter_specs(["ki", "kg", "k_ep"])
    sim = WetSpaSimulator(cfg, executable=wetspa_bin, workdir=tmp_path / "runs")
    res = calibrate(sim, specs, "gml", "sse", 150, workers=4, starts=2, seed=1)
    assert res.calibration["nse"] > 0.999
    assert res.model == model
    for k, v in truth.items():
        assert res.parameters[k] == pytest.approx(v, rel=0.05)
    assert not any((tmp_path / "runs").iterdir())  # run folders are cleaned up
    assert calibrated_config(cfg, res).parameters.ki == res.parameters["ki"]


def test_two_stage_semi_then_distributed(tmp_path, wetspa_bin):
    cfg, truth = _twin(tmp_path, wetspa_bin, "distributed")
    specs = parameter_specs(["ki", "kg", "k_ep"])
    semi = WetSpaSimulator(cfg.model_copy(update={"model": "semi"}), executable=wetspa_bin)
    first = calibrate(semi, specs, "dds", "kge", 60, seed=2, analyse_result=False)
    narrowed = narrow_ranges(specs, first.parameters, 0.3)
    dist = WetSpaSimulator(cfg, executable=wetspa_bin)
    second = calibrate(dist, narrowed, "gml", "sse", 80, workers=4, analyse_result=False)
    assert second.model == "distributed"
    assert second.calibration["nse"] > 0.99


def test_cli_calibrate_compares_methods(tmp_path, wetspa_bin, monkeypatch):
    cfg, _ = _twin(tmp_path, wetspa_bin, "semi")
    cfg.save(tmp_path / "twin.json")
    monkeypatch.setenv("RFFM_WETSPA_BIN", str(wetspa_bin))
    out = tmp_path / "cal.json"
    rc = main(
        [
            "calibrate", str(tmp_path / "twin.json"),
            "--method", "gml", "--method", "dds",
            "--params", "ki,kg", "--range", "kg=0.001:0.1",
            "--objective", "boxcox_arima", "--arima", "1,0,0",
            "--lambda", "0.5", "--offset", "0.01",
            "--budget", "30", "--calibration", "2001-10-01..2002-04-30",
            "--validation", "2002-05-01..2002-07-27",
            "--save-config", str(tmp_path / "best.json"), "-o", str(out),
        ]
    )  # fmt: skip
    assert rc == 0
    report = json.loads(out.read_text())
    assert [r["method"] for r in report["table"]] == ["gml", "dds"]
    assert report["parameters"][1]["upper"] == 0.1
    assert "phi1" in report["results"][0]["error_model"]
    assert "analysis" in report["results"][0] and report["results"][1]["validation"]
    assert (tmp_path / "best.json").exists()


@pytest.mark.parametrize("method", ["gml", "dds", "sce", "de", "lhs"])
@pytest.mark.parametrize("workers", [1, 3])
def test_every_method_can_be_stopped(method, workers):
    done = []

    def bowl(u):
        r = [v - 0.3 for v in u]
        f = sum(v * v for v in r)
        done.append(f)
        return Evaluation(f, r)

    with ThreadPoolExecutor(workers) as pool:
        result = minimize(
            bowl, 3, method, 200, [0.9] * 3, 1,
            map_fn=lambda fn, points: list(pool.map(fn, points)),
            stop=lambda: len(done) >= 7,
        )  # fmt: skip
    assert result.message == STOPPED
    assert 7 <= len(done) < 7 + workers  # only the runs that were going on
    assert (result.nfev, result.f) == (len(done), min(done))


def test_a_stop_waits_for_the_first_successful_run():
    values = iter([math.inf, math.inf, 0.5, 0.1])
    result = minimize(lambda u: Evaluation(next(values)), 2, "dds", 50, stop=lambda: True)
    assert (result.nfev, result.f, result.message) == (3, 0.5, STOPPED)
