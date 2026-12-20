"""PEST++ route: set-up files, forward runs, multi-start and ensemble result parsing.

The real PEST++ executables are used when they are on PATH (CI installs them); the
parsing is also checked with small stand-ins that write PEST++'s result files.
"""

import json
import shutil
import stat
import subprocess
import sys
import textwrap
from datetime import datetime

import pytest

pytest.importorskip("pyemu")
pytest.importorskip("scipy")

import pyemu  # noqa: E402

from rffm_wetspa import run  # noqa: E402
from rffm_wetspa.calibration import Objective, parameter_specs  # noqa: E402
from rffm_wetspa.calibration.pestpp import (  # noqa: E402
    build_pest_setup,
    run_glm,
    run_ies,
    starting_points,
)
from rffm_wetspa.cli import main  # noqa: E402
from rffm_wetspa.synthetic import make_basin  # noqa: E402

TRUTH = {"ki": 3.0, "kg": 0.02, "k_ep": 1.1}


@pytest.fixture
def twin(tmp_path, wetspa_bin, monkeypatch):
    """Synthetic basin whose observations are a run with the TRUTH parameters."""
    monkeypatch.setenv("RFFM_WETSPA_BIN", str(wetspa_bin))
    basin = make_basin(tmp_path / "basin", nsteps=200)
    cfg = basin.config.model_copy(update={"model": "semi", "maps": []})
    t = cfg.model_copy(
        update={
            "parameters": cfg.parameters.model_copy(update=TRUTH),
            "output_dir": tmp_path / "truth",
        }
    )
    q = run(t, executable=wetspa_bin).discharge
    path = tmp_path / "Q_twin.txt"
    with open(path, "w") as fh:
        fh.write("year\tmonth\tday\thour\tq\n")
        for time, v in zip(q.times, q["q_m3s"], strict=True):
            fh.write(f"{time.year}\t{time.month}\t{time.day}\t{time.hour}\t{v:.6f}\n")
    return cfg.model_copy(update={"obs_discharge_file": path})


SPECS = parameter_specs(["ki", "kg", "k_ep"])
PERIOD = (datetime(2001, 10, 15), datetime(2002, 4, 18))


def test_setup_writes_a_valid_pest_problem(tmp_path, twin):
    setup = build_pest_setup(twin, SPECS, tmp_path / "pp", "sse", PERIOD)
    pst = pyemu.Pst(str(setup.pst))
    assert pst.npar_adj == 3 and pst.nobs == setup.n_obs > 100
    par = pst.parameter_data
    assert par.loc["kg", "partrans"] == "log" and par.loc["k_ep", "partrans"] == "none"
    assert par.loc["ki", "parubnd"] == 10.0
    assert "forward_run.py" in pst.model_command[0]
    # the forward run reproduces the observations at the true parameters
    (setup.directory / "params.txt").write_text("".join(f"{k} {v}\n" for k, v in TRUTH.items()))
    subprocess.run([sys.executable, "forward_run.py"], cwd=setup.directory, check=True)
    sim = [float(v) for v in (setup.directory / "sim.txt").read_text().split()]
    obs = pst.observation_data.obsval.tolist()
    assert len(sim) == len(obs)
    assert max(abs(a - b) for a, b in zip(sim, obs, strict=True)) < 1e-4


def test_setup_with_boxcox_arima_adds_error_model_parameters(tmp_path, twin):
    obj = Objective("boxcox_arima", 0.3, arima=(2, 1, 0))
    setup = build_pest_setup(twin, SPECS, tmp_path / "pp", obj, PERIOD)
    pst = pyemu.Pst(str(setup.pst))
    assert list(pst.parameter_data.loc[["phi1", "phi2"], "pargp"]) == ["arima", "arima"]
    assert (pst.observation_data.obsval == 0).all()
    settings = json.loads((setup.directory / "settings.json").read_text())
    assert settings["objective"] == "boxcox_arima" and settings["lam"] == 0.3


def test_setup_rejects_non_least_squares_and_non_empty_folders(tmp_path, twin):
    with pytest.raises(ValueError, match="least-squares"):
        build_pest_setup(twin, SPECS, tmp_path / "a", "kge", PERIOD)
    (tmp_path / "b").mkdir()
    (tmp_path / "b" / "x").write_text("x")
    with pytest.raises(ValueError, match="not empty"):
        build_pest_setup(twin, SPECS, tmp_path / "b", "sse", PERIOD)


def test_starting_points_are_space_filling_and_inside_bounds():
    for sampler in ("sobol", "lhs"):
        pts = starting_points(SPECS, 8, sampler, seed=1)
        assert len(pts) == 8 and pts[0]["ki"] == SPECS[0].start
        for p in pts:
            for s in SPECS:
                assert s.lower <= p[s.name] <= s.upper
        # one point per eighth of each (unit-scaled) range for LHS
        if sampler == "lhs":
            bins = sorted(int(SPECS[1].to_unit(p["kg"]) * 7) for p in pts[1:])
            assert bins == list(range(7))
    with pytest.raises(ValueError):
        starting_points(SPECS, 3, "halton")


FAKE_GLM = """\
#!{python}
# Stand-in for pestpp-glm: runs the model once at the starting values and writes the
# result files the real program writes (case.par, case.iobj).
import subprocess, sys
import pyemu
case = sys.argv[1][:-4]
pst = pyemu.Pst(sys.argv[1])
par = pst.parameter_data
with open("params.txt", "w") as fh:
    for n, v in par.parval1.items():
        fh.write(f"{{n}} {{v}}\\n")
subprocess.run([sys.executable, "forward_run.py"], check=True)
sim = [float(v) for v in open("sim.txt").read().split()]
phi = sum((a - b) ** 2 for a, b in zip(sim, pst.observation_data.obsval))
with open(case + ".par", "w") as fh:
    fh.write("single point\\n")
    for n, v in par.parval1.items():
        fh.write(f"{{n}} {{v}} 1.0 0.0\\n")
with open(case + ".iobj", "w") as fh:
    fh.write("iteration,model_runs_completed,total_phi\\n0,1,{{}}\\n".format(phi))
"""

FAKE_IES = """\
#!{python}
# Stand-in for pestpp-ies: writes a prior and a final ensemble and the phi summary.
import sys
import pyemu
case = sys.argv[1][:-4]
pst = pyemu.Pst(sys.argv[1])
n = int(pst.pestpp_options["ies_num_reals"])
names = list(pst.parameter_data.parnme)
for it in (0, pst.control_data.noptmax):
    with open(f"{{case}}.{{it}}.par.csv", "w") as fh:
        fh.write("real_name," + ",".join(names) + "\\n")
        for r in range(n):
            vals = [pst.parameter_data.loc[p, "parval1"] * (1 + 0.01 * r) for p in names]
            fh.write(f"{{r}}," + ",".join(str(v) for v in vals) + "\\n")
with open(case + ".phi.actual.csv", "w") as fh:
    fh.write("iteration,total_runs,mean,standard_deviation,min,max\\n0,10,5,1,3,8\\n3,40,1,0.2,0.7,1.5\\n")
"""


def _fake(tmp_path, name, body):
    exe = tmp_path / name
    exe.write_text(textwrap.dedent(body.format(python=sys.executable)))
    exe.chmod(exe.stat().st_mode | stat.S_IEXEC)
    return str(exe)


def test_multistart_glm_keeps_the_lowest_objective(tmp_path, twin):
    setup = build_pest_setup(twin, SPECS, tmp_path / "pp", "sse", PERIOD)
    res = run_glm(setup, starts=4, sampler="lhs", seed=2, exe=_fake(tmp_path, "glm", FAKE_GLM))
    assert len(res.runs) == 4
    assert res.best.phi == min(r.phi for r in res.runs)
    assert set(res.best.parameters) == {"ki", "kg", "k_ep"}
    assert res.to_dict()["engine"] == "pestpp-glm"


def test_ies_summarises_the_final_ensemble(tmp_path, twin):
    setup = build_pest_setup(twin, SPECS, tmp_path / "pp", "sse", PERIOD)
    res = run_ies(setup, realizations=10, iterations=3, exe=_fake(tmp_path, "ies", FAKE_IES))
    assert set(res.parameters) == {"ki", "kg", "k_ep"}
    assert res.parameters["ki"]["p05"] <= res.parameters["ki"]["p95"]
    assert res.phi["mean"] == 1.0


needs_pestpp = pytest.mark.skipif(
    shutil.which("pestpp-glm") is None or shutil.which("pestpp-ies") is None,
    reason="PEST++ executables not on PATH",
)


@needs_pestpp
@pytest.mark.needs_pestpp
def test_pestpp_glm_recovers_known_parameters(tmp_path, twin):
    setup = build_pest_setup(twin, SPECS, tmp_path / "pp", "sse", PERIOD, noptmax=15)
    res = run_glm(setup, starts=2, sampler="sobol", seed=1)
    for k, v in TRUTH.items():
        assert res.best.parameters[k] == pytest.approx(v, rel=0.05)


@needs_pestpp
@pytest.mark.needs_pestpp
def test_pestpp_glm_with_panther_workers_and_boxcox_arima(tmp_path, twin):
    obj = Objective("boxcox_arima", 0.5, offset=0.01, arima=(1, 0, 0))
    setup = build_pest_setup(twin, SPECS, tmp_path / "pp", obj, PERIOD, noptmax=8)
    res = run_glm(setup, starts=1, workers=3, port=4121)
    assert res.best.phi < 1.0
    assert "phi1" in res.best.parameters


@needs_pestpp
@pytest.mark.needs_pestpp
def test_pestpp_ies_ensemble(tmp_path, twin):
    setup = build_pest_setup(twin, SPECS, tmp_path / "pp", "sse", PERIOD)
    res = run_ies(setup, realizations=16, iterations=2, workers=3, port=4122, seed=1)
    assert res.parameters["kg"]["p05"] <= TRUTH["kg"] * 3


@needs_pestpp
@pytest.mark.needs_pestpp
def test_cli_pestpp(tmp_path, twin):
    twin.save(tmp_path / "twin.json")
    out = tmp_path / "pp.json"
    rc = main(
        [
            "pestpp", str(tmp_path / "twin.json"), "--directory", str(tmp_path / "pp"),
            "--params", "ki,kg", "--starts", "2", "--noptmax", "6",
            "--calibration", "2001-10-15..2002-04-18", "-o", str(out),
            "--save-config", str(tmp_path / "best.json"),
        ]
    )  # fmt: skip
    assert rc == 0
    assert json.loads(out.read_text())["engine"] == "pestpp-glm"
    assert (tmp_path / "best.json").exists()


def test_cli_pestpp_setup_only(tmp_path, twin):
    twin.save(tmp_path / "twin.json")
    rc = main(
        [
            "pestpp", str(tmp_path / "twin.json"), "--mode", "setup",
            "--directory", str(tmp_path / "pp"), "--objective", "boxcox_arima",
            "--arima", "1,0,0", "--calibration", "2001-10-15..2002-04-18",
        ]
    )  # fmt: skip
    assert rc == 0
    assert (tmp_path / "pp" / "rffm.pst").exists()
