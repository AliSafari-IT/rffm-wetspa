"""Calibration with PEST++ (pestpp-glm, pestpp-ies) through pyEMU.

The PEST++ route keeps the method of the thesis, Gauss-Marquardt-Levenberg least squares
with several starting points, but runs it with the maintained, cross-platform PEST++
suite instead of classic PEST and its PD_MS2 driver:

* :func:`build_pest_setup` writes a PEST++ problem for a configuration: a template and an
  instruction file, a forward-run script that runs WetSpa with :mod:`rffm_wetspa`, and a
  control file made with pyEMU, with bounds and log transforms from the
  :class:`ParameterSpec` list. Residuals can be plain, log or Box-Cox transformed flows,
  or the ARIMA disturbances of Box-Cox residuals (the ARIMA coefficients are then PEST
  parameters, calibrated with the model parameters, as in the thesis).
* :func:`run_glm` runs ``pestpp-glm`` from several starting points drawn by space-filling
  quasi-Monte Carlo sampling (Latin hypercube or Sobol, :mod:`scipy.stats.qmc`) and keeps
  the run with the lowest objective. With ``workers > 1`` each run is distributed by
  PEST++'s PANTHER run manager to local workers (TCP/IP); the same control file works with
  workers on other machines.
* :func:`run_ies` runs the iterative ensemble smoother ``pestpp-ies`` for many parameters
  (fully distributed set-ups) or when the posterior parameter uncertainty is wanted.

Needs ``pip install rffm-wetspa[pestpp]`` and the PEST++ executables on PATH (for example
``get-pestpp :python``, installed with pyEMU).
"""

from __future__ import annotations

import json
import math
import os
import shlex
import shutil
import subprocess
import sys
from collections.abc import Sequence
from dataclasses import dataclass, field
from datetime import datetime
from pathlib import Path

from rffm_wetspa.calibration.objectives import Objective, arima_disturbances, boxcox
from rffm_wetspa.calibration.parameters import ParameterSpec
from rffm_wetspa.config import WetSpaConfig
from rffm_wetspa.runner import WetSpaError

PESTPP_OBJECTIVES = ("sse", "log", "boxcox", "boxcox_arima")
FAILED = 1.0e10  # simulated value written when a model run fails
CASE = "rffm"


def _require():
    try:
        import pyemu  # noqa: F401
        import scipy.stats.qmc  # noqa: F401
    except ImportError as exc:  # pragma: no cover - depends on the environment
        raise ImportError(
            "the PEST++ route needs pyemu and scipy: pip install 'rffm-wetspa[pestpp]'"
        ) from exc


def find_pestpp(name: str = "pestpp-glm") -> str:
    exe = shutil.which(name)
    if exe is None:
        raise WetSpaError(f"{name} not found on PATH (install PEST++, e.g. `get-pestpp :python`)")
    return exe


# ------------------------------------------------------------------------ residual vector


@dataclass
class _Settings:
    config: str
    target: str
    objective: str
    lam: float
    offset: float
    arima: tuple[int, int, int]
    start: str | None
    end: str | None
    model_parameters: list[str]
    extra_parameters: list[str]
    n_obs: int = 0

    def to_json(self) -> str:
        return json.dumps(self.__dict__, indent=2)

    @classmethod
    def load(cls, path: Path) -> _Settings:
        d = json.loads(path.read_text())
        d["arima"] = tuple(d["arima"])
        return cls(**d)


def _transform(settings: _Settings, q: float) -> float:
    if settings.objective == "log":
        return math.log(max(q, 0.0) + 1e-6)
    if settings.objective in ("boxcox", "boxcox_arima"):
        return boxcox(q, settings.lam, settings.offset)
    return q


def _outputs(
    settings: _Settings,
    times: Sequence[datetime],
    sim: Sequence[float],
    obs: Sequence[float],
    extras: Sequence[float],
) -> tuple[list[float], list[float]]:
    """(simulated outputs, observed targets) as PEST++ sees them, for one model run.

    The time steps that count depend on the observations only, so the number of outputs is
    the same for every parameter set."""
    start = datetime.fromisoformat(settings.start) if settings.start else None
    end = datetime.fromisoformat(settings.end) if settings.end else None
    idx = [
        i
        for i, t in enumerate(times)
        if (start is None or t >= start) and (end is None or t <= end)
    ]
    valid = [obs[i] is not None and not math.isnan(obs[i]) and obs[i] >= 0 for i in idx]
    s_vals = [sim[i] if math.isfinite(sim[i]) else FAILED for i in idx]
    if settings.objective != "boxcox_arima":
        out = [_transform(settings, s) for s, v in zip(s_vals, valid, strict=True) if v]
        tgt = [_transform(settings, obs[i]) for i, v in zip(idx, valid, strict=True) if v]
        return out, tgt
    eta = [
        _transform(settings, obs[i]) - _transform(settings, s) if v else None
        for i, s, v in zip(idx, s_vals, valid, strict=True)
    ]
    p, d, q = settings.arima
    eps = arima_disturbances(eta, p, d, q, list(extras[:p]), list(extras[p : p + q]))
    return eps, [0.0] * len(eps)


def forward_run(directory: str | Path = ".") -> None:
    """The model run PEST++ calls: params.txt in, sim.txt out (one value per line).

    Any failure is logged to forward_run.log (with its traceback) and reported to PEST++
    as a failed run: sim.txt then holds a large value for every output."""
    import traceback

    from rffm_wetspa.calibration.calibrate import WetSpaSimulator

    here = Path(directory).resolve()
    settings = _Settings.load(here / "settings.json")
    try:
        values: dict[str, float] = {}
        for line in (here / "params.txt").read_text().splitlines():
            if line.strip():
                name, val = line.split()
                values[name] = float(val)
        cfg = WetSpaConfig.load(settings.config)
        sim = WetSpaSimulator(cfg, settings.target, workdir=here / "runs")
        times, q, obs = sim({k: values[k] for k in settings.model_parameters})
        out, _ = _outputs(settings, times, q, obs, [values[k] for k in settings.extra_parameters])
        if len(out) != settings.n_obs:
            raise WetSpaError(f"expected {settings.n_obs} outputs, got {len(out)}")
    except Exception as exc:  # noqa: BLE001 - every failure becomes a failed PEST++ run
        print(f"rffm forward run failed: {exc}", file=sys.stderr)
        with open(here / "forward_run.log", "a") as fh:
            fh.write(f"{type(exc).__name__}: {exc}\n{traceback.format_exc()}\n")
        out = [FAILED] * settings.n_obs
    (here / "sim.txt").write_text("".join(f"{v:.10e}\n" for v in out))


_FORWARD_SCRIPT = """\
# Written by rffm_wetspa.calibration.pestpp: the model command PEST++ runs.
from rffm_wetspa.calibration.pestpp import forward_run

forward_run()
"""


# --------------------------------------------------------------------------- set-up


@dataclass
class PestSetup:
    directory: Path
    pst: Path
    specs: list[ParameterSpec]
    n_obs: int


def build_pest_setup(
    config: WetSpaConfig,
    specs: Sequence[ParameterSpec],
    directory: str | Path,
    objective: Objective | str = "sse",
    calibration: tuple[datetime, datetime] | None = None,
    target: str = "outlet",
    noptmax: int = 20,
    pestpp_options: dict[str, object] | None = None,
) -> PestSetup:
    """Write a PEST++ problem for `config` into `directory` (created; must be empty).

    `objective` is ``sse`` (plain discharge), ``log``, ``boxcox`` or ``boxcox_arima``
    (with :class:`Objective` for the Box-Cox λ, offset and the ARIMA orders). Steps before
    the calibration period are a warm-up. The control file is ``rffm.pst``.
    """
    _require()
    import pyemu

    if isinstance(objective, str):
        kind = {"nse": "sse"}.get(objective, objective)
        obj = Objective(kind) if kind != "log" else Objective("sse")
    else:
        obj, kind = objective, {"nse": "sse"}.get(objective.kind, objective.kind)
    if kind not in PESTPP_OBJECTIVES:
        raise ValueError(f"PEST++ needs a least-squares objective: one of {PESTPP_OBJECTIVES}")
    lam, offset, arima = obj.lam, obj.offset, obj.arima
    lo_x, hi_x = obj.extras_bounds
    extras = obj.extra_names if kind == "boxcox_arima" else []

    d = Path(directory).resolve()
    d.mkdir(parents=True, exist_ok=True)
    if any(d.iterdir()):
        raise ValueError(f"{d} is not empty")
    model_cfg = config.resolved(Path.cwd()).model_copy(update={"maps": [], "quiet": True})
    model_cfg.save(d / "model.json")
    settings = _Settings(
        config=str(d / "model.json"),
        target=target,
        objective=kind,
        lam=lam,
        offset=offset,
        arima=tuple(arima),  # type: ignore[arg-type]
        start=calibration[0].isoformat() if calibration else None,
        end=calibration[1].isoformat() if calibration else None,
        model_parameters=[s.name for s in specs],
        extra_parameters=extras,
    )
    all_specs = list(specs) + [ParameterSpec(n, lo_x, hi_x, initial=0.0) for n in extras]
    (d / "params.tpl").write_text(
        "ptf ~\n" + "".join(f"{s.name} ~{s.name:^14}~\n" for s in all_specs)
    )
    (d / "params.txt").write_text("".join(f"{s.name} {s.start:.10e}\n" for s in all_specs))
    (d / "forward_run.py").write_text(_FORWARD_SCRIPT)
    if os.name != "nt":
        # a small shell wrapper: PEST++ then runs one plain executable, and the
        # interpreter's output lands in forward_run.out for diagnosis
        wrapper = d / "run_model.sh"
        wrapper.write_text(
            "#!/bin/sh\n"
            'echo "$(date -u +%FT%TZ) $PWD" >> model_calls.log\n'
            f"exec {shlex.quote(sys.executable)} forward_run.py >> forward_run.out 2>&1\n"
        )
        wrapper.chmod(0o755)

    # one base run fixes the observations and their number
    from rffm_wetspa.calibration.calibrate import WetSpaSimulator

    base = WetSpaSimulator(model_cfg, target, workdir=d / "runs")
    times, q, obs = base({s.name: s.start for s in specs})
    out, tgt = _outputs(settings, times, q, obs, [0.0] * len(extras))
    if len(out) < len(all_specs) + 1:
        raise ValueError("fewer observations than parameters in the calibration period")
    settings.n_obs = len(out)
    (d / "settings.json").write_text(settings.to_json())
    names = [f"r{i:06d}" for i in range(len(out))]
    (d / "sim.ins").write_text("pif ~\n" + "".join(f"l1 !{n}!\n" for n in names))
    (d / "sim.txt").write_text("".join(f"{v:.10e}\n" for v in out))

    pst = pyemu.Pst.from_io_files(
        [str(d / "params.tpl")],
        [str(d / "params.txt")],
        [str(d / "sim.ins")],
        [str(d / "sim.txt")],
        pst_path=".",
    )
    par = pst.parameter_data
    for s in all_specs:
        par.loc[s.name, "parlbnd"] = s.lower
        par.loc[s.name, "parubnd"] = s.upper
        par.loc[s.name, "parval1"] = s.start
        par.loc[s.name, "partrans"] = "log" if s.log else "none"
        par.loc[s.name, "pargp"] = "arima" if s.name in extras else "model"
        par.loc[s.name, "parchglim"] = "relative"
    od = pst.observation_data
    od.loc[names, "obsval"] = tgt
    od.loc[names, "weight"] = 1.0
    od.loc[names, "obgnme"] = "flow" if kind != "boxcox_arima" else "arima"
    if os.name != "nt":
        pst.model_command = ["./run_model.sh"]
    else:
        # PEST++ splits the command on spaces itself (no shell quoting)
        if " " in sys.executable:
            raise WetSpaError(
                f"the Python path {sys.executable!r} contains spaces; PEST++ cannot run it"
            )
        pst.model_command = [f"{sys.executable} forward_run.py"]
    pst.control_data.noptmax = noptmax
    # 1 % forward-difference increments (as the built-in GML and PEST's derinc 0.01)
    pst.parameter_groups.loc[:, "derinc"] = 0.01
    pst.parameter_groups.loc[:, "inctyp"] = "relative"
    for k, v in (pestpp_options or {}).items():
        pst.pestpp_options[k] = v
    pst_path = d / f"{CASE}.pst"
    pst.write(str(pst_path), version=2)
    return PestSetup(d, pst_path, all_specs, len(out))


# ------------------------------------------------------------------------------ runs


@dataclass
class GlmRun:
    start: int
    initial: dict[str, float]
    parameters: dict[str, float]
    phi: float
    directory: Path


@dataclass
class GlmResult:
    best: GlmRun
    runs: list[GlmRun] = field(default_factory=list)
    sampler: str = "sobol"

    def to_dict(self) -> dict:
        return {
            "engine": "pestpp-glm",
            "sampler": self.sampler,
            "best_start": self.best.start,
            "phi": self.best.phi,
            "parameters": self.best.parameters,
            "starts": [
                {"start": r.start, "initial": r.initial, "parameters": r.parameters, "phi": r.phi}
                for r in self.runs
            ],
        }


def starting_points(
    specs: Sequence[ParameterSpec], n: int, sampler: str = "sobol", seed: int | None = None
) -> list[dict[str, float]]:
    """`n` starting points: the specs' initial values, then a scrambled Sobol or Latin
    hypercube sample of the (log-scaled where set) parameter box."""
    _require()
    from scipy.stats import qmc

    pts = [{s.name: s.start for s in specs}]
    if n <= 1:
        return pts
    dim = len(specs)
    if sampler == "sobol":
        gen = qmc.Sobol(dim, scramble=True, seed=seed)
    elif sampler == "lhs":
        gen = qmc.LatinHypercube(dim, seed=seed)
    else:
        raise ValueError("sampler must be 'sobol' or 'lhs'")
    m = max(1, math.ceil(math.log2(n - 1)))
    sample = gen.random_base2(m) if sampler == "sobol" else gen.random(n - 1)
    for u in sample[: n - 1]:
        pts.append({s.name: s.from_unit(float(v)) for s, v in zip(specs, u, strict=True)})
    return pts


def _run_pestpp(
    exe: str, setup: PestSetup, pst_name: str, workers: int, master: Path, port: int
) -> Path:
    """Run `exe` on `pst_name`; with workers > 1 through PANTHER. Returns the run folder."""
    import pyemu

    if workers <= 1:
        master.mkdir(parents=True, exist_ok=True)
        for f in setup.directory.iterdir():
            if f.is_file():
                shutil.copy2(f, master / f.name)
        proc = subprocess.run(
            [exe, pst_name], cwd=master, stdout=subprocess.PIPE, stderr=subprocess.STDOUT, text=True
        )
        if proc.returncode != 0:
            tail = " | ".join(proc.stdout.strip().splitlines()[-8:])
            log = master / "forward_run.log"
            if log.exists():
                tail += " | forward run: " + " | ".join(log.read_text().splitlines()[-3:])
            raise WetSpaError(f"{Path(exe).name} {pst_name} failed: {tail}")
        return master
    pyemu.os_utils.start_workers(
        str(setup.directory),
        exe,
        pst_name,
        num_workers=workers,
        worker_root=str(master.parent),
        master_dir=str(master),
        port=port,
        silent_master=True,
    )
    return master


def _phi(run_dir: Path, case: str) -> float:
    import pandas as pd

    iobj = run_dir / f"{case}.iobj"
    if iobj.exists():
        df = pd.read_csv(iobj)
        col = "total_phi" if "total_phi" in df.columns else df.columns[2]
        return float(df[col].min())
    return math.inf


def run_glm(
    setup: PestSetup,
    starts: int = 4,
    sampler: str = "sobol",
    seed: int | None = None,
    workers: int = 1,
    port: int = 4004,
    exe: str | None = None,
) -> GlmResult:
    """Multi-start pestpp-glm: one GLM trajectory from each starting point; the lowest
    objective function wins."""
    _require()
    import pyemu

    exe = exe or find_pestpp("pestpp-glm")
    base = pyemu.Pst(str(setup.pst))
    runs = []
    for i, start in enumerate(starting_points(setup.specs, starts, sampler, seed)):
        pst = base.get()
        for name, v in start.items():
            pst.parameter_data.loc[name, "parval1"] = v
        case = f"start{i:02d}"
        pst.write(str(setup.directory / f"{case}.pst"), version=2)
        run_dir = _run_pestpp(
            exe,
            setup,
            f"{case}.pst",
            workers,
            setup.directory.parent / f"{setup.directory.name}_{case}",
            port,
        )
        par_file = run_dir / f"{case}.par"
        params = (
            pyemu.pst_utils.read_parfile(str(par_file))["parval1"].astype(float).to_dict()
            if par_file.exists()
            else {}
        )
        runs.append(GlmRun(i, start, params, _phi(run_dir, case) if params else math.inf, run_dir))
    best = min(runs, key=lambda r: r.phi)
    if not math.isfinite(best.phi):
        raise WetSpaError("no pestpp-glm run finished (see the .rec files)")
    return GlmResult(best, runs, sampler)


@dataclass
class IesResult:
    parameters: dict[str, dict[str, float]]
    phi: dict[str, float]
    directory: Path

    def to_dict(self) -> dict:
        return {"engine": "pestpp-ies", "parameters": self.parameters, "phi": self.phi}


def run_ies(
    setup: PestSetup,
    realizations: int = 50,
    iterations: int = 3,
    workers: int = 1,
    port: int = 4005,
    seed: int | None = None,
    exe: str | None = None,
) -> IesResult:
    """pestpp-ies: an ensemble of parameter sets conditioned on the observations. Reports
    the mean, standard deviation and 5/50/95 % quantiles of each parameter in the final
    (posterior) ensemble and the objective function of its realisations."""
    _require()
    import pandas as pd
    import pyemu

    exe = exe or find_pestpp("pestpp-ies")
    pst = pyemu.Pst(str(setup.pst))
    pst.control_data.noptmax = iterations
    pst.pestpp_options["ies_num_reals"] = realizations
    if seed is not None:
        pst.pestpp_options["random_seed"] = seed
    case = "ies"
    pst.write(str(setup.directory / f"{case}.pst"), version=2)
    run_dir = _run_pestpp(
        exe,
        setup,
        f"{case}.pst",
        workers,
        setup.directory.parent / f"{setup.directory.name}_{case}",
        port,
    )
    files = sorted(
        run_dir.glob(f"{case}.*.par.csv"),
        key=lambda p: int(p.name.split(".")[1]) if p.name.split(".")[1].isdigit() else -1,
    )
    if not files:
        raise WetSpaError("pestpp-ies wrote no parameter ensemble (see ies.rec)")
    ens = pd.read_csv(files[-1], index_col=0)
    ens.columns = [c.lower() for c in ens.columns]
    stats = {
        c: {
            "mean": float(ens[c].mean()),
            "std": float(ens[c].std()),
            "p05": float(ens[c].quantile(0.05)),
            "p50": float(ens[c].quantile(0.5)),
            "p95": float(ens[c].quantile(0.95)),
        }
        for c in ens.columns
    }
    phi: dict[str, float] = {}
    phi_file = run_dir / f"{case}.phi.actual.csv"
    if phi_file.exists():
        df = pd.read_csv(phi_file)
        last = df.iloc[-1]
        phi = {k: float(last[k]) for k in ("mean", "standard_deviation", "min", "max") if k in df}
    return IesResult(stats, phi, run_dir)
