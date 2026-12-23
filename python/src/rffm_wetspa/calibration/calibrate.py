"""Calibrate a WetSpa model (semi- or fully distributed) and compare calibration methods."""

from __future__ import annotations

import math
import shutil
import tempfile
import threading
import time
from collections.abc import Callable, Sequence
from concurrent.futures import ThreadPoolExecutor
from dataclasses import dataclass, field
from datetime import datetime
from pathlib import Path
from typing import Protocol

from rffm_wetspa import metrics
from rffm_wetspa.calibration.analysis import Analysis, analyse
from rffm_wetspa.calibration.objectives import Objective, boxcox, boxcox_lambda, fit_ar
from rffm_wetspa.calibration.optimizers import (
    METHOD_NAMES,
    STOPPED,
    Evaluation,
    MapFn,
    minimize,
    serial_map,
)
from rffm_wetspa.calibration.parameters import ParameterSpec
from rffm_wetspa.config import WetSpaConfig
from rffm_wetspa.runner import IMPOSSIBLE_FLOW, ImpossibleFlow, WetSpaError, run

Period = tuple[datetime, datetime]

#: What makes one trial useless, but not the whole calibration: the model stopped, or its
#: flows cannot be scored. Extreme values can give flows whose squares are too large for a
#: number (OverflowError).
TRIAL_FAILURES = (WetSpaError, ValueError, ArithmeticError)


@dataclass(frozen=True)
class SearchRun:
    """One model run of the search, over the calibration period only."""

    objective_value: float  # infinite when the run failed
    am: float  # NaN when it cannot be computed
    parameters: dict[str, float]
    times: list[datetime] = field(default_factory=list)
    simulated: list[float] = field(default_factory=list)
    observed: list[float] = field(default_factory=list)


class SearchWatcher(Protocol):
    """Is told about the search while it goes on, one run at a time."""

    def searched(self, run: SearchRun, best: bool) -> None:
        """A run has ended. ``best``: it has the lowest objective value so far."""

    def new_objective(self) -> None:
        """From here on the objective values do not compare with the earlier ones."""

    def stopped(self, runs_left: int) -> None:
        """The search ended early on request. So many runs with the best values still follow."""


#: A simulator maps parameter values to (times, simulated, observed) discharge.
Simulator = Callable[[dict[str, float]], tuple[list[datetime], list[float], list[float]]]


class WetSpaSimulator:
    """Runs the WetSpa executable for parameter sets, each run in its own folder.

    `target` is ``"outlet"`` (``discharge.csv``) or the name of a gauge with observations
    (``gauges.csv``). The model variant (``config.model``: ``semi`` or ``distributed``)
    is whatever the configuration says. Maps are switched off during calibration.
    """

    def __init__(
        self,
        config: WetSpaConfig,
        target: str = "outlet",
        workdir: str | Path | None = None,
        executable: Path | None = None,
        keep_runs: bool = False,
        timeout: float | None = None,
        on_run: Callable[[], None] | None = None,
        on_trial: Callable[[dict[str, float], Exception | None], None] | None = None,
    ) -> None:
        if target == "outlet" and config.obs_discharge_file is None:
            raise ValueError("calibrating at the outlet needs obs_discharge_file")
        if target != "outlet" and not any(g.name == target and g.obs_file for g in config.gauges):
            raise ValueError(f"no gauge {target!r} with an obs_file in the configuration")
        self.config = config.model_copy(update={"maps": [], "quiet": True})
        self.target = target
        self.workdir = Path(workdir or tempfile.mkdtemp(prefix="wetspa-cal-"))
        self.workdir.mkdir(parents=True, exist_ok=True)
        self.executable, self.keep_runs, self.timeout = executable, keep_runs, timeout
        self.on_run = on_run  # called after every model run, also a failed one
        self.on_trial = on_trial  # called with the values and why the run failed, or None
        self._count = 0
        self._lock = threading.Lock()
        self.runs = 0

    def __call__(self, values: dict[str, float]) -> tuple[list[datetime], list[float], list[float]]:
        with self._lock:
            self._count += 1
            out = self.workdir / f"run{self._count:05d}"
        params = self.config.parameters.model_copy(update=values)
        cfg = self.config.model_copy(update={"parameters": params, "output_dir": out})
        problem: Exception | None = None
        try:
            res = run(cfg, executable=self.executable, timeout=self.timeout)
            if not res.possible:
                raise ImpossibleFlow(IMPOSSIBLE_FLOW)
            if self.target == "outlet":
                ts = res.discharge
                return ts.times, ts["q_m3s"], ts["q_obs_m3s"]
            g = res.gauges[self.target]
            return g.times, g["q_m3s"], g["q_obs_m3s"]
        except (WetSpaError, ValueError) as exc:
            problem = exc
            raise
        finally:
            with self._lock:
                self.runs += 1
            if not self.keep_runs:
                shutil.rmtree(out, ignore_errors=True)
            if self.on_trial:
                self.on_trial(values, problem)
            if self.on_run:
                self.on_run()


def _window(times: Sequence[datetime], period: Period | None, *series: Sequence) -> list[list]:
    if period is None:
        return [list(s) for s in series]
    start, end = period
    idx = [i for i, t in enumerate(times) if start <= t <= end]
    if len(idx) < 3:
        raise ValueError(f"fewer than three time steps in the period {start} - {end}")
    return [[s[i] for i in idx] for s in series]


def _scores(sim: list[float], obs: list[float]) -> dict:
    try:
        return metrics.summary(sim, obs)
    except (ValueError, ArithmeticError) as exc:
        return {"error": str(exc)}


@dataclass
class CalibrationResult:
    method: str
    objective: dict
    model: str | None
    parameters: dict[str, float]
    error_model: dict[str, float]
    objective_value: float
    runs: int
    seconds: float
    message: str
    search_runs: int  # of `runs`, those of the search itself
    calibration: dict
    validation: dict | None
    trace: list[tuple[int, float]] = field(default_factory=list)
    lambda_history: list[float] = field(default_factory=list)
    analysis: Analysis | None = None

    @property
    def stopped_early(self) -> bool:
        return self.message == STOPPED

    @property
    def method_name(self) -> str:
        return METHOD_NAMES.get(self.method, self.method)

    def to_dict(self) -> dict:
        d = {
            "method": self.method,
            "method_name": self.method_name,
            "objective": self.objective,
            "model": self.model,
            "parameters": self.parameters,
            "error_model": self.error_model,
            "objective_value": self.objective_value,
            "runs": self.runs,
            "seconds": round(self.seconds, 3),
            "message": self.message,
            "search_runs": self.search_runs,
            "stopped_early": self.stopped_early,
            "calibration": self.calibration,
            "validation": self.validation,
            "trace": [list(t) for t in self.trace],
        }
        if self.lambda_history:
            d["lambda_history"] = self.lambda_history
        if self.analysis is not None:
            d["analysis"] = self.analysis.to_dict()
        return d


def calibrate(
    simulator: Simulator,
    specs: Sequence[ParameterSpec],
    method: str = "dds",
    objective: Objective | str = "nse",
    budget: int = 500,
    calibration: Period | None = None,
    validation: Period | None = None,
    seed: int | None = None,
    workers: int = 1,
    analyse_result: bool = True,
    auto_lambda: bool = False,
    watcher: SearchWatcher | None = None,
    stop: Callable[[], bool] | None = None,
    **options: object,
) -> CalibrationResult:
    """Calibrate the parameters in `specs` against the observed discharge.

    `budget` is the number of model runs the optimiser may use (an extra run of the best
    set and, for least-squares objectives with ``analyse_result``, one run per parameter
    for the statistics come on top). With a Box-Cox objective and ``auto_lambda`` the
    transformation parameter is estimated as in the thesis: a first calibration with
    λ = 1 (plain least squares) on 40 % of the budget, the maximum-likelihood λ of its
    residuals, then a calibration with that λ from the first optimum.

    When `stop` returns true, the search ends after the runs that are going on, and the best
    values so far are the result, with their statistics. If that happens in the first
    calibration with λ = 1, λ is still estimated and its best set is run with it.
    """
    obj = Objective(objective) if isinstance(objective, str) else objective
    model = getattr(getattr(simulator, "config", None), "model", None)
    started = time.monotonic()
    runs_before = getattr(simulator, "runs", None)
    executor = ThreadPoolExecutor(workers) if workers > 1 else None
    map_fn: MapFn = (lambda fn, pts: list(executor.map(fn, pts))) if executor else serial_map  # type: ignore[union-attr]
    p_names = [s.name for s in specs]
    try:
        x0_model = [s.to_unit(s.start) for s in specs]
        lam_hist: list[float] = []
        if obj.kind.startswith("boxcox") and auto_lambda:
            first = Objective(obj.kind, 1.0, obj.offset, obj.arima, obj.extras_bounds)
            extras0 = _initial_extras(simulator, specs, first, calibration)
            r1 = _optimise(
                simulator,
                specs,
                first,
                method,
                _first_budget(budget),
                calibration,
                seed,
                map_fn,
                x0_model,
                extras0,
                options,
                watcher,
                stop,
            )
            best_vals = r1[0]
            times, sim, obs = simulator({k: best_vals[k] for k in p_names})
            s_c, o_c = _window(times, calibration, sim, obs)
            lam = boxcox_lambda(s_c, o_c, obj.offset)
            lam_hist = [1.0, lam]
            obj = Objective(obj.kind, lam, obj.offset, obj.arima, obj.extras_bounds)
            if watcher:
                watcher.new_objective()  # another λ
            x0_model = [s.to_unit(best_vals[s.name]) for s in specs]
            res = _optimise(
                simulator,
                specs,
                obj,
                method,
                budget - r1[2],
                calibration,
                seed,
                # After a stop only the best set is scored again, not a group at once.
                serial_map if r1[3] == STOPPED else map_fn,
                x0_model,
                _initial_extras(simulator, specs, obj, calibration, best_vals),
                options,
                watcher,
                stop,
            )
            trace = r1[4] + [(n + r1[2], f) for n, f in res[4]]
            message = STOPPED if r1[3] == STOPPED else res[3]
            res = (res[0], res[1], res[2] + r1[2], message, trace)
        else:
            extras0 = _initial_extras(simulator, specs, obj, calibration)
            res = _optimise(
                simulator,
                specs,
                obj,
                method,
                budget,
                calibration,
                seed,
                map_fn,
                x0_model,
                extras0,
                options,
                watcher,
                stop,
            )
        best, f_best, nfev, message, trace = res
        values = {k: best[k] for k in p_names}
        extras = {k: best[k] for k in obj.extra_names}
        with_statistics = analyse_result and obj.least_squares
        if watcher and message == STOPPED:
            watcher.stopped(1 + (len(specs) + len(extras) if with_statistics else 0))
        times, sim, obs = simulator(values)
        s_c, o_c = _window(times, calibration, sim, obs)
        cal_scores = _scores(s_c, o_c)
        val_scores = None
        if validation is not None:
            s_v, o_v = _window(times, validation, sim, obs)
            val_scores = _scores(s_v, o_v)
        if obj.kind.startswith("boxcox"):
            cal_scores["boxcox_durbin_watson"] = _dw(
                [
                    boxcox(b, obj.lam, obj.offset) - boxcox(a, obj.lam, obj.offset)
                    for a, b in zip(s_c, o_c, strict=True)
                    if b >= 0
                ]
            )
        analysis = None
        if with_statistics:
            all_specs = list(specs) + _extra_specs(obj)
            names = [s.name for s in all_specs]

            def residual_fn(x: list[float]) -> list[float] | None:
                v = dict(zip(names, x, strict=True))
                try:
                    t, s, o = simulator({k: v[k] for k in p_names})
                    sc, oc = _window(t, calibration, s, o)
                    return obj.residuals(sc, oc, [v[k] for k in obj.extra_names])
                except TRIAL_FAILURES:
                    return None

            r_best = obj.residuals(s_c, o_c, list(extras.values()))
            analysis = analyse(all_specs, [best[k] for k in names], residual_fn, r_best, map_fn)
    finally:
        if executor:
            executor.shutdown()
    runs = (simulator.runs - runs_before) if runs_before is not None else nfev  # type: ignore[attr-defined]
    return CalibrationResult(
        method=method,
        objective=obj.describe(),
        model=model,
        parameters=values,
        error_model=extras,
        objective_value=f_best,
        runs=runs,
        seconds=time.monotonic() - started,
        message=message,
        search_runs=nfev,
        calibration=cal_scores,
        validation=val_scores,
        trace=trace,
        lambda_history=lam_hist,
        analysis=analysis,
    )


def _first_budget(budget: int) -> int:
    """The share of the calibration with λ = 1, when λ is estimated."""
    return max(2, int(budget * 0.4))


def planned_runs(
    specs: Sequence[ParameterSpec], objective: Objective, budget: int, auto_lambda: bool = False
) -> int:
    """Model runs of :func:`calibrate`, when the optimiser uses its whole budget."""
    runs = budget + 1  # the best set again
    stages = 1
    if objective.kind.startswith("boxcox") and auto_lambda:
        runs += 1  # the residuals that give lambda
        stages = 2
    if objective.extra_names:
        runs += stages  # the starting ARIMA coefficients
    if objective.least_squares:
        runs += len(specs) + len(objective.extra_names)  # the statistics
    return runs


def check_budget(
    method: str,
    objective: Objective,
    budget: int,
    n_parameters: int,
    auto_lambda: bool = False,
) -> None:
    """Refuse a combination that cannot work, before any model run."""
    needed = 2
    if method == "gml":
        if not objective.least_squares:
            raise ValueError(
                f"gml needs a sum of squares (sse, nse, boxcox or boxcox_arima), "
                f"not {objective.kind}"
            )
        # One run at the start, one per parameter, and three to try a step.
        needed = n_parameters + len(objective.extra_names) + 4
    least = needed
    if objective.kind.startswith("boxcox") and auto_lambda:  # two calibrations
        while min(_first_budget(least), least - _first_budget(least)) < needed:
            least += 1
    if budget < least:
        raise ValueError(
            f"{method} with {objective.kind} needs a budget of at least {least} model runs"
        )


def _am(sim: list[float], obs: list[float]) -> float:
    try:
        return metrics.aggregated_measure(sim, obs)
    except (ValueError, ArithmeticError):
        return math.nan


def _dw(r: list[float]) -> float:
    try:
        return metrics.durbin_watson(r)
    except (ValueError, ArithmeticError):
        return math.nan


def _extra_specs(obj: Objective) -> list[ParameterSpec]:
    lo, hi = obj.extras_bounds
    return [ParameterSpec(name, lo, hi) for name in obj.extra_names]


def _initial_extras(
    simulator: Simulator,
    specs: Sequence[ParameterSpec],
    obj: Objective,
    calibration: Period | None,
    values: dict[str, float] | None = None,
) -> list[float]:
    """Starting ARIMA coefficients: least-squares AR fit to the residuals of the starting
    parameter set (MA coefficients start at zero)."""
    if not obj.extra_names:
        return []
    p, d, q = obj.arima
    start = values or {s.name: s.start for s in specs}
    try:
        times, sim, obs = simulator({s.name: start[s.name] for s in specs})
        s_c, o_c = _window(times, calibration, sim, obs)
        eta = [
            boxcox(b, obj.lam, obj.offset) - boxcox(a, obj.lam, obj.offset) if b >= 0 else None
            for a, b in zip(s_c, o_c, strict=True)
        ]
        phi = fit_ar(eta, p, d) if p else []
    except TRIAL_FAILURES:
        phi = [0.0] * p
    lo, hi = obj.extras_bounds
    return [min(max(v, lo), hi) for v in phi] + [0.0] * q


def _optimise(
    simulator: Simulator,
    specs: Sequence[ParameterSpec],
    obj: Objective,
    method: str,
    budget: int,
    calibration: Period | None,
    seed: int | None,
    map_fn: MapFn,
    x0_model: list[float],
    extras0: list[float],
    options: dict,
    watcher: SearchWatcher | None = None,
    stop: Callable[[], bool] | None = None,
) -> tuple[dict[str, float], float, int, str, list[tuple[int, float]]]:
    all_specs = list(specs) + _extra_specs(obj)
    n_model = len(specs)
    f_best = math.inf
    lock = threading.Lock()

    def tell(run: SearchRun) -> None:
        nonlocal f_best
        if watcher:
            with lock:
                best = run.objective_value < f_best
                if best:
                    f_best = run.objective_value
                watcher.searched(run, best)

    def evaluate(u: list[float]) -> Evaluation:
        vals = [s.from_unit(v) for s, v in zip(all_specs, u, strict=True)]
        values = {s.name: v for s, v in zip(specs, vals[:n_model], strict=True)}
        try:
            times, sim, obs = simulator(values)
            t_c, s_c, o_c = _window(times, calibration, times, sim, obs)
            extras = vals[n_model:]
            f = obj.value(s_c, o_c, extras)
            r = None
            if obj.least_squares and math.isfinite(f):
                r = obj.residuals(s_c, o_c, extras)
        except TRIAL_FAILURES:
            tell(SearchRun(math.inf, math.nan, values))
            return Evaluation(math.inf)
        tell(SearchRun(f, _am(s_c, o_c), values, t_c, s_c, o_c))
        return Evaluation(f, r)

    x0 = x0_model + [s.to_unit(v) for s, v in zip(_extra_specs(obj), extras0, strict=True)]
    res = minimize(evaluate, len(all_specs), method, budget, x0, seed, map_fn, stop, **options)
    best = {s.name: s.from_unit(v) for s, v in zip(all_specs, res.x, strict=True)}
    return best, res.f, res.nfev, res.message, res.trace


def compare(
    simulator: Simulator,
    specs: Sequence[ParameterSpec],
    methods: Sequence[str] = ("gml", "dds", "sce", "de", "lhs"),
    objective: Objective | str = "nse",
    budget: int = 500,
    **kwargs: object,
) -> list[CalibrationResult]:
    """Calibrate with each method at the same budget, objective and periods."""
    return [
        calibrate(simulator, specs, m, objective, budget, **kwargs)  # type: ignore[arg-type]
        for m in methods
    ]


def comparison_table(results: Sequence[CalibrationResult]) -> list[dict]:
    """One row per method: cost, objective, and fit in the calibration/validation periods."""
    rows = []
    for r in results:
        row = {
            "method": r.method,
            "runs": r.runs,
            "seconds": round(r.seconds, 2),
            "objective": r.objective_value,
        }
        for period, scores in (("cal", r.calibration), ("val", r.validation)):
            for key in ("nse", "kge", "am", "pbias"):
                if scores and key in scores:
                    row[f"{period}_{key}"] = scores[key]
        rows.append(row)
    return rows


def calibrated_config(config: WetSpaConfig, result: CalibrationResult) -> WetSpaConfig:
    """`config` with the calibrated parameter values."""
    return config.model_copy(
        update={"parameters": config.parameters.model_copy(update=result.parameters)}
    )
