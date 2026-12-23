"""Optimisers for automatic calibration.

All of them minimise an objective over the unit hypercube [0, 1]^n (each parameter
scaled within its bounds, see :class:`ParameterSpec`) within a budget of model runs, so
that methods can be compared at equal cost.

=================  ==========================================================  =======
method             algorithm                                                   search
=================  ==========================================================  =======
``gml``            Gauss-Marquardt-Levenberg, the method of PEST (Doherty),     local
                   with optional random multi-start like PEST's PD_MS2 driver
``dds``            Dynamically Dimensioned Search (Tolson & Shoemaker, 2007)    global
``sce``            Shuffled Complex Evolution, SCE-UA (Duan et al., 1992)       global
``de``             Differential evolution, rand/1/bin (Storn & Price, 1997)     global
``lhs``            Latin hypercube sampling: best of a space-filling sample     global
=================  ==========================================================  =======

Model runs are independent processes, so every method hands batches of points (initial
populations, DE generations, Jacobian columns, LHS samples) to a `map` function that can
run them in parallel.
"""

from __future__ import annotations

import math
import random
from collections.abc import Callable, Sequence
from dataclasses import dataclass, field
from typing import Any

from rffm_wetspa.calibration.linalg import jtj, jtr, solve
from rffm_wetspa.runner import WetSpaError

Point = list[float]


@dataclass
class Evaluation:
    """Objective value at a point, and its residual vector for least-squares objectives."""

    f: float
    residuals: list[float] | None = None


EvalFn = Callable[[Point], Evaluation]
MapFn = Callable[[Callable[[Point], Any], list[Point]], list[Any]]


def serial_map(fn: Callable[[Point], Any], points: list[Point]) -> list[Any]:
    return [fn(p) for p in points]


class BudgetExhausted(Exception):
    pass


class SearchStopped(Exception):
    """Somebody asked to end the search and to keep the best point so far."""


#: Message of a search that ended because of `stop` in :func:`minimize`.
STOPPED = "stopped early"


@dataclass
class OptimizationResult:
    x: Point
    f: float
    nfev: int
    trace: list[tuple[int, float]] = field(default_factory=list)
    message: str = ""


class _Tracker:
    """Counts model runs, enforces the budget and keeps the best point and its trace.

    `stop` is asked before every run. Runs that are going on then still end and count.
    """

    def __init__(
        self, fn: EvalFn, budget: int, map_fn: MapFn, stop: Callable[[], bool] | None = None
    ) -> None:
        self.fn, self.budget, self.map, self.stop = fn, budget, map_fn, stop
        self._succeeded = False
        self.nfev = 0
        self.best_x: Point | None = None
        self.best = Evaluation(math.inf)
        self.trace: list[tuple[int, float]] = []

    @property
    def remaining(self) -> int:
        return self.budget - self.nfev

    def many(self, points: list[Point]) -> list[Evaluation]:
        if self.remaining <= 0:
            raise BudgetExhausted
        points = [_clip(p) for p in points[: self.remaining]]
        results: list[Evaluation] = []
        for p, e in zip(points, self.map(self._evaluate, points), strict=True):
            if e is None:
                continue
            results.append(e)
            self.nfev += 1
            f = e.f if math.isfinite(e.f) else math.inf
            if f < self.best.f:
                self.best, self.best_x = e, list(p)
                self.trace.append((self.nfev, f))
        if len(results) < len(points):
            raise SearchStopped
        return results

    def _evaluate(self, point: Point) -> Evaluation | None:
        # Without a successful run there is nothing to keep yet.
        if self.stop and self._succeeded and self.stop():
            return None
        result = self.fn(point)
        if math.isfinite(result.f):
            self._succeeded = True
        return result

    def one(self, point: Point) -> Evaluation:
        return self.many([point])[0]


def _clip(p: Sequence[float]) -> Point:
    return [min(max(v, 0.0), 1.0) for v in p]


def _reflect(v: float) -> float:
    """Reflect into [0, 1] (DDS)."""
    if v < 0:
        v = -v
        if v > 1:
            v = 0.0
    elif v > 1:
        v = 2 - v
        if v < 0:
            v = 1.0
    return v


# --------------------------------------------------------------------------------- DDS


def dds(tr: _Tracker, n: int, rng: random.Random, x0: Point, r: float = 0.2) -> str:
    """Dynamically Dimensioned Search: perturb a shrinking random subset of parameters.

    Starts from the best of x0 and a few random points; the probability of perturbing
    each dimension decays as 1 - ln(i)/ln(budget), from global to local search.
    """
    m = tr.remaining
    n_init = max(1, min(5, m // 50))
    tr.many([x0] + [[rng.random() for _ in range(n)] for _ in range(n_init - 1)])
    i = tr.nfev
    while tr.remaining > 0:
        best = tr.best_x or x0
        p = 1.0 - math.log(max(i, 1)) / math.log(max(m, 2))
        dims = [j for j in range(n) if rng.random() < p] or [rng.randrange(n)]
        cand = list(best)
        for j in dims:
            cand[j] = _reflect(best[j] + r * rng.gauss(0.0, 1.0))
        tr.one(cand)
        i += 1
    return "budget used"


# ------------------------------------------------------------------------------ SCE-UA


def sce_ua(
    tr: _Tracker,
    n: int,
    rng: random.Random,
    x0: Point,
    complexes: int | None = None,
    tol: float = 1e-4,
) -> str:
    """Shuffled Complex Evolution (SCE-UA) with the recommended settings of Duan et al.
    (1994): 2n+1 points per complex, simplexes of n+1 points, competitive evolution
    by reflection and contraction, and shuffling of the complexes after each round."""
    ngs = complexes or max(2, min(5, n))
    npg, nps = 2 * n + 1, n + 1
    pts = [x0] + [[rng.random() for _ in range(n)] for _ in range(ngs * npg - 1)]
    pop = list(zip([e.f for e in tr.many(pts)], pts, strict=False))
    weights = [2.0 * (npg - i) / (npg * (npg + 1)) for i in range(npg)]
    while tr.remaining > 0:
        pop.sort(key=lambda t: t[0])
        spread = max(max(p[1][j] for p in pop) - min(p[1][j] for p in pop) for j in range(n))
        if spread < tol:
            return "population converged"
        cplx = [[pop[k + ngs * i] for i in range(npg)] for k in range(ngs)]
        for c in cplx:
            for _ in range(npg):
                idx = sorted(_weighted_sample(rng, weights, nps))
                simplex = [c[i] for i in idx]
                f_w, w = simplex[-1]
                cen = [sum(s[1][j] for s in simplex[:-1]) / (nps - 1) for j in range(n)]
                new = [2 * cen[j] - w[j] for j in range(n)]
                if any(v < 0 or v > 1 for v in new):
                    new = [rng.random() for _ in range(n)]
                f_new = tr.one(new).f
                if f_new > f_w:
                    new = [(cen[j] + w[j]) / 2 for j in range(n)]
                    f_new = tr.one(new).f
                    if f_new > f_w:
                        new = [rng.random() for _ in range(n)]
                        f_new = tr.one(new).f
                c[idx[-1]] = (f_new, new)
                c.sort(key=lambda t: t[0])
        pop = [p for c in cplx for p in c]
    return "budget used"


def _weighted_sample(rng: random.Random, weights: list[float], k: int) -> list[int]:
    chosen: set[int] = set()
    while len(chosen) < k:
        chosen.add(rng.choices(range(len(weights)), weights)[0])
    return list(chosen)


# ------------------------------------------------------------------ differential evolution


def differential_evolution(
    tr: _Tracker,
    n: int,
    rng: random.Random,
    x0: Point,
    population: int | None = None,
    mutation: float = 0.7,
    crossover: float = 0.9,
) -> str:
    """Differential evolution, rand/1/bin. Each generation is evaluated as one batch."""
    npop = population or max(8, min(40, 5 * n))
    pts = [x0] + [[rng.random() for _ in range(n)] for _ in range(npop - 1)]
    fit = [e.f for e in tr.many(pts)]
    while tr.remaining > 0:
        trials = []
        for i in range(len(pts)):
            a, b, c = rng.sample([k for k in range(len(pts)) if k != i], 3)
            jr = rng.randrange(n)
            t = list(pts[i])
            for j in range(n):
                if rng.random() < crossover or j == jr:
                    v = pts[a][j] + mutation * (pts[b][j] - pts[c][j])
                    if v < 0:
                        v = pts[i][j] / 2
                    elif v > 1:
                        v = (pts[i][j] + 1) / 2
                    t[j] = v
            trials.append(t)
        res = tr.many(trials)
        for i, e in enumerate(res):
            if e.f <= fit[i]:
                pts[i], fit[i] = trials[i], e.f
    return "budget used"


# -------------------------------------------------------------------------------- LHS


def latin_hypercube(tr: _Tracker, n: int, rng: random.Random, x0: Point) -> str:
    """Best of a Latin hypercube sample that uses the whole budget (plus x0).

    A baseline for the other methods, and the sample for a GLUE-type analysis."""
    m = tr.remaining - 1
    cols = []
    for _ in range(n):
        strata = [(k + rng.random()) / m for k in range(m)] if m > 0 else []
        rng.shuffle(strata)
        cols.append(strata)
    tr.many([x0] + [[cols[j][k] for j in range(n)] for k in range(m)])
    return "sample evaluated"


# -------------------------------------------------------------------------------- GML


def gml(
    tr: _Tracker,
    n: int,
    rng: random.Random,
    x0: Point,
    starts: int = 1,
    derivative_step: float = 0.01,
    max_iterations: int = 50,
) -> str:
    """Gauss-Marquardt-Levenberg least squares, as in PEST.

    Jacobian by forward differences (1 % of each range, PEST's ``derinc``), the Marquardt
    lambda tested at three values per iteration (one batch of runs), and bounds enforced by
    clipping. GML is local: with ``starts > 1`` it restarts from random points and keeps the
    best result, like PEST's multiple-start driver PD_MS2 used in the thesis.
    """
    msg = ""
    for s in range(starts):
        if tr.remaining <= n + 1:
            break
        u0 = x0 if s == 0 else [rng.random() for _ in range(n)]
        share = tr.remaining // (starts - s)
        msg = _gml_run(tr, n, u0, tr.nfev + share, derivative_step, max_iterations)
    return msg


def _gml_run(tr: _Tracker, n: int, u: Point, stop_at: int, h: float, max_iterations: int) -> str:
    cur = tr.one(u)
    if cur.residuals is None:
        raise ValueError("GML needs a least-squares objective (sse, nse, boxcox, boxcox_arima)")
    mu, stalls, failures = 1.0, 0, 0
    for _ in range(max_iterations):
        if cur.f <= 0:
            return "exact fit"
        if tr.nfev + n + 3 > stop_at:
            return "budget used"
        steps = [h if u[j] + h <= 1 else -h for j in range(n)]
        cols = tr.many([[u[k] + (steps[j] if k == j else 0.0) for k in range(n)] for j in range(n)])
        r0 = cur.residuals
        if any(c.residuals is None or len(c.residuals) != len(r0) for c in cols):
            return "model failed while computing derivatives"
        jac = [
            [(cols[j].residuals[t] - r0[t]) / steps[j] for j in range(n)]  # type: ignore[index]
            for t in range(len(r0))
        ]
        a, g = jtj(jac), jtr(jac, r0)
        diag = [max(a[i][i], 1e-12) for i in range(n)]
        cands = []
        for m in (mu / 4, mu, mu * 4):
            lhs = [[a[i][j] + (m * diag[i] if i == j else 0.0) for j in range(n)] for i in range(n)]
            try:
                # residual = obs - sim, so d(residual)/du = J and the step is -(JᵀJ+μD)⁻¹Jᵀr
                delta = solve(lhs, [-v for v in g])
            except ValueError:
                continue
            cands.append((m, _clip([u[i] + delta[i] for i in range(n)])))
        if not cands:
            return "normal matrix singular"
        res = tr.many([c[1] for c in cands])
        k = min(range(len(res)), key=lambda i: res[i].f)
        if res[k].f < cur.f and res[k].residuals is not None:
            improvement = (cur.f - res[k].f) / max(cur.f, 1e-300)
            u, cur, mu = cands[k][1], res[k], max(cands[k][0] / 2, 1e-8)
            failures = 0
            stalls = stalls + 1 if improvement < 1e-4 else 0
            if stalls >= 2:
                return "objective no longer improving"
        else:
            mu, failures = mu * 16, failures + 1
            if failures >= 3:
                return "no better point along the Marquardt path"
    return "iteration limit"


METHODS: dict[str, Callable[..., str]] = {
    "gml": gml,
    "dds": dds,
    "sce": sce_ua,
    "de": differential_evolution,
    "lhs": latin_hypercube,
}

METHOD_NAMES = {
    "gml": "Gauss-Marquardt-Levenberg (PEST)",
    "dds": "Dynamically Dimensioned Search",
    "sce": "Shuffled Complex Evolution (SCE-UA)",
    "de": "Differential evolution",
    "lhs": "Latin hypercube sampling",
}


def minimize(
    fn: EvalFn,
    n: int,
    method: str = "dds",
    budget: int = 500,
    x0: Point | None = None,
    seed: int | None = None,
    map_fn: MapFn = serial_map,
    stop: Callable[[], bool] | None = None,
    **options: object,
) -> OptimizationResult:
    """Minimise `fn` over [0, 1]^n with `method` in at most `budget` evaluations.

    When `stop` returns true, no new evaluation begins and the best point so far is the result.
    """
    if method not in METHODS:
        raise ValueError(f"unknown method {method!r}; choose from {sorted(METHODS)}")
    if budget < 2:
        raise ValueError("budget must be at least 2 model runs")
    rng = random.Random(seed)
    tr = _Tracker(fn, budget, map_fn, stop)
    start = _clip(x0) if x0 is not None else [0.5] * n
    try:
        message = METHODS[method](tr, n, rng, start, **options)
    except BudgetExhausted:
        message = "budget used"
    except SearchStopped:
        message = STOPPED
    if tr.best_x is None:
        raise WetSpaError(
            f"none of the {tr.nfev} model runs of the search gave a flow that can be compared with "
            "the measured flow. Choose narrower parameter ranges, or look at the input data"
        )
    return OptimizationResult(tr.best_x, tr.best.f, tr.nfev, tr.trace, message)
