"""Global sensitivity analysis of the calibration parameters (Morris elementary effects).

Before calibrating a basin it helps to know which global parameters the fit actually
depends on: an insensitive parameter can stay at its a-priori value, and a calibration
that moves it says little. The Morris method (Morris, 1991; Campolongo et al., 2007)
screens the parameters at a modest cost of ``trajectories × (parameters + 1)`` model runs.

Each trajectory starts at a random point of a grid with ``levels`` values per parameter
(in the unit space of the optimisers, so log-transformed parameters are sampled on a log
scale) and changes one parameter at a time by ``Δ = levels / (2 (levels − 1))`` of its
range. The change in each goodness-of-fit measure divided by Δ is that parameter's
*elementary effect*. Over all trajectories:

* ``mu_star``, the mean absolute effect, measures how much the parameter matters;
* ``sigma``, the standard deviation, is large when the effect depends on the other
  parameters (interactions) or is non-linear.

Effects are computed for every measure of :func:`rffm_wetspa.metrics.summary` (AM, NSE,
NSE of high flows, log-NSE, KGE, PBIAS) in the analysis period, so one set of runs shows
which parameters control volume, peaks and low flows.
"""

from __future__ import annotations

import math
import random
import time
from collections.abc import Sequence
from concurrent.futures import ThreadPoolExecutor
from dataclasses import dataclass, field

from rffm_wetspa import metrics
from rffm_wetspa.calibration.calibrate import TRIAL_FAILURES, Period, Simulator, _window
from rffm_wetspa.calibration.parameters import ParameterSpec
from rffm_wetspa.runner import WetSpaError

#: Goodness-of-fit measures whose sensitivities are reported.
MEASURES = ("am", "nse", "nse_high", "log_nse", "kge", "pbias")
MEASURE_LABELS = {
    "am": "AM",
    "nse": "NSE",
    "nse_high": "NSH",
    "log_nse": "NSL",
    "kge": "KGE",
    "pbias": "PBIAS",
}


@dataclass
class ParameterSensitivity:
    name: str
    lower: float
    upper: float
    #: Per measure: mean absolute elementary effect, mean effect, standard deviation.
    mu_star: dict[str, float]
    mu: dict[str, float]
    sigma: dict[str, float]
    effects: int
    rank: int = 0


@dataclass
class SensitivityResult:
    method: str
    trajectories: int
    levels: int
    delta: float
    rank_by: str
    runs: int
    failed_runs: int
    seconds: float
    model: str | None
    parameters: list[ParameterSensitivity] = field(default_factory=list)

    def ranking(self) -> list[str]:
        return [p.name for p in sorted(self.parameters, key=lambda p: p.rank)]

    def to_dict(self) -> dict:
        return {
            "method": self.method,
            "trajectories": self.trajectories,
            "levels": self.levels,
            "delta": self.delta,
            "rank_by": self.rank_by,
            "runs": self.runs,
            "failed_runs": self.failed_runs,
            "seconds": round(self.seconds, 2),
            "model": self.model,
            "ranking": self.ranking(),
            "parameters": [p.__dict__ for p in self.parameters],
        }

    def markdown(self) -> str:
        """A table per measure group: mu* (sigma) for each parameter, ranked."""
        rows = sorted(self.parameters, key=lambda p: p.rank)
        head = "| Rank | Parameter | " + " | ".join(f"{MEASURE_LABELS[m]} μ* (σ)" for m in MEASURES)
        lines = [
            head + " |",
            "|" + "---|" * (len(MEASURES) + 2),
        ]
        for p in rows:
            cells = [
                f"{p.mu_star[m]:.3g} ({p.sigma[m]:.3g})" if math.isfinite(p.mu_star[m]) else "–"
                for m in MEASURES
            ]
            lines.append(f"| {p.rank} | `{p.name}` | " + " | ".join(cells) + " |")
        return "\n".join(lines)


def trajectories(n_par: int, r: int, levels: int, seed: int | None) -> list[list[list[float]]]:
    """`r` Morris trajectories of ``n_par + 1`` points each in the unit hypercube."""
    if levels < 2 or levels % 2:
        raise ValueError("levels must be an even number >= 2")
    if r < 2:
        raise ValueError("at least two trajectories are needed")
    rng = random.Random(seed)
    delta = levels / (2 * (levels - 1))
    grid = [i / (levels - 1) for i in range(levels)]
    out = []
    for _ in range(r):
        x = [rng.choice(grid) for _ in range(n_par)]
        points = [list(x)]
        for j in rng.sample(range(n_par), n_par):
            x[j] = x[j] + delta if x[j] + delta <= 1.0 + 1e-12 else x[j] - delta
            x[j] = min(max(x[j], 0.0), 1.0)
            points.append(list(x))
        out.append(points)
    return out


def _mean(v: list[float]) -> float:
    return sum(v) / len(v) if v else math.nan


def _std(v: list[float]) -> float:
    if len(v) < 2:
        return math.nan
    m = _mean(v)
    return math.sqrt(sum((x - m) ** 2 for x in v) / (len(v) - 1))


def morris(
    simulator: Simulator,
    specs: Sequence[ParameterSpec],
    trajectories_count: int = 10,
    levels: int = 4,
    period: Period | None = None,
    seed: int | None = None,
    workers: int = 1,
    rank_by: str = "am",
) -> SensitivityResult:
    """Morris screening of `specs`; costs ``trajectories_count × (len(specs) + 1)`` runs.

    A run that fails (the model stops with an error, or a measure cannot be computed)
    drops the elementary effects that need it; their number per parameter is reported. When
    no run works, this raises :class:`WetSpaError` with the reason of the first one.
    """
    if rank_by not in MEASURES:
        raise ValueError(f"rank_by must be one of {', '.join(MEASURES)}")
    started = time.monotonic()
    n = len(specs)
    trajs = trajectories(n, trajectories_count, levels, seed)
    delta = levels / (2 * (levels - 1))

    failures: list[Exception] = []

    def evaluate(u: list[float]) -> dict[str, float] | None:
        values = {s.name: s.from_unit(v) for s, v in zip(specs, u, strict=True)}
        try:
            times, sim, obs = simulator(values)
            s, o = _window(times, period, sim, obs)
            scores = metrics.summary(s, o)
        except TRIAL_FAILURES as exc:
            failures.append(exc)
            return None
        return {m: float(scores[m]) for m in MEASURES}

    points = [p for t in trajs for p in t]
    if workers > 1:
        with ThreadPoolExecutor(workers) as ex:
            scores = list(ex.map(evaluate, points))
    else:
        scores = [evaluate(p) for p in points]

    if len(failures) == len(points):
        first = failures[0]
        raise WetSpaError(
            f"none of the {len(points)} model runs of the sensitivity analysis worked. "
            f"The first one: {first}",
            getattr(first, "code", None),
        ) from first

    effects: dict[str, dict[str, list[float]]] = {s.name: {m: [] for m in MEASURES} for s in specs}
    k = 0
    for t in trajs:
        sc = scores[k : k + len(t)]
        k += len(t)
        for i in range(1, len(t)):
            j = next(j for j in range(n) if t[i][j] != t[i - 1][j])
            a, b = sc[i - 1], sc[i]
            if a is None or b is None:
                continue
            step = t[i][j] - t[i - 1][j]
            for m in MEASURES:
                ee = (b[m] - a[m]) / step
                if math.isfinite(ee):
                    effects[specs[j].name][m].append(ee)

    params = []
    for s in specs:
        e = effects[s.name]
        params.append(
            ParameterSensitivity(
                name=s.name,
                lower=s.lower,
                upper=s.upper,
                mu_star={m: _mean([abs(x) for x in e[m]]) for m in MEASURES},
                mu={m: _mean(e[m]) for m in MEASURES},
                sigma={m: _std(e[m]) for m in MEASURES},
                effects=len(e[rank_by]),
            )
        )

    def key(p: ParameterSensitivity) -> float:
        v = p.mu_star[rank_by]
        return -v if math.isfinite(v) else math.inf

    for rank, p in enumerate(sorted(params, key=key), start=1):
        p.rank = rank
    return SensitivityResult(
        method="morris",
        trajectories=trajectories_count,
        levels=levels,
        delta=delta,
        rank_by=rank_by,
        runs=len(points),
        failed_runs=sum(1 for s in scores if s is None),
        seconds=time.monotonic() - started,
        model=getattr(getattr(simulator, "config", None), "model", None),
        parameters=params,
    )
