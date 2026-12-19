"""Goodness-of-fit metrics for simulated against observed discharge.

Replaces the legacy Model_Evaluator.exe. Pairs where either value is missing
(None/NaN or negative observed discharge, a common no-data code) are skipped.
"""

from __future__ import annotations

import math
from collections.abc import Sequence


def _pairs(sim: Sequence[float], obs: Sequence[float]) -> tuple[list[float], list[float]]:
    if len(sim) != len(obs):
        raise ValueError("simulated and observed series have different lengths")
    s, o = [], []
    for a, b in zip(sim, obs, strict=True):
        if a is None or b is None or math.isnan(a) or math.isnan(b) or b < 0:
            continue
        s.append(a)
        o.append(b)
    if len(o) < 2:
        raise ValueError("fewer than two valid observation pairs")
    return s, o


def _mean(x: Sequence[float]) -> float:
    return sum(x) / len(x)


def _nse(s: list[float], o: list[float]) -> float:
    mo = _mean(o)
    den = sum((b - mo) ** 2 for b in o)
    if den == 0:
        raise ValueError("observed series is constant: efficiency undefined")
    return 1.0 - sum((a - b) ** 2 for a, b in zip(s, o, strict=True)) / den


def nse(sim: Sequence[float], obs: Sequence[float]) -> float:
    """Nash-Sutcliffe efficiency (1 is perfect)."""
    return _nse(*_pairs(sim, obs))


def log_nse(sim: Sequence[float], obs: Sequence[float], eps: float = 1e-6) -> float:
    """NSE of log-transformed flows (emphasises low flows)."""
    s, o = _pairs(sim, obs)
    return _nse([math.log(max(a, 0.0) + eps) for a in s], [math.log(b + eps) for b in o])


def pbias(sim: Sequence[float], obs: Sequence[float]) -> float:
    """Percent bias: positive when the model overestimates volume."""
    s, o = _pairs(sim, obs)
    return 100.0 * (sum(s) - sum(o)) / sum(o)


def rmse(sim: Sequence[float], obs: Sequence[float]) -> float:
    s, o = _pairs(sim, obs)
    return math.sqrt(_mean([(a - b) ** 2 for a, b in zip(s, o, strict=True)]))


def kge(sim: Sequence[float], obs: Sequence[float]) -> float:
    """Kling-Gupta efficiency (2009)."""
    s, o = _pairs(sim, obs)
    ms, mo = _mean(s), _mean(o)
    ss = math.sqrt(_mean([(a - ms) ** 2 for a in s]))
    so = math.sqrt(_mean([(b - mo) ** 2 for b in o]))
    cov = _mean([(a - ms) * (b - mo) for a, b in zip(s, o, strict=True)])
    if ss == 0 or so == 0 or mo == 0:
        raise ValueError("constant or zero-mean series: KGE undefined")
    r = cov / (ss * so)
    return 1.0 - math.sqrt((r - 1) ** 2 + (ss / so - 1) ** 2 + (ms / mo - 1) ** 2)


def summary(sim: Sequence[float], obs: Sequence[float]) -> dict[str, float]:
    return {
        "nse": nse(sim, obs),
        "log_nse": log_nse(sim, obs),
        "kge": kge(sim, obs),
        "pbias": pbias(sim, obs),
        "rmse": rmse(sim, obs),
    }
