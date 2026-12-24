"""Goodness-of-fit metrics for simulated against observed discharge.

Replaces the legacy Model_Evaluator.exe. Pairs where either value is missing
(None/NaN or negative observed discharge, a common no-data code) are skipped.

The aggregated measure (AM) and its categories, the high- and low-flow efficiencies
(NSH, NSL) and the modified correlation coefficient follow Safari, De Smedt & Moreda
(2012, J. Hydrol., doi:10.1016/j.jhydrol.2009.04.001) and Safari & De Smedt (2014,
J. Hydroinform. 16(4), doi:10.2166/hydro.2013.216).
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


def log_nse(sim: Sequence[float], obs: Sequence[float], eps: float | None = None) -> float:
    """NSL: NSE of log-transformed flows (emphasises low flows).

    ``eps`` is added to every flow so that zeros have a logarithm. The default is 1/100 of
    the mean observed flow (Pushpalatha et al., 2012, J. Hydrol.): with a much smaller
    value a few zero flows decide the score.
    """
    s, o = _pairs(sim, obs)
    if eps is None:
        eps = _mean(o) / 100.0
        if eps == 0:
            raise ValueError("observed series is constant: efficiency undefined")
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


def model_bias(sim: Sequence[float], obs: Sequence[float]) -> float:
    """Model bias MB as a fraction (0 is perfect; pbias / 100)."""
    s, o = _pairs(sim, obs)
    return (sum(s) - sum(o)) / sum(o)


def _std(x: Sequence[float]) -> float:
    m = _mean(x)
    return math.sqrt(_mean([(v - m) ** 2 for v in x]))


def correlation(sim: Sequence[float], obs: Sequence[float]) -> float:
    """Pearson correlation coefficient r."""
    s, o = _pairs(sim, obs)
    ss, so = _std(s), _std(o)
    if ss == 0 or so == 0:
        raise ValueError("constant series: correlation undefined")
    ms, mo = _mean(s), _mean(o)
    return _mean([(a - ms) * (b - mo) for a, b in zip(s, o, strict=True)]) / (ss * so)


def modified_correlation(sim: Sequence[float], obs: Sequence[float]) -> float:
    """r scaled by the ratio of the standard deviations (McCuen & Snyder, 1975)."""
    s, o = _pairs(sim, obs)
    ss, so = _std(s), _std(o)
    return correlation(s, o) * min(ss, so) / max(ss, so)


def nse_high(sim: Sequence[float], obs: Sequence[float]) -> float:
    """NSH: Nash-Sutcliffe weighted towards high flows (US Army Corps of Engineers)."""
    s, o = _pairs(sim, obs)
    mo = _mean(o)
    den = sum((b + mo) * (b - mo) ** 2 for b in o)
    if den == 0:
        raise ValueError("observed series is constant: efficiency undefined")
    return 1.0 - sum((b + mo) * (a - b) ** 2 for a, b in zip(s, o, strict=True)) / den


def aggregated_measure(sim: Sequence[float], obs: Sequence[float]) -> float:
    """AM = (rmod + NS + (1 - |MB|)) / 3; 1 is a perfect fit."""
    s, o = _pairs(sim, obs)
    return (modified_correlation(s, o) + _nse(s, o) + 1.0 - abs(model_bias(s, o))) / 3.0


#: Lower limits, each part of its category: an AM of 0.70 is "very good".
AM_CATEGORIES = ((0.85, "excellent"), (0.70, "very good"), (0.55, "good"), (0.40, "poor"))


def am_category(am: float) -> str:
    """Goodness-of-fit category of an aggregated measure value."""
    for lower, name in AM_CATEGORIES:
        if am >= lower:
            return name
    return "very poor"


def durbin_watson(residuals: Sequence[float]) -> float:
    """Durbin-Watson statistic: about 2 for uncorrelated residuals, near 0 when
    they are positively autocorrelated (as raw discharge residuals usually are)."""
    r = [v for v in residuals if v is not None and not math.isnan(v)]
    den = sum(v * v for v in r)
    if len(r) < 2 or den == 0:
        raise ValueError("need at least two non-zero residuals")
    return sum((r[i] - r[i - 1]) ** 2 for i in range(1, len(r))) / den


def summary(sim: Sequence[float], obs: Sequence[float]) -> dict[str, float | str]:
    s, o = _pairs(sim, obs)
    am = aggregated_measure(s, o)
    return {
        "nse": _nse(s, o),
        "log_nse": log_nse(s, o),
        "nse_high": nse_high(s, o),
        "kge": kge(s, o),
        "pbias": pbias(s, o),
        "rmse": rmse(s, o),
        "rmod": modified_correlation(s, o),
        "am": am,
        "am_category": am_category(am),
        "durbin_watson": _durbin_watson_or_nan([b - a for a, b in zip(s, o, strict=True)]),
    }


def _durbin_watson_or_nan(residuals: list[float]) -> float:
    try:
        return durbin_watson(residuals)
    except ValueError:  # perfect fit: no residuals to test
        return math.nan
