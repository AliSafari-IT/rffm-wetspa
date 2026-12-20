"""Post-calibration statistics at the optimum, as PEST reports them.

From the Jacobian J of the residuals with respect to the parameters (in their own units):
the covariance matrix s²(JᵀJ)⁻¹ with s² = Φ / (n - m), standard errors, linear 95 %
confidence intervals, the correlation matrix, and composite scaled sensitivities
``css_j = sqrt(Σ_t (J_tj · x_j)² / n)`` with their ranks (1 = most sensitive).
The intervals are linear approximations and are only meaningful when the residuals are
close to independent and homoscedastic, which is what the Box-Cox + ARIMA objective is
for (thesis, section 4.3).
"""

from __future__ import annotations

import math
from collections.abc import Callable, Sequence
from dataclasses import dataclass

from rffm_wetspa import metrics
from rffm_wetspa.calibration.linalg import inverse, jtj
from rffm_wetspa.calibration.parameters import ParameterSpec


@dataclass
class ParameterStatistics:
    name: str
    value: float
    std_error: float
    ci_lower: float
    ci_upper: float
    sensitivity: float
    rank: int


@dataclass
class Analysis:
    parameters: list[ParameterStatistics]
    correlation: list[list[float]]
    residual_variance: float
    durbin_watson: float
    message: str = ""

    def to_dict(self) -> dict:
        return {
            "parameters": [p.__dict__ for p in self.parameters],
            "correlation": self.correlation,
            "residual_variance": self.residual_variance,
            "durbin_watson": self.durbin_watson,
            "message": self.message,
        }


def analyse(
    specs: Sequence[ParameterSpec],
    values: Sequence[float],
    residual_fn: Callable[[list[float]], list[float] | None],
    residuals: list[float],
    map_fn: Callable[[Callable, list[list[float]]], list] | None = None,
    rel_step: float = 0.01,
) -> Analysis:
    """Statistics at `values` (physical units). Costs one model run per parameter."""
    n_par, n_obs = len(specs), len(residuals)
    points, steps = [], []
    for j, s in enumerate(specs):
        x = list(values)
        h = rel_step * (s.upper - s.lower)
        if s.log:
            h = rel_step * max(abs(x[j]), 1e-12)
        if x[j] + h > s.upper:
            h = -h
        x[j] += h
        points.append(x)
        steps.append(h)
    mapper = map_fn or (lambda fn, pts: [fn(p) for p in pts])
    cols = mapper(residual_fn, points)
    dw = _dw(residuals)
    if any(c is None or len(c) != n_obs for c in cols):
        return Analysis([], [], math.nan, dw, "model failed while computing derivatives")
    jac = [[(cols[j][t] - residuals[t]) / steps[j] for j in range(n_par)] for t in range(n_obs)]
    phi = sum(r * r for r in residuals)
    s2 = phi / max(n_obs - n_par, 1)
    css = [
        math.sqrt(sum((jac[t][j] * values[j]) ** 2 for t in range(n_obs)) / n_obs)
        for j in range(n_par)
    ]
    order = sorted(range(n_par), key=lambda j: -css[j])
    ranks = {j: i + 1 for i, j in enumerate(order)}
    msg = ""
    try:
        cov = [[s2 * v for v in row] for row in inverse(jtj(jac))]
        se = [math.sqrt(max(cov[j][j], 0.0)) for j in range(n_par)]
        corr = [
            [
                cov[i][j] / (se[i] * se[j]) if se[i] > 0 and se[j] > 0 else math.nan
                for j in range(n_par)
            ]
            for i in range(n_par)
        ]
    except ValueError:
        se = [math.nan] * n_par
        corr = [[math.nan] * n_par for _ in range(n_par)]
        msg = "JᵀJ is singular: some parameters are insensitive or fully correlated"
    stats = [
        ParameterStatistics(
            s.name,
            values[j],
            se[j],
            values[j] - 1.96 * se[j],
            values[j] + 1.96 * se[j],
            css[j],
            ranks[j],
        )
        for j, s in enumerate(specs)
    ]
    return Analysis(stats, corr, s2, dw, msg)


def _dw(r: list[float]) -> float:
    try:
        return metrics.durbin_watson(r)
    except ValueError:
        return math.nan
