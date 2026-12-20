"""Objective functions for calibration, including the Box-Cox + ARIMA error model.

Every objective is *minimised*. Efficiencies such as NSE, KGE and AM are turned into
``1 - efficiency``. Least-squares objectives also expose the residual vector, which the
Gauss-Marquardt-Levenberg optimiser (the method of PEST) needs.

The Box-Cox + ARIMA objective follows Safari (2012, PhD thesis VUB, chapter 4) and
Safari & De Smedt (2014, J. Hydroinform. 16(4)): discharges are Box-Cox transformed so
that the residual variance no longer grows with the flow, an ARIMA(p, d, q) model is fitted
to the transformed residuals so that they are no longer autocorrelated, and the sum of
squares of the remaining white-noise disturbances is minimised, with the ARIMA
coefficients calibrated together with the hydrological parameters.
"""

from __future__ import annotations

import math
from collections.abc import Sequence
from dataclasses import dataclass

from rffm_wetspa import metrics
from rffm_wetspa.calibration.linalg import solve

# ----------------------------------------------------------------------------- helpers


def valid_pairs(sim: Sequence[float], obs: Sequence[float]) -> list[bool]:
    """Mask of the time steps that count: both values present and observed >= 0."""
    if len(sim) != len(obs):
        raise ValueError("simulated and observed series have different lengths")
    return [
        not (a is None or b is None or math.isnan(a) or math.isnan(b) or b < 0)
        for a, b in zip(sim, obs, strict=True)
    ]


def boxcox(q: float, lam: float, offset: float = 0.0, floor: float = 1e-6) -> float:
    """Box-Cox transform (Q^λ - 1) / λ, or ln Q for λ = 0, of Q + offset."""
    x = max(q + offset, floor)
    if abs(lam) < 1e-12:
        return math.log(x)
    return (x**lam - 1.0) / lam


def boxcox_lambda(
    sim: Sequence[float],
    obs: Sequence[float],
    offset: float = 0.0,
    bounds: tuple[float, float] = (-1.0, 1.5),
) -> float:
    """Maximum-likelihood Box-Cox λ for the residuals of `sim` against `obs`.

    Maximises the profile log-likelihood of the transformed residuals η = q_obs - q_sim,
    including the Jacobian of the transform, ``-n/2 ln σ²(λ) + (λ - 1) Σ ln(Q_obs)``
    (Sorooshian & Dracup, 1980; thesis eq. 4.6-4.7, with σ² estimated rather than
    fixed at 1), by golden-section search over `bounds`.
    """
    mask = valid_pairs(sim, obs)
    s = [a for a, m in zip(sim, mask, strict=True) if m]
    o = [b for b, m in zip(obs, mask, strict=True) if m]
    if len(o) < 3:
        raise ValueError("fewer than three valid observation pairs")
    n = len(o)
    sum_log = sum(math.log(max(b + offset, 1e-6)) for b in o)

    def loglik(lam: float) -> float:
        ss = sum(
            (boxcox(b, lam, offset) - boxcox(a, lam, offset)) ** 2
            for a, b in zip(s, o, strict=True)
        )
        if ss <= 0:
            return math.inf
        return -0.5 * n * math.log(ss / n) + (lam - 1.0) * sum_log

    lo, hi = bounds
    g = (math.sqrt(5) - 1) / 2
    c, d = hi - g * (hi - lo), lo + g * (hi - lo)
    fc, fd = loglik(c), loglik(d)
    for _ in range(80):
        if fc > fd:
            hi, d, fd = d, c, fc
            c = hi - g * (hi - lo)
            fc = loglik(c)
        else:
            lo, c, fc = c, d, fd
            d = lo + g * (hi - lo)
            fd = loglik(d)
        if hi - lo < 1e-5:
            break
    return 0.5 * (lo + hi)


def arima_disturbances(
    eta: Sequence[float | None],
    p: int,
    d: int,
    q: int,
    phi: Sequence[float],
    theta: Sequence[float],
) -> list[float]:
    """White-noise disturbances ε of an ARIMA(p, d, q) model of the residual series η.

    ``(1 - Σ φ_i L^i)(1 - L)^d η_t = (1 + Σ θ_i L^i) ε_t`` (thesis eq. 4.9), solved for ε_t
    recursively with pre-sample disturbances set to zero. Missing values (None/NaN) break
    the series: steps whose AR terms touch a gap are skipped and the MA memory restarts.
    The first ``max(p, q) + d`` steps are not returned (thesis: t >= k).
    """
    if len(phi) != p or len(theta) != q:
        raise ValueError("phi must have p and theta q coefficients")
    w: list[float | None] = [None if v is None or math.isnan(v) else float(v) for v in eta]
    for _ in range(d):
        w = [None] + [
            None if w[t] is None or w[t - 1] is None else w[t] - w[t - 1]  # type: ignore[operator]
            for t in range(1, len(w))
        ]
    k = max(p, q) + d
    eps_hist: list[float] = [0.0] * len(w)
    out: list[float] = []
    for t in range(len(w)):
        wt = w[t]
        lags = [w[t - i] if t - i >= 0 else None for i in range(1, p + 1)]
        if wt is None or any(v is None for v in lags) or t < k:
            eps_hist[t] = 0.0
            continue
        e = wt - sum(f * v for f, v in zip(phi, lags, strict=True))  # type: ignore[misc]
        e -= sum(theta[j - 1] * eps_hist[t - j] for j in range(1, q + 1) if t - j >= 0)
        eps_hist[t] = e
        out.append(e)
    return out


def fit_ar(eta: Sequence[float | None], p: int, d: int = 0) -> list[float]:
    """Least-squares AR(p) coefficients of the d-times differenced series (diagnostics,
    and starting values for a calibration with an ARIMA(p, d, 0) error model)."""
    w: list[float | None] = [None if v is None or math.isnan(v) else float(v) for v in eta]
    for _ in range(d):
        w = [None] + [
            None if w[t] is None or w[t - 1] is None else w[t] - w[t - 1]  # type: ignore[operator]
            for t in range(1, len(w))
        ]
    ata = [[0.0] * p for _ in range(p)]
    atb = [0.0] * p
    rows = 0
    for t in range(p, len(w)):
        row = [w[t - i] for i in range(1, p + 1)]
        if w[t] is None or any(v is None for v in row):
            continue
        rows += 1
        for i in range(p):
            atb[i] += row[i] * w[t]  # type: ignore[operator]
            for j in range(p):
                ata[i][j] += row[i] * row[j]  # type: ignore[operator]
    if rows <= p:
        raise ValueError("series too short for the AR order")
    return solve(ata, atb)


# --------------------------------------------------------------------------- objectives

OBJECTIVES = ("sse", "nse", "log_nse", "kge", "am", "boxcox", "boxcox_arima")


@dataclass
class Objective:
    """A calibration objective (minimised).

    kind:
      ``sse``      sum of squared errors (PEST's default; same optimum as NSE)
      ``nse``      1 - Nash-Sutcliffe efficiency
      ``log_nse``  1 - NSE of log flows (low flows)
      ``kge``      1 - Kling-Gupta efficiency
      ``am``       1 - aggregated measure (Safari et al., 2012)
      ``boxcox``   sum of squares of Box-Cox transformed residuals
      ``boxcox_arima``  sum of squares of the ARIMA(p, d, q) disturbances of the
                   Box-Cox transformed residuals; the ARIMA coefficients are calibrated
                   together with the model parameters
    """

    kind: str = "nse"
    lam: float = 0.3
    offset: float = 0.0
    arima: tuple[int, int, int] = (2, 1, 0)
    extras_bounds: tuple[float, float] = (-0.99, 0.99)

    def __post_init__(self) -> None:
        if self.kind not in OBJECTIVES:
            raise ValueError(f"unknown objective {self.kind!r}; choose from {OBJECTIVES}")

    @property
    def least_squares(self) -> bool:
        """Whether the objective is a sum of squared residuals (needed by GML)."""
        return self.kind in ("sse", "nse", "boxcox", "boxcox_arima")

    @property
    def extra_names(self) -> list[str]:
        """Error-model coefficients calibrated with the model parameters."""
        if self.kind != "boxcox_arima":
            return []
        p, _, q = self.arima
        return [f"phi{i}" for i in range(1, p + 1)] + [f"theta{i}" for i in range(1, q + 1)]

    def residuals(
        self, sim: Sequence[float], obs: Sequence[float], extras: Sequence[float] = ()
    ) -> list[float]:
        """Residual vector whose sum of squares is minimised (least-squares kinds)."""
        mask = valid_pairs(sim, obs)
        if self.kind in ("sse", "nse"):
            return [b - a for a, b, m in zip(sim, obs, mask, strict=True) if m]
        if self.kind == "boxcox":
            return [
                boxcox(b, self.lam, self.offset) - boxcox(a, self.lam, self.offset)
                for a, b, m in zip(sim, obs, mask, strict=True)
                if m
            ]
        if self.kind == "boxcox_arima":
            eta = [
                boxcox(b, self.lam, self.offset) - boxcox(a, self.lam, self.offset) if m else None
                for a, b, m in zip(sim, obs, mask, strict=True)
            ]
            p, d, q = self.arima
            return arima_disturbances(eta, p, d, q, list(extras[:p]), list(extras[p : p + q]))
        raise ValueError(f"objective {self.kind!r} is not a least-squares objective")

    def value(
        self, sim: Sequence[float], obs: Sequence[float], extras: Sequence[float] = ()
    ) -> float:
        if any(a is not None and not math.isfinite(a) for a in sim):
            return math.inf
        try:
            if self.kind == "nse":
                return 1.0 - metrics.nse(sim, obs)
            if self.kind == "log_nse":
                return 1.0 - metrics.log_nse(sim, obs)
            if self.kind == "kge":
                return 1.0 - metrics.kge(sim, obs)
            if self.kind == "am":
                return 1.0 - metrics.aggregated_measure(sim, obs)
            r = self.residuals(sim, obs, extras)
        except (ValueError, ZeroDivisionError):
            return math.inf
        return sum(v * v for v in r) if r else math.inf

    def describe(self) -> dict:
        out: dict = {"kind": self.kind}
        if self.kind.startswith("boxcox"):
            out |= {"lambda": self.lam, "offset": self.offset}
        if self.kind == "boxcox_arima":
            out["arima"] = list(self.arima)
        return out
