"""Calibration parameters: which global parameters are adjusted, and within which bounds."""

from __future__ import annotations

import math
from collections.abc import Iterable, Mapping, Sequence
from dataclasses import dataclass

from rffm_wetspa.config import Parameters
from rffm_wetspa.parameters import CALIBRATED, GLOBAL_PARAMETERS


@dataclass(frozen=True)
class ParameterSpec:
    """One adjustable parameter and its feasible range.

    With ``log=True`` the optimisers search the logarithm of the value, which suits
    positive parameters spanning orders of magnitude (recession coefficients, intensities),
    as PEST's ``partrans=log`` does.
    """

    name: str
    lower: float
    upper: float
    log: bool = False
    initial: float | None = None

    def __post_init__(self) -> None:
        if not self.lower < self.upper:
            raise ValueError(f"{self.name}: lower bound must be below upper bound")
        if self.log and self.lower <= 0:
            raise ValueError(f"{self.name}: a log-transformed parameter needs a positive range")
        if self.initial is not None and not self.lower <= self.initial <= self.upper:
            raise ValueError(f"{self.name}: initial value {self.initial} is outside its range")

    # Optimisers work in the unit interval [0, 1] for every parameter.
    def to_unit(self, value: float) -> float:
        value = min(max(value, self.lower), self.upper)
        if self.log:
            lo, hi = math.log(self.lower), math.log(self.upper)
            return (math.log(value) - lo) / (hi - lo)
        return (value - self.lower) / (self.upper - self.lower)

    def from_unit(self, u: float) -> float:
        u = min(max(u, 0.0), 1.0)
        if self.log:
            lo, hi = math.log(self.lower), math.log(self.upper)
            return min(max(math.exp(lo + u * (hi - lo)), self.lower), self.upper)
        return min(self.lower + u * (self.upper - self.lower), self.upper)

    @property
    def start(self) -> float:
        """Initial value: `initial`, else the (geometric, for log) middle of the range."""
        return self.initial if self.initial is not None else self.from_unit(0.5)

    def with_bounds(self, lower: float, upper: float) -> ParameterSpec:
        initial = self.initial
        if initial is not None and not lower <= initial <= upper:
            initial = None
        return ParameterSpec(self.name, lower, upper, self.log, initial)


def default_ranges(dt_hours: int = 24) -> dict[str, ParameterSpec]:
    """Calibration ranges per model step, from :mod:`rffm_wetspa.parameters`."""
    return {
        p.name: ParameterSpec(p.name, *p.bounds(dt_hours), log=p.log) for p in GLOBAL_PARAMETERS
    }


#: Ranges for a daily step (WetSpa docs: parameterization.md). In the thesis (Safari, 2012, ch. 4)
#: the six adjusted parameters are m1..m6: m1 = k_run, m2 = p_max, m3 = k_ep, m4 = g_max,
#: m5 = ki and m6 = kg.
DEFAULT_RANGES: dict[str, ParameterSpec] = default_ranges(24)

#: The six global parameters calibrated in the thesis (m1..m6).
DEFAULT_PARAMETERS: tuple[str, ...] = CALIBRATED


def parameter_specs(
    names: Iterable[str] = DEFAULT_PARAMETERS,
    overrides: Mapping[str, tuple[float, float]] | None = None,
    initial: Parameters | None = None,
    dt_hours: int = 24,
) -> list[ParameterSpec]:
    """Specs for `names` from :func:`default_ranges`, with optional bound overrides.

    `dt_hours` is the model step: hourly and daily models have their own ranges.

    With `initial` (e.g. the parameters of the configuration being calibrated) each spec
    starts from that value when it lies inside the range.
    """
    overrides = dict(overrides or {})
    ranges = DEFAULT_RANGES if dt_hours == 24 else default_ranges(dt_hours)
    out = []
    for name in names:
        if name not in Parameters.model_fields or name == "cpe_reset_hours":
            raise ValueError(f"{name!r} is not a calibratable WetSpa parameter")
        spec = ranges.get(name)
        if name in overrides:
            lo, hi = overrides.pop(name)
            spec = spec.with_bounds(lo, hi) if spec else ParameterSpec(name, lo, hi)
            if spec.log and lo <= 0:
                spec = ParameterSpec(name, lo, hi, log=False)
        if spec is None:
            raise ValueError(f"no default range for {name!r}: give one")
        if initial is not None:
            v = getattr(initial, name)
            if v is not None and spec.lower <= v <= spec.upper:
                spec = ParameterSpec(spec.name, spec.lower, spec.upper, spec.log, v)
        out.append(spec)
    if overrides:
        raise ValueError(f"ranges given for parameters not calibrated: {sorted(overrides)}")
    return out


def narrow_ranges(
    specs: Sequence[ParameterSpec], best: Mapping[str, float], fraction: float = 0.25
) -> list[ParameterSpec]:
    """Ranges shrunk around `best` to `fraction` of their (unit-space) width.

    This is the second stage of the semi- then fully distributed strategy: calibrate the
    fast semi-distributed model over wide ranges, then the distributed model within the
    narrowed ranges, starting from the semi-distributed optimum.
    """
    if not 0 < fraction <= 1:
        raise ValueError("fraction must be in (0, 1]")
    out = []
    for s in specs:
        u = s.to_unit(best[s.name])
        lo_u = max(0.0, min(u - fraction / 2, 1.0 - fraction))
        hi_u = min(1.0, lo_u + fraction)
        lo, hi = s.from_unit(lo_u), s.from_unit(hi_u)
        out.append(ParameterSpec(s.name, lo, hi, s.log, min(max(best[s.name], lo), hi)))
    return out
