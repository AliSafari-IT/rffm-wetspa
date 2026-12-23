"""Alerts for the user: parameters outside their usual range, and impossible trial runs."""

from __future__ import annotations

import math
import threading
from collections.abc import Callable, Mapping, Sequence

from rffm_wetspa.calibration.parameters import ParameterSpec
from rffm_wetspa.config import WetSpaConfig
from rffm_wetspa.parameters import BY_NAME
from rffm_wetspa.runner import ImpossibleFlow

SNOW = ("t0", "k_snow", "k_rain")
#: Fewer failed runs than this say nothing about the ranges.
FEWEST_FOR_ADVICE = 3


def _num(value: float) -> str:
    return f"{value:.4g}"


def _usual(name: str, dt_hours: int) -> str:
    lower, upper = BY_NAME[name].bounds(dt_hours)
    return f"{_num(lower)} to {_num(upper)}"


def _outside(name: str, value: float, dt_hours: int) -> bool:
    lower, upper = BY_NAME[name].bounds(dt_hours)
    slack = 1e-9 * (upper - lower)
    return not lower - slack <= value <= upper + slack


def used(cfg: WetSpaConfig, name: str) -> bool:
    """Whether this basin uses the parameter, with a value and not a switch such as -1."""
    value = getattr(cfg.parameters, name)
    if value is None or (name in SNOW and not cfg.parameters.snow):
        return False
    if name in ("m7", "m8"):
        return cfg.runoff_scheme == "antecedent"
    return not (name == "k_ss" and value < 0)


def values_outside(cfg: WetSpaConfig) -> str | None:
    """Tells which values in the settings of the basin are outside their usual range."""
    found = [
        f"{name} is {_num(value)} (usual: {_usual(name, cfg.dt_hours)})"
        for name in BY_NAME
        if used(cfg, name) and _outside(name, value := getattr(cfg.parameters, name), cfg.dt_hours)
    ]
    if not found:
        return None
    return "Parameter values outside their usual range: " + "; ".join(found) + "."


def ranges_outside(specs: Sequence[ParameterSpec], dt_hours: int) -> str | None:
    """Tells which chosen ranges of a calibration go beyond the usual range."""
    found = [
        f"{s.name} from {_num(s.lower)} to {_num(s.upper)} (usual: {_usual(s.name, dt_hours)})"
        for s in specs
        if s.name in BY_NAME
        and (_outside(s.name, s.lower, dt_hours) or _outside(s.name, s.upper, dt_hours))
    ]
    if not found:
        return None
    return (
        "The search goes beyond the usual range of these parameters: "
        + "; ".join(found)
        + ". Values out there are rarely realistic, so look at the result with care."
    )


class Trials:
    """Remembers which trial runs of one step worked, to tell the user about the others."""

    def __init__(self, specs: Sequence[ParameterSpec], tell: Callable[[str], None]) -> None:
        self._specs, self._tell = list(specs), tell
        self._good: list[Mapping[str, float]] = []
        self._impossible: list[Mapping[str, float]] = []
        self._stopped = 0
        self._reason = ""
        self._lock = threading.Lock()

    def ended(self, values: Mapping[str, float], error: Exception | None) -> None:
        with self._lock:
            if error is None:
                self._good.append(dict(values))
                return
            if isinstance(error, ImpossibleFlow):
                self._impossible.append(dict(values))
            else:
                self._stopped += 1
                self._reason = self._reason or str(error)
            self._tell(self.message())

    def message(self) -> str:
        bad, runs = self._impossible, len(self._good) + len(self._impossible) + self._stopped
        parts = []
        if bad:
            values = "; ".join(self._span(s, bad) for s in self._specs)
            parts.append(
                f"{len(bad)} of {runs} trial runs gave impossible flow, with more water than fell "
                f"as rain, and were left out. Their values: {values}."
            )
            advice = [text for s in self._specs if (text := self._advice(s))]
            if advice:
                parts.append(
                    "For the next calibration, look at a narrower range: " + "; ".join(advice) + "."
                )
        if self._stopped:
            parts.append(
                f"{self._stopped} of {runs} trial runs stopped with an error and were left out. "
                f"The first one: {self._reason}"
            )
        return " ".join(parts)

    @staticmethod
    def _span(spec: ParameterSpec, runs: Sequence[Mapping[str, float]]) -> str:
        found = [r[spec.name] for r in runs]
        low, high = _num(min(found)), _num(max(found))
        return f"{spec.name} {low}" + ("" if low == high else f" to {high}")

    def _advice(self, spec: ParameterSpec) -> str | None:
        """Only when the failed runs lie together at one end, where most runs failed."""
        if len(self._impossible) < FEWEST_FOR_ADVICE or not self._good:
            return None
        bad = [spec.to_unit(r[spec.name]) for r in self._impossible]
        good = [spec.to_unit(r[spec.name]) for r in self._good]
        low, high = min(bad), max(bad)
        if high <= 0.5 and any(g > high for g in good):
            there = sum(g <= high for g in good)
            text = f"{spec.name} above {_num(spec.from_unit(high))}"
        elif low >= 0.5 and any(g < low for g in good):
            there = sum(g >= low for g in good)
            text = f"{spec.name} below {_num(spec.from_unit(low))}"
        else:
            return None
        return text if len(bad) > there and math.isfinite(low + high) else None
