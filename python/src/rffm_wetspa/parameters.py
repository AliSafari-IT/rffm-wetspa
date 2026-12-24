"""The global WetSpa parameters: meaning, a-priori values and feasible ranges.

This is the single source for the global parameters (docs/parameterization.md):

* the **a-priori value** is used where no calibration exists (ungauged basins, first
  runs) and is the default of :class:`rffm_wetspa.config.Parameters`;
* the **range** bounds calibration (``rffm_wetspa.calibration.parameter_specs``) and
  regionalisation;
* **calibrated** marks the parameters adjusted by default: the six of the thesis
  (m1..m6; Safari, 2012, ch. 4; Safari & De Smedt, 2015, Table 3).

Values are per model time step where the unit says so. The six calibrated parameters have
one range for a daily and one for an hourly step, because the published studies differ:

* other steps below 24 hours use the hourly ranges and longer steps the daily ones, but no
  study was found for them, so their source says so;
* the groundwater recession coefficient is converted exactly for a linear reservoir,
  ``kg_new = 1 - (1 - kg) ** (hours_new / hours)``;
* ``p_max`` is compared with the rain of one step and cannot be converted. Steps other than
  an hour use the wide daily range.
"""

from __future__ import annotations

from dataclasses import dataclass

HOUR, DAY = 1, 24
NO_SOURCE = "No published range found for this time step"


@dataclass(frozen=True)
class Hourly:
    """What differs for a step of one hour."""

    lower: float
    upper: float
    source: str
    a_priori: float | None = None  # None: as for a daily step


@dataclass(frozen=True)
class GlobalParameter:
    """``a_priori``, ``lower``, ``upper`` and ``source`` are those of a daily step."""

    name: str
    symbol: str  # thesis symbol, m1..m6, or ""
    unit: str
    meaning: str
    a_priori: float | None  # None: no default (scheme switched off)
    lower: float
    upper: float
    log: bool = False  # search the logarithm (positive values over orders of magnitude)
    calibrated: bool = False
    recession: bool = False  # the part that drains in one step: converted to other steps
    per_step: bool = False  # compared with an amount of one step: has no conversion
    source: str = ""
    hourly: Hourly | None = None  # None: the step makes no difference

    def value(self, dt_hours: int = DAY) -> float | None:
        if self.recession:
            return _convert(self.a_priori, DAY, dt_hours)
        if self.hourly and self.hourly.a_priori is not None and dt_hours < DAY:
            return self.hourly.a_priori
        return self.a_priori

    def bounds(self, dt_hours: int = DAY) -> tuple[float, float]:
        lower, upper, hours = self.lower, self.upper, DAY
        if self.hourly and (dt_hours == HOUR or (dt_hours < DAY and not self.per_step)):
            lower, upper, hours = self.hourly.lower, self.hourly.upper, HOUR
        if self.recession:
            # Four digits are enough for a range, and the user sees these numbers.
            lower = float(f"{_convert(lower, hours, dt_hours):.4g}")
            upper = float(f"{_convert(upper, hours, dt_hours):.4g}")
        return lower, upper

    def range_source(self, dt_hours: int = DAY) -> str:
        """Where :meth:`bounds` come from, in words for the user."""
        if self.hourly is None or dt_hours == DAY:
            return self.source
        return self.hourly.source if dt_hours == HOUR else NO_SOURCE


def _convert(value: float, hours: int, new_hours: int) -> float:
    """A recession coefficient per ``hours`` for a step of ``new_hours``."""
    if hours == new_hours:
        return value
    return 1.0 - (1.0 - value) ** (new_hours / hours)


IO = "io-spec"
THESIS = "Safari (2012), Table 4.2; Safari and De Smedt (2015), Table 3"
HORNAD = "Shafii and De Smedt (2009), Table 1"

#: Global parameters in the order of :class:`rffm_wetspa.config.Parameters`.
GLOBAL_PARAMETERS: tuple[GlobalParameter, ...] = (
    GlobalParameter("ki", "m5", "-", "Interflow scaling factor", 1.0, 0.5, 100.0, log=True,
                    calibrated=True, source="Set for RFFM",
                    hourly=Hourly(0.1, 25.0, f"Set for RFFM, wider than the 1 to 20 of {THESIS}")),
    GlobalParameter("kg", "m6", "1/step", "Groundwater recession coefficient", 0.01, 1e-4, 0.1,
                    log=True, calibrated=True, recession=True,
                    source="Set for RFFM",
                    hourly=Hourly(1e-6, 0.01, f"Highest value: {THESIS}. "
                                  "Lowest value: set for RFFM")),
    GlobalParameter("k_ss", "", "-", "Initial soil moisture / field capacity; < 0 uses "
                    "moisture.asc", 1.0, 0.5, 1.2, source=IO),
    GlobalParameter("k_ep", "m3", "-", "PET correction factor", 1.0, 0.5, 1.5, calibrated=True,
                    source=f"Set for RFFM, within the 0 to 2 of {HORNAD}",
                    hourly=Hourly(0.75, 1.25, THESIS)),
    GlobalParameter("g0", "", "mm", "Initial groundwater storage", 10.0, 0.0, 200.0, source=IO),
    GlobalParameter("g_max", "m4", "mm", "Maximum groundwater storage", 400.0, 50.0, 2000.0,
                    calibrated=True, source=f"Highest value: {HORNAD}. Lowest value: set for RFFM",
                    # 250 mm: the uncalibrated value of Safari (2012), Table 3.4
                    hourly=Hourly(50.0, 300.0, THESIS, a_priori=250.0)),
    GlobalParameter("t0", "", "°C", "Snowmelt threshold temperature", 0.0, -2.0, 2.0,
                    source=IO),
    GlobalParameter("k_snow", "", "mm/°C/day", "Degree-day coefficient; < 0 disables snow",
                    -1.0, 1.0, 6.0, source=IO),
    GlobalParameter("k_rain", "", "1/°C/day", "Rain-on-snow melt coefficient", 0.0, 0.0, 0.05,
                    source=IO),
    GlobalParameter("k_run", "m1", "-", "Runoff exponent at low rainfall intensity", 1.0, 1.0,
                    8.0, calibrated=True,
                    source="Highest value: daily WetSpa study of the Neka basin (InTech, "
                    "chapter 38558). Lowest value: no effect of rainfall intensity",
                    hourly=Hourly(1.0, 25.0, THESIS)),
    GlobalParameter("p_max", "m2", "mm/step", "Rainfall intensity at which the exponent "
                    "reaches 1", 100.0, 10.0, 500.0, log=True, calibrated=True, per_step=True,
                    source=f"Highest value: {HORNAD}. Lowest value: set for RFFM",
                    hourly=Hourly(10.0, 200.0, THESIS)),
    GlobalParameter("gws_exp", "", "-", "Groundwater outflow exponent (1 = linear reservoir)",
                    1.0, 1.0, 2.0, source=IO),
    GlobalParameter("m7", "", "mm", "CPe threshold, `antecedent` runoff scheme", None, 1.0,
                    5.0, source="thesis Eq. 4.14"),
    GlobalParameter("m8", "", "mm/h", "Rainfall-intensity scaling, `antecedent` runoff "
                    "scheme", None, 0.02, 500.0, log=True, source="thesis Eq. 4.14"),
)  # fmt: skip

BY_NAME: dict[str, GlobalParameter] = {p.name: p for p in GLOBAL_PARAMETERS}

#: The parameters calibrated by default (thesis order m1..m6).
CALIBRATED: tuple[str, ...] = tuple(
    sorted((p.name for p in GLOBAL_PARAMETERS if p.calibrated), key=lambda n: BY_NAME[n].symbol)
)


def a_priori(dt_hours: int = 24) -> dict[str, float]:
    """A-priori values per model step (parameters without one are left out)."""
    return {p.name: v for p in GLOBAL_PARAMETERS if (v := p.value(dt_hours)) is not None}


def short(value: float) -> str:
    """Four digits, and never as 1e-06: these texts are for users."""
    text = f"{value:.4g}"
    return f"{float(text):.12f}".rstrip("0") if "e-" in text else text


def markdown_table(dt_hours: int = DAY) -> str:
    """The parameter table of docs/parameterization.md for ``dt_hours``."""

    def num(v: float | None) -> str:
        return "–" if v is None else short(v)

    lines = [
        "| Name | Symbol | Unit | Meaning | A priori | Range | Calibrated | Source of the range |",
        "|---|---|---|---|---|---|---|---|",
    ]
    for p in GLOBAL_PARAMETERS:
        lo, hi = p.bounds(dt_hours)
        rng = f"{num(lo)} – {num(hi)}" + (" (log)" if p.log else "")
        lines.append(
            f"| `{p.name}` | {p.symbol} | {p.unit} | {p.meaning} | {num(p.value(dt_hours))} "
            f"| {rng} | {'yes' if p.calibrated else ''} | {p.range_source(dt_hours)} |"
        )
    return "\n".join(lines)
