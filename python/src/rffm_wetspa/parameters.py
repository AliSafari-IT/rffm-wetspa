"""The global WetSpa parameters: meaning, a-priori values and feasible ranges.

This is the single source for the global parameters (docs/parameterization.md):

* the **a-priori value** is used where no calibration exists (ungauged basins, first
  runs) and is the default of :class:`rffm_wetspa.config.Parameters`;
* the **range** bounds calibration (``rffm_wetspa.calibration.parameter_specs``) and
  regionalisation;
* **calibrated** marks the parameters adjusted by default: the six of the thesis
  (m1..m6; Safari, 2012, ch. 4; Safari & De Smedt, 2015, Table 3).

Values are per model time step where the unit says so. Only the groundwater recession
coefficient depends on the step: it is stored per day and converted exactly for a linear
reservoir, ``kg_step = 1 - (1 - kg_day) ** (dt_hours / 24)``.
"""

from __future__ import annotations

from dataclasses import dataclass


@dataclass(frozen=True)
class GlobalParameter:
    name: str
    symbol: str  # thesis symbol, m1..m6, or ""
    unit: str
    meaning: str
    a_priori: float | None  # None: no default (scheme switched off)
    lower: float
    upper: float
    log: bool = False  # search the logarithm (positive values over orders of magnitude)
    calibrated: bool = False
    per_day: bool = False  # value and range given per day, converted to the model step
    source: str = ""

    def value(self, dt_hours: int = 24) -> float | None:
        return _per_step(self.a_priori, dt_hours) if self.per_day else self.a_priori

    def bounds(self, dt_hours: int = 24) -> tuple[float, float]:
        if self.per_day:
            return _per_step(self.lower, dt_hours), _per_step(self.upper, dt_hours)
        return self.lower, self.upper


def _per_step(per_day: float | None, dt_hours: int) -> float | None:
    if per_day is None or dt_hours == 24:
        return per_day
    return 1.0 - (1.0 - per_day) ** (dt_hours / 24.0)


IO = "io-spec"
T3 = "Safari & De Smedt (2015), Table 3"

#: Global parameters in the order of :class:`rffm_wetspa.config.Parameters`.
GLOBAL_PARAMETERS: tuple[GlobalParameter, ...] = (
    GlobalParameter("ki", "m5", "-", "Interflow scaling factor", 1.0, 0.5, 20.0, log=True,
                    calibrated=True, source=f"{IO}; upper bound from {T3}"),
    GlobalParameter("kg", "m6", "1/step", "Groundwater recession coefficient", 0.01, 1e-4, 0.2,
                    log=True, calibrated=True, per_day=True,
                    source=f"{IO}; upper bound from {T3} (0.01 1/h)"),
    GlobalParameter("k_ss", "", "-", "Initial soil moisture / field capacity; < 0 uses "
                    "moisture.asc", 1.0, 0.5, 1.2, source=IO),
    GlobalParameter("k_ep", "m3", "-", "PET correction factor", 1.0, 0.75, 1.5,
                    calibrated=True, source=f"{IO}; lower bound from {T3}"),
    GlobalParameter("g0", "", "mm", "Initial groundwater storage", 10.0, 0.0, 200.0, source=IO),
    GlobalParameter("g_max", "m4", "mm", "Maximum groundwater storage", 400.0, 50.0, 500.0,
                    calibrated=True, source=IO),
    GlobalParameter("t0", "", "°C", "Snowmelt threshold temperature", 0.0, -2.0, 2.0,
                    source=IO),
    GlobalParameter("k_snow", "", "mm/°C/day", "Degree-day coefficient; < 0 disables snow",
                    -1.0, 1.0, 6.0, source=IO),
    GlobalParameter("k_rain", "", "1/°C/day", "Rain-on-snow melt coefficient", 0.0, 0.0, 0.05,
                    source=IO),
    GlobalParameter("k_run", "m1", "-", "Runoff exponent at low rainfall intensity", 1.0, 1.0,
                    25.0, calibrated=True,
                    source=f"{T3} (at 25 the actual runoff coefficient is about 0)"),
    GlobalParameter("p_max", "m2", "mm/step", "Rainfall intensity at which the exponent "
                    "reaches 1", 100.0, 10.0, 500.0, log=True, calibrated=True,
                    source=f"{IO}; {T3}: 10–200 mm/h"),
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


def markdown_table(dt_hours: int = 24) -> str:
    """The parameter table of docs/parameterization.md for ``dt_hours``."""

    def num(v: float | None) -> str:
        return "–" if v is None else f"{v:.4g}"

    lines = [
        "| Name | Symbol | Unit | Meaning | A priori | Range | Calibrated |",
        "|---|---|---|---|---|---|---|",
    ]
    for p in GLOBAL_PARAMETERS:
        lo, hi = p.bounds(dt_hours)
        rng = f"{num(lo)} – {num(hi)}" + (" (log)" if p.log else "")
        lines.append(
            f"| `{p.name}` | {p.symbol} | {p.unit} | {p.meaning} | {num(p.value(dt_hours))} "
            f"| {rng} | {'yes' if p.calibrated else ''} |"
        )
    return "\n".join(lines)
