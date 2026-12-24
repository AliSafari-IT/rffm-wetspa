"""Typed run configuration, serialised to the Fortran namelist read by the core."""

from __future__ import annotations

import json
from datetime import datetime
from pathlib import Path
from typing import Literal

from pydantic import BaseModel, ConfigDict, Field, field_validator, model_validator

MapVariable = Literal["runoff", "interflow", "recharge", "moisture", "evapotranspiration"]
Routing = Literal["outlet", "river"]
RunoffScheme = Literal["original", "antecedent"]
DrainageExponent = Literal["table", "brooks_corey"]
Model = Literal["distributed", "semi"]


class Parameters(BaseModel):
    """Global WetSpa parameters (calibrated per catchment).

    The defaults are the a-priori values for a daily step from
    :mod:`rffm_wetspa.parameters` (WetSpa docs: parameterization.md); for another step use
    ``Parameters(**parameters.a_priori(dt_hours))``.
    """

    model_config = ConfigDict(extra="forbid")

    ki: float = Field(1.0, gt=0, description="Interflow scaling factor (-)")
    kg: float = Field(0.01, gt=0, description="Groundwater recession coefficient (1/time step)")
    k_ss: float = Field(
        1.0,
        description="Initial soil moisture as fraction of field capacity; < 0 uses moisture.asc",
    )
    k_ep: float = Field(1.0, gt=0, description="PET correction (plant) coefficient (-)")
    g0: float = Field(10.0, ge=0, description="Initial groundwater storage (mm)")
    g_max: float = Field(400.0, gt=0, description="Maximum groundwater storage (mm)")
    t0: float = Field(0.0, description="Snowmelt temperature threshold (degC)")
    k_snow: float = Field(
        -1.0, description="Degree-day coefficient (mm/degC/day); < 0 disables snow"
    )
    k_rain: float = Field(
        0.0, description="Rain-on-snow melt coefficient (1/degC/day); unused without snow"
    )
    k_run: float = Field(1.0, gt=0, description="Runoff-coefficient exponent at low intensity (-)")
    p_max: float = Field(
        100.0, gt=0, description="Rainfall intensity where the exponent is 1 (mm/step)"
    )
    gws_exp: float = Field(1.0, gt=0, description="Groundwater outflow exponent (1 = linear)")
    m7: float | None = Field(None, ge=0, description="Antecedent runoff scheme: CPe threshold (mm)")
    m8: float | None = Field(
        None, gt=0, description="Antecedent runoff scheme: rainfall-intensity scaling (mm/h)"
    )
    cpe_reset_hours: float = Field(
        24.0, gt=0, description="Antecedent runoff scheme: CPe is emptied after this many dry hours"
    )

    @property
    def snow(self) -> bool:
        return self.k_snow >= 0


class MapRequest(BaseModel):
    """A spatial output: `variable` accumulated (or averaged, for moisture) over a period."""

    model_config = ConfigDict(extra="forbid")

    variable: MapVariable
    start: datetime
    end: datetime

    @model_validator(mode="after")
    def _ordered(self) -> MapRequest:
        if self.end < self.start:
            raise ValueError("map end is before start")
        return self


class Gauge(BaseModel):
    """A discharge gauge at the outlet of a subbasin (its stream link)."""

    model_config = ConfigDict(extra="forbid")

    name: str = Field(pattern=r"^[A-Za-z0-9_]{1,32}$")
    subbasin: int = Field(ge=1, description="Subbasin (link) id whose outlet the gauge is on")
    obs_file: Path | None = Field(None, description="Observed discharge (m3/s), station table")


GRID_KEYS = ("precip_grid_file", "pet_grid_file", "temp_grid_file")
PATH_KEYS = (
    "grid_dir",
    "precip_file",
    "pet_file",
    "temp_file",
    *GRID_KEYS,
    "obs_discharge_file",
    "output_dir",
)


def _absolute(raw: dict, base: Path) -> dict:
    """``raw`` with its relative paths made absolute against ``base``."""

    def fix(v):
        return v if v is None or Path(v).is_absolute() else str((base / v).resolve())

    out = dict(raw)
    for key in PATH_KEYS:
        if key in out:
            out[key] = fix(out[key])
    if isinstance(out.get("gauges"), list):
        out["gauges"] = [
            {**g, "obs_file": fix(g["obs_file"])} if isinstance(g, dict) and "obs_file" in g else g
            for g in out["gauges"]
        ]
    return out


def _merge(base: dict, over: dict) -> dict:
    out = dict(base)
    for key, value in over.items():
        if isinstance(value, dict) and isinstance(out.get(key), dict):
            out[key] = _merge(out[key], value)
        else:
            out[key] = value
    return out


def _load_raw(path: Path, chain: tuple[Path, ...]) -> dict:
    """The JSON of ``path`` with ``extends`` applied and its paths made absolute."""
    if path in chain:
        raise ValueError(f"'extends' loops back to {path}")
    raw = json.loads(path.read_text())
    if not isinstance(raw, dict):
        raise ValueError(f"{path}: a configuration is a JSON object")
    extends = raw.pop("extends", None)
    raw = _absolute(raw, path.parent)
    if extends is None:
        return raw
    if not isinstance(extends, str):
        raise ValueError(f"{path}: 'extends' must be the path of a configuration file")
    base = _load_raw((path.parent / extends).resolve(), (*chain, path))
    raw.setdefault("output_dir", str(path.parent / "output" / path.stem))
    return _merge(base, raw)


def _stamp(t: datetime) -> int:
    return int(t.strftime("%Y%m%d%H"))


class WetSpaConfig(BaseModel):
    """Everything needed for one WetSpa run.

    Relative paths are resolved against the directory of the configuration file when
    loaded with :meth:`load`.
    """

    model_config = ConfigDict(extra="forbid")

    title: str = "wetspa"
    grid_dir: Path
    precip_file: Path
    pet_file: Path | None = None
    temp_file: Path | None = None
    precip_grid_file: Path | None = Field(
        None,
        description="Gridded precipitation (.bsq with .hdr), one band per row of precip_file, "
        "used instead of its values and thiessen_p",
    )
    pet_grid_file: Path | None = Field(None, description="Gridded PET, instead of pet_file")
    temp_grid_file: Path | None = Field(
        None, description="Gridded temperature, instead of temp_file"
    )
    obs_discharge_file: Path | None = None
    output_dir: Path = Path("output")
    dt_hours: int = Field(24, ge=1)
    model: Model = Field(
        "distributed",
        description="distributed: every grid cell; semi: one lumped store per subbasin",
    )
    routing: Routing = "river"
    runoff_scheme: RunoffScheme = "original"
    drainage_exponent: DrainageExponent = "table"
    legacy_compat: bool = False
    quiet: bool = False
    write_uh: bool = False
    parameters: Parameters = Field(default_factory=Parameters)
    maps: list[MapRequest] = Field(default_factory=list)
    gauges: list[Gauge] = Field(default_factory=list)

    @field_validator("title")
    @classmethod
    def _title(cls, v: str) -> str:
        if "'" in v or len(v) > 120:
            raise ValueError("title must be at most 120 characters without single quotes")
        return v

    @model_validator(mode="after")
    def _temperature(self) -> WetSpaConfig:
        if self.parameters.snow and self.temp_file is None and self.temp_grid_file is None:
            raise ValueError(
                "temp_file or temp_grid_file is required when parameters.k_snow >= 0 (snow enabled)"
            )
        return self

    @model_validator(mode="after")
    def _gridded(self) -> WetSpaConfig:
        if self.pet_file is None and self.pet_grid_file is None:
            raise ValueError("pet_file or pet_grid_file is required")
        if self.legacy_compat and any(getattr(self, k) is not None for k in GRID_KEYS):
            raise ValueError("gridded forcing cannot be used with legacy_compat")
        return self

    @model_validator(mode="after")
    def _semi(self) -> WetSpaConfig:
        if self.model == "semi" and self.legacy_compat and (self.gauges or self.maps):
            raise ValueError("the legacy semi-distributed model has no gauges or maps")
        return self

    @model_validator(mode="after")
    def _gauges(self) -> WetSpaConfig:
        names = [g.name for g in self.gauges]
        if len(set(names)) != len(names):
            raise ValueError("gauge names must be unique")
        if self.gauges and self.routing != "river":
            raise ValueError("gauges need routing 'river' (runoff is then kept per subbasin)")
        return self

    @model_validator(mode="after")
    def _drainage_exponent(self) -> WetSpaConfig:
        if self.drainage_exponent == "brooks_corey" and self.legacy_compat:
            raise ValueError("drainage_exponent 'brooks_corey' cannot be used with legacy_compat")
        return self

    @model_validator(mode="after")
    def _runoff_scheme(self) -> WetSpaConfig:
        if self.runoff_scheme == "antecedent":
            if self.legacy_compat:
                raise ValueError("runoff_scheme 'antecedent' cannot be used with legacy_compat")
            if self.parameters.m7 is None or self.parameters.m8 is None:
                raise ValueError(
                    "parameters m7 and m8 are required with runoff_scheme 'antecedent'"
                )
        return self

    # ---------------------------------------------------------------- serialisation
    def resolved(self, base: Path) -> WetSpaConfig:
        """Copy with relative paths made absolute against `base`."""

        def fix(p: Path | None) -> Path | None:
            if p is None:
                return None
            return p if p.is_absolute() else (base / p).resolve()

        return self.model_copy(
            update={
                "grid_dir": fix(self.grid_dir),
                "precip_file": fix(self.precip_file),
                "pet_file": fix(self.pet_file),
                "temp_file": fix(self.temp_file),
                **{k: fix(getattr(self, k)) for k in GRID_KEYS},
                "obs_discharge_file": fix(self.obs_discharge_file),
                "output_dir": fix(self.output_dir),
                "gauges": [g.model_copy(update={"obs_file": fix(g.obs_file)}) for g in self.gauges],
            }
        )

    def to_namelist(self) -> str:
        """Render the namelist file read by the `wetspa` executable."""

        def s(v: object) -> str:
            return "'" + str(v).replace("'", "") + "'"

        def f(v: float) -> str:
            return repr(float(v))

        p = self.parameters
        run = [
            f"  title = {s(self.title)}",
            f"  grid_dir = {s(self.grid_dir)}",
            f"  precip_file = {s(self.precip_file)}",
            f"  pet_file = {s(self.pet_file or '')}",
            f"  temp_file = {s(self.temp_file or '')}",
            *(f"  {k} = {s(getattr(self, k))}" for k in GRID_KEYS if getattr(self, k)),
            f"  obs_discharge_file = {s(self.obs_discharge_file or '')}",
            f"  output_dir = {s(self.output_dir)}",
            f"  dt_hours = {f(self.dt_hours)}",
            f"  model = {s(self.model)}",
            f"  routing = {s(self.routing)}",
            f"  runoff_scheme = {s(self.runoff_scheme)}",
            f"  drainage_exponent = {s(self.drainage_exponent)}",
            f"  legacy_compat = {'.true.' if self.legacy_compat else '.false.'}",
            f"  quiet = {'.true.' if self.quiet else '.false.'}",
            f"  write_uh = {'.true.' if self.write_uh else '.false.'}",
        ]
        params = [
            f"  {name} = {f(getattr(p, name))}"
            for name in Parameters.model_fields
            if getattr(p, name) is not None
        ]
        maps = []
        for i, m in enumerate(self.maps, start=1):
            maps.append(f"  map_var({i}) = {s(m.variable)}")
            maps.append(f"  map_start({i}) = {_stamp(m.start)}, map_end({i}) = {_stamp(m.end)}")
        gauges = []
        for i, g in enumerate(self.gauges, start=1):
            gauges.append(f"  gauge_name({i}) = {s(g.name)}, gauge_subbasin({i}) = {g.subbasin}")
            if g.obs_file is not None:
                gauges.append(f"  gauge_obs_file({i}) = {s(g.obs_file)}")
        return (
            "&run\n" + ",\n".join(run) + "\n/\n"
            "&parameters\n" + ",\n".join(params) + "\n/\n"
            "&maps\n" + ",\n".join(maps) + ("\n" if maps else "") + "/\n"
            "&gauges\n" + ",\n".join(gauges) + ("\n" if gauges else "") + "/\n"
        )

    @classmethod
    def load(cls, path: str | Path) -> WetSpaConfig:
        """Load a JSON configuration; relative paths are relative to the file.

        A scenario file may start from another configuration with ``"extends":
        "../run/wetspa.json"``: its keys replace those of the base (objects such as
        ``parameters`` are merged key by key, lists replace). Each file's relative paths
        are relative to that file. Unless the scenario sets ``output_dir``, it writes to
        ``output/<scenario file name>`` next to itself, so scenarios never overwrite the
        base run.
        """
        path = Path(path).resolve()
        cfg = cls.model_validate(_load_raw(path, ()))
        return cfg.resolved(path.parent)

    def save(self, path: str | Path) -> None:
        Path(path).write_text(self.model_dump_json(indent=2, exclude_none=True) + "\n")
