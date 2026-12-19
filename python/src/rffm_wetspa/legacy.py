"""Import a legacy WetSpa project folder (Windows layout) as a WetSpaConfig.

Expected layout (case-insensitive)::

    <project>/ArcView/ASCii/*.asc        parameter and routing grids
    <project>/Model/Input/input.txt      time step, global parameters, map periods
    <project>/Model/Input/P.txt, PET.txt (or pET.txt), T.txt, Q.txt
    <project>/Model/Input/SimInfo.txt    optional: routing choice (1 = outlet, 2 = river)
"""

from __future__ import annotations

import re
from datetime import datetime
from pathlib import Path

from rffm_wetspa.config import MapRequest, Parameters, WetSpaConfig

PARAM_ORDER = [
    "ki",
    "kg",
    "k_ss",
    "k_ep",
    "g0",
    "g_max",
    "t0",
    "k_snow",
    "k_rain",
    "k_run",
    "p_max",
    "gws_exp",
]
MAP_ORDER = ["runoff", "interflow", "recharge", "moisture", "evapotranspiration"]


def _child(parent: Path, name: str, required: bool = True) -> Path | None:
    """Case-insensitive lookup of `name` inside `parent`."""
    if parent is None or not parent.is_dir():
        if required:
            raise FileNotFoundError(f"{parent} is not a directory")
        return None
    for entry in parent.iterdir():
        if entry.name.lower() == name.lower():
            return entry
    if required:
        raise FileNotFoundError(f"{name} not found in {parent}")
    return None


def _numbers(line: str) -> list[float]:
    out = []
    for tok in line.replace(",", " ").split():
        try:
            out.append(float(tok))
        except ValueError:
            pass
    return out


def parse_input_txt(path: Path) -> tuple[int, Parameters, list[MapRequest]]:
    """Read dt, global parameters and map periods from a legacy input.txt."""
    lines = [ln.rstrip("\n") for ln in path.read_text(errors="replace").splitlines()]
    dt = int(round(_numbers(lines[1])[0]))
    values = _numbers(lines[3])
    params = dict(zip(PARAM_ORDER, values, strict=False))
    maps: list[MapRequest] = []
    # After the parameter lines: q_sub line, a (sub list or blank) line, then 5 blocks of
    # description / count / periods.
    i = 6
    for var in MAP_ORDER:
        while i < len(lines) and not re.search(r"[A-Za-z]", lines[i]):
            i += 1
        i += 1  # description
        if i >= len(lines):
            break
        count = int(_numbers(lines[i])[0]) if _numbers(lines[i]) else 0
        i += 1
        for _ in range(count):
            n = [int(v) for v in _numbers(lines[i])]
            i += 1
            if len(n) < 8:
                continue
            maps.append(
                MapRequest(
                    variable=var,
                    start=datetime(n[0], n[1], n[2], n[3]),
                    end=datetime(n[4], n[5], n[6], n[7]),
                )
            )
    return dt, Parameters(**params), maps


def parse_siminfo(path: Path) -> dict[str, str]:
    """Items between '#' marks in SimInfo.txt, in file order (after the help example)."""
    items = re.findall(r"#([^#\n]*)#", path.read_text(errors="replace"))
    keys = [
        "example",
        "name",
        "cal_start",
        "cal_end",
        "val_start",
        "val_end",
        "choice",
        "messages",
        "evaluation",
    ]
    return dict(zip(keys, (s.strip() for s in items), strict=False))


def import_project(project: str | Path, output_dir: str | Path | None = None) -> WetSpaConfig:
    project = Path(project).resolve()
    arcview = _child(project, "ArcView")
    grids = _child(arcview, "ASCii")
    inputs = _child(_child(project, "Model"), "Input")
    dt, params, maps = parse_input_txt(_child(inputs, "input.txt"))
    routing = "outlet"
    siminfo = _child(inputs, "SimInfo.txt", required=False)
    title = project.name
    if siminfo:
        info = parse_siminfo(siminfo)
        routing = "river" if info.get("choice") == "2" else "outlet"
        title = info.get("name") or title
    temp = _child(inputs, "T.txt", required=False) if params.snow else None
    return WetSpaConfig(
        title=title,
        grid_dir=grids,
        precip_file=_child(inputs, "P.txt"),
        pet_file=_child(inputs, "PET.txt"),
        temp_file=temp,
        obs_discharge_file=_child(inputs, "Q.txt", required=False),
        output_dir=Path(output_dir) if output_dir else project / "rffm-output",
        dt_hours=dt,
        routing=routing,
        parameters=params,
        maps=maps,
    )
