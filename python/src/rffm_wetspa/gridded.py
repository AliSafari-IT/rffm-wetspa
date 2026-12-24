"""Gridded forcing files: ESRI band-sequential, ``<name>.bsq`` with ``<name>.hdr``.

The model core reads them itself (``core/src/wetspa_gridded.f90``); this module writes
small ones and joins two periods, without numpy. Format (WetSpa docs): io-spec.md, Gridded
forcing.
"""

from __future__ import annotations

import shutil
import sys
from array import array
from collections.abc import Iterable, Sequence
from pathlib import Path

NODATA = -9999.0


def header_path(path: str | Path) -> Path:
    """``P.bsq`` → ``P.hdr``"""
    return Path(path).with_suffix(".hdr")


def read_header(path: str | Path) -> dict[str, str]:
    """The header keys (upper case) of the gridded forcing file ``path``."""
    keys = {}
    for line in header_path(path).read_text().splitlines():
        parts = line.split()
        if len(parts) >= 2:
            keys[parts[0].upper()] = parts[1]
    missing = {"NROWS", "NCOLS", "NBANDS"} - set(keys)
    if missing:
        raise ValueError(f"{header_path(path)}: no {', '.join(sorted(missing))}")
    return keys


def write_gridded(
    path: str | Path,
    bands: Iterable[Sequence[Sequence[float]]],
    xll: float,
    yll: float,
    cellsize: float,
    nodata: float = NODATA,
) -> Path:
    """Write ``bands`` (per time step the rows from north to south) and the header.

    ``xll``, ``yll`` is the lower left corner of the grid, as in an ESRI ASCII grid.
    """
    path = Path(path)
    nbands = nrows = ncols = 0
    with open(path, "wb") as fh:
        for band in bands:
            shape = (len(band), len(band[0]))
            if nbands and shape != (nrows, ncols):
                raise ValueError(f"band {nbands + 1} is {shape}, the first {(nrows, ncols)}")
            nrows, ncols = shape
            nbands += 1
            values = array("f", (v for row in band for v in row))
            if len(values) != nrows * ncols:
                raise ValueError(f"band {nbands}: rows of different lengths")
            if sys.byteorder == "big":
                values.byteswap()
            values.tofile(fh)
    header_path(path).write_text(
        f"NROWS {nrows}\nNCOLS {ncols}\nNBANDS {nbands}\nNBITS 32\nPIXELTYPE FLOAT\n"
        f"BYTEORDER I\nLAYOUT BSQ\n"
        f"ULXMAP {xll + cellsize / 2!r}\nULYMAP {yll + (nrows - 0.5) * cellsize!r}\n"
        f"XDIM {cellsize!r}\nYDIM {cellsize!r}\nNODATA {nodata!r}\n"
    )
    return path


def join_gridded(first: Path, second: Path, out: Path, steps: int) -> Path:
    """Write the ``steps`` bands of ``first`` followed by all bands of ``second``."""
    a, b = read_header(first), read_header(second)
    if int(a["NBANDS"]) != steps:
        raise ValueError(f"{first}: {a['NBANDS']} bands, the precipitation table has {steps} rows")
    changed = sorted(k for k in a.keys() | b.keys() if k != "NBANDS" and a.get(k) != b.get(k))
    if changed:
        raise ValueError(f"{second} is not on the grid of {first}: {', '.join(changed)} differ")
    if int(a.get("SKIPBYTES", "0")):
        raise ValueError(f"{first}: files with SKIPBYTES cannot be joined")
    out.parent.mkdir(parents=True, exist_ok=True)
    with open(out, "wb") as fh:
        for src in (first, second):
            with open(src, "rb") as part:
                shutil.copyfileobj(part, fh, 1 << 20)
    a["NBANDS"] = str(steps + int(b["NBANDS"]))
    header_path(out).write_text("".join(f"{k} {v}\n" for k, v in a.items()))
    return out
