"""Pack a basin folder of ``rffm-maps package`` as testbed data (docs/dmip2-testbed.md).

    python tools/pack_testbed_basin.py basins/talo2 testbeds/dmip2/data

writes ``talo2.tar.xz`` without what the testbed does not read (temperature, the initial
moisture grid) and with grid values rounded to four significant digits, about a third of
the full package, and updates ``SHA256SUMS``. The baseline belongs to these files.
"""

from __future__ import annotations

import hashlib
import json
import shutil
import sys
import tarfile
import tempfile
from functools import cache
from pathlib import Path

DROPPED_GRIDS = {"moisture.asc", "thiessen_t.asc"}
HEADER_LINES = 6


@cache
def rounded(token: str) -> str:
    if "." not in token:
        return token
    return f"{float(f'{float(token):.4g}'):.10f}".rstrip("0").rstrip(".")


def copy_grid(src: Path, dest: Path) -> None:
    lines = src.read_text().splitlines()
    body = [" ".join(map(rounded, line.split())) for line in lines[HEADER_LINES:]]
    dest.write_text("\n".join(lines[:HEADER_LINES] + body) + "\n")


def pack(basin: Path, output: Path) -> Path:
    run = basin / "run"
    config = json.loads((run / "wetspa.json").read_text())
    if config.pop("temp_file", None) and config.get("parameters", {}).get("k_snow", -1) >= 0:
        raise ValueError("the basin uses snow: its temperature cannot be left out")
    output.mkdir(parents=True, exist_ok=True)
    target = output / f"{basin.name}.tar.xz"
    with tempfile.TemporaryDirectory() as tmp:
        root = Path(tmp) / basin.name / "run"
        (root / "grids").mkdir(parents=True)
        for grid in sorted((run / "grids").glob("*.asc")):
            if grid.name not in DROPPED_GRIDS:
                copy_grid(grid, root / "grids" / grid.name)
        shutil.copytree(run / "tables", root / "tables", ignore=lambda *_: {"T.txt"})
        shutil.copytree(run / "reports", root / "reports")
        (root / "wetspa.json").write_text(json.dumps(config, indent=2) + "\n")
        with tarfile.open(target, "w:xz") as tar:
            tar.add(root.parent, arcname=basin.name)
    sums = [
        f"{hashlib.sha256(p.read_bytes()).hexdigest()}  {p.name}"
        for p in sorted(output.glob("*.tar.xz"))
    ]
    (output / "SHA256SUMS").write_text("\n".join(sums) + "\n")
    return target


if __name__ == "__main__":
    if len(sys.argv) != 3:
        sys.exit(__doc__)
    print(pack(Path(sys.argv[1]), Path(sys.argv[2])))
