"""Regression test: new WetSpa core (legacy-compatible mode) against the legacy code.

Builds legacy/WetSpa_FullDist.f90 + legacy/WetSpa_Module.f90 on Linux, runs both
models on the same synthetic catchment and compares discharge and water balance.
The legacy sources are copied and only their Windows path separators are changed;
legacy/ itself is never modified.

With --model semi it compares the semi-distributed model with the legacy chain
Mean_SP.f90 -> RelDir_VMM_Subbasins_P_PET_T.f90 -> WetSpa_SemiDist.f90, after a
WetSpa_FullDist run for the subbasin IUH files. Those programs spell their paths in
mixed case (written for Windows), so they are built with every file name lowercased
and run in an all-lowercase project tree.

    python tools/legacy_harness/run_regression.py --wetspa build/wetspa --work /tmp/reg

Exit code 0 when every value agrees within the precision of the legacy output files
(they print 4 decimals). Requires gfortran on PATH.
"""

from __future__ import annotations

import argparse
import csv
import re
import shutil
import subprocess
import sys
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(REPO / "python" / "src"))

from rffm_wetspa.config import WetSpaConfig  # noqa: E402
from rffm_wetspa.runner import run  # noqa: E402
from rffm_wetspa.synthetic import make_basin  # noqa: E402

PARAM_NAMES = [
    "Ki",
    "Kg",
    "K_ss",
    "K_ep",
    "G0",
    "G_max",
    "T0",
    "K_Snow",
    "K_rain",
    "K_run",
    "P_max",
    "GWS_Exp",
]


def build_legacy(work: Path) -> Path:
    src = work / "legacy_src"
    src.mkdir(parents=True, exist_ok=True)
    for name in ("WetSpa_Module.f90", "WetSpa_FullDist.f90"):
        text = (REPO / "legacy" / name).read_text(encoding="latin-1")
        (src / name).write_text(text.replace("\\", "/"), encoding="latin-1")
    exe = src / "wetspa_legacy"
    flags = ["-O2", "-ffree-line-length-512", "-w"]
    subprocess.run(["gfortran", *flags, "-c", "WetSpa_Module.f90"], cwd=src, check=True)
    subprocess.run(
        ["gfortran", *flags, "WetSpa_FullDist.f90", "WetSpa_Module.o", "-o", exe.name],
        cwd=src,
        check=True,
    )
    return exe


SEMI_SOURCES = (
    "WetSpa_Module.f90",
    "WetSpa_FullDist.f90",
    "Mean_SP.f90",
    "RelDir_VMM_Subbasins_P_PET_T.f90",
    "WetSpa_SemiDist.f90",
)
FILE_LITERAL = re.compile(r"'([^'\n]*(?:\\|\.txt|\.asc)[^'\n]*)'", re.IGNORECASE)


def build_legacy_semi(work: Path) -> dict[str, Path]:
    """Legacy semi-distributed chain, with path separators fixed and file names lowercased."""
    src = work / "legacy_semi_src"
    src.mkdir(parents=True, exist_ok=True)
    for name in SEMI_SOURCES:
        text = (REPO / "legacy" / name).read_text(encoding="latin-1")
        text = FILE_LITERAL.sub(lambda m: "'" + m.group(1).lower() + "'", text)
        if name == "WetSpa_SemiDist.f90":
            # Intel Fortran extensions that gfortran rejects: an empty `Print*,` and the
            # implicitly typed (hence real) logical Q_exist in SEMIMODEL.
            text = re.sub(r"(?im)^(\s*print\s*\*)\s*,\s*$", r"\1", text)
            text = text.replace("logical :: exist !", "logical :: exist, Q_exist !", 1)
            # the real hour column is written with an I edit descriptor
            text = re.sub(r"day\(i\),\s*Hour_Quarter\(i\),", "day(i),nint(Hour_Quarter(i)),", text)
        (src / name).write_text(text.replace("\\", "/"), encoding="latin-1")
    flags = ["-O2", "-ffree-line-length-512", "-w"]
    subprocess.run(["gfortran", *flags, "-c", "WetSpa_Module.f90"], cwd=src, check=True)
    exes = {}
    for name in SEMI_SOURCES[1:]:
        exe = src / Path(name).stem.lower()
        extra = ["WetSpa_Module.o"] if name == "WetSpa_FullDist.f90" else []
        subprocess.run(["gfortran", *flags, name, *extra, "-o", exe.name], cwd=src, check=True)
        exes[Path(name).stem] = exe
    return exes


def lowercase_project(root: Path) -> None:
    """Rename every file and folder below root to lower case (deepest first)."""
    for p in sorted(root.rglob("*"), key=lambda p: len(p.parts), reverse=True):
        if p.name != p.name.lower():
            p.rename(p.with_name(p.name.lower()))


def semi_siminfo(cfg: WetSpaConfig, first: str, last: str) -> str:
    """SimInfo.txt as Mean_SP.f90 writes it: the semi-distributed programs read it by position."""
    choice = 2 if cfg.routing == "river" else 1
    return (
        "\n".join(
            [
                f"Catchment: {cfg.title.replace('-', '_')}",
                "*" * 68,
                "1. Calibration period (Time Format: YYYYMMDDHH):",
                f"From: {first[:10]}\tTo: {last[:10]}",
                "2. Validation period (Time Format: YYYYMMDDHH):",
                f"From: {first[:10]}\tTo: {last[:10]}",
                "*" * 94,
                "Distributed modelling choice (1: Cells ->  Basin Outlet,  "
                "2: Cells ->  Main River ->  Basin Outlet)",
                f" {choice}",
                "_" * 99,
                "WetSpa Model executable files:",
                *(f"{i}. none" for i in range(1, 7)),
            ]
        )
        + "\n"
    )


def run_legacy_semi(
    cfg: WetSpaConfig, exes: dict[str, Path], work: Path, case_dir: Path
) -> Path | None:
    """Run the legacy semi-distributed chain; returns the project's output folder."""
    root = setup_legacy_project(
        cfg, work, case_dir, n_sub_outputs=1 if cfg.routing == "river" else 0
    )
    lowercase_project(root)
    shutil.copy(
        Path(cfg.grid_dir) / "elevation.asc",
        root / "arcview" / "ascii" / "elevation.asc",
    )
    prog = root / "model" / "program"
    (prog / "semi-distributed_modelcalls.txt").touch()
    info = root / "model" / "input" / "siminfo.txt"
    dist_info = info.read_text()
    with open(cfg.precip_file) as fh:
        rows = [r for r in csv.reader(fh, delimiter="\t")][1:]

    def stamp(r: list[str]) -> str:
        return "".join(f"{int(v):02d}" if i else v for i, v in enumerate(r[:4]))

    steps = [("WetSpa_FullDist", dist_info), ("WetSpa_FullDist", dist_info)]
    steps += [
        (n, semi_siminfo(cfg, stamp(rows[0]), stamp(rows[-1])))
        for n in ("Mean_SP", "RelDir_VMM_Subbasins_P_PET_T", "WetSpa_SemiDist")
    ]
    for name, siminfo in steps:
        info.write_text(siminfo)
        if name == "Mean_SP" and cfg.temp_file:
            # Only FullDist needs thiessen_t.asc without its header (see setup_legacy_project).
            shutil.copy(
                Path(cfg.grid_dir) / "thiessen_t.asc",
                root / "arcview" / "ascii" / "thiessen_t.asc",
            )
        proc = subprocess.run(
            [str(exes[name])],
            check=False,
            cwd=prog,
            stdin=subprocess.DEVNULL,
            capture_output=True,
            text=True,
            timeout=600,
            encoding="latin-1",
        )
        if proc.returncode != 0:
            print(proc.stdout[-2000:], proc.stderr[-2000:])
            print(f"  legacy {name} failed")
            return None
    return root / "model" / "output"


def legacy_grid_names(work: Path) -> set[str]:
    names: set[str] = set()
    for name in ("WetSpa_Module.f90", "WetSpa_FullDist.f90"):
        text = (work / "legacy_src" / name).read_text(encoding="latin-1")
        names.update(re.findall(r"'([A-Za-z0-9_]+\.asc)'", text))
    return names


def setup_legacy_project(
    cfg: WetSpaConfig, work: Path, case_dir: Path, n_sub_outputs: int = 0
) -> Path:
    root = case_dir / "legacy_run"
    if root.exists():
        shutil.rmtree(root)
    asc = root / "ArcView" / "ASCii"
    inp = root / "Model" / "Input"
    for d in (asc, inp, root / "Model" / "Output", root / "Model" / "Program"):
        d.mkdir(parents=True)
    for name in legacy_grid_names(work):
        src = Path(cfg.grid_dir) / name.lower()
        if src.exists():
            shutil.copy(src, asc / name)
    # Legacy bug: the header of thiessen_t.asc is never skipped (the header loop stops
    # at unit 160), so the legacy model needs that grid without its 6 header lines.
    tt = asc / "thiessen_t.asc"
    if tt.exists():
        tt.write_text("".join(tt.read_text().splitlines(keepends=True)[6:]))
    shutil.copy(cfg.precip_file, inp / "P.txt")
    shutil.copy(cfg.pet_file, inp / "pET.txt")
    if cfg.temp_file:
        shutil.copy(cfg.temp_file, inp / "T.txt")

    p = cfg.parameters
    values = [
        p.ki,
        p.kg,
        p.k_ss,
        p.k_ep,
        p.g0,
        p.g_max,
        p.t0,
        p.k_snow,
        p.k_rain,
        p.k_run,
        p.p_max,
        p.gws_exp,
    ]
    lines = [
        " Modeling_Time_Step(hr) ",
        f"{cfg.dt_hours:8.4f}\t --> the modelling time step in hours",
        "     " + "  ".join(PARAM_NAMES),
        " ".join(f"{v:.10g}" for v in values),
        f"nQ_sub=  {n_sub_outputs}\t --> number of interested sub-catchments",
        " ".join(str(i + 1) for i in range(n_sub_outputs)) or "No_sub-catchments_listed",
    ]
    for desc in (
        "surface runoff",
        "interflow",
        "groundwater recharge",
        "relative soil moisture",
        "actual pET",
    ):
        lines += [f"Interested periods for '{desc}' distribution:", "    0", " "]
    (inp / "Input.txt").write_text("\n".join(lines) + "\n")

    with open(cfg.precip_file) as fh:
        rows = [r for r in csv.reader(fh, delimiter="\t")][1:]
    first = "".join(f"{int(v):02d}" if i else v for i, v in enumerate(rows[0][:3])) + "0000"
    last = "".join(f"{int(v):02d}" if i else v for i, v in enumerate(rows[-1][:3])) + "0000"
    choice = "2" if cfg.routing == "river" else "1"
    info = [
        "WetSpa simulation info (generated by tools/legacy_harness)",
        "Help: write all information between two hash symbols like #catchment_01#",
        *(
            [
                "Filler line so that the file is longer than 1000 bytes, "
                "as the legacy model requires."
            ]
            * 12
        ),
        "1. Catchment name:",
        f" #{cfg.title.replace('-', '_')}#",
        "2. Calibration period",
        f"from: #{first}#",
        f"  to: #{last}#",
        "   Validation period",
        f"from: #{first}#",
        f"  to: #{last}#",
        "3. Routing choice",
        f" #{choice}#",
        "4. Runtime messages",
        " #OFF#",
        "5. Evaluation",
        " #OFF#",
    ]
    (inp / "SimInfo.txt").write_text("\n".join(info) + "\n")
    return root


def read_legacy_table(path: Path) -> list[list[float]]:
    out = []
    lines = path.read_text(encoding="latin-1").splitlines()
    # the semi-distributed model writes a parameter block before the column header
    start = next((i for i, x in enumerate(lines) if x.startswith("YyyY")), 0)
    for line in lines[start + 1 :]:
        parts = line.split()
        if parts:
            out.append([float(v) for v in parts])
    return out


def read_csv(path: Path) -> list[list[float]]:
    with open(path) as fh:
        rows = list(csv.reader(fh))[1:]
    return [[float(v) for v in r[1:]] for r in rows]


def compare(
    name: str,
    legacy: list[list[float]],
    new: list[list[float]],
    cols: list[str],
    legacy_offset: int = 4,
) -> int:
    if len(legacy) != len(new):
        print(f"  {name}: {len(legacy)} legacy rows vs {len(new)} new rows")
        return 1
    bad = 0
    worst = (0.0, "", 0)
    for i, (a, b) in enumerate(zip(legacy, new, strict=True)):
        for j, col in enumerate(cols):
            x, y = a[legacy_offset + j], b[j]
            err = abs(x - y)
            if err > worst[0]:
                worst = (err, col, i)
            if err > 1.0e-4 + 1.0e-6 * abs(y):
                bad += 1
                if bad <= 5:
                    print(f"  {name} row {i} {col}: legacy {x} new {y}")
    print(
        f"  {name}: {len(new)} rows x {len(cols)} columns, max |diff| {worst[0]:.2e} "
        f"({worst[1]} row {worst[2]}), {bad} outside tolerance"
    )
    return bad


def compare_semi(
    cfg: WetSpaConfig, exes: dict[str, Path], work: Path, case_dir: Path, wetspa: Path
) -> int:
    out = run_legacy_semi(cfg, exes, work, case_dir)
    if out is None or not (out / "q_tot.txt").exists():
        print("  legacy semi-distributed model failed")
        return 1
    new = run(
        cfg.model_copy(
            update={
                "model": "semi",
                "legacy_compat": True,
                "output_dir": case_dir / "new_compat",
            }
        ),
        executable=wetspa,
    )
    bad = compare(
        "discharge",
        read_legacy_table(out / "q_tot.txt"),
        read_csv(new.output_dir / "discharge.csv"),
        ["rain", "qs", "qi", "qg", "q"],
    )
    bad += compare(
        "balance",
        read_legacy_table(out / "balance.txt"),
        read_csv(new.output_dir / "balance.csv"),
        SEMI_BALANCE_COLUMNS,
    )
    fixed = run(
        cfg.model_copy(update={"model": "semi", "output_dir": case_dir / "new_corrected"}),
        executable=wetspa,
    )
    q_old = sum(r[4] for r in read_csv(new.output_dir / "discharge.csv"))
    q_new = sum(r[4] for r in read_csv(fixed.output_dir / "discharge.csv"))
    print(
        f"  corrected mode: total discharge {100 * (q_new - q_old) / q_old:+.2f}% "
        "vs legacy-compatible"
    )
    return bad


SEMI_BALANCE_COLUMNS = [
    "rain",
    "interception",
    "soil_moisture",
    "infiltration",
    "et",
    "percolation",
    "surface_runoff",
    "interflow",
    "groundwater_flow",
    "total_runoff",
    "groundwater_storage",
]


def main() -> int:
    ap = argparse.ArgumentParser()
    ap.add_argument("--wetspa", type=Path, required=True, help="new wetspa executable")
    ap.add_argument("--work", type=Path, required=True)
    ap.add_argument("--dt", type=int, nargs="+", default=[24, 1])
    ap.add_argument("--routing", nargs="+", default=["outlet", "river"])
    ap.add_argument("--snow", action="store_true")
    ap.add_argument("--steps", type=int, default=240)
    ap.add_argument("--model", choices=["distributed", "semi"], default="distributed")
    args = ap.parse_args()

    work = args.work.resolve()
    work.mkdir(parents=True, exist_ok=True)
    legacy_exe = build_legacy(work)
    semi_exes = build_legacy_semi(work) if args.model == "semi" else {}
    failures = 0
    for dt in args.dt:
        for routing in args.routing:
            case = f"{args.model}-dt{dt}-{routing}{'-snow' if args.snow else ''}"
            print(f"case {case}")
            basin = make_basin(
                work / case / "basin", nsteps=args.steps, dt_hours=dt, snow=args.snow
            )
            cfg = basin.config.model_copy(
                update={"routing": routing, "maps": [], "obs_discharge_file": None}
            )
            if args.model == "semi":
                failures += compare_semi(cfg, semi_exes, work, work / case, args.wetspa)
                continue
            root = setup_legacy_project(cfg, work, work / case)
            # Run twice: the first run computes the IUH files and, through a legacy bug,
            # always routes as 'river'; the second run honours the routing choice.
            for _ in range(2):
                proc = subprocess.run(
                    [str(legacy_exe)],
                    check=False,
                    cwd=root / "Model" / "Program",
                    stdin=subprocess.DEVNULL,
                    capture_output=True,
                    text=True,
                    timeout=600,
                    encoding="latin-1",
                )
                if proc.returncode != 0:
                    break
            q_legacy = root / "Model" / "Output" / "Q_tot.txt"
            if proc.returncode != 0 or not q_legacy.exists():
                print(proc.stdout[-2000:], proc.stderr[-2000:])
                print("  legacy model failed")
                failures += 1
                continue
            new = run(
                cfg.model_copy(
                    update={
                        "legacy_compat": True,
                        "write_uh": True,
                        "output_dir": work / case / "new_compat",
                    }
                ),
                executable=args.wetspa,
            )
            cols_q = ["rain", "qs", "qi", "qg", "q"]
            cols_b = [
                "rain",
                "interception",
                "soil_moisture",
                "infiltration",
                "et",
                "percolation",
                "surface_runoff",
                "interflow",
                "groundwater_flow",
                "total_runoff",
                "groundwater_storage",
            ]
            failures += compare(
                "discharge",
                read_legacy_table(q_legacy),
                read_csv(new.output_dir / "discharge.csv"),
                cols_q,
            )
            failures += compare(
                "balance",
                read_legacy_table(root / "Model" / "Output" / "Balance.txt"),
                read_csv(new.output_dir / "balance.csv"),
                cols_b,
            )
            fixed = run(
                cfg.model_copy(update={"output_dir": work / case / "new_corrected"}),
                executable=args.wetspa,
            )
            q_old = sum(r[4] for r in read_csv(new.output_dir / "discharge.csv"))
            q_new = sum(r[4] for r in read_csv(fixed.output_dir / "discharge.csv"))
            print(
                f"  corrected mode: total discharge {100 * (q_new - q_old) / q_old:+.2f}% "
                "vs legacy-compatible"
            )
    print("REGRESSION", "FAILED" if failures else "PASSED")
    return 1 if failures else 0


if __name__ == "__main__":
    sys.exit(main())
