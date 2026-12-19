"""Command line: `rffm-wetspa run|import-legacy|synthetic|evaluate`."""

from __future__ import annotations

import argparse
import json
import sys
from pathlib import Path

from rffm_wetspa import metrics
from rffm_wetspa.config import WetSpaConfig
from rffm_wetspa.legacy import import_project
from rffm_wetspa.results import read_timeseries, split_gauges
from rffm_wetspa.runner import WetSpaError, run
from rffm_wetspa.synthetic import make_basin


def _evaluate(path: Path) -> dict:
    """Scores for discharge.csv, or per gauge for gauges.csv."""
    ts = read_timeseries(path)
    if "q_obs_m3s" in ts.columns:
        return metrics.summary(ts["q_m3s"], ts["q_obs_m3s"])
    scores = {
        name: metrics.summary(g["q_m3s"], g["q_obs_m3s"])
        for name, g in split_gauges(ts).items()
        if "q_obs_m3s" in g.columns
    }
    if not scores:
        raise WetSpaError(f"{path} has no observed discharge column")
    return scores


def main(argv: list[str] | None = None) -> int:
    ap = argparse.ArgumentParser(prog="rffm-wetspa", description=__doc__)
    sub = ap.add_subparsers(dest="cmd", required=True)

    p = sub.add_parser("run", help="run the model for a JSON configuration")
    p.add_argument("config", type=Path)
    p.add_argument("--legacy-compat", action="store_true", help="reproduce legacy results")

    p = sub.add_parser("import-legacy", help="convert a legacy WetSpa project to a JSON config")
    p.add_argument("project", type=Path)
    p.add_argument("-o", "--output", type=Path, default=Path("wetspa.json"))
    p.add_argument("--output-dir", type=Path, help="model output folder for the config")

    p = sub.add_parser("synthetic", help="write a synthetic test catchment")
    p.add_argument("directory", type=Path)
    p.add_argument("--rows", type=int, default=18)
    p.add_argument("--cols", type=int, default=24)
    p.add_argument("--steps", type=int, default=365)
    p.add_argument("--dt", type=int, default=24)
    p.add_argument("--snow", action="store_true")
    p.add_argument("--seed", type=int, default=7)

    p = sub.add_parser("evaluate", help="goodness of fit of discharge.csv or gauges.csv")
    p.add_argument("discharge", type=Path)

    args = ap.parse_args(argv)
    try:
        if args.cmd == "run":
            cfg = WetSpaConfig.load(args.config)
            if args.legacy_compat:
                cfg = cfg.model_copy(update={"legacy_compat": True})
            res = run(cfg)
            print(f"outputs in {res.output_dir} ({res.runtime_seconds:.1f} s)")
            if cfg.obs_discharge_file:
                print(json.dumps(_evaluate(res.output_dir / "discharge.csv"), indent=2))
            if any(g.obs_file for g in cfg.gauges):
                print(json.dumps(_evaluate(res.output_dir / "gauges.csv"), indent=2))
        elif args.cmd == "import-legacy":
            cfg = import_project(args.project, args.output_dir)
            cfg.save(args.output)
            print(f"wrote {args.output}")
        elif args.cmd == "synthetic":
            b = make_basin(
                args.directory, args.rows, args.cols, args.steps, args.dt, args.snow, args.seed
            )
            print(f"wrote {b.root} (config.json)")
        elif args.cmd == "evaluate":
            print(json.dumps(_evaluate(args.discharge), indent=2))
    except (WetSpaError, FileNotFoundError, ValueError) as exc:
        print(f"rffm-wetspa: error: {exc}", file=sys.stderr)
        return 2
    return 0


if __name__ == "__main__":
    sys.exit(main())
