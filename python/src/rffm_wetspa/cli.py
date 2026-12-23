"""Command line: `rffm-wetspa run|reference|compare-reference|calibrate|pestpp|...`."""

from __future__ import annotations

import argparse
import json
import sys
import traceback
from datetime import datetime, timedelta
from pathlib import Path

from rffm_wetspa import calibration as cal
from rffm_wetspa import metrics
from rffm_wetspa import parameters as global_parameters
from rffm_wetspa.alerts import values_outside
from rffm_wetspa.calibration.sensitivity import MEASURES
from rffm_wetspa.config import WetSpaConfig
from rffm_wetspa.failures import EXPECTED, explain, tell
from rffm_wetspa.legacy import import_project
from rffm_wetspa.results import read_timeseries, split_gauges
from rffm_wetspa.runner import IMPOSSIBLE_FLOW, WetSpaError, run
from rffm_wetspa.synthetic import make_basin, make_basin_folder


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


def _period(text: str | None) -> tuple[datetime, datetime] | None:
    """`YYYY-MM-DD..YYYY-MM-DD` (both days included) or ISO date-times."""
    if not text:
        return None
    try:
        a, b = text.split("..")
        start, end = datetime.fromisoformat(a), datetime.fromisoformat(b)
    except ValueError as exc:
        raise ValueError(
            f"period {text!r}: expected START..END, e.g. 1999-10-01..2009-09-30"
        ) from exc
    if len(b) == 10:
        end += timedelta(hours=23, minutes=59)
    return start, end


def _ranges(items: list[str] | None) -> dict[str, tuple[float, float]]:
    out = {}
    for item in items or []:
        try:
            name, rng = item.split("=")
            lo, hi = rng.split(":")
            out[name.strip()] = (float(lo), float(hi))
        except ValueError as exc:
            raise ValueError(f"range {item!r}: expected NAME=LOWER:UPPER") from exc
    return out


def _compare_reference(new: Path, baseline: Path, tolerance: float) -> int:
    from rffm_wetspa import reference

    diffs = reference.compare(
        json.loads(Path(new).read_text()), json.loads(Path(baseline).read_text()), tolerance
    )
    if diffs:
        print(f"{len(diffs)} difference(s) from {baseline}:")
        for d in diffs[:50]:
            print(f"  {d}")
        return 1
    print(f"same as {baseline} (relative tolerance {tolerance:g})")
    return 0


def _dmip2(args: argparse.Namespace) -> int:
    from rffm_wetspa import dmip2

    data = dmip2.run_testbed(
        args.testbed,
        args.basin,
        args.model,
        reuse=args.reuse,
        drainage_exponent=args.drainage_exponent,
    )
    result = data["result"]
    js, html = dmip2.write_outputs(data, args.output or args.testbed / "report" / args.model)
    print(
        f"{result['targets_met']} of {result['targets']} parent-basin results are in the "
        "paper's AM category or better"
    )
    print(f"wrote {js}\nwrote {html} (open it in a browser)")
    if args.save_baseline:
        args.save_baseline.write_text(js.read_text())
        print(f"wrote baseline {args.save_baseline}")
    if args.baseline:
        diffs = dmip2.compare(result, json.loads(args.baseline.read_text()), args.tolerance)
        if diffs:
            print(f"{len(diffs)} difference(s) from {args.baseline}:")
            for d in diffs[:50]:
                print(f"  {d}")
            return 1
        print(f"same as {args.baseline} (relative tolerance {args.tolerance:g})")
    return 0


def _calibrate(args: argparse.Namespace) -> dict:
    cfg = WetSpaConfig.load(args.config)
    if args.model:
        cfg = cfg.model_copy(update={"model": args.model})
    names = [n.strip() for n in args.params.split(",") if n.strip()]
    specs = cal.parameter_specs(names, _ranges(args.range), cfg.parameters, cfg.dt_hours)
    p, d, q = (int(v) for v in args.arima.split(","))
    objective = cal.Objective(
        args.objective, args.lam if args.lam is not None else 1.0, args.offset, (p, d, q)
    )
    methods = args.method or ["dds"]
    kwargs = dict(
        objective=objective,
        budget=args.budget,
        calibration=_period(args.calibration),
        validation=_period(args.validation),
        seed=args.seed,
        workers=args.workers,
        auto_lambda=args.objective.startswith("boxcox") and args.lam is None,
    )
    results, stages = [], []
    for method in methods:
        options = {"starts": args.starts} if method == "gml" else {}
        if args.two_stage:
            semi = cal.WetSpaSimulator(cfg.model_copy(update={"model": "semi"}), args.target)
            first = cal.calibrate(semi, specs, method, **kwargs, **options)
            narrowed = cal.narrow_ranges(specs, first.parameters, args.narrow)
            dist = cal.WetSpaSimulator(cfg.model_copy(update={"model": "distributed"}), args.target)
            res = cal.calibrate(dist, narrowed, method, **kwargs, **options)
            stages.append({"method": method, "semi": first.to_dict()})
        else:
            sim = cal.WetSpaSimulator(cfg, args.target)
            res = cal.calibrate(sim, specs, method, **kwargs, **options)
        results.append(res)
        print(f"{res.method_name}: {res.runs} runs, {res.seconds:.1f} s, ", end="")
        print(f"objective {res.objective_value:.5g}")
    if kwargs["auto_lambda"]:  # lambdas may differ per method: rank by the calibration AM
        best = max(results, key=lambda r: r.calibration.get("am", float("-inf")))
    else:
        best = min(results, key=lambda r: r.objective_value)
    if args.save_config:
        cal.calibrated_config(cfg, best).save(args.save_config)
        print(f"wrote {args.save_config} (parameters of {best.method})")
    report = {
        "config": str(args.config),
        "target": args.target,
        "parameters": [s.__dict__ for s in specs],
        "best_method": best.method,
        "table": cal.comparison_table(results),
        "results": [r.to_dict() for r in results],
    }
    if stages:
        report["semi_stage"] = stages
    args.output.write_text(json.dumps(report, indent=2, default=str) + "\n")
    print(json.dumps(report["table"], indent=2))
    print(f"wrote {args.output}")
    return report


def _sensitivity(args: argparse.Namespace) -> dict:
    from rffm_wetspa.calibration.sensitivity import morris

    cfg = WetSpaConfig.load(args.config)
    if args.model:
        cfg = cfg.model_copy(update={"model": args.model})
    names = [n.strip() for n in args.params.split(",") if n.strip()]
    specs = cal.parameter_specs(names, _ranges(args.range), cfg.parameters, cfg.dt_hours)
    print(f"{args.trajectories * (len(specs) + 1)} runs of the {cfg.model} model ...")
    sim = cal.WetSpaSimulator(cfg, args.target)
    res = morris(
        sim,
        specs,
        args.trajectories,
        args.levels,
        _period(args.period),
        args.seed,
        args.workers,
        args.rank_by,
    )
    data = res.to_dict()
    args.output.write_text(json.dumps(data, indent=2) + "\n")
    print(res.markdown())
    print(f"wrote {args.output}")
    return data


def _pestpp(args: argparse.Namespace) -> dict:
    from rffm_wetspa.calibration import pestpp

    cfg = WetSpaConfig.load(args.config)
    if args.model:
        cfg = cfg.model_copy(update={"model": args.model})
    names = [n.strip() for n in args.params.split(",") if n.strip()]
    specs = cal.parameter_specs(names, _ranges(args.range), cfg.parameters, cfg.dt_hours)
    p, d, q = (int(v) for v in args.arima.split(","))
    if args.objective in ("boxcox", "boxcox_arima"):
        lam = args.lam
        if lam is None:  # ML estimate from the residuals of the starting parameters
            times, sim, obs = cal.WetSpaSimulator(cfg, args.target)(
                {s.name: s.start for s in specs}
            )
            per = _period(args.calibration)
            keep = [i for i, t in enumerate(times) if per is None or per[0] <= t <= per[1]]
            lam = cal.boxcox_lambda([sim[i] for i in keep], [obs[i] for i in keep], args.offset)
        objective: cal.Objective | str = cal.Objective(args.objective, lam, args.offset, (p, d, q))
    else:
        objective = args.objective
    setup = pestpp.build_pest_setup(
        cfg, specs, args.directory, objective, _period(args.calibration), args.target, args.noptmax
    )
    print(f"wrote {setup.pst} ({len(setup.specs)} parameters, {setup.n_obs} observations)")
    if args.mode == "setup":
        return {"pst": str(setup.pst)}
    if args.mode == "glm":
        res = pestpp.run_glm(setup, args.starts, args.sampler, args.seed, args.workers)
    else:
        res = pestpp.run_ies(setup, args.reals, args.noptmax, args.workers, seed=args.seed)
    report = res.to_dict()
    args.output.write_text(json.dumps(report, indent=2, default=str) + "\n")
    print(json.dumps(report, indent=2, default=str))
    if args.mode == "glm" and args.save_config:
        params = {k: v for k, v in res.best.parameters.items() if k in names}
        cfg.model_copy(update={"parameters": cfg.parameters.model_copy(update=params)}).save(
            args.save_config
        )
        print(f"wrote {args.save_config}")
    return report


def main(argv: list[str] | None = None) -> int:
    ap = argparse.ArgumentParser(prog="rffm-wetspa", description=__doc__)
    sub = ap.add_subparsers(dest="cmd", required=True)

    p = sub.add_parser("run", help="run the model for a JSON configuration")
    p.add_argument("config", type=Path)
    p.add_argument("--legacy-compat", action="store_true", help="reproduce legacy results")
    p.add_argument(
        "--progress", type=Path, metavar="FILE", help="JSON file that tells how far the run is"
    )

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
    p.add_argument(
        "--basin", action="store_true", help="basin folder: run/wetspa.json and scenarios/"
    )

    p = sub.add_parser("evaluate", help="goodness of fit of discharge.csv or gauges.csv")
    p.add_argument("discharge", type=Path)

    p = sub.add_parser(
        "bundle",
        help="pack a finished run into one small JSON file for the website's results explorer",
    )
    p.add_argument("config", type=Path, help="the configuration that was run")
    p.add_argument("-o", "--output", type=Path, default=Path("results.json"))
    p.add_argument(
        "--include-observed",
        action="store_true",
        help="also write the observed discharge (left out by default: it may be private)",
    )
    p.add_argument("--warmup-days", type=float, default=0.0, help="left out of the scores")

    p = sub.add_parser(
        "reference",
        help="reference run(s) of a basin: run/wetspa.json and scenarios, with reference.json",
    )
    p.add_argument("basin", type=Path, help="basin folder (run/wetspa.json) or one config file")
    p.add_argument("--scenario", action="append", help="also run scenarios/<NAME>.json")
    p.add_argument("--all-scenarios", action="store_true", help="also run every scenario")
    p.add_argument("--warmup-days", type=float, default=0.0, help="left out of the evaluation")
    p.add_argument("--baseline", type=Path, help="compare the base run with this reference.json")
    p.add_argument("--tolerance", type=float, default=1e-6, help="relative, for --baseline")
    p.add_argument("--save-baseline", type=Path, help="write the base run's baseline here")

    p = sub.add_parser(
        "compare-reference", help="compare a reference.json with a baseline (exit 1 if they differ)"
    )
    p.add_argument("new", type=Path)
    p.add_argument("baseline", type=Path)
    p.add_argument("--tolerance", type=float, default=1e-6)

    p = sub.add_parser(
        "dmip2",
        help="DMIP2 testbed: run with the published parameters and compare with the paper",
    )
    p.add_argument("testbed", type=Path, help="folder with <basin>/run/wetspa.json")
    p.add_argument("--basin", action="append", help="only this parent basin (repeatable)")
    p.add_argument("--model", choices=["distributed", "semi"], default="distributed")
    p.add_argument(
        "--drainage-exponent",
        choices=["table", "brooks_corey"],
        default="table",
        help="soil drainage: soil-table value (default) or 3 + 2/B of the thesis",
    )
    p.add_argument("--reuse", action="store_true", help="score the last run, do not run again")
    p.add_argument("-o", "--output", type=Path, help="folder for testbed.json and report.html")
    p.add_argument("--baseline", type=Path, help="compare the scores with this testbed.json")
    p.add_argument("--tolerance", type=float, default=1e-6, help="relative, for --baseline")
    p.add_argument("--save-baseline", type=Path, help="write testbed.json here too")

    p = sub.add_parser(
        "parameters", help="global parameters: a-priori values and ranges for a time step"
    )
    p.add_argument("--dt-hours", type=int, default=24, help="model time step (h)")
    p.add_argument("--json", action="store_true", help="a-priori values as a parameters object")

    p = sub.add_parser(
        "calibrate",
        help="calibrate global parameters; several --method values are compared",
    )
    p.add_argument("config", type=Path)
    p.add_argument("--method", action="append", choices=sorted(cal.METHODS))
    p.add_argument("--objective", choices=cal.OBJECTIVES, default="nse")
    p.add_argument("--params", default=",".join(cal.DEFAULT_PARAMETERS))
    p.add_argument("--range", action="append", metavar="NAME=LOWER:UPPER")
    p.add_argument("--model", choices=["semi", "distributed"], help="override config.model")
    p.add_argument("--target", default="outlet", help="'outlet' or a gauge name")
    p.add_argument("--budget", type=int, default=300, help="model runs per method")
    p.add_argument("--calibration", metavar="START..END")
    p.add_argument("--validation", metavar="START..END")
    p.add_argument("--lambda", dest="lam", type=float, help="Box-Cox lambda (default: estimate)")
    p.add_argument("--offset", type=float, default=0.0, help="Box-Cox offset added to flows")
    p.add_argument("--arima", default="2,1,0", metavar="P,D,Q")
    p.add_argument("--starts", type=int, default=1, help="gml: random restarts (like PD_MS2)")
    p.add_argument("--two-stage", action="store_true", help="semi first, then distributed")
    p.add_argument("--narrow", type=float, default=0.25, help="two-stage: range fraction kept")
    p.add_argument("--workers", type=int, default=1)
    p.add_argument("--seed", type=int)
    p.add_argument("-o", "--output", type=Path, default=Path("calibration.json"))
    p.add_argument("--save-config", type=Path, help="write the config with the best parameters")

    p = sub.add_parser(
        "sensitivity",
        help="Morris sensitivity analysis of the calibration parameters",
    )
    p.add_argument("config", type=Path)
    p.add_argument("--params", default=",".join(cal.DEFAULT_PARAMETERS))
    p.add_argument("--range", action="append", metavar="NAME=LOWER:UPPER")
    p.add_argument("--model", choices=["semi", "distributed"], help="override config.model")
    p.add_argument("--target", default="outlet", help="'outlet' or a gauge name")
    p.add_argument("--period", metavar="START..END", help="evaluation period")
    p.add_argument("--trajectories", type=int, default=10, help="runs: N x (parameters + 1)")
    p.add_argument("--levels", type=int, default=4, help="grid levels per parameter (even)")
    p.add_argument("--rank-by", choices=MEASURES, default="am")
    p.add_argument("--workers", type=int, default=1)
    p.add_argument("--seed", type=int, default=1)
    p.add_argument("-o", "--output", type=Path, default=Path("sensitivity.json"))

    p = sub.add_parser(
        "inspect",
        help="check the input data of a basin before a calibration; only reads, runs no model",
    )
    p.add_argument("config", type=Path)
    p.add_argument("-o", "--output", type=Path, default=Path("inspection.json"))
    p.add_argument(
        "--validation-suffix",
        metavar="SUFFIX",
        help="also check the validation tables, e.g. _2 for P_2.txt",
    )
    p.add_argument(
        "--monthly", action="store_true", help="add monthly rainfall, evaporation and flow"
    )

    p = sub.add_parser(
        "list-basins",
        help="find the settings files of the basins in a folder; only reads",
    )
    p.add_argument("folder", type=Path)
    p.add_argument("-o", "--output", type=Path, default=Path("basins.json"))

    p = sub.add_parser(
        "calibrate-basin",
        help="reference, sensitivity, calibration and validation of a basin, with a report",
    )
    p.add_argument("config", type=Path, help="wetspa.json, e.g. from import-legacy")
    p.add_argument("-o", "--output", type=Path, default=Path("calibration"), help="folder")
    p.add_argument(
        "--validation-suffix",
        metavar="SUFFIX",
        help="validation tables next to the calibration ones, e.g. _2 for P_2.txt",
    )
    p.add_argument("--warmup-days", type=float, default=365.0)
    p.add_argument("--calibration", metavar="START..END", help="override the period")
    p.add_argument("--validation", metavar="START..END", help="override the period")
    p.add_argument(
        "--no-validation", action="store_true", help="also with --validation-suffix: no validation"
    )
    p.add_argument("--params", default=",".join(cal.DEFAULT_PARAMETERS))
    p.add_argument("--range", action="append", metavar="NAME=LOWER:UPPER")
    p.add_argument("--method", choices=sorted(cal.METHODS), default="dds")
    p.add_argument("--objective", choices=cal.OBJECTIVES, default="nse")
    p.add_argument(
        "--budget",
        type=int,
        default=300,
        help="semi-distributed runs; 0: sensitivity analysis only",
    )
    p.add_argument("--distributed-budget", type=int, default=0, help="then distributed runs (slow)")
    p.add_argument("--trajectories", type=int, default=10, help="sensitivity trajectories")
    p.add_argument("--levels", type=int, default=4)
    p.add_argument("--rank-by", choices=MEASURES, default="am")
    p.add_argument(
        "--semi-only", action="store_true", help="skip the distributed reference/validation runs"
    )
    p.add_argument("--workers", type=int, default=1, help="model runs in parallel")
    p.add_argument("--seed", type=int, default=1)
    p.add_argument(
        "--progress", type=Path, metavar="FILE", help="JSON file, replaced after every model run"
    )
    p.add_argument(
        "--progress-monthly",
        action="store_true",
        help="add monthly measured and simulated flow of the best run to that file",
    )
    p.add_argument(
        "--stop-file",
        type=Path,
        metavar="FILE",
        help="when this file appears, end the search and go on with the best values so far",
    )

    p = sub.add_parser(
        "bundle-calibration",
        help="pack a finished calibrate-basin folder into one JSON file for the website",
    )
    p.add_argument("folder", type=Path, help="output folder of calibrate-basin")
    p.add_argument("-o", "--output", type=Path, default=Path("calibration-results.json"))
    p.add_argument("--include-observed", action="store_true", help="add observed discharge")

    p = sub.add_parser(
        "pestpp",
        help="calibrate with PEST++: multi-start pestpp-glm or pestpp-ies (needs [pestpp])",
    )
    p.add_argument("config", type=Path)
    p.add_argument("--mode", choices=["setup", "glm", "ies"], default="glm")
    p.add_argument("--directory", type=Path, default=Path("pestpp"), help="new, empty folder")
    p.add_argument("--objective", choices=["sse", "log", "boxcox", "boxcox_arima"], default="sse")
    p.add_argument("--params", default=",".join(cal.DEFAULT_PARAMETERS))
    p.add_argument("--range", action="append", metavar="NAME=LOWER:UPPER")
    p.add_argument("--model", choices=["semi", "distributed"], help="override config.model")
    p.add_argument("--target", default="outlet", help="'outlet' or a gauge name")
    p.add_argument("--calibration", metavar="START..END")
    p.add_argument("--lambda", dest="lam", type=float, help="Box-Cox lambda (default: estimate)")
    p.add_argument("--offset", type=float, default=0.0)
    p.add_argument("--arima", default="2,1,0", metavar="P,D,Q")
    p.add_argument("--starts", type=int, default=4, help="glm: number of starting points")
    p.add_argument("--sampler", choices=["sobol", "lhs"], default="sobol")
    p.add_argument("--reals", type=int, default=50, help="ies: ensemble size")
    p.add_argument("--noptmax", type=int, default=20, help="iteration limit (ies: iterations)")
    p.add_argument("--workers", type=int, default=1, help="> 1: PANTHER workers on this machine")
    p.add_argument("--seed", type=int)
    p.add_argument("-o", "--output", type=Path, default=Path("pestpp.json"))
    p.add_argument("--save-config", type=Path, help="glm: write the config with the best values")

    args = ap.parse_args(argv)
    try:
        if args.cmd == "run":
            cfg = WetSpaConfig.load(args.config)
            if args.legacy_compat:
                cfg = cfg.model_copy(update={"legacy_compat": True})
            from rffm_wetspa.progress import Progress

            progress = Progress(args.progress) if args.progress else None
            res = run(cfg, progress=progress)
            impossible = None if res.possible else f"With these values {IMPOSSIBLE_FLOW}."
            for about, text in (("values", values_outside(cfg)), ("flow", impossible)):
                if text:
                    print(f"warning: {text}")
                    if progress:
                        progress.warn(about, text)
            print(f"outputs in {res.output_dir} ({res.runtime_seconds:.1f} s)")
            if cfg.obs_discharge_file:
                print(json.dumps(_evaluate(res.output_dir / "discharge.csv"), indent=2))
            if any(g.obs_file for g in cfg.gauges):
                print(json.dumps(_evaluate(res.output_dir / "gauges.csv"), indent=2))
        elif args.cmd == "import-legacy":
            cfg = import_project(args.project, args.output_dir)
            cfg.save(args.output)
            print(f"wrote {args.output}")
        elif args.cmd == "synthetic" and args.basin:
            root = make_basin_folder(args.directory, args.steps, args.dt, args.seed)
            print(f"wrote {root} (run/wetspa.json, scenarios/semi.json, scenarios/dry.json)")
        elif args.cmd == "synthetic":
            b = make_basin(
                args.directory, args.rows, args.cols, args.steps, args.dt, args.snow, args.seed
            )
            print(f"wrote {b.root} (config.json)")
        elif args.cmd == "evaluate":
            print(json.dumps(_evaluate(args.discharge), indent=2))
        elif args.cmd == "bundle":
            from rffm_wetspa.bundle import build_bundle, write_bundle

            data = build_bundle(
                WetSpaConfig.load(args.config), args.include_observed, args.warmup_days
            )
            write_bundle(data, args.output)
            observed = "with" if args.include_observed else "without"
            size = args.output.stat().st_size / 1024
            print(f"wrote {args.output} ({size:.0f} KiB, {observed} observed discharge)")
            if data["metrics"] is None:
                print("no scores: the run has too few discharge observations at the outlet")
        elif args.cmd == "reference":
            from rffm_wetspa import reference

            runs = reference.run_reference(
                args.basin, args.scenario, args.all_scenarios, args.warmup_days
            )
            for r in runs:
                outlet = r.record["evaluation"]["outlet"] or {}
                score = (
                    f", AM {outlet['am']:.3f}, NSE {outlet['nse']:.3f}" if "am" in outlet else ""
                )
                print(f"{r.name}: {r.result.runtime_seconds:.1f} s{score} -> {r.path}")
            if args.save_baseline:
                data = reference.baseline(runs[0].record)
                args.save_baseline.write_text(json.dumps(data, indent=2) + "\n")
                print(f"wrote baseline {args.save_baseline}")
            if args.baseline:
                return _compare_reference(runs[0].path, args.baseline, args.tolerance)
        elif args.cmd == "compare-reference":
            return _compare_reference(args.new, args.baseline, args.tolerance)
        elif args.cmd == "dmip2":
            return _dmip2(args)
        elif args.cmd == "parameters":
            if args.dt_hours < 1:
                raise ValueError("--dt-hours must be >= 1")
            if args.json:
                print(json.dumps(global_parameters.a_priori(args.dt_hours), indent=2))
            else:
                print(global_parameters.markdown_table(args.dt_hours))
        elif args.cmd == "calibrate":
            _calibrate(args)
        elif args.cmd == "sensitivity":
            _sensitivity(args)
        elif args.cmd == "inspect":
            from rffm_wetspa.bundle import write_bundle
            from rffm_wetspa.inspection import inspect_basin

            report = inspect_basin(
                WetSpaConfig.load(args.config), args.validation_suffix, args.monthly
            )
            write_bundle(report, args.output)
            for f in report["findings"]:
                print(f"{f['severity']}: {f['message']}")
            errors = sum(f["severity"] == "error" for f in report["findings"])
            warnings = len(report["findings"]) - errors
            print(f"wrote {args.output} ({errors} errors, {warnings} warnings)")
        elif args.cmd == "list-basins":
            from rffm_wetspa.bundle import write_bundle
            from rffm_wetspa.listing import list_basins

            report = list_basins(args.folder)
            write_bundle(report, args.output)
            for s in report["settings"]:
                print(f"{s['kind']}: {s['path']}" + (f" ({s['problem']})" if s["problem"] else ""))
            print(f"wrote {args.output} ({len(report['settings'])} settings files)")
        elif args.cmd == "calibrate-basin":
            from rffm_wetspa.progress import Progress
            from rffm_wetspa.workflow import calibrate_basin

            calibrate_basin(
                args.config,
                args.output,
                validation_suffix=args.validation_suffix,
                warmup_days=args.warmup_days,
                calibration=_period(args.calibration),
                validation=_period(args.validation),
                no_validation=args.no_validation,
                params=[n.strip() for n in args.params.split(",") if n.strip()],
                ranges=_ranges(args.range),
                method=args.method,
                objective=args.objective,
                budget=args.budget,
                distributed_budget=args.distributed_budget,
                trajectories=args.trajectories,
                levels=args.levels,
                rank_by=args.rank_by,
                distributed=not args.semi_only,
                workers=args.workers,
                seed=args.seed,
                progress=Progress(args.progress, args.progress_monthly),
                stop_file=args.stop_file,
            )
        elif args.cmd == "bundle-calibration":
            from rffm_wetspa.bundle import build_calibration_bundle, write_bundle

            write_bundle(build_calibration_bundle(args.folder, args.include_observed), args.output)
            observed = "with" if args.include_observed else "without"
            size = args.output.stat().st_size / 1024
            print(f"wrote {args.output} ({size:.0f} KiB, {observed} observed discharge)")
        elif args.cmd == "pestpp":
            _pestpp(args)
    except Exception as exc:
        known = isinstance(exc, (WetSpaError, *EXPECTED))
        if not known:
            traceback.print_exc()
        failure = explain(exc)
        tell(failure)
        print(f"rffm-wetspa: error: {exc if known else failure.what}", file=sys.stderr)
        return 2 if known else 1
    return 0


if __name__ == "__main__":
    sys.exit(main())
