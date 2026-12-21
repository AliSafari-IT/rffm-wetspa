"""Results bundle for the website (rffm_wetspa.bundle)."""

import json
import os

import pytest

from rffm_wetspa import cli, metrics
from rffm_wetspa.bundle import build_bundle
from rffm_wetspa.config import WetSpaConfig
from rffm_wetspa.results import read_timeseries
from rffm_wetspa.runner import WetSpaError, run
from rffm_wetspa.synthetic import make_basin_folder


@pytest.fixture
def basin(tmp_path, wetspa_bin):
    root = make_basin_folder(tmp_path / "synthetic", nsteps=120)
    run(WetSpaConfig.load(root / "run" / "wetspa.json"), executable=wetspa_bin)
    return root


def _strict(path):
    def fail(token):
        raise AssertionError(f"{token} is not strict JSON")

    return json.loads(path.read_text(), parse_constant=fail)


@pytest.mark.parametrize("variant", ["distributed", "semi"])
def test_bundle_of_both_variants(basin, wetspa_bin, tmp_path, variant):
    config = basin / "run" / "wetspa.json"
    if variant == "semi":
        config = basin / "scenarios" / "semi.json"
        run(WetSpaConfig.load(config), executable=wetspa_bin)
    out = tmp_path / "results.json"
    assert cli.main(["bundle", str(config), "-o", str(out)]) == 0
    data = _strict(out)

    assert (data["format"], data["schema"]) == ("rffm-results", 1)
    assert data["model"]["variant"] == variant
    assert data["basin"] == {"name": "synthetic", "cells": 400, "subbasins": 3, "area_km2": 4.0}
    assert data["dt_hours"] == 24 and data["parameters"]["k_run"] == 2.5

    cfg = WetSpaConfig.load(config)
    q = read_timeseries(cfg.output_dir / "discharge.csv")
    assert data["time"][0] == "2001-10-01T00:00" and len(data["time"]) == 120
    assert set(data["discharge"]) == {"q_m3s", "qs_m3s", "qi_m3s", "qg_m3s"}
    for name, values in data["discharge"].items():
        assert values == pytest.approx(q[name], rel=1e-5)
    assert data["rain_mm"] == pytest.approx(q["rain_mm"], rel=1e-5)
    balance = read_timeseries(cfg.output_dir / "balance.csv")
    assert data["balance_mm"]["et_mm"] == pytest.approx(sum(balance["et_mm"]), abs=1e-3)
    scores = metrics.summary(q["q_m3s"], q["q_obs_m3s"])
    assert data["metrics"]["scores"]["nse"] == pytest.approx(scores["nse"])


def test_private_data_stays_out_by_default(basin, tmp_path):
    out = tmp_path / "results.json"
    cli.main(["bundle", str(basin / "run" / "wetspa.json"), "-o", str(out)])
    text = out.read_text()
    assert str(tmp_path) not in text
    for word in ("q_obs", "Q.txt", "grid_dir", "output_dir"):
        assert word not in text


def test_observed_discharge_on_request(basin, tmp_path):
    csv = basin / "run" / "output" / "discharge.csv"
    lines = csv.read_text().splitlines()
    lines[3] = lines[3].rsplit(",", 1)[0] + ",-999.0"  # a missing observation
    csv.write_text("\n".join(lines) + "\n")
    out = tmp_path / "results.json"
    args = ["bundle", str(basin / "run" / "wetspa.json"), "-o", str(out), "--include-observed"]
    assert cli.main(args) == 0
    observed = _strict(out)["discharge"]["q_obs_m3s"]
    assert len(observed) == 120
    assert observed[2] is None and observed[1] == pytest.approx(0.4)


def test_warmup_is_left_out_of_the_scores_only(basin):
    cfg = WetSpaConfig.load(basin / "run" / "wetspa.json")
    data = build_bundle(cfg, warmup_days=30)
    q = read_timeseries(cfg.output_dir / "discharge.csv")
    assert len(data["time"]) == 120
    assert data["metrics"]["start"] == "2001-10-31T00:00"
    expected = metrics.summary(q["q_m3s"][30:], q["q_obs_m3s"][30:])
    assert data["metrics"]["scores"]["kge"] == pytest.approx(expected["kge"])
    assert build_bundle(cfg, warmup_days=1000)["metrics"] is None
    with pytest.raises(ValueError, match="warm-up"):
        build_bundle(cfg, warmup_days=-1)


def test_run_without_observed_discharge(basin, wetspa_bin, tmp_path, capsys):
    raw = json.loads((basin / "run" / "wetspa.json").read_text())
    del raw["obs_discharge_file"]
    config = basin / "run" / "no_obs.json"
    config.write_text(json.dumps(raw))
    run(WetSpaConfig.load(config), executable=wetspa_bin)
    out = tmp_path / "results.json"
    assert cli.main(["bundle", str(config), "-o", str(out)]) == 0
    data = _strict(out)
    assert data["metrics"] is None and len(data["discharge"]["q_m3s"]) == 120
    assert cli.main(["bundle", str(config), "-o", str(out), "--include-observed"]) == 2
    assert "no observed discharge" in capsys.readouterr().err


def test_outputs_must_belong_to_the_configuration(basin, tmp_path):
    cfg = WetSpaConfig.load(basin / "run" / "wetspa.json")
    changed = cfg.model_copy(
        update={"parameters": cfg.parameters.model_copy(update={"k_run": 9.0})}
    )
    with pytest.raises(WetSpaError, match="other settings"):
        build_bundle(changed)
    # Other paths are fine: the same run seen from inside a container.
    moved = cfg.model_copy(update={"precip_file": tmp_path / "P.txt", "grid_dir": tmp_path / "x"})
    assert build_bundle(moved)["basin"]["area_km2"] is None
    # Outputs older than config.nml are left over from before a run that failed.
    os.utime(cfg.output_dir / "discharge.csv", (0, 0))
    with pytest.raises(WetSpaError, match="did not finish"):
        build_bundle(cfg)


def test_missing_run(tmp_path, capsys):
    root = make_basin_folder(tmp_path / "synthetic", nsteps=10)
    assert cli.main(["bundle", str(root / "run" / "wetspa.json")]) == 2
    assert "run `rffm-wetspa run` first" in capsys.readouterr().err
