"""Reference runs of a basin folder and their regression baseline (rffm_wetspa.reference)."""

import json
from pathlib import Path

import pytest

from rffm_wetspa import cli
from rffm_wetspa.reference import baseline, compare, configurations, run_reference
from rffm_wetspa.synthetic import make_basin_folder

BASELINE = Path(__file__).parent / "data" / "reference_synthetic.json"


# -- without the model ----------------------------------------------------------------


def test_compare_numbers_strings_and_keys():
    base = {"evaluation": {"outlet": {"nse": 0.5, "am_category": "good"}}, "balance": {"a": 100.0}}
    assert compare(base, base) == []
    new = json.loads(json.dumps(base))
    new["balance"]["a"] = 100.00001  # 1e-7 relative: within the default 1e-6
    assert compare(new, base) == []
    new["balance"]["a"] = 100.1
    new["evaluation"]["outlet"]["am_category"] = "poor"
    new["discharge"] = {"mean_m3s": 1.0}
    diffs = compare(new, base)
    assert len(diffs) == 3
    assert any(d.startswith("balance.a: 100.1 vs baseline 100") for d in diffs)
    assert any("am_category" in d for d in diffs)
    assert any(d.startswith("discharge") for d in diffs)
    assert compare(new, base, tolerance=0.01) == [d for d in diffs if "balance" not in d]


def test_configurations(tmp_path):
    with pytest.raises(FileNotFoundError, match="package the basin first"):
        configurations(tmp_path, None, False)
    (tmp_path / "run").mkdir()
    (tmp_path / "run" / "wetspa.json").write_text("{}")
    (tmp_path / "scenarios").mkdir()
    for name in ("b", "a"):
        (tmp_path / "scenarios" / f"{name}.json").write_text("{}")
    names = [n for n, _ in configurations(tmp_path, ["b"], True)]
    assert names == ["base", "b", "a"]
    with pytest.raises(FileNotFoundError, match="no scenario"):
        configurations(tmp_path, ["c"], False)
    single = tmp_path / "run" / "wetspa.json"
    assert configurations(single, None, False) == [("base", single)]
    with pytest.raises(ValueError, match="basin folder"):
        configurations(single, ["a"], False)


# -- with the compiled core -----------------------------------------------------------


@pytest.fixture
def basin(tmp_path):
    return make_basin_folder(tmp_path / "synthetic", nsteps=730)


def test_reference_runs_of_a_basin(basin, wetspa_bin):
    runs = run_reference(basin, all_scenarios=True, warmup_days=180, executable=wetspa_bin)
    assert [r.name for r in runs] == ["base", "dry", "semi"]
    base, dry, semi = (r.record for r in runs)
    assert runs[0].path == basin / "run" / "output" / "reference.json"
    assert runs[1].path == basin / "scenarios" / "output" / "dry" / "reference.json"
    assert json.loads(runs[0].path.read_text())["scenario"] == "base"
    assert base["model"]["core"] and len(base["model"]["executable_sha256"]) == 64
    paths = {i["path"] for i in base["inputs"]}
    assert "run/grids/watershed.asc" in paths and "run/P.txt" in paths
    assert base["evaluation"]["steps"] == 730 - 180
    assert set(base["evaluation"]["gauges"]) == {"outlet"}  # the only gauge with observations
    assert semi["run"]["variant"] == "semi" and semi["config"]["model"] == "semi"
    # More PET in the dry scenario: more evapotranspiration, less runoff.
    assert dry["balance"]["et_mm_per_year"] > base["balance"]["et_mm_per_year"]
    assert dry["discharge"]["mean_m3s"] < base["discharge"]["mean_m3s"]


def test_reference_matches_the_baseline(basin, wetspa_bin):
    """The regression baseline: a model change that alters results must update it
    (rffm-wetspa reference BASIN --warmup-days 180 --save-baseline ...)."""
    (run,) = run_reference(basin, warmup_days=180, executable=wetspa_bin)
    assert compare(baseline(run.record), json.loads(BASELINE.read_text())) == []


def test_cli_reference(basin, wetspa_bin, monkeypatch, capsys, tmp_path):
    monkeypatch.setenv("RFFM_WETSPA_BIN", str(wetspa_bin))
    saved = tmp_path / "baseline.json"
    args = ["reference", str(basin), "--scenario", "semi", "--warmup-days", "180"]
    assert cli.main([*args, "--save-baseline", str(saved)]) == 0
    out = capsys.readouterr().out
    assert "base:" in out and "semi:" in out and "wrote baseline" in out
    assert cli.main([*args, "--baseline", str(BASELINE)]) == 0
    assert "same as" in capsys.readouterr().out
    data = json.loads(saved.read_text())
    data["balance"]["et_mm_per_year"] += 1.0
    saved.write_text(json.dumps(data))
    new = basin / "run" / "output" / "reference.json"
    assert cli.main(["compare-reference", str(new), str(saved)]) == 1
    assert "balance.et_mm_per_year" in capsys.readouterr().out
