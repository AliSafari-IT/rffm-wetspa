"""The list of basins in a folder."""

import json
import os
import shutil

import pytest

from rffm_wetspa import cli, listing
from rffm_wetspa.config import WetSpaConfig
from rffm_wetspa.listing import list_basins
from rffm_wetspa.synthetic import make_basin_folder

SETTINGS = {
    "title": "Mill creek",
    "grid_dir": "grids",
    "precip_file": "P.txt",
    "pet_file": "PET.txt",
    "obs_discharge_file": "Q.txt",
}


def write(folder, name="config.json", **change):
    folder.mkdir(parents=True, exist_ok=True)
    data = {k: v for k, v in (SETTINGS | change).items() if v is not None}
    (folder / name).write_text(json.dumps(data))
    return folder


def tables(folder, *names):
    for name in names:
        (folder / name).write_text("")


def paths(root):
    return [s["path"] for s in list_basins(root)["settings"]]


def only(root):
    (entry,) = list_basins(root)["settings"]
    return entry


def test_a_real_basin_with_its_scenarios(tmp_path):
    make_basin_folder(tmp_path / "upper", nsteps=5)
    report = list_basins(tmp_path)
    assert [(s["path"], s["kind"], s["basin"], s["problem"]) for s in report["settings"]] == [
        ("upper/run/wetspa.json", "basin", None, None),
        ("upper/scenarios/dry.json", "scenario", "upper/run/wetspa.json", None),
        ("upper/scenarios/semi.json", "scenario", "upper/run/wetspa.json", None),
    ]
    assert report["truncated"] is False
    assert str(tmp_path) not in json.dumps(report)


def test_an_empty_folder_and_other_json_files(tmp_path):
    assert list_basins(tmp_path)["settings"] == []
    (tmp_path / "package.json").write_text('{"files": []}')
    (tmp_path / "list.json").write_text('["grid_dir", "precip_file"]')
    (tmp_path / "damaged.json").write_text("{")
    (tmp_path / "letters.json").write_bytes(b'{"grid_dir": "\xff"}')
    assert list_basins(tmp_path)["settings"] == []


@pytest.mark.parametrize(
    ("files", "endings"),
    [
        ([], []),
        (["P_2.txt", "PET_2.txt", "Q_2.txt"], ["_2"]),
        (["P_2.txt", "PET_2.txt"], []),
        (["p_v.TXT", "pet_V.txt", "q_v.txt"], ["_v"]),
        (["P_2.txt", "PET_2.txt", "Q_2.txt", "Pb.txt", "PETb.txt", "Qb.txt"], ["_2", "b"]),
        (["P 2.txt", "PET 2.txt", "Q 2.txt"], []),
    ],
)
def test_second_tables(tmp_path, files, endings):
    write(tmp_path / "a")
    tables(tmp_path / "a", "P.txt", "PET.txt", "Q.txt", *files)
    assert only(tmp_path)["second_tables"] == endings


def test_a_second_grid_is_needed_too(tmp_path):
    write(tmp_path, precip_grid_file="P.bsq")
    tables(tmp_path, "P_2.txt", "PET_2.txt", "Q_2.txt")
    assert only(tmp_path)["second_tables"] == []
    tables(tmp_path, "P_2.bsq")
    assert only(tmp_path)["second_tables"] == ["_2"]


@pytest.mark.parametrize(
    ("change", "problem"),
    [
        ({"grid_size": 3}, 'The settings file has an unknown key, "grid_size".'),
        ({"pet_file": None}, "pet_file or pet_grid_file is required"),
        ({"extends": "none.json"}, 'The file that "extends" names was not found.'),
        ({"extends": "config.json"}, 'The settings file, or the file that "extends" names'),
        ({"extends": 3}, 'The settings file, or the file that "extends" names'),
        ({"grid_dir": 3}, "The settings file, or the file"),
        ({"dt_hours": 0}, '"dt_hours": Input should be greater than or equal to 1'),
    ],
)
def test_a_problem_is_shown_without_folder_names(tmp_path, change, problem):
    write(tmp_path / "a", **change)
    entry = only(tmp_path)
    assert entry["problem"].startswith(problem)
    assert str(tmp_path) not in entry["problem"]
    assert entry["title"] == "Mill creek"
    assert entry["second_tables"] == []


def test_a_missing_key(tmp_path):
    (tmp_path / "base.json").write_text('{"extends": "other.json"}')
    (tmp_path / "other.json").write_text("{}")
    assert only(tmp_path)["problem"] == '"grid_dir" is missing in the settings file.'


def test_a_typing_mistake_does_not_hide_a_basin(tmp_path):
    (tmp_path / "config.json").write_text('{"grid_dir": "g",\n"precip_file": "P.txt",\n}')
    entry = only(tmp_path)
    assert entry["problem"].startswith("The settings file is not valid JSON (line ")
    assert entry["title"] is None


def calibrate(folder, name, age):
    """What a calibration leaves behind, without running one."""
    out = folder / "calibrations" / name
    (out / "runs" / "x").mkdir(parents=True)
    WetSpaConfig.load(folder / "config.json").save(out / "wetspa.json")
    shutil.copy(out / "wetspa.json", out / "calibrated.json")
    os.utime(out / "calibrated.json", (age, age))
    return out


def test_calibrations(tmp_path, monkeypatch):
    creek = write(tmp_path / "creek")
    calibrate(creek, "2026-12-21-a", 1000)
    calibrate(creek, "2026-12-22-b", 3000)
    (calibrate(creek, "2026-12-23-c", 2000) / "calibrated.json").unlink()  # not finished
    calibrated = [s for s in list_basins(tmp_path)["settings"] if s["kind"] == "calibrated"]
    assert [s["path"] for s in calibrated] == [
        "creek/calibrations/2026-12-21-a/calibrated.json",
        "creek/calibrations/2026-12-22-b/calibrated.json",
    ]
    assert {s["basin"] for s in calibrated} == {"creek/config.json"}
    assert len(paths(tmp_path)) == 3
    monkeypatch.setattr(listing, "MAX_CALIBRATIONS", 1)
    assert paths(tmp_path)[1:] == ["creek/calibrations/2026-12-22-b/calibrated.json"]
    assert list_basins(tmp_path)["truncated"] is True


def test_a_calibration_folder_with_another_name(tmp_path):
    creek = write(tmp_path / "creek")
    calibrate(creek, "x", 1000).rename(tmp_path / "calibration")
    assert paths(tmp_path) == ["creek/config.json", "calibration/calibrated.json"]


def test_hidden_folders_and_links_are_not_followed(tmp_path):
    outside = write(tmp_path / "outside")
    root = tmp_path / "root"
    write(root / ".hidden")
    write(root / "seen")
    (root / "link").symlink_to(outside, target_is_directory=True)
    (root / "link.json").symlink_to(outside / "config.json")
    assert paths(root) == ["seen/config.json"]


def test_limits(tmp_path, monkeypatch):
    write(tmp_path / "1/2/3/4/5")
    assert len(paths(tmp_path)) == 1
    assert list_basins(tmp_path)["truncated"] is False
    write(tmp_path / "1/2/3/4/5/6")
    report = list_basins(tmp_path)
    assert (len(report["settings"]), report["truncated"]) == (1, True)
    shutil.rmtree(tmp_path / "1/2/3/4/5/6")

    write(tmp_path / "b")
    (tmp_path / "big.json").write_text(json.dumps(SETTINGS) + " " * listing.MAX_BYTES)
    assert len(paths(tmp_path)) == 2
    monkeypatch.setattr(listing, "MAX_ENTRIES", 1)
    report = list_basins(tmp_path)
    assert (len(report["settings"]), report["truncated"]) == (1, True)
    monkeypatch.setattr(listing, "MAX_ENTRIES", 200)
    monkeypatch.setattr(listing, "MAX_FOLDERS", 3)  # those near the top first
    report = list_basins(tmp_path)
    assert ([s["path"] for s in report["settings"]], report["truncated"]) == (
        ["b/config.json"],
        True,
    )


def test_the_command(tmp_path, capsys):
    write(tmp_path / "creek", grid_size=1)
    out = tmp_path / "list.json"
    assert cli.main(["list-basins", str(tmp_path), "-o", str(out)]) == 0
    data = json.loads(out.read_text())
    assert (data["format"], data["schema"], len(data["settings"])) == ("rffm-basins", 1, 1)
    assert (
        "basin: creek/config.json (The settings file has an unknown key" in capsys.readouterr().out
    )
    assert cli.main(["list-basins", str(tmp_path / "none")]) == 2
    assert cli.main(["list-basins", str(out)]) == 2
