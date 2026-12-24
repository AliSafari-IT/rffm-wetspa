"""The input check of a basin (issue #44)."""

import hashlib
import json
import math
import random
from datetime import datetime, timedelta

import pytest

from rffm_wetspa import cli
from rffm_wetspa.config import WetSpaConfig
from rffm_wetspa.synthetic import make_basin_folder

DAYS = 3653  # 2000-01-01 to 2009-12-31


class Basin:
    """A clean invented basin whose tables a test can spoil: ``rows[name][i][j]``."""

    def __init__(self, root):
        self.config = make_basin_folder(root, nsteps=30) / "run" / "wetspa.json"
        cfg = WetSpaConfig.load(self.config)
        self.paths = {"P": cfg.precip_file, "E": cfg.pet_file, "Q": cfg.obs_discharge_file}
        rnd = random.Random(1)
        self.rows = {"P": [], "E": [], "Q": []}
        for i in range(DAYS):
            t = datetime(2000, 1, 1) + timedelta(days=i)
            date = [t.year, t.month, t.day, 0]
            rain = rnd.expovariate(0.1) if rnd.random() < 0.3 else 0.0
            other = rain * rnd.uniform(0.5, 1.5)
            season = math.sin(2 * math.pi * i / 365.25)
            self.rows["P"].append([*date, round(rain, 2), round(other, 2)])
            self.rows["E"].append([*date, round(3 + 2 * season + rnd.uniform(-0.5, 0.5), 2)])
            self.rows["Q"].append([*date, round(5 + 2 * season + rnd.uniform(0, 1), 3)])
        self.out = root / "inspection.json"

    def write(self):
        for name, rows in self.rows.items():
            text = "\n".join(" ".join(map(str, r)) for r in rows)
            self.paths[name].write_text("year month day hour values\n" + text + "\n")

    def inspect(self, *options, write=True):
        if write:
            self.write()
        assert cli.main(["inspect", str(self.config), "-o", str(self.out), *options]) == 0
        return json.loads(self.out.read_text())

    def findings(self, *options):
        found = self.inspect(*options)["findings"]
        return [(f["severity"], f["code"], f["table"], f["station"]) for f in found]


@pytest.fixture
def basin(tmp_path):
    return Basin(tmp_path / "basin")


def _index(year, month, day):
    return (datetime(year, month, day) - datetime(2000, 1, 1)).days


def test_a_clean_basin_has_no_findings(basin):
    data = basin.inspect()
    assert data["findings"] == []
    assert (data["format"], data["schema"]) == ("rffm-inspection", 1)
    facts = data["basin"]
    assert (facts["start"], facts["end"]) == ("2000-01-01T00:00", "2009-12-31T00:00")
    assert (facts["steps"], facts["dt_hours"]) == (DAYS, 24)
    assert facts["stations"]["precipitation"] == 2 and facts["measured_flow"]
    assert facts["grid"]["cells"] > 0 and facts["grid"]["subbasins"] > 1
    ranges = {p["name"]: p for p in data["parameters"]}
    assert (ranges["k_run"]["lower"], ranges["k_run"]["upper"]) == (1.0, 8.0)
    assert "Neka" in ranges["k_run"]["range_source"]
    assert ranges["k_run"]["value"] == WetSpaConfig.load(basin.config).parameters.k_run
    assert sum(p["calibrated"] for p in data["parameters"]) == 6


def _missing_file(b):
    b.write()
    b.paths["E"].unlink()
    b.rows.pop("E")


def _missing_grid(b):
    (WetSpaConfig.load(b.config).grid_dir / "slope.asc").unlink()


def _unreadable(b):
    b.rows["P"][9][4] = "x"


def _fewer_columns(b):
    b.rows["P"][9].pop()


def _dates_missing(b):
    for rows in b.rows.values():
        del rows[100:103]


def _dates_repeated(b):
    b.rows["E"][50][:4] = b.rows["E"][49][:4]


def _dates_out_of_order(b):
    b.rows["P"][100][0] = 1999


def _periods_differ(b):
    b.rows["E"] = b.rows["E"][:-10]


def _rain_negative(b):
    b.rows["P"][10][5] = -3.0


def _flow_negative(b):
    b.rows["Q"][10][4] = -0.4


def _rain_missing(b):
    b.rows["P"][10][5] = "nan"


def _stations_equal(b):
    for r in b.rows["P"]:
        r[5] = r[4]


def _copied_table_in_two_years(b):  # as in project1, where only the second table was a copy
    for p, e in zip(b.rows["P"], b.rows["E"], strict=True):
        if p[0] >= 2008:
            p[5] = e[4]


def _no_flow(b):
    for r in b.rows["Q"]:
        r[4] = -999


@pytest.mark.parametrize(
    ("spoil", "code", "table", "station"),
    [
        (_missing_file, "missing_file", "evaporation", None),
        (_missing_grid, "missing_file", None, None),
        (_unreadable, "unreadable_table", "precipitation", None),
        (_fewer_columns, "unreadable_table", "precipitation", None),
        (_dates_missing, "dates_missing", "precipitation", None),
        (_dates_repeated, "dates_repeated", "evaporation", None),
        (_dates_out_of_order, "dates_out_of_order", "precipitation", None),
        (_periods_differ, "periods_differ", "evaporation", None),
        (_rain_negative, "values_negative", "precipitation", 2),
        (_flow_negative, "values_negative", "flow", 1),
        (_rain_missing, "values_missing", "precipitation", 2),
        (_stations_equal, "same_series", "precipitation", 2),
        (_copied_table_in_two_years, "same_series", "evaporation", 1),
        (_no_flow, "no_measured_flow", "flow", None),
    ],
)
def test_errors(basin, spoil, code, table, station):
    spoil(basin)
    assert ("error", code, table, station) in basin.findings()


def test_a_partial_copy_is_dated(basin):
    _copied_table_in_two_years(basin)
    (f,) = basin.inspect()["findings"]
    assert (f["start"], f["end"]) == ("2008-01-01T00:00", "2009-12-31T00:00")
    assert "rainfall station 2" in f["message"] and "2008 to 2009" in f["message"]


def test_flow_gaps(basin):
    for i in [5, *range(100, 120)]:
        basin.rows["Q"][i][4] = -999
    (f,) = basin.inspect()["findings"]
    assert (f["severity"], f["code"]) == ("warning", "flow_gaps")
    assert "at 21 time steps" in f["message"]
    assert (f["start"], f["end"]) == ("2000-04-10T00:00", "2000-04-29T00:00")


@pytest.mark.parametrize(
    ("name", "table", "days", "value", "expected"),
    [
        ("Q", "flow", 25, 4.2, True),
        ("Q", "flow", 15, 4.2, False),
        ("Q", "flow", 60, 0.0, False),  # a dry river
        ("P", "precipitation", 6, 4.2, True),
        ("P", "precipitation", 200, 0.0, False),  # a dry season
    ],
)
def test_the_same_value_for_many_days(basin, name, table, days, value, expected):
    for r in basin.rows[name][200 : 200 + days]:
        r[4] = value
    found = [f for f in basin.findings() if f[1] == "same_value_repeated"]
    assert found == ([("warning", "same_value_repeated", table, 1)] if expected else [])


def test_a_lasting_jump_in_flow(basin):
    for r in basin.rows["Q"][_index(2006, 1, 1) :]:
        r[4] *= 2
    (f,) = basin.inspect()["findings"]
    assert (f["severity"], f["code"], f["start"]) == ("warning", "flow_jump", "2006-01-01T00:00")
    assert "2.0 times as high" in f["message"]


def test_one_wet_year_is_not_a_jump(basin):
    for r in basin.rows["Q"][_index(2006, 1, 1) : _index(2007, 1, 1)]:
        r[4] *= 3
    assert basin.findings() == []


def test_the_validation_tables_are_checked_too(basin):
    cut = _index(2006, 1, 1)
    basin.write()
    for path in basin.paths.values():
        header, *lines = path.read_text().splitlines()
        path.write_text("\n".join([header, *lines[:cut]]) + "\n")
        second = path.with_name(path.stem + "_2" + path.suffix)
        second.write_text("\n".join([header, *lines[cut:]]) + "\n")
    data = basin.inspect("--validation-suffix", "_2", write=False)
    assert data["findings"] == [] and data["basin"]["steps"] == DAYS
    assert basin.inspect(write=False)["basin"]["steps"] == cut
    second.unlink()
    data = basin.inspect("--validation-suffix", "_2", write=False)
    assert [f["code"] for f in data["findings"]][0] == "missing_file"


def test_measured_values_only_as_monthly_values_when_asked(basin):
    basin.rows["Q"][3][4] = 7.654321
    data = basin.inspect()
    assert data["monthly"] is None
    text = basin.out.read_text()
    assert "7.654321" not in text
    # no list of numbers anywhere: every list holds objects or names
    lists = [v for part in (data, data["basin"]) for v in part.values() if isinstance(v, list)]
    assert all(isinstance(x, dict | str) for v in lists for x in v)

    monthly = basin.inspect("--monthly")["monthly"]
    assert len(monthly["months"]) == 120 and monthly["months"][0] == "2000-01"
    january = [r for r in basin.rows["P"][:31]]
    assert monthly["precipitation_mm"][0] == pytest.approx(
        sum(r[4] + r[5] for r in january) / 2, rel=1e-3
    )
    flow = sum(r[4] for r in basin.rows["Q"][:31]) / 31
    assert monthly["flow_m3s"][0] == pytest.approx(flow, rel=1e-3)
    assert "7.654321" not in basin.out.read_text()


def test_a_month_with_many_gaps_has_no_flow(basin):
    for i in range(10):
        basin.rows["Q"][i][4] = -999
    flow = basin.inspect("--monthly")["monthly"]["flow_m3s"]
    assert flow[0] is None and flow[1] is not None


def _hashes(folder):
    return {
        p: hashlib.sha256(p.read_bytes()).hexdigest()
        for p in folder.rglob("*")
        if p.is_file() and p.name != "inspection.json"
    }


def test_nothing_is_changed_and_no_folder_is_named(basin, tmp_path):
    basin.rows["P"][9][4] = "x"
    basin.write()
    before = _hashes(tmp_path)
    basin.inspect("--monthly", write=False)
    assert _hashes(tmp_path) == before
    assert str(tmp_path) not in basin.out.read_text()


def test_the_fingerprint_follows_the_data_not_the_folder(basin, tmp_path):
    first = basin.inspect()["fingerprint"]
    assert basin.inspect()["fingerprint"] == first
    moved = tmp_path / "moved"
    basin.out.unlink()
    (tmp_path / "basin").rename(moved)
    config = moved / "run" / "wetspa.json"
    out = tmp_path / "moved.json"
    assert cli.main(["inspect", str(config), "-o", str(out)]) == 0
    assert json.loads(out.read_text())["fingerprint"] == first
    q = WetSpaConfig.load(config).obs_discharge_file
    q.write_text(q.read_text().replace("2000 1 1 0 ", "2000 1 1 0 1", 1))
    assert cli.main(["inspect", str(config), "-o", str(out)]) == 0
    assert json.loads(out.read_text())["fingerprint"] != first
