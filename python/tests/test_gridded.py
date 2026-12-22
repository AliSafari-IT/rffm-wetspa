"""Gridded forcing (#7): the model on forcing grids instead of station tables."""

import json

import pytest
from pydantic import ValidationError

from rffm_wetspa import WetSpaError, read_grid, run
from rffm_wetspa.config import WetSpaConfig
from rffm_wetspa.gridded import header_path, join_gridded, read_header, write_gridded
from rffm_wetspa.reference import run_reference
from rffm_wetspa.synthetic import make_basin
from rffm_wetspa.workflow import prepare_inputs, read_table

XLL, YLL, CELL = 150000.0, 200000.0, 100.0  # of the synthetic basin
NROWS, NCOLS = 18, 24


def _stations(path):
    """The values of a station table, one list per time step."""
    return [[float(v) for v in row.split()[4:]] for row in read_table(path).rows]


def _painted(table, thiessen, out):
    """The station table as a grid on the model cells, each cell with its station's value."""
    codes = read_grid(thiessen).values
    bands = (
        [[v[int(c) - 1] if c > 0 else -9999.0 for c in row] for row in codes]
        for v in _stations(table)
    )
    return write_gridded(out, bands, XLL, YLL, CELL)


def _dates_only(table, out):
    rows = ["\t".join(r.split()[:4]) for r in read_table(table).rows]
    out.write_text("\n".join(["year month day hour", *rows]) + "\n")
    return out


def _columns(result):
    return {**result.discharge.columns, **{f"b_{k}": v for k, v in result.balance.columns.items()}}


@pytest.mark.parametrize("model,layout", [("distributed", "nested"), ("semi", "parallel")])
def test_same_as_stations(tmp_path, wetspa_bin, model, layout):
    """Grids that repeat the Thiessen stations give the station run, without the
    Thiessen grids, the PET and temperature tables or values in the P table."""
    basin = make_basin(tmp_path, nsteps=150, snow=True, layout=layout)
    cfg, g = basin.config.model_copy(update={"model": model}), basin.config.grid_dir
    station = run(cfg.model_copy(update={"output_dir": tmp_path / "s"}), executable=wetspa_bin)

    grids = {
        "precip_grid_file": _painted(cfg.precip_file, g / "thiessen_p.asc", tmp_path / "P.bsq"),
        "pet_grid_file": _painted(cfg.pet_file, g / "thiessen_e.asc", tmp_path / "PET.bsq"),
        "temp_grid_file": _painted(cfg.temp_file, g / "thiessen_t.asc", tmp_path / "T.bsq"),
        "precip_file": _dates_only(cfg.precip_file, tmp_path / "steps.txt"),
        "pet_file": None,
        "temp_file": None,
        "output_dir": tmp_path / "g",
    }
    for name in "pet":
        (g / f"thiessen_{name}.asc").unlink()
    gridded = run(cfg.model_copy(update=grids), executable=wetspa_bin)

    want, got = _columns(station), _columns(gridded)
    assert set(want) == set(got)
    for name in want:  # equal but for the 32-bit floats of the grids
        assert got[name] == pytest.approx(want[name], rel=1e-5, abs=1e-6), name


def test_coarse_grid_places_rain(tmp_path, wetspa_bin):
    """A 2 x 2 grid of 1.2 km cells, not aligned with the model rows: every model cell
    takes the forcing cell its centre lies in, north row first."""
    basin = make_basin(tmp_path, nsteps=10)
    rain = [[1.0, 2.0], [3.0, 4.0]]
    # lower edge 40 m below the 10th row from the south, so rows 1-8 lie in the north row
    path = write_gridded(tmp_path / "P.bsq", [rain] * 10, XLL, YLL + 960.0 - 1200.0, 1200.0)
    cfg = basin.config.model_copy(update={"maps": [], "precip_grid_file": path})
    ws = read_grid(cfg.grid_dir / "watershed.asc").values
    cells = [(r, c) for r in range(NROWS) for c in range(NCOLS) if ws[r][c] > 0]
    expected = [
        rain[0 if YLL + (NROWS - r - 0.5) * CELL > YLL + 960.0 else 1][0 if c < 12 else 1]
        for r, c in cells
    ]
    for model in ("distributed", "semi"):
        out = tmp_path / model
        res = run(cfg.model_copy(update={"model": model, "output_dir": out}), executable=wetspa_bin)
        assert res.summary["cells"] == len(cells)
        assert res.discharge["rain_mm"] == pytest.approx([sum(expected) / len(cells)] * 10)


def _bad(cfg, exe, match, **update):
    with pytest.raises(WetSpaError, match=match):
        run(cfg.model_copy(update=update), executable=exe)


def test_errors(tmp_path, wetspa_bin):
    basin = make_basin(tmp_path, nsteps=5)
    cfg = basin.config.model_copy(update={"maps": []})

    def grid(name, bands=5, value=1.0, x=XLL, edit=None):
        band = [[1.0] * NCOLS for _ in range(NROWS)]
        band[9][4] = value
        path = write_gridded(tmp_path / name, [band] * bands, x, YLL, CELL)
        if edit:
            hdr = header_path(path)
            hdr.write_text(hdr.read_text().replace(*edit))
        return path

    def bad(match, path, key="precip_grid_file"):
        _bad(cfg, wetspa_bin, match, **{key: path})

    bad("not found", tmp_path / "none.bsq")
    bad("6 bands, the precipitation table has 5", grid("n.bsq", bands=6))
    bad("no value in band 1, row 10, column 5", grid("v.bsq", value=-9999.0))
    bad("no value in band 1, row 10, column 5", grid("nan.bsq", value=float("nan")))
    bad("negative value in band 1, row 10, column 5", grid("neg.bsq", value=-1.0))
    bad("negative value", grid("negpet.bsq", value=-1.0), key="pet_grid_file")
    bad("outside the forcing grid", grid("x.bsq", x=XLL + 1000.0))
    bad("LAYOUT BSQ", grid("bil.bsq", edit=("LAYOUT BSQ", "LAYOUT BIL")))
    bad("little-endian", grid("big.bsq", edit=("BYTEORDER I", "BYTEORDER M")))
    bad("incomplete file", grid("cut.bsq", edit=("NBANDS 5", "NBANDS 7")))
    bad("ULXMAP", grid("place.bsq", edit=("ULXMAP", "XMAP")))
    path = grid("h.bsq")
    header_path(path).unlink()
    bad("header of .* not found", path)


def test_config(tmp_path):
    base = {"grid_dir": "grids", "precip_file": "P.txt"}
    with pytest.raises(ValidationError, match="pet_file or pet_grid_file"):
        WetSpaConfig(**base)
    with pytest.raises(ValidationError, match="legacy_compat"):
        WetSpaConfig(**base, pet_file="E.txt", precip_grid_file="P.bsq", legacy_compat=True)
    grids = {"pet_grid_file": "E.bsq", "temp_grid_file": "T.bsq"}
    (tmp_path / "wetspa.json").write_text(
        json.dumps({**base, **grids, "parameters": {"k_snow": 2.0}})
    )
    cfg = WetSpaConfig.load(tmp_path / "wetspa.json")
    assert cfg.pet_grid_file == tmp_path / "E.bsq"
    nml = cfg.to_namelist()
    assert f"temp_grid_file = '{tmp_path / 'T.bsq'}'" in nml and "precip_grid_file" not in nml


def test_join_periods(tmp_path):
    """calibrate-basin joins the grids of the two periods as it joins the tables."""
    basin = make_basin(tmp_path / "a", nsteps=30)
    cfg = basin.config
    header, *rows = cfg.precip_file.read_text().splitlines()
    update = {}
    for key in ("precip_file", "pet_file", "obs_discharge_file"):
        path = getattr(cfg, key)
        header, *rows = path.read_text().splitlines()
        path.write_text("\n".join([header, *rows[:20]]) + "\n")
        path.with_name(path.stem + "_2.txt").write_text("\n".join([header, *rows[20:]]) + "\n")
    bands = [[[float(t), t + 0.5]] for t in range(30)]
    first = write_gridded(tmp_path / "a" / "P.bsq", bands[:20], XLL, YLL, 2400.0)
    second = write_gridded(tmp_path / "a" / "P_2.bsq", bands[20:], XLL, YLL, 2400.0)
    update["precip_grid_file"] = first
    new, _, _ = prepare_inputs(cfg.model_copy(update=update), "_2", tmp_path / "in", 0)
    assert new.precip_grid_file == tmp_path / "in" / "P.bsq"
    assert read_header(new.precip_grid_file)["NBANDS"] == "30"
    whole = write_gridded(tmp_path / "whole.bsq", bands, XLL, YLL, 2400.0)
    assert new.precip_grid_file.read_bytes() == whole.read_bytes()
    assert read_header(new.precip_grid_file) == read_header(whole)

    with pytest.raises(ValueError, match="20 bands"):
        join_gridded(first, second, tmp_path / "x.bsq", 19)
    moved = write_gridded(tmp_path / "moved.bsq", bands[20:], XLL + 1, YLL, 2400.0)
    with pytest.raises(ValueError, match="ULXMAP differ"):
        join_gridded(first, moved, tmp_path / "x.bsq", 20)


def test_reference_records_grids(tmp_path, wetspa_bin):
    basin = make_basin(tmp_path, nsteps=60)
    write_gridded(tmp_path / "P.bsq", [[[1.0]]] * 60, XLL, YLL, 2400.0)
    cfg = basin.config.model_copy(update={"precip_grid_file": tmp_path / "P.bsq", "maps": []})
    cfg.save(tmp_path / "config.json")
    ref = run_reference(tmp_path / "config.json", executable=wetspa_bin)
    text = json.dumps(ref, default=str)
    assert "P.bsq" in text and "P.hdr" in text
