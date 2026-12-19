from pathlib import Path

from rffm_wetspa.legacy import import_project, parse_input_txt, parse_siminfo

PROJECT1_STYLE = """dt(h)
24
ki       Kg        K_ss    K_ep    g0      g_max   T0       k_snow   k_rain     k_run    P_max
1.54536  0.013061  1.01910 1.18232 8.66476 390.331 -1.00000 -1.00000 -1.00000   2.312699 500.00000
 
q_sub\t0
 
Surface runoff
1
1999\t1\t1\t0\t2009\t12\t31      0
 
Interflow
0
 
Groundwater-recharge
0
 
Soil moisture
2
1999\t1\t1\t0\t1999\t12\t31\t0
2000\t1\t1\t0\t2000\t12\t31\t0
 
Evapotranspiration
0
"""

FULLDIST_STYLE = """ Modeling_Time_Step(hr) 
  1.0000\t --> the modelling Time-Step in Hour
     Ki  Kg  K_ss  K_ep  G0  G_max  T0  K_Snow  K_rain  K_run  P_max  GWS_Exp
 1.0 0.001 1.0 1.0 10 100 0 2.5 0.01 1 25 1.2
nQ_sub=  0\t --> number of interested sub-catchments
No_sub-catchments
Interested periods for 'surface runoff' distribution:
    1
2005 1 1 0 2005 1 31 23
 
Interested periods for 'interflow' distribution:
    0
 
Interested periods for 'groundwater recharge' distribution:
    0
 
Interested periods for 'relative soil moisture' distribution:
    0
 
Interested periods for 'actual pET' distribution:
    0
 
"""


def test_project1_style_input(tmp_path: Path):
    (tmp_path / "input.txt").write_text(PROJECT1_STYLE)
    dt, p, maps = parse_input_txt(tmp_path / "input.txt")
    assert dt == 24
    assert p.kg == 0.013061 and p.p_max == 500.0
    assert p.gws_exp == 1.0  # not in the 11-parameter format: linear reservoir
    assert [m.variable for m in maps] == ["runoff", "moisture", "moisture"]
    assert maps[0].end.year == 2009


def test_fulldist_style_input(tmp_path: Path):
    (tmp_path / "input.txt").write_text(FULLDIST_STYLE)
    dt, p, maps = parse_input_txt(tmp_path / "input.txt")
    assert dt == 1 and p.gws_exp == 1.2 and p.snow
    assert len(maps) == 1 and maps[0].end.hour == 23


def test_siminfo(tmp_path: Path):
    (tmp_path / "SimInfo.txt").write_text(
        "help #catchment_01#\n name #Dender#\n#199901010000#\n#200012310000#\n"
        "#200101010000#\n#200212310000#\n #2#\n #OFF#\n #ON#\n"
    )
    info = parse_siminfo(tmp_path / "SimInfo.txt")
    assert info["name"] == "Dender" and info["choice"] == "2"


def test_import_project_case_insensitive(tmp_path: Path):
    inp = tmp_path / "Model" / "Input"
    inp.mkdir(parents=True)
    (tmp_path / "ArcView" / "Ascii").mkdir(parents=True)
    (inp / "input.txt").write_text(PROJECT1_STYLE)
    for name in ("P.txt", "pet.txt", "Q.txt"):
        (inp / name).write_text("year month day hour 1\n")
    cfg = import_project(tmp_path)
    assert cfg.grid_dir.name == "Ascii"
    assert cfg.pet_file.name == "pet.txt"
    assert cfg.obs_discharge_file.name == "Q.txt"
    assert cfg.routing == "outlet" and cfg.temp_file is None
