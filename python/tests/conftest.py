import pytest

from rffm_wetspa.runner import WetSpaError, find_executable


@pytest.fixture(scope="session")
def wetspa_bin():
    try:
        return find_executable()
    except WetSpaError:
        pytest.skip("wetspa executable not built (set RFFM_WETSPA_BIN)")
