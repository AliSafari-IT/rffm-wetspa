"""Python interface to the WetSpa distributed hydrological model (RFFM edition)."""

from rffm_wetspa.config import MapRequest, Parameters, WetSpaConfig
from rffm_wetspa.results import Grid, TimeSeries, read_grid, read_timeseries
from rffm_wetspa.runner import RunResult, WetSpaError, find_executable, run

__version__ = "2.0.0"

__all__ = [
    "Grid",
    "MapRequest",
    "Parameters",
    "RunResult",
    "TimeSeries",
    "WetSpaConfig",
    "WetSpaError",
    "find_executable",
    "read_grid",
    "read_timeseries",
    "run",
]
