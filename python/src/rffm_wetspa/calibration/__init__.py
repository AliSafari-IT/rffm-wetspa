"""Automatic calibration of WetSpa, semi- or fully distributed, with a choice of methods.

Choose the parameters and their ranges (:func:`parameter_specs`), an objective
(:class:`Objective`, including the Box-Cox + ARIMA error model of the thesis) and a method
(``gml`` as in PEST, ``dds``, ``sce``, ``de`` or ``lhs``); :func:`calibrate` runs one,
:func:`compare` runs several at the same budget so that they can be compared.
"""

from rffm_wetspa.calibration.analysis import Analysis, ParameterStatistics
from rffm_wetspa.calibration.calibrate import (
    CalibrationResult,
    SearchRun,
    SearchWatcher,
    WetSpaSimulator,
    calibrate,
    calibrated_config,
    check_budget,
    compare,
    comparison_table,
    planned_runs,
)
from rffm_wetspa.calibration.objectives import (
    OBJECTIVES,
    Objective,
    arima_disturbances,
    boxcox,
    boxcox_lambda,
    fit_ar,
)
from rffm_wetspa.calibration.optimizers import METHOD_NAMES, METHODS, minimize
from rffm_wetspa.calibration.parameters import (
    DEFAULT_PARAMETERS,
    DEFAULT_RANGES,
    ParameterSpec,
    default_ranges,
    narrow_ranges,
    parameter_specs,
)

__all__ = [
    "DEFAULT_PARAMETERS",
    "DEFAULT_RANGES",
    "default_ranges",
    "METHODS",
    "METHOD_NAMES",
    "OBJECTIVES",
    "Analysis",
    "CalibrationResult",
    "Objective",
    "ParameterSpec",
    "ParameterStatistics",
    "SearchRun",
    "SearchWatcher",
    "WetSpaSimulator",
    "arima_disturbances",
    "boxcox",
    "boxcox_lambda",
    "calibrate",
    "calibrated_config",
    "check_budget",
    "compare",
    "comparison_table",
    "fit_ar",
    "minimize",
    "narrow_ranges",
    "parameter_specs",
    "planned_runs",
]
