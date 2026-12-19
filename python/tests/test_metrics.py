import math

import pytest

from rffm_wetspa import metrics


def test_perfect_fit():
    obs = [1.0, 2.0, 4.0, 3.0]
    assert metrics.nse(obs, obs) == pytest.approx(1.0)
    assert metrics.kge(obs, obs) == pytest.approx(1.0)
    assert metrics.pbias(obs, obs) == pytest.approx(0.0)
    assert metrics.rmse(obs, obs) == pytest.approx(0.0)


def test_mean_prediction_has_zero_nse_and_bias_sign():
    obs = [1.0, 2.0, 3.0]
    assert metrics.nse([2.0, 2.0, 2.0], obs) == pytest.approx(0.0)
    assert metrics.pbias([2.0, 3.0, 4.0], obs) > 0


def test_missing_values_are_skipped():
    s = metrics.summary([1.0, 2.0, 9.0, 3.0], [1.0, 2.0, -999.0, math.nan])
    assert s["nse"] == pytest.approx(1.0)
    with pytest.raises(ValueError):
        metrics.nse([1.0], [1.0, 2.0])


def test_log_nse_handles_flows_below_one():
    obs = [0.2, 0.5, 0.9, 0.3]
    assert metrics.log_nse(obs, obs) == pytest.approx(1.0)


def test_constant_observations_are_rejected():
    with pytest.raises(ValueError, match="constant"):
        metrics.nse([1.0, 2.0], [3.0, 3.0])
