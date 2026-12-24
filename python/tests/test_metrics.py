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


def test_one_zero_flow_does_not_decide_log_nse():
    obs = [1.0 + 0.5 * (i % 7) for i in range(1000)]
    sim = [1.1 * v for v in obs]
    without = metrics.log_nse(sim, obs)
    sim[5] = 0.0
    assert metrics.log_nse(sim, obs) == pytest.approx(without, abs=0.15)
    assert metrics.log_nse(sim, obs, eps=1e-6) < without - 0.5


def test_log_nse_does_not_depend_on_the_unit():
    obs, sim = [0.0, 0.5, 0.9, 3.0], [0.1, 0.0, 1.2, 2.5]
    litres = metrics.log_nse([1000 * v for v in sim], [1000 * v for v in obs])
    assert litres == pytest.approx(metrics.log_nse(sim, obs))


def test_log_nse_without_any_flow_is_undefined():
    with pytest.raises(ValueError, match="constant"):
        metrics.log_nse([0.0, 1.0], [0.0, 0.0])


def test_constant_observations_are_rejected():
    with pytest.raises(ValueError, match="constant"):
        metrics.nse([1.0, 2.0], [3.0, 3.0])


def test_thesis_measures_perfect_fit():
    obs = [1.0, 3.0, 2.0, 8.0, 4.0]
    assert metrics.model_bias(obs, obs) == pytest.approx(0.0)
    assert metrics.modified_correlation(obs, obs) == pytest.approx(1.0)
    assert metrics.nse_high(obs, obs) == pytest.approx(1.0)
    assert metrics.aggregated_measure(obs, obs) == pytest.approx(1.0)
    assert metrics.am_category(1.0) == "excellent"


def test_aggregated_measure_matches_definition():
    obs = [1.0, 3.0, 2.0, 8.0, 4.0]
    sim = [1.5, 2.5, 2.5, 6.0, 4.5]
    expected = (
        metrics.modified_correlation(sim, obs)
        + metrics.nse(sim, obs)
        + 1
        - abs(metrics.model_bias(sim, obs))
    ) / 3
    assert metrics.aggregated_measure(sim, obs) == pytest.approx(expected)


def test_modified_correlation_penalises_wrong_variance():
    obs = [1.0, 3.0, 2.0, 8.0, 4.0]
    damped = [2.0 + 0.5 * (v - 2.0) for v in obs]  # perfectly correlated, half the spread
    assert metrics.correlation(damped, obs) == pytest.approx(1.0)
    assert metrics.modified_correlation(damped, obs) == pytest.approx(0.5)


def test_nse_high_weights_peaks():
    obs = [1.0, 1.0, 1.0, 10.0]
    miss_peak = [1.0, 1.0, 1.0, 7.0]
    miss_base = [1.0, 1.0, 4.0, 10.0]  # same squared error, at low flow
    assert metrics.nse(miss_peak, obs) == pytest.approx(metrics.nse(miss_base, obs))
    assert metrics.nse_high(miss_peak, obs) < metrics.nse_high(miss_base, obs)


@pytest.mark.parametrize(
    "am,cat",
    [(0.9, "excellent"), (0.8, "very good"), (0.6, "good"), (0.5, "poor"), (0.2, "very poor")],
)
def test_am_categories(am, cat):
    assert metrics.am_category(am) == cat


@pytest.mark.parametrize(
    "am,cat", [(0.85, "excellent"), (0.70, "very good"), (0.55, "good"), (0.40, "poor")]
)
def test_an_am_category_includes_its_lower_limit(am, cat):
    assert metrics.am_category(am) == cat


def test_durbin_watson():
    assert metrics.durbin_watson([1.0, -1.0] * 50) > 3.5  # negatively correlated
    assert metrics.durbin_watson([1.0] * 50 + [2.0] * 50) < 0.1  # strongly positive
