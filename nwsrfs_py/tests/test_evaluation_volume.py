"""Verify paired daily integration, units, boundary samples, and cumulative gaps."""

import numpy as np
import pandas as pd
import pytest

from nwsrfs_py.performance import Evaluation


@pytest.mark.parametrize(("unit", "scale"), [
    ("cfs-days", 1.0), ("acre-ft", 86400 / 43560), ("m3", 86400 * 0.028316846592),
])
def test_daily_volume_conversions_and_signed_cumulative_error(unit, scale):
    """Integrate constant daily rates and verify the signed error and metadata.

    Parameters
    ----------
    unit : str
        Requested volume unit.
    scale : float
        Expected conversion multiplier from cfs-days.

    Returns
    -------
    None
    """
    index = pd.date_range("2024-02-28", periods=3, freq="D")
    data = pd.DataFrame({"gauge": [10., 20., 5.], "sim": [6., 26., 10.]}, index=index)
    evaluation = Evaluation(data, "gauge", "sim")
    result = evaluation.cumulative_volume(
        flow_semantics="daily_mean", flow_unit="cfs", volume_unit=unit)
    pd.testing.assert_index_equal(result.index, index.rename("date"))
    np.testing.assert_allclose(result["observed_volume"], np.array([10., 20., 5.]) * scale)
    np.testing.assert_allclose(result["simulated_volume"], np.array([6., 26., 10.]) * scale)
    np.testing.assert_allclose(result["volume_error"], np.array([-4., 6., 5.]) * scale)
    np.testing.assert_allclose(result["cumulative_error"], np.array([-4., 2., 7.]) * scale)
    np.testing.assert_allclose(result["cumulative_observed"], np.array([10., 30., 35.]) * scale)
    np.testing.assert_allclose(result["cumulative_simulated"], np.array([6., 32., 42.]) * scale)
    assert result[["n", "n_expected", "coverage"]].eq(1).all().all()
    assert result.attrs["units"]["cumulative_error"] == unit
    pd.testing.assert_frame_equal(evaluation.data, data)


def test_daily_means_use_elapsed_calendar_day_length():
    """Integrate daily cms values over 24- and 23-hour local days.

    Returns
    -------
    None
    """
    index = pd.date_range("2020-03-07", periods=3, freq="D", tz="America/Los_Angeles")
    data = pd.DataFrame({"obs": 2.0, "sim": 3.0}, index=index)
    result = Evaluation(data, "obs", "sim").cumulative_volume(
        flow_semantics="daily_mean", flow_unit="cms", volume_unit="m3")
    seconds = np.array([24, 23, 24]) * 3600
    np.testing.assert_allclose(result["observed_volume"], seconds * 2)
    np.testing.assert_allclose(result["cumulative_error"], seconds.cumsum())
    assert str(result.index.tz) == str(index.tz)


def test_daily_gaps_resume_totals_and_a_new_selection_restarts():
    """Preserve missing dates and resume from the last eligible daily totals.

    Returns
    -------
    None
    """
    dates = pd.to_datetime(["2020-01-01", "2020-01-03", "2020-01-04", "2020-01-05"])
    data = pd.DataFrame({"obs": [2., np.nan, 5., 6.], "sim": [3., 100., 4., 8.]}, index=dates)
    evaluation = Evaluation(data, "obs", "sim")
    options = dict(flow_semantics="daily_mean", flow_unit="cfs")
    result = evaluation.cumulative_volume(**options)
    assert result["n"].tolist() == [1, 0, 0, 1, 1]
    assert result["coverage"].tolist() == [1, 0, 0, 1, 1]
    assert result["n_expected"].tolist() == [1] * 5
    assert result.loc["2020-01-02":"2020-01-03", ["observed_volume", "simulated_volume"]].isna().all().all()
    assert result.loc["2020-01-04", "volume_error"] == -1
    np.testing.assert_allclose(result["cumulative_observed"], [2, np.nan, np.nan, 7, 13])
    np.testing.assert_allclose(result["cumulative_simulated"], [3, np.nan, np.nan, 7, 15])
    np.testing.assert_allclose(result["cumulative_error"], [1, np.nan, np.nan, 0, 2])
    later = evaluation.cumulative_volume(time_slice=slice("2020-01-04", "2020-01-05"), **options)
    assert later["cumulative_error"].tolist() == [-1, 1]
    assert later["cumulative_simulated"].tolist() == [4, 12]


def test_instantaneous_midnight_weights_and_boundary_selection():
    """Integrate both midnight endpoints without counting the last endpoint as a day.

    Returns
    -------
    None
    """
    index = pd.date_range("2020-01-01", periods=9, freq="6h")
    observed = [0., 10., 20., 30., 80., 30., 20., 10., 0.]
    data = pd.DataFrame({"obs": observed, "sim": np.array(observed) + 2}, index=index)
    evaluation = Evaluation(data, "obs", "sim")
    options = dict(flow_semantics="instantaneous", flow_unit="cfs")
    result = evaluation.cumulative_volume(**options)
    assert result.index.tolist() == list(pd.to_datetime(["2020-01-01", "2020-01-02"]))
    np.testing.assert_allclose(result["observed_volume"], [25, 25])
    np.testing.assert_allclose(result["simulated_volume"], [27, 27])
    np.testing.assert_allclose(result["cumulative_error"], [2, 4])
    assert result["n"].tolist() == result["n_expected"].tolist() == [5, 5]
    day = evaluation.cumulative_volume(time_slice=slice("2020-01-02", "2020-01-02"), **options)
    assert day["observed_volume"].tolist() == [25]
    assert day["cumulative_error"].tolist() == [2]
    pd.testing.assert_frame_equal(evaluation.data, data)


def test_instantaneous_shifted_grid_keeps_inner_missing_intervals():
    """Trim only outer partial days and count valid joint shifted-grid samples.

    Returns
    -------
    None
    """
    index = pd.date_range("2020-01-01 07:00", "2020-01-06 07:00", freq="6h")
    data = pd.DataFrame({"obs": 10., "sim": 8.}, index=index)
    data = data.drop(pd.Timestamp("2020-01-03 07:00"))
    data.loc["2020-01-04 13:00", "sim"] = np.nan
    evaluation = Evaluation(data, "obs", "sim")
    result = evaluation.cumulative_volume(flow_semantics="instantaneous", flow_unit="cfs")
    assert result.index.tolist() == list(pd.date_range("2020-01-02", "2020-01-05"))
    assert result["n"].tolist() == [4, 3, 3, 4]
    assert result["n_expected"].tolist() == [4, 4, 4, 4]
    assert result["coverage"].tolist() == [1, 0.75, 0.75, 1]
    np.testing.assert_allclose(result["observed_volume"], [10, np.nan, np.nan, 10])
    np.testing.assert_allclose(result["cumulative_error"], [-2, np.nan, np.nan, -4])


def test_missing_midnight_pair_affects_both_adjacent_days():
    """Apply the joint sample mask to both windows sharing a midnight endpoint.

    Returns
    -------
    None
    """
    dates = pd.date_range("2024-01-01", periods=13, freq="6h")
    data = pd.DataFrame({"obs": 6., "sim": 10.}, index=dates)
    data.loc[pd.Timestamp("2024-01-02"), "obs"] = np.nan
    result = Evaluation(data, "obs", "sim").cumulative_volume(
        flow_semantics="instantaneous", flow_unit="cfs")
    assert result["n"].tolist() == [4, 4, 5]
    assert result["coverage"].tolist() == [0.8, 0.8, 1]
    np.testing.assert_allclose(result["cumulative_observed"], [np.nan, np.nan, 6])
    np.testing.assert_allclose(result["cumulative_error"], [np.nan, np.nan, 4])
    assert result.iloc[-1]["volume_error"] == 4


def test_24_hour_instantaneous_integration_uses_both_endpoints():
    """Integrate daily instantaneous samples by trapezoids instead of daily sums.

    Returns
    -------
    None
    """
    dates = pd.date_range("2024-01-01", periods=3, freq="D")
    data = pd.DataFrame({"obs": [0., 10., 40.], "sim": [2., 16., 38.]}, index=dates)
    result = Evaluation(data, "obs", "sim").cumulative_volume(
        flow_semantics="instantaneous", flow_unit="cfs")
    np.testing.assert_allclose(result["observed_volume"], [5, 25])
    np.testing.assert_allclose(result["simulated_volume"], [9, 27])
    np.testing.assert_allclose(result["cumulative_error"], [4, 6])
    assert result["n_expected"].tolist() == [2, 2]


def test_instantaneous_record_shorter_than_one_day_has_no_daily_volumes():
    """Return an empty documented frame without assuming a singleton is a daily mean.

    Returns
    -------
    None
    """
    dates = pd.date_range("2024-01-01", periods=3, freq="6h")
    data = pd.DataFrame({"obs": 10., "sim": 5.}, index=dates)
    for size in (0, 1, 3):
        result = Evaluation(data.iloc[:size], "obs", "sim").cumulative_volume(
            flow_semantics="instantaneous", flow_unit="cfs")
        assert result.empty and result.index.name == "date"
        assert result.attrs["units"]["observed_volume"] == "cfs-days"


@pytest.mark.parametrize("observations", ["daily_flow", "adjustq"])
def test_run_evaluation_uses_the_aligned_volume_inputs(nrkw1_model, observations):
    """Use run-based means or observation-only AdjustQ pairs without realignment.

    Parameters
    ----------
    nrkw1_model : NwsrfsRun
        Bundled model with daily and instantaneous observations.
    observations : str
        Existing evaluation observation pathway.

    Returns
    -------
    None
    """
    from nwsrfs_py._utils import _daily_mean

    evaluation = nrkw1_model.evaluation(observations=observations)
    dates = slice("2011-01-01", "2011-01-03")
    snapshot = evaluation.data
    result = evaluation.cumulative_volume(time_slice=dates)
    paired = snapshot.where(snapshot.notna().all(axis=1), axis=0)
    expected = (paired if observations == "daily_flow" else _daily_mean(paired)).loc[dates]
    np.testing.assert_allclose(result["observed_volume"], expected["observed"])
    np.testing.assert_allclose(result["simulated_volume"], expected["simulated"])
    pd.testing.assert_frame_equal(evaluation.data, snapshot)
    with pytest.raises(ValueError, match="match the run evaluation"):
        evaluation.cumulative_volume(flow_unit="cms")


@pytest.mark.parametrize(("options", "message"), [
    ({}, "flow_semantics"),
    ({"flow_semantics": "daily_mean"}, "flow_unit"),
    ({"flow_semantics": "daily_mean", "flow_unit": "cfs", "timestep": "6h"}, "only.*instantaneous"),
    ({"flow_semantics": "daily_mean", "flow_unit": "cfs", "time_slice": ("2024-01-01",)}, "time_slice"),
    ({"volume_unit": "cms"}, "volume_unit"),
])
def test_cumulative_rejects_ambiguous_or_invalid_inputs(options, message):
    """Validate units, temporal meaning, and date selection.

    Parameters
    ----------
    options : dict
        Invalid request for a directly constructed evaluator.
    message : str
        Expected diagnostic pattern.

    Returns
    -------
    None
    """
    data = pd.DataFrame({"obs": 1., "sim": 2.},
                        index=pd.date_range("2024-01-01", periods=2, freq="D"))
    with pytest.raises(ValueError, match=message):
        Evaluation(data, "obs", "sim").cumulative_volume(**options)
