"""Period summaries, daily volumes and cumulative errors."""
import numpy as np
import pandas as pd
import pytest

from nwsrfs_py.performance import Evaluation, Metric


def test_actual_months_apply_joint_coverage_and_keep_absent_periods():
    """Count valid pairs, missing grid positions, and entirely absent months."""
    dates = pd.to_datetime(["2020-01-01", "2020-01-02", "2020-01-03",
                            "2020-01-04", "2020-03-01"])
    data = pd.DataFrame({"gauge": [10., np.nan, 90., 20., 0.],
                         "model": [20., 900., np.nan, 20., 1.]}, index=dates)
    evaluation = Evaluation(data, "gauge", "model")
    result = evaluation.paired_summary(min_coverage=2 / 31)
    assert result.index.name == "month"
    assert result.index.tolist() == list(pd.date_range("2020-01-01", periods=3, freq="MS"))
    assert result["n"].tolist() == [2, 0, 1]
    assert result["n_expected"].tolist() == [31, 29, 31]
    np.testing.assert_allclose(result["coverage"], [2 / 31, 0, 1 / 31])
    np.testing.assert_allclose(result["mean_observed"], [15, np.nan, np.nan])
    np.testing.assert_allclose(result["mean_simulated"], [20, np.nan, np.nan])
    assert result.iloc[0]["pbias"] == pytest.approx(100 / 3)
    assert result.iloc[1:]["pbias"].isna().all()
    assert result.attrs["units"]["mean_observed"] is None
    assert result.attrs["units"]["pbias"] == "%"

    strict = evaluation.paired_summary()
    assert strict["mean_observed"].isna().all()
    np.testing.assert_array_equal(strict["n"], result["n"])
    relaxed = evaluation.paired_summary(min_coverage=0)
    assert relaxed.iloc[-1]["mean_observed"] == 0
    assert np.isnan(relaxed.iloc[-1]["pbias"])
    pd.testing.assert_frame_equal(evaluation.data, data)


def test_climatology_averages_actual_month_means_before_bias():
    """Give eligible months equal weight despite different numbers of pairs."""
    dates = pd.to_datetime(["2020-01-01", "2020-01-02", "2020-01-03",
                            "2021-01-01", "2022-01-01", "2022-01-02"])
    data = pd.DataFrame({"obs": [30., 30., 30., 10., 100., 200.],
                         "sim": [36., 36., 36., 8., 200., np.nan]}, index=dates)
    evaluation = Evaluation(data, "obs", "sim")
    original = evaluation.evaluate("month")
    result = evaluation.monthly_climatology(min_coverage=0, timestep="1D")
    assert result.index.tolist() == [10, 11, 12, 1, 2, 3, 4, 5, 6, 7, 8, 9]
    january = result.loc[1]
    assert january["mean_observed"] == pytest.approx(140 / 3)
    assert january["mean_simulated"] == pytest.approx(244 / 3)
    assert january["pbias"] == pytest.approx(100 * (244 - 140) / 140)
    assert january[["n", "n_used", "n_expected", "n_periods", "n_periods_expected"]].tolist() == [
        5, 5, 93, 3, 3,
    ]
    assert january["coverage"] == pytest.approx(5 / 93)
    assert result.loc[2, "n_periods"] == 0 and np.isnan(result.loc[2, "mean_observed"])
    assert result.loc[3, "n_periods_expected"] == 2
    assert result.loc[2, "coverage"] == 0

    # Only January 2020 passes this threshold. Ineligible months still count
    # toward coverage, while their pairs contribute neither mean.
    covered = evaluation.monthly_climatology(min_coverage=2 / 31, timestep="1D").loc[1]
    assert covered[["n", "n_used", "n_periods", "n_periods_expected"]].tolist() == [5, 3, 1, 3]
    assert covered["coverage"] == january["coverage"]
    assert covered["mean_observed"] == 30 and covered["mean_simulated"] == 36
    assert covered["pbias"] == 20
    assert original.loc[1, "mean_observed"] != january["mean_observed"]
    pd.testing.assert_frame_equal(evaluation.evaluate("month"), original)


def test_climatological_bias_is_missing_when_observed_mean_is_zero():
    """Retain a valid pooled zero mean without dividing by it."""
    dates = pd.to_datetime(["2020-01-01", "2021-01-01"])
    data = pd.DataFrame({"obs": [0., 0.], "sim": [0., 2.]}, index=dates)
    result = Evaluation(data, "obs", "sim").monthly_climatology(
        timestep="1D", min_coverage=0).loc[1]
    assert result["n_periods"] == 2
    assert result["mean_observed"] == 0 and result["mean_simulated"] == 1
    assert np.isnan(result["pbias"])


def test_water_year_summary_reuses_paired_means_and_counts():
    """Preserve existing annual evaluation and account for missing water years."""
    dates = pd.date_range("2019-10-01 03:00", "2020-09-30 21:00", freq="6h")
    dates = dates.append(pd.DatetimeIndex(["2021-10-01 03:00"]))
    data = pd.DataFrame({"obs": 3., "sim": 4.}, index=dates)
    data.iloc[0, 1] = np.nan
    data.iloc[-1] = [4., 8.]
    evaluation = Evaluation(data, "obs", "sim")
    scores = evaluation.evaluate("water_year", metrics=["pbias", "mae"])
    result = evaluation.paired_summary("water_year", min_coverage=0)
    assert result.index.name == "water_year"
    assert result.index.tolist() == [2020, 2021, 2022]
    assert result["n_expected"].tolist() == [366 * 4, 365 * 4, 365 * 4]
    assert result["n"].tolist() == [366 * 4 - 1, 0, 1]
    assert result.loc[2021, "coverage"] == 0
    assert result.loc[2021, ["mean_observed", "mean_simulated", "pbias"]].isna().all()
    columns = ["n", "mean_observed", "mean_simulated"]
    pd.testing.assert_frame_equal(result.loc[scores.index, columns], scores[columns])
    assert result.loc[2020, "pbias"] == pytest.approx(100 / 3)
    assert result.loc[2022, "pbias"] == 100
    # Across-period scores weight eligible period means, unlike the
    # period-of-record metric calculated over the native valid pairs.
    assert Metric(result["mean_observed"], result["mean_simulated"]).mae() == 2.5
    assert evaluation.evaluate(metrics="mae").iloc[0]["mae"] < 1.01
    pd.testing.assert_frame_equal(evaluation.evaluate("water_year", metrics=["pbias", "mae"]), scores)


@pytest.mark.parametrize("frequency, expected", [("h", 31 * 24 - 1), ("D", 31)])
def test_calendar_coverage_follows_local_boundaries_across_dst(frequency, expected):
    """Count fixed-hour and local calendar-day samples through spring DST."""
    dates = pd.date_range("2020-03-01", "2020-04-01", inclusive="left",
                          freq=frequency, tz="America/Los_Angeles")
    data = pd.DataFrame({"obs": 1., "sim": 2.}, index=dates)
    result = Evaluation(data, "obs", "sim").paired_summary()
    assert str(result.index.tz) == "America/Los_Angeles"
    assert result.iloc[0]["n_expected"] == result.iloc[0]["n"] == expected
    assert result.iloc[0]["coverage"] == 1


def test_summary_accepts_explicit_sampling_interval_and_validates_missing_cadence():
    """Allow documented grid overrides without silently counting off-grid values."""
    data = pd.DataFrame({"obs": [1., 2.], "sim": [1., 2.]},
                        index=pd.to_datetime(["2020-06-01", "2020-06-03"]))
    evaluation = Evaluation(data, "obs", "sim")
    assert evaluation.paired_summary(min_coverage=0).iloc[0]["n_expected"] == 15
    assert evaluation.paired_summary(timestep="1D", min_coverage=0).iloc[0]["n_expected"] == 30
    with pytest.raises(ValueError, match="regular grid"):
        evaluation.paired_summary(timestep="3D")
    with pytest.raises(ValueError, match="positive duration"):
        evaluation.paired_summary(timestep="0h")
    with pytest.raises(ValueError, match="coverage"):
        evaluation.paired_summary(min_coverage=np.nan)
    with pytest.raises(ValueError, match="period"):
        evaluation.paired_summary("month_day")

    singleton = Evaluation(data.iloc[:1], "obs", "sim")
    with pytest.raises(ValueError, match="single timestamp"):
        singleton.paired_summary()
    assert singleton.paired_summary(timestep="6h").iloc[0]["n_expected"] == 120


def test_empty_evaluation_preserves_summary_schemas():
    """Return correctly indexed empty periods and all twelve climatology labels."""
    evaluation = Evaluation(pd.DataFrame({"obs": [], "sim": []}, index=pd.DatetimeIndex([])),
                            "obs", "sim")
    for period in ("month", "water_year"):
        summary = evaluation.paired_summary(period)
        assert summary.empty and summary.index.name == period
        assert summary.columns.tolist() == ["n", "n_expected", "coverage", "mean_observed",
                                            "mean_simulated", "pbias"]
    annual_cycle = evaluation.monthly_climatology()
    assert len(annual_cycle) == 12
    assert (annual_cycle[["n", "n_expected", "n_used", "n_periods", "n_periods_expected"]] == 0).all().all()
    assert annual_cycle[["coverage", "mean_observed", "mean_simulated", "pbias"]].isna().all().all()


@pytest.mark.parametrize("nrkw1_evaluation", ["daily_flow", "adjustq"], indirect=True)
def test_from_run_summaries_use_existing_aligned_pairs(nrkw1_model, nrkw1_evaluation):
    """Retain aligned daily or observation-only AdjustQ pairs and verified units."""
    observations, evaluation = nrkw1_evaluation
    snapshot = evaluation.data
    result = evaluation.paired_summary(min_coverage=0)
    sample = snapshot.loc["2011-01"].dropna()
    assert result.loc["2011-01-01", "n"] == len(sample)
    assert result.loc["2011-01-01", "mean_observed"] == pytest.approx(sample["observed"].mean())
    assert result.loc["2011-01-01", "mean_simulated"] == pytest.approx(sample["simulated"].mean())
    expected = 31 if observations == "daily_flow" else 31 * 24 // nrkw1_model.dt_hours
    assert result.loc["2011-01-01", "n_expected"] == expected
    assert result.attrs["units"]["mean_observed"] == "cfs"
    pd.testing.assert_frame_equal(evaluation.data, snapshot)


@pytest.mark.parametrize(("unit", "scale"), [
    ("cfs-days", 1.0), ("acre-ft", 86400 / 43560), ("m3", 86400 * 0.028316846592),
])
def test_daily_volume_conversions_and_signed_cumulative_error(unit, scale):
    """Integrate constant daily rates and verify the signed error and metadata."""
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
    """Integrate daily cms values over 24- and 23-hour local days."""
    index = pd.date_range("2020-03-07", periods=3, freq="D", tz="America/Los_Angeles")
    data = pd.DataFrame({"obs": 2.0, "sim": 3.0}, index=index)
    result = Evaluation(data, "obs", "sim").cumulative_volume(
        flow_semantics="daily_mean", flow_unit="cms", volume_unit="m3")
    seconds = np.array([24, 23, 24]) * 3600
    np.testing.assert_allclose(result["observed_volume"], seconds * 2)
    np.testing.assert_allclose(result["cumulative_error"], seconds.cumsum())
    assert str(result.index.tz) == str(index.tz)


def test_daily_gaps_resume_totals_and_a_new_selection_restarts():
    """Preserve missing dates and resume from the last eligible daily totals."""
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
    """Integrate both midnight endpoints without counting the last endpoint as a day."""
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
    """Trim only outer partial days and count valid joint shifted-grid samples."""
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
    """Apply the joint sample mask to both windows sharing a midnight endpoint."""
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
    """Integrate daily instantaneous samples by trapezoids instead of daily sums."""
    dates = pd.date_range("2024-01-01", periods=3, freq="D")
    data = pd.DataFrame({"obs": [0., 10., 40.], "sim": [2., 16., 38.]}, index=dates)
    result = Evaluation(data, "obs", "sim").cumulative_volume(
        flow_semantics="instantaneous", flow_unit="cfs")
    np.testing.assert_allclose(result["observed_volume"], [5, 25])
    np.testing.assert_allclose(result["simulated_volume"], [9, 27])
    np.testing.assert_allclose(result["cumulative_error"], [4, 6])
    assert result["n_expected"].tolist() == [2, 2]


def test_instantaneous_record_shorter_than_one_day_has_no_daily_volumes():
    """Return an empty documented frame without assuming a singleton is a daily mean."""
    dates = pd.date_range("2024-01-01", periods=3, freq="6h")
    data = pd.DataFrame({"obs": 10., "sim": 5.}, index=dates)
    for size in (0, 1, 3):
        result = Evaluation(data.iloc[:size], "obs", "sim").cumulative_volume(
            flow_semantics="instantaneous", flow_unit="cfs")
        assert result.empty and result.index.name == "date"
        assert result.attrs["units"]["observed_volume"] == "cfs-days"


@pytest.mark.parametrize("nrkw1_evaluation", ["daily_flow", "adjustq"], indirect=True)
def test_run_evaluation_uses_the_aligned_volume_inputs(nrkw1_evaluation):
    """Use run-based means or observation-only AdjustQ pairs without realignment."""
    from nwsrfs_py._utils import _daily_mean

    observations, evaluation = nrkw1_evaluation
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
    """Validate units, temporal meaning, and date selection."""
    data = pd.DataFrame({"obs": 1., "sim": 2.},
                        index=pd.date_range("2024-01-01", periods=2, freq="D"))
    with pytest.raises(ValueError, match=message):
        Evaluation(data, "obs", "sim").cumulative_volume(**options)
