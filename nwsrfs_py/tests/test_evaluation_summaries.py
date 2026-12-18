"""Check paired calendar summaries, coverage, climatology, and evaluator compatibility."""

import numpy as np
import pandas as pd
import pytest

from nwsrfs_py.performance import Evaluation, Metric


def test_actual_months_apply_joint_coverage_and_keep_absent_periods():
    """Count valid pairs, missing grid positions, and entirely absent months.

    Returns
    -------
    None
    """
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
    """Give eligible months equal weight despite different numbers of pairs.

    Returns
    -------
    None
    """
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
    """Retain a valid pooled zero mean without dividing by it.

    Returns
    -------
    None
    """
    dates = pd.to_datetime(["2020-01-01", "2021-01-01"])
    data = pd.DataFrame({"obs": [0., 0.], "sim": [0., 2.]}, index=dates)
    result = Evaluation(data, "obs", "sim").monthly_climatology(
        timestep="1D", min_coverage=0).loc[1]
    assert result["n_periods"] == 2
    assert result["mean_observed"] == 0 and result["mean_simulated"] == 1
    assert np.isnan(result["pbias"])


def test_water_year_summary_reuses_paired_means_and_counts():
    """Preserve existing annual evaluation and account for missing water years.

    Returns
    -------
    None
    """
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
    """Count fixed-hour and local calendar-day samples through spring DST.

    Parameters
    ----------
    frequency : str
        Sampling interval of the test input.
    expected : int
        Full-period counts in March on that grid.

    Returns
    -------
    None
    """
    dates = pd.date_range("2020-03-01", "2020-04-01", inclusive="left",
                          freq=frequency, tz="America/Los_Angeles")
    data = pd.DataFrame({"obs": 1., "sim": 2.}, index=dates)
    result = Evaluation(data, "obs", "sim").paired_summary()
    assert str(result.index.tz) == "America/Los_Angeles"
    assert result.iloc[0]["n_expected"] == result.iloc[0]["n"] == expected
    assert result.iloc[0]["coverage"] == 1


def test_summary_accepts_explicit_sampling_interval_and_validates_missing_cadence():
    """Allow documented grid overrides without silently counting off-grid values.

    Returns
    -------
    None
    """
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
    """Return correctly indexed empty periods and all twelve climatology labels.

    Returns
    -------
    None
    """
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


@pytest.mark.parametrize("observations", ["daily_flow", "adjustq"])
def test_from_run_summaries_use_existing_aligned_pairs(nrkw1_model, observations):
    """Retain aligned daily or observation-only AdjustQ pairs and verified units.

    Parameters
    ----------
    nrkw1_model : NwsrfsRun
        Bundled run with daily and instantaneous observations.
    observations : str
        Evaluation observation pathway.

    Returns
    -------
    None
    """
    evaluation = nrkw1_model.evaluation(observations=observations)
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
