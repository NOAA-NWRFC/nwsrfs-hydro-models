"""Calendar membership and integration tests for grouped evaluation."""
import numpy as np
import pandas as pd
import pytest

from nwsrfspy.performance import Evaluation, Groupings, Metric


def frame(dates, obs=None, sim=None):
    n = len(dates)
    return pd.DataFrame(
        {"obs": np.arange(1, n + 1) if obs is None else obs,
         "sim": np.arange(1, n + 1) if sim is None else sim},
        index=pd.to_datetime(dates),
    )


def test_default_metrics_include_squared_pearson():
    data = frame(["2025-01-01", "2025-01-02", "2025-01-03"],
                 [1, 2, 3], [2, 4, 6])
    result = Evaluation(data, "obs", "sim").evaluate()
    assert result.columns.tolist() == [
        "n", "mean_observed", "mean_simulated", "pbias", "nse", "r2", "kge",
    ]
    assert result.loc["all", "r2"] == pytest.approx(1)
    assert result.loc["all", "nse"] == pytest.approx(-6)
    assert result.loc["all", "pbias"] == pytest.approx(100)


def test_water_year_evaluation():
    data = frame(["2025-09-29", "2025-09-30", "2025-10-01", "2026-09-30"],
                 [1, 2, 3, 5], [2, 2, 4, 5])
    result = Evaluation(data, "obs", "sim").evaluate("water_year", ["nse", "kge"])
    assert isinstance(result, pd.DataFrame)
    assert result.index.tolist() == [2025, 2026]
    assert result.index.name == "water_year"
    assert result.columns.tolist() == ["n", "mean_observed", "mean_simulated", "nse", "kge"]
    for year, subset in zip([2025, 2026], [data.iloc[:2], data.iloc[2:]]):
        fit = Metric(subset.obs, subset.sim)
        assert result.loc[year, "n"] == 2
        assert result.loc[year, "nse"] == pytest.approx(fit.nse())
        assert result.loc[year, "kge"] == pytest.approx(fit.kge(), nan_ok=True)


@pytest.mark.parametrize("grouping,positions", [
    ("period_of_record", {"all": [1, 2, 4, 5, 6]}),
    ("water_year", {2024: [1, 2], 2025: [4, 5, 6], 2026: []}),
])
def test_date_slice_membership_and_metrics(grouping, positions):
    data = frame([
        "2024-03-31 18:00", "2024-04-01 00:00", "2024-09-30 18:00",
        "2024-10-01 00:00", "2025-04-01 00:00", "2025-07-01 06:00",
        "2025-09-30 18:00", "2025-10-01 00:00",
    ], [999, 1, 3, 999, 10, 20, np.nan, 999], [0, 2, 3, 0, 8, 24, 100, 0])
    date_slice = ("04-01", "09-30")
    groups = dict(Groupings(data).groups(grouping, date_slice=date_slice))
    result = Evaluation(data, "obs", "sim").evaluate(
        grouping, ["rmse", "nse"], date_slice=date_slice)
    assert list(groups) == result.index.tolist() == list(positions)
    assert result.index.name == grouping
    for label, rows in positions.items():
        expected = data.iloc[rows]
        pd.testing.assert_frame_equal(groups[label], expected)
        pairs = expected.dropna()
        fit = Metric(pairs.obs, pairs.sim)
        assert result.loc[label, "n"] == len(pairs)
        for name in ("rmse", "nse"):
            assert result.loc[label, name] == pytest.approx(getattr(fit, name)(), nan_ok=True)
        assert result.loc[label, "mean_observed"] == pytest.approx(pairs.obs.mean(), nan_ok=True)
        assert result.loc[label, "mean_simulated"] == pytest.approx(pairs.sim.mean(), nan_ok=True)
    if grouping == "period_of_record":
        # Pool raw pairs: this differs from averaging the two water-year RMSEs.
        assert result.loc["all", "rmse"] == pytest.approx(np.sqrt(21 / 4))


def test_date_slice_calendar_year_wrap():
    data = frame([
        "2024-10-31", "2024-11-01", "2024-12-31", "2025-01-01",
        "2025-03-31", "2025-04-01", "2025-11-01", "2026-03-31",
    ])
    grouper = Groupings(data)
    date_slice = ("11-01", "03-31")
    pooled = dict(grouper.groups(date_slice=date_slice))
    pd.testing.assert_frame_equal(pooled["all"], data.iloc[[1, 2, 3, 4, 6, 7]])
    yearly = dict(grouper.groups("water_year", date_slice=date_slice))
    pd.testing.assert_frame_equal(yearly[2025], data.iloc[[1, 2, 3, 4]])
    pd.testing.assert_frame_equal(yearly[2026], data.iloc[[6, 7]])


def test_date_slice_preserves_water_year_boundaries():
    data = frame(["2024-09-14", "2024-09-15", "2024-09-30",
                  "2024-10-01", "2024-10-15", "2024-10-16"])
    groups = dict(Groupings(data).groups("water_year", date_slice=("09-15", "10-15")))
    assert list(groups) == [2024, 2025]
    pd.testing.assert_frame_equal(groups[2024], data.iloc[[1, 2]])
    pd.testing.assert_frame_equal(groups[2025], data.iloc[[3, 4]])


@pytest.mark.parametrize("date_slice,positions", [
    (("02-28", "03-01"), [0, 1, 2, 3, 4, 5, 6]),
    (("02-29", "02-29"), [3]),
    (("02-29", "03-01"), [1, 3, 4, 6]),
    (["03-01", "03-01"], [1, 4, 6]),
])
def test_date_slice_leap_day_and_single_day(date_slice, positions):
    data = frame(["2023-02-28", "2023-03-01", "2024-02-28", "2024-02-29",
                  "2024-03-01", "2025-02-28", "2025-03-01"])
    groups = dict(Groupings(data).groups(date_slice=date_slice))
    pd.testing.assert_frame_equal(groups["all"], data.iloc[positions])


def test_date_slice_timezone_sorting_and_copies():
    data = frame(["2025-09-30 23:59:59.999999999", "2025-10-01 00:00:00.000000000",
                  "2025-03-31 23:59:59.999999999", "2025-04-01 00:00:00.000000000"])
    data.index = data.index.tz_localize("America/Los_Angeles")
    expected = data.iloc[[3, 0]].copy()
    grouper = Groupings(data)
    data.iloc[:, :] = -1
    group = dict(grouper.groups(date_slice=("04-01", "09-30")))["all"]
    pd.testing.assert_frame_equal(group, expected)
    group.iloc[:, :] = -2
    repeated = dict(grouper.groups(date_slice=("04-01", "09-30")))["all"]
    pd.testing.assert_frame_equal(repeated, expected)


@pytest.mark.parametrize("grouping", ["period_of_record", "water_year"])
@pytest.mark.parametrize("date_slice", [None, ("01-01", "12-31"), ("10-01", "09-30")])
def test_date_slice_full_year_matches_default(grouping, date_slice):
    data = frame(pd.date_range("2023-09-30", "2025-10-01", freq="6h"))
    evaluator = Evaluation(data, "obs", "sim")
    pd.testing.assert_frame_equal(
        evaluator.evaluate(grouping, date_slice=date_slice), evaluator.evaluate(grouping))


@pytest.mark.parametrize("data", [frame([]), frame(["2025-01-01"])])
def test_date_slice_no_matching_records(data):
    evaluator = Evaluation(data, "obs", "sim")
    for grouping in ("period_of_record", "water_year"):
        result = evaluator.evaluate(grouping, date_slice=("04-01", "09-30"))
        assert len(result) == (1 if grouping == "period_of_record" else len(data))
        assert result.n.eq(0).all()
        assert result.drop(columns="n").isna().all().all()
        assert result.n.dtype == np.dtype("int64")


@pytest.mark.parametrize("date_slice", [
    "04-01", slice("04-01", "09-30"), (), ("04-01",),
    ("04-01", "09-30", "10-01"), {"04-01", "09-30"},
    (4, 9), (None, "09-30"), ("4-01", "09-30"), ("04-1", "09-30"),
    ("2025-04-01", "2025-09-30"), ("Apr", "Sep"),
    ("00-01", "09-30"), ("04-31", "09-30"), ("04-01", "09-31"),
    ("02-30", "09-30"), ("04-01", "13-01"),
])
def test_invalid_date_slices_even_on_empty_input(date_slice):
    data = frame([])
    for grouping in ("period_of_record", "water_year"):
        with pytest.raises(ValueError, match="date_slice"):
            list(Groupings(data).groups(grouping, date_slice=date_slice))
        with pytest.raises(ValueError, match="date_slice"):
            Evaluation(data, "obs", "sim").evaluate(grouping, date_slice=date_slice)


@pytest.mark.parametrize("grouping", ["month", "month_day", "rolling", "flow_quantile"])
def test_date_slice_rejects_unsupported_groupings(grouping):
    with pytest.raises(ValueError, match="date_slice is only supported"):
        Evaluation(frame([]), "obs", "sim").evaluate(grouping, date_slice=("04-01", "09-30"))


@pytest.mark.parametrize("grouping", ["period_of_record", "water_year"])
def test_date_slice_rejects_persistence(grouping):
    evaluator = Evaluation(frame(["2025-04-01", "2025-04-02"]), "obs", "sim")
    with pytest.raises(ValueError, match="cp"):
        evaluator.evaluate(grouping, "cp", date_slice=("04-01", "09-30"))


def test_month_order_and_pooling():
    data = frame(["2024-10-01", "2025-10-01", "2025-09-01", "2024-02-29"])
    groups = dict(Groupings(data).groups("month"))
    assert list(groups) == [10, 11, 12, 1, 2, 3, 4, 5, 6, 7, 8, 9]
    assert len(groups[10]) == 2
    assert len(groups[2]) == 1  # Monthly grouping keeps leap day.
    assert groups[11].empty


def test_daily_calendar_and_rolling_wrap():
    data = frame(["2023-12-31", "2024-01-01", "2024-02-28", "2024-02-29",
                  "2024-03-01", "2024-09-30", "2024-10-01", "2025-01-01"])
    groups = dict(Groupings(data).groups("month_day"))
    assert len(groups) == 365
    assert list(groups)[0] == "10-01"
    assert list(groups)[-1] == "09-30"
    assert "02-29" not in groups
    assert len(groups["01-01"]) == 2
    rolling = dict(Groupings(data).groups("rolling", window_days=2))
    assert rolling["01-01"].index.tolist() == data.index[[0, 1, 7]].tolist()
    assert rolling["03-01"].index.tolist() == data.index[[2, 4]].tolist()
    assert rolling["10-01"].index.tolist() == data.index[[5, 6]].tolist()
    one_day = dict(Groupings(data).groups("rolling", window_days=1))
    pd.testing.assert_frame_equal(one_day["01-01"], groups["01-01"])
    full = dict(Groupings(data).groups("rolling", window_days=365))
    assert all(len(group) == 7 for group in full.values())


def test_grouped_pbias_precision_and_rounding():
    data = frame(["2024-09-30", "2024-10-01"], [3, 3], [4, 2])
    evaluation = Evaluation(data, "obs", "sim")
    scores = evaluation.evaluate("water_year")
    np.testing.assert_allclose(scores["pbias"], [100 / 3, -100 / 3], rtol=1e-14)
    rounded = evaluation.evaluate(
        "water_year", metrics="pbias", metric_options={"pbias": {"dec": 2}})
    assert rounded["pbias"].tolist() == [33.33, -33.33]


def test_single_metric_missing_pairs_and_options():
    data = frame(["2025-10-01", "2025-10-02", "2025-10-03"],
                 [3, np.nan, 6], [4, 99, np.nan])
    result = Evaluation(data, "obs", "sim").evaluate(
        metrics="npbias", metric_options={"npbias": {"dec": None}})
    assert isinstance(result, pd.DataFrame)
    assert result.columns.tolist() == ["n", "mean_observed", "mean_simulated", "npbias"]
    assert result.loc["all", "n"] == 1
    assert result.loc["all", "npbias"] == pytest.approx(2 / 3)


def test_rolling_evaluates_raw_pairs():
    data = frame(["2024-10-01", "2024-10-02", "2025-10-01", "2025-10-03"],
                 [1, 2, 8, 100], [2, 1, 10, 1])
    result = Evaluation(data, "obs", "sim").evaluate(
        "rolling", ["nse"], window_days=2)
    assert result.loc["10-02", "n"] == 3
    assert result.loc["10-02", "nse"] == pytest.approx(Metric([1, 2, 8], [2, 1, 10]).nse())
    assert result.loc["11-01", "n"] == 0
    assert np.isnan(result.loc["11-01", "nse"])


def test_backward_window_includes_anchor_and_exactly_fifteen_days():
    dates = pd.date_range("2024-09-16", "2024-10-02").append(
        pd.date_range("2025-09-16", "2025-10-02")
    )
    data = frame(dates)
    groups = dict(Groupings(data).groups("rolling", window_days=15))
    expected = data.loc[
        ((data.index.month == 9) & (data.index.day >= 17))
        | ((data.index.month == 10) & (data.index.day == 1))
    ]
    assert len(expected) == 30
    pd.testing.assert_frame_equal(groups["10-01"], expected)


def test_empty_input():
    evaluator = Evaluation(frame([]), "obs", "sim")
    result = evaluator.evaluate("water_year", ["nse"])
    assert isinstance(result, pd.DataFrame)
    assert result.empty
    assert result.columns.tolist() == ["n", "mean_observed", "mean_simulated", "nse"]
    assert evaluator.evaluate().loc["all", "n"] == 0


def test_sorting_copy_and_timezone():
    data = frame(["2025-10-01", "2025-09-30"])
    data.index = data.index.tz_localize("America/Los_Angeles")
    grouping = Groupings(data)
    data.iloc[0, 0] = 100
    groups = dict(grouping.groups("water_year"))
    assert list(groups) == [2025, 2026]
    assert groups[2026].iloc[0].obs == 1
    assert str(groups[2025].index.tz) == "America/Los_Angeles"


@pytest.mark.parametrize("data,error", [
    (pd.DataFrame({"obs": [1]}), TypeError),
    (frame(["2025-01-01", "2025-01-01"]), ValueError),
    (frame([None]), ValueError),
])
def test_invalid_index(data, error):
    with pytest.raises(error):
        Groupings(data)


@pytest.mark.parametrize("kwargs", [
    {"grouping": "invalid"}, {"metrics": ["gof"]}, {"metrics": []},
    {"metrics": ["nse", "nse"]}, {"metrics": ["_valid"]},
    {"grouping": "month", "metrics": ["cp"]},
    {"grouping": "rolling", "window_days": 0},
    {"grouping": "rolling", "window_days": 366},
    {"grouping": "rolling", "window_days": 1.5},
    {"grouping": "rolling", "window_days": True},
    {"metric_options": {"rmse": {}}},
])
def test_invalid_evaluation_options(kwargs):
    evaluator = Evaluation(frame(["2025-01-01"]), "obs", "sim")
    with pytest.raises(ValueError):
        evaluator.evaluate(**kwargs)


def test_missing_column_and_invalid_metric_parameter():
    data = frame(["2025-01-01"])
    with pytest.raises(ValueError, match="column"):
        Evaluation(data, "missing", "sim")
    with pytest.raises(TypeError):
        Evaluation(data, "obs", "sim").evaluate(metric_options={"nse": {"unknown": 1}})


def test_flow_quantile_default_membership_and_evaluation():
    # Reverse chronological flow order to verify grouping preserves timestamps.
    obs = np.arange(100, -1, -1, dtype=float)
    data = frame(pd.date_range("2024-01-01", periods=101), obs, obs + 2)
    groups = dict(Groupings(data).groups("flow_quantile", flow_column="obs"))
    labels = ["q0-q50", "q50-q80", "q80-q90", "q90-q95", "q95-q100"]
    assert list(groups) == labels
    assert [len(group) for group in groups.values()] == [51, 30, 10, 5, 5]
    for group, (low, high) in zip(groups.values(), [(0, 50), (51, 80), (81, 90), (91, 95), (96, 100)]):
        pd.testing.assert_frame_equal(group, data.loc[data.obs.between(low, high)])
    combined = pd.concat(groups.values()).sort_index()
    pd.testing.assert_frame_equal(combined, data, check_freq=False)
    result = Evaluation(data, "obs", "sim").evaluate("flow_quantile", ["rmse", "me"])
    assert isinstance(result, pd.DataFrame)
    assert result.index.name == "flow_quantile"
    assert result.index.tolist() == labels
    assert result.columns.tolist() == ["n", "quantile_min", "quantile_max", "rmse", "me"]
    np.testing.assert_allclose(result[["rmse", "me"]], 2)


def test_flow_quantile_ties_and_custom_boundaries():
    data = frame(pd.date_range("2025-01-01", periods=4), [0, 0, 0, 10])
    groups = dict(Groupings(data).groups("flow_quantile", flow_column="obs",
                                        quantiles=[0, 25, 50, 75, 100]))
    assert [len(group) for group in groups.values()] == [3, 0, 0, 1]
    constant = data.assign(obs=1, sim=1)
    result = Evaluation(constant, "obs", "sim").evaluate("flow_quantile", ["me"])
    assert result.n.tolist() == [4, 0, 0, 0, 0]
    assert result.iloc[0]["me"] == 0
    assert result.iloc[1:]["me"].isna().all()
    # Linear interpolation places the 75th percentile at 2.5, above all zeros.
    assert groups["q50-q75"].empty


def test_flow_quantile_observations_define_thresholds_before_pair_removal():
    data = frame(pd.date_range("2024-02-27", periods=5),
                 [0, 10, 20, 30, np.nan], [np.nan, 10, 20, 30, 100])
    result = Evaluation(data, "obs", "sim").evaluate(
        "flow_quantile", ["me"], quantiles=[0, 50, 100])
    # Median of all observations is 15, not 20 from valid pairs only.
    groups = dict(Groupings(data).groups("flow_quantile", flow_column="obs",
                                        quantiles=[0, 50, 100]))
    assert groups["q50-q100"].obs.tolist() == [20, 30]
    assert pd.Timestamp("2024-02-29") in groups["q50-q100"].index
    assert result.n.tolist() == [1, 2]
    assert result.me.tolist() == [0, 0]


@pytest.mark.parametrize("obs", [[], [np.nan, np.nan]])
def test_flow_quantile_empty_data(obs):
    data = frame(pd.date_range("2025-01-01", periods=len(obs)), obs, obs)
    result = Evaluation(data, "obs", "sim").evaluate("flow_quantile", ["nse"])
    assert len(result) == 5
    assert result.n.eq(0).all()
    assert result.nse.isna().all()


@pytest.mark.parametrize("quantiles", [
    [], [0], [10, 100], [0, 90], [0, 80, 50, 100],
    [0, 50, 50, 100], [0, np.nan, 100], [0, np.inf, 100],
    [[0, 100]], [0, 101, 100],
])
def test_invalid_quantile_boundaries(quantiles):
    evaluator = Evaluation(frame([]), "obs", "sim")
    with pytest.raises(ValueError, match="quantiles"):
        evaluator.evaluate("flow_quantile", quantiles=quantiles)


def test_flow_quantile_rejects_invalid_column_and_persistence():
    data = frame(["2025-01-01"])
    for column in (None, "missing"):
        with pytest.raises(ValueError, match="flow_column"):
            list(Groupings(data).groups("flow_quantile", flow_column=column))
    with pytest.raises(ValueError, match="infinities"):
        list(Groupings(data.assign(obs=np.inf)).groups("flow_quantile", flow_column="obs"))
    with pytest.raises(ValueError, match="cp"):
        Evaluation(data, "obs", "sim").evaluate("flow_quantile", ["cp"])


@pytest.mark.parametrize("grouping,label,observed_mean,simulated_mean", [
    ("period_of_record", "all", 4, 6),
    ("water_year", 2025, 2, 4),
    ("month", 10, 4, 6),
    ("month_day", "10-01", 4, 6),
    ("rolling", "10-01", 4, 6),
])
def test_evaluation_means_use_only_valid_pairs(grouping, label, observed_mean, simulated_mean):
    data = frame(["2024-10-01 00:00", "2024-10-01 06:00",
                  "2024-10-01 12:00", "2025-10-01 00:00"],
                 [2, 100, np.nan, 6], [4, np.nan, 999, 8])
    result = Evaluation(data, "obs", "sim").evaluate(grouping, ["me"])
    assert result.loc[label, "mean_observed"] == observed_mean
    assert result.loc[label, "mean_simulated"] == simulated_mean
    assert "quantile_min" not in result.columns
    empty = result.n == 0
    assert result.loc[empty, ["mean_observed", "mean_simulated"]].isna().all().all()


def test_evaluation_empty_means_and_dtypes():
    for data in (frame([]), frame(["2025-01-01"], [2], [np.nan])):
        result = Evaluation(data, "obs", "sim").evaluate(metrics=["rmse"])
        assert result.loc["all", "n"] == 0
        assert result[["mean_observed", "mean_simulated"]].isna().all().all()
        assert result["mean_observed"].dtype == np.dtype("float64")
        assert result["mean_simulated"].dtype == np.dtype("float64")
        assert result.n.dtype == np.dtype("int64")


def test_quantile_range_columns_use_thresholds_not_group_extrema():
    data = frame(pd.date_range("2025-01-01", periods=4),
                 [0, 10, 20, 30], [np.nan, 11, 21, 31])
    result = Evaluation(data, "obs", "sim").evaluate(
        "flow_quantile", ["rmse"], quantiles=[0, 25, 50, 75, 100])
    np.testing.assert_allclose(result.quantile_min, [0, 7.5, 15, 22.5])
    np.testing.assert_allclose(result.quantile_max, [7.5, 15, 22.5, 30])
    assert result.n.tolist() == [0, 1, 1, 1]
    assert "mean_observed" not in result.columns
    constant = Evaluation(data.assign(obs=2), "obs", "sim").evaluate("flow_quantile")
    np.testing.assert_allclose(constant[["quantile_min", "quantile_max"]], 2)
    for missing in (data.iloc[:0], data.assign(obs=np.nan)):
        result = Evaluation(missing, "obs", "sim").evaluate("flow_quantile")
        assert result[["quantile_min", "quantile_max"]].isna().all().all()


@pytest.mark.parametrize('timezone', [None, 'America/Los_Angeles'])
def test_chronological_rolling_membership_and_metric_pairs(timezone):
    data = frame(['2023-12-31 18:00', '2024-01-01 00:00', '2024-01-01 18:00',
                  '2024-01-03 06:00'], [1, 2, np.nan, 4], [2, 4, 99, 5])
    if timezone:
        data.index = data.index.tz_localize(timezone)
    original = data.copy(deep=True)
    groups = list(Groupings(data).groups('rolling', rolling_mode='chronological', window_days=2))
    assert [len(group) for _, group in groups] == [1, 3, 2, 1]
    assert [day.day for day, _ in groups] == [31, 1, 2, 3]
    result = Evaluation(data, 'obs', 'sim').evaluate(
        'rolling', ['rmse', 'cp'], rolling_mode='chronological', window_days=2)
    assert isinstance(result.index, pd.DatetimeIndex)
    for label, group in groups:
        fit = Metric(group.obs, group.sim)
        assert result.loc[label, 'n'] == len(group.dropna())
        assert result.loc[label, 'rmse'] == pytest.approx(fit.rmse(), nan_ok=True)
        assert result.loc[label, 'cp'] == pytest.approx(fit.cp(), nan_ok=True)
    groups[0][1].iloc[0, 0] = -999
    pd.testing.assert_frame_equal(data, original)


def test_chronological_rolling_leap_days_gaps_and_dst():
    data = frame(['2024-02-28 00:00', '2024-02-29 00:00', '2024-03-01 00:00'])
    groups = dict(Groupings(data).groups('rolling', rolling_mode='chronological', window_days=2))
    assert len(groups) == 3
    assert groups[pd.Timestamp('2024-03-01')].index.tolist() == data.index[1:].tolist()
    gap = frame(['2024-01-01', '2024-01-04'])
    groups = list(Groupings(gap).groups('rolling', rolling_mode='chronological', window_days=1))
    assert [len(g) for _, g in groups] == [1, 0, 0, 1]
    dst = frame(pd.date_range('2024-03-09', '2024-03-12', freq='h', tz='America/Los_Angeles'))
    groups = dict(Groupings(dst).groups('rolling', rolling_mode='chronological', window_days=1))
    assert len(groups[pd.Timestamp('2024-03-10', tz=dst.index.tz)]) == 23
    assert len(groups[pd.Timestamp('2024-03-11', tz=dst.index.tz)]) == 24


def test_chronological_rolling_empty_and_invalid_options():
    empty = frame([])
    assert list(Groupings(empty).groups('rolling', rolling_mode='chronological')) == []
    result = Evaluation(empty, 'obs', 'sim').evaluate('rolling', rolling_mode='chronological')
    assert result.empty and isinstance(result.index, pd.DatetimeIndex)
    for options in ({'rolling_mode': 'other'}, {'grouping': 'month', 'rolling_mode': 'chronological'},
                    {'rolling_mode': 'chronological', 'window_days': 0},
                    {'rolling_mode': 'chronological', 'window_days': True},
                    {'rolling_mode': 'chronological', 'window_days': 366},
                    {'rolling_mode': 'chronological', 'date_slice': ('01-01', '02-01')}):
        with pytest.raises(ValueError):
            Evaluation(empty, 'obs', 'sim').evaluate(**{'grouping': 'rolling', **options})


def test_seasonal_rolling_remains_default():
    data = frame(['2023-01-01', '2024-01-01'])
    evaluator = Evaluation(data, 'obs', 'sim')
    pd.testing.assert_frame_equal(evaluator.evaluate('rolling'),
                                  evaluator.evaluate('rolling', rolling_mode='seasonal'))
