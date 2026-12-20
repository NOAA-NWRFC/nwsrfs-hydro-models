"""Daily aggregation and nearest-observation sampling."""
import numpy as np
import pandas as pd
import pytest

from nwsrfs_py import _utils
from nwsrfs_py._utils import _daily_mean as daily_mean
from nwsrfs_py.adjustq import AdjustQ


# _daily_mean integrates ramps across supported timesteps and preserves frame metadata.
@pytest.mark.parametrize("dt_hours, phase, timezone", [
    (hours, phase, None) for hours in (1, 2, 3, 4, 6, 8, 12) for phase in (0, 0.5)
] + [(6, 0, "UTC"), (6, 0.5, "Etc/GMT+8")])
def test_daily_mean_timesteps_columns_and_metadata(dt_hours, phase, timezone):
    index = pd.date_range("2020-01-01", "2020-01-03", freq=f"{dt_hours}h",
                          tz=timezone, name="time") + pd.Timedelta(hours=phase)
    hours = np.arange(len(index)) * dt_hours + phase
    frame = pd.DataFrame({"rising": hours, "falling": -2 * hours}, index=index)
    frame.columns.name = "variable"
    original = frame.copy(deep=True)
    # Integrating a linear ramp gives its midpoint; shifted samples use their
    # arithmetic midpoint and exclude the final single-sample day.
    first = 12.0 if phase == 0 else phase + (24 - dt_hours) / 2
    expected = pd.DataFrame(
        {"rising": [first, first + 24], "falling": [-2 * first, -2 * (first + 24)]},
        index=pd.date_range("2020-01-01", periods=2, tz=timezone, name="time"),
    )
    expected.columns.name = "variable"
    pd.testing.assert_frame_equal(daily_mean(frame), expected, check_freq=False)
    pd.testing.assert_frame_equal(frame, original)


# _daily_mean half-weights midnight endpoints and propagates shared missing values.
def test_daily_mean_unequal_endpoints_and_shared_missing_value():
    frame = pd.DataFrame(
        {"flow": [0., 10., 20., 30., 80., 30., 20., 10., 0.], "constant": 2.},
        index=pd.date_range("2020-01-01", periods=9, freq="6h"),
    )
    np.testing.assert_allclose(daily_mean(frame), [[25., 2.], [25., 2.]])
    frame.iloc[4, 0] = np.nan
    np.testing.assert_allclose(daily_mean(frame), [[np.nan, 2.], [np.nan, 2.]], equal_nan=True)


# _daily_mean excludes partial days and keeps missing values isolated by column.
@pytest.mark.parametrize("phase", [0, 0.5])
def test_daily_mean_excludes_partial_edges_and_preserves_missing_columns(phase):
    index = pd.date_range("2020-01-01 06:00", "2020-01-03 12:00", freq="6h")
    index += pd.Timedelta(hours=phase)
    frame = pd.DataFrame({"complete": 3., "missing": 5.}, index=index)
    frame.loc[index[5], "missing"] = np.nan
    expected = pd.DataFrame({"complete": [3.], "missing": [np.nan]},
                            index=pd.DatetimeIndex(["2020-01-02"]))
    pd.testing.assert_frame_equal(daily_mean(frame), expected, check_freq=False)


# _daily_mean normalizes daily timestamps without averaging their values.
@pytest.mark.parametrize("phase", [0, 6])
def test_daily_mean_daily_values_are_not_averaged(phase):
    index = pd.date_range("2020-01-01", periods=3, tz="UTC", name="date")
    frame = pd.DataFrame({"value": pd.array([10, None, -20], dtype="Int64")},
                         index=index + pd.Timedelta(hours=phase))
    expected = pd.DataFrame({"value": [10., np.nan, -20.]}, index=index)
    pd.testing.assert_frame_equal(daily_mean(frame), expected)


# _daily_mean treats a single row as daily regardless of its frequency metadata.
@pytest.mark.parametrize("frequency", [None, "6h", "D"])
@pytest.mark.parametrize("value", [3., np.nan])
def test_daily_mean_single_row_is_daily_regardless_of_frequency(frequency, value):
    index = pd.DatetimeIndex(["2020-01-01 06:00"], tz="UTC", name="time", freq=frequency)
    frame = pd.DataFrame({"flow": [value]}, index=index)
    expected = pd.DataFrame({"flow": [value]}, index=index.normalize())
    pd.testing.assert_frame_equal(daily_mean(frame), expected)


# _daily_mean rejects empty DataFrames and Series.
@pytest.mark.parametrize("as_series", [False, True])
def test_daily_mean_rejects_empty_data(as_series):
    frame = pd.DataFrame({"flow": []}, index=pd.DatetimeIndex([]))
    with pytest.raises(ValueError, match="at least one row"):
        daily_mean(frame.flow if as_series else frame)


# _daily_mean rejects subdaily input with fewer than one day of samples.
@pytest.mark.parametrize("dt_hours", [1, 2, 3, 4, 6, 8])
@pytest.mark.parametrize("as_series", [False, True])
def test_daily_mean_requires_a_days_sample_count(dt_hours, as_series):
    count = 24 // dt_hours - 1
    frame = pd.DataFrame({"flow": np.ones(count)},
                         index=pd.date_range("2020-01-01 00:30", periods=count, freq=f"{dt_hours}h"))
    with pytest.raises(ValueError, match=f"at least {count + 1} rows"):
        daily_mean(frame.flow if as_series else frame)


# _daily_mean accepts the exact sample-count boundary for shifted daily windows.
@pytest.mark.parametrize("dt_hours", [1, 2, 3, 4, 6, 8, 12])
def test_daily_mean_accepts_exactly_a_days_shifted_samples(dt_hours):
    count = 24 // dt_hours
    frame = pd.DataFrame({"flow": np.arange(count, dtype=float)},
                         index=pd.date_range("2020-01-01 00:30", periods=count, freq=f"{dt_hours}h"))
    expected = pd.DataFrame({"flow": [(count - 1) / 2]}, index=pd.DatetimeIndex(["2020-01-01"]))
    pd.testing.assert_frame_equal(daily_mean(frame), expected, check_freq=False)


# _daily_mean returns an empty frame when sufficient samples span no complete day.
@pytest.mark.parametrize("start", ["2020-01-01 00:00", "2020-01-01 12:30"])
def test_daily_mean_sample_minimum_without_complete_window(start):
    frame = pd.DataFrame({"flow": [10., 20., 30., 40.]},
                         index=pd.date_range(start, periods=4, freq="6h"))
    pd.testing.assert_frame_equal(daily_mean(frame), frame.iloc[:0], check_freq=False)


# _daily_mean rejects intervals that are not integer-hour divisors of 24.
@pytest.mark.parametrize("frequency", ["30min", "90min", "5h", "7h", "25h", "48h"])
def test_daily_mean_rejects_unsupported_timesteps(frequency):
    frame = pd.DataFrame({"flow": [1., 2.]},
                         index=pd.date_range("2020-01-01", periods=2, freq=frequency))
    with pytest.raises(ValueError, match="data timestep.*hours.*divides 24"):
        daily_mean(frame)


# _daily_mean requires valid, ordered, unique, regularly spaced timestamps.
@pytest.mark.parametrize("index, message", [
    (pd.Index([0, 1]), "DatetimeIndex"),
    (pd.DatetimeIndex(["2020-01-01", pd.NaT]), "NaT"),
    (pd.DatetimeIndex(["2020-01-01", "2020-01-01"]), "unique and sorted"),
    (pd.DatetimeIndex(["2020-01-02", "2020-01-01"]), "unique and sorted"),
    (pd.DatetimeIndex(["2020-01-01", "2020-01-01 06:00", "2020-01-01 18:00"]), "equal timesteps"),
])
@pytest.mark.parametrize("as_series", [False, True])
def test_daily_mean_rejects_invalid_indexes(index, message, as_series):
    frame = pd.DataFrame({"flow": np.ones(len(index))}, index=index)
    with pytest.raises((TypeError, ValueError), match=message):
        daily_mean(frame.flow if as_series else frame)


# _daily_mean rejects string, Boolean, and complex values in frames and Series.
@pytest.mark.parametrize("values", [["1", "2"], [True, False], [1 + 1j, 2 + 2j]])
@pytest.mark.parametrize("as_series", [False, True])
def test_daily_mean_requires_real_numeric_columns(values, as_series):
    frame = pd.DataFrame({"flow": values}, index=pd.date_range("2020-01-01", periods=2))
    with pytest.raises(TypeError, match="real numeric"):
        daily_mean(frame.flow if as_series else frame)


# _daily_mean rejects containers other than a DataFrame or Series.
@pytest.mark.parametrize("data", [[1., 2.], np.array([1., 2.]), {"flow": [1., 2.]}])
def test_daily_mean_requires_dataframe_or_series(data):
    with pytest.raises(TypeError, match="DataFrame or Series"):
        daily_mean(data)


# _daily_mean preserves Series names, metadata, values, and independence from inputs.
@pytest.mark.parametrize("name, values, frequency, phase, expected_values", [
    (None, [0, 10, 20, 30, 80], "6h", 0, [25.]),
    ("flow", [0, 10, 20, 30], "6h", 0.5, [15.]),
    (0, [0, 10, 20, 30], "6h", 0, []),
    (("basin", "flow"), [0, None, 20, 30, 80], "6h", 0, [np.nan]),
    ("flow", [10, None, -20], "24h", 6, [10., np.nan, -20.]),
    (0, [10], "6h", 6, [10.]),
    (None, [None], "6h", 6, [np.nan]),
])
def test_daily_mean_series_type_name_metadata_and_values(
        name, values, frequency, phase, expected_values):
    index = pd.date_range("2020-01-01", periods=len(values), freq=frequency,
                          tz="UTC", name="time") + pd.Timedelta(hours=phase)
    series = pd.Series(pd.array(values, dtype="Int64"), index=index, name=name)
    original = series.copy(deep=True)
    expected = pd.Series(expected_values, dtype=float, name=name,
                         index=pd.date_range("2020-01-01", periods=len(expected_values),
                                             tz="UTC", name="time"))

    result = daily_mean(series)
    pd.testing.assert_series_equal(result, expected, check_freq=False)
    pd.testing.assert_series_equal(series, original)
    if len(result):
        result.iloc[0] = -999.
        pd.testing.assert_series_equal(series, original)


@pytest.mark.parametrize('hours, phase, timezone', [
    (hours, 0, None) for hours in (1, 2, 3, 4, 6, 8, 12, 24)
] + [(1, 1, None), (6, 1, 'Etc/GMT+8'), (6, 0, 'Etc/GMT+8'), (24, 1, None)])
def test_optional_counts_and_boundary_windows(hours, phase, timezone):
    index = pd.date_range('2024-01-01', periods=4 * (24 // hours) + 1,
                          freq=f'{hours}h', tz=timezone) + pd.Timedelta(hours=phase)
    index.name = 'time'
    data = pd.DataFrame({'a': np.arange(len(index), dtype=float),
                         'b': np.arange(len(index), dtype=float)}, index=index)
    data.iloc[1, 1] = np.nan
    original = data.copy(deep=True)
    default = daily_mean(data)
    means, counts = daily_mean(data, return_counts=True)
    pd.testing.assert_frame_equal(means, default)
    expanded, expanded_counts = daily_mean(data, return_counts=True, include_incomplete=True)
    pd.testing.assert_frame_equal(expanded.loc[default.index], default, check_freq=False)
    pd.testing.assert_frame_equal(expanded_counts.loc[counts.index], counts, check_freq=False)
    assert expanded.index.equals(pd.date_range(index[0].normalize(), index[-1].normalize(), freq='D', name='time'))
    for day in expanded.index:
        if hours < 24 and (index == index.normalize()).any():
            block = data.reindex(pd.date_range(day, periods=24 // hours + 1, freq=f'{hours}h'))
        else:
            block = data.loc[index.normalize() == day]
        np.testing.assert_array_equal(expanded_counts.loc[day], block.count())
        if day not in default.index:
            assert expanded.loc[day].isna().all()
    pd.testing.assert_frame_equal(data, original)
    series = data.a.rename(None)
    series_means, series_counts = daily_mean(series, return_counts=True, include_incomplete=True)
    pd.testing.assert_series_equal(series_means, expanded.a.rename(None))
    pd.testing.assert_series_equal(series_counts, expanded_counts.a.rename(None))
    pd.testing.assert_frame_equal(daily_mean(data, include_incomplete=True), expanded)


def test_counts_hand_calculated_and_short_records():
    data = pd.DataFrame({'a': [0., 10, 20, 30, 80], 'b': [0., np.nan, 20, 30, 80]},
                        index=pd.date_range('2024-01-01', periods=5, freq='6h'))
    means, counts = daily_mean(data, return_counts=True, include_incomplete=True)
    assert means.iloc[0, 0] == 25
    assert means.b.isna().all()
    assert counts.values.tolist() == [[5, 4], [1, 1]]
    short = data.iloc[:2]
    with pytest.raises(ValueError, match='at least'):
        daily_mean(short)
    means, counts = daily_mean(short, return_counts=True, include_incomplete=True)
    assert means.isna().all().all()
    assert counts.values.tolist() == [[2, 1]]


@pytest.mark.parametrize('flag', ['return_counts', 'include_incomplete'])
def test_daily_flags_require_booleans(flag):
    with pytest.raises(TypeError, match='booleans'):
        daily_mean(pd.Series([1.], index=pd.date_range('2024-01-01', periods=1)), **{flag: 1})


@pytest.mark.parametrize('start,periods,expected_counts', [
    ('2024-01-01 06:00', 8, [4, 5, 1]),
    ('2024-01-01 18:00', 2, [2, 1]),
    ('2024-01-01 19:00', 2, [1, 1]),
])
def test_incomplete_leading_and_short_cross_day_windows(start, periods, expected_counts):
    data = pd.Series(np.arange(periods, dtype=float),
                     index=pd.date_range(start, periods=periods, freq='6h'))
    means, counts = daily_mean(data, return_counts=True, include_incomplete=True)
    assert counts.tolist() == expected_counts
    assert np.isnan(means.iloc[0])
    assert np.isnan(means.iloc[-1])
    if periods == 8:
        assert means.iloc[1] == 5


def test_shared_sampler_boundaries_ties_and_missing():
    grid = pd.date_range('2025-01-01', periods=4, freq='6h')
    obs = pd.Series([0., 99, np.nan, 10, 20], name='flow', index=pd.to_datetime([
        '2024-12-31 23:45', '2025-01-01 00:15', '2025-01-01 05:59',
        '2025-01-01 06:05', '2025-01-01 12:16']))
    before = obs.copy()
    actual = _utils._nearest_flow(grid, obs)
    np.testing.assert_allclose(actual, [0, np.nan, np.nan, np.nan], equal_nan=True)
    assert _utils._nearest_flow(grid, obs, '20min').iloc[2] == 20
    assert _utils._nearest_flow(grid, obs, '0min').isna().all()
    pd.testing.assert_series_equal(obs, before)
    pd.testing.assert_index_equal(actual.index, grid)
    assert actual.name == 'flow'


@pytest.mark.parametrize('tolerance', ['-1min', pd.NaT, None])
def test_invalid_tolerance(tolerance):
    grid = pd.date_range('2025-01-01', periods=2, freq='6h')
    obs = pd.Series([1., 2], index=grid)
    with pytest.raises(ValueError):
        _utils._nearest_flow(grid, obs, tolerance)
    with pytest.raises(ValueError):
        AdjustQ(inst_flow=obs.to_frame(), dt_hours=6, tolerance=tolerance)
