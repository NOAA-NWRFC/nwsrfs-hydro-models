"""Hand-calculable contracts for the private plotting preparation layer."""
from dataclasses import replace

import numpy as np
import pandas as pd
import pytest

from nwsrfs_py._plotting.prepare import _prepare, _convert, _prepare_sources
from nwsrfs_py._plotting.sources import _Source
from nwsrfs_py.performance import Evaluation, Groupings


DAILY = _Source('test', lambda obj: None, units='mm', temporal='daily_mean',
                timestamp='day_start', reducer='mean')


def frame(start='2024-01-01', periods=3, freq='D', values=None):
    return pd.DataFrame({'x': np.arange(periods, dtype=float) if values is None else values},
                        index=pd.date_range(start, periods=periods, freq=freq))


def test_selection_copy_columns_and_water_year():
    data = frame('2023-09-30', 368)
    data['text'] = 'a'
    original = data.copy(deep=True)
    result = _prepare(DAILY, data, water_year=2024)
    assert len(result.values) == 366
    assert result.values.columns.tolist() == ['x']
    sliced = _prepare(DAILY, data, time_slice=slice('2024-02-29', '2024-02-29'))
    assert len(sliced.values) == 1
    result.values.iloc[0, 0] = -100
    pd.testing.assert_frame_equal(data, original)
    with pytest.raises(ValueError, match='mutually exclusive'):
        _prepare(DAILY, data, water_year=2024, time_slice=slice('2024', '2024'))
    with pytest.raises(ValueError, match='no records'):
        _prepare(DAILY, data, water_year=1990)


def test_endpoint_context_and_missing_timestamp():
    source = replace(DAILY, units='cfs', temporal='instantaneous', timestamp='sample',
                     reducer='weighted_endpoint_mean')
    data = frame(periods=9, freq='6h', values=[0, 10, 20, 30, 80, 10, 20, 30, 0])
    original = data.copy()
    result = _prepare(source, data, resample='day',
                      time_slice=slice('2024-01-01', '2024-01-01'))
    assert result.values.iloc[0, 0] == 25
    assert result.counts.iloc[0, 0] == 5
    assert result.coverage.iloc[0, 0] == 1
    missing = _prepare(source, data.drop(data.index[2]), resample='day',
                       timestep_hours=6, min_coverage=0)
    assert np.isnan(missing.values.iloc[0, 0])
    pd.testing.assert_frame_equal(data, original)


def test_precipitation_interval_end_and_coverage():
    source = replace(DAILY, temporal='interval_total', timestamp='interval_end', reducer='sum')
    data = frame('2024-01-01 06:00', 8, '6h', [1, 2, 3, 4, 5, np.nan, 7, 8])
    result = _prepare(source, data, resample='day')
    assert result.values.iloc[0, 0] == 10
    assert np.isnan(result.values.iloc[1, 0])
    partial = _prepare(source, data, resample='day', min_coverage=.75)
    assert partial.values.iloc[1, 0] == 20
    assert partial.coverage.iloc[1, 0] == .75
    assert partial.counts.iloc[1, 0] == 3
    result = _prepare(source, data, cycle='day', window_days=2, min_coverage=.75)
    assert result.values.loc['2099-01-02', 'x'] == 15  # Mean daily totals, not sum.


def test_monthly_order_coverage_and_leap_day():
    data = frame('2024-02-01', 29, values=[2] * 29)
    assert _prepare(DAILY, data, resample='month').values.iloc[0, 0] == 2
    data.iloc[0] = np.nan
    assert np.isnan(_prepare(DAILY, data, resample='month').values.iloc[0, 0])
    partial = _prepare(DAILY, data, cycle='month', min_coverage=28 / 29)
    assert partial.values.index.tolist() == [10, 11, 12, 1, 2, 3, 4, 5, 6, 7, 8, 9]
    assert partial.values.loc[2, 'x'] == 2
    assert partial.counts.loc[2, 'x'] == 1
    assert np.isnan(partial.values.loc[1, 'x'])
    totals = replace(DAILY, reducer='sum')
    both = pd.concat([frame('2023-02-01', 28, values=[1] * 28),
                      frame('2024-02-01', 29, values=[2] * 29)])
    assert _prepare(totals, both, cycle='month').values.loc[2, 'x'] == 43


def test_rolling_membership_window_one_and_empty_groups():
    data = frame('2023-09-30', 367)
    data.iloc[2:5] = np.nan
    ordinary = _prepare(DAILY, data, cycle='day')
    one = _prepare(DAILY, data, cycle='day', window_days=1)
    pd.testing.assert_frame_equal(ordinary.values, one.values)
    pd.testing.assert_frame_equal(ordinary.counts, one.counts)
    result = _prepare(DAILY, data, cycle='day', window_days=3)
    expected = dict(Groupings(data).groups('rolling', window_days=3))
    for day, group in expected.items():
        stamp = f"{2098 if day >= '10-01' else 2099}-{day}"
        assert result.values.loc[stamp, 'x'] == pytest.approx(group.x.mean(), nan_ok=True)
        assert result.counts.loc[stamp, 'x'] == group.x.count()
    assert len(result.values) == 365
    assert result.values.index[0] == pd.Timestamp('2098-10-01')
    assert result.values.index[-1] == pd.Timestamp('2099-09-30')
    assert not ((result.values.index.month == 2) & (result.values.index.day == 29)).any()


def test_timestep_cycle_and_date_only_end():
    source = replace(DAILY, temporal='state', timestamp='sample')
    data = frame('2024-02-28', 12, '6h')
    result = _prepare(source, data, cycle='timestep')
    assert len(result.values) == 365 * 4
    assert result.values.loc['2099-02-28 06:00', 'x'] == 1
    assert len(_prepare(source, data, time_slice=slice('2024-02-28', '2024-02-28')).values) == 4


@pytest.mark.parametrize('cycle', ['month', 'timestep'])
def test_invalid_window_cycle(cycle):
    with pytest.raises(ValueError, match='window_days'):
        _prepare(DAILY, frame(), cycle=cycle, window_days=2)


@pytest.mark.parametrize('width', [0, 366, True, 1.5, np.bool_(True)])
def test_invalid_width(width):
    with pytest.raises(ValueError, match='window_days'):
        _prepare(DAILY, frame(), cycle='day', window_days=width)


@pytest.mark.parametrize('native,target,value,expected', [
    ('degC', 'english', 0, 32), ('degF', 'metric', 32, 0),
    ('delta_degC', 'english', 10, 18), ('delta_degF', 'metric', 18, 10),
    ('mm', 'english', 25.4, 1), ('in', 'metric', 1, 25.4),
    ('cfs', 'metric', 1, .028316846592), ('ft', 'metric', 1, .3048),
    ('1', 'metric', .5, .5), ('hours', 'english', 6, 6),
])
def test_conversions(native, target, value, expected):
    data = frame(periods=1, values=[value])
    original = data.copy()
    result, units = _convert(data, {'x': native}, target)
    assert result.iloc[0, 0] == pytest.approx(expected)
    pd.testing.assert_frame_equal(data, original)
    reverse, _ = _convert(result, units, 'english' if target == 'metric' else 'metric')
    assert reverse.iloc[0, 0] == pytest.approx(value)


def test_unknown_metadata_and_registered_resolution():
    evaluation = Evaluation(frame().rename(columns={'x': 'obs'}).assign(sim=[0, 1, 2]), 'obs', 'sim')
    prepared = _prepare_sources(evaluation, 'evaluation', 'data')[0][1]
    assert prepared.units == {'obs': None, 'sim': None}
    with pytest.raises(ValueError, match='unknown temporal'):
        _prepare_sources(evaluation, 'evaluation', 'data', resample='day')
    with pytest.raises(ValueError, match='No verified'):
        _prepare_sources(evaluation, 'evaluation', 'data', unit_system='metric')
    with pytest.raises(ValueError, match='incompatible'):
        _prepare(DAILY, frame(), resample='month', cycle='day')


def test_water_year_aggregation_and_full_period_denominator():
    data = frame('2023-10-01', 366, values=[3] * 366)
    result = _prepare(DAILY, data, resample='water_year')
    assert result.values.iloc[0, 0] == 3
    assert result.counts.iloc[0, 0] == 366
    assert result.coverage.iloc[0, 0] == 1
    partial = _prepare(DAILY, data, resample='water_year',
                       time_slice=slice('2024-01-01', '2024-01-31'))
    assert partial.coverage.iloc[0, 0] == pytest.approx(31 / 366)
    assert np.isnan(partial.values.iloc[0, 0])


def test_explicit_override_and_native_gap_sorting():
    source = replace(DAILY, temporal='interval_total', timestamp='interval_start', reducer='sum')
    data = frame(periods=8, freq='6h', values=[1] * 8)
    assert _prepare(source, data, resample='day').values.iloc[0, 0] == 4
    assert _prepare(source, data, resample='day', aggregation='mean').values.iloc[0, 0] == 1
    data = data.drop(data.index[2]).iloc[::-1]
    original = data.copy()
    prepared = _prepare(source, data)
    assert len(prepared.values) == 8
    assert np.isnan(prepared.values.iloc[2, 0])
    pd.testing.assert_frame_equal(data, original)


def test_timezone_and_validation():
    data = frame(periods=8, freq='6h')
    data.index = data.index.tz_localize('Etc/GMT+8')
    result = _prepare(replace(DAILY, temporal='state', timestamp='sample'), data,
                      time_slice=slice('2024-01-01', '2024-01-01'))
    assert len(result.values) == 4
    assert str(result.values.index.tz) == 'Etc/GMT+8'
    with pytest.raises(ValueError, match='timezone'):
        _prepare(replace(DAILY, temporal='state', timestamp='sample'), data,
                 time_slice=slice('2024-01-01T00:00Z', None))
    with pytest.raises(ValueError, match='unique'):
        _prepare(DAILY, pd.concat([data, data]))
    with pytest.raises(TypeError, match='real numeric'):
        _prepare(DAILY, data.assign(flag=True), columns=['flag'])
    for threshold in [-.1, 1.1, np.nan, True]:
        with pytest.raises(ValueError, match='min_coverage'):
            _prepare(DAILY, data, min_coverage=threshold)
    dst = frame('2024-03-09', 12, '6h')
    dst.index = dst.index.tz_localize('UTC').tz_convert('America/Los_Angeles')
    with pytest.raises(ValueError, match='fixed-offset'):
        _prepare(replace(DAILY, temporal='state', timestamp='sample'), dst, resample='day')


def test_mixed_units_and_unknown_aggregation_override():
    data = frame().assign(temp=[0, 10, 20])
    converted, units = _convert(data, {'x': 'mm', 'temp': 'degC'}, 'english')
    assert converted.temp.tolist() == pytest.approx([32, 50, 68])
    assert units == {'x': 'in', 'temp': 'degF'}
    unknown = replace(DAILY, temporal='unknown', timestamp='unknown', reducer=None, units=None)
    assert _prepare(unknown, frame(), resample='day', aggregation='mean').values.x.tolist() == [0, 1, 2]


@pytest.mark.parametrize('resample', [None, 'day'])
def test_chronological_windows_reach_before_selection(resample):
    data = frame('2023-09-28', 6, values=[1, 3, 5, 7, 9, 11])
    original = data.copy()
    result = _prepare(DAILY, data, window_days=3, resample=resample,
                      time_slice=slice('2023-10-01', '2023-10-02'))
    assert result.values.x.tolist() == [5, 7]
    assert result.counts.x.tolist() == [3, 3]
    assert result.coverage.x.tolist() == [1, 1]
    yearly = _prepare(DAILY, data, window_days=3, resample=resample, water_year=2024)
    assert yearly.values.x.tolist() == [5, 7, 9]
    pd.testing.assert_frame_equal(data, original)


def test_chronological_partial_start_and_missing_days():
    data = frame('2024-02-28', 5, values=[2, np.nan, 6, np.nan, np.nan])
    data = data.drop(data.index[1])  # Recreate the absent leap day as a gap.
    result = _prepare(DAILY, data, window_days=2)
    assert result.values.index.tolist() == pd.date_range('2024-02-28', periods=5).tolist()
    np.testing.assert_allclose(result.values.x, [2, 2, 6, 6, np.nan], equal_nan=True)
    assert result.counts.x.tolist() == [1, 1, 1, 1, 0]
    assert result.coverage.x.tolist() == [1, .5, .5, .5, 0]
    one = _prepare(DAILY, data, window_days=1)
    daily = _prepare(DAILY, data, resample='day')
    pd.testing.assert_frame_equal(one.values, daily.values, check_freq=False)


def test_chronological_precip_daily_totals_and_flow_boundary_context():
    source = replace(DAILY, temporal='interval_total', timestamp='interval_end', reducer='sum')
    data = frame('2024-01-01 06:00', 8, '6h', [1, 2, 3, 4, 5, 6, 7, 8])
    rain = _prepare(source, data, window_days=2, time_slice=slice('2024-01-02', '2024-01-02'))
    assert rain.values.x.tolist() == [18]  # (10 + 26) / 2, not 36.
    flow = replace(source, temporal='instantaneous', timestamp='sample', reducer='weighted_endpoint_mean')
    samples = frame('2024-01-01', 9, '6h', [0, 10, 20, 30, 80, 40, 50, 60, 100])
    mean = _prepare(flow, samples, window_days=2, time_slice=slice('2024-01-02', '2024-01-02'))
    assert mean.values.x.tolist() == [42.5]  # Daily means 25 and 60.
    assert mean.counts.x.tolist() == [2]


@pytest.mark.parametrize('resample', ['month', 'water_year'])
def test_chronological_window_rejects_nondaily_resampling(resample):
    with pytest.raises(ValueError, match='window_days'):
        _prepare(DAILY, frame(), resample=resample, window_days=2)


@pytest.mark.parametrize('width', [1, 2, 30, 365])
@pytest.mark.parametrize('timezone', [None, 'Etc/GMT+8'])
def test_compiled_trailing_matches_grouped_reductions(width, timezone):
    from nwsrfs_py._plotting.prepare import _trailing
    rng = np.random.default_rng(428)
    values = rng.normal(size=(90, 3))
    values[rng.random(values.shape) < .2] = np.nan
    values[:35, 1] = np.nan
    values[:, 2] = np.nan
    data = pd.DataFrame(values, columns=['mixed', 'gap', 'missing'],
                        index=pd.date_range('2023-12-01', periods=90, tz=timezone, name='date'))
    original = data.copy(deep=True)
    actual, counts, coverage = _trailing(data, width)
    for label, group in Groupings(data).groups('rolling', rolling_mode='chronological', window_days=width):
        np.testing.assert_allclose(actual.loc[label], group.mean(), rtol=1e-12, atol=1e-14, equal_nan=True)
        np.testing.assert_array_equal(counts.loc[label], group.count())
        np.testing.assert_allclose(coverage.loc[label], group.count() / len(group))
    pd.testing.assert_frame_equal(data, original)
    assert actual.index.name == 'date'
    assert all(dtype == 'int64' for dtype in counts.dtypes)
