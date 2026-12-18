"""Check AdjustQ inputs, example loading, grids, and discharge calculations."""

import os
import warnings

import numpy as np
import pandas as pd
import pytest

from nwsrfs_py import simulation, _utils
from nwsrfs_py.adjustq import AdjustQ


# Provide the bundled AdjustQ example with simulation input.
@pytest.fixture(scope="session")
def adjustq_w_sim():
    """Provides a pre-loaded adjustq with simulation file."""
    return AdjustQ.load_example(sim=True)


# Provide the historical baseline for the AdjustQ example with simulation input.
@pytest.fixture(scope="session")
def adjustq_w_sim_baseline():
    """Provides a pre-loaded adjustq with simulation file."""
    with _utils._get_example_dir('Adjustq_check') as example_dir:
        adjq_df = pd.read_csv(os.path.join(example_dir,'NRKW1_w_sim.csv'),index_col='datetime_local_tz',parse_dates=True)
    return adjq_df


# Provide the bundled AdjustQ example without simulation input.
@pytest.fixture(scope="session")
def adjustq_wout_sim():
    """Provides a pre-loaded adjustq without simulation file."""
    return AdjustQ.load_example(sim=False)


# Provide the historical baseline for the AdjustQ example without simulation input.
@pytest.fixture(scope="session")
def adjustq_wout_sim_baseline():
    """Provides a pre-loaded adjustq with simulation file."""
    with _utils._get_example_dir('Adjustq_check') as example_dir:
        adjq_df= pd.read_csv(os.path.join(example_dir,'NRKW1_wout_sim.csv'),index_col='datetime_local_tz',parse_dates=True)
    return adjq_df


# Provide valid daily and six-hour instantaneous flows for parameter and adjustment
# tests.
@pytest.fixture
def parameter_flows():
    daily = pd.DataFrame({'flow': [10.0, 12.0]}, index=pd.date_range('2020-01-01', periods=2))
    inst = pd.DataFrame({'flow': [10.0] * 8}, index=pd.date_range('2020-01-01', periods=8, freq='6h'))
    return daily, inst


# Check that DataFrame inputs match bundled-example results, use the first column, and remain
# independent of caller edits.
@pytest.mark.parametrize("with_sim", [False, True])
def test_dataframe_inputs_match_example_inputs(with_sim, adjustq_w_sim, adjustq_wout_sim):
    reference = adjustq_w_sim if with_sim else adjustq_wout_sim
    daily = reference.obs_daily.to_frame(name="daily flow")
    inst = reference.obs_inst.to_frame(name="instantaneous flow")
    sim = reference.sim.to_frame(name="simulation") if with_sim else None
    frames = [daily, inst] + ([sim] if with_sim else [])
    for frame in frames:
        # Neither column labels nor additional columns determine the flow values.
        frame["flow_cfs"] = -999
        frame.index.name = "custom timestamp"
    originals = [frame.copy(deep=True) for frame in frames]

    result = AdjustQ(daily_flow=daily, inst_flow=inst, nwsrfs_sim=sim, dt_hours=None if with_sim else 6)
    pd.testing.assert_series_equal(result.adjustq, reference.adjustq)
    for frame, original in zip(frames, originals):
        pd.testing.assert_frame_equal(frame, original)

    # Later caller edits must not alter the loaded input series.
    daily.iloc[0, 0] = -123
    assert result.obs_daily.iloc[0] == originals[0].iloc[0, 0]


# Check that each input rejects invalid DataFrame indexes, missing flow columns, and
# nonnumeric flows with a field-specific error.
@pytest.mark.parametrize("argument", ["daily_flow", "inst_flow", "nwsrfs_sim"])
@pytest.mark.parametrize("invalid, error, message", [
    (pd.DataFrame({"flow": [1, 2]}, index=["2020-01-01", "2020-01-02"]), TypeError, "DatetimeIndex"),
    (pd.DataFrame(index=pd.date_range("2020-01-01", periods=1)), ValueError, "flow column"),
    (pd.DataFrame({"flow": [1, 2]}, index=pd.DatetimeIndex([pd.NaT, "2020-01-02"])), ValueError, "NaT"),
    (pd.DataFrame({"flow": ["bad", "bad"]}, index=pd.date_range("2020-01-01", periods=2)), TypeError, "numeric"),
])
def test_dataframe_input_validation(argument, invalid, error, message):
    valid = pd.DataFrame({"flow": [10.0, 12.0]}, index=pd.date_range("2020-01-01", periods=2))
    inputs = dict(daily_flow=valid, inst_flow=valid, nwsrfs_sim=valid)
    inputs[argument] = invalid
    field = argument if message == "flow column" else {
        "daily_flow": "obs_daily", "inst_flow": "obs_inst", "nwsrfs_sim": "sim"
    }[argument]
    with pytest.raises(error, match=f"{field}.*{message}"):
        AdjustQ(**inputs)


# Check that examples load the requested sources, match the historical baseline in the
# interior, and return finite, nonnegative flows on the full output grid.
@pytest.mark.parametrize('with_sim', [False, True])
def test_example_interior_matches_historical_baseline(with_sim, adjustq_w_sim,
        adjustq_wout_sim, adjustq_w_sim_baseline, adjustq_wout_sim_baseline):
    model = adjustq_w_sim if with_sim else adjustq_wout_sim
    if with_sim:
        #The historical reference used the NWRFC one-timestep flow shift.
        shifted = simulation.NwsrfsRun.load_example('NRKW1', shift_sf=True)
        model = AdjustQ(
            daily_flow=model.obs_daily.to_frame(),
            inst_flow=model.obs_inst.to_frame(),
            nwsrfs_sim=shifted.sim.to_frame(),
        )
    assert model.obs_daily is not None
    assert model.obs_inst is not None
    assert (model.sim is not None) == with_sim
    assert model.dt_hours == 6
    baseline = adjustq_w_sim_baseline if with_sim else adjustq_wout_sim_baseline
    baseline = baseline.rename(columns={'Inst_Streamflow_cfs': 'AdjustQ_Inst'})
    baseline.index = baseline.index.as_unit('ns')
    result = model.adjustq
    # Changed boundary coverage can propagate at most one day per iteration.
    margin = pd.Timedelta(days=model.max_iterations + 1)
    begin = baseline.index[0].normalize() + margin
    end = baseline.index[-1].normalize() - margin
    pd.testing.assert_frame_equal(result.loc[begin:end].to_frame(), baseline.loc[begin:end],
                                  check_names=False, check_freq=False)
    assert result.index.equals(model._build_output_grid())
    assert np.isfinite(result).all()
    assert (result >= 0).all()


def test_observation_only_example_accepts_custom_timestep_and_grid():
    """Verify that the example accepts an explicit timestep or an exact output grid.

    Returns
    -------
    None
    """
    explicit_step = AdjustQ.load_example(sim=False, dt_hours=3)
    assert explicit_step.dt_hours == 3

    grid = pd.date_range("2015-01-01", periods=4, freq="12h").as_unit("ns")
    explicit_grid = AdjustQ.load_example(sim=False, grid=grid)
    assert explicit_grid.dt_hours == 12
    pd.testing.assert_index_equal(explicit_grid.adjustq.index, grid)


# Check that all flow inputs reject negative, infinite, boolean, and complex values.
@pytest.mark.parametrize('argument', ['daily_flow', 'inst_flow', 'nwsrfs_sim'])
@pytest.mark.parametrize('values, error', [
    ([-1.0, 2.0], ValueError),
    ([np.inf, 2.0], ValueError),
    ([-np.inf, 2.0], ValueError),
    ([True, False], TypeError),
    ([1 + 2j, 2 + 0j], TypeError),
])
@pytest.mark.parametrize("as_series", [False, True])
def test_loaded_flow_values_are_validated(argument, values, error, as_series):
    valid = pd.DataFrame({'flow': [1.0, 2.0]}, index=pd.date_range('2020-01-01', periods=2))
    inputs = dict(daily_flow=valid, inst_flow=valid, nwsrfs_sim=valid)
    inputs[argument] = pd.DataFrame({'flow': values}, index=valid.index)
    if as_series:
        inputs[argument] = inputs[argument].iloc[:, 0]
    with pytest.raises(error):
        AdjustQ(**inputs)


# Check that all flow inputs reject duplicate or out-of-order timestamps.
@pytest.mark.parametrize('argument', ['daily_flow', 'inst_flow', 'nwsrfs_sim'])
@pytest.mark.parametrize('timestamps', [
    ['2020-01-01', '2020-01-01'],
    ['2020-01-02', '2020-01-01'],
])
@pytest.mark.parametrize("as_series", [False, True])
def test_loaded_timestamps_are_unique_and_sorted(argument, timestamps, as_series):
    valid = pd.DataFrame({'flow': [1.0, 2.0]}, index=pd.date_range('2020-01-01', periods=2))
    inputs = dict(daily_flow=valid, inst_flow=valid, nwsrfs_sim=valid)
    inputs[argument] = valid.set_axis(pd.to_datetime(timestamps))
    if as_series:
        inputs[argument] = inputs[argument].iloc[:, 0]
    with pytest.raises(ValueError, match='unique and sorted'):
        AdjustQ(**inputs)


# Check that zero and missing observations are accepted, uncovered gaps remain missing,
# and simulations reject missing values.
def test_missing_observations_and_zero_flows_are_allowed():
    daily = pd.DataFrame({'flow': [0.0, np.nan, 10.0]}, index=pd.date_range('2020-01-01', periods=3))
    inst = pd.DataFrame({'flow': [0.0, np.nan, 10.0]}, index=pd.date_range('2020-01-01', periods=3, freq='6h'))
    sim = inst.fillna(5.0)
    with pytest.warns(UserWarning, match='missing timestep'):
        result = AdjustQ(daily, inst, sim, max_iterations=0).adjustq
    assert result.loc['2020-01-02 06:00':'2020-01-03 00:00'].isna().all()
    assert (result.dropna() >= 0).all()
    with pytest.raises(ValueError, match='sim.*finite'):
        AdjustQ(daily, inst, inst)


# Check that daily timestamps fall at midnight and input timezones match, including
# valid UTC inputs.
def test_daily_midnight_and_timezone_validation():
    valid = pd.DataFrame({'flow': [1.0, 2.0]}, index=pd.date_range('2020-01-01', periods=2))
    with pytest.raises(ValueError, match='midnight'):
        AdjustQ(valid.set_axis(valid.index + pd.Timedelta(hours=1)), valid)
    with pytest.raises(ValueError, match='same timezone'):
        AdjustQ(valid, valid.tz_localize('UTC'))
    AdjustQ(valid.tz_localize('UTC'), valid.tz_localize('UTC'), dt_hours=6)


# Check that supported timesteps can be inferred from shifted simulation timestamps or
# supplied explicitly.
@pytest.mark.parametrize('dt_hours', [1, 2, 3, 4, 6, 8, 12, 24])
def test_timestep_inference_and_explicit_values(parameter_flows, dt_hours):
    daily, inst = parameter_flows
    # Phase-shifted timestamps must not affect interval inference.
    sim = pd.DataFrame({'flow': [10.0] * 4}, index=pd.date_range('2020-01-01 01:00', periods=4, freq=f'{dt_hours}h'))
    assert AdjustQ(daily, inst, sim).dt_hours == dt_hours
    assert AdjustQ(daily, inst, dt_hours=dt_hours).dt_hours == dt_hours


# Irregular simulation spacing is invalid both alone and with observations.
@pytest.mark.parametrize('with_observations', [False, True])
def test_invalid_simulation_spacing(parameter_flows, with_observations):
    daily, inst = parameter_flows
    sim = inst.drop(inst.index[3])
    options = dict(daily_flow=daily, inst_flow=inst) if with_observations else {}
    with pytest.raises(ValueError, match='sim timestamps must step by exactly 6 hour'):
        AdjustQ(nwsrfs_sim=sim, **options)


# With no simulation or explicit grid, every observation combination needs dt_hours.
@pytest.mark.parametrize('sources', ['daily', 'instantaneous', 'both'])
def test_observation_inputs_require_timestep(parameter_flows, sources):
    daily, inst = parameter_flows
    with pytest.raises(ValueError, match='dt_hours is required'):
        AdjustQ(daily_flow=daily if sources != 'instantaneous' else None,
                inst_flow=inst if sources != 'daily' else None)


# Check that timestep values reject unsupported intervals, invalid numeric values, and
# invalid types.
@pytest.mark.parametrize('value', [0, -1, 5, 7, 48, 1.5, True, np.bool_(False), np.nan, np.inf, '6', [6]])
def test_invalid_dt_hours(parameter_flows, value):
    with pytest.raises(ValueError, match='dt_hours'):
        AdjustQ(*parameter_flows, dt_hours=value)


# Check that simulation spacing cannot infer a timestep outside the supported whole-hour
# intervals.
@pytest.mark.parametrize('frequency', ['30min', '5h', '25h'])
def test_unsupported_inferred_timestep(parameter_flows, frequency):
    sim = pd.DataFrame({'flow': [10.0] * 3}, index=pd.date_range('2020-01-01', periods=3, freq=frequency))
    with pytest.raises(ValueError, match='dt_hours'):
        AdjustQ(*parameter_flows, sim)


# Explicit output grids and timestep/source exclusivity.
def test_explicit_offset_grid_infers_step_and_keeps_exact_extent():
    source = pd.date_range('2025-01-01 01:00', periods=10, freq='6h')
    obs = pd.DataFrame({'flow': np.arange(1., 11)}, index=source)
    grid = source[2:7]
    model = AdjustQ(inst_flow=obs, grid=grid)
    assert model.dt_hours == 6
    pd.testing.assert_index_equal(model.adjustq.index, grid.as_unit('ns'))
    np.testing.assert_allclose(model.adjustq, [3, 4, 5, 6, 7])
    pd.testing.assert_frame_equal(obs, pd.DataFrame({'flow': np.arange(1., 11)}, index=source))


def test_explicit_grid_daily_only_and_missing_coverage():
    obs = pd.DataFrame({'flow': [10., 20]}, index=pd.date_range('2025-01-01', periods=2))
    grid = pd.date_range('2025-01-01 01:00', periods=9, freq='6h')
    with pytest.warns(UserWarning):
        actual = AdjustQ(daily_flow=obs, grid=grid).adjustq
    np.testing.assert_allclose(actual, [10]*4 + [20]*4 + [np.nan], equal_nan=True)


@pytest.mark.parametrize('case', ['single', 'gap', 'duplicate', 'nat', 'timezone', 'unsupported', 'sim'])
def test_invalid_grid(case):
    grid = pd.date_range('2025-01-01', periods=4, freq='6h')
    obs = pd.DataFrame({'flow': [1., 2, 3, 4]}, index=grid)
    kwargs = {}
    if case == 'single': grid = grid[:1]
    if case == 'gap': grid = grid.delete(1)
    if case == 'duplicate': grid = grid.insert(0, grid[0])
    if case == 'nat': grid = grid.insert(0, pd.NaT)
    if case == 'timezone': grid = grid.tz_localize('UTC')
    if case == 'unsupported': grid = pd.date_range('2025-01-01', periods=4, freq='5h')
    if case == 'sim': kwargs['nwsrfs_sim'] = obs
    with pytest.raises(ValueError):
        AdjustQ(inst_flow=obs, grid=grid, **kwargs)


@pytest.mark.parametrize('source', ['grid', 'nwsrfs_sim'])
@pytest.mark.parametrize('step', [3, 6])
def test_explicit_timestep_rejected_even_when_matching(source, step):
    grid = pd.date_range('2025-01-01', periods=4, freq='6h')
    obs = pd.DataFrame({'flow': [1., 2, 3, 4]}, index=grid)
    value = grid if source == 'grid' else obs
    with pytest.raises(ValueError, match='dt_hours cannot be supplied'):
        AdjustQ(inst_flow=obs, dt_hours=step, **{source: value})


# Check that blend, iteration count, and error tolerance reject negative, nonfinite, and
# invalidly typed values.
@pytest.mark.parametrize('parameter', ['blend', 'max_iterations', 'error_tol'])
@pytest.mark.parametrize('value', [-1, True, np.bool_(False), np.nan, np.inf, -np.inf, '2', [2], 1 + 0j])
def test_invalid_adjustq_parameters(parameter_flows, parameter, value):
    with pytest.raises(ValueError, match=parameter):
        AdjustQ(*parameter_flows, dt_hours=6, **{parameter: value})


# Check that interpolation rejects unsupported names and non-string values.
@pytest.mark.parametrize('interp_type', ['invalid', None, 1])
def test_invalid_interpolation_type(parameter_flows, interp_type):
    with pytest.raises(ValueError, match='interp_type'):
        AdjustQ(*parameter_flows, dt_hours=6, interp_type=interp_type)


# Check that blend and iteration count reject fractional values.
@pytest.mark.parametrize('parameter', ['blend', 'max_iterations'])
def test_integer_parameters_reject_fractional_values(parameter_flows, parameter):
    with pytest.raises(ValueError, match=parameter):
        AdjustQ(*parameter_flows, dt_hours=6, **{parameter: 1.5})


# Check that zero-valued controls and compatible Python and NumPy numeric types are
# accepted.
def test_zero_and_whole_numeric_parameters(parameter_flows):
    result = AdjustQ(*parameter_flows, dt_hours=np.int64(6), blend=0,
                     max_iterations=0, error_tol=0)
    assert (result.blend, result.max_iterations, result.error_tol) == (0, 0, 0)
    result = AdjustQ(*parameter_flows, dt_hours=6.0, blend=np.int64(2),
                     max_iterations=3.0, error_tol=np.float64(0.01))
    assert (result.dt_hours, result.blend, result.max_iterations) == (6, 2, 3)




# Check that every supplied flow series contains at least two rows.
@pytest.mark.parametrize('argument', ['daily_flow', 'inst_flow', 'nwsrfs_sim'])
@pytest.mark.parametrize('row_count', [0, 1])
def test_all_flow_series_require_two_rows(parameter_flows, argument, row_count):
    daily, inst = parameter_flows
    inputs = dict(daily_flow=daily, inst_flow=inst, nwsrfs_sim=inst)
    inputs[argument] = inputs[argument].iloc[:row_count]
    with pytest.raises(ValueError, match='at least two rows'):
        AdjustQ(**inputs)



# Check that observation snapping includes the 15-minute tolerance boundary, falls back
# outside it, and preserves caller data.
@pytest.mark.parametrize('with_sim', [False, True])
@pytest.mark.parametrize('tz', [None, 'UTC'])
@pytest.mark.parametrize('offset_seconds, expected', [
    (0, 20.), (-900, 20.), (900, 20.), (-901, 10.), (901, 10.),
])
def test_snapping_exact_match_and_tolerance(parameter_flows, with_sim, tz, offset_seconds, expected):
    daily, sim = [frame.tz_localize(tz) for frame in parameter_flows]
    target = pd.Timestamp('2020-01-01 06:00', tz=tz)
    inst = pd.DataFrame({'flow': [20., 30.]}, index=pd.DatetimeIndex([
        target + pd.Timedelta(seconds=offset_seconds), target + pd.Timedelta(hours=6, minutes=30)
    ]))
    original = inst.copy(deep=True)
    result = AdjustQ(daily, inst, sim if with_sim else None,
                     dt_hours=None if with_sim else 6, max_iterations=0).adjustq
    assert result.loc[target] == expected
    pd.testing.assert_frame_equal(inst, original)


# Check that equally close observations select the earlier timestamp, using fallback
# when its flow is zero or missing.
@pytest.mark.parametrize('with_sim', [False, True])
@pytest.mark.parametrize('first_flow', [20., 0., np.nan])
def test_snapping_ties_prefer_earlier_timestamp(parameter_flows, with_sim, first_flow):
    daily, sim = parameter_flows
    target = pd.Timestamp('2020-01-01 06:00')
    inst = pd.DataFrame({'flow': [first_flow, 30.]}, index=pd.DatetimeIndex([
        target - pd.Timedelta(minutes=10), target + pd.Timedelta(minutes=10)
    ]))
    result = AdjustQ(daily, inst, sim if with_sim else None,
                     dt_hours=None if with_sim else 6, max_iterations=0).adjustq
    expected = first_flow if first_flow > 0 else 10.
    assert result.loc[target] == expected


# Check that the nearest observation is selected and zero or missing values use fallback
# rather than a farther observation.
@pytest.mark.parametrize('with_sim', [False, True])
@pytest.mark.parametrize('nearest_flow', [20., 0., np.nan])
def test_snapping_and_fallback_in_both_paths(parameter_flows, with_sim, nearest_flow):
    daily, sim = parameter_flows
    inst = pd.DataFrame({'flow': [nearest_flow, 99.]}, index=pd.to_datetime([
        '2020-01-01 05:55', '2020-01-01 06:10'
    ]))
    original = inst.copy(deep=True)
    result = AdjustQ(daily, inst, sim if with_sim else None,
                     dt_hours=None if with_sim else 6, max_iterations=0).adjustq
    # Zero/missing nearest flow uses simulation or daily fallback (both 10),
    # never the farther observation of 99.
    expected = nearest_flow if nearest_flow > 0 else 10.
    assert result.loc['2020-01-01 06:00'] == expected
    pd.testing.assert_frame_equal(inst, original)




# Check that daily-only output covers every timestep of the final day and repeats each
# supplied daily flow correctly.
@pytest.mark.parametrize('dt_hours', [1, 2, 3, 4, 6, 8, 12, 24])
def test_no_sim_grid_includes_full_final_day(dt_hours):
    daily = pd.DataFrame({'flow': [10., 20.]}, index=pd.to_datetime(['2020-01-01', '2020-01-02']))
    inst = daily * 0
    result = AdjustQ(daily_flow=daily, dt_hours=dt_hours, max_iterations=0).adjustq
    if dt_hours == 24:
        expected_index = daily.index
        expected_values = [10., 20.]
    else:
        expected_index = pd.date_range(pd.Timestamp('2020-01-01') + pd.Timedelta(hours=dt_hours),
                                       '2020-01-03', freq=f'{dt_hours}h')
        expected_values = np.repeat([10., 20.], 24 // dt_hours)
    pd.testing.assert_index_equal(result.index, expected_index.as_unit('ns'), check_names=False)
    np.testing.assert_array_equal(result.to_numpy(), expected_values)
    assert result.index.tz is None


# Check that absent daily dates stay missing except where instantaneous observations
# supply flow, and emit a warning.
@pytest.mark.parametrize('dt_hours', [1, 2, 3, 4, 6, 8, 12, 24])
def test_absent_daily_dates_are_not_forward_filled(dt_hours):
    daily = pd.DataFrame({'flow': [10., 30.]}, index=pd.to_datetime(['2020-01-01', '2020-01-03']))
    target = pd.Timestamp('2020-01-02') + pd.Timedelta(hours=0 if dt_hours == 24 else dt_hours)
    inst = pd.DataFrame({'flow': [25., 0.]}, index=pd.DatetimeIndex([target, pd.Timestamp('2020-01-04')]))
    with warnings.catch_warnings(record=True) as caught:
        warnings.simplefilter('always')
        result = AdjustQ(daily, inst, dt_hours=dt_hours, max_iterations=0).adjustq
    assert len(caught) == 1
    assert result.loc[target] == 25.
    # Only the supplied instantaneous observation can populate the absent day.
    absent_grid = pd.date_range('2020-01-02', periods=24 // dt_hours, freq=f'{dt_hours}h')
    if dt_hours != 24:
        absent_grid += pd.Timedelta(hours=dt_hours)
    pd.testing.assert_index_equal(result.index.intersection(absent_grid), absent_grid.as_unit('ns'), check_names=False)
    assert result.loc[absent_grid.drop(target)].isna().all()


# Check that simulation-only output preserves the original timestamp phase, bounds, and
# flow values.
@pytest.mark.parametrize('dt_hours', [1, 2, 3, 4, 6, 8, 12, 24])
@pytest.mark.parametrize('phase_hours', [0, 0.5])
def test_sim_grid_preserves_phase_without_extending_edges(dt_hours, phase_hours):
    phase = pd.Timedelta(hours=phase_hours)
    start = pd.Timestamp('2020-01-01') + phase
    sim_index = pd.date_range(start, start + pd.Timedelta(days=1), freq=f'{dt_hours}h')
    sim = pd.DataFrame({'flow': np.arange(len(sim_index), dtype=float) + 10.}, index=sim_index)
    result = AdjustQ(nwsrfs_sim=sim).adjustq
    pd.testing.assert_series_equal(result, sim.flow.set_axis(sim.index.as_unit('ns')), check_names=False)
    assert result.index.tz is None


# Check that a shifted 12-hour grid uses daily fallback before simulation coverage
# without extending simulation values.
def test_shifted_12_hour_grid_uses_daily_fallback_without_extension():
    daily = pd.DataFrame({'flow': [10., 20.]}, index=pd.to_datetime(['2020-01-01', '2020-01-02']))
    sim = pd.DataFrame({'flow': [30., 40., 50.]}, index=pd.date_range('2020-01-01 18:00', periods=3, freq='12h'))
    result = AdjustQ(daily_flow=daily, nwsrfs_sim=sim, max_iterations=0).adjustq
    expected_index = pd.date_range('2020-01-01 06:00', '2020-01-02 18:00', freq='12h')
    pd.testing.assert_index_equal(result.index, expected_index.as_unit('ns'), check_names=False)
    np.testing.assert_array_equal(result, [10., 30., 40., 50.])


# Check that partial or entirely missing flows retain the full grid and warn once, with
# no repeated warning on cached access.
@pytest.mark.parametrize('all_missing', [False, True])
def test_missing_flow_retains_full_grid_and_warns(all_missing):
    dates = pd.date_range('2020-01-01', periods=5)
    daily = pd.DataFrame({'flow': [np.nan] * 5 if all_missing else [10., 10., np.nan, 10., 10.]}, index=dates)
    inst = pd.DataFrame({'flow': [np.nan, np.nan]}, index=dates[[0, -1]])
    model = AdjustQ(daily, inst, dt_hours=6)
    with pytest.warns(UserWarning, match='returned timeseries contains .*missing timestep') as caught:
        result = model.adjustq
    assert len(caught) == 1
    expected_index = pd.date_range('2020-01-01', '2020-01-06', freq='6h')
    pd.testing.assert_index_equal(result.index, expected_index.as_unit('ns'), check_names=False)
    expected_missing = np.r_[True, np.repeat(daily.flow.isna().to_numpy(), 4)]
    np.testing.assert_array_equal(result.isna(), expected_missing)
    assert np.isfinite(result.dropna()).all()
    # Accessing the cached result does not repeat the warning.
    with warnings.catch_warnings(record=True) as caught:
        warnings.simplefilter('always')
        assert model.adjustq is result
    assert not caught


# Check that simulation values fill only their covered timestamps and uncovered output
# remains missing with a warning.
def test_simulation_leaves_uncovered_observations_missing_and_warns():
    daily = pd.DataFrame({'flow': [np.nan, np.nan]}, index=pd.date_range('2020-01-01', periods=2))
    inst = daily.copy()
    sim = pd.DataFrame({'flow': np.arange(8, dtype=float) + 10.}, index=pd.date_range('2020-01-01', periods=8, freq='6h'))
    with warnings.catch_warnings(record=True) as caught:
        warnings.simplefilter('always')
        result = AdjustQ(daily, inst, nwsrfs_sim=sim).adjustq
    assert len(caught) == 1
    assert '1 missing timestep' in str(caught[0].message)
    expected = sim.flow.reindex(pd.date_range('2020-01-01', '2020-01-03', freq='6h'))
    expected.index = expected.index.as_unit('ns')
    pd.testing.assert_series_equal(result, expected, check_names=False)


# Check small-gap ratio and difference interpolation, including safeguards for zero
# simulations and extreme ratios, at every timestep.
@pytest.mark.parametrize('dt_hours', [1, 2, 3, 4, 6, 8, 12, 24])
@pytest.mark.parametrize('sim_values, obs_values, method, expected', [
    ([10., 20., 10.], [20., 30.], 'ratio', [20., 50., 30.]),
    ([10., 20., 10.], [20., 30.], 'difference', [20., 35., 30.]),
    ([0., 20., 0.], [5., 15.], 'ratio', [5., 30., 15.]),
    ([0., 20., 10.], [5., 15.], 'ratio', [5., 25., 15.]),
    ([10., 20., 10.], [10., 40.], 'ratio', [10., 35., 40.]),
    ([10., 20., 10.], [60., 60.], 'ratio', [60., 70., 60.]),
])
def test_small_gap_interpolation_and_safeguards(dt_hours,
                                               sim_values, obs_values, method, expected):
    index = pd.date_range('2020-01-01', periods=3, freq=f'{dt_hours}h')
    sim = pd.DataFrame({'flow': sim_values}, index=index)
    inst = pd.DataFrame({'flow': obs_values}, index=index[[0, 2]])
    daily = pd.DataFrame({'flow': [np.nan, np.nan]}, index=pd.date_range('2020-01-01', periods=2))
    result = AdjustQ(daily, inst, sim, blend=3, interp_type=method, max_iterations=0).adjustq
    np.testing.assert_allclose(result.loc[index], expected)
    assert np.isfinite(result.loc[index]).all()
    assert result.loc[result.index.difference(index)].isna().all()


# Check that ratios exactly at each safeguard threshold still use ratio interpolation,
# while values just above either threshold switch to difference interpolation.
@pytest.mark.parametrize('obs_values, expected_middle', [
    pytest.param([10., 30.], 40., id='ratio-difference-equals-two'),
    pytest.param([10., 30.01], 30.005, id='ratio-difference-above-two'),
    pytest.param([50., 50.], 100., id='maximum-ratio-equals-five'),
    pytest.param([50.01, 50.01], 60.01, id='maximum-ratio-above-five'),
])
def test_small_gap_ratio_safeguard_boundaries(obs_values, expected_middle):
    index = pd.date_range('2020-01-01', periods=3, freq='6h')
    sim = pd.DataFrame({'flow': [10., 20., 10.]}, index=index)
    inst = pd.DataFrame({'flow': obs_values}, index=index[[0, -1]])
    result = AdjustQ(inst_flow=inst, nwsrfs_sim=sim, blend=3,
                     interp_type='ratio').adjustq
    np.testing.assert_allclose(result, [obs_values[0], expected_middle, obs_values[1]])


# Check large-gap blending, overlapping blend windows, and unadjusted simulation
# fallback when blending is disabled.
@pytest.mark.parametrize('dt_hours', [1, 2, 3, 4, 6, 8, 12, 24])
@pytest.mark.parametrize('blend', [0, 3])
def test_large_gap_blending_and_zero_blend(dt_hours, blend):
    index = pd.date_range('2020-01-01', periods=6, freq=f'{dt_hours}h')
    sim = pd.DataFrame({'flow': [10.] * 6}, index=index)
    inst = pd.DataFrame({'flow': [20., 40.]}, index=index[[0, 5]])
    daily = pd.DataFrame({'flow': [np.nan, np.nan]}, index=pd.date_range('2020-01-01', periods=2))
    result = AdjustQ(daily, inst, sim, blend=blend, max_iterations=0).adjustq
    # For blend=3 the front window overwrites the back window at positions 2–3.
    expected = [20., 10., 10., 10., 10., 40.] if blend == 0 else [20., 50/3, 40/3, 10., 30., 40.]
    np.testing.assert_allclose(result.loc[index], expected)


# Check that a missing endpoint difference skips blending on that side without erasing
# its observed flow.
@pytest.mark.parametrize('missing_endpoint', [0, 4])
def test_large_gap_skips_missing_endpoint_difference(parameter_flows, missing_endpoint):
    model = AdjustQ(*parameter_flows, dt_hours=6, blend=2, max_iterations=0)
    index = pd.date_range('2020-01-01', periods=5, freq='6h')
    working = pd.DataFrame({'simulated': 10., 'Inst_Difference': [10., np.nan, np.nan, np.nan, 20.],
                            'AdjustQ_Inst': [20., np.nan, np.nan, np.nan, 30.]}, index=index)
    working.loc[index[missing_endpoint], 'Inst_Difference'] = np.nan
    gaps = pd.DataFrame({'Period_Gap': [4]}, index=index[[4]])
    result = model._adjustq_inst_largegaps(working, gaps)
    # Skipping a missing difference must not erase the existing endpoint flow.
    assert result.loc[index[missing_endpoint], 'AdjustQ_Inst'] == (20. if missing_endpoint == 0 else 30.)
    assert pd.isna(result.loc[index[1 if missing_endpoint == 0 else 3], 'AdjustQ_Inst'])
    assert result.loc[index[3 if missing_endpoint == 0 else 1], 'AdjustQ_Inst'] == (20. if missing_endpoint == 0 else 15.)


# Check that consecutive large gaps apply their blending corrections in chronological
# order.
def test_large_gaps_process_chronologically(parameter_flows):
    model = AdjustQ(*parameter_flows, dt_hours=6, blend=3, max_iterations=0)
    index = pd.date_range('2020-01-01', periods=7, freq='6h')
    working = pd.DataFrame({'simulated': 10., 'Inst_Difference': [10., np.nan, np.nan, 20., np.nan, np.nan, 30.],
                            'AdjustQ_Inst': [20., np.nan, np.nan, 30., np.nan, np.nan, 40.]}, index=index)
    # adjustq_calc supplies gaps in chronological order; the later gap applies last.
    gaps = pd.DataFrame({'Period_Gap': [3, 3]}, index=index[[3, 6]])
    result = model._adjustq_inst_largegaps(working, gaps)
    np.testing.assert_allclose(result.AdjustQ_Inst, [20., 50/3, 40/3, 30., 70/3, 50/3, 40.])


# Check that a missing endpoint ratio makes small-gap interpolation fall back to flow
# differences.
def test_small_gap_nan_ratio_uses_difference(parameter_flows):
    model = AdjustQ(*parameter_flows, dt_hours=6, blend=3, max_iterations=0)
    index = pd.date_range('2020-01-01', periods=3, freq='6h')
    working = pd.DataFrame({'simulated': [10., 20., 10.], 'Inst_Ratio': [np.nan, np.nan, 2.],
                            'Inst_Difference': [5., np.nan, 10.], 'AdjustQ_Inst': [15., np.nan, 20.]}, index=index)
    gaps = pd.DataFrame({'Period_Gap': [2]}, index=index[[2]])
    result = model._adjustq_inst_smallgaps(working, gaps)
    np.testing.assert_allclose(result.AdjustQ_Inst, [15., 27.5, 20.])


# Check that daily correction averages adjacent day ratios at shared midnight samples
# and uses the available ratio at outer boundaries.
@pytest.mark.parametrize('dt_hours', [1, 2, 3, 4, 6, 8, 12])
def test_daily_correction_midnight_weights_and_adjacent_ratios(dt_hours):
    daily = pd.DataFrame({'flow': [20., 40.]}, index=pd.date_range('2020-01-01', periods=2))
    model = AdjustQ(daily, daily, dt_hours=dt_hours, max_iterations=1)
    k = 24 // dt_hours
    index = pd.date_range('2020-01-01', '2020-01-03', freq=f'{dt_hours}h')
    working = pd.DataFrame({'AdjustQ_Inst': 10.}, index=index)
    result = model._adjustq_daily(working)
    # The shared midnight averages day ratios 2 and 4; outer boundaries use
    # their sole available day. Every interior value uses its own day's ratio.
    expected = np.r_[np.repeat(20., k), 30., np.repeat(40., k)]
    np.testing.assert_allclose(result.AdjustQ_Inst, expected)


# Check that a loose tolerance stops after one correction pass, while zero tolerance
# requires the second pass allowed by the iteration limit.
@pytest.mark.parametrize('error_tol, expected', [
    pytest.param(3., [20.] * 4 + [30.] + [40.] * 4, id='stop-after-first-pass'),
    pytest.param(0., [320 / 17] * 4 + [15600 / 527] + [1280 / 31] * 4,
                 id='stop-at-two-pass-limit'),
])
def test_daily_correction_respects_error_tolerance(error_tol, expected):
    daily = pd.DataFrame({'flow': [20., 40.]},
                         index=pd.date_range('2020-01-01', periods=2))
    index = pd.date_range('2020-01-01', periods=9, freq='6h')
    sim = pd.DataFrame({'flow': 10.}, index=index)
    result = AdjustQ(daily_flow=daily, nwsrfs_sim=sim,
                     error_tol=error_tol, max_iterations=2).adjustq
    # Initial maximum relative error is 3. After pass one the weighted daily means
    # are 85/4 and 155/4, so pass two uses ratios 16/17 and 32/31. Their average
    # scales the shared midnight; all other samples use their own day's ratio.
    np.testing.assert_allclose(result, expected)


# Check that all supported timesteps produce regular, finite, nonnegative output
# matching observed daily volumes within 2%.
@pytest.mark.parametrize('dt_hours', [1, 2, 3, 4, 6, 8, 12, 24])
@pytest.mark.parametrize('with_sim', [False, True])
def test_all_timesteps_match_daily_volume(dt_hours, with_sim):
    dates = pd.date_range('2020-01-01', periods=12)
    daily = pd.DataFrame({'flow': 100 + 25 * np.sin(np.arange(12) * 0.6)}, index=dates)
    inst_index = pd.date_range('2020-01-01', '2020-01-13', freq='h')
    inst = pd.DataFrame({'flow': 90 + 20 * np.sin(np.arange(len(inst_index)) * 2*np.pi/24)}, index=inst_index)
    inst = inst.drop(inst.index[30:45]).drop(inst.index[150:195], errors='ignore')
    sim_index = pd.date_range('2020-01-01', '2020-01-13', freq=f'{dt_hours}h')
    sim = pd.DataFrame({'flow': 80.}, index=sim_index) if with_sim else None
    result = AdjustQ(daily, inst, sim, dt_hours=None if sim is not None else dt_hours, max_iterations=25).adjustq
    assert result.index.to_series().diff().dropna().eq(pd.Timedelta(hours=dt_hours)).all()
    assert np.isfinite(result).all()
    assert (result >= 0).all()
    k = 24 // dt_hours
    for date, target in daily.flow.items():
        if dt_hours == 24:
            actual = result.loc[date]
        else:
            window = pd.date_range(date, date + pd.Timedelta(days=1), freq=f'{dt_hours}h')
            if not window.isin(result.index).all():
                continue
            values = result.loc[window].to_numpy()
            actual = (0.5 * values[0] + values[1:-1].sum() + 0.5 * values[-1]) / k
        assert abs(actual-target)/target < 0.02


# Check that shifted grids without midnight samples correct complete calendar days using
# arithmetic means and leave partial days unchanged.
@pytest.mark.parametrize('dt_hours, phase_hours', [(12, 6), (6, 0.5), (1, 0.5)])
def test_arithmetic_daily_means_skip_partial_days(dt_hours, phase_hours):
    # R currently lets an incomplete day poison the other day means via NA
    # indexing, and detects 00:30 as midnight. Python follows the intended rule:
    # correct complete calendar days on grids with no actual midnight samples.
    daily = pd.DataFrame({'flow': [20., 40., 80.]}, index=pd.date_range('2020-01-01', periods=3))
    model = AdjustQ(daily, daily, dt_hours=dt_hours, max_iterations=15)
    start = pd.Timestamp('2020-01-01') + pd.Timedelta(hours=phase_hours)
    index = pd.date_range(start, start + pd.Timedelta(days=2), freq=f'{dt_hours}h')
    result = model._adjustq_daily(pd.DataFrame({'AdjustQ_Inst': 10.}, index=index))
    expected = np.r_[np.repeat(20., 24//dt_hours), np.repeat(40., 24//dt_hours),
                     10.]
    np.testing.assert_allclose(result.AdjustQ_Inst, expected)


# Check that daily correction leaves flows unchanged when calculated daily means are
# zero, negative, or missing.
@pytest.mark.parametrize('dt_hours', [6, 12])
@pytest.mark.parametrize('flow', [0., -10., np.nan])
def test_nonpositive_or_missing_daily_means_are_not_scaled(dt_hours, flow):
    daily = pd.DataFrame({'flow': [20., 40.]}, index=pd.date_range('2020-01-01', periods=2))
    model = AdjustQ(daily, daily, dt_hours=dt_hours)
    index = pd.date_range('2020-01-01', '2020-01-03', freq=f'{dt_hours}h')
    working = pd.DataFrame({'AdjustQ_Inst': flow}, index=index)
    pd.testing.assert_frame_equal(model._adjustq_daily(working.copy()), working)


# Check that daily correction scales complete days on either side of a missing interval
# without filling that interval.
def test_daily_correction_preserves_missing_flows_between_complete_days():
    daily = pd.DataFrame({'flow': [20., 999., 40.]}, index=pd.date_range('2020-01-01', periods=3))
    model = AdjustQ(daily, daily, dt_hours=6, max_iterations=1)
    index = pd.date_range('2020-01-01', '2020-01-04', freq='6h')
    working = pd.DataFrame({'AdjustQ_Inst': [10.] * 5 + [np.nan] * 3 + [10.] * 5}, index=index)
    result = model._adjustq_daily(working)
    np.testing.assert_allclose(result.AdjustQ_Inst, [20.] * 5 + [np.nan] * 3 + [40.] * 5, equal_nan=True)


# Check that missing daily targets or a zero iteration limit leave the working flows
# unchanged.
@pytest.mark.parametrize('dt_hours', [6, 12, 24])
def test_missing_daily_observations_and_zero_iterations_leave_flows_unchanged(dt_hours):
    daily = pd.DataFrame({'flow': [np.nan, np.nan]}, index=pd.date_range('2020-01-01', periods=2))
    index = pd.date_range('2020-01-01', '2020-01-03', freq=f'{dt_hours}h')
    working = pd.DataFrame({'AdjustQ_Inst': np.arange(len(index), dtype=float) + 1}, index=index)
    model = AdjustQ(daily, daily, dt_hours=dt_hours)
    pd.testing.assert_frame_equal(model._adjustq_daily(working.copy()), working)
    model = AdjustQ(daily.fillna(100.), daily, dt_hours=dt_hours, max_iterations=0)
    pd.testing.assert_frame_equal(model._adjustq_daily(working.copy()), working)


# Check that negative flows produced by difference interpolation are clipped to zero in
# hourly and daily output; the finalization test covers six-hour output.
@pytest.mark.parametrize('dt_hours', [1, 24])
def test_negative_gap_results_are_clipped_after_daily_correction(dt_hours):
    daily = pd.DataFrame({'flow': [np.nan, np.nan]}, index=pd.date_range('2020-01-01', periods=2))
    index = pd.date_range('2020-01-01', periods=3, freq=f'{dt_hours}h')
    sim = pd.DataFrame({'flow': [100., 1., 100.]}, index=index)
    inst = pd.DataFrame({'flow': [1., 1.]}, index=index[[0, 2]])
    result = AdjustQ(daily, inst, sim, blend=3, interp_type='difference').adjustq
    np.testing.assert_allclose(result.loc[index], [1., 0., 1.])


# Check that a negative interpolated flow contributes to daily correction before final
# clipping, including its effect on the midnight shared with the next day.
def test_negative_gap_is_clipped_only_after_active_daily_correction():
    daily = pd.DataFrame({'flow': [10.5, 10.]},
                         index=pd.date_range('2020-01-01', periods=2))
    index = pd.date_range('2020-01-01', periods=9, freq='6h')
    sim = pd.DataFrame({'flow': [20., 1., 20.] + [10.] * 6}, index=index)
    inst = pd.DataFrame({'flow': [10., 10.]}, index=index[[0, 2]])
    result = AdjustQ(daily, inst, sim, blend=3, interp_type='difference',
                     max_iterations=1).adjustq
    # Interpolation gives [10, -9, 10, 10, 10] on day one. Its half-weighted mean
    # is 21/4, giving a correction ratio of 2; day two's ratio is 1. The shared
    # midnight becomes 15, and only after correction does -18 become zero.
    np.testing.assert_allclose(result, [20., 0., 20., 20., 15., 10., 10., 10., 10.])


# Check that daily means give half weight to both midnight endpoints when their flows
# differ.
@pytest.mark.parametrize('dt_hours', [1, 2, 3, 4, 6, 8, 12])
def test_daily_mean_half_weights_with_unequal_endpoints(dt_hours):
    k = 24 // dt_hours
    index = pd.date_range('2020-01-01', '2020-01-02', freq=f'{dt_hours}h')
    values = (np.arange(k + 1, dtype=float) + 1) ** 2
    weighted_mean = (0.5*values[0] + values[1:-1].sum() + 0.5*values[-1]) / k
    daily = pd.DataFrame({'flow': [weighted_mean * 2, np.nan]}, index=index[[0, -1]])
    model = AdjustQ(daily, daily, dt_hours=dt_hours, max_iterations=1)
    result = model._adjustq_daily(pd.DataFrame({'AdjustQ_Inst': values}, index=index))
    np.testing.assert_allclose(result.AdjustQ_Inst, values * 2)


# Check that 24-hour correction directly assigns available daily observations, preserves
# fallback for missing dates, and respects zero iterations.
@pytest.mark.parametrize('phase_hours', [0, 6])
@pytest.mark.parametrize('max_iterations', [0, 1, 15])
def test_daily_timestep_assigns_observations_directly(phase_hours, max_iterations):
    # Jan 4 is explicitly missing; Jan 5 is absent. Both retain fallback values.
    daily = pd.DataFrame({'flow': [20., 30., 0., np.nan]},
                         index=pd.date_range('2020-01-01', periods=4))
    model = AdjustQ(daily, daily, dt_hours=24, max_iterations=max_iterations)
    index = pd.date_range('2020-01-01', periods=6) + pd.Timedelta(hours=phase_hours)
    working = pd.DataFrame({'AdjustQ_Inst': [0., np.nan, 10., 40., 50., np.nan]}, index=index)
    original = working.copy()
    result = model._adjustq_daily(working)
    if max_iterations == 0:
        pd.testing.assert_frame_equal(result, original)
    else:
        np.testing.assert_allclose(result.AdjustQ_Inst, [20., 30., 0., 40., 50., np.nan], equal_nan=True)
    pd.testing.assert_index_equal(result.index, index)


# Check that 24-hour output prioritizes daily observations, including zero, and uses
# instantaneous flow when the daily value is missing.
@pytest.mark.parametrize('with_sim', [False, True])
def test_daily_timestep_observation_priority_in_output(with_sim):
    daily = pd.DataFrame({'flow': [20., np.nan, 0.]}, index=pd.date_range('2020-01-01', periods=3))
    inst = pd.DataFrame({'flow': [10., 15., 10.]}, index=daily.index)
    sim = pd.DataFrame({'flow': [5., 5., 5.]}, index=daily.index) if with_sim else None
    result = AdjustQ(daily, inst, sim, dt_hours=None if sim is not None else 24).adjustq
    np.testing.assert_allclose(result, [20., 15., 0.])


# Check that every nonempty combination of flow sources is prepared correctly and
# omitted sources remain absent.
@pytest.mark.parametrize('supplied', [
    (True, False, False), (False, True, False), (False, False, True),
    (True, True, False), (True, False, True), (False, True, True), (True, True, True),
])
def test_optional_input_preparation(parameter_flows, supplied):
    daily, inst = parameter_flows
    sources = [daily, inst, inst]
    names = ['daily_flow', 'inst_flow', 'nwsrfs_sim']
    inputs = {name: frame for name, frame, present in zip(names, sources, supplied) if present}
    model = AdjustQ(**inputs, dt_hours=None if supplied[2] else 6)
    assert model.dt_hours == 6
    for attribute, frame, present in zip(['obs_daily', 'obs_inst', 'sim'], sources, supplied):
        actual = getattr(model, attribute)
        if present:
            pd.testing.assert_series_equal(actual, frame.iloc[:, 0].set_axis(frame.index.as_unit('ns')))
        else:
            assert actual is None


# Check that construction fails when no flow source is supplied, even with an explicit
# timestep.
@pytest.mark.parametrize('dt_hours', [None, 6])
def test_all_inputs_omitted_rejected(dt_hours):
    with pytest.raises(ValueError, match='At least one'):
        AdjustQ(dt_hours=dt_hours)


# Check that an explicitly empty source supplied alone is rejected rather than treated
# as omitted; the row-count test covers empty sources alongside valid ones.
@pytest.mark.parametrize('argument', ['daily_flow', 'inst_flow', 'nwsrfs_sim'])
def test_supplied_empty_input_is_not_omission(parameter_flows, argument):
    _, inst = parameter_flows
    with pytest.raises(ValueError, match='at least two rows'):
        AdjustQ(**{argument: inst.iloc[:0]}, dt_hours=None if argument == "nwsrfs_sim" else 6)


# Check that an all-missing observation series is retained as a supplied source rather
# than treated as omitted.
def test_all_nan_observations_are_supplied_inputs(parameter_flows):
    daily, _ = parameter_flows
    model = AdjustQ(daily_flow=daily * np.nan, dt_hours=6)
    assert model.obs_daily is not None
    assert model.obs_daily.isna().all()


# Check that daily formatting maps values to aligned and shifted grids, preserves
# missing dates, and leaves source data unchanged.
@pytest.mark.parametrize('dt_hours', [1, 2, 3, 4, 6, 8, 12, 24])
@pytest.mark.parametrize('shifted', [False, True])
def test_daily_formatter_phase_mapping_and_missing_dates(dt_hours, shifted):
    daily = pd.DataFrame({'flow': [10., 30.]}, index=pd.to_datetime(['2020-01-01', '2020-01-03']))
    model = AdjustQ(daily_flow=daily, dt_hours=dt_hours)
    phase = pd.Timedelta(hours=dt_hours / 2 if shifted else 0)
    grid = pd.date_range(pd.Timestamp('2019-12-31') + phase,
                         pd.Timestamp('2020-01-05') + phase, freq=f'{dt_hours}h', name='target', unit='ns')
    original = model.obs_daily.copy(deep=True)
    result = model._format_daily_flow(grid)
    expected = pd.Series(np.nan, index=grid, name='daily_flow')
    for date, value in daily.flow.items():
        if dt_hours == 24:
            samples = pd.DatetimeIndex([date + phase])
        else:
            first = date + (phase if shifted else pd.Timedelta(hours=dt_hours))
            samples = pd.date_range(first, periods=24 // dt_hours, freq=f'{dt_hours}h')
        expected.loc[samples] = value
    pd.testing.assert_series_equal(result, expected)
    pd.testing.assert_series_equal(model.obs_daily, original)


# Check that instantaneous formatting preserves the target grid and source data while
# applying snapping, tie-breaking, and missing-flow rules.
@pytest.mark.parametrize('first_flow', [20., 0., np.nan])
def test_inst_formatter_preserves_grid_and_selection_rules(first_flow):
    inst = pd.DataFrame({'flow': [first_flow, 99., 30., 40.]}, index=pd.to_datetime([
        '2020-01-01 05:50', '2020-01-01 06:10', '2020-01-01 12:15', '2020-01-01 18:15:01'
    ], format='mixed'))
    model = AdjustQ(inst_flow=inst, dt_hours=6)
    grid = pd.date_range('2020-01-01', periods=5, freq='6h', name='target', unit='ns')
    original = model.obs_inst.copy(deep=True)
    result = model._format_inst_flow(grid)
    selected = first_flow if first_flow > 0 else np.nan
    expected = pd.Series([np.nan, selected, 30., np.nan, np.nan], index=grid, name='observed')
    pd.testing.assert_series_equal(result, expected)
    pd.testing.assert_series_equal(model.obs_inst, original)


# Check that simulation formatting preserves zeros, leaves out-of-range timestamps
# missing, and returns data independent of the source.
@pytest.mark.parametrize('dt_hours', [1, 2, 3, 4, 6, 8, 12, 24])
def test_sim_formatter_does_not_extend_values(dt_hours):
    index = pd.date_range('2020-01-01 03:00', periods=3, freq=f'{dt_hours}h')
    sim = pd.DataFrame({'flow': [0., 20., 30.]}, index=index)
    model = AdjustQ(nwsrfs_sim=sim)
    step = pd.Timedelta(hours=dt_hours)
    grid = pd.date_range(index[0]-step, index[-1]+step, freq=step, name='target', unit='ns')
    original = model.sim.copy(deep=True)
    result = model._format_sim_flow(grid)
    expected = pd.Series([np.nan, 0., 20., 30., np.nan], index=grid, name='simulated')
    pd.testing.assert_series_equal(result, expected)
    result.iloc[1] = 999.
    pd.testing.assert_series_equal(model.sim, original)


# Check that formatting an omitted source returns an all-missing series with the
# requested grid and correct name.
@pytest.mark.parametrize('method, name', [('_format_daily_flow', 'daily_flow'),
                                         ('_format_inst_flow', 'observed'),
                                         ('_format_sim_flow', 'simulated')])
def test_omitted_source_formatter_returns_nan(parameter_flows, method, name):
    daily, inst = parameter_flows
    model = AdjustQ(inst_flow=inst, dt_hours=6) if name == 'daily_flow' else AdjustQ(daily_flow=daily, dt_hours=6)
    grid = pd.date_range('2020-01-01', periods=8, freq='6h', name='target', unit='ns')
    expected = pd.Series(np.nan, index=grid, name=name)
    pd.testing.assert_series_equal(getattr(model, method)(grid), expected)


# Check that each source formatter produces identical values whether the other sources
# are present or absent.
def test_formatters_do_not_depend_on_other_sources(parameter_flows):
    daily, inst = parameter_flows
    together = AdjustQ(daily, inst, inst)
    grid = pd.date_range('2020-01-01', '2020-01-04', freq='6h', name='target', unit='ns')
    for argument, source, method in [('daily_flow', daily, '_format_daily_flow'),
                                      ('inst_flow', inst, '_format_inst_flow'),
                                      ('nwsrfs_sim', inst, '_format_sim_flow')]:
        alone = AdjustQ(**{argument: source}, dt_hours=None if argument == "nwsrfs_sim" else 6)
        pd.testing.assert_series_equal(getattr(alone, method)(grid), getattr(together, method)(grid))


# Check output grid bounds and phase for every source combination and timestep,
# including missing-flow warnings and result caching.
@pytest.mark.parametrize('dt_hours', [1, 2, 3, 4, 6, 8, 12, 24])
@pytest.mark.parametrize('supplied', [
    (True, False, False), (False, True, False), (False, False, True),
    (True, True, False), (True, False, True), (False, True, True), (True, True, True),
])
def test_shared_grid_all_source_combinations(dt_hours, supplied):
    has_daily, has_inst, has_sim = supplied
    step = pd.Timedelta(hours=dt_hours)
    phase = step / 2 if has_sim else pd.Timedelta(0)
    daily = pd.DataFrame({'flow': [10., 20.]}, index=pd.to_datetime(['2020-01-02', '2020-01-03']))
    inst = pd.DataFrame({'flow': [30., np.nan]}, index=pd.to_datetime(['2020-01-01', '2020-01-06']))
    sim = pd.DataFrame({'flow': 40.}, index=pd.date_range(
        pd.Timestamp('2020-01-03') + phase, pd.Timestamp('2020-01-04') + phase, freq=step))
    model = AdjustQ(daily if has_daily else None, inst if has_inst else None,
                    sim if has_sim else None, dt_hours=None if has_sim else dt_hours, max_iterations=0)
    bounds = []
    if has_daily:
        if not has_sim and dt_hours < 24:
            bounds.append((pd.Timestamp('2020-01-02') + step, pd.Timestamp('2020-01-04')))
        else:
            bounds.append((pd.Timestamp('2020-01-02') + phase,
                           pd.Timestamp('2020-01-04') - step + phase))
    if has_inst:
        bounds.append((pd.Timestamp('2020-01-01') - phase, pd.Timestamp('2020-01-06') + phase))
    if has_sim:
        bounds.append((sim.index[0], sim.index[-1]))
    expected = pd.date_range(min(a for a, _ in bounds), max(b for _, b in bounds), freq=step)
    with warnings.catch_warnings(record=True) as caught:
        warnings.simplefilter('always')
        result = model.adjustq
        assert model.adjustq is result
    pd.testing.assert_index_equal(result.index.as_unit('ns'), expected.as_unit('ns'), check_names=False)
    assert len(caught) == int(result.isna().any())
    if caught:
        assert f'{result.isna().sum()} missing timestep' in str(caught[0].message)
    assert result.index.tz is None


# Check that gap adjustment preserves observations outside simulation coverage and
# leaves unsupported gaps missing for different blend settings.
@pytest.mark.parametrize('blend', [0, 3, 10])
def test_observations_outside_simulation_survive_gap_adjustment(blend):
    inst = pd.DataFrame({'flow': [20., 40.]}, index=pd.to_datetime(['2020-01-01', '2020-01-02']))
    sim = pd.DataFrame({'flow': [10., 15.]}, index=pd.date_range('2020-01-01 06:00', periods=2, freq='6h'))
    with pytest.warns(UserWarning, match='1 missing timestep'):
        result = AdjustQ(inst_flow=inst, nwsrfs_sim=sim, blend=blend).adjustq
    np.testing.assert_allclose(result, [20., 10., 15., np.nan, 40.], equal_nan=True)


# Check that separated daily and simulation periods retain their values and the
# intervening gap remains missing with a warning.
def test_disjoint_sources_keep_intervening_gap():
    daily = pd.DataFrame({'flow': [10., 20.]}, index=pd.date_range('2020-01-01', periods=2))
    sim = pd.DataFrame({'flow': [30., 40.]}, index=pd.date_range('2020-01-05 06:00', periods=2, freq='6h'))
    with pytest.warns(UserWarning, match='missing timestep'):
        result = AdjustQ(daily_flow=daily, nwsrfs_sim=sim, max_iterations=0).adjustq
    assert result.index[0] == pd.Timestamp('2020-01-01 06:00')
    assert result.index[-1] == sim.index[-1]
    np.testing.assert_array_equal(result.iloc[:8], np.repeat([10., 20.], 4))
    assert result.loc['2020-01-03 06:00':'2020-01-05 00:00'].isna().all()
    np.testing.assert_array_equal(result.loc[sim.index], [30., 40.])


# Check that daily correction leaves a short shifted grid unchanged when it contains no
# complete calendar day.
def test_daily_correction_without_complete_calendar_day(parameter_flows):
    model = AdjustQ(*parameter_flows, dt_hours=6)
    working = pd.DataFrame({'AdjustQ_Inst': [10., 20.]},
                           index=pd.date_range('2020-01-01 03:00', periods=2, freq='6h'))
    pd.testing.assert_frame_equal(model._adjustq_daily(working.copy()), working)


# Check that mixed timestamp resolutions normalize to nanoseconds without changing
# caller data, for naive and UTC timestamps.
@pytest.mark.parametrize('tz', [None, 'UTC'])
def test_preparation_normalizes_mixed_resolutions_without_mutating_inputs(tz):
    daily = pd.DataFrame({'flow': [10., 20.]},
                         index=pd.date_range('2020-01-01', periods=2, tz=tz).as_unit('s'))
    inst = pd.DataFrame({'flow': [30., 40.]},
                        index=pd.date_range('2020-01-01', periods=2, freq='6h', tz=tz).as_unit('us'))
    sim = pd.DataFrame({'flow': [50., 60.]}, index=inst.index.as_unit('ms'))
    originals = [frame.copy(deep=True) for frame in (daily, inst, sim)]
    model = AdjustQ(daily, inst, sim, max_iterations=0)
    for loaded, original in zip((model.obs_daily, model.obs_inst, model.sim), originals):
        assert loaded.index.unit == 'ns'
        pd.testing.assert_series_equal(loaded, original.iloc[:, 0].set_axis(original.index.as_unit('ns')))
    result = model.adjustq
    assert result.index.unit == 'ns'
    np.testing.assert_array_equal(result.iloc[:2], [30., 40.])
    for frame, original in zip((daily, inst, sim), originals):
        pd.testing.assert_frame_equal(frame, original)


# Check correction dispatch, caching, recalculation, output metadata, and deprecated-
# wrapper compatibility across source combinations at six-hour and daily timesteps.
@pytest.mark.parametrize('supplied', [
    (True, False, False), (False, True, False), (False, False, True),
    (True, True, False), (True, False, True), (False, True, True), (True, True, True),
])
@pytest.mark.parametrize('dt_hours', [6, 24])
@pytest.mark.parametrize('max_iterations', [0, 2])
def test_unified_calculation_dispatch_and_compatibility_wrapper(supplied, dt_hours, max_iterations, monkeypatch):
    has_daily, has_inst, has_sim = supplied
    daily = pd.DataFrame({'flow': [10., 10.]}, index=pd.date_range('2020-01-01', periods=2))
    subdaily = pd.DataFrame({'flow': 10.}, index=pd.date_range('2020-01-01', '2020-01-03', freq=f'{dt_hours}h'))
    model = AdjustQ(daily if has_daily else None, subdaily if has_inst else None,
                    subdaily if has_sim else None, dt_hours=None if has_sim else dt_hours, max_iterations=max_iterations)
    calls = []
    # Build a wrapper that records correction-method calls so the test can verify
    # dispatch and caching.
    def record_call(name):
        original = getattr(model, name)
        # Record the correction method name, then run the original method without
        # changing its result.
        def recorded(*args, **kwargs):
            calls.append(name)
            return original(*args, **kwargs)
        return recorded
    for name in ('_adjustq_inst_smallgaps', '_adjustq_inst_largegaps', '_adjustq_daily'):
        monkeypatch.setattr(model, name, record_call(name))
    expected_calls = []
    if has_inst and has_sim:
        expected_calls.extend(['_adjustq_inst_smallgaps', '_adjustq_inst_largegaps'])
    if has_daily and (has_inst or has_sim):
        expected_calls.append('_adjustq_daily')
    with warnings.catch_warnings():
        warnings.simplefilter('error')
        result = model.adjustq
        assert calls == expected_calls
        assert model.adjustq is result
        assert calls == expected_calls  # Cached access does not repeat corrections.
        calls.clear()
        pd.testing.assert_series_equal(model.adjustq_calc(), result)
        assert calls == expected_calls
    calls.clear()
    with pytest.warns(DeprecationWarning, match='inst_mean_q_merge') as caught:
        wrapped = model.inst_mean_q_merge()
    assert len(caught) == 1
    assert caught[0].filename == __file__
    assert calls == expected_calls
    pd.testing.assert_series_equal(wrapped, result)
    assert model.adjustq is wrapped
    np.testing.assert_array_equal(result, 10.)
    assert result.name == 'AdjustQ_Inst'
    assert result.index.name == 'datetime_local_tz'
    assert result.index.unit == 'ns'
    assert (result.index.to_series().diff().dropna() == pd.Timedelta(hours=dt_hours)).all()


# Check that small-gap adjustment leaves working data unchanged when simulation flow is
# missing at either endpoint.
@pytest.mark.parametrize('missing_endpoint', [0, 2])
def test_small_gap_without_endpoint_simulation_keeps_observations(parameter_flows, missing_endpoint):
    model = AdjustQ(*parameter_flows, dt_hours=6)
    index = pd.date_range('2020-01-01', periods=3, freq='6h')
    working = pd.DataFrame({'simulated': [10., 10., 10.],
                            'observed': [20., np.nan, 30.]}, index=index)
    working.loc[index[missing_endpoint], 'simulated'] = np.nan
    working['Inst_Ratio'] = working.observed / working.simulated
    working['Inst_Difference'] = working.observed - working.simulated
    working['AdjustQ_Inst'] = working.observed
    original = working.copy()
    gaps = pd.DataFrame({'Period_Gap': [2]}, index=index[[-1]])
    pd.testing.assert_frame_equal(model._adjustq_inst_smallgaps(working, gaps), original)


# Check that partially covered gaps use only available simulation values, preserve
# observations, and apply the expected blend correction.
@pytest.mark.parametrize('blend', [0, 4, 10])
@pytest.mark.parametrize('side', ['begin', 'end'])
def test_partial_simulation_gap_support(blend, side):
    index = pd.date_range('2020-01-01', periods=5, freq='6h')
    inst = pd.DataFrame({'flow': [20., 30.]}, index=index[[0, -1]])
    sim_index = index[:3] if side == 'begin' else index[2:]
    sim = pd.DataFrame({'flow': 10.}, index=sim_index)
    with pytest.warns(UserWarning, match='1 missing timestep'):
        result = AdjustQ(inst_flow=inst, nwsrfs_sim=sim, blend=blend).adjustq
    if blend == 4:
        expected = [20., 17.5, 15., np.nan, 30.] if side == 'begin' else [20., np.nan, 20., 25., 30.]
    else:
        expected = [20., 10., 10., np.nan, 30.] if side == 'begin' else [20., np.nan, 10., 10., 30.]
    np.testing.assert_allclose(result, expected, equal_nan=True)


# Check that daily correction derives ratios only from complete usable days while
# preserving missing flows and unsupported grid edges.
@pytest.mark.parametrize('phase_hours', [0, 3])
def test_daily_correction_uses_only_complete_usable_coverage(phase_hours):
    daily = pd.DataFrame({'flow': [20., 40.]}, index=pd.date_range('2020-01-01', periods=2))
    model = AdjustQ(daily_flow=daily, dt_hours=6, max_iterations=1)
    index = pd.date_range('2020-01-01', '2020-01-03', freq='6h') + pd.Timedelta(hours=phase_hours)
    working = pd.DataFrame({'AdjustQ_Inst': 10.}, index=index)
    working.iloc[1, 0] = np.nan
    result = model._adjustq_daily(working.copy()).AdjustQ_Inst
    # The first day cannot supply a ratio; the complete second day can.
    assert np.isnan(result.iloc[1])
    np.testing.assert_array_equal(result.iloc[2:4], [10., 10.])
    np.testing.assert_array_equal(result.iloc[4:8], [40., 40., 40., 40.])
    assert result.iloc[-1] == (40. if phase_hours == 0 else 10.)


# Check that a short grid starting at midnight remains unchanged when it cannot cover a
# complete day.
@pytest.mark.parametrize('dt_hours', [1, 6, 12])
def test_daily_correction_short_midnight_grid_is_unchanged(dt_hours):
    daily = pd.DataFrame({'flow': [20., 40.]}, index=pd.date_range('2020-01-01', periods=2))
    model = AdjustQ(daily_flow=daily, dt_hours=dt_hours)
    working = pd.DataFrame({'AdjustQ_Inst': [10., 15.]},
                           index=pd.date_range('2020-01-01', periods=2, freq=f'{dt_hours}h'))
    pd.testing.assert_frame_equal(model._adjustq_daily(working.copy()), working)


# Check that the utility's single-row daily assumption does not turn a lone
# subdaily sample into a correction target.
@pytest.mark.parametrize('dt_hours', [1, 2, 3, 4, 6, 8, 12])
@pytest.mark.parametrize('phase_hours', [0, 0.5])
def test_daily_correction_single_subdaily_row_is_unchanged(dt_hours, phase_hours):
    daily = pd.DataFrame({'flow': [20., 40.]}, index=pd.date_range('2020-01-01', periods=2))
    model = AdjustQ(daily_flow=daily, dt_hours=dt_hours)
    index = pd.date_range('2020-01-01', periods=1, freq=f'{dt_hours}h')
    working = pd.DataFrame({'AdjustQ_Inst': [10.]}, index=index + pd.Timedelta(hours=phase_hours))
    pd.testing.assert_frame_equal(model._adjustq_daily(working.copy()), working)


# Check that finalization clips negative flows, preserves gaps, and repeats missing-flow
# warnings only on recalculation, including the deprecated wrapper.
def test_finalization_clips_negative_flow_preserves_gaps_and_repeats_warning_only_on_calculation():
    daily = pd.DataFrame({'flow': [np.nan, np.nan]}, index=pd.date_range('2020-01-01', periods=2))
    index = pd.date_range('2020-01-01', periods=3, freq='6h')
    sim = pd.DataFrame({'flow': [100., 1., 100.]}, index=index)
    inst = pd.DataFrame({'flow': [1., 1.]}, index=index[[0, -1]])
    model = AdjustQ(daily, inst, sim, blend=3, interp_type='difference')
    with pytest.warns(UserWarning, match='6 missing timestep') as caught:
        result = model.adjustq
    assert len(caught) == 1
    np.testing.assert_array_equal(result.iloc[:3], [1., 0., 1.])
    assert result.iloc[3:].isna().all()
    assert len(result) == 9
    with warnings.catch_warnings():
        warnings.simplefilter('error')
        assert model.adjustq is result
    with pytest.warns(UserWarning, match='6 missing timestep') as caught:
        recalculated = model.adjustq_calc()
    assert len(caught) == 1
    pd.testing.assert_series_equal(recalculated, result)
    assert model.adjustq is recalculated
    with warnings.catch_warnings(record=True) as caught:
        warnings.simplefilter('always')
        wrapped = model.inst_mean_q_merge()
    assert [item.category for item in caught] == [DeprecationWarning, UserWarning]
    pd.testing.assert_series_equal(wrapped, result)
    assert model.adjustq is wrapped


@pytest.mark.parametrize('series_sources', [
    (daily, inst, sim) for daily in (False, True)
    for inst in (False, True) for sim in (False, True)
])
def test_series_dataframe_combinations_match_and_copy(parameter_flows, series_sources):
    daily, inst = parameter_flows
    frames = [daily, inst, inst]
    sources = [source.iloc[:, 0].rename(None) if use_series else source.copy()
               for source, use_series in zip(frames, series_sources)]
    expected = AdjustQ(*frames).adjustq
    model = AdjustQ(*sources)
    pd.testing.assert_series_equal(model.adjustq, expected)
    for source in sources:
        source.iloc[0] = 999
    assert model.obs_daily.iloc[0] == 10
    assert model.obs_inst.iloc[0] == 10
    assert model.sim.iloc[0] == 10


@pytest.mark.parametrize('argument', ['daily_flow', 'inst_flow', 'nwsrfs_sim'])
@pytest.mark.parametrize('path_type', ['str', 'pathlib', 'pathlike'])
def test_paths_are_rejected_without_loading(tmp_path, argument, path_type):
    class CustomPath:
        def __fspath__(self):
            raise AssertionError('Path inputs must not be read')
    path = tmp_path / 'nonexistent.csv'
    value = str(path) if path_type == 'str' else path if path_type == 'pathlib' else CustomPath()
    with pytest.raises(TypeError, match=f'{argument} must be a pandas Series'):
        AdjustQ(**{argument: value})


@pytest.mark.parametrize('argument', ['daily_flow', 'inst_flow', 'nwsrfs_sim'])
def test_nullable_series_missing_and_index_validation(argument):
    index = pd.date_range('2025-01-01', periods=2)
    source = pd.Series([1., pd.NA], index=index, dtype='Float64')
    kwargs = {} if argument == 'nwsrfs_sim' else {'dt_hours': 6}
    if argument == 'nwsrfs_sim':
        with pytest.raises(ValueError, match='finite'):
            AdjustQ(**{argument: source}, **kwargs)
    else:
        model = AdjustQ(**{argument: source}, **kwargs)
        with pytest.warns(UserWarning):
            assert model.adjustq.isna().any()
    with pytest.raises(TypeError, match='DatetimeIndex'):
        AdjustQ(**{argument: source.reset_index(drop=True)}, **kwargs)
