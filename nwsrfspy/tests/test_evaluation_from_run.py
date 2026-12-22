"""Alignment and observation-only evaluation of simulation runs."""
from types import SimpleNamespace
from unittest.mock import Mock

import numpy as np
import pandas as pd
import pytest

from nwsrfspy.adjustq import AdjustQ
from nwsrfspy.performance import Evaluation
from nwsrfspy.simulation import NwsrfsRun
from nwsrfspy import _utils


def make_run():
    grid = pd.date_range("2025-10-01", periods=9, freq="6h")
    run = SimpleNamespace(
        sim=pd.Series([0., 10, 20, 30, 80, 30, 20, 10, 0], index=grid),
        daily_flow=pd.DataFrame({"flow_cfs": [25., 25.]},
                                index=pd.date_range("2025-10-01", periods=2)),
        inst_flow=pd.DataFrame({"flow_cfs": np.arange(1., 10)}, index=grid),
        dt_hours=6,
    )
    run.adjustq = Mock(side_effect=lambda **kwargs: NwsrfsRun.adjustq(run, **kwargs))
    return run


def test_daily_weighting_grid_and_missing_days():
    run = make_run()
    run.daily_flow = run.daily_flow.iloc[:1]
    evaluation = Evaluation.from_run(run)
    data = evaluation.data
    assert data.columns.tolist() == ["observed", "simulated"]
    assert data.index.tolist() == [pd.Timestamp("2025-10-01"), pd.Timestamp("2025-10-02")]
    np.testing.assert_allclose(data.simulated, [25, 25])
    assert data.observed.iloc[0] == 25
    assert np.isnan(data.observed.iloc[1])
    assert evaluation.evaluate().loc["all", "n"] == 1
    run.adjustq.assert_not_called()


def test_instantaneous_nearest_ties_zero_missing_and_tolerance():
    run = make_run()
    run.sim = run.sim.iloc[:5]
    run.inst_flow = pd.DataFrame(
        {"flow_cfs": [0., 99, 6, np.nan, 77, 18, 24]},
        index=pd.to_datetime(["2025-09-30 23:45", "2025-10-01 00:15",
                              "2025-10-01 06:15", "2025-10-01 11:59",
                              "2025-10-01 12:05", "2025-10-01 18:16",
                              "2025-10-02 00:00"]),
    )
    data = Evaluation.from_run(run, "inst_flow").data
    pd.testing.assert_index_equal(data.index, run.sim.index.as_unit("ns"))
    np.testing.assert_allclose(data.observed, [0, 6, np.nan, np.nan, 24], equal_nan=True)
    wider = Evaluation.from_run(run, "inst_flow", tolerance="20min").data
    assert wider.observed.iloc[3] == 18
    run.adjustq.assert_not_called()


def test_no_overlap_retains_grid_and_snapshot():
    run = make_run()
    run.inst_flow.index += pd.Timedelta(days=100)
    evaluation = Evaluation.from_run(run, "inst_flow")
    assert evaluation.data.observed.isna().all()
    assert len(evaluation.data) == len(run.sim)
    before = evaluation.data
    run.sim[:] = 999
    exposed = evaluation.data
    exposed.iloc[:, :] = 0
    pd.testing.assert_frame_equal(evaluation.data, before)
    assert evaluation.evaluate().loc["all", "n"] == 0


def test_data_exposes_only_selected_columns():
    data = make_run().inst_flow.assign(extra=5, simulated=3)
    evaluation = Evaluation(data, "flow_cfs", "simulated")
    assert evaluation.data.columns.tolist() == ["flow_cfs", "simulated"]
    exposed = evaluation.data
    exposed.iloc[0, 0] = 999
    assert evaluation.data.iloc[0, 0] == 1


def test_adjustq_excludes_simulation_and_aligns_output():
    run = make_run()
    options = {"include_daily_flow": False, "include_sim": False}
    result = Evaluation.from_run(run, "adjustq", adjustq_options=options).data
    run.adjustq.assert_called_once()
    assert run.adjustq.call_args.kwargs["include_sim"] is False
    assert run.adjustq.call_args.kwargs["include_daily_flow"] is False
    pd.testing.assert_index_equal(run.adjustq.call_args.kwargs["grid"], run.sim.index.as_unit("ns"))
    np.testing.assert_allclose(result.observed, run.inst_flow.flow_cfs)
    assert options == {"include_daily_flow": False, "include_sim": False}
    # Changing simulation cannot change the observation-only target.
    run.sim[:] = 5000
    second = Evaluation.from_run(run, "adjustq", adjustq_options=options).data
    pd.testing.assert_series_equal(result.observed, second.observed)


def test_adjustq_combines_daily_and_instantaneous_observations():
    run = make_run()
    expected = NwsrfsRun.adjustq(run, include_sim=False).reindex(run.sim.index)
    evaluation = Evaluation.from_run(run, "adjustq")
    np.testing.assert_allclose(evaluation.data.observed, expected, equal_nan=True)
    run.adjustq.assert_called_once()
    assert run.adjustq.call_args.kwargs["include_sim"] is False


@pytest.mark.parametrize("value", [True, 1, "False", None])
def test_adjustq_rejects_simulation_options(value):
    run = make_run()
    with pytest.raises(ValueError, match="include_sim"):
        Evaluation.from_run(run, "adjustq", adjustq_options={"include_sim": value})
    run.adjustq.assert_not_called()


@pytest.mark.parametrize("source", ["daily_flow", "inst_flow"])
def test_unavailable_observations(source):
    run = make_run()
    setattr(run, source, None)
    with pytest.raises(ValueError, match="not available"):
        Evaluation.from_run(run, source)


@pytest.mark.parametrize("case", ["duplicate", "unsorted", "nat", "timezone", "infinity", "nonnumeric"])
def test_invalid_observation_data(case):
    run = make_run()
    if case == "duplicate":
        run.inst_flow.index = pd.DatetimeIndex([run.sim.index[0]] * 9)
    elif case == "unsorted":
        run.inst_flow = run.inst_flow.iloc[::-1]
    elif case == "nat":
        run.inst_flow.index = pd.DatetimeIndex([pd.NaT] + list(run.sim.index[1:]))
    elif case == "timezone":
        run.inst_flow.index = run.inst_flow.index.tz_localize("UTC")
    elif case == "infinity":
        run.inst_flow.iloc[0, 0] = np.inf
    else:
        run.inst_flow = run.inst_flow.astype(str)
    with pytest.raises((ValueError, TypeError)):
        Evaluation.from_run(run, "inst_flow")


def test_matching_timezone_and_datetime_resolution():
    run = make_run()
    run.sim.index = run.sim.index.tz_localize("UTC").as_unit("us")
    run.inst_flow.index = run.inst_flow.index.tz_localize("UTC").as_unit("ns")
    assert Evaluation.from_run(run, "inst_flow").data.observed.notna().all()


@pytest.mark.parametrize("kwargs", [
    {"observations": "unknown"},
    {"observations": "inst_flow", "tolerance": "-1min"},
    {"observations": "inst_flow", "tolerance": pd.NaT},
    {"observations": "daily_flow", "adjustq_options": {}},
    {"observations": "adjustq", "adjustq_options": []},
    {"observations": "adjustq", "adjustq_options": {"dt_hours": 3}},
    {"observations": "adjustq", "adjustq_options": {"include_daily_flow": False, "include_inst_flow": False}},
])
def test_invalid_options(kwargs):
    with pytest.raises((TypeError, ValueError)):
        Evaluation.from_run(make_run(), **kwargs)


def test_adjustq_grid_phase_and_daily_timestamp_validation():
    run = make_run()
    run.sim.index += pd.Timedelta(hours=1)
    with pytest.warns(UserWarning, match="contains 1 missing timestep"):
        result = Evaluation.from_run(run, "adjustq")
    pd.testing.assert_index_equal(result.data.index, run.sim.index.as_unit("ns"))
    run = make_run()
    run.daily_flow.index += pd.Timedelta(hours=1)
    with pytest.raises(ValueError, match="midnight"):
        Evaluation.from_run(run, "daily_flow")


def test_short_daily_grid_returns_empty_evaluator():
    run = make_run()
    run.sim = run.sim.iloc[:4]  # Missing the next midnight endpoint.
    result = Evaluation.from_run(run)
    assert result.data.empty
    assert result.evaluate().loc["all", "n"] == 0


@pytest.mark.parametrize("nrkw1_evaluation", ["daily_flow", "inst_flow", "adjustq"], indirect=True)
def test_real_run_convenience_method(nrkw1_model, nrkw1_evaluation):
    source, evaluation = nrkw1_evaluation
    assert isinstance(evaluation, Evaluation)
    assert evaluation.data.columns.tolist() == ["observed", "simulated"]
    result = evaluation.evaluate("water_year", ["nse", "kge"])
    assert result.n.sum() > 0
    sim = nrkw1_model.sim
    expected = _utils._daily_mean(sim) if source == "daily_flow" else sim
    expected = expected.loc["1980-10-01":]
    assert evaluation.spinup_years == nrkw1_model.spinup_years == 1
    assert evaluation.data.index.equals(expected.index)
    np.testing.assert_allclose(evaluation.data.simulated, expected, equal_nan=True)
    if source == "daily_flow":
        obs = nrkw1_model.daily_flow.flow_cfs.reindex(expected.index)
        np.testing.assert_allclose(evaluation.data.observed, obs, equal_nan=True)


def test_adjustq_and_run_forward_tolerance():
    grid = pd.date_range('2025-01-01', periods=3, freq='6h')
    observations = pd.DataFrame({'flow_cfs': [0., 10, 20]},
                                index=grid + pd.Timedelta(minutes=16))
    model = AdjustQ(inst_flow=observations, dt_hours=6)
    assert model._format_inst_flow(grid).isna().all()
    wider = AdjustQ(inst_flow=observations, dt_hours=6, tolerance='20min')
    np.testing.assert_allclose(wider._format_inst_flow(grid), [np.nan, 10, 20], equal_nan=True)
    run = SimpleNamespace(sim=pd.Series([1., 2, 3], index=grid),
                          daily_flow=None, inst_flow=observations, dt_hours=6)
    run.adjustq = lambda **kwargs: NwsrfsRun.adjustq(run, **kwargs)
    with pytest.warns(UserWarning):
        result = Evaluation.from_run(run, 'adjustq',
                                     adjustq_options={'tolerance': '20min'}).data
    np.testing.assert_allclose(result.observed, [np.nan, 10, 20], equal_nan=True)


def test_spinup_counts_partial_first_water_year(dsbt2_model):
    # The first partial day disappears during daily averaging. It still sets
    # the first water year for both instantaneous and daily evaluations.
    assert dsbt2_model.sim.index[0] == pd.Timestamp("2000-09-30 12:00")
    for source in ("daily_flow", "inst_flow"):
        assert dsbt2_model.evaluation(source).data.index[0] == pd.Timestamp("2000-10-01")
        later = Evaluation.from_run(dsbt2_model, source, spinup_years=2)
        assert later.data.index[0] == pd.Timestamp("2001-10-01")
    assert dsbt2_model.spinup_years == 1


def test_spinup_override_and_snapshot():
    run = NwsrfsRun.load_example("NRKW1", spinup_years=0)
    full = run.evaluation()
    assert full.data.index[0] == run.dates[0]
    run.spinup_years = 1
    assert run.evaluation().data.index[0] == pd.Timestamp("1980-10-01")
    pd.testing.assert_frame_equal(run.evaluation(spinup_years=0).data, full.data)
    assert run.evaluation(spinup_years=100).data.empty
    assert full.spinup_years == 0
    assert run.sim.index.equals(run.dates)


@pytest.mark.parametrize("years", [-1, 1.5, True, "1"])
def test_invalid_spinup_years(years):
    with pytest.raises(ValueError, match="spinup_years"):
        NwsrfsRun.load_example("NRKW1", spinup_years=years)
    with pytest.raises(ValueError, match="spinup_years"):
        Evaluation.from_run(make_run(), spinup_years=years)
