import copy
from contextlib import nullcontext
from itertools import product
import shutil

import pandas as pd
import pytest

from nwsrfs_py.adjustq import AdjustQ
from nwsrfs_py.simulation import NwsrfsRun


@pytest.mark.parametrize('basin', ['nrkw1', 'dsbt2', 'snai1'])
@pytest.mark.parametrize('with_inst', [True, False])
def test_adjustq_matches_standalone(request, basin, with_inst):
    """Match CSV daily inputs for three/six-hour simulations and routing-only runs."""
    model = copy.copy(request.getfixturevalue(f'{basin}_model'))
    if not with_inst:
        model.inst_flow = None
    daily_source = pd.read_csv(model.daily_flow_path)
    daily_source.index = pd.to_datetime(daily_source[["year", "month", "day"]])
    daily_source = daily_source[["flow_cfs"]]
    if basin == 'dsbt2':
        # This example uses -999 for missing daily observations. AdjustQ
        # requires NaN; explicitly clean both inputs without changing the fixture.
        model.daily_flow = model.daily_flow.replace(-999, float('nan'))
        daily_source = daily_source.replace(-999, float('nan'))
    daily_before = model.daily_flow.copy(deep=True)
    inst_before = None if model.inst_flow is None else model.inst_flow.copy(deep=True)
    sim_before = model.sim.copy(deep=True)
    options = {} if with_inst else dict(
        blend=5, interp_type='difference', error_tol=0.02,
        max_iterations=3,
    )

    expected = AdjustQ(
        daily_flow=daily_source,
        inst_flow=model.inst_flow,
        nwsrfs_sim=sim_before.to_frame(),
        **options,
    ).adjustq
    actual = model.adjustq(**options)

    pd.testing.assert_series_equal(actual, expected)
    pd.testing.assert_frame_equal(model.daily_flow, daily_before)
    if inst_before is not None:
        pd.testing.assert_frame_equal(model.inst_flow, inst_before)
    pd.testing.assert_series_equal(model.sim, sim_before)


def test_adjustq_uses_current_flows(nrkw1_model):
    """Repeated calls pick up in-memory changes, including missing daily values."""
    model = copy.copy(nrkw1_model)
    model.inst_flow = None
    before = model.adjustq()
    model.daily_flow = model.daily_flow * 2
    model.daily_flow.iloc[0, 0] = float('nan')
    expected = AdjustQ(
        daily_flow=model.daily_flow,
        nwsrfs_sim=model.sim.to_frame(),
    ).adjustq

    after = model.adjustq()

    pd.testing.assert_series_equal(after, expected)
    assert not after.equals(before)


def test_adjustq_validates_options(nrkw1_model):
    with pytest.raises(ValueError, match='interp_type'):
        nrkw1_model.adjustq(interp_type='invalid')
    with pytest.raises(ValueError, match='dt_hours cannot be supplied'):
        nrkw1_model.adjustq(dt_hours=3)


def test_adjustq_rejects_negative_observations(dsbt2_model):
    with pytest.raises(ValueError, match='obs_daily flow values must be non-negative'):
        dsbt2_model.adjustq()


@pytest.mark.parametrize('basin', ['nrkw1', 'snai1'])
@pytest.mark.parametrize('with_inst', [True, False])
def test_load_and_adjustq_without_daily_observations(request, tmp_path, basin, with_inst):
    """Missing observation files leave simulation unchanged and work with AdjustQ."""
    reference = request.getfixturevalue(f'{basin}_model')
    ignored = ['flow_daily*']
    if not with_inst:
        ignored.append('flow_instantaneous*')
    directory = tmp_path / basin
    shutil.copytree(reference.autocalb_dir, directory, ignore=shutil.ignore_patterns(*ignored))

    model = NwsrfsRun(str(directory), reference.run_dir)

    assert reference.daily_flow_logic is True
    assert model.daily_flow_logic is False
    assert model.daily_flow_path is None
    assert model.daily_flow is None
    if not with_inst:
        assert model.inst_flow is None
    pd.testing.assert_series_equal(model.sim, reference.sim)
    expected = AdjustQ(inst_flow=model.inst_flow, nwsrfs_sim=model.sim.to_frame()).adjustq
    pd.testing.assert_series_equal(model.adjustq(), expected)


@pytest.mark.parametrize('daily, inst, sim', [
    sources for sources in product([False, True], repeat=3) if any(sources)
])
def test_adjustq_source_selection(nrkw1_model, daily, inst, sim):
    """Every nonempty selection matches standalone AdjustQ with those sources."""
    model = nrkw1_model
    # Instantaneous observations alone leave gaps in the bundled record.
    gaps = inst and not (daily or sim)
    expected_warning = pytest.warns(UserWarning, match="contains 762 missing timestep")
    with expected_warning if gaps else nullcontext() as caught:
        expected = AdjustQ(
            daily_flow=model.daily_flow if daily else None,
            inst_flow=model.inst_flow if inst else None,
            nwsrfs_sim=model.sim.to_frame() if sim else None,
            dt_hours=None if sim else model.dt_hours,
        ).adjustq

        actual = model.adjustq(
            include_daily_flow=daily, include_inst_flow=inst, include_sim=sim,
        )

    if gaps:
        assert len(caught) == 2
        assert actual.isna().sum() == 762
    pd.testing.assert_series_equal(actual, expected)


@pytest.mark.parametrize('dt_hours', [None, 3])
def test_adjustq_without_simulation_does_not_evaluate_sim(nrkw1_model, monkeypatch, dt_hours):
    def unavailable_sim(self):
        raise AssertionError('Excluded simulation must not be evaluated.')

    monkeypatch.setattr(NwsrfsRun, 'sim', property(unavailable_sim))
    expected = AdjustQ(
        daily_flow=nrkw1_model.daily_flow,
        inst_flow=nrkw1_model.inst_flow,
        dt_hours=nrkw1_model.dt_hours if dt_hours is None else dt_hours,
    ).adjustq

    actual = nrkw1_model.adjustq(include_sim=False, dt_hours=dt_hours)

    pd.testing.assert_series_equal(actual, expected)


@pytest.mark.parametrize('missing_observations', [True, False])
def test_adjustq_rejects_no_available_sources(nrkw1_model, missing_observations):
    model = copy.copy(nrkw1_model)
    if missing_observations:
        model.daily_flow = model.inst_flow = None
    with pytest.raises(ValueError, match='At least one'):
        model.adjustq(
            include_daily_flow=missing_observations,
            include_inst_flow=missing_observations,
            include_sim=False,
        )


@pytest.mark.parametrize('option', ['include_daily_flow', 'include_inst_flow', 'include_sim'])
def test_adjustq_requires_boolean_selection(nrkw1_model, option):
    with pytest.raises(TypeError, match=option):
        nrkw1_model.adjustq(**{option: 'False'})
