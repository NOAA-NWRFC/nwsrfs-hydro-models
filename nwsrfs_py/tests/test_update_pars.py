"""Parameter updates honor the public input format and preserve failed runs."""
import copy

import numpy as np
import pandas as pd
import pytest

from nwsrfs_py import nwsrfs, simulation


# Provide a deep copy of the shared NRKW1 example so parameter-update tests can safely
# modify model state.
@pytest.fixture
def model(nrkw1_model):
    return copy.deepcopy(nrkw1_model)


# Select one hydrograph time-of-concentration parameter as an independent two-column
# update table.
def toc_update(model):
    return model.pars.loc[
        (model.pars.type == 'uh') & (model.pars.name == 'unit_toc'),
        ['p_name', 'value'],
    ].iloc[[0]].copy()


# Check that a two-column update changes hydrograph timing while preserving the caller's
# table, parameter metadata, and finite simulation output.
def test_two_column_update_rebuilds_uh_without_changing_input(model):
    update = toc_update(model)
    update['value'] *= 1.5
    original_input = update.copy(deep=True)
    metadata = model.pars.drop(columns='value').copy(deep=True)
    old_toc = model.uh_pars.toc.copy()
    model.update_pars(update)
    pd.testing.assert_frame_equal(update, original_input)
    pd.testing.assert_frame_equal(model.pars.drop(columns='value'), metadata)
    assert not np.array_equal(model.uh_pars.toc, old_toc)
    assert np.isfinite(model.sim).all()


# Check that duplicate, unknown, or null parameter names and missing update columns are
# rejected without replacing the model's parameters or hydrograph.
@pytest.mark.parametrize('invalid', ['duplicate', 'unknown', 'null', 'missing_column'])
def test_invalid_input_preserves_model(model, invalid):
    update = toc_update(model)
    if invalid == 'duplicate':
        update = pd.concat([update, update])
    elif invalid == 'unknown':
        update['p_name'] = 'unknown'
    elif invalid == 'null':
        update['p_name'] = None
    else:
        update = update.drop(columns='value')
    old_pars, old_uh = model.pars, model._uh
    with pytest.raises(ValueError):
        model.update_pars(update)
    assert model.pars is old_pars
    assert model._uh is old_uh


# Check that a validation failure preserves every model attribute and simulation output,
# and that a subsequent valid update succeeds.
def test_failed_model_validation_preserves_outputs_and_all_attributes(model):
    expected = model.sim.copy()
    old_state = model.__dict__.copy()
    update = toc_update(model)
    update['value'] = -1.
    with pytest.raises(ValueError):
        model.update_pars(update)
    assert model.__dict__.keys() == old_state.keys()
    assert all(model.__dict__[key] is value for key, value in old_state.items())
    pd.testing.assert_series_equal(model.sim, expected)
    #A subsequent valid update still works.
    update['value'] = 12.
    model.update_pars(update)
    assert np.isfinite(model.sim).all()


# Check that a failed model rebuild cannot leak changes to nested forcing data into the
# original model.
def test_setup_failure_does_not_mutate_nested_forcings(model, monkeypatch):
    original = model.forcings_raw['ptps'].copy(deep=True)

    # Modify the candidate's nested forcing data and raise an error to exercise rollback
    # after partial setup.
    def fail_after_mutation(candidate):
        candidate.forcings_raw['ptps'].iloc[:, :] = -99.
        raise RuntimeError('setup failed')

    monkeypatch.setattr(simulation.NwsrfsRun, 'nwsrfs_run', fail_after_mutation)
    with pytest.raises(RuntimeError, match='setup failed'):
        model.update_pars(toc_update(model))
    pd.testing.assert_frame_equal(model.forcings_raw['ptps'], original)


# Check that a two-column CHANLOSS update changes the requested values while preserving
# normalized parameter metadata and finite simulation output.
def test_chanloss_two_column_update_preserves_normalized_metadata(sfln2_model):
    model = copy.deepcopy(sfln2_model)
    metadata = model.pars.drop(columns='value').copy(deep=True)
    update = model.pars.loc[
        (model.pars.type == 'chanloss') & (model.pars.name == 'cl_factor'),
        ['p_name', 'value'],
    ].copy()
    update['value'] *= 0.9
    model.update_pars(update)
    pd.testing.assert_frame_equal(model.pars.drop(columns='value'), metadata)
    actual = model.pars.set_index('p_name').loc[update.p_name, 'value']
    np.testing.assert_allclose(actual, update.value)
    assert np.isfinite(model.sim).all()


# Check that extra update columns are ignored and NaN update values preserve the
# existing parameter table.
def test_extra_columns_ignored_and_missing_values_preserved(model):
    original = model.pars.copy(deep=True)
    update = model.pars.copy(deep=True)
    update['value'] = np.nan
    update['zone'] = 'ignored'
    update['type'] = 'ignored'
    model.update_pars(update)
    pd.testing.assert_frame_equal(model.pars, original)


# Check that changing FSSO3's rain/snow threshold regenerates PTPS and downstream flow,
# rather than reusing the fractions cached by the initial run.
def test_fsso3_threshold_update_recalculates_precipitation(fsso3_model):
    model = copy.deepcopy(fsso3_model)
    original_ptps = model.forcings_raw['ptps'].copy(deep=True)
    original_sim = model.sim.copy(deep=True)
    update = model.pars.loc[
        (model.pars.type == 'rsnwelev') & (model.pars.name == 'pxtemp'),
        ['p_name', 'value'],
    ].copy()
    update['value'] += 1.
    reference_pars = copy.deepcopy(model.rsnwelev_pars)
    reference_pars.pxtemp += 1.
    expected = nwsrfs.RSnwElev(reference_pars).forcing_ptps.set_axis(model.zone_names, axis=1)
    model.update_pars(update)
    actual = model.pars.set_index('p_name').loc[update.p_name, 'value']
    np.testing.assert_allclose(actual, update.value)
    pd.testing.assert_frame_equal(model.forcings_raw['ptps'], expected)
    np.testing.assert_allclose(model.sacsnow_pars.forcings_ptps, expected)
    assert not np.allclose(model.forcings_raw['ptps'], original_ptps)
    assert not np.allclose(model.sim, original_sim)
    assert np.isfinite(model.sim).all()
    assert not model.ptps_logic
    assert 'ptps' not in model.forcing_adj_types
    pd.testing.assert_frame_equal(fsso3_model.forcings_raw['ptps'], original_ptps)
    pd.testing.assert_series_equal(fsso3_model.sim, original_sim)
