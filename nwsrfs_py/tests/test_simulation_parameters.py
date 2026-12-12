"""Validate CSV parameter mapping and model parameter inputs before execution."""
import copy

import numpy as np
import pandas as pd
import pytest

CASES = [
    ('NRKW1', '_fa_run', 'fa', 'map_scale'),
    ('NRKW1', '_fa_run', 'fa_limit', 'map_lower_01'),
    ('NRKW1', '_fa_run', 'sac', 'peadj_01'),
    ('NRKW1', '_fa_run', 'snow', 'alat'),
    ('NRKW1', '_fa_run', 'uh', 'zone_area'),
    ('NRKW1', '_sacsnow_run', 'sac', 'uztwm'),
    ('NRKW1', '_sacsnow_run', 'snow', 'mfmax'),
    ('NRKW1', '_gammauh_run', 'uh', 'unit_toc'),
    ('NRKW1', '_lagk_run', 'lagk', 'ktbl_a'),
    ('SFLN2', '_chanloss_run', 'chanloss', 'cl_factor'),
    ('SFLN2', '_chanloss_run', 'chanloss', 'cl_type'),
    ('SFLN2', '_consuse_run', 'consuse', 'irr_eff'),
    ('SFLN2', '_consuse_run', 'consuse', 'peadj_cu_01'),
    ('SFLN2', '_consuse_run', 'sac', 'peadj'),
]

# These parameters have one relevant row in the bundled examples, so removing one
# location and removing the whole parameter would create identical inputs.
SINGLE_LOCATION_PARAMETERS = {'map_scale', 'cl_type', 'irr_eff', 'peadj_cu_01', 'peadj'}
INVALID_PARAMETER_CASES = [
    (*case, change)
    for case in CASES
    for change in ('missing_zone', 'missing_parameter', 'duplicate')
    if change != 'missing_zone' or case[3] not in SINGLE_LOCATION_PARAMETERS
]


# Expose the shared NRKW1 and SFLN2 examples by basin name for parameter-validation
# tests.
@pytest.fixture(scope='module')
def models(nrkw1_model, sfln2_model):
    return {'NRKW1': nrkw1_model, 'SFLN2': sfln2_model}


# Check that model setup rejects missing or duplicate required parameter rows with
# identifying errors even when wrapper validation is disabled.
@pytest.mark.parametrize('basin,method,par_type,name,change', INVALID_PARAMETER_CASES)
def test_setup_rejects_invalid_parameter_rows(models, basin, method, par_type, name, change):
    model = copy.copy(models[basin])
    rows = model.pars.loc[(model.pars.type == par_type) & (model.pars.name == name)]
    if method == '_consuse_run':
        rows = rows.loc[rows.zone.isin(model.consuse_names)]
    row = rows.iloc[[0]]
    if change == 'duplicate':
        model.pars = pd.concat([model.pars, row], ignore_index=True)
    else:
        model.pars = model.pars.drop(rows.index if change == 'missing_parameter' else row.index)
    with pytest.raises(ValueError) as error:
        getattr(model, method)(validate=False)
    assert name in str(error.value)
    assert f"type == '{par_type}'" in str(error.value)
    assert 'exactly one' in str(error.value)


# Check that disabled forcing adjustments need no coefficient or limit rows and receive
# the default-limit sentinel.
@pytest.mark.parametrize('enabled', [(), ('map',)])
def test_disabled_fa_does_not_require_coefficients_or_limits(models, enabled):
    model = copy.copy(models['NRKW1'])
    model.forcing_adj_types = enabled
    disabled = set(('map', 'mat', 'ptps', 'pet')) - set(enabled)
    remove = model.pars.type.isin(['fa', 'fa_limit']) & model.pars.name.str.split('_').str[0].isin(disabled)
    model.pars = model.pars.loc[~remove]
    model._fa_run()
    for name in disabled:
        np.testing.assert_array_equal(model.fa_pars[name].limits, np.full((12, 2), -999.0))


# Check that parameter arrays follow the requested zone order regardless of the
# parameter table's row order.
def test_parameter_arrays_preserve_requested_zone_order(models):
    model = copy.copy(models['NRKW1'])
    model.pars = model.pars.iloc[::-1]
    zones = tuple(reversed(model.zone_names))
    actual = model._parameter_arrays('sac', ['uztwm'], zones)['uztwm']
    expected = [model.pars.loc[(model.pars.type == 'sac') & (model.pars.name == 'uztwm') & (model.pars.zone == z), 'value'].item() for z in zones]
    np.testing.assert_array_equal(actual, expected)


# Check that RSnwElev reports missing pxtemp and talr parameters even when wrapper
# validation is disabled.
def test_rsnwelev_uses_shared_validation(models):
    model = copy.copy(models['NRKW1'])
    model.ptps_logic = False
    with pytest.raises(ValueError, match='RSnwElev.*pxtemp.*talr'):
        model._rsnwelev_run(validate=False)


# Check that another basin's parameter rows neither count as duplicates nor substitute
# for missing rows in the requested basin.
@pytest.mark.parametrize('basin,par_type,name,method', [
    ('NRKW1', 'fa', 'map_scale', '_fa_run'),
    ('SFLN2', 'chanloss', 'cl_type', '_chanloss_run'),
])
def test_basin_parameters_are_scoped_to_the_expected_basin(models, basin, par_type, name, method):
    model = copy.copy(models[basin])
    row = model.pars.loc[(model.pars.type == par_type) & (model.pars.name == name)].copy()
    #Another basin's value neither creates a duplicate nor fills a missing value.
    foreign = row.assign(zone='OTHER')
    model.pars = pd.concat([model.pars, foreign], ignore_index=True)
    getattr(model, method)()
    model.pars = model.pars.loc[~((model.pars.type == par_type) &
                                (model.pars.name == name) & (model.pars.zone == basin))]
    with pytest.raises(ValueError, match=basin):
        getattr(model, method)()


# Check that a basin-name string is treated as one location and gives the same one-
# element array as a list containing that name.
def test_parameter_arrays_accepts_a_single_basin_name(models):
    model = models['NRKW1']
    actual = model._parameter_arrays('fa', ['map_scale'], 'NRKW1')
    expected = model._parameter_arrays('fa', ['map_scale'], ['NRKW1'])
    np.testing.assert_array_equal(actual['map_scale'], expected['map_scale'])
    assert actual['map_scale'].shape == (1,)


# Check that parameter lookup rejects both an omitted location argument and an empty
# location list.
def test_parameter_arrays_requires_locations(models):
    model = models['NRKW1']
    with pytest.raises(TypeError):
        model._parameter_arrays('fa', ['map_scale'])
    with pytest.raises(ValueError, match='at least one'):
        model._parameter_arrays('fa', ['map_scale'], [])


# Check that SAC-Snow reports gaps and duplicate timestamps as input errors rather
# than failing while constructing the validation exception.
@pytest.mark.parametrize('problem', ['gap', 'duplicate'])
def test_sacsnow_rejects_invalid_timestamps(dsbt2_model, problem):
    pars = copy.deepcopy(dsbt2_model.sacsnow_pars)
    if problem == 'duplicate':
        pars.hour[1] = pars.hour[0]
    else:
        for name in ('year', 'month', 'day', 'hour', 'forcings_map',
                     'forcings_mat', 'forcings_ptps', 'forcings_etd'):
            setattr(pars, name, np.delete(getattr(pars, name), 1, axis=0))
    with pytest.raises(ValueError, match='cannot have gaps or duplicates'):
        pars.validate()


# Check that FA rejects incomplete monthly coverage when it must derive climatology,
# but accepts the same short inputs when monthly climatology is supplied.
@pytest.mark.parametrize('supplied_climo', [False, True])
def test_fa_short_record_requires_climatology(dsbt2_model, supplied_climo):
    pars = copy.deepcopy(dsbt2_model.fa_pars['map'])
    for name in ('year', 'month', 'day', 'hour', 'forcings'):
        setattr(pars, name, getattr(pars, name)[:16])
    pars.climo = np.ones(12) if supplied_climo else None
    if supplied_climo:
        pars.validate()
    else:
        with pytest.raises(ValueError, match='When climo is not supplied'):
            pars.validate()
