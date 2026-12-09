"""Reject malformed wrapper inputs before calling compiled model routines."""
import copy
from dataclasses import replace

import numpy as np
import pytest

from nwsrfs_py import nwsrfs


# Reuse valid bundled parameter objects; each test copies only its selected object.
@pytest.fixture(scope='module')
def wrapper_parameters(nrkw1_model, sfln2_model, fsso3_model):
    return {
        'sacsnow': nrkw1_model.sacsnow_pars,
        'lagk': nrkw1_model.lagk_pars,
        'consuse': next(iter(sfln2_model.consuse_pars.values())),
        'chanloss': sfln2_model.chanloss_pars,
        'fa': nrkw1_model.fa_pars['map'],
        'rsnwelev': fsso3_model.rsnwelev_pars,
    }


# Check representative shape, length, and value violations for each model's public
# parameter class without executing compiled routines on invalid input.
@pytest.mark.parametrize('model, field, value, message', [
    ('sacsnow', 'sac_pars', np.ones((16, 2)), 'exactly 17'),
    ('sacsnow', 'snow_pars', np.ones((12, 2)), 'exactly 13'),
    ('sacsnow', 'init_swe', np.ones(1), 'same length'),
    ('sacsnow', 'forcings_map', np.ones((2, 2)), 'same length as time'),
    ('sacsnow', 'forcings_ptps', 1.1, 'PTPS'),
    ('lagk', 'tbl_lagmin', -1., 'must be >= 0'),
    ('lagk', 'tbl_qmin', 1e10, 'strictly greater'),
    ('lagk', 'init_stor', np.ones(1), 'initial states must have the same length'),
    ('consuse', 'peadj_m', np.ones(11), 'length of 12'),
    ('consuse', 'area', np.array([1., 2.]), 'single value'),
    ('consuse', 'irr_eff', 0., 'greater than zero'),
    ('consuse', 'rf_accum_rate', 1.1, 'less than 1'),
    ('consuse', 'rf_decay_rate', 1.1, 'less than 1'),
    ('consuse', 'min_flow', -1., 'greater or equal to zero'),
    ('consuse', 'pet', np.ones(2), 'same length as time'),
    ('chanloss', 'periods', np.array([[0, 12], [1, 12]]), 'integer months'),
    ('chanloss', 'factors', np.ones(1), 'same length'),
    ('chanloss', 'cl_type', 3, 'integer value of 1 or 2'),
    ('chanloss', 'qin', np.ones(2), 'same length as time'),
    ('fa', 'pars', np.ones(3), 'length of 4'),
    ('fa', 'area', np.zeros(2), 'area>0'),
    ('fa', 'alat', np.array([91., 45.]), 'Valid alat'),
    ('fa', 'limits', np.ones((11, 2)), '12 x 2'),
    ('fa', 'limits', np.tile([2., 1.], (12, 1)), 'lower limit'),
    ('fa', 'pars', np.array([1., 1.1, 1., 0.]), 'p_redist'),
    ('fa', 'pars', np.array([1., 0., 0., 0.]), 'std'),
    ('fa', 'pars', np.array([1., 0., 1., 31.]), 'shift'),
    ('fa', 'climo', np.ones(11), 'length of 12'),
    ('rsnwelev', 'talr', np.array([0.]), 'positive'),
    ('rsnwelev', 'pxtemp', np.ones(2), 'same length'),
    ('rsnwelev', 'aetbl_values', np.ones((21, 2)), 'column for each zone'),
])
def test_wrapper_parameter_validation(wrapper_parameters, model, field, value, message):
    original = copy.deepcopy(wrapper_parameters[model])
    # Keep valid dimensions when the case targets values rather than shapes.
    if field in ('forcings_ptps', 'tbl_lagmin', 'tbl_qmin'):
        value = np.full_like(getattr(original, field), value)
    with pytest.raises(ValueError, match=message):
        replace(original, **{field: value}).validate()


# Check that every numeric wrapper parameter class rejects nonfinite input during
# construction, before a caller can disable optional model validation.
@pytest.mark.parametrize('model, field', [
    ('sacsnow', 'forcings_map'), ('lagk', 'qin'), ('consuse', 'pet'),
    ('chanloss', 'qin'), ('fa', 'forcings'), ('rsnwelev', 'forcings_mat'), ('fa', 'area'),
])
@pytest.mark.parametrize('invalid', [np.nan, np.inf])
def test_wrapper_construction_rejects_nonfinite_inputs(wrapper_parameters, model, field, invalid):
    original = copy.deepcopy(wrapper_parameters[model])
    if model in ('sacsnow', 'rsnwelev', 'fa'):
        original.zone_names = [f'zone_{i}' for i in range(len(original.zone_names))]
    elif model == 'lagk':
        original.reach_names = [f'reach_{i}' for i in range(len(original.reach_names))]
    value = getattr(original, field).copy()
    value.flat[0] = invalid
    with pytest.raises(ValueError, match=f'{field}.*finite'):
        replace(original, **{field: value})


# Check that CONSUSE enforces daily timestamps independently of its other parameters.
@pytest.mark.parametrize('problem', ['duplicate', 'gap', 'reversed'])
def test_consuse_rejects_invalid_daily_grid(wrapper_parameters, problem):
    pars = copy.deepcopy(wrapper_parameters['consuse'])
    if problem == 'duplicate':
        for name in ('year', 'month', 'day'):
            getattr(pars, name)[1] = getattr(pars, name)[0]
    elif problem == 'gap':
        for name in ('year', 'month', 'day', 'pet', 'qin'):
            setattr(pars, name, np.delete(getattr(pars, name), 1))
    else:
        for name in ('year', 'month', 'day'):
            setattr(pars, name, getattr(pars, name)[::-1])
    with pytest.raises(ValueError, match='daily timestep'):
        pars.validate()


# Check that CONSUSE requires enough input for its fixed 365-day Fortran spin-up,
# accepting the exact boundary without running invalid short arrays through Fortran.
@pytest.mark.parametrize('days', [364, 365])
def test_consuse_spinup_length_boundary(wrapper_parameters, days):
    pars = copy.deepcopy(wrapper_parameters['consuse'])
    for name in ('year', 'month', 'day', 'pet', 'qin'):
        setattr(pars, name, getattr(pars, name)[:days])
    if days < 365:
        with pytest.raises(ValueError, match='at least 365'):
            nwsrfs.Consuse(pars)
    else:
        nwsrfs.Consuse(pars)
