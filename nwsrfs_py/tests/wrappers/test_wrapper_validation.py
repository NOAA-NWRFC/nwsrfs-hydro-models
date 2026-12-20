"""Validate wrapper inputs and verify labeled outputs."""
import copy
from dataclasses import fields, replace

import numpy as np
import pandas as pd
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


# SacSnowPars normalizes zone-name sequences to Unicode strings in input order.
def test_sacsnow_zone_names_assignment(nrkw1_model, names):
    pars = replace(nrkw1_model.sacsnow_pars, zone_names=names)
    pars.validate()
    np.testing.assert_array_equal(pars.zone_names, np.asarray(names, dtype=str))
    assert pars.zone_names.dtype.kind == 'U'


# SacSnowPars.validate rejects zone labels with invalid dimensions or counts.
def test_sacsnow_zone_names_validation(nrkw1_model, invalid_labels):
    names, message = invalid_labels
    pars = replace(nrkw1_model.sacsnow_pars, zone_names=names)
    assert pars.zone_names.shape == np.asarray(names).shape
    with pytest.raises(ValueError, match=f'zone_names.*{message}'):
        pars.validate()


# SacSnow flow and state properties preserve values and zone order.
@pytest.mark.parametrize('n_zones', [1, 2])
def test_sacsnow_zone_labels_preserve_outputs(nrkw1_model, n_zones):
    source = nrkw1_model.sacsnow_pars
    zone_fields = ['alat', 'elev', 'init_swe', 'pxadj', 'peadj', 'sac_pars',
                   'snow_pars', 'forcings_map', 'forcings_mat', 'forcings_ptps',
                   'forcings_etd']
    pars = replace(source, zone_names=None, **{
        name: getattr(source, name)[..., :n_zones] for name in zone_fields
    })
    unnamed = nwsrfs.SacSnow(pars)
    # Deliberately avoid alphabetical order to catch sorting of labels or data.
    names = ['upper', 'lower'][:n_zones]
    named = nwsrfs.SacSnow(replace(pars, zone_names=names))
    named_tci = named.sacsnow_tci
    named_states = named.sacsnow_states

    assert list(unnamed.sacsnow_tci.columns) == [f'tci_{i}' for i in range(n_zones)]
    pd.testing.assert_frame_equal(
        named_tci, unnamed.sacsnow_tci.set_axis(names, axis=1))
    for key, frame in unnamed.sacsnow_states.items():
        assert list(frame.columns) == list(range(n_zones))
        pd.testing.assert_frame_equal(named_states[key], frame.set_axis(names, axis=1))
    pd.testing.assert_frame_equal(named_tci, named_states['tci'])


@pytest.fixture
def pars(nrkw1_model):
    source = nrkw1_model.lagk_pars
    values = {}
    for field in fields(source):
        name = field.name
        if name in ('year', 'month', 'day', 'hour', 'reach_names', 'qin'):
            continue
        values[name] = np.repeat(getattr(source, name)[:1], 2)
    values['qin'] = np.column_stack([source.qin[:, 0], source.qin[:, 0] * 1.5])
    return replace(source, reach_names=None, **values)


# LagkPars normalizes reach-name sequences to strings in input order.
def test_lagk_assignment(pars, names):
    named = replace(pars, reach_names=names)
    named.validate()
    np.testing.assert_array_equal(named.reach_names, np.asarray(names, dtype=str))


# Lagk rejects reach labels with invalid dimensions or counts.
def test_lagk_validation(pars, invalid_labels):
    names, message = invalid_labels
    named = replace(pars, reach_names=names)
    assert named.reach_names.shape == np.asarray(names).shape
    with pytest.raises(ValueError, match=f'reach_names.*{message}'):
        nwsrfs.Lagk(named)


# Lagk.lagk_table preserves reach keys and matches clipped lag and storage curves.
@pytest.mark.parametrize('names', [None, ['upper', 'lower']])
def test_lagk_table(pars, names):
    pars = replace(
        pars, reach_names=names,
        tbl_qmin=[100, 200], tbl_qmax=[1100, 2200],
        tbl_lagmin=[2, 5], tbl_lagmax=[12, 5],
        tbl_kmin=[1, 3], tbl_kmax=[21, 13],
        tbl_lageq_a=[0, 1], tbl_lageq_b=[2, 0],
        tbl_lageq_c=[-0.5, 0], tbl_lageq_d=[0, 0.5],
        tbl_keq_a=[1, 0], tbl_keq_b=[0.5, -2],
        tbl_keq_c=[0.1, 1.5], tbl_keq_d=[0.2, 0],
    )
    tables = nwsrfs.Lagk(pars).lagk_table
    keys = names if names is not None else [0, 1]
    assert list(tables) == keys
    first, second = [tables[key] for key in keys]
    pd.testing.assert_index_equal(first.index, pd.Index(np.arange(100, 1101, 100.), name='streamflow'))
    pd.testing.assert_index_equal(second.index, pd.Index(np.arange(200, 2201, 200.), name='streamflow'))
    assert list(first.columns) == list(second.columns) == ['lag', 'k']
    # Linear lag hits both clipping limits; a constant range stays constant.
    np.testing.assert_allclose(first['lag'], [2, 2, 2, 3, 5, 7, 9, 11, 12, 12, 12])
    np.testing.assert_array_equal(second['lag'], np.full(11, 5.))
    # At normalized Q=0.5: (0.5-0.2)^2 + 0.5*0.5 + 0.1 = 0.44.
    assert first.loc[600, 'k'] == pytest.approx(9.8)
    assert first.iloc[-1]['k'] == 21
    np.testing.assert_allclose(second['k'], [13, 13, 13, 12, 10, 8, 6, 4, 3, 3, 3])


# Lagk flow and state properties preserve values and reach order.
@pytest.mark.parametrize('count', [1, 2])
def test_lagk_outputs(pars, count):
    values = {field.name: getattr(pars, field.name)[..., :count]
              for field in fields(pars)
              if field.name not in ('year', 'month', 'day', 'hour', 'reach_names')}
    pars = replace(pars, **values)
    names = ['upper', 'lower'][:count]
    named = nwsrfs.Lagk(replace(pars, reach_names=names))
    unnamed = nwsrfs.Lagk(pars)
    routed = named.lagk_route
    states = named.lagk_states
    assert list(unnamed.lagk_route.columns) == [f'routed_{i}' for i in range(count)]
    pd.testing.assert_frame_equal(
        routed, unnamed.lagk_route.set_axis(names, axis=1), check_exact=True)
    for key, frame in unnamed.lagk_states.items():
        assert list(frame.columns) == list(range(count))
        pd.testing.assert_frame_equal(states[key], frame.set_axis(names, axis=1),
                                      check_exact=True)
    pd.testing.assert_frame_equal(routed, states['routed'], check_exact=True)


# RSnwElevPars normalizes zone-name sequences to strings in input order.
def test_rsnwelev_assignment(sakw1_model, names):
    pars = replace(sakw1_model.rsnwelev_pars, zone_names=names)
    pars.validate()
    np.testing.assert_array_equal(pars.zone_names, np.asarray(names, dtype=str))


# RSnwElev rejects zone labels with invalid dimensions or counts.
def test_rsnwelev_validation(sakw1_model, invalid_labels):
    names, message = invalid_labels
    pars = replace(sakw1_model.rsnwelev_pars, zone_names=names)
    assert pars.zone_names.shape == np.asarray(names).shape
    with pytest.raises(ValueError, match=f'zone_names.*{message}'):
        nwsrfs.RSnwElev(pars)


# RSnwElev precipitation and elevation properties preserve values under zone labeling.
@pytest.mark.parametrize('n_zones', [1, 2])
def test_rsnwelev_labels_preserve_outputs(sakw1_model, n_zones):
    source = sakw1_model.rsnwelev_pars
    fields = ('taelev', 'talr', 'pxtemp', 'aetbl_values', 'forcings_mat')
    pars = replace(source, zone_names=None, **{
        key: getattr(source, key)[..., :n_zones] for key in fields
    })
    names = ['upper', 'lower'][:n_zones]
    named = nwsrfs.RSnwElev(replace(pars, zone_names=names))
    unnamed = nwsrfs.RSnwElev(pars)
    for prop, prefix in [('forcing_ptps', 'ptps'), ('area_elev_table', 'elev')]:
        expected = getattr(unnamed, prop)
        assert list(expected.columns) == [f'{prefix}_{i}' for i in range(n_zones)]
        actual = getattr(named, prop)
        pd.testing.assert_frame_equal(actual, expected.set_axis(names, axis=1),
                                      check_exact=True)
        pd.testing.assert_frame_equal(getattr(named, prop), actual, check_exact=True)
    table = named.area_elev_table
    table.iloc[0, 0] = -999.
    pd.testing.assert_frame_equal(named.area_elev_table,
                                  unnamed.area_elev_table.set_axis(names, axis=1),
                                  check_exact=True)


@pytest.fixture(params=['ordinates', 'scale', 'toc'])
def uh_case(request):
    area = np.array([10., 20.])
    if request.param == 'ordinates':
        volume = area * 0.386102 * 5280**2 / 12
        ordinates = np.array([0., 0.25, 0.5, 0.25])[:, None] * volume / 21600
        return nwsrfs.OrdinatesUh, nwsrfs.OrdinatesUhPars(6, area, ordinates)
    option = {request.param: np.array([6., 12.]) if request.param == 'scale'
              else np.array([48., 72.])}
    return nwsrfs.GammaUh, nwsrfs.GammaUhPars(6, area, np.array([2., 3.]), **option)


# GammaUh and OrdinatesUh accept zone-name sequences and normalize them to strings.
def test_uh_assignment(uh_case, names):
    wrapper, original = uh_case
    pars = replace(original, zone_names=names)
    wrapper(pars)
    np.testing.assert_array_equal(pars.zone_names, np.asarray(names, dtype=str))


# GammaUh and OrdinatesUh reject label dimensions and counts that do not match zones.
def test_uh_validation(uh_case, invalid_labels):
    names, message = invalid_labels
    wrapper, original = uh_case
    pars = replace(original, zone_names=names)
    assert pars.zone_names.shape == np.asarray(names).shape
    with pytest.raises(ValueError, match=f'zone_names.*{message}'):
        wrapper(pars)


# UH properties, return_uh, and return_sf preserve values with distinct or duplicate labels.
@pytest.mark.parametrize('names', [['upper', 'lower'], ['same', 'same']])
def test_uh_labeled_outputs_and_sacsnow_routing(uh_case, nrkw1_model, names):
    wrapper, original = uh_case
    named = wrapper(replace(original, zone_names=names))
    unnamed = wrapper(original)
    for actual, expected in [(named.uh, unnamed.uh),
                             (named.return_uh(3), unnamed.return_uh(3))]:
        assert list(expected.columns) == ['uh_0', 'uh_1']
        pd.testing.assert_frame_equal(actual, expected.set_axis(names, axis=1))

    tci = nwsrfs.SacSnow(replace(nrkw1_model.sacsnow_pars,
                               zone_names=names)).sacsnow_tci.iloc[:200]
    for instantaneous in [True, False]:
        expected = unnamed.return_sf(tci, return_inst=instantaneous)
        assert list(expected.columns) == ['sf_0', 'sf_1']
        actual = named.return_sf(tci, return_inst=instantaneous)
        pd.testing.assert_frame_equal(actual, expected.set_axis(names, axis=1))
