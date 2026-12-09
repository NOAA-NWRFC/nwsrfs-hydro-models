"""Zone and reach labels preserve wrapper values and simulation behavior."""
from dataclasses import fields, replace

import numpy as np
import pandas as pd
import pytest

from nwsrfs_py import nwsrfs, simulation


# SacSnowPars normalizes zone-name sequences to Unicode strings in input order.
@pytest.mark.parametrize('names', [
    np.array(['upper', 'lower']), ['upper', 'lower'], ('upper', 'lower'),
    np.array([10, 20]),
])
def test_sacsnow_zone_names_assignment(nrkw1_model, names):
    pars = replace(nrkw1_model.sacsnow_pars, zone_names=names)
    pars.validate()
    np.testing.assert_array_equal(pars.zone_names, np.asarray(names, dtype=str))
    assert pars.zone_names.dtype.kind == 'U'


# SacSnowPars.validate rejects zone labels with invalid dimensions or counts.
@pytest.mark.parametrize('names, message', [
    ('upper', 'one-dimensional'),
    (np.array('upper'), 'one-dimensional'),
    ([['upper'], ['lower']], 'one-dimensional'),
    ([], 'same length'),
    (['upper'], 'same length'),
    (['upper', 'middle', 'lower'], 'same length'),
])
def test_sacsnow_zone_names_validation(nrkw1_model, names, message):
    pars = replace(nrkw1_model.sacsnow_pars, zone_names=names)
    assert pars.zone_names.shape == np.asarray(names).shape
    with pytest.raises(ValueError, match=f'zone_names.*{message}'):
        pars.validate()


# SacSnow flow and state properties preserve values and zone order in either access order.
@pytest.mark.parametrize('n_zones', [1, 2])
@pytest.mark.parametrize('states_first', [False, True])
def test_sacsnow_zone_labels_preserve_outputs(nrkw1_model, n_zones, states_first):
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
    if states_first:
        named_states = named.sacsnow_states
        named_tci = named.sacsnow_tci
    else:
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
@pytest.mark.parametrize('names', [
    ['upper', 'lower'], ('upper', 'lower'), np.array(['upper', 'lower']),
    np.array([10, 20]),
])
def test_lagk_assignment(pars, names):
    named = replace(pars, reach_names=names)
    named.validate()
    np.testing.assert_array_equal(named.reach_names, np.asarray(names, dtype=str))


# Lagk rejects reach labels with invalid dimensions or counts.
@pytest.mark.parametrize('names, message', [
    ('upper', 'one-dimensional'), (np.array('upper'), 'one-dimensional'),
    ([['upper'], ['lower']], 'one-dimensional'),
    ([], 'same length'), (['upper'], 'same length'),
    (['upper', 'middle', 'lower'], 'same length'),
])
def test_lagk_validation(pars, names, message):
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


# Lagk flow and state properties preserve values and reach order in either access order.
@pytest.mark.parametrize('count', [1, 2])
@pytest.mark.parametrize('states_first', [False, True])
def test_lagk_outputs(pars, count, states_first):
    values = {field.name: getattr(pars, field.name)[..., :count]
              for field in fields(pars)
              if field.name not in ('year', 'month', 'day', 'hour', 'reach_names')}
    pars = replace(pars, **values)
    names = ['upper', 'lower'][:count]
    named = nwsrfs.Lagk(replace(pars, reach_names=names))
    unnamed = nwsrfs.Lagk(pars)
    if states_first:
        states = named.lagk_states
        routed = named.lagk_route
    else:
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


# NwsrfsRun routing, states, and total flow match the former reach-renaming path.
@pytest.mark.parametrize('basin', ['nrkw1', 'sakw1', 'snai1'])
def test_lagk_simulation_matches_previous_reach_renaming(request, monkeypatch, basin):
    model = request.getfixturevalue(f'{basin}_model')
    assert tuple(model.lagk_pars.reach_names) == model.upflow_names
    routed = model.lagk_route
    states = model.lagk_states
    total = model.sim
    prepare = simulation.NwsrfsRun._lagk_run

    def previous_prepare(self, validate=True):
        prepare(self, validate=validate)
        nwsrfs.Lagk.__init__(
            self, replace(self.lagk_pars, reach_names=None), validate=validate)

    def previous_route(self):
        return nwsrfs.Lagk.lagk_route.fget(self).set_axis(self.upflow_names, axis=1)

    def previous_states(self):
        return {key: frame.set_axis(self.upflow_names, axis=1)
                for key, frame in nwsrfs.Lagk.lagk_states.fget(self).items()}

    monkeypatch.setattr(simulation.NwsrfsRun, '_lagk_run', previous_prepare)
    monkeypatch.setattr(simulation.NwsrfsRun, 'lagk_route', property(previous_route))
    monkeypatch.setattr(simulation.NwsrfsRun, 'lagk_states', property(previous_states))
    previous = simulation.NwsrfsRun.load_example(basin.upper())
    pd.testing.assert_frame_equal(routed, previous.lagk_route, check_exact=True)
    assert states.keys() == previous.lagk_states.keys()
    for key, frame in previous.lagk_states.items():
        pd.testing.assert_frame_equal(states[key], frame, check_exact=True)
    pd.testing.assert_series_equal(total, previous.sim, check_exact=True)


# RSnwElevPars normalizes zone-name sequences to strings in input order.
@pytest.mark.parametrize('names', [
    ['upper', 'lower'], ('upper', 'lower'), np.array(['upper', 'lower']),
    np.array([10, 20]),
])
def test_rsnwelev_assignment(sakw1_model, names):
    pars = replace(sakw1_model.rsnwelev_pars, zone_names=names)
    pars.validate()
    np.testing.assert_array_equal(pars.zone_names, np.asarray(names, dtype=str))


# RSnwElev rejects zone labels with invalid dimensions or counts.
@pytest.mark.parametrize('names, message', [
    ('upper', 'one-dimensional'), (np.array('upper'), 'one-dimensional'),
    ([['upper'], ['lower']], 'one-dimensional'),
    ([], 'same length'), (['upper'], 'same length'),
    (['upper', 'middle', 'lower'], 'same length'),
])
def test_rsnwelev_validation(sakw1_model, names, message):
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


# NwsrfsRun precipitation and total flow match the former RSnwElev labeling path.
@pytest.mark.parametrize('basin', ['FSSO3', 'SAKW1'])
def test_rsnwelev_simulation_matches_previous_ptps_labeling(monkeypatch, basin):
    model = simulation.NwsrfsRun.load_example(basin)
    assert tuple(model.rsnwelev_pars.zone_names) == model.zone_names
    forcings = model.forcings
    total = model.sim
    constructor = nwsrfs.RSnwElevPars

    def previous_parameters(*args, **kwargs):
        kwargs['zone_names'] = None
        return constructor(*args, **kwargs)

    monkeypatch.setattr(nwsrfs, 'RSnwElevPars', previous_parameters)
    previous = simulation.NwsrfsRun.load_example(basin)
    pd.testing.assert_frame_equal(model.forcings_raw['ptps'],
                                  previous.forcings_raw['ptps'], check_exact=True)
    for key, frame in previous.forcings.items():
        pd.testing.assert_frame_equal(forcings[key], frame, check_exact=True)
    pd.testing.assert_series_equal(total, previous.sim, check_exact=True)
    # Inherited diagnostics gain labels; only these column names change.
    for prop, prefix in [('forcing_ptps', 'ptps'), ('area_elev_table', 'elev')]:
        old = getattr(previous, prop)
        assert list(old.columns) == [f'{prefix}_{i}' for i in range(model.n_zones)]
        pd.testing.assert_frame_equal(getattr(model, prop),
                                      old.set_axis(model.zone_names, axis=1),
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
@pytest.mark.parametrize('names', [
    ['upper', 'lower'], ('upper', 'lower'), np.array(['upper', 'lower']),
    np.array([10, 20]),
])
def test_uh_assignment(uh_case, names):
    wrapper, original = uh_case
    pars = replace(original, zone_names=names)
    wrapper(pars)
    np.testing.assert_array_equal(pars.zone_names, np.asarray(names, dtype=str))


# GammaUh and OrdinatesUh reject label dimensions and counts that do not match zones.
@pytest.mark.parametrize('names, message', [
    ('upper', 'one-dimensional'), (np.array('upper'), 'one-dimensional'),
    ([['upper'], ['lower']], 'one-dimensional'),
    ([], 'same length'), (['upper'], 'same length'),
    (['upper', 'middle', 'lower'], 'same length'),
])
def test_uh_validation(uh_case, names, message):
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

# NwsrfsRun UH methods and total flow match the former column-renaming path.
@pytest.mark.parametrize('basin', [
    'nrkw1', 'sfln2', 'dsbt2', 'fsso3', 'wchw1', 'wgcm8', 'sakw1',
])
def test_uh_simulation_matches_previous_column_renaming(request, monkeypatch, basin):
    model = request.getfixturevalue(f'{basin}_model')
    unnamed = type(model._uh)(replace(model.uh_pars, zone_names=None))

    class PreviousLabels:
        """Reproduce the old unnamed UH plus NwsrfsRun column renaming."""
        @property
        def uh(self):
            return unnamed.uh.set_axis(model.uh_zone_names, axis=1)

        def return_uh(self, tstep):
            return unnamed.return_uh(tstep).set_axis(model.uh_zone_names, axis=1)

        def return_sf(self, tci, return_inst=True):
            return unnamed.return_sf(tci, return_inst).set_axis(model.uh_zone_names, axis=1)

    def outputs():
        return [model.uh, model.return_uh(1),
                model.return_sf(model.sacsnow_tci, True),
                model.return_sf(model.sacsnow_tci, False),
                model.sacsnow_sf(True), model.sacsnow_sf(False)]

    actual = outputs()
    actual_sim = model.sim
    monkeypatch.setattr(model, '_uh', PreviousLabels())
    for new, previous in zip(actual, outputs()):
        pd.testing.assert_frame_equal(new, previous, check_exact=True)
    pd.testing.assert_series_equal(actual_sim, model.sim, check_exact=True)
