"""Exercise forcing-adjustment validation and supplied climatology directly."""
import copy
from dataclasses import replace

import numpy as np
import pandas as pd
import pytest

from nwsrfs_py import nwsrfs, simulation


# Copy consistent two-zone inputs and supply a climatology for every forcing type.
@pytest.fixture
def fa_inputs(nrkw1_model):
    inputs = copy.deepcopy(nrkw1_model.fa_pars)
    for name, value in [('map', 100.), ('mat', 10.), ('pet', 50.), ('ptps', 0.25)]:
        inputs[name].climo = np.full(12, value)
    return inputs


# Construct the public FA wrapper from a named set of forcing parameter objects.
def make_fa(inputs):
    return nwsrfs.FA(**{f'{name}_dataclass': pars for name, pars in inputs.items()})


# Check that required forcings, PET-specific inputs, and climatology/forcing bounds
# are validated across the four input objects before compiled execution.
@pytest.mark.parametrize('forcing, field, value, message', [
    ('map', 'forcings', None, 'map_dataclass must supply forcings'),
    ('mat', 'forcings', None, 'mat_dataclass must supply forcings'),
    ('ptps', 'forcings', None, 'ptps_dataclass must supply forcings'),
    ('pet', 'peadj_m', None, 'peadj_m must be passed'),
    ('map', 'climo', None, 'mixed use of the climo'),
    ('map', 'climo', np.full(12, -1.), 'map climatology must be nonnegative'),
    ('pet', 'climo', np.full(12, -1.), 'pet climatology must be nonnegative'),
    ('ptps', 'climo', np.full(12, 1.1), 'ptps climatology must be between'),
])
def test_fa_rejects_incompatible_inputs(fa_inputs, forcing, field, value, message):
    setattr(fa_inputs[forcing], field, value)
    with pytest.raises(ValueError, match=message):
        make_fa(fa_inputs)


# Check that individually valid area/latitude arrays cannot silently reorder zones
# between different FA input objects.
@pytest.mark.parametrize('field', ['area', 'alat'])
def test_fa_requires_matching_zone_metadata(fa_inputs, field):
    original = getattr(fa_inputs['map'], field)
    assert original[0] != original[1]
    setattr(fa_inputs['mat'], field, original[::-1].copy())
    with pytest.raises(ValueError, match=f'mat_dataclass.{field} must match'):
        make_fa(fa_inputs)


# Check that a regular but shifted forcing time axis is rejected across FA inputs.
def test_fa_requires_matching_dates(fa_inputs):
    pars = fa_inputs['mat']
    dates = pd.to_datetime(dict(year=pars.year, month=pars.month, day=pars.day,
                               hour=pars.hour)) + pd.Timedelta(hours=6)
    for name in ('year', 'month', 'day', 'hour'):
        setattr(pars, name, getattr(dates.dt, name).to_numpy())
    with pytest.raises(ValueError, match='equal date ranges'):
        make_fa(fa_inputs)


# Check that negative precipitation, out-of-range snow fractions, and explicit PET
# forcing arrays are rejected, with the remaining array shapes kept valid.
@pytest.mark.parametrize('problem, message', [
    ('negative_map', 'map forcings values must be >= 0'),
    ('invalid_ptps', 'ptps forcings values must be between'),
    ('pet_forcings', 'pet forcings cannot be passed'),
])
def test_fa_rejects_invalid_forcing_values(fa_inputs, problem, message):
    if problem == 'negative_map':
        fa_inputs['map'].forcings[0, 0] = -1.
    elif problem == 'invalid_ptps':
        fa_inputs['ptps'].forcings[0, 0] = 1.1
    else:
        fa_inputs['pet'].forcings = fa_inputs['map'].forcings.copy()
    with pytest.raises(ValueError, match=message):
        make_fa(fa_inputs)


# Check that a dataclass validation error identifies its forcing and preserves the
# original exception as the cause for callers diagnosing bad inputs.
def test_fa_validation_error_identifies_forcing(fa_inputs):
    fa_inputs['pet'].peadj_m = np.ones((11, 2))
    with pytest.raises(RuntimeError, match='pet_dataclass.*length of 12') as error:
        make_fa(fa_inputs)
    assert isinstance(error.value.__cause__, ValueError)


# Check a complete short FA run using supplied climatology: simple scaling, separate
# PET-to-demand factors by zone, correctly labeled tables, and unchanged input arrays.
def test_fa_supplied_climatology_and_diagnostic_tables(fa_inputs):
    for name, pars in fa_inputs.items():
        for field in ('year', 'month', 'day', 'hour'):
            setattr(pars, field, getattr(pars, field)[:16].copy())
        if pars.forcings is not None:
            pars.forcings = pars.forcings[:16].copy()
        pars.pars = np.array([1., 0., 10., 0.])
        bounds = (-100., 100.) if name == 'mat' else (0., 10000.)
        pars.limits = np.tile(bounds, (12, 1))
    fa_inputs['map'].pars[0] = 2.
    fa_inputs['ptps'].pars[0] = 0.5
    fa_inputs['pet'].peadj_m = np.tile([1., 2.], (12, 1))
    before = copy.deepcopy(fa_inputs)
    model = make_fa(fa_inputs)
    output = model.forcings
    np.testing.assert_allclose(output['map'], before['map'].forcings * 2.)
    np.testing.assert_allclose(output['mat'], before['mat'].forcings)
    np.testing.assert_allclose(output['ptps'], before['ptps'].forcings * 0.5)
    assert (output['pet'].to_numpy() > 0).any()
    np.testing.assert_allclose(output['etd'], output['pet'] * [1., 2.])
    for frame in output.values():
        assert frame.shape == (16, 2)
        assert frame.index.name == 'datetime'
        assert np.isfinite(frame.to_numpy()).all()
    months = pd.Index(range(1, 13), name='month')
    expected_climo = pd.DataFrame({
        name: before[name].climo for name in ('map', 'mat', 'pet', 'ptps')
    }, index=months)
    pd.testing.assert_frame_equal(model.forcings_climo, expected_climo)
    expected_factors = pd.DataFrame({
        'map': 2., 'mat': 0., 'pet': 1., 'ptps': 0.5,
    }, index=months)
    pd.testing.assert_frame_equal(model.fa_factors, expected_factors)
    table = model.peadj_table
    pd.testing.assert_frame_equal(table, pd.DataFrame(
        before['pet'].peadj_m, index=months, columns=['peadj_0', 'peadj_1']))
    table.iloc[0, 0] = -99.
    np.testing.assert_array_equal(fa_inputs['pet'].peadj_m, before['pet'].peadj_m)
    for name in fa_inputs:
        np.testing.assert_array_equal(fa_inputs[name].climo, before[name].climo)
        if before[name].forcings is not None:
            np.testing.assert_array_equal(fa_inputs[name].forcings, before[name].forcings)


# FAPars accepts label sequences and normalizes each forcing's zone names to strings.
@pytest.mark.parametrize('names', [
    ['upper', 'lower'], ('upper', 'lower'), np.array(['upper', 'lower']),
    np.array([10, 20]),
])
def test_fa_zone_names_assignment(fa_inputs, names):
    for original in fa_inputs.values():
        pars = replace(original, zone_names=names)
        pars.validate()
        np.testing.assert_array_equal(pars.zone_names, np.asarray(names, dtype=str))


# FA validates label dimensions and counts and identifies the offending forcing.
@pytest.mark.parametrize('forcing', ['map', 'mat', 'ptps', 'pet'])
@pytest.mark.parametrize('names, message', [
    ('upper', 'one-dimensional'), (np.array('upper'), 'one-dimensional'),
    ([['upper'], ['lower']], 'one-dimensional'),
    ([], 'same length'), (['upper'], 'same length'),
    (['upper', 'middle', 'lower'], 'same length'),
])
def test_fa_zone_names_validation(fa_inputs, forcing, names, message):
    pars = replace(fa_inputs[forcing], zone_names=names)
    assert pars.zone_names.shape == np.asarray(names).shape
    fa_inputs[forcing] = pars
    with pytest.raises(RuntimeError, match=f'{forcing}_dataclass.*zone_names.*{message}'):
        make_fa(fa_inputs)


# FA.forcings applies per-forcing labels without changing values or diagnostic tables.
@pytest.mark.parametrize('n_zones', [1, 2])
@pytest.mark.parametrize('mixed', [False, True])
def test_fa_zone_names_preserve_outputs(fa_inputs, n_zones, mixed):
    unnamed_inputs = {}
    named_inputs = {}
    for key, original in fa_inputs.items():
        pars = replace(
            original, area=original.area[:n_zones], alat=original.alat[:n_zones],
            forcings=(None if original.forcings is None else original.forcings[:, :n_zones]),
            peadj_m=(None if original.peadj_m is None else original.peadj_m[:, :n_zones]),
            zone_names=None)
        unnamed_inputs[key] = pars
        names = None if mixed and key == 'mat' else [f'{key}_upper', f'{key}_lower'][:n_zones]
        named_inputs[key] = replace(pars, zone_names=names)
    unnamed = make_fa(unnamed_inputs)
    named = make_fa(named_inputs)
    actual = named.forcings
    assert actual.keys() == unnamed.forcings.keys()
    for key, frame in unnamed.forcings.items():
        assert list(frame.columns) == list(range(n_zones))
        source = 'pet' if key == 'etd' else key
        names = named_inputs[source].zone_names
        expected = frame if names is None else frame.set_axis(names, axis=1)
        pd.testing.assert_frame_equal(actual[key], expected, check_exact=True)
        pd.testing.assert_frame_equal(named.forcings[key], actual[key], check_exact=True)
    for property_name in ('fa_factors', 'forcings_climo', 'peadj_table'):
        pd.testing.assert_frame_equal(getattr(named, property_name),
                                      getattr(unnamed, property_name), check_exact=True)


# NwsrfsRun forcing outputs and total flow match the former FA column-renaming path.
@pytest.mark.parametrize('basin, adjustments', [
    ('NRKW1', True), ('SFLN2', True), ('DSBT2', True), ('FSSO3', True),
    ('WCHW1', True), ('WGCM8', True), ('SAKW1', True),
    ('NRKW1', False), ('SFLN2', ['map', 'ptps']),
])
def test_simulation_matches_previous_fa_renaming(monkeypatch, basin, adjustments):
    model = simulation.NwsrfsRun.load_example(basin, forcing_adj=adjustments)
    for pars in model.fa_pars.values():
        assert tuple(pars.zone_names) == model.zone_names
    actual = model.forcings
    assert set(actual) == {'map', 'mat', 'ptps', 'pet', 'etd'}
    total = model.sim
    prepare = simulation.NwsrfsRun._fa_run

    def previous_prepare(self, validate=True):
        prepare(self, validate=validate)
        inputs = {f'{key}_dataclass': replace(pars, zone_names=None)
                  for key, pars in self.fa_pars.items()}
        nwsrfs.FA.__init__(self, **inputs, validate=validate)

    def previous_forcings(self):
        return {key.split('_')[0]: frame.set_axis(self.zone_names, axis=1)
                for key, frame in nwsrfs.FA.forcings.fget(self).items()}

    monkeypatch.setattr(simulation.NwsrfsRun, '_fa_run', previous_prepare)
    monkeypatch.setattr(simulation.NwsrfsRun, 'forcings', property(previous_forcings))
    previous = simulation.NwsrfsRun.load_example(basin, forcing_adj=adjustments)
    expected = previous.forcings
    assert list(actual) == list(expected)
    for key, frame in expected.items():
        pd.testing.assert_frame_equal(actual[key], frame, check_exact=True)
    for property_name in ('fa_factors', 'forcings_climo', 'peadj_table'):
        pd.testing.assert_frame_equal(getattr(model, property_name),
                                      getattr(previous, property_name), check_exact=True)
    pd.testing.assert_series_equal(total, previous.sim, check_exact=True)
