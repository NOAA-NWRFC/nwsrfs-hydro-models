"""Validate precedence and ambiguity of precipitation typing sources."""
import copy
from pathlib import Path

import numpy as np
import pandas as pd
import pytest

from nwsrfs_py import nwsrfs, simulation
from nwsrfs_py.simulation import _NwrfcAcPrep


# Create temporary two-zone parameter and forcing files in reversed zone order for
# input-loading and alignment tests.
@pytest.fixture
def local_prep(tmp_path):
    prep = _NwrfcAcPrep.__new__(_NwrfcAcPrep)
    prep.pars_path = tmp_path / 'pars.csv'
    pd.DataFrame([
        {'name': name, 'type': kind, 'zone': zone,
         'p_name': f'{name}_{zone}', 'value': 10.}
        for zone in ('TEST-1', 'TEST-2')
        for kind, name in [('sac', 'uztwm'), ('uh', 'unit_shape'), ('snow', 'mfmax')]
    ]).to_csv(prep.pars_path, index=False)
    prep.daily_flow_path = tmp_path / 'daily.csv'
    prep.daily_flow_logic = True
    pd.DataFrame({'year': [2000], 'month': [1], 'day': [1],
                  'flow_cfs': [1.]}).to_csv(prep.daily_flow_path, index=False)
    paths = []
    # Reverse file order deliberately to test alignment by zone identity.
    for zone, value in (('TEST-2', 2.), ('TEST-1', 1.)):
        name = f'forcing_por_{zone}.csv'
        pd.DataFrame({'year': [2000, 2000], 'month': [1, 1], 'day': [1, 1],
                      'hour': [0, 6], 'map_mm': [value, value],
                      'mat_degc': [value + 10, value + 10],
                      'ptps': [value / 10, value / 10]}).to_csv(tmp_path / name, index=False)
        paths.append({'path': str(tmp_path), 'file_name': name})
    prep.forcings_por_df = pd.DataFrame(paths)
    prep.area_elev_logic = prep.inst_flow_logic = prep.upflow_logic = False
    prep.localflow_logic = True
    return prep


# Prepare an isolated NRKW1 example without SNOW-17 for forcing-adjustment and latitude
# checks.
@pytest.fixture
def no_snow_model(nrkw1_model):
    model = copy.deepcopy(nrkw1_model)
    model.pars = model.pars.loc[(model.pars.type != 'snow') | (model.pars.name == 'alat')].copy()
    model.forcings_raw.pop('ptps')
    model.ptps_logic = False
    model.area_elev_logic = False
    model._interrogate_pars()
    model._typing_check(any_ptps=False)
    return model


# Check that loading selects complete PTPS coverage or an area-elevation curve, rejects
# ambiguous or missing sources, and ignores partial PTPS when a curve is available.
@pytest.mark.parametrize('ptps', [(True, True), (False, False), (True, False)])
@pytest.mark.parametrize('has_area', [True, False])
def test_precipitation_input_combinations(local_prep, ptps, has_area):
    prep = local_prep
    for zone, present in zip(('TEST-1', 'TEST-2'), ptps):
        if not present:
            path = prep.pars_path.parent / f'forcing_por_{zone}.csv'
            pd.read_csv(path).drop(columns='ptps').to_csv(path, index=False)
    prep.area_elev_logic = has_area
    prep.area_elev_path = prep.pars_path.parent / 'area_elev.csv' if has_area else None
    if has_area:
        pd.DataFrame({'quantile':[0.,1.], 'TEST-1':[100.,200.],
                      'TEST-2':[200.,300.]}).to_csv(prep.area_elev_path,index=False)
    if all(ptps) and has_area:
        with pytest.raises(ValueError, match='Ambiguous precipitation typing inputs') as exc:
            prep._load_files()
        assert 'Remove the area_elev* CSV' in str(exc.value)
    elif not all(ptps) and not has_area:
        with pytest.raises(ValueError, match='Precipitation typing requires'):
            prep._load_files()
    else:
        prep._load_files()
        assert prep.ptps_logic == all(ptps)
        assert ('ptps' in prep.forcings_raw) == all(ptps)
        assert (prep.area_elev is not None) == has_area


# Check that configurations without SNOW-17 reject PTPS or area-elevation inputs and
# accept having neither.
@pytest.mark.parametrize('ptps,area', [(False, False), (True, False),
                                     (False, True), (True, True)])
def test_no_snow_typing_inputs(ptps, area):
    prep = _NwrfcAcPrep.__new__(_NwrfcAcPrep)
    prep.localflow_logic = True
    prep.snow17_logic = False
    prep.ptps_logic, prep.area_elev_logic = ptps, area
    if ptps or area:
        with pytest.raises(ValueError, match='without SNOW-17'):
            prep._typing_check(any_ptps=ptps)
    else:
        prep._typing_check(any_ptps=ptps)


# Check that upstream routing parameters identify a routing-only configuration and
# bypass precipitation-typing requirements despite a placeholder forcing filename.
def test_routing_only_accepts_time_axis_forcing_file():
    prep = _NwrfcAcPrep.__new__(_NwrfcAcPrep)
    prep.pars = pd.DataFrame({'zone': ['UPSTREAM'], 'type': ['lagk'],
                              'name': ['lag']})
    prep.forcings_por_df = pd.DataFrame({'file_name': ['forcing_por_TEST.csv']})
    prep.upflow_logic = True
    prep._interrogate_pars()
    prep._typing_check(any_ptps=False)
    assert not prep.localflow_logic
    assert prep.upflow_names == ('UPSTREAM',)


# Check that runs without SNOW-17 retain the requested non-PTPS forcing adjustments,
# return zero snow states, and preserve simulation results after an unchanged parameter
# update.
@pytest.mark.parametrize('forcing_adj', [True, ['pet', 'ptps', 'map'], False])
def test_no_snow_preserves_adjustments_and_supports_updates(no_snow_model, forcing_adj):
    model = no_snow_model
    model._interrogate_fa_arg(forcing_adj)
    model.nwsrfs_run()
    expected = {'map', 'mat', 'pet'} if forcing_adj is True else set(forcing_adj or ()) - {'ptps'}
    assert isinstance(model.forcing_adj_types, tuple)
    assert set(model.forcing_adj_types) == expected
    for forcing in expected:
        names = [f'{forcing}_{suffix}' for suffix in ('scale', 'p_redist', 'std', 'shift')]
        values = model._parameter_arrays('fa', names, 'NRKW1')
        np.testing.assert_array_equal(model.fa_pars[forcing].pars,
                                      [values[name].item() for name in names])
        names = [f'{forcing}_{bound}_{month:02}' for month in range(1, 13)
                 for bound in ('lower', 'upper')]
        values = model._parameter_arrays('fa_limit', names, model.zone_names[:1])
        np.testing.assert_array_equal(model.fa_pars[forcing].limits,
                                      np.array([values[name].item() for name in names]).reshape(12, 2))
    for name in ('swe', 'aesc', 'psfall'):
        np.testing.assert_array_equal(model.sacsnow_states[name], 0.)
    before = model.sim.copy()
    model.update_pars(model.pars[['p_name', 'value']].iloc[:1])
    pd.testing.assert_series_equal(model.sim, before)


# Check that latitude remains required without SNOW-17 even when forcing adjustments are
# disabled.
def test_no_snow_requires_latitude(no_snow_model):
    model = no_snow_model
    model._interrogate_fa_arg(False)
    model.nwsrfs_run()
    model.pars = model.pars.loc[model.pars.name != 'alat']
    with pytest.raises(ValueError, match='alat'):
        model._fa_run()


# Check that DSBT2 produces no snow at its native three-hour timestep and that its
# neutral forcing adjustments give the same forcings and flow as disabling adjustments.
def test_dsbt2_no_snow_with_neutral_adjustments(dsbt2_model):
    unadjusted = simulation.NwsrfsRun.load_example('DSBT2', forcing_adj=False)
    assert set(dsbt2_model.forcing_adj_types) == {'map', 'mat', 'pet'}
    assert not unadjusted.forcing_adj_types
    for name in ('swe', 'aesc', 'psfall'):
        np.testing.assert_array_equal(dsbt2_model.sacsnow_states[name], 0.)
    np.testing.assert_array_equal(dsbt2_model.forcings_raw['ptps'], 0.)
    for name, forcing in dsbt2_model.forcings.items():
        pd.testing.assert_frame_equal(forcing, unadjusted.forcings[name])
    pd.testing.assert_series_equal(dsbt2_model.sim, unadjusted.sim)


# Check that single- and multi-zone examples derive PTPS independently for each zone,
# pass those fractions to SAC-Snow, and exclude them from forcing adjustment.
@pytest.mark.parametrize('example', ['fsso3_model', 'sakw1_model'], ids=['FSSO3', 'SAKW1'])
def test_generated_precipitation_fractions(request, example):
    model = request.getfixturevalue(example)
    assert not model.ptps_logic
    assert model.area_elev_logic
    assert 'ptps' not in model.forcing_adj_types
    # Build a reference directly from source parameters, without the orchestration's
    # parameter-array helper or its assembled RSnwElevPars object.
    values = model.pars.set_index(['type', 'name', 'zone']).value
    zones = list(model.zone_names)
    dates = model.dates
    references = []
    for zone in zones:
        single_zone = nwsrfs.RSnwElev(nwsrfs.RSnwElevPars(
            year=dates.year.to_numpy(), month=dates.month.to_numpy(),
            day=dates.day.to_numpy(), hour=dates.hour.to_numpy(),
            pxtemp=np.array([values.loc[('rsnwelev', 'pxtemp', zone)]]),
            talr=np.array([values.loc[('rsnwelev', 'talr', zone)]]),
            taelev=np.array([values.loc[('snow', 'elev', zone)]]),
            aetbl_index=model.area_elev.index.to_numpy(),
            aetbl_values=model.area_elev[[zone]].to_numpy(),
            forcings_mat=model.forcings_raw['mat'][[zone]].to_numpy(),
        )).forcing_ptps.iloc[:, 0].rename(zone)
        references.append(single_zone)
    reference = pd.concat(references, axis=1)
    ptps = model.forcings_raw['ptps']
    pd.testing.assert_frame_equal(ptps, reference)
    assert ptps.index.equals(dates)
    assert np.isfinite(ptps.to_numpy()).all()
    assert ((ptps >= 0) & (ptps <= 1)).all().all()
    assert ((ptps > 0) & (ptps < 1)).any().any()
    pd.testing.assert_frame_equal(model.forcings['ptps'], ptps)
    np.testing.assert_allclose(model.sacsnow_pars.forcings_ptps, ptps)


# Check that SAKW1's distinct zone fractions stay correctly labeled when parameter rows,
# temperature columns, or elevation columns are reordered independently.
@pytest.mark.parametrize('reordered', ['parameters', 'temperature', 'area_elevation'])
def test_sakw1_precipitation_typing_preserves_zone_alignment(sakw1_model, reordered):
    model = copy.deepcopy(sakw1_model)
    expected = sakw1_model.forcings_raw['ptps']
    assert not np.allclose(expected.iloc[:, 0], expected.iloc[:, 1])
    if reordered == 'parameters':
        model.pars = model.pars.iloc[::-1]
    elif reordered == 'temperature':
        model.forcings_raw['mat'] = model.forcings_raw['mat'].iloc[:, ::-1]
    else:
        model.area_elev = model.area_elev.iloc[:, ::-1]
    # Remove cached fractions so this comparison requires a new calculation.
    model.forcings_raw.pop('ptps')
    model._rsnwelev_run()
    pd.testing.assert_frame_equal(model.forcings_raw['ptps'], expected)


# Check that SAKW1 rejects a missing zone column and malformed area-elevation curves
# before calculating precipitation fractions.
@pytest.mark.parametrize('problem, message', [
    ('missing_zone', 'missing required columns: SAKW1-2'),
    ('duplicate_quantile', 'aetbl_index values must be strictly ascending'),
    ('out_of_range_quantile', 'aetbl_index must have fraction units'),
    ('decreasing_elevation', 'aetbl_values values must be strictly ascending'),
    ('nonfinite_elevation', 'aetbl_values.*finite'),
    ('single_point', 'aetbl_index must contain at least 2 points'),
])
def test_sakw1_rejects_invalid_area_elevation(sakw1_model, problem, message):
    model = copy.deepcopy(sakw1_model)
    if problem == 'missing_zone':
        model.area_elev = model.area_elev.drop(columns='SAKW1-2')
    elif problem in ('duplicate_quantile', 'out_of_range_quantile'):
        quantiles = model.area_elev.index.to_numpy(copy=True)
        if problem == 'duplicate_quantile':
            quantiles[1] = quantiles[0]
        else:
            quantiles[-1] = 1.1
        model.area_elev.index = quantiles
    elif problem == 'decreasing_elevation':
        model.area_elev.iloc[1, 1] = model.area_elev.iloc[0, 1] - 1
    elif problem == 'nonfinite_elevation':
        model.area_elev = model.area_elev.astype(float)
        model.area_elev.iloc[1, 1] = np.nan
    else:
        model.area_elev = model.area_elev.iloc[:1]
    with pytest.raises(ValueError, match=message):
        model._rsnwelev_run()


# Check that precipitation, temperature, and PTPS columns align with zone names rather
# than forcing-file order.
def test_forcing_columns_follow_zone_identity(local_prep):
    local_prep._load_files()
    for key, expected in [('map', [1., 2.]), ('mat', [11., 12.]), ('ptps', [.1, .2])]:
        frame = local_prep.forcings_raw[key]
        assert list(frame.columns) == ['TEST-1', 'TEST-2']
        np.testing.assert_array_equal(frame.iloc[0], expected)


# Check that loading rejects missing, misnamed, duplicated, or extra forcing-file
# entries that do not match the model zones.
@pytest.mark.parametrize('problem', ['missing', 'wrong', 'duplicate', 'extra'])
def test_forcing_files_must_match_zones(local_prep, problem):
    files = local_prep.forcings_por_df
    if problem == 'missing':
        local_prep.forcings_por_df = files.iloc[:1]
    elif problem == 'wrong':
        files.loc[0, 'file_name'] = 'forcing_por_UNKNOWN.csv'
    elif problem == 'duplicate':
        files.loc[0, 'file_name'] = files.loc[1, 'file_name']
    else:
        local_prep.forcings_por_df = pd.concat([files, files.iloc[:1]])
    with pytest.raises(ValueError, match='Forcing filenames must match'):
        local_prep._load_files()


# Check that a missing precipitation or temperature column identifies both the affected
# zone and column in the error.
@pytest.mark.parametrize('column', ['map_mm', 'mat_degc'])
def test_required_forcing_column_missing_from_one_zone(local_prep, column):
    row = local_prep.forcings_por_df.iloc[0]
    path = Path(row.path) / row.file_name
    pd.read_csv(path).drop(columns=column).to_csv(path, index=False)
    with pytest.raises(ValueError, match=f'TEST-2.*{column}'):
        local_prep._load_files()


# Check that any remaining PTPS column is rejected without SNOW-17, even when PTPS
# coverage is incomplete.
def test_no_snow_rejects_partial_ptps(local_prep):
    row = local_prep.forcings_por_df.iloc[0]
    path = Path(row.path) / row.file_name
    pd.read_csv(path).drop(columns='ptps').to_csv(path, index=False)
    pars = pd.read_csv(local_prep.pars_path)
    pars.loc[pars.type != 'snow'].to_csv(local_prep.pars_path, index=False)
    with pytest.raises(ValueError, match='without SNOW-17'):
        local_prep._load_files()


# Check that local-flow inputs load without SNOW-17 when both PTPS columns and area-
# elevation data are absent.
def test_no_snow_loads_without_ptps_or_area_elevation(local_prep):
    pars = pd.read_csv(local_prep.pars_path)
    pars.loc[pars.type != 'snow'].to_csv(local_prep.pars_path, index=False)
    for row in local_prep.forcings_por_df.itertuples():
        path = Path(row.path) / row.file_name
        pd.read_csv(path).drop(columns='ptps').to_csv(path, index=False)
    local_prep._load_files()
    assert local_prep.localflow_logic
    assert not local_prep.snow17_logic
    assert not local_prep.ptps_logic
    assert local_prep.area_elev is None
    assert set(local_prep.forcings_raw) == {'map', 'mat'}
