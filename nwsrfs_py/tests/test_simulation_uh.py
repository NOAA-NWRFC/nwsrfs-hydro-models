"""Exercise per-zone and shared unit hydrographs through NwsrfsRun."""
import copy
import shutil

import numpy as np
import pandas as pd
import pytest

from nwsrfs_py import nwsrfs, simulation, _utils


# Copy the bundled shared gamma and supplied-ordinate examples for routing and update
# tests, keeping the cached session fixtures unchanged.
@pytest.fixture(params=['wchw1_model', 'wgcm8_model'], ids=['WCHW1', 'WGCM8'])
def shared_model(request):
    return copy.deepcopy(request.getfixturevalue(request.param))


# Build a temporary NRKW1 example with one shared gamma or supplied-ordinate hydrograph
# while retaining the individual zone areas.
@pytest.fixture(params=['gamma', 'ordinate'])
def synthetic_shared_model(request, tmp_path):
    with _utils._get_example_dir('NRKW1') as source:
        shutil.copytree(source, tmp_path / 'basin')
    path = tmp_path / 'basin' / 'results_por_02' / 'pars_optimal.csv'
    pars = pd.read_csv(path)
    shape_rows = (pars.type == 'uh') & pars.name.isin(
        ['unit_shape', 'unit_toc', 'unit_toc_adj'])
    first_zone = sorted(pars.loc[shape_rows, 'zone'].unique())[0]
    shared = pars.loc[shape_rows & (pars.zone == first_zone)].copy()
    pars = pars.loc[~shape_rows].copy()
    #Use a name containing '-' to ensure the UH does not become a SAC-Snow zone.
    name = 'NRKW1-shared'
    if request.param == 'gamma':
        shared['zone'] = name
        shared['p_name'] = shared['name'] + '_' + name
    else:
        total_area = pars.loc[(pars.type == 'uh') & (pars.name == 'zone_area'), 'value'].sum()
        #A supplied UH must integrate to one inch over the combined area.
        values = np.array([0., 1., 2., 1.]) / 4
        values *= total_area * 0.386102 * 5280**2 / 12 / (6 * 3600)
        shared = pd.DataFrame([
            dict(name=f'uh_{i}', p_name=f'uh_{i}_{name}', type='uh', zone=name, value=v)
            for i, v in enumerate(values)
        ])
    pd.concat([pars, shared], ignore_index=True).sample(frac=1, random_state=42).to_csv(path, index=False)
    return simulation.NwsrfsRun(str(tmp_path / 'basin'), 'results_por_02')


# Replace gamma parameters with volume-normalized ordinates of different lengths and
# return the shuffled parameter table and expected padded arrays.
def ordinate_parameters(model):
    pars = model.pars.loc[~((model.pars.type == 'uh') & model.pars.name.isin(
        ['unit_shape', 'unit_toc', 'unit_toc_adj']))].copy()
    rows = []
    expected = np.full((12, len(model.zone_names)), np.nan)
    for j, zone in enumerate(model.zone_names):
        length = 12 if j == 0 else 3
        weights = np.arange(1, length + 1, dtype=float)
        area = model.pars.loc[(model.pars.type == 'uh') & (model.pars.name == 'zone_area') &
                              (model.pars.zone == zone), 'value'].item()
        values = weights / weights.sum() * (area * 0.386102 * 5280**2 / 12) / (model.dt_hours * 3600)
        expected[:length, j] = values
        for i, value in enumerate(values):
            rows.append(dict(p_name=f'uh_{i}_{zone}', name=f'uh_{i}', type='uh', zone=zone, value=value))
    return pd.concat([pars, pd.DataFrame(rows)], ignore_index=True).sample(frac=1, random_state=5), expected


# Per-zone supplied hydrographs and simulation integration.

# Check that supplied ordinates load correctly from CSV, preserve zone labels, route
# both output types like the direct wrapper, and rebuild after a shape update.
def test_ordinate_simulation_from_csv(nrkw1_model, tmp_path):
    pars, expected = ordinate_parameters(nrkw1_model)
    with _utils._get_example_dir('NRKW1') as source:
        shutil.copytree(source, tmp_path / 'basin')
    pars.to_csv(tmp_path / 'basin' / 'results_por_02' / 'pars_optimal.csv', index=False)
    model = simulation.NwsrfsRun(str(tmp_path / 'basin'), 'results_por_02')
    assert model.uh_type == 'ordinate'
    assert isinstance(model._uh, nwsrfs.OrdinatesUh)
    np.testing.assert_allclose(model.uh_pars.ordinates, expected, equal_nan=True)
    np.testing.assert_allclose(model.uh.to_numpy(), expected, equal_nan=True)
    assert tuple(model.uh.columns) == model.zone_names
    assert tuple(model.return_uh(1).columns) == model.zone_names
    assert np.isfinite(model.sim).all()
    direct = nwsrfs.OrdinatesUh(model.uh_pars)
    for instantaneous in [True, False]:
        wanted = direct.return_sf(model.sacsnow_tci, return_inst=instantaneous).set_axis(model.zone_names, axis=1)
        pd.testing.assert_frame_equal(model.return_sf(model.sacsnow_tci, return_inst=instantaneous), wanted)
    previous = model._uh
    update = model.pars.copy()
    #Modify the hydrograph shape while preserving total volume.
    select = (update.type == 'uh') & update.name.isin(['uh_0', 'uh_1']) & (update.zone == model.zone_names[0])
    update.loc[select, 'value'] = update.loc[select, 'value'].to_numpy()[::-1]
    model.update_pars(update)
    assert model._uh is not previous
    assert not np.array_equal(model.uh_pars.ordinates, expected, equal_nan=True)


# Check that supplied-hydrograph setup rejects a missing starting ordinate, numbering
# gaps, duplicate ordinates, or a missing zone area with a zone-specific error.
@pytest.mark.parametrize('problem', ['missing_zero', 'gap', 'duplicate', 'missing_area'])
def test_ordinate_parameter_errors(nrkw1_model, problem):
    model = copy.copy(nrkw1_model)
    model.pars, _ = ordinate_parameters(model)
    zone = model.zone_names[0]
    name = {'missing_zero': 'uh_0', 'gap': 'uh_5', 'duplicate': 'uh_1', 'missing_area': 'zone_area'}[problem]
    selected = (model.pars.type == 'uh') & (model.pars.name == name) & (model.pars.zone == zone)
    if problem == 'duplicate':
        model.pars = pd.concat([model.pars, model.pars.loc[selected]])
    else:
        model.pars = model.pars.loc[~selected]
    with pytest.raises(ValueError, match=zone):
        model._ordinatesuh_run()


# Check that both gamma and supplied-ordinate hydrograph setup return without work when
# local flow is disabled.
def test_uh_setup_skips_routing_only_reaches():
    model = simulation.NwsrfsRun.__new__(simulation.NwsrfsRun)
    model.localflow_logic = False
    assert model._gammauh_run() is None
    assert model._ordinatesuh_run() is None


# Check that supplied ordinates integrate with the SFLN2 simulation while retaining
# CHANLOSS and CONSUSE setup and finite output.
def test_ordinates_with_chanloss_and_consuse(sfln2_model):
    model = copy.deepcopy(sfln2_model)
    model.pars, expected = ordinate_parameters(model)
    model._interrogate_pars()
    model.nwsrfs_run()
    assert isinstance(model._uh, nwsrfs.OrdinatesUh)
    np.testing.assert_allclose(model.uh_pars.ordinates, expected, equal_nan=True)
    assert np.isfinite(model.sim).all()
    assert model.chanloss_pars is not None
    assert model.consuse_pars


# Shared hydrograph setup, routing, and zone mapping.

# Check that a shared hydrograph uses the combined area and its own output label while
# forcing adjustments retain individual zone areas.
def test_shared_uh_csv_setup_and_outputs(shared_model):
    model = shared_model
    assert model.shared_uh_logic
    assert model.n_zones > 1
    assert model.uh_zone_names == (model.zone_names[0].split('-')[0],)
    areas = model._parameter_arrays('uh', ['zone_area'], model.zone_names)['zone_area']
    np.testing.assert_allclose(model.uh_pars.area, [areas.sum()])
    for pars in model.fa_pars.values():
        np.testing.assert_allclose(pars.area, areas)
    assert tuple(model.uh.columns) == model.uh_zone_names
    assert tuple(model.return_uh(1).columns) == model.uh_zone_names
    assert tuple(model.sacsnow_sf().columns) == model.uh_zone_names
    assert np.isfinite(model.sim).all()


# Check that shuffled parameter rows and a hyphenated shared-UH name preserve the
# SAC-Snow zones and the separate shared routing label for both hydrograph types.
def test_shared_uh_shuffled_parameters_and_hyphenated_name(synthetic_shared_model):
    model = synthetic_shared_model
    assert model.shared_uh_logic
    assert model.zone_names == ('NRKW1-1', 'NRKW1-2')
    assert model.uh_zone_names == ('NRKW1-shared',)
    assert tuple(model.sacsnow_tci.columns) == model.zone_names
    assert tuple(model.uh.columns) == model.uh_zone_names
    assert tuple(model.sacsnow_sf().columns) == model.uh_zone_names


# Check that WGCM8's supplied ordinates represent one inch over the combined zone
# area and that a volume-preserving shape update rebuilds routing and changes flow.
def test_wgcm8_ordinate_update_preserves_combined_area_volume(wgcm8_model):
    model = copy.deepcopy(wgcm8_model)
    area_km2 = model.pars.loc[
        (model.pars.type == 'uh') & (model.pars.name == 'zone_area'), 'value'
    ].sum()
    # Convert one inch over the total area to cubic feet independently of the wrapper.
    one_inch_ft3 = area_km2 * 1e6 * 0.0254 / 0.028316846592
    original = model.uh_pars.ordinates.copy()
    original_volume = original.sum() * model.dt_hours * 3600
    assert original_volume / one_inch_ft3 == pytest.approx(1., abs=0.1)
    update = model.pars.loc[
        (model.pars.type == 'uh') & model.pars.name.isin(['uh_0', 'uh_1']),
        ['p_name', 'value'],
    ].copy()
    update['value'] = update.value.to_numpy()[::-1]
    old_uh = model._uh
    model.update_pars(update)
    expected = original.copy()
    expected[:2] = original[:2][::-1]
    assert model._uh is not old_uh
    np.testing.assert_allclose(model.uh_pars.ordinates, expected)
    np.testing.assert_allclose(model.uh_pars.area, [area_km2])
    assert model.uh_pars.ordinates.sum() * model.dt_hours * 3600 == pytest.approx(original_volume)
    assert not np.allclose(model.sim, wgcm8_model.sim)
    assert np.isfinite(model.sim).all()
    np.testing.assert_array_equal(wgcm8_model.uh_pars.ordinates, original)


# Check shared routing against independently area-weighted zone contributions, including
# reordered input columns, unchanged caller data, and updated area weights.
@pytest.mark.parametrize('instantaneous', [True, False])
def test_shared_uh_routes_area_weighted_tci(shared_model, instantaneous):
    model = shared_model
    tci = pd.DataFrame(0., index=pd.date_range('2000-01-01', periods=200, freq='6h'), columns=model.zone_names)
    tci.iloc[0] = np.arange(1, model.n_zones + 1) * 10.
    #Independent reference: area-weight separately routed zone flows.
    areas = model._parameter_arrays('uh', ['zone_area'], model.zone_names)['zone_area']
    weights = areas / areas.sum()
    contributions = [
        model._uh.return_sf(tci[[zone]], return_inst=instantaneous).iloc[:, 0]
        for zone in model.zone_names
    ]
    expected = sum(flow * weight for flow, weight in zip(contributions, weights)).to_frame(name=model.uh_zone_names[0])
    original = tci.copy(deep=True)
    actual = model.return_sf(tci, return_inst=instantaneous)
    np.testing.assert_allclose(actual, expected, rtol=2e-6, atol=1e-6)
    pd.testing.assert_frame_equal(model.return_sf(tci.loc[:, list(reversed(model.zone_names))], return_inst=instantaneous), actual)
    pd.testing.assert_frame_equal(tci, original)
    #Redistributing areas preserves the UH but changes each zone's contribution.
    new_pars = model.pars.loc[(model.pars.type == 'uh') & (model.pars.name == 'zone_area')].copy()
    #Preserve combined area so supplied ordinates remain volume-valid.
    new_pars['value'] = new_pars['value'].to_numpy()[::-1]
    model.update_pars(new_pars)
    np.testing.assert_allclose(model.uh_pars.area, [new_pars.value.sum()])
    new_areas = model._parameter_arrays('uh', ['zone_area'], model.zone_names)['zone_area']
    expected = sum(flow * weight for flow, weight in zip(contributions, new_areas / new_areas.sum()))
    np.testing.assert_allclose(model.return_sf(tci, return_inst=instantaneous).iloc[:, 0], expected, rtol=2e-6, atol=1e-6)
    assert not np.allclose(expected, actual.iloc[:, 0])


# Check that shared routing rejects a missing SAC-Snow inflow column before calling the
# hydrograph implementation.
@pytest.mark.parametrize('shared_model', ['wchw1_model'], indirect=True)
def test_shared_uh_rejects_missing_tci_zone(shared_model):
    tci = shared_model.sacsnow_tci
    with pytest.raises(ValueError, match='one column per SAC-Snow zone'):
        shared_model.return_sf(tci.iloc[:, :-1])


# Check that shared routing sums area-weighted inflows with pandas missing-value
# behavior, using a stub to isolate aggregation from routing.
@pytest.mark.parametrize('shared_model', ['wchw1_model'], indirect=True)
def test_shared_uh_uses_pandas_sum_for_missing_inflow(shared_model):
    tci = shared_model.sacsnow_tci.iloc[:10].copy()
    tci.iloc[0, 0] = np.nan
    areas = shared_model._parameter_arrays('uh', ['zone_area'], shared_model.zone_names)['zone_area']
    weights = pd.Series(areas / areas.sum(), index=shared_model.zone_names)
    class Capture:
        # Verify the aggregated inflow passed to the hydrograph and return it unchanged
        # for the missing-inflow test.
        def return_sf(self, inflow, **kwargs):
            assert inflow.iloc[0, 0] == pytest.approx(tci.iloc[0].mul(weights).sum())
            return inflow
    shared_model._uh = Capture()
    shared_model.return_sf(tci)


# Check that separate gamma and supplied-ordinate hydrographs match the SAC-Snow zones
# and reject an incomplete zone mapping.
@pytest.mark.parametrize('marker', ['unit_shape', 'uh_0'])
@pytest.mark.parametrize('sac_zones,uh_zones,shared', [
    (['B-low'], ['B-low'], False),
    (['B-low', 'B-high'], ['B-low', 'B-high'], False),
    (['B-low', 'B-high', 'B-mid'], ['B-low', 'B-high'], None),
])
def test_uh_zone_mapping(marker, sac_zones, uh_zones, shared):
    prep = simulation._NwrfcAcPrep.__new__(simulation._NwrfcAcPrep)
    prep.upflow_logic = False
    prep.forcings_por_df = pd.DataFrame({'zone': sac_zones})
    prep.pars = pd.DataFrame(
        [dict(type='sac', name='uztwm', zone=z) for z in sac_zones]
        + [dict(type='uh', name='zone_area', zone=z) for z in sac_zones]
        + [dict(type='uh', name=marker, zone=z) for z in uh_zones]
    )
    if shared is None:
        with pytest.raises(ValueError, match='one shared UH parameter set'):
            prep._interrogate_pars()
    else:
        prep._interrogate_pars()
        assert prep.shared_uh_logic is shared
        assert prep.uh_zone_names == tuple(sorted(uh_zones))
