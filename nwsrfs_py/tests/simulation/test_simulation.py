import glob
import os

import numpy as np
import pandas as pd
import pytest

from nwsrfs_py import nwsrfs, simulation, _utils


EXAMPLE_CONFIGURATIONS = [
    pytest.param('NRKW1', 6, 2, 'gamma', False, True, {'lagk'}, id='NRKW1'),
    pytest.param('SFLN2', 6, 3, 'gamma', False, True, {'chanloss', 'consuse'}, id='SFLN2'),
    pytest.param('DSBT2', 3, 1, 'ordinate', False, False, set(), id='DSBT2'),
    pytest.param('FSSO3', 6, 1, 'gamma', False, True, {'rsnwelev'}, id='FSSO3'),
    pytest.param('WCHW1', 6, 2, 'gamma', True, True, set(), id='WCHW1'),
    pytest.param('WGCM8', 6, 2, 'ordinate', True, True, set(), id='WGCM8'),
    pytest.param('SAKW1', 6, 2, 'gamma', False, True, {'rsnwelev', 'lagk'}, id='SAKW1'),
    pytest.param('SNAI1', 6, 0, None, None, None, {'lagk', 'chanloss'}, id='SNAI1'),
]


@pytest.fixture(scope="session")
def nrkw1_nofa_model():
    """Provides a pre-loaded NRKW1 model instance with no FA to test."""
    return simulation.NwsrfsRun.load_example('NRKW1', forcing_adj=False)


@pytest.fixture(scope="session")
def nrkw1_sim_baseline():
    """Provides a NWSRFS R wrapper return for NRKW1 simulation to test as baseline."""
    with _utils._get_example_dir('NRKW1') as example_dir:
        ts = pd.read_csv(os.path.join(example_dir,'results_por_02','optimal_6hr_inst.csv'))
    ts.index = pd.to_datetime(ts[['year','month','day','hour']])
    ts.drop(['year','month','day','hour'],axis=1,inplace=True)

    return ts.sim_flow_cfs.rename('r_sim_cfs')


@pytest.fixture(scope="session")
def sfln2_nomatpet_model():
    """Provides a pre-loaded SFLN2 model instance with no map and mat FA  test."""
    return simulation.NwsrfsRun.load_example('SFLN2', forcing_adj=['map','ptps'])


@pytest.fixture(scope="session")
def sfln2_shifted_model():
    """Use the explicit NWRFC shift required by the historical baseline."""
    return simulation.NwsrfsRun.load_example('SFLN2', shift_sf=True)


@pytest.fixture(scope="session")
def nrkw1_shifted_model():
    """Use the explicit NWRFC shift required by the historical baseline."""
    return simulation.NwsrfsRun.load_example('NRKW1', shift_sf=True)


@pytest.fixture(scope="session")
def sfln2_sim_baseline():
    """Provides a NWSRFS R wrapper return for SFLN2 simulation to test as baseline."""
    with _utils._get_example_dir('SFLN2') as example_dir:
        ts = pd.read_csv(os.path.join(example_dir,'results_por_01','optimal_6hr_inst.csv'))
    ts.index = pd.to_datetime(ts[['year','month','day','hour']])
    ts.drop(['year','month','day','hour'],axis=1,inplace=True)

    return ts.sim_flow_cfs.rename('r_sim_cfs')


@pytest.fixture(scope="session")
def sfln2_uh6_baseline():
    """Provides a NWSRFS R wrapper return for SFLN2 UH 6hr to test as baseline."""
    with _utils._get_example_dir('SFLN2') as example_dir:
        uh_files = glob.glob(os.path.join(example_dir,'results_por_01','uh_6hr*.csv'))
        uh_files.sort()
        uh_list = []
        for file in uh_files:
            uh_list.append(pd.read_csv(file))
    col_names = [os.path.basename(file).split('.')[0].split('_')[-1] for file in uh_files]
    uh = pd.concat(uh_list,axis=1)
    uh.columns = col_names

    return uh


@pytest.fixture(scope="session")
def sfln2_uh1_baseline():
    """Provides a NWSRFS R wrapper return for SFLN2 UH 1hr to test as baseline."""
    with _utils._get_example_dir('SFLN2') as example_dir:
        uh_files = glob.glob(os.path.join(example_dir,'results_por_01','uh_1hr*.csv'))
        uh_files.sort()
        uh_list = []
        for file in uh_files:
            uh_list.append(pd.read_csv(file))
    col_names = [os.path.basename(file).split('.')[0].split('_')[-1] for file in uh_files]
    uh = pd.concat(uh_list,axis=1)
    uh.columns = col_names

    return uh


@pytest.fixture(scope="session")
def sfln2_fa_baseline():
    """Provides a NWSRFS R wrapper return for SFLN2 FA adjustments to test as baseline."""
    with _utils._get_example_dir('SFLN2') as example_dir:
        fac = pd.read_csv(os.path.join(example_dir, 'results_por_01','fa_factors.csv'),index_col='month')
    return fac.rename(columns=lambda name: name.removesuffix('_fac'))


# Mean and peak discharge (cfs) from the bundled default runs before consolidation.
# These complement the full shifted-flow reference series for NRKW1 and SFLN2.
FLOW_SUMMARIES = {
    'NRKW1': (3590.294156, 49823.085937),
    'SFLN2': (141.327819, 1720.560075),
    'DSBT2': (41.505350, 11839.693359),
    'FSSO3': (2593.487433, 89009.270325),
    'WCHW1': (1111.720974, 37455.804977),
    'WGCM8': (2843.386809, 29196.033203),
    'SAKW1': (4388.178602, 116008.604839),
    'SNAI1': (4645.761882, 45366.917887),
}


def assert_forcing_labels(model):
    for pars in model.fa_pars.values():
        assert tuple(pars.zone_names) == model.zone_names
    forcings = model.forcings
    assert set(forcings) == {'map', 'mat', 'ptps', 'pet', 'etd'}
    for frame in forcings.values():
        assert tuple(frame.columns) == model.zone_names


# Check that each bundled example selects its expected model components and hydrograph,
# propagates its timestep, and returns finite flow aligned with the forcing dates.
@pytest.mark.parametrize(
    'lid, dt_hours, n_zones, uh_type, shared, snow, extra_components',
    EXAMPLE_CONFIGURATIONS,
)
def test_example_configuration(request, lid, dt_hours, n_zones, uh_type,
                               shared, snow, extra_components):
    model = request.getfixturevalue(f'{lid.lower()}_model')
    assert model.shift_sf is False
    assert model.localflow_logic == (n_zones > 0)
    assert model.upflow_logic == ('lagk' in extra_components)
    assert model.chanloss_logic == ('chanloss' in extra_components)
    assert model.consuse_logic == ('consuse' in extra_components)
    assert model.snow17_logic is snow
    assert model.shared_uh_logic is shared
    assert model.n_zones == n_zones
    assert len(model.zone_names) == n_zones
    assert model.uh_type == uh_type
    components = {
        name for name in ('fa', 'sacsnow', 'uh', 'rsnwelev', 'lagk', 'chanloss', 'consuse')
        if getattr(model, f'{name}_pars') is not None
    }
    local_components = {'fa', 'sacsnow', 'uh'} if n_zones else set()
    assert components == local_components | extra_components
    assert model.dt_hours == dt_hours
    assert (model.dates[1:] - model.dates[:-1] == pd.Timedelta(hours=dt_hours)).all()
    flow = model.sim
    assert flow.index.equals(model.dates)
    assert np.isfinite(flow).all()
    np.testing.assert_allclose([flow.mean(), flow.max()], FLOW_SUMMARIES[lid], rtol=1e-5)
    if model.lagk_pars is not None:
        assert tuple(model.lagk_pars.reach_names) == model.upflow_names
        assert tuple(model.lagk_route.columns) == model.upflow_names
        for frame in model.lagk_states.values():
            assert tuple(frame.columns) == model.upflow_names
    if model.rsnwelev_pars is not None:
        assert tuple(model.rsnwelev_pars.zone_names) == model.zone_names
        assert tuple(model.forcing_ptps.columns) == model.zone_names
        assert tuple(model.area_elev_table.columns) == model.zone_names
    if n_zones:
        assert_forcing_labels(model)
        expected_uh = nwsrfs.GammaUh if uh_type == 'gamma' else nwsrfs.OrdinatesUh
        assert isinstance(model._uh, expected_uh)
        assert model.sacsnow_pars.dt_seconds == dt_hours * 3600
        assert model.uh_pars.dt_hours == dt_hours
        assert tuple(model.uh_pars.zone_names) == model.uh_zone_names
        assert tuple(model._uh.uh.columns) == model.uh_zone_names
        assert tuple(model.sacsnow_tci.columns) == model.zone_names
        assert tuple(model.sacsnow_sf().columns) == model.uh_zone_names
        pd.testing.assert_frame_equal(model.sacsnow_sf(), model.return_sf(model.sacsnow_tci))
    else:
        assert model.chanloss_pars.dt_seconds == dt_hours * 3600

def test_fa(sfln2_model,sfln2_fa_baseline):

    sfln2_model_fa = sfln2_model.fa_factors

    pd.testing.assert_frame_equal(sfln2_model_fa, sfln2_fa_baseline, check_dtype=True, atol=1e-4)

def test_nofa(nrkw1_nofa_model):
    assert_forcing_labels(nrkw1_nofa_model)

    nofa_compare = pd.Series({'map':1.0,'mat':0.0,'pet':1.0,'ptps':1.0}).to_frame()

    nofa_return = nrkw1_nofa_model.fa_factors.abs().max().to_frame()
    pd.testing.assert_frame_equal(nofa_compare, nofa_return, check_dtype=True, atol=1e-5)

def test_nomatpet(sfln2_nomatpet_model,sfln2_fa_baseline):
    assert_forcing_labels(sfln2_nomatpet_model)

    nofa_compare = pd.Series({'mat':0.0,'pet':1.0}).to_frame()

    fac_return = sfln2_nomatpet_model.fa_factors

    fac_max = fac_return.max().abs().to_frame()
    nofa_return = fac_max.loc[fac_max.index.isin(['mat','pet'])]

    pd.testing.assert_frame_equal(nofa_compare, nofa_return, check_dtype=True, atol=1e-2)

    fa_compare = sfln2_fa_baseline.loc[:,['map','ptps']]

    fa_return = fac_return.loc[:,['map','ptps']]

    pd.testing.assert_frame_equal(fa_compare, fa_return, check_dtype=True, atol=1e-4)

def test_uh6hr(sfln2_model,sfln2_uh6_baseline):

    uh_compare = sfln2_model.uh.reset_index().drop(['hours'],axis=1)

    pd.testing.assert_frame_equal(uh_compare, sfln2_uh6_baseline, check_dtype=True, atol=1e-5)

def test_uh1hr(sfln2_model,sfln2_uh1_baseline):

    uh_compare = sfln2_model.return_uh(1).reset_index().drop(['hours'],axis=1)

    pd.testing.assert_frame_equal(uh_compare, sfln2_uh1_baseline, check_dtype=True, atol=1e-5)

def test_nrkw1_sim(nrkw1_shifted_model,nrkw1_sim_baseline):

    #Check for compiler drift
    pd.testing.assert_frame_equal(
        nrkw1_shifted_model.sim.to_frame(),
        nrkw1_sim_baseline.rename('sqin').to_frame(),
        check_names=False
    )

def test_sfln2_sim(sfln2_shifted_model,sfln2_sim_baseline):

    #The historical baseline averages the final incomplete day. Daily means now
    #require both midnight endpoints, so compare through the last midnight.
    last_midnight = sfln2_shifted_model.dates[-1].normalize()
    actual = sfln2_shifted_model.sim
    pd.testing.assert_frame_equal(
        actual.loc[:last_midnight].to_frame(),
        sfln2_sim_baseline.loc[:last_midnight].rename('sqin').to_frame(),
        check_names=False
    )
    #The remaining samples use the adjustment from the last complete day.
    states = sfln2_shifted_model.consuse_states
    assert states['qdiv'].index[-1] == last_midnight - pd.Timedelta(days=1)
    last_adjustment = states['qdiv'].iloc[-1].sum() - states['qrf_out'].iloc[-1].sum()
    tail = sfln2_shifted_model.chanloss_qadj.loc[actual.index > last_midnight]
    expected_tail = (tail - last_adjustment).clip(lower=0).rename('sqin')
    pd.testing.assert_series_equal(actual.loc[actual.index > last_midnight], expected_tail)

def test_peravg(nrkw1_model):

    peravg_compare = nrkw1_model.sacsnow_sf().sum(axis=1).rolling(window=2).mean().shift(-1).loc['2000'].to_frame()
    peravg_return =  nrkw1_model.sacsnow_sf(return_inst=False).sum(axis=1).loc['2000'].to_frame()

    pd.testing.assert_frame_equal(peravg_compare, peravg_return , check_dtype=True, atol=1e-5)

def test_shift(sfln2_shifted_model,sfln2_model):

    shift_compare = sfln2_shifted_model.sacsnow_sf().sum(axis=1).to_frame()
    shift_return =  sfln2_model.sacsnow_sf().sum(axis=1).shift(1).bfill().to_frame()

    pd.testing.assert_frame_equal(shift_compare, shift_return , check_dtype=True, atol=1e-5)


@pytest.mark.parametrize('lid', ['NRKW1', 'SFLN2'])
def test_direct_flow_mode_does_not_change_simulation(lid):
    model = simulation.NwsrfsRun.load_example(lid)
    original_sim = model.sim.copy()
    instantaneous = model.sacsnow_sf()
    period_average = model.sacsnow_sf(return_inst=False)
    assert not np.allclose(instantaneous, period_average)
    model.return_sf(model.sacsnow_tci, return_inst=False)
    pd.testing.assert_frame_equal(model.sacsnow_sf(), instantaneous)
    pd.testing.assert_series_equal(model.sim, original_sim)
    model.nwsrfs_run()
    pd.testing.assert_series_equal(model.sim, original_sim)


PARENT_OUTPUTS = [
    (nwsrfs.RSnwElev, 'rsnwelev_pars', ('forcing_ptps', 'area_elev_table')),
    (nwsrfs.FA, 'fa_pars', ('forcings', 'fa_factors', 'forcings_climo', 'peadj_table')),
    (nwsrfs.SacSnow, 'sacsnow_pars', ('sacsnow_tci', 'sacsnow_states')),
    (nwsrfs.Lagk, 'lagk_pars', ('lagk_route', 'lagk_states')),
    (nwsrfs.Chanloss, 'chanloss_pars', ('chanloss_qadj', 'chanloss_adj', 'adj_table')),
]


def assert_equal(actual, expected):
    if isinstance(expected, dict):
        assert actual.keys() == expected.keys()
        for key in expected:
            assert_equal(actual[key], expected[key])
    elif isinstance(expected, pd.Series):
        pd.testing.assert_series_equal(actual, expected, check_exact=True)
    else:
        pd.testing.assert_frame_equal(actual, expected, check_exact=True)


# NwsrfsRun properties return None for inactive components and delegate active outputs.
@pytest.mark.parametrize('basin', [
    'nrkw1', 'sfln2', 'dsbt2', 'fsso3', 'wchw1', 'wgcm8', 'sakw1', 'snai1',
])
def test_public_component_outputs(request, basin):
    model = request.getfixturevalue(f'{basin}_model')
    for parent, parameters, properties in PARENT_OUTPUTS:
        for name in properties:
            actual = getattr(model, name)
            if getattr(model, parameters) is None:
                assert actual is None, name
            else:
                assert_equal(actual, getattr(parent, name).fget(model))
    if model._uh is None:
        assert model.uh is None
        assert model.return_uh(6) is None
        assert model.return_sf(None) is None
        assert model.sacsnow_sf() is None
    else:
        assert_equal(model.uh, model._uh.uh)
        assert_equal(model.return_uh(6), model._uh.return_uh(6))
    if model.chanloss_pars is None:
        assert model.chanloss_apply(None) is None
    if model.consuse_pars is None:
        assert model.consuse_qadj is None
        assert model.consuse_states is None
    else:
        assert model.consuse_qadj is not None
        assert model.consuse_states is not None


# NwsrfsRun.forcing_ptps propagates errors from an active RSnwElev component.
def test_active_parent_errors_are_not_suppressed(sakw1_model, monkeypatch):
    def broken_output(self):
        raise ValueError('active model error')

    monkeypatch.setattr(nwsrfs.RSnwElev, 'forcing_ptps', property(broken_output))
    with pytest.raises(ValueError, match='active model error'):
        sakw1_model.forcing_ptps
