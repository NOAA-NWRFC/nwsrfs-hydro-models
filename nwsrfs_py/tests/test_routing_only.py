"""Exercise routing-only runs through the public directory-based interface."""
import copy
import shutil
from pathlib import Path

import numpy as np
import pandas as pd
import pytest

from nwsrfs_py import nwsrfs, _utils
from nwsrfs_py.simulation import NwsrfsRun


# Create a short routing-only NRKW1 example containing LAG/K parameters, upstream flows,
# and daily observations.
@pytest.fixture
def routing_dir(tmp_path):
    source = Path(__file__).parents[1] / 'nwsrfs_py/data/NRKW1'
    results = tmp_path / 'results_test'
    results.mkdir()
    pars = pd.read_csv(source / 'results_por_02/pars_optimal.csv')
    pars.loc[pars.type == 'lagk'].to_csv(results / 'pars_optimal.csv', index=False)
    for file in source.glob('upflow_*.csv'):
        pd.read_csv(file).iloc[:120].to_csv(tmp_path / file.name, index=False)
    pd.read_csv(source / 'flow_daily_NRKW1.csv').iloc[:30].to_csv(
        tmp_path / 'flow_daily_NRKW1.csv', index=False)
    return tmp_path


# Check that routing-only runs support every timestep, omit local-flow setup, sum routed
# flows correctly, and preserve results after an unchanged parameter update.
@pytest.mark.parametrize('hours', [1, 2, 3, 4, 6, 8, 12, 24])
def test_routing_only_constructor_and_update(routing_dir, hours):
    for path in routing_dir.glob('upflow_*.csv'):
        frame = pd.read_csv(path)
        dates = pd.date_range('2000-01-01', periods=len(frame), freq=f'{hours}h')
        for part in ('year', 'month', 'day', 'hour'):
            frame[part] = getattr(dates, part)
        frame.to_csv(path, index=False)
    run = NwsrfsRun(str(routing_dir), 'results_test')
    assert run.dt_hours == hours
    assert run.forcings is None
    assert run.fa_factors is None
    assert run.forcings_climo is None
    assert run.peadj_table is None
    np.testing.assert_allclose(run.sim, run.lagk_route.sum(axis=1))
    assert np.isfinite(run.sim).all()
    assert len(run.lagk_states['routed']) == 120
    before = run.sim.copy()
    run.update_pars(run.pars[['p_name', 'value']])
    pd.testing.assert_series_equal(run.sim, before)


# Check at the example's six-hour timestep that a legacy placeholder forcing file does
# not change routing-only results.
def test_routing_only_ignores_legacy_forcing_file(routing_dir):
    run = NwsrfsRun(str(routing_dir), 'results_test')
    assert run.dt_hours == 6
    before = run.sim.copy()
    pd.DataFrame({'year': [2000]}).to_csv(routing_dir / 'forcing_por_TEST.csv', index=False)
    legacy = NwsrfsRun(str(routing_dir), 'results_test')
    pd.testing.assert_series_equal(legacy.sim, before)


# Check that routing-only construction rejects misaligned, duplicated, or irregular
# upstream timestamps and missing reach inputs.
@pytest.mark.parametrize('problem', ['shifted', 'duplicate', 'missing_reach', 'irregular'])
def test_routing_only_rejects_invalid_inputs(routing_dir, problem):
    path = next(routing_dir.glob('upflow_*.csv'))
    frame = pd.read_csv(path)
    if problem == 'missing_reach':
        path.rename(path.with_name('upflow_UNKNOWN.csv'))
    else:
        if problem == 'shifted':
            frame = frame.iloc[1:]
        elif problem == 'duplicate':
            frame.iloc[1] = frame.iloc[0]
        else:
            # Apply the same irregular grid to all reaches.
            for file in routing_dir.glob('upflow_*.csv'):
                pd.read_csv(file).drop(index=2).to_csv(file, index=False)
        if problem != 'irregular':
            frame.to_csv(path, index=False)
    with pytest.raises(ValueError):
        NwsrfsRun(str(routing_dir), 'results_test')


# Check that routing-only flows match the bundled simulation and that changing a routing
# parameter produces the same result as a fresh load.
def test_routing_only_matches_existing_reach_routing(routing_dir, nrkw1_model):
    run = NwsrfsRun(str(routing_dir), 'results_test')
    np.testing.assert_allclose(run.lagk_route, nrkw1_model.lagk_route.iloc[:120])
    # A changed routing parameter must rebuild the run just as a fresh load does.
    update = run.pars.loc[run.pars.name == 'lagtbl_a', ['p_name', 'value']].copy()
    update['value'] = update.value + 1
    run.update_pars(update)
    run.pars.to_csv(routing_dir / 'results_test/pars_optimal.csv', index=False)
    fresh = NwsrfsRun(str(routing_dir), 'results_test')
    pd.testing.assert_series_equal(run.sim, fresh.sim)


# Check that SNAI1 applies its seasonal channel losses to routed upstream flow, matching
# a separately assembled CHANLOSS run and the constant losses in midwinter/midsummer.
def test_snai1_applies_chanloss_after_lagk(snai1_model):
    model = snai1_model
    routed = model.lagk_route.sum(axis=1)
    np.testing.assert_allclose(model.chanloss_pars.qin, routed)
    # Assemble the reference from the parameter table, not the model's ChanlossPars.
    table = model.pars.loc[model.pars.type == 'chanloss'].pivot(
        index='zone', columns='name', values='value')
    periods = table.dropna(subset=['cl_period_start', 'cl_period_end'])
    dates = model.dates
    expected = nwsrfs.Chanloss(nwsrfs.ChanlossPars(
        year=dates.year.to_numpy(), month=dates.month.to_numpy(),
        day=dates.day.to_numpy(), hour=dates.hour.to_numpy(),
        periods=periods[['cl_period_start', 'cl_period_end']].to_numpy(),
        factors=periods.cl_factor.to_numpy(),
        cl_type=table.loc['SNAI1', 'cl_type'],
        min_flow=table.loc['SNAI1', 'cl_min_q'],
        qin=routed.to_numpy(),
    )).chanloss_qadj.rename('sqin')
    pd.testing.assert_series_equal(model.sim, expected)
    assert not np.allclose(model.sim, routed)
    # February and July are away from seasonal transition months, so their
    # adjustments reduce to simple subtraction wherever the flow floor is inactive.
    assert table.loc['SNAI1', 'cl_type'] == 2
    for month, period in ((2, 'SNAI1_CL01'), (7, 'SNAI1_CL02')):
        loss = periods.loc[period, 'cl_factor']
        selected = (dates.month == month) & (routed > loss + 1.)
        assert selected.any()
        np.testing.assert_allclose(model.sim.loc[selected], routed.loc[selected] - loss)


# Check that removing SNAI1's channel losses through update_pars leaves the upstream
# routing unchanged and returns the routed flow without local-flow contributions.
def test_snai1_zero_loss_update_returns_routed_flow(snai1_model):
    model = copy.deepcopy(snai1_model)
    update = model.pars.loc[
        (model.pars.type == 'chanloss') & (model.pars.name == 'cl_factor'),
        ['p_name', 'value'],
    ].copy()
    update['value'] = 0.
    model.update_pars(update)
    pd.testing.assert_frame_equal(model.lagk_route, snai1_model.lagk_route)
    np.testing.assert_allclose(model.sim, model.lagk_route.sum(axis=1))
    assert not np.allclose(model.sim, snai1_model.sim)


# Check that adding consumptive-use parameters to the SNAI1 input files is rejected
# during construction because routing-only runs have no local forcings for PET.
def test_snai1_rejects_consuse_without_local_forcings(tmp_path, sfln2_model):
    with _utils._get_example_dir('SNAI1') as source:
        shutil.copytree(source, tmp_path / 'basin')
    path = tmp_path / 'basin' / 'results_por_01' / 'pars_optimal.csv'
    consuse = sfln2_model.pars.loc[sfln2_model.pars.type == 'consuse'].copy()
    consuse['zone'] = 'SNAI1-CU'
    consuse['p_name'] = consuse['name'] + '_SNAI1-CU'
    pd.concat([pd.read_csv(path), consuse], ignore_index=True).to_csv(path, index=False)
    with pytest.raises(ValueError, match='Consuse requires local forcing inputs for PET'):
        NwsrfsRun(str(tmp_path / 'basin'), 'results_por_01')
