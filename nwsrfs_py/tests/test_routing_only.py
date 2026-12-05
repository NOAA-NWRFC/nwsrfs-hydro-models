"""Exercise routing-only runs through the public directory-based interface."""
from pathlib import Path

import numpy as np
import pandas as pd
import pytest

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
