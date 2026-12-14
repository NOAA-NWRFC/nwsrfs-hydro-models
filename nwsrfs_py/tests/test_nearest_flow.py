"""Shared timestamp sampling and configurable AdjustQ tolerance."""
import numpy as np
import pandas as pd
import pytest

from nwsrfs_py import _utils
from nwsrfs_py.adjustq import AdjustQ


def test_shared_sampler_boundaries_ties_and_missing():
    grid = pd.date_range('2025-01-01', periods=4, freq='6h')
    obs = pd.Series([0., 99, np.nan, 10, 20], name='flow', index=pd.to_datetime([
        '2024-12-31 23:45', '2025-01-01 00:15', '2025-01-01 05:59',
        '2025-01-01 06:05', '2025-01-01 12:16']))
    before = obs.copy()
    actual = _utils._nearest_flow(grid, obs)
    np.testing.assert_allclose(actual, [0, np.nan, np.nan, np.nan], equal_nan=True)
    assert _utils._nearest_flow(grid, obs, '20min').iloc[2] == 20
    assert _utils._nearest_flow(grid, obs, '0min').isna().all()
    pd.testing.assert_series_equal(obs, before)
    pd.testing.assert_index_equal(actual.index, grid)
    assert actual.name == 'flow'


@pytest.mark.parametrize('tolerance', ['-1min', pd.NaT, None])
def test_invalid_tolerance(tolerance):
    grid = pd.date_range('2025-01-01', periods=2, freq='6h')
    obs = pd.Series([1., 2], index=grid)
    with pytest.raises(ValueError):
        _utils._nearest_flow(grid, obs, tolerance)
    with pytest.raises(ValueError):
        AdjustQ(inst_flow=obs.to_frame(), dt_hours=6, tolerance=tolerance)
