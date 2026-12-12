import numpy as np
import pandas as pd
import pytest
from scipy.stats import gamma

from nwsrfs_py import nwsrfs
from nwsrfs_py.wrapper import nwsrfs_src


# Construct supplied-ordinate parameter objects with NumPy arrays for validation and
# resampling tests.
def ordinate_pars(ordinates, area=(1.0,), dt_hours=6):
    return nwsrfs.OrdinatesUhPars(
        dt_hours=dt_hours,
        area=np.asarray(area, dtype=float),
        ordinates=np.asarray(ordinates, dtype=float),
    )


# Calculate an independent reference discharge representing one inch of runoff over the
# specified area and timestep.
def one_inch_cfs(area_km2=1.0, dt_hours=6):
    """Mean cfs in one interval for 1 inch of runoff over the given area."""
    volume_m3 = area_km2 * 1_000_000 * 0.0254
    return volume_m3 / 0.028316846592 / (dt_hours * 3600)


# Check that both hydrograph parameter classes accept every supported integer-hour
# divisor of 24.
@pytest.mark.parametrize('dt_hours', [1, 2, 3, 4, 6, 8, 12, 24])
def test_parameter_classes_accept_divisors_of_24(dt_hours):
    assert ordinate_pars([[1.0]], dt_hours=dt_hours).dt_hours == dt_hours
    gamma = nwsrfs.GammaUhPars(
        dt_hours=dt_hours,
        area=np.array([1.0]),
        shape=np.array([2.0]),
        scale=np.array([1.0]),
    )
    assert gamma.dt_hours == dt_hours


# Check that ordinate validation rejects missing ordinates, missing zones, all-missing
# values, and all-zero hydrographs.
@pytest.mark.parametrize(
    ('ordinates', 'area', 'message'),
    [
        (np.empty((0, 1)), (1.0,), 'At least one ordinate'),
        (np.empty((1, 0)), (), 'At least one zone'),
        (np.array([[np.nan], [np.nan]]), (1.0,), 'at least a single value'),
        (np.zeros((3, 1)), (1.0,), 'positive value'),
    ],
)
def test_ordinate_pars_rejects_empty_hydrographs(ordinates, area, message):
    with pytest.raises(ValueError, match=message):
        ordinate_pars(ordinates, area).validate()


# Check that both hydrograph parameter classes reject fractional, nonpositive, boolean,
# nonfinite, non-divisor, and oversized timesteps.
@pytest.mark.parametrize('dt_hours', [0.5, 6.5, 0, -1, True, np.nan, 5, 25])
def test_parameter_classes_require_divisors_of_24(dt_hours):
    with pytest.raises(ValueError, match='divides 24'):
        ordinate_pars([[1.0]], dt_hours=dt_hours)
    with pytest.raises(ValueError, match='divides 24'):
        nwsrfs.GammaUhPars(
            dt_hours=dt_hours,
            area=np.array([1.0]),
            shape=np.array([2.0]),
            scale=np.array([1.0]),
        )


# Check that same-step resampling preserves the hydrograph and finer/coarser resampling
# preserves its integrated volume with finite ordinates.
@pytest.mark.parametrize('tstep', [3, 12])
def test_ordinate_resampling_preserves_response_volume(tstep):
    scale = one_inch_cfs() / 10
    model = nwsrfs.OrdinatesUh(ordinate_pars([[2.0 * scale], [5.0 * scale], [3.0 * scale]]))
    original = model.uh['uh_0'].to_numpy()
    same_step = model.return_uh(6)['uh_0'].to_numpy()
    resampled = model.return_uh(tstep)['uh_0'].to_numpy()

    np.testing.assert_allclose(same_step, original)
    np.testing.assert_allclose(resampled.sum() * tstep, original.sum() * 6)
    assert np.all(np.isfinite(resampled))


# Check that gamma and supplied-ordinate resampling reject fractional, non-divisor, and
# oversized output timesteps.
@pytest.mark.parametrize('tstep', [3.5, 5, 25])
def test_uh_resampling_rejects_non_divisors_of_24(tstep):
    model = nwsrfs.OrdinatesUh(ordinate_pars([[one_inch_cfs()]]))
    with pytest.raises(ValueError, match='divides 24'):
        model.return_uh(tstep)

    gamma = nwsrfs.GammaUh(nwsrfs.GammaUhPars(
        dt_hours=6,
        area=np.array([1.0]),
        shape=np.array([2.0]),
        scale=np.array([1.0]),
    ))
    with pytest.raises(ValueError, match='divides 24'):
        gamma.return_uh(tstep)


# Check that unequal hydrograph lengths can use trailing NaN padding while interior
# missing ordinates are rejected.
def test_ordinate_pars_allow_only_trailing_nan_padding():
    valid = ordinate_pars(
        [[2.0 * one_inch_cfs() / 7, one_inch_cfs()],
         [5.0 * one_inch_cfs() / 7, np.nan],
         [np.nan, np.nan]],
        area=(1.0, 1.0),
    )
    valid.validate()
    hydrographs = nwsrfs.OrdinatesUh(valid).return_uh(6)
    np.testing.assert_allclose(hydrographs['uh_0'].dropna(),
                               [2.0 * one_inch_cfs() / 7, 5.0 * one_inch_cfs() / 7])
    np.testing.assert_allclose(hydrographs['uh_1'].dropna(), [one_inch_cfs()])

    invalid = ordinate_pars([[2.0], [np.nan], [3.0]])
    with pytest.raises(ValueError, match='finite values'):
        invalid.validate()


# Check that hydrographs representing 0.89 or 1.11 inches of runoff fail the one-inch
# volume tolerance.
@pytest.mark.parametrize('depth_inches', [0.89, 1.11])
def test_ordinate_pars_rejects_wrong_runoff_volume(depth_inches):
    pars = ordinate_pars([[one_inch_cfs() * depth_inches]])
    with pytest.raises(ValueError, match='1 inch of runoff within 0.1 inch'):
        pars.validate()


# Check that hydrographs representing 0.91 or 1.09 inches of runoff pass the one-inch
# volume tolerance.
@pytest.mark.parametrize('depth_inches', [0.91, 1.09])
def test_ordinate_pars_accepts_runoff_volume_within_tolerance(depth_inches):
    ordinate_pars([[one_inch_cfs() * depth_inches]]).validate()


# Check that volume validation uses each zone's own area and identifies the zone whose
# runoff depth is incorrect.
def test_ordinate_pars_checks_each_zone_against_its_area():
    pars = ordinate_pars([[one_inch_cfs(), one_inch_cfs()]], area=(1.0, 2.0))
    with pytest.raises(ValueError, match=r'ordinates\[:,1\].*got 0.500 inches'):
        pars.validate()


# Check that gamma hydrographs require exactly one way to specify their timescale.
@pytest.mark.parametrize('scale, toc', [(None, None), (np.array([6.]), np.array([12.]))])
def test_gamma_requires_exactly_one_timescale(scale, toc):
    pars = nwsrfs.GammaUhPars(dt_hours=6, area=np.ones(1), shape=np.ones(1),
                             scale=scale, toc=toc)
    with pytest.raises(ValueError, match='exactly one of scale or toc'):
        nwsrfs.GammaUh(pars)


# Check gamma parameter positivity, one-dimensional shapes, and consistent zone counts
# for both supported timescale inputs.
@pytest.mark.parametrize('field, value, message', [
    ('area', np.array([0.]), 'area.*greater than zero'),
    ('shape', np.array([-1.]), 'shape.*greater than zero'),
    ('scale', np.array([0.]), 'scale.*greater than zero'),
    ('toc', np.array([0.]), 'toc.*greater than zero'),
    ('shape', np.array([2., 3.]), 'equal lengths'),
    ('area', np.array([[1.]]), '1D arrays'),
])
def test_gamma_rejects_invalid_zone_parameters(field, value, message):
    arguments = dict(dt_hours=6, area=np.ones(1), shape=np.array([2.]), scale=np.array([6.]))
    if field == 'toc':
        arguments['scale'] = None
    arguments[field] = value
    with pytest.raises(ValueError, match=message):
        nwsrfs.GammaUh(nwsrfs.GammaUhPars(**arguments))


# Check the explicit-scale gamma path at two timesteps against the physical one-inch
# volume, with identical shapes producing flow in proportion to zone area.
@pytest.mark.parametrize('dt_hours', [3, 6])
def test_gamma_explicit_scale_preserves_volume_and_area_ratio(dt_hours):
    model = nwsrfs.GammaUh(nwsrfs.GammaUhPars(
        dt_hours=dt_hours, area=np.array([1., 2.]),
        shape=np.array([3., 3.]), scale=np.array([1., 1.]),
    ))
    uh = model.uh
    assert uh.index.name == 'hours'
    assert (np.diff(uh.index) == dt_hours).all()
    assert np.isfinite(uh.to_numpy()).all()
    np.testing.assert_allclose(uh.iloc[:, 1], uh.iloc[:, 0] * 2.)
    np.testing.assert_allclose(uh.sum(), [one_inch_cfs(1., dt_hours),
                                         one_inch_cfs(2., dt_hours)], rtol=1e-5)


# Check that small leading ordinates do not truncate a delayed rising limb and that
# its normalized volume and peak position agree with an independent gamma density.
def test_gamma_retains_delayed_rising_limb():
    model = nwsrfs.GammaUh(nwsrfs.GammaUhPars(
        dt_hours=3, area=np.ones(1), shape=np.array([3.]), scale=np.array([6.]),
    ))
    uh = model.uh.iloc[:, 0].to_numpy()
    density = gamma.pdf(np.arange(1, 1001) * 3. / 24., a=3., scale=6.)
    density[density <= np.exp(-8.)] = 0.
    last = np.flatnonzero(density)[-1] + 1
    expected = density[:last] / density.sum()
    assert np.all(uh[:2] == 0.)
    assert np.argmax(uh) == np.argmax(expected)
    np.testing.assert_allclose(uh / uh.sum(), expected, rtol=1e-12, atol=1e-15)
    np.testing.assert_allclose(uh.sum(), one_inch_cfs(dt_hours=3), rtol=1e-5)
    assert nwsrfs_src.uh_optim.uh2p_len(3., 6., 3., 1000) == last


# Check decreasing curves, a conventional peaked curve, and a curve cut off by the
# maximum array length against gamma densities and the last occupied ordinate.
@pytest.mark.parametrize('shape, scale, max_len', [
    (0.5, 1., 1000), (1., 1., 1000), (3., 1., 1000), (3., 6., 100),
])
def test_gamma_cutoff_and_length_match_density(shape, scale, max_len):
    density = gamma.pdf(np.arange(1, max_len + 1) * 3. / 24., a=shape, scale=scale)
    density[density <= np.exp(-8.)] = 0.
    expected = density / density.sum()
    actual = nwsrfs_src.uh_optim.uh2p(shape, scale, 3., max_len)
    np.testing.assert_allclose(actual, expected, rtol=1e-12, atol=1e-15)
    assert nwsrfs_src.uh_optim.uh2p_len(shape, scale, 3., max_len) == np.flatnonzero(expected)[-1] + 1


# Check that duration-based scale selection can expand its historical bracket for
# long hydrographs whose leading small ordinates previously ended the search.
def test_gamma_duration_solver_reaches_delayed_peak():
    shape, toc = 3., 900.
    scale = nwsrfs_src.uh2p_get_scale_root(shape, toc, 1.)
    assert nwsrfs_src.uh_optim.uh2p_len(shape, scale, 1., 1000) == int(toc) + 1
    density = gamma.pdf(np.arange(1, 1001) / 24., a=shape, scale=scale)
    density[density <= np.exp(-8.)] = 0.
    actual = nwsrfs_src.uh_optim.uh2p(shape, scale, 1., 1000)
    np.testing.assert_allclose(actual, density / density.sum(), rtol=1e-12, atol=1e-15)


# Check that both routing wrappers reject a wrong inflow zone count or timestep before
# passing those arrays to the compiled routing routine.
@pytest.mark.parametrize('kind', ['gamma', 'ordinate'])
@pytest.mark.parametrize('problem', ['zone_count', 'timestep'])
def test_uh_routing_rejects_incompatible_inflow(kind, problem):
    if kind == 'gamma':
        model = nwsrfs.GammaUh(nwsrfs.GammaUhPars(
            dt_hours=6, area=np.ones(1), shape=np.array([2.]), scale=np.array([6.])))
    else:
        model = nwsrfs.OrdinatesUh(ordinate_pars([[one_inch_cfs()]]))
    dates = pd.date_range('2000-01-01', periods=4, freq='3h' if problem == 'timestep' else '6h')
    inflow = pd.DataFrame(np.ones((4, 2 if problem == 'zone_count' else 1)), index=dates)
    with pytest.raises(ValueError, match='zone columns' if problem == 'zone_count' else 'timestep'):
        model.return_sf(inflow)
