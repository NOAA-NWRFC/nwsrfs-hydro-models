import numpy as np
import pytest

from nwsrfs_py import nwsrfs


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


# Check that same-step resampling preserves the hydrograph and finer-step resampling
# preserves its integrated volume with finite ordinates.
def test_ordinate_resampling_preserves_response_volume():
    scale = one_inch_cfs() / 10
    model = nwsrfs.OrdinatesUh(ordinate_pars([[2.0 * scale], [5.0 * scale], [3.0 * scale]]))
    original = model.uh['uh_0'].to_numpy()
    same_step = model.return_uh(6)['uh_0'].to_numpy()
    half_step = model.return_uh(3)['uh_0'].to_numpy()

    np.testing.assert_allclose(same_step, original)
    np.testing.assert_allclose(half_step.sum() * 3, original.sum() * 6)
    assert np.all(np.isfinite(half_step))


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
