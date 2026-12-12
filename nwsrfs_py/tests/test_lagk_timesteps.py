"""LAG/K interval, routing-reference, and allocation regressions.

Run with a Fortran -fcheck=all build to also detect scratch-array overruns.
"""
import numpy as np
import pytest
from nwsrfs_py.wrapper import nwsrfs_src as nwsrfs_source

STEPS = (1, 2, 3, 4, 6, 8, 12, 24)

# Run the Fortran LAG/K routine with configurable lag, storage coefficient, and state
# output for routing tests.
def route(dt, q, lag=0., k=0., variable=False, states=True):
    q = np.asfortranarray(np.asarray(q, dtype=float).reshape(len(q), -1))
    # Expand a scalar or per-reach parameter into the floating-point array expected by
    # Fortran.
    def a(x): return np.broadcast_to(x, (q.shape[1],)).copy().astype(float)
    return nwsrfs_source.lagk(dt, dt,
        a(0), a(0), a(0), a(0),
        a(0), a(1 if variable else 0), a(0), a(0),
        a(lag), a(48 if variable else k), a(2_000_000),
        a(lag), a(.01 if variable else k), a(0),
        a(0), a(0), a(0), a(0), q, int(states))

# Check that routing with zero storage coefficient shifts inflow by the requested lag
# and returns the expected lag state at every supported timestep.
@pytest.mark.parametrize('dt', STEPS)
@pytest.mark.parametrize('lag', [0., 72., 240.])
def test_pure_lag(dt, lag):
    q = np.zeros(2400 // dt)
    q[400//dt:800//dt] = 1000
    out, co, inflow, storage = route(dt, q, lag=lag)
    expected = np.zeros_like(q)
    shift = int(lag/dt)
    expected[shift:] = q[:len(q)-shift] if shift else q
    np.testing.assert_allclose(out[:,0], expected, atol=.01, rtol=1e-5)
    np.testing.assert_allclose(inflow[:,0], expected, atol=.01, rtol=1e-5)
    np.testing.assert_allclose(co[:,0], lag)
    assert np.isfinite(storage).all()

# Check constant-K routing against an independently calculated recurrence at every
# supported timestep.
@pytest.mark.parametrize('dt', STEPS)
def test_constant_k_reference(dt):
    q = np.zeros(2400//dt)
    q[400//dt:800//dt] = 1000
    out = route(dt, q, k=48)[0][:,0]
    expected = np.zeros_like(q)
    previous_in = previous_out = 0.
    for i, current_in in enumerate(q):
        previous_out = ((2*48-dt)*previous_out + dt*(previous_in+current_in))/(2*48+dt)
        expected[i] = previous_out
        previous_in = current_in
    np.testing.assert_allclose(out, expected, atol=.02, rtol=2e-4)

# Check that large flows with variable K produce finite, nonnegative outputs, conserve
# volume, limit peak flow, and give identical routing with states disabled.
@pytest.mark.parametrize('dt', STEPS)
def test_large_variable_k(dt):
    q = np.zeros((2400//dt, 2))
    q[400//dt:800//dt] = [800_000, 1_500_000]
    result = route(dt, q, lag=[72,240], variable=True)
    for v in result:
        assert v.shape == q.shape
        assert np.isfinite(v).all()
        assert (v >= 0).all()
    assert np.all(result[0].max(axis=0) <= q.max(axis=0)*1.001)
    np.testing.assert_allclose(result[0].sum(axis=0), q.sum(axis=0), rtol=.005)
    no_states = route(dt, q, lag=[72,240], variable=True, states=False)
    np.testing.assert_array_equal(result[0], no_states[0])

# Check that one-, two-, and four-step zero-flow runs remain finite and return zero
# outflow even with a long lag.
@pytest.mark.parametrize('dt', STEPS)
@pytest.mark.parametrize('n', [1,2,4])
def test_short_runs(dt,n):
    out = route(dt, np.zeros(n), lag=240)
    for v in out:
        assert np.isfinite(v).all()
    np.testing.assert_array_equal(out[0], 0)

# Check that derived lag and K tables can exceed the old 500-entry capacity while
# fitting the supplied arrays and reporting the correct carryover size.
@pytest.mark.parametrize('dt', STEPS)
def test_large_parameter_table_capacity(dt):
    # Exercise both derived tables with enough subdivisions to exceed 500.
    p = np.zeros(1000, dtype=np.float32)
    c = np.zeros(5+2*int(240/dt+2), dtype=np.float32)
    flow = np.linspace(0, 2_000_000*.0283168, 11, dtype=np.float32)
    lagtbl = np.column_stack((np.full(11,240),flow)).astype(np.float32).ravel()
    ktbl = np.column_stack((np.linspace(.01,48,11),flow)).astype(np.float32).ravel()
    nwsrfs_source.pin7(p,c,dt,dt,11,11,'METR',lagtbl,ktbl,0.,0.,0.,0.)
    first = int(p[15])
    second = first + 1 + 2*int(p[first])
    used = second + 1 + 2*int(p[second])
    assert 500 < used <= len(p)
    assert int(c[0]) == len(c)

# Check that a 7.5-hour lag matches linear interpolation when the lag is not an integer
# number of timesteps.
@pytest.mark.parametrize('dt', STEPS)
def test_fractional_lag(dt):
    q = np.zeros(2400//dt)
    q[400//dt:800//dt] = 1000
    t = np.arange(1,len(q)+1)*dt
    expected = np.interp(t-7.5, np.r_[0,t], np.r_[0,q],left=0)
    out=route(dt,q,lag=7.5)[0][:,0]
    np.testing.assert_allclose(out,expected,atol=.02,rtol=1e-5)

# Check that the public LAG/K wrapper infers each supported timestep and matches the
# direct Fortran routing result.
@pytest.mark.parametrize('dt', STEPS)
def test_public_wrapper_interval(dt):
    import pandas as pd
    from nwsrfs_py import nwsrfs
    dates = pd.date_range('2000-01-01', periods=2400//dt, freq=f'{dt}h')
    q = np.zeros((len(dates),1))
    q[400//dt:800//dt] = 1000
    a = lambda x: np.array([x], dtype=float)
    pars = nwsrfs.LagkPars(
        year=dates.year.to_numpy(), month=dates.month.to_numpy(),
        day=dates.day.to_numpy(), hour=dates.hour.to_numpy(),
        tbl_lageq_a=a(0), tbl_lageq_b=a(0), tbl_lageq_c=a(0), tbl_lageq_d=a(0),
        tbl_keq_a=a(0), tbl_keq_b=a(0), tbl_keq_c=a(0), tbl_keq_d=a(0),
        tbl_lagmax=a(72), tbl_lagmin=a(72), tbl_kmax=a(48), tbl_kmin=a(48),
        tbl_qmax=a(2_000_000), tbl_qmin=a(0),
        init_co=a(0), init_qin=a(0), init_qout=a(0), init_stor=a(0), qin=q)
    assert pars.dt_hours == dt
    model = nwsrfs.Lagk(pars)
    expected = route(dt,q,lag=72,k=48)[0]
    np.testing.assert_allclose(model.lagk_route.to_numpy(),expected)
