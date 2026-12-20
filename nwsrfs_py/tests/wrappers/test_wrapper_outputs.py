"""Check wrapper results against simple physical cases and diagnostic contracts."""
import copy
from dataclasses import fields, replace

import numpy as np
import pandas as pd
import pytest

from nwsrfs_py import nwsrfs


MM_KM2_PER_DAY_TO_CFS = 1000. / 86400. / 0.028316846592
# The legacy model uses rounded unit conversions and single-precision states.
CONSUSE_RTOL = 1e-5


# Start CONSUSE with a demand-free spin-up year followed by one irrigation pulse,
# making the subsequent storage and return flow analytically predictable.
@pytest.fixture
def consuse_pars():
    dates = pd.date_range('2001-01-01', periods=380, freq='D')
    pet = np.zeros(len(dates))
    pet[365] = 2.
    return nwsrfs.ConsusePars(
        year=dates.year.to_numpy(), month=dates.month.to_numpy(), day=dates.day.to_numpy(),
        area=10., irr_eff=0.5, min_flow=5., rf_accum_rate=0.25,
        rf_decay_rate=0.2, pet_adj=1., peadj_m=np.ones(12),
        pet=pet, qin=np.full(len(dates), 1000.),
    )


# Build a six-hour channel-loss run spanning a year boundary and leap-year February.
@pytest.fixture
def chanloss_pars():
    dates = pd.date_range('1999-12-01', '2000-03-31 18:00', freq='6h')
    return nwsrfs.ChanlossPars(
        year=dates.year.to_numpy(), month=dates.month.to_numpy(),
        day=dates.day.to_numpy(), hour=dates.hour.to_numpy(),
        periods=np.array([[1, 12]]), factors=np.array([30.]),
        cl_type=2, min_flow=20., qin=np.full(len(dates), 100.),
    )


# Check diversion, crop demand, other losses, and geometric return-flow decay from a
# single PET pulse, including the units and beginning-of-day storage convention.
def test_consuse_pulse_water_balance_and_states(consuse_pars):
    before = copy.deepcopy(consuse_pars)
    model = nwsrfs.Consuse(consuse_pars)
    states = model.consuse_states
    conversion = 10. * MM_KM2_PER_DAY_TO_CFS
    expected_diversion = np.zeros(380)
    expected_diversion[365] = 4. * conversion
    expected_storage = np.zeros(380)
    expected_storage[366:] = 0.8 ** np.arange(14)
    expected_return = expected_storage * 0.2 * conversion
    np.testing.assert_allclose(states.qdiv, expected_diversion, rtol=CONSUSE_RTOL, atol=1e-6)
    np.testing.assert_allclose(states.rfstor, expected_storage, rtol=5e-6, atol=1e-6)
    np.testing.assert_allclose(states.qrf_out, expected_return, rtol=CONSUSE_RTOL, atol=1e-6)
    np.testing.assert_allclose(states.qrf_in, expected_diversion * 0.25, rtol=CONSUSE_RTOL, atol=1e-6)
    np.testing.assert_allclose(states.qcd, expected_diversion * 0.5, rtol=CONSUSE_RTOL, atol=1e-6)
    np.testing.assert_allclose(states.qol, states.qdiv - states.qcd - states.qrf_in, atol=1e-6)
    np.testing.assert_allclose(states.ce, before.pet, atol=1e-6)
    np.testing.assert_allclose(model.consuse_qadj,
                               before.qin - expected_diversion + expected_return, rtol=5e-6)
    pd.testing.assert_series_equal(states.qadj, model.consuse_qadj)
    assert states.index.equals(pd.date_range('2001-01-01', periods=380, name='date'))
    for field in fields(before):
        np.testing.assert_array_equal(getattr(consuse_pars, field.name), getattr(before, field.name))


# Check that diversion stops below the minimum flow and is limited to the available
# surplus above it, without artificially raising an already-low natural flow.
@pytest.mark.parametrize('inflow, diversion, adjusted', [(2., 0., 2.), (6., 1., 5.)])
def test_consuse_limits_diversion_to_available_flow(consuse_pars, inflow, diversion, adjusted):
    consuse_pars.qin[:] = inflow
    states = nwsrfs.Consuse(consuse_pars).consuse_states
    assert states.qdiv.iloc[365] == pytest.approx(diversion, rel=5e-6, abs=1e-6)
    assert states.qadj.iloc[365] == pytest.approx(adjusted, rel=5e-6)


# Check monthly CONSUSE diagnostic labels and values, including isolation of returned
# tables from the parameter arrays supplied by the caller.
def test_consuse_peadj_table_is_labeled_and_independent(consuse_pars):
    consuse_pars.peadj_m = np.arange(1., 13.)
    model = nwsrfs.Consuse(consuse_pars)
    table = model.peadj_table
    expected = pd.DataFrame({'pe_adj': np.arange(1., 13.)},
                            index=pd.Index(range(1, 13), name='month'))
    pd.testing.assert_frame_equal(table, expected)
    table.iloc[0, 0] = -99.
    pd.testing.assert_frame_equal(model.peadj_table, expected)


# Check multiplicative and subtractive channel losses against direct arithmetic,
# including the configured flow floor and preservation of caller input arrays.
@pytest.mark.parametrize('mode, factor', [(1, 0.5), (2, 30.)])
@pytest.mark.parametrize('adjustment_first', [False, True])
def test_chanloss_constant_factor_and_flow_floor(chanloss_pars, mode, factor, adjustment_first):
    chanloss_pars.cl_type = mode
    chanloss_pars.factors[:] = factor
    chanloss_pars.qin[:3] = [0., 10., 50.]
    original = chanloss_pars.qin.copy()
    model = nwsrfs.Chanloss(chanloss_pars)
    if adjustment_first:
        model.chanloss_adj
    expected = original * factor if mode == 1 else original - factor
    np.testing.assert_allclose(model.chanloss_qadj, np.maximum(expected, 20.))
    expected_loss = original - np.maximum(expected, 20.)
    pd.testing.assert_series_equal(
        model.chanloss_adj,
        pd.Series(expected_loss, index=model.chanloss_qadj.index, name='cl_adj'),
    )
    np.testing.assert_array_equal(chanloss_pars.qin, original)
    assert model.chanloss_qadj.index.name == 'datetime'


# Check overlapping and year-spanning CHANLOSS periods in the monthly table, and
# interpolation between January 16 and February 16 against a linear reference.
def test_chanloss_seasonal_table_and_interpolation(chanloss_pars):
    chanloss_pars.periods = np.array([[11, 2], [2, 4]])
    chanloss_pars.factors = np.array([10., 30.])
    model = nwsrfs.Chanloss(chanloss_pars)
    monthly = np.array([10., 20., 30., 30., 0., 0., 0., 0., 0., 0., 10., 10.])
    expected_table = pd.DataFrame({'Chanloss_Adj': monthly},
                                  index=pd.Index(range(1, 13), name='month'))
    pd.testing.assert_frame_equal(model.adj_table, expected_table)
    output = model.chanloss_qadj
    # The routine uses calendar days for all subdaily samples on the same date.
    for date, loss in [('2000-01-16', 10.), ('2000-01-31', 10. + 15. / 31. * 10.),
                       ('2000-02-16', 20.), ('2000-02-29', 20. + 13. / 29. * 10.)]:
        np.testing.assert_allclose(output.loc[date], 100. - loss)
    table = model.adj_table
    table.iloc[0, 0] = -99.
    pd.testing.assert_frame_equal(model.adj_table, expected_table)


# Check that SAC-Snow and LAG-K return identical primary flows whether states or flows
# are requested first, and that evaluating both outputs leaves inputs unchanged.
@pytest.mark.parametrize('kind', ['sacsnow', 'lagk'])
def test_wrapper_state_and_flow_access_order(nrkw1_model, kind):
    pars = copy.deepcopy(getattr(nrkw1_model, f'{kind}_pars'))
    before = copy.deepcopy(pars)
    wrapper, flow_name, state_name, key = {
        'sacsnow': (nwsrfs.SacSnow, 'sacsnow_tci', 'sacsnow_states', 'tci'),
        'lagk': (nwsrfs.Lagk, 'lagk_route', 'lagk_states', 'routed'),
    }[kind]
    flows_first = wrapper(pars)
    flow = getattr(flows_first, flow_name).copy()
    states = getattr(flows_first, state_name)
    states_first = wrapper(copy.deepcopy(before))
    reverse_states = getattr(states_first, state_name)
    pd.testing.assert_frame_equal(flow, getattr(states_first, flow_name))
    np.testing.assert_allclose(flow, states[key])
    for name in states:
        pd.testing.assert_frame_equal(states[name], reverse_states[name])
        assert states[name].index.equals(flow.index)
        assert states[name].shape == flow.shape
    for field in fields(before):
        np.testing.assert_array_equal(getattr(pars, field.name), getattr(before, field.name))


# Check the two-zone RSnwElev elevation diagnostic's quantile index, zone ordering,
# values, and independence from the model's parameter arrays.
def test_rsnwelev_area_elevation_table(sakw1_model):
    pars = copy.deepcopy(sakw1_model.rsnwelev_pars)
    pars.zone_names = None
    model = nwsrfs.RSnwElev(pars)
    expected = pd.DataFrame(pars.aetbl_values.copy(),
                            index=pd.Index(pars.aetbl_index.copy(), name='quantiles'),
                            columns=['elev_0', 'elev_1'])
    table = model.area_elev_table
    pd.testing.assert_frame_equal(table, expected)
    table.iloc[0, 0] = -99.
    pd.testing.assert_frame_equal(model.area_elev_table, expected)


# SacSnow.adc_table matches analytic inverses and preserves zone labels and parameters.
@pytest.mark.parametrize('names', [None, ['upper', 'lower']])
def test_adc_table(nrkw1_model, names):
    snow_pars = nrkw1_model.sacsnow_pars.snow_pars.copy()
    # Linear and quadratic curves have independent analytic inverses.
    snow_pars[10:13] = [[0.3, 0.25], [1, 2], [1, 2]]
    pars = replace(nrkw1_model.sacsnow_pars, snow_pars=snow_pars,
                   zone_names=names)
    table = nwsrfs.SacSnow(pars).adc_table

    pd.testing.assert_index_equal(
        table.index, pd.Index(np.arange(11) / 10, name='SWE Index (swe/ai)'))
    pd.testing.assert_index_equal(
        table.columns,
        pd.MultiIndex.from_product([
            ['Areal Exent of Snow Cover (AESC)'],
            names if names is not None else ['aesc_1', 'aesc_2'],
        ]),
    )
    np.testing.assert_allclose(table.iloc[1:, 0], table.index[1:], atol=0.0002)
    np.testing.assert_allclose(
        table.iloc[1:, 1], np.sqrt(table.index[1:]), atol=0.0002)
    np.testing.assert_array_equal(table.iloc[0], [0.05, 0.05])
    np.testing.assert_array_equal(table.iloc[-1], [1.0, 1.0])
    assert np.all(np.diff(table.to_numpy(), axis=0) > 0)
    np.testing.assert_array_equal(pars.snow_pars, snow_pars)
