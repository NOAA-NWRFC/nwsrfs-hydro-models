"""Check forcing and AdjustQ recipes and registered flow comparisons.

Verify plotted coordinates, display units, limit bands, source availability,
and preservation of caller-supplied axes using bundled and synthetic inputs.
"""

import copy

import matplotlib

matplotlib.use("Agg")
import matplotlib.dates as mdates
import matplotlib.pyplot as plt
import numpy as np
import pandas as pd
import pytest

from nwsrfs_py._utils import _daily_mean
from nwsrfs_py.adjustq import AdjustQ
from nwsrfs_py._plotting.curve_prepare import _forcing_climatologies


@pytest.fixture(autouse=True)
def close_figures():
    """Close Matplotlib figures after each comparison test.

    Yields
    ------
    None
        Control to the test before closing its figures.
    """
    yield
    plt.close("all")


def _assert_forcing_band(ax, expected):
    """Check both limits at each plotted month and layering below the lines.

    Parameters
    ----------
    ax : matplotlib.axes.Axes
        Axes holding the forcing lines and their limit band.
    expected : array-like
        Lower and upper bounds for each month, in plotted order and units.

    Returns
    -------
    None
    """
    band, = ax.collections
    assert band.get_label() == "FA limits"
    assert all(band.get_zorder() < line.get_zorder() for line in ax.lines)
    vertices = band.get_paths()[0].vertices
    for x, (lower, upper) in zip(mdates.date2num(ax.lines[0].get_xdata()), expected, strict=True):
        bounds = vertices[vertices[:, 0] == x, 1]
        np.testing.assert_allclose([bounds.min(), bounds.max()], [lower, upper])


def test_forcing_climatologies_and_display_units(nrkw1_model):
    """Compare plotted climatologies and explicit FA limits in English units.

    Parameters
    ----------
    nrkw1_model : NwsrfsRun
        Bundled example with local and routed discharge and explicit FA bounds.

    Returns
    -------
    None
    """
    run = nrkw1_model
    climo = run.forcings_climo.copy(deep=True)
    factors = run.fa_factors.copy(deep=True)
    axes = run.plot.forcing_adjustment(unit_system="english", linewidth=2)
    assert tuple(axes) == ("map", "mat", "pet", "ptps")
    assert axes["map"].get_shared_x_axes().joined(axes["map"], axes["pet"])
    months = [10, 11, 12, 1, 2, 3, 4, 5, 6, 7, 8, 9]
    for name, ax in axes.items():
        baseline = climo.loc[months, name]
        factor = factors.loc[months, name]
        native_limits = run.fa_pars[name].limits.copy()
        limits = native_limits[np.asarray(months) - 1]
        if name == "mat":
            expected = (baseline * 1.8 + 32, (baseline + factor) * 1.8 + 32)
            limits = limits * 1.8 + 32
            assert "degF" in ax.get_ylabel()
        elif name in ("map", "pet"):
            expected = (baseline / 25.4, baseline * factor / 25.4)
            limits = limits / 25.4
            assert "in/month" in ax.get_ylabel()
        else:
            expected = (baseline, baseline * factor)
        for line, values in zip(ax.lines, expected, strict=True):
            assert list(pd.DatetimeIndex(line.get_xdata()).month) == months
            np.testing.assert_allclose(line.get_ydata(), values)
            assert line.get_linewidth() == 2
        _assert_forcing_band(ax, limits)
        np.testing.assert_array_equal(run.fa_pars[name].limits, native_limits)
    pd.testing.assert_frame_equal(run.forcings_climo, climo)
    pd.testing.assert_frame_equal(run.fa_factors, factors)


def test_default_forcing_bounds_and_custom_line_order(dsbt2_model, fsso3_model):
    """Check default limits, band layering, and omission for disabled adjustments.

    Parameters
    ----------
    dsbt2_model : NwsrfsRun
        Bundled rain-only run with climatology-based FA bounds.
    fsso3_model : NwsrfsRun
        Bundled run with elevation-derived snow fractions and PTPS adjustment disabled.

    Returns
    -------
    None
    """
    run = dsbt2_model
    ax = run.plot.forcing_adjustment("pet", zorder=-2)["pet"]
    months = pd.DatetimeIndex(ax.lines[0].get_xdata()).month
    baseline = run.forcings_climo.loc[months, "pet"].to_numpy()
    _assert_forcing_band(ax, baseline[:, None] * (0.9, 1.1))
    assert ax.collections[0].get_zorder() == -3

    inactive = fsso3_model.plot.forcing_adjustment("ptps")["ptps"]
    assert len(inactive.lines) == 2
    assert not inactive.collections


def test_default_temperature_bounds_are_ordered_below_freezing(dsbt2_model):
    """Check the ordering of climatology-based bounds for negative MAT.

    Parameters
    ----------
    dsbt2_model : NwsrfsRun
        Bundled rain-only run with climatology-based FA bounds.

    Returns
    -------
    None
    """
    climo, factors = dsbt2_model.plot._resolve(("forcings_climo", "fa_factors"))
    baseline = climo[1].assign(mat=-10.0)
    prepared, _ = _forcing_climatologies(
        (climo[0], baseline), factors, ("mat",), None, {"mat": np.full((12, 2), -999.0)}
    )["mat"]
    np.testing.assert_allclose(prepared["lower"], -11.0)
    np.testing.assert_allclose(prepared["upper"], -9.0)


def test_forcing_axes_and_inactive_selection(dsbt2_model, snai1_model):
    """Check supplied panel identity and reject unavailable forcing selections.

    Parameters
    ----------
    dsbt2_model : NwsrfsRun
        Bundled rain-only run with climatology-based FA bounds.
    snai1_model : NwsrfsRun
        Bundled routing-only run without local forcing diagnostics.

    Returns
    -------
    None
    """
    run = dsbt2_model
    assert tuple(run.plot.forcing_adjustment()) == ("map", "mat", "pet")
    fig, panels = plt.subplot_mosaic([["mat", "map", "other"]], sharex=True)
    original = panels["mat"].plot([], [], label="existing")[0]
    panels["mat"].set_ylabel("Caller temperature")
    figures = plt.get_fignums()
    for kwargs, message in (
        ({"axes": {"mat": panels["mat"]}}, "missing.*map"),
        ({"ax": panels["mat"], "axes": panels}, "mutually exclusive"),
    ):
        with pytest.raises(ValueError, match=message):
            run.plot.forcing_adjustment(("mat", "map"), **kwargs)
    assert len(panels["mat"].lines) == 1
    result = run.plot.forcing_adjustment(("mat", "map"), axes=panels)
    assert tuple(result) == ("mat", "map")
    assert result["mat"] is panels["mat"] and result["map"] is panels["map"]
    assert result["mat"].lines[0] is original
    assert result["mat"].get_ylabel() == "Caller temperature"
    assert not panels["other"].lines
    assert plt.get_fignums() == figures
    assert run.plot.forcing_adjustment("mat", ax=panels["mat"])["mat"] is panels["mat"]
    with pytest.raises(ValueError, match="ptps.*unavailable"):
        run.plot.forcing_adjustment("ptps")
    with pytest.raises(ValueError, match="local-flow"):
        snai1_model.plot.forcing_adjustment()


def _assert_flow(line, values, factor=1):
    """Check plotted timestamps and discharge against an expected series.

    Parameters
    ----------
    line : matplotlib.lines.Line2D
        Artist whose native timestamps and values are checked.
    values : pandas.Series
        Expected discharge indexed by native timestamps.
    factor : float, default 1
        Display conversion multiplier for the expected discharge.

    Returns
    -------
    None
    """
    pd.testing.assert_index_equal(pd.DatetimeIndex(line.get_xdata()).as_unit("ns"),
                                  values.index.as_unit("ns"), check_names=False)
    np.testing.assert_allclose(line.get_ydata(), values * factor, equal_nan=True)


def test_local_and_routed_flow_preserve_model_times(nrkw1_model):
    """Compare time-series overlays against shifted local and routed discharge.

    Parameters
    ----------
    nrkw1_model : NwsrfsRun
        Bundled example with local and routed discharge and explicit FA bounds.

    Returns
    -------
    None
    """
    run = copy.copy(nrkw1_model)
    run.shift_sf = True
    dates = slice(run.dates[20], run.dates[52])
    local = run.sacsnow_sf()
    routed = run.lagk_route
    ax = run.plot.timeseries(("local_flow", "lagk_route", "unadjusted_flow"),
                             time_slice=dates, unit_system="metric")
    factor = .028316846592
    _assert_flow(ax.lines[0], local.sum(axis=1).loc[dates], factor)
    for line, reach in zip(ax.lines[1:-1], routed, strict=True):
        _assert_flow(line, routed[reach].loc[dates], factor)
        assert reach in line.get_label()
    _assert_flow(ax.lines[-1], run._sacsnow_lagk_sim.loc[dates], factor)
    assert ax.get_ylabel() == ""
    subdaily_mean = run.plot.timeseries("sacsnow_sf.mean", time_slice=dates)
    for line, (_, expected) in zip(subdaily_mean.lines, run.sacsnow_sf(False).items(), strict=True):
        _assert_flow(line, expected.loc[dates])


def test_adjustment_flows_keep_native_daily_and_timestep_meanings(sfln2_model):
    """Check native adjustment timestamps and shared daily aggregation.

    Parameters
    ----------
    sfln2_model : NwsrfsRun
        Bundled run with channel loss and daily consumptive use.

    Returns
    -------
    None
    """
    run = sfln2_model
    diversion = run.consuse_states["qdiv"].iloc[:, 0]
    returns = run.consuse_states["qrf_out"].iloc[:, 0]
    dates = slice(diversion.index[10], diversion.index[14])
    fig, ax = plt.subplots()
    ax.set_ylabel("Caller discharge")
    existing, = ax.plot([], [], label="Existing")
    figures = plt.get_fignums()
    sources = ("chanloss_adj", "consuse_states.qdiv", "consuse_states.qrf_out", "sim")
    assert run.plot.timeseries(sources, time_slice=dates, ax=ax) is ax
    assert ax.lines[0] is existing and ax.get_ylabel() == "Caller discharge"
    assert plt.get_fignums() == figures
    _assert_flow(ax.lines[-4], run.chanloss_adj.loc[dates])
    _assert_flow(ax.lines[-3], diversion.loc[dates])
    _assert_flow(ax.lines[-2], returns.loc[dates])
    _assert_flow(ax.lines[-1], run.sim.loc[dates])
    daily = run.plot.timeseries(("sim", "consuse_states.qdiv"), resample="day",
                                time_slice=dates)
    _assert_flow(daily.lines[0], _daily_mean(run.sim).loc[dates])
    _assert_flow(daily.lines[1], diversion.loc[dates])

    day = diversion.index[10]
    subdaily = slice(day + pd.Timedelta(hours=6), day + pd.Timedelta(hours=12))
    with pytest.raises(ValueError, match="contains no records"):
        run.plot.timeseries("consuse_states.qdiv", time_slice=subdaily)


def test_timeseries_rejects_configured_or_inactive_components_before_drawing(
        dsbt2_model, sfln2_model):
    """Reject inactive sources and monthly lookup tables before drawing.

    Parameters
    ----------
    dsbt2_model : NwsrfsRun
        Bundled rain-only run with climatology-based FA bounds.
    sfln2_model : NwsrfsRun
        Bundled run with channel loss and daily consumptive use.

    Returns
    -------
    None
    """
    fig, ax = plt.subplots()
    with pytest.raises(ValueError, match="chanloss_adj.*unavailable"):
        dsbt2_model.plot.timeseries(("sim", "chanloss_adj"), ax=ax)
    with pytest.raises(ValueError, match="not a time-series source"):
        sfln2_model.plot.timeseries("adj_table", ax=ax)
    assert not ax.lines


def test_adjustq_hydrograph_preserves_irregular_samples_and_raw_inputs():
    """Check native sampling, units, and style on the AdjustQ hydrograph.

    Returns
    -------
    None
    """
    grid = pd.date_range("2000-10-01", periods=13, freq="6h")
    daily = pd.Series([20., 22., 24.], index=grid[::4][:3])
    observations = pd.Series([18., 28., 24.], index=grid[[0, 4, 8]] + pd.to_timedelta(
        [5, 10, -5], unit="min"))
    simulation = pd.Series(np.linspace(18., 26., len(grid)), index=grid)
    obj = AdjustQ(daily, observations, simulation, max_iterations=0)
    output = obj.adjustq.copy()
    native_inputs = (obj.obs_daily.copy(), obj.obs_inst.copy(), obj.sim.copy())
    fig, ax = plt.subplots()
    original, = ax.plot([], [])
    figures = plt.get_fignums()
    assert obj.plot.hydrograph(ax=ax, unit_system="metric") is ax
    assert plt.get_fignums() == figures and ax.lines[0] is original
    factor = .028316846592
    daily_end = pd.Series([daily.iloc[-1]], index=[daily.index[-1] + pd.Timedelta(days=1)])
    daily_steps = pd.concat([daily, daily_end])
    for line, expected in zip(ax.lines[1:], (daily_steps, observations, simulation, output), strict=True):
        _assert_flow(line, expected, factor)
    assert ax.lines[1].get_linestyle() == "--"
    assert ax.lines[1].get_drawstyle() == "steps-post"
    assert ax.lines[2].get_marker() == "." and ax.lines[2].get_linestyle() == "None"
    assert ax.lines[3].get_linestyle() == "-."
    assert "simulation-assisted" in ax.lines[-1].get_label()
    for actual, expected in zip((obj.obs_daily, obj.obs_inst, obj.sim), native_inputs, strict=True):
        pd.testing.assert_series_equal(actual, expected)
    pd.testing.assert_series_equal(obj.adjustq, output)


def test_adjustq_daily_steps_preserve_gaps_and_cover_a_single_selected_day():
    """Check that daily steps span full days and preserve gaps.

    Returns
    -------
    None
    """
    dates = pd.to_datetime(["2000-10-01", "2000-10-03"])
    daily = pd.Series([20., 24.], index=dates)
    obj = AdjustQ(daily_flow=daily, dt_hours=6)
    ax = obj.plot.hydrograph("obs_daily")
    expected = pd.Series([20., np.nan, 24., 24.], index=pd.date_range("2000-10-01", periods=4))
    _assert_flow(ax.lines[0], expected)

    selected = obj.plot.hydrograph("obs_daily", time_slice=slice("2000-10-03", "2000-10-03"))
    _assert_flow(selected.lines[0], expected.iloc[-2:])


def test_adjustq_omits_missing_defaults_and_requires_explicit_inputs():
    """Omit missing optional inputs and reject explicit requests for them.

    Returns
    -------
    None
    """
    daily = pd.Series([20., 22., 24.], index=pd.date_range("2000-10-01", periods=3))
    obj = AdjustQ(daily_flow=daily, dt_hours=6)
    ax = obj.plot.hydrograph(water_year=2001, color="purple")
    assert len(ax.lines) == 2
    assert all(line.get_color() == "purple" for line in ax.lines)
    assert "simulation-assisted" not in ax.lines[1].get_label()
    with pytest.raises(ValueError, match="sim.*unavailable"):
        obj.plot.hydrograph(("adjustq", "sim"), ax=ax)
    assert len(ax.lines) == 2

    grid = pd.date_range("2000-10-01", periods=13, freq="6h")
    obs = pd.Series([20., 20.], index=grid[:2])
    obj = AdjustQ(inst_flow=obs, nwsrfs_sim=pd.Series(20., index=grid))
    later = slice("2000-10-02", "2000-10-03")
    assert len(obj.plot.hydrograph(time_slice=later).lines) == 2
    with pytest.raises(ValueError, match="contains no records"):
        obj.plot.hydrograph("obs_inst", time_slice=later)
