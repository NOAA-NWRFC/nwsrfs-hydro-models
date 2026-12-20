"""Verify runoff aggregation, storage consistency, and zone-specific stack rendering."""

import copy

import matplotlib

matplotlib.use("Agg")
import matplotlib.dates as mdates
import matplotlib.pyplot as plt
from matplotlib.colors import to_rgba_array
import numpy as np
import pandas as pd
import pytest

from nwsrfs_py._plotting.sources import _Source
from nwsrfs_py._plotting.stack_prepare import (
    _RUNOFF_COMPONENTS,
    _runoff_contributions,
    _storage_fractions,
    _storage_layers,
)


@pytest.fixture(autouse=True)
def close_figures():
    """Close figures opened during a plotting test.

    Yields
    ------
    None
        Control to the test before cleanup.
    """
    yield
    plt.close("all")


def _runoff_sources(index, impervious, primary):
    """Construct interval-total sources with hand-calculable runoff components.

    Parameters
    ----------
    index : pandas.DatetimeIndex
        Interval-end timestamps.
    impervious, primary : array-like
        Native impervious and primary baseflow depths for one zone.

    Returns
    -------
    list of tuple
        The six (source, frame) pairs using zero for the other components.
    """
    components = {"roimp": impervious, "bfp": primary}
    return [
        (_Source(key, None, label=key, units="mm", temporal="interval_total",
                 timestamp="interval_end", reducer="sum"),
         pd.DataFrame({"zone": components.get(key, 0.0)}, index=index))
        for key in _RUNOFF_COMPONENTS
    ]


def _top_at(artist, timestamp):
    """Read the upper polygon edge at a sampled coordinate.

    Parameters
    ----------
    artist : matplotlib.collections.Collection
        One layer of the rendered stack.
    timestamp : pandas.Timestamp
        Sampled x-coordinate.

    Returns
    -------
    float
        Highest vertex at the coordinate in display units.
    """
    x = mdates.date2num(timestamp)
    return max(y for path in artist.get_paths()
               for date, y in path.vertices if date == x)


def test_runoff_cycle_normalizes_summaries_and_preserves_zero_totals():
    """Calculate the ratio of seasonal component means and preserve known zeros.

    Returns
    -------
    None
    """
    dates = pd.date_range("2000-10-01 06:00", periods=8, freq="6h").append(
        pd.date_range("2001-10-01 06:00", periods=4, freq="6h"))
    resolved = _runoff_sources(dates, [1] * 4 + [0] * 4 + [9] * 4,
                               [3] * 4 + [0] * 4 + [3] * 4)
    copies = [frame.copy() for _, frame in resolved]
    values, total, fractions, unit = _runoff_contributions(
        resolved, ["zone"], cycle="day", timestep_hours=6)["zone"]
    first, second, missing = pd.to_datetime(["2098-10-01", "2098-10-02", "2098-10-03"])
    assert unit == "mm"
    assert values.at[first, "roimp"] == 20
    assert values.at[first, "bfp"] == 12
    assert total.loc[first] == 32
    assert fractions.at[first, "roimp"] == 20 / 32
    assert fractions.loc[first].sum() == 1
    assert (values.loc[second] == 0).all() and total.loc[second] == 0
    assert fractions.loc[second].isna().all()
    assert values.loc[missing].isna().all() and pd.isna(total.loc[missing])
    raw_values, raw_total, no_fractions, _ = _runoff_contributions(
        resolved, ["zone"], normalize=False, cycle="day", timestep_hours=6)["zone"]
    pd.testing.assert_frame_equal(raw_values, values)
    pd.testing.assert_series_equal(raw_total, total)
    assert no_fractions is None
    for (_, frame), expected in zip(resolved, copies, strict=True):
        pd.testing.assert_frame_equal(frame, expected)


def test_runoff_coverage_is_joint_before_aggregation():
    """Exclude disjoint component samples even when each meets coverage alone.

    Returns
    -------
    None
    """
    dates = pd.date_range("2020-01-01 06:00", periods=4, freq="6h")
    resolved = _runoff_sources(dates, [np.nan, 99, 2, 3], [99, np.nan, 4, 5])
    end = pd.Timestamp("2020-01-01")
    for coverage in (1.0, 0.75):
        values, total, fractions, _ = _runoff_contributions(
            resolved, ["zone"], resample="day", min_coverage=coverage, timestep_hours=6)["zone"]
        assert values.loc[end].isna().all() and fractions.loc[end].isna().all()
        assert pd.isna(total.loc[end])
    values, total, fractions, _ = _runoff_contributions(
        resolved, ["zone"], resample="day", min_coverage=0.5, timestep_hours=6)["zone"]
    assert values.at[end, "roimp"] == 5 and values.at[end, "bfp"] == 9
    assert total.loc[end] == 14 and fractions.at[end, "roimp"] == 5 / 14


def test_runoff_stacks_use_zone_keys_and_plot_converted_depths(nrkw1_model):
    """Compare stack heights with native runoff for both caller-owned panels.

    Parameters
    ----------
    nrkw1_model : NwsrfsRun
        Two-zone bundled run with registered SAC runoff states.

    Returns
    -------
    None
    """
    run = nrkw1_model
    first, second = run.zone_names
    fig, (left, right, other) = plt.subplots(1, 3, sharex=True)
    axes = {first: left, second: right, "other": other}
    existing, = left.plot([], [], label="Existing")
    left.set_ylabel("Caller depth")
    right.set_title("Caller panel")
    figures = plt.get_fignums()
    period = slice(run.dates[20], run.dates[28])
    result = run.plot.runoff_contribution(
        zone=(second, first), normalize=False, unit_system="english", axes=axes, time_slice=period)
    assert list(result) == [second, first]
    assert result[second] is right and result[first] is left
    assert left.lines[0] is existing and left.get_ylabel() == "Caller depth"
    assert right.get_title() == "Caller panel" and right.get_ylabel() == "Runoff depth (in)"
    assert left.get_shared_x_axes().joined(left, right)
    assert not other.collections and plt.get_fignums() == figures

    states = run.sacsnow_states
    order = ("ssur", "sif", "sdro", "roimp", "bfs", "bfp")
    labels = ["Surface runoff", "Interflow", "Direct runoff", "Impervious runoff",
              "Supplemental baseflow", "Primary baseflow"]
    colors = to_rgba_array(
        ["orangered", "mediumblue", "yellow", "green", "deepskyblue", "darkorange"])
    for zone, ax in result.items():
        at = run.dates[24]
        expected = np.cumsum([states[key].at[at, zone] for key in order]) / 25.4
        np.testing.assert_allclose([_top_at(layer, at) for layer in ax.collections], expected)
        assert [layer.get_label() for layer in ax.collections] == labels
        np.testing.assert_allclose([layer.get_facecolor()[0] for layer in ax.collections], colors)
    assert len(left.collections) == 6
    with pytest.raises(ValueError, match="missing required panel"):
        run.plot.runoff_contribution(time_slice=period, axes={first: left})
    with pytest.raises(ValueError, match="multi-panel"):
        run.plot.runoff_contribution(time_slice=period, ax=left)
    with pytest.raises(ValueError, match="mutually exclusive"):
        run.plot.runoff_contribution(time_slice=period, ax=left, axes=axes)
    assert len(left.collections) == 6 and plt.get_fignums() == figures


def test_normalized_runoff_seasonal_stack(nrkw1_model):
    """Check the daily runoff stack and reject other seasonal cycles.

    Parameters
    ----------
    nrkw1_model : NwsrfsRun
        Bundled run supplying a complete reference period for seasonal summaries.

    Returns
    -------
    None
    """
    _, ax = plt.subplots()
    run = nrkw1_model
    for cycle in ("month", "timestep"):
        with pytest.raises(ValueError, match='cycle must be "day" or None'):
            run.plot.runoff_contribution(zone=run.zone_names[0], cycle=cycle, ax=ax)
    assert not ax.collections
    result = run.plot.runoff_contribution(zone=run.zone_names[0], cycle="day",
                                         water_year=2011, ax=ax)
    assert result is ax and ax.get_ylabel() == "Runoff contribution (%)"
    assert len(ax.collections) == 6
    assert _top_at(ax.collections[-1], pd.Timestamp("2098-10-10")) == pytest.approx(100)


@pytest.mark.parametrize(("state", "capacity"), [
    ("uztwc", "uztwm"), ("uzfwc", "uzfwm"), ("lztwc", "lztwm"),
    ("lzfsc", "lzfsm"), ("lzfpc", "lzfpm"),
])
def test_storage_uses_explicit_same_zone_capacity(nrkw1_model, state, capacity):
    """Check both storage layers against the matching zone and capacity.

    Parameters
    ----------
    nrkw1_model : NwsrfsRun
        Bundled run with SAC parameters and states for two zones.
    state, capacity : str
        Independently specified storage state and its SAC capacity parameter.

    Returns
    -------
    None
    """
    run = copy.copy(nrkw1_model)
    run.pars = run.pars.iloc[::-1]
    first, second = run.zone_names
    period = slice(run.dates[20], run.dates[28])
    result = run.plot.storage_percent_full(
        state=state, zone=(second, first), time_slice=period)
    assert list(result) == [second, first]
    assert result[first].get_shared_x_axes().joined(result[first], result[second])
    at = run.dates[24]
    depths = run.sacsnow_states[state]
    capacities = run.pars.loc[(run.pars.type == "sac") & (run.pars.name == capacity)]
    for zone, ax in result.items():
        expected = depths.at[at, zone] / capacities.set_index("zone").at[zone, "value"]
        assert _top_at(ax.collections[0], at) == pytest.approx(expected * 100, abs=1e-4)
        assert _top_at(ax.collections[1], at) == pytest.approx(100)
        assert ax.get_ylabel() == f"{state.upper()} occupancy (%)"


def test_storage_retains_raw_roundoff_and_masks_missing_values():
    """Snap small positive and negative roundoff only in the displayed layers.

    Returns
    -------
    None
    """
    source = _Source("uztwc", None, label="uztwc", units="mm", temporal="state",
                     timestamp="interval_end", reducer="mean")
    dates = pd.date_range("2020-01-01", periods=5)
    native = pd.DataFrame({"a": [-0.00003, 100.300003, np.nan, 0.00003, 100.299997]}, index=dates)
    original = native.copy()
    fractions = _storage_fractions(source, native, pd.Series({"a": 100.3}))["a"]
    raw = fractions.copy()
    assert fractions.iloc[0, 0] < 0 and fractions.iloc[1, 0] > 1
    layers = _storage_layers(fractions, zone="a", state="uztwc")
    np.testing.assert_allclose(layers["Filled"], [0, 100, np.nan, 0, 100], equal_nan=True)
    np.testing.assert_allclose(layers["Empty"], [100, 0, np.nan, 100, 0], equal_nan=True)
    pd.testing.assert_frame_equal(fractions, raw)
    pd.testing.assert_frame_equal(native, original)


@pytest.mark.parametrize("depth", [-0.001, 100.001, 110.0])
def test_storage_rejects_material_violations_before_drawing(nrkw1_model, monkeypatch, depth):
    """Fail the entire rendering request when one selected zone is out of range.

    Parameters
    ----------
    nrkw1_model : NwsrfsRun
        Bundled model used for capacity lookup and panel destinations.
    monkeypatch : pytest.MonkeyPatch
        Fixture replacing the registered storage values for the test.
    depth : float
        Materially negative or above-capacity storage to reject.

    Returns
    -------
    None
    """
    run = copy.copy(nrkw1_model)
    first, second = run.zone_names
    table = run.pars.copy()
    table.loc[(table.type == "sac") & (table.name == "uztwm"), "value"] = 100.0
    run.pars = table
    plot = run.plot
    source, data = plot._resolve("sacsnow_states.uztwc")[0]
    selected = data.iloc[:3].copy()
    selected.loc[:, first] = 10.0
    selected.loc[:, second] = depth
    monkeypatch.setattr(plot, "_resolve", lambda names: [(source, selected)])
    _, (ax1, ax2) = plt.subplots(2)
    with pytest.raises(ValueError, match=f"uztwc.*{second}.*outside"):
        plot.storage_percent_full(axes={first: ax1, second: ax2})
    assert not ax1.collections and not ax2.collections


@pytest.mark.parametrize("capacity", [None, 0.0, -1.0, np.inf])
def test_storage_rejects_missing_or_invalid_capacity(nrkw1_model, capacity):
    """Reject missing, nonpositive, and nonfinite SAC capacity parameters.

    Parameters
    ----------
    nrkw1_model : NwsrfsRun
        Bundled model with an identifiable zone capacity to perturb.
    capacity : float or None
        Invalid capacity, or None to remove the capacity row.

    Returns
    -------
    None
    """
    run = copy.copy(nrkw1_model)
    zone = run.zone_names[0]
    table = run.pars.copy()
    row = (table.type == "sac") & (table.name == "uztwm") & (table.zone == zone)
    if capacity is None:
        run.pars = table.loc[~row]
        message = f"uztwm.*{zone}"
    else:
        table.loc[row, "value"] = capacity
        run.pars = table
        message = f"capacity.*positive.*{zone}"
    figures = plt.get_fignums()
    with pytest.raises(ValueError, match=message):
        run.plot.storage_percent_full(zone=zone)
    assert plt.get_fignums() == figures


def test_storage_seasonal_reuses_single_supplied_axes(nrkw1_model):
    """Check daily percentage display and rejection of other cycles.

    Parameters
    ----------
    nrkw1_model : NwsrfsRun
        Bundled model supplying seasonal storage values.

    Returns
    -------
    None
    """
    _, ax = plt.subplots()
    run = nrkw1_model
    zone = run.zone_names[-1]
    figures = plt.get_fignums()
    for cycle in ("month", "timestep"):
        with pytest.raises(ValueError, match='cycle must be "day" or None'):
            run.plot.storage_percent_full(zone=zone, cycle=cycle, ax=ax)
    assert not ax.collections
    assert run.plot.storage_percent_full(zone=zone, cycle="day", water_year=2011, ax=ax) is ax
    assert len(ax.collections) == 2 and plt.get_fignums() == figures
    np.testing.assert_allclose(
        [layer.get_facecolor()[0] for layer in ax.collections],
        to_rgba_array(["lightseagreen", "coral"]),
    )
    assert _top_at(ax.collections[1], pd.Timestamp("2099-01-01")) == pytest.approx(100)
    assert ax.get_ylabel() == "UZTWC occupancy (%)"
