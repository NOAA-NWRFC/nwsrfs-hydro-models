"""Check period, rolling, and cumulative plots against Evaluation outputs."""

import matplotlib

matplotlib.use("Agg")
import matplotlib.dates as mdates
import matplotlib.pyplot as plt
from matplotlib.ticker import MaxNLocator
import numpy as np
import pandas as pd
import pytest

from nwsrfs_py.performance import Evaluation


@pytest.fixture(autouse=True)
def close_figures():
    """Close figures after each performance recipe test.

    Yields
    ------
    None
        Control to the test before closing figures.
    """
    yield
    plt.close("all")


def _assert_bias_bars(ax, coordinates, bias):
    """Check that finite bias values produce signed bars at their period centers.

    Parameters
    ----------
    ax : matplotlib.axes.Axes
        Bias panel containing bars and the zero reference line.
    coordinates : pandas.Index
        Period locations of the source bias values.
    bias : pandas.Series
        Numeric bias, including gaps.

    Returns
    -------
    None
    """
    keep = bias.notna()
    centers = coordinates[keep]
    if isinstance(centers, pd.DatetimeIndex):
        centers = mdates.date2num(centers)
    np.testing.assert_allclose([bar.get_x() + bar.get_width() / 2 for bar in ax.patches], centers)
    np.testing.assert_allclose([bar.get_height() for bar in ax.patches], bias[keep])
    np.testing.assert_array_equal(ax.lines[-1].get_ydata(), [0, 0])


@pytest.mark.parametrize("recipe", ["monthly_performance", "annual_performance"])
def test_performance_renders_s3_values_and_converts_only_flow(nrkw1_model, recipe):
    """Compare default panels to S3 with cfs-to-cms conversion and unchanged bias.

    Parameters
    ----------
    nrkw1_model : NwsrfsRun
        Bundled run providing aligned daily observations and cfs metadata.
    recipe : str
        Monthly or annual performance method under test.

    Returns
    -------
    None
    """
    evaluation = nrkw1_model.evaluation()
    snapshot = evaluation.data
    if recipe == "monthly_performance":
        summary = evaluation.monthly_climatology(min_coverage=0.9)
        expected_x = pd.date_range("2098-10-01", periods=12, freq="MS")
        label = "Month"
    else:
        summary = evaluation.paired_summary("water_year", min_coverage=0.9)
        expected_x = summary.index
        label = "Water year"

    axes = getattr(evaluation.plot, recipe)(min_coverage=0.9, unit_system="metric", lw=2.5)
    assert list(axes) == ["flow", "bias"]
    flow, bias = axes.values()
    assert flow.get_shared_x_axes().joined(flow, bias)
    assert flow.get_ylabel() == "Discharge (cms)"
    assert bias.get_ylabel() == "PBIAS (%)" and bias.get_xlabel() == label
    factor = 0.028316846592
    for line, column in zip(flow.lines, ("mean_observed", "mean_simulated"), strict=True):
        np.testing.assert_array_equal(line.get_xdata(), expected_x)
        np.testing.assert_allclose(line.get_ydata(), summary[column] * factor, equal_nan=True)
        assert line.get_linewidth() == 2.5
    _assert_bias_bars(bias, expected_x, summary["pbias"])
    assert len(plt.get_fignums()) == 1
    pd.testing.assert_frame_equal(evaluation.data, snapshot)


def test_monthly_plot_preserves_zero_denominator_and_signed_bias():
    """Leave unavailable months and undefined bias as gaps without dropping valid flows.

    Returns
    -------
    None
    """
    dates = pd.to_datetime(["2020-10-01", "2020-11-01", "2021-01-01"])
    data = pd.DataFrame({"observed": [0., 10., 10.], "simulated": [5., 8., 13.]}, index=dates)
    evaluation = Evaluation(data, "observed", "simulated")
    axes = evaluation.plot.monthly_performance(min_coverage=0, timestep="1D")
    x = pd.date_range("2098-10-01", periods=12, freq="MS")
    observed, simulated = axes["flow"].lines
    assert observed.get_ydata()[0] == 0 and simulated.get_ydata()[0] == 5
    assert np.isnan(observed.get_ydata()[2]) and np.isnan(simulated.get_ydata()[2])
    summary = evaluation.monthly_climatology(min_coverage=0, timestep="1D")
    assert np.isnan(summary.loc[10, "pbias"])
    _assert_bias_bars(axes["bias"], x, summary["pbias"])
    assert [bar.get_height() for bar in axes["bias"].patches] == [-20, 30]
    assert axes["flow"].get_ylabel() == "Discharge"


def test_rolling_plot_preserves_seasonal_means_scores_and_gaps():
    """Compare plots to the evaluator and check wrap, leap day, and missing pairs.

    Returns
    -------
    None
    """
    dates = pd.to_datetime([
        "2019-09-30", "2019-10-01", "2020-02-29", "2020-09-30", "2020-10-01",
    ])
    data = pd.DataFrame({"o": [1., 2., 999., 3., 7.],
                         "s": [4., 3., 999., 2., np.nan]}, index=dates)
    evaluation = Evaluation(data, "o", "s")
    options = dict(window_days=2, metrics=("r2", "pbias"),
                   metric_options={"pbias": {"dec": None}})
    expected = evaluation.evaluate("rolling", **options)
    axes = evaluation.plot.rolling_performance(**options, lw=2)
    assert list(axes) == ["flow", "r2", "pbias"]
    assert axes["flow"].get_title() == "2-day backward seasonal windows"
    assert axes["flow"].get_ylabel() == "Discharge"
    assert axes["r2"].get_ylabel() == "R²"
    assert axes["pbias"].get_ylabel() == "PBIAS (%)"
    assert axes["pbias"].get_xlabel() == "Seasonal window end (month/day)"
    assert axes["pbias"].xaxis.get_major_formatter().fmt == "%b"
    assert axes["flow"].get_shared_x_axes().joined(axes["flow"], axes["pbias"])
    assert not axes["flow"].get_shared_y_axes().joined(axes["flow"], axes["pbias"])

    x = pd.date_range("2098-10-01", "2099-09-30")
    for line, column in zip(
        (*axes["flow"].lines, axes["r2"].lines[0], axes["pbias"].lines[0]),
        ("mean_observed", "mean_simulated", "r2", "pbias"), strict=True,
    ):
        np.testing.assert_array_equal(line.get_xdata(), x)
        np.testing.assert_allclose(line.get_ydata(), expected[column], equal_nan=True)
        assert np.isnan(line.get_ydata()[x.get_loc("2099-03-01")])
    assert axes["flow"].lines[0].get_linewidth() == 2
    assert axes["flow"].lines[0].get_ydata()[0] == 2
    assert axes["flow"].lines[1].get_ydata()[0] == 3
    assert axes["r2"].lines[0].get_ydata()[0] == pytest.approx(1)
    assert axes["pbias"].lines[0].get_ydata()[0] == 50
    assert axes["flow"].lines[0].get_ydata()[1] == 2
    assert np.isnan(axes["r2"].lines[0].get_ydata()[1])
    assert len(plt.get_fignums()) == 1
    pd.testing.assert_frame_equal(evaluation.data, data)


def test_rolling_default_metrics_and_flow_conversion(nrkw1_model):
    """Check default metrics and convert only the known run-based flow units.

    Parameters
    ----------
    nrkw1_model : NwsrfsRun
        Bundled run providing cfs provenance and aligned flow data.

    Returns
    -------
    None
    """
    evaluation = nrkw1_model.evaluation()
    options = {"kge": {"method": "2012"}}
    expected = evaluation.evaluate("rolling", metric_options=options)
    axes = evaluation.plot.rolling_performance(unit_system="metric", metric_options=options)
    assert list(axes) == ["flow", "pbias", "nse", "r2", "kge"]
    assert axes["flow"].get_ylabel() == "Discharge (cms)"
    for line, column in zip(axes["flow"].lines, ("mean_observed", "mean_simulated"), strict=True):
        np.testing.assert_allclose(line.get_ydata(), expected[column] * 0.028316846592)
    for name in ("pbias", "nse", "r2", "kge"):
        np.testing.assert_allclose(axes[name].lines[0].get_ydata(), expected[name], equal_nan=True)


def test_rolling_chronological_plots_actual_dates_and_evaluation_values():
    """Check actual dates, including leap day, and gaps in trailing windows."""
    dates = pd.to_datetime(["2024-02-28", "2024-02-29", "2024-03-03"])
    dates = dates.tz_localize("America/Los_Angeles")
    evaluation = Evaluation(
        pd.DataFrame({"o": [2., 4., 7.], "s": [5., 4., 2.]}, index=dates), "o", "s",
    )
    options = dict(window_days=2, rolling_mode="chronological", metrics="pbias")
    expected = evaluation.evaluate("rolling", **options)
    axes = evaluation.plot.rolling_performance(**options)
    flow, score = axes.values()
    assert flow.get_title() == "2-day backward chronological windows"
    assert score.get_xlabel() == "Window end date"
    assert isinstance(score.xaxis.get_major_locator(), mdates.AutoDateLocator)
    calendar = pd.date_range(dates[0], dates[-1])
    for line, name in zip((*flow.lines, score.lines[0]),
                          ("mean_observed", "mean_simulated", "pbias"), strict=True):
        np.testing.assert_array_equal(line.get_xdata(), calendar)
        np.testing.assert_allclose(line.get_ydata(), expected[name], equal_nan=True)
        assert np.isnan(line.get_ydata()[3])
    assert flow.lines[0].get_ydata()[1] == 3


@pytest.mark.parametrize("period", [
    {"water_year": 2024},
    {"time_slice": slice("2023-10-01", "2024-09-30")},
])
def test_rolling_chronological_selects_window_ends_after_evaluation(period):
    """Keep pre-period samples in the first displayed chronological window.

    Parameters
    ----------
    period : dict
        Selector for the October 2023–September 2024 water year.
    """
    dates = pd.to_datetime(["2023-09-30", "2023-10-01", "2024-09-30", "2024-10-01"])
    evaluation = Evaluation(
        pd.DataFrame({"o": [2., 4., 7., 8.], "s": [5., 4., 2., 6.]}, index=dates), "o", "s",
    )
    options = dict(window_days=2, rolling_mode="chronological", metrics="pbias")
    expected = evaluation.evaluate("rolling", **options).loc["2023-10-01":"2024-09-30"]
    axes = evaluation.plot.rolling_performance(**options, **period)
    observed, simulated = axes["flow"].lines
    score, = axes["pbias"].lines
    for line, name in zip((observed, simulated, score),
                          ("mean_observed", "mean_simulated", "pbias"), strict=True):
        np.testing.assert_array_equal(line.get_xdata(), expected.index)
        np.testing.assert_allclose(line.get_ydata(), expected[name], equal_nan=True)
    assert observed.get_ydata()[0] == 3


@pytest.mark.parametrize(("options", "message"), [
    ({"water_year": 2024}, "require rolling_mode"),
    ({"time_slice": slice("2024")}, "require rolling_mode"),
    ({"rolling_mode": "chronological", "water_year": 2024, "time_slice": slice("2024")},
     "mutually exclusive"),
    ({"rolling_mode": "chronological", "water_year": 2020}, "contains no records"),
])
def test_rolling_rejects_invalid_period_selection(options, message):
    """Reject invalid period selectors before creating a figure.

    Parameters
    ----------
    options : dict
        Rolling mode and period selector arguments under test.
    message : str
        Expected validation message fragment.
    """
    dates = pd.date_range("2024-01-01", periods=2)
    evaluation = Evaluation(pd.DataFrame({"o": [2., 4.], "s": [5., 4.]}, index=dates), "o", "s")
    before = plt.get_fignums()
    with pytest.raises(ValueError, match=message):
        evaluation.plot.rolling_performance(metrics="pbias", **options)
    assert plt.get_fignums() == before


@pytest.mark.parametrize("rolling_mode", ["seasonal", "chronological"])
def test_rolling_supplied_axes_and_invalid_options(rolling_mode):
    """Preserve caller panels and reject invalid destinations and evaluation options.

    Parameters
    ----------
    rolling_mode : str
        Rolling calendar mode under test.

    Returns
    -------
    None
    """
    dates = pd.date_range("2024-01-01", periods=3)
    evaluation = Evaluation(pd.DataFrame({"o": [2., 4., 7.], "s": [5., 4., 2.]}, index=dates),
                            "o", "s")
    fig, axes = plt.subplot_mosaic([["flow", "r2", "other"]], sharex=True)
    flow, score, other = axes.values()
    prior, = flow.plot([], [])
    flow.set_title("Caller title")
    score.set_ylim(0, 1)
    score.set_xlabel("Caller x label")
    locator = MaxNLocator(nbins=4)
    score.xaxis.set_major_locator(locator)
    positions = [ax.get_position().bounds for ax in axes.values()]
    for request, message in (
        ({"axes": {"flow": flow}}, "missing"),
        ({"ax": flow}, "axes mapping"),
        ({"axes": axes, "ax": flow}, "mutually exclusive"),
        ({"axes": {"flow": flow, "r2": flow}}, "distinct"),
        ({"axes": axes, "window_days": 366}, "window_days"),
        ({"axes": axes, "rolling_mode": "weekly"}, "rolling_mode"),
        ({"axes": axes, "metric_options": {"kge": {}}}, "metric_options"),
        ({"axes": axes, "unit_system": "metric"}, "No verified display conversion"),
    ):
        with pytest.raises(ValueError, match=message):
            evaluation.plot.rolling_performance(metrics="r2", **request)
    assert flow.lines[0] is prior and len(flow.lines) == 1 and not score.has_data()
    returned = evaluation.plot.rolling_performance(metrics="r2", axes=axes, rolling_mode=rolling_mode)
    assert list(returned) == ["flow", "r2"] and returned["flow"] is flow and returned["r2"] is score
    assert flow.lines[0] is prior and flow.get_title() == "Caller title"
    assert score.get_ylim() == (0, 1) and score.get_xlabel() == "Caller x label"
    assert score.xaxis.get_major_locator() is locator
    assert flow.get_shared_x_axes().joined(flow, score)
    assert [ax.get_position().bounds for ax in axes.values()] == positions
    assert not other.has_data() and plt.get_fignums() == [fig.number]


def test_cumulative_plot_passes_date_slice_and_unit_to_s4():
    """Render S4 daily coordinates, signed error and resumed totals in volume units.

    Returns
    -------
    None
    """
    index = pd.date_range("2024-02-27", periods=5)
    data = pd.DataFrame({"o": [7., 10., np.nan, 8., 9.], "s": [8., 12., 100., 11., 8.]},
                        index=index)
    evaluation = Evaluation(data, "o", "s")
    options = dict(time_slice=slice("2024-02-28", "2024-03-02"), volume_unit="acre-ft",
                   flow_semantics="daily_mean", flow_unit="cfs")
    expected = evaluation.cumulative_volume(**options)
    axes = evaluation.plot.cumulative(**options)
    assert list(axes) == ["volume", "error"]
    volume, error = axes.values()
    assert volume.get_shared_x_axes().joined(volume, error)
    assert volume.get_ylabel() == "Cumulative volume (acre-ft)"
    assert error.get_ylabel() == "Cumulative error (acre-ft)" and error.get_xlabel() == "Date"
    for line, name in zip((*volume.lines, error.lines[0]),
                          ("cumulative_observed", "cumulative_simulated", "cumulative_error"),
                          strict=True):
        np.testing.assert_array_equal(line.get_xdata(), expected.index)
        np.testing.assert_allclose(line.get_ydata(), expected[name], equal_nan=True)
        assert np.isnan(line.get_ydata()[1]) and np.isfinite(line.get_ydata()[2])
    np.testing.assert_array_equal(error.lines[1].get_ydata(), [0, 0])
    np.testing.assert_allclose(error.lines[0].get_ydata(),
                               np.array([2, np.nan, 5, 4]) * 86400 / 43560, equal_nan=True)
    pd.testing.assert_frame_equal(evaluation.data, data)


@pytest.mark.parametrize(("recipe", "keys"), [
    ("monthly_performance", ("flow", "bias")),
    ("annual_performance", ("flow", "bias")),
    ("cumulative", ("volume", "error")),
])
def test_recipes_preserve_supplied_axes_and_reject_layout_conflicts(nrkw1_model, recipe, keys):
    """Validate panel identity and preserve limits, scales, labels, and artists.

    Parameters
    ----------
    nrkw1_model : NwsrfsRun
        Bundled run supplying numerical results for each recipe.
    recipe : str
        Evaluation recipe under test.
    keys : tuple of str
        The documented panel keys.

    Returns
    -------
    None
    """
    evaluation = nrkw1_model.evaluation()
    plot = getattr(evaluation.plot, recipe)
    _, (top, bottom, other) = plt.subplots(1, 3)
    axes = {keys[0]: top, keys[1]: bottom, "other": other}
    before = plt.get_fignums()
    prior, = top.plot([], [])
    top.set_ylabel("Caller units")
    top.set_title("Caller title")
    bottom.set_ylim(-25, 25)
    bottom.set_xlabel("Caller time label")
    top.set_yscale("log")
    locator = MaxNLocator(nbins=4)
    bottom.xaxis.set_major_locator(locator)
    for request, message in (
        ({"ax": top}, "axes mapping"),
        ({"ax": top, "axes": axes}, "mutually exclusive"),
        ({"axes": {keys[0]: top}}, "missing"),
        ({"axes": dict.fromkeys(keys, top)}, "distinct"),
    ):
        with pytest.raises(ValueError, match=message):
            plot(**request)
    assert len(top.lines) == 1 and not bottom.lines and not bottom.patches

    result = plot(axes=axes)
    assert list(result) == list(keys) and result[keys[0]] is top and result[keys[1]] is bottom
    assert not top.get_shared_x_axes().joined(top, bottom)
    assert top.lines[0] is prior and top.get_title() == "Caller title"
    assert top.get_ylabel() == "Caller units" and top.get_yscale() == "log"
    assert bottom.get_ylim() == (-25, 25) and bottom.get_xlabel() == "Caller time label"
    assert bottom.xaxis.get_major_locator() is locator
    assert not other.has_data() and plt.get_fignums() == before


def test_bad_units_and_log_bias_fail_before_drawing():
    """Reject unverified flow conversion and log scale for signed bias.

    Returns
    -------
    None
    """
    dates = pd.date_range("2020-01-01", periods=31)
    data = pd.DataFrame({"observed": 10., "simulated": 8.}, index=dates)
    evaluation = Evaluation(data, "observed", "simulated")
    before = plt.get_fignums()
    with pytest.raises(ValueError, match="No verified display conversion"):
        evaluation.plot.monthly_performance(unit_system="metric")
    assert plt.get_fignums() == before

    _, (flow, bias) = plt.subplots(2)
    bias.set_yscale("log")
    with pytest.raises(ValueError, match="signed bias"):
        evaluation.plot.monthly_performance(axes={"flow": flow, "bias": bias})
    assert not flow.has_data() and not bias.has_data()
