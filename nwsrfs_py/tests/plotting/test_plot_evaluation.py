"""Evaluation plots, rolling metrics and scatter diagnostics."""
import matplotlib.dates as mdates
import matplotlib.pyplot as plt
from matplotlib.colors import to_rgba
from matplotlib.ticker import MaxNLocator
import numpy as np
import pandas as pd
import pytest

from nwsrfs_py._plotting.prepare import _scatter_pairs
from nwsrfs_py.performance import Evaluation


def _assert_bias_bars(ax, coordinates, bias):
    """Check that finite bias values produce signed bars at their period centers."""
    keep = bias.notna()
    centers = coordinates[keep]
    if isinstance(centers, pd.DatetimeIndex):
        centers = mdates.date2num(centers)
    np.testing.assert_allclose([bar.get_x() + bar.get_width() / 2 for bar in ax.patches], centers)
    np.testing.assert_allclose([bar.get_height() for bar in ax.patches], bias[keep])
    np.testing.assert_array_equal(ax.lines[-1].get_ydata(), [0, 0])


@pytest.mark.parametrize("recipe", ["monthly_performance", "annual_performance"])
def test_performance_renders_s3_values_and_converts_only_flow(nrkw1_model, recipe):
    """Compare default panels to S3 with cfs-to-cms conversion and unchanged bias."""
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
    """Leave unavailable months and undefined bias as gaps without dropping valid flows."""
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
    """Compare plots to the evaluator and check wrap, leap day, and missing pairs."""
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
    """Check default metrics and convert only the known run-based flow units."""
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
    """Keep pre-period samples in the first displayed chronological window."""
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
    """Reject invalid period selectors before creating a figure."""
    dates = pd.date_range("2024-01-01", periods=2)
    evaluation = Evaluation(pd.DataFrame({"o": [2., 4.], "s": [5., 4.]}, index=dates), "o", "s")
    before = plt.get_fignums()
    with pytest.raises(ValueError, match=message):
        evaluation.plot.rolling_performance(metrics="pbias", **options)
    assert plt.get_fignums() == before


@pytest.mark.parametrize("rolling_mode", ["seasonal", "chronological"])
def test_rolling_supplied_axes_and_invalid_options(rolling_mode):
    """Preserve caller panels and reject invalid destinations and evaluation options."""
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
    """Render S4 daily coordinates, signed error and resumed totals in volume units."""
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
    """Validate panel identity and preserve limits, scales, labels, and artists."""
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
    """Reject unverified flow conversion and log scale for signed bias."""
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


@pytest.fixture
def evaluation():
    """Create an evaluation with disjoint gaps and distinct ranks."""
    data = pd.DataFrame(
        {"gauge": [9., 1., 5., np.nan, 100., 4.], "model": [1., 7., 5., 100., np.nan, 2.]},
        index=pd.date_range("2020-10-01", periods=6),
    )
    return Evaluation(data, "gauge", "model")


def test_scatter_preparation_only_builds_ordered_points_on_request(evaluation):
    """Check that ordered preparation preserves the original matched pairs."""
    source, data = evaluation.plot._resolve("data")[0]
    pairs, points, _ = _scatter_pairs(source, data)
    assert list(points) == ["paired"]
    ordered_pairs, ordered_points, _ = _scatter_pairs(source, data, ordered=True)
    pd.testing.assert_frame_equal(ordered_pairs, pairs)
    np.testing.assert_array_equal(ordered_points["paired"], points["paired"])
    np.testing.assert_array_equal(ordered_points["ordered"], [[1, 1], [4, 2], [5, 5], [9, 7]])


def test_paired_and_ordered_scatter_share_the_complete_sample(evaluation):
    """Check pairing, independent ranks, and matched ranges in the default layout."""
    snapshot = evaluation.data
    axes = evaluation.plot.scatter("both", color="coral", marker="s", s=23, alpha=0.7)
    assert list(axes) == ["paired", "ordered"]
    paired, ordered = axes.values()
    assert paired.get_shared_x_axes().joined(paired, ordered)
    assert paired.get_shared_y_axes().joined(paired, ordered)
    np.testing.assert_array_equal(paired.collections[0].get_offsets(), [[9, 1], [1, 7], [5, 5], [4, 2]])
    np.testing.assert_array_equal(ordered.collections[0].get_offsets(), [[1, 1], [4, 2], [5, 5], [9, 7]])
    for ax in axes.values():
        assert ax.get_xlim() == ax.get_ylim() == paired.get_xlim()
        np.testing.assert_array_equal(ax.lines[0].get_xdata(), ax.get_xlim())
        np.testing.assert_array_equal(ax.lines[0].get_ydata(), ax.get_ylim())
        np.testing.assert_allclose(ax.collections[0].get_facecolor()[0], to_rgba("coral", 0.7))
        np.testing.assert_array_equal(ax.collections[0].get_sizes(), [23])
    assert paired.get_xlabel() == "Observed" and paired.get_ylabel() == "Simulated"
    assert "distributional" in ordered.get_title().lower()
    assert ordered.get_xlabel() == "Ordered observed"
    assert len(plt.get_fignums()) == 1
    pd.testing.assert_frame_equal(evaluation.data, snapshot)


def test_single_panel_preserves_supplied_axis_settings(evaluation):
    """Retain caller artists and match the automatic y axis to fixed x limits."""
    fig, ax = plt.subplots()
    prior, = ax.plot([1, 3], [2, 4])
    ax.set_xlim(-2, 12)
    ax.set_title("Caller title")
    ax.set_xlabel("Caller label")
    ax.set_aspect("auto")
    figures = plt.get_fignums()
    result = evaluation.plot.scatter("ordered", ax=ax)
    assert result is ax and plt.get_fignums() == figures
    assert ax.lines[0] is prior
    assert ax.get_xlim() == ax.get_ylim() == (-2, 12)
    assert ax.get_title() == "Caller title" and ax.get_xlabel() == "Caller label"
    assert ax.get_aspect() == "auto" and ax.get_autoscaley_on()


def test_both_preserves_supplied_mapping_and_detects_conflicts(evaluation):
    """Validate required panel keys and fixed limits before adding artists."""
    fig, axes = plt.subplot_mosaic([["ordered", "paired", "extra"]])
    paired, ordered, extra = (axes[key] for key in ("paired", "ordered", "extra"))
    figures = plt.get_fignums()
    for kwargs, message in (
        ({"ax": paired}, "axes mapping"),
        ({"ax": paired, "axes": axes}, "mutually exclusive"),
        ({"axes": {"paired": paired}}, "missing.*ordered"),
        ({"axes": {"paired": paired, "ordered": paired}}, "distinct"),
    ):
        with pytest.raises(ValueError, match=message):
            evaluation.plot.scatter("both", **kwargs)
    with pytest.raises(ValueError, match="single-panel"):
        evaluation.plot.scatter(axes=axes)
    paired.set_xlim(0, 10)
    ordered.set_ylim(0, 8)
    with pytest.raises(ValueError, match="matching fixed limits"):
        evaluation.plot.scatter("both", axes=axes)
    assert all(not ax.collections and not ax.lines for ax in axes.values())
    ordered.set_ylim(0, 10)
    result = evaluation.plot.scatter("both", axes=axes)
    assert list(result) == ["paired", "ordered"]
    assert result["paired"] is paired and result["ordered"] is ordered
    assert not paired.get_shared_x_axes().joined(paired, ordered)
    assert not extra.collections and not extra.lines
    assert plt.get_fignums() == figures


@pytest.mark.parametrize("nrkw1_evaluation", ["adjustq"], indirect=True)
def test_run_scatter_converts_the_existing_adjustq_pairs(nrkw1_evaluation):
    """Convert observation-only AdjustQ pairs from cfs to cms without realignment."""
    _, evaluation = nrkw1_evaluation
    pairs = evaluation.data
    dates = slice("2011-04-01", "2011-04-02")
    expected = pairs.loc[dates].dropna().to_numpy() * 0.028316846592
    ax = evaluation.plot.scatter(time_slice=dates, unit_system="metric", metrics="mae")
    np.testing.assert_allclose(ax.collections[0].get_offsets(), expected)
    assert ax.get_xlabel() == "Observed (cms)" and ax.get_ylabel() == "Simulated (cms)"
    mae = np.abs(expected[:, 0] - expected[:, 1]).mean()
    assert ax.texts[0].get_text() == f"mae = {mae:.3g}"
    pd.testing.assert_frame_equal(evaluation.data, pairs)


def test_metrics_use_corrected_definitions_on_paired_panel_only(evaluation):
    """Verify R² and metric options on the selected unsorted paired values."""
    axes = evaluation.plot.scatter(
        mode="both", water_year=2021, metrics=("r2", "pbias"),
        metric_options={"pbias": {"dec": None}},
    )
    expected = evaluation.data.dropna()
    r2 = np.corrcoef(expected["gauge"], expected["model"])[0, 1] ** 2
    pbias = 100 * (expected["model"] - expected["gauge"]).sum() / expected["gauge"].sum()
    assert axes["paired"].texts[0].get_text().splitlines() == [
        f"r2 = {r2:.3g}", f"pbias = {pbias:.3g}"]
    assert not axes["ordered"].texts
    point = evaluation.plot.scatter(
        time_slice=slice("2020-10-02", "2020-10-02"), metrics="r2")
    assert point.texts[0].get_text() == "r2 = undefined"
    assert point.get_xlim() == point.get_ylim()


@pytest.mark.parametrize(("options", "message"), [
    ({"mode": "ranks"}, "mode"),
    ({"mode": "ordered", "metrics": "r2"}, "paired scatter panel"),
    ({"metric_options": {"r2": {}}}, "requires metrics"),
    ({"metrics": "gof"}, "metrics must contain"),
    ({"unit_system": "metric"}, "No verified display conversion"),
    ({"time_slice": slice("2020-10-04", "2020-10-05")}, "complete.*pair"),
    ({"time_slice": slice("2021-01", "2021-02")}, "contains no records"),
    ({"time_slice": slice(None), "water_year": 2021}, "mutually exclusive"),
    ({"s": -1}, "marker area"),
    ({"alpha": np.nan}, "alpha"),
])
def test_scatter_rejects_invalid_requests_without_creating_figures(evaluation, options, message):
    """Reject unsupported data and options before opening a figure."""
    figures = plt.get_fignums()
    with pytest.raises(ValueError, match=message):
        evaluation.plot.scatter(**options)
    assert plt.get_fignums() == figures


def test_scatter_handles_constant_pairs_and_requires_linear_axes(evaluation):
    """Give a constant sample a nonzero range and reject log axes before drawing."""
    data = pd.DataFrame({"observed": [2.], "simulated": [2.]}, index=pd.date_range("2020-01-01", periods=1))
    ax = Evaluation(data, "observed", "simulated").plot.scatter()
    assert ax.get_xlim() == ax.get_ylim()
    assert ax.get_xlim()[0] < 2 < ax.get_xlim()[1]
    _, supplied = plt.subplots()
    supplied.set_xscale("log")
    with pytest.raises(ValueError, match="linear axes"):
        evaluation.plot.scatter(ax=supplied)
    assert supplied.get_xscale() == "log" and not supplied.collections and not supplied.lines
