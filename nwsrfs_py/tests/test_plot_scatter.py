"""Check evaluation scatter semantics, reference lines, units, and axes ownership."""

import matplotlib

matplotlib.use("Agg")
import matplotlib.pyplot as plt
from matplotlib.colors import to_rgba
import numpy as np
import pandas as pd
import pytest

from nwsrfs_py._plotting.prepare import _scatter_pairs
from nwsrfs_py.performance import Evaluation


@pytest.fixture(autouse=True)
def close_figures():
    """Close Matplotlib figures after a scatter test.

    Yields
    ------
    None
        Control to the test before cleanup.
    """
    yield
    plt.close("all")


@pytest.fixture
def evaluation():
    """Create an evaluation with disjoint gaps and distinct ranks.

    Returns
    -------
    Evaluation
        Aligned example with four complete pairs and two incomplete records.
    """
    data = pd.DataFrame(
        {"gauge": [9., 1., 5., np.nan, 100., 4.], "model": [1., 7., 5., 100., np.nan, 2.]},
        index=pd.date_range("2020-10-01", periods=6),
    )
    return Evaluation(data, "gauge", "model")


def test_scatter_preparation_only_builds_ordered_points_on_request(evaluation):
    """Check that ordered preparation preserves the original matched pairs.

    Parameters
    ----------
    evaluation : Evaluation
        Aligned fixture with disjoint missing values and distinct ranks.

    Returns
    -------
    None
    """
    source, data = evaluation.plot._resolve("data")[0]
    pairs, points, _ = _scatter_pairs(source, data)
    assert list(points) == ["paired"]
    ordered_pairs, ordered_points, _ = _scatter_pairs(source, data, ordered=True)
    pd.testing.assert_frame_equal(ordered_pairs, pairs)
    np.testing.assert_array_equal(ordered_points["paired"], points["paired"])
    np.testing.assert_array_equal(ordered_points["ordered"], [[1, 1], [4, 2], [5, 5], [9, 7]])


def test_paired_and_ordered_scatter_share_the_complete_sample(evaluation):
    """Check pairing, independent ranks, and matched ranges in the default layout.

    Parameters
    ----------
    evaluation : Evaluation
        Aligned fixture with disjoint missing values.

    Returns
    -------
    None
    """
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
    """Retain caller artists and match the automatic y axis to fixed x limits.

    Parameters
    ----------
    evaluation : Evaluation
        Aligned evaluation fixture.

    Returns
    -------
    None
    """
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
    """Validate required panel keys and fixed limits before adding artists.

    Parameters
    ----------
    evaluation : Evaluation
        Aligned evaluation fixture.

    Returns
    -------
    None
    """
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


def test_run_scatter_converts_the_existing_adjustq_pairs(nrkw1_model):
    """Convert observation-only AdjustQ pairs from cfs to cms without realignment.

    Parameters
    ----------
    nrkw1_model : NwsrfsRun
        Bundled model with daily and instantaneous observations.

    Returns
    -------
    None
    """
    evaluation = nrkw1_model.evaluation(observations="adjustq")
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
    """Verify R² and metric options on the selected unsorted paired values.

    Parameters
    ----------
    evaluation : Evaluation
        Aligned data whose ranks differ between the two series.

    Returns
    -------
    None
    """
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
    """Reject unsupported data and options before opening a figure.

    Parameters
    ----------
    evaluation : Evaluation
        Aligned fixture with unknown units and records containing gaps.
    options : dict
        Invalid scatter request.
    message : str
        Expected error message pattern.

    Returns
    -------
    None
    """
    figures = plt.get_fignums()
    with pytest.raises(ValueError, match=message):
        evaluation.plot.scatter(**options)
    assert plt.get_fignums() == figures


def test_scatter_handles_constant_pairs_and_requires_linear_axes(evaluation):
    """Give a constant sample a nonzero range and reject log axes before drawing.

    Parameters
    ----------
    evaluation : Evaluation
        Aligned evaluation fixture used for supplied-axis validation.

    Returns
    -------
    None
    """
    data = pd.DataFrame({"observed": [2.], "simulated": [2.]}, index=pd.date_range("2020-01-01", periods=1))
    ax = Evaluation(data, "observed", "simulated").plot.scatter()
    assert ax.get_xlim() == ax.get_ylim()
    assert ax.get_xlim()[0] < 2 < ax.get_xlim()[1]
    _, supplied = plt.subplots()
    supplied.set_xscale("log")
    with pytest.raises(ValueError, match="linear axes"):
        evaluation.plot.scatter(ax=supplied)
    assert supplied.get_xscale() == "log" and not supplied.collections and not supplied.lines
