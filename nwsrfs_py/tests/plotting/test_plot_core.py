"""Plot accessor, time series and caller-owned axes."""
from dataclasses import replace
import subprocess
import sys
from types import MappingProxyType, SimpleNamespace

import matplotlib.pyplot as plt
import matplotlib.dates as mdates
import numpy as np
import pandas as pd
import pytest

from nwsrfs_py._plotting.layout import _single_axes, _flow_bias_axes
from nwsrfs_py.performance import Evaluation
from nwsrfs_py.plots import PlotAccessor
from nwsrfs_py._plotting.sources import _Source
from nwsrfs_py._plotting.prepare import _prepare


def evaluation():
    return Evaluation(pd.DataFrame({'obs': [1., 2., 3.], 'sim': [2., 3., 4.]},
                                  index=pd.date_range('2024-01-01', periods=3)), 'obs', 'sim')


def accessor(monkeypatch, values=None, units='mm', columns=None):
    data = pd.DataFrame({'zone1': [1., 2., 3.], 'zone2': [2., 4., 6.], 'text': ['a'] * 3},
                        index=pd.date_range('2024-01-01', periods=3)) if values is None else values
    source = _Source('snow.swe', lambda obj: data, units=units, label='swe',
                     temporal='daily_mean', timestamp='day_start', reducer='mean')
    plot = PlotAccessor(SimpleNamespace(), 'test')
    monkeypatch.setattr(plot, '_resolve', lambda names: [(source, data)])
    return plot, source, data


@pytest.mark.parametrize('kind', ['line', 'point', 'bar'])
def test_values_all_columns_and_same_axes(monkeypatch, kind):
    plot, source, data = accessor(monkeypatch)
    original = data.copy(deep=True)
    fig, ax = plt.subplots()
    ax.set_ylabel('Depth')
    ax.set_title('Existing')
    ax.set_xlim(pd.Timestamp('2023-12-01'), pd.Timestamp('2024-03-01'))
    ax.set_ylim(0, 10)
    limits = (ax.get_xlim(), ax.get_ylim())
    figures = plt.get_fignums()
    assert plot.timeseries('snow.swe', ax=ax, kind=kind, alpha=.4) is ax
    assert plt.get_fignums() == figures
    if kind == 'bar':
        assert len(ax.containers) == 2
        assert [p.get_height() for p in ax.containers[0]] == [1, 2, 3]
        assert ax.containers[0][0].get_x() + ax.containers[0][0].get_width()/2 == mdates.date2num(data.index[0])
    else:
        assert len(ax.lines) == 2
        np.testing.assert_array_equal(ax.lines[0].get_ydata(), [1, 2, 3])
        assert ax.lines[0].get_alpha() == .4
        assert (ax.lines[0].get_linestyle() == 'None') == (kind == 'point')
    assert ax.get_ylabel() == 'Depth'
    assert ax.get_title() == 'Existing'
    assert (ax.get_xlim(), ax.get_ylim()) == limits
    assert [t.get_text() for t in ax.get_legend().get_texts()] == ['swe — zone1 (mm)', 'swe — zone2 (mm)']
    pd.testing.assert_frame_equal(data, original)


def test_conversion_labels_blank_ylabel_and_custom_labels(monkeypatch):
    plot, _, _ = accessor(monkeypatch)
    ax = plot.timeseries('snow.swe', columns=['zone1'], unit_system='english')
    assert len(plt.get_fignums()) == 1
    assert ax.get_ylabel() == ''
    np.testing.assert_allclose(ax.lines[0].get_ydata(), np.array([1, 2, 3])/25.4)
    plot.timeseries('snow.swe', columns=['zone1'], ax=ax, unit_system='metric')
    plot.timeseries('snow.swe', columns=['zone1'], ax=ax, unit_system='metric')
    assert [t.get_text() for t in ax.get_legend().get_texts()] == ['swe — zone1 (in)', 'swe — zone1 (mm)']
    plot.timeseries('snow.swe', columns=['zone1'], ax=ax, label='My depth')
    assert ax.lines[-1].get_label() == 'My depth'
    ax.set_ylabel('User label')
    plot.timeseries('snow.swe', columns=['zone1'], ax=ax, unit_system='english', label='')
    assert ax.get_ylabel() == 'User label'


@pytest.mark.parametrize('units,suffix', [(None, ''), ('1', ''), ('%', ' (%)')])
def test_unknown_dimensionless_percentage_labels(monkeypatch, units, suffix):
    plot, _, _ = accessor(monkeypatch, units=units)
    ax = plot.timeseries('snow.swe', columns=['zone1'])
    assert ax.lines[0].get_label() == 'swe — zone1' + suffix


def test_multiindex_keys_and_style_override(monkeypatch):
    """Select an exact MultiIndex key and honor explicit style overrides."""
    data = pd.DataFrame([[1., 2.], [2., 3.]], index=pd.date_range('2024-01-01', periods=2),
                        columns=pd.MultiIndex.from_tuples([('zone', 1), ('zone', 2)]))
    plot, _, _ = accessor(monkeypatch, values=data)
    ax = plot.timeseries('snow.swe')
    plot.timeseries('snow.swe', columns=[('zone', 2)], ax=ax)
    assert "('zone', 2)" in ax.lines[-1].get_label()
    plot.timeseries('snow.swe', columns=[('zone', 1)], ax=ax, color='red', lw=3, ls='--')
    assert ax.lines[-1].get_color() == 'red'
    assert ax.lines[-1].get_linewidth() == 3


@pytest.mark.parametrize('kind', ['line', 'point', 'bar'])
def test_timeseries_colors_follow_axes_cycle_and_preferences(nrkw1_model, kind):
    """Check the axes color cycle, registered preferences, and explicit overrides."""
    from matplotlib.colors import to_rgba

    fig, ax = plt.subplots()
    palette = ['teal', 'gold', 'purple', 'coral', 'limegreen', 'navy']
    ax.set_prop_cycle(color=palette)
    plot = nrkw1_model.plot
    options = dict(ax=ax, kind=kind, time_slice=slice('2010-04-01', '2010-04-03'))
    plot.timeseries(('local_flow', 'lagk_route', 'sim'), **options)
    plot.timeseries('daily_flow', **options)
    plot.timeseries('sim', **options)
    plot.timeseries('daily_flow', color='crimson', **options)
    if kind == 'bar':
        colors = [container[0].get_facecolor() for container in ax.containers]
    else:
        colors = [line.get_color() for line in ax.lines]
    expected = [*palette[:5], 'black', palette[5], 'crimson']
    assert [to_rgba(color) for color in colors] == [to_rgba(color) for color in expected]


def test_actual_registered_multiple_sources_series_and_overlays():
    first = evaluation()
    ax = first.plot.timeseries(['observed', 'simulated'], columns=['ignored'], color='red', linewidth=2)
    assert len(ax.lines) == 2
    assert all(line.get_color() == 'red' for line in ax.lines)
    second = evaluation()
    assert second.plot.timeseries('observed', ax=ax, kind='bar', alpha=.3) is ax
    assert len(ax.lines) == 2 and len(ax.containers) == 1
    assert len(plt.get_fignums()) == 1
    assert ax.get_ylabel() == ''


@pytest.mark.parametrize('kind', ['line', 'point', 'bar'])
def test_cycle_and_window_use_identical_preparation(monkeypatch, kind):
    plot, source, data = accessor(monkeypatch)
    expected = _prepare(source, data, columns=['zone1'], cycle='day', window_days=2)
    ax = plot.timeseries('snow.swe', columns=['zone1'], kind=kind, cycle='day', window_days=2)
    actual = ([patch.get_height() for patch in ax.containers[0]] if kind == 'bar'
              else ax.lines[0].get_ydata())
    np.testing.assert_allclose(actual, expected.values.zone1, equal_nan=True)


def test_month_cycle_uses_increasing_seasonal_dates(monkeypatch):
    plot, _, _ = accessor(monkeypatch)
    ax = plot.timeseries('snow.swe', cycle='month', min_coverage=0)
    x = pd.DatetimeIndex(ax.lines[0].get_xdata())
    assert x[0] == pd.Timestamp('2098-10-01')
    assert x[-1] == pd.Timestamp('2099-09-01')
    assert x.is_monotonic_increasing


@pytest.mark.parametrize('kind', ['line', 'point'])
def test_log_mask_and_error_policy(monkeypatch, kind):
    data = pd.DataFrame({'x': [0., -1., 2.]}, index=pd.date_range('2024-01-01', periods=3))
    plot, _, _ = accessor(monkeypatch, values=data)
    with pytest.warns(UserWarning, match='Masked 2'):
        ax = plot.timeseries('snow.swe', kind=kind, yscale='log')
    assert ax.get_yscale() == 'log'
    y = ax.lines[0].get_ydata()
    np.testing.assert_allclose(y, [np.nan, np.nan, 2], equal_nan=True)
    with pytest.raises(ValueError, match='2 nonpositive'):
        plot.timeseries('snow.swe', ax=ax, kind=kind, nonpositive='raise')
    assert len(ax.lines) == 1


@pytest.mark.parametrize('options', [
    {'kind': 'invalid'}, {'yscale': 'bad'}, {'styles': {}}, {'ylabel': 'bad'},
    {'kind': 'point', 'linestyle': '-'}, {'kind': 'bar', 'marker': 'o'},
    {'kind': 'line', 'width': .5}, {'color': 'invalid-color'},
    {'cycle': 'month', 'window_days': 3}, {'cycle': 'day', 'window_days': True},
    {'kind': 'bar', 'yscale': 'log'}, {'kind': 'bar', 'yscale': 'log', 'bottom': 0},
    {'kind': 'bar', 'bottom': [1, 2]}, {'kind': 'bar', 'align': 'bad'},
    {'kind': 'bar', 'width': -1}, {'ylim': (-1, 5), 'yscale': 'log'},
    {'color': 'red', 'c': 'blue'}, {'bogus_property': 1},
])
def test_invalid_request_does_not_draw(monkeypatch, options):
    plot, _, _ = accessor(monkeypatch)
    fig, ax = plt.subplots()
    old = ax.plot([0, 1], [1, 2])[0]
    with pytest.raises((ValueError, TypeError, AttributeError)):
        plot.timeseries('snow.swe', ax=ax, **options)
    assert list(ax.lines) == [old]
    assert not ax.containers
    assert len(plt.get_fignums()) == 1


def test_validate_all_sources_before_drawing(monkeypatch):
    plot, source, data = accessor(monkeypatch)
    monkeypatch.setattr(plot, '_resolve', lambda _: [(source, data), (replace(source, units='cfs'), data)])
    with pytest.raises(ValueError, match='compatible display units'):
        plot.timeseries(['snow.swe', 'flow'])
    assert not plt.get_fignums()
    monkeypatch.setattr(plot, '_resolve', lambda _: [(source, data), (replace(source, index_kind='month'), data)])
    with pytest.raises(TypeError):
        plot.timeseries(['snow.swe', 'table'])
    assert not plt.get_fignums()


def test_preserve_shared_axes_rc_and_legend_opt_out(monkeypatch):
    plot, _, _ = accessor(monkeypatch)
    fig, (ax, other) = plt.subplots(2, sharex=True)
    ax.plot([pd.Timestamp('2024-01-01')], [1], label='existing')
    legend = ax.legend(loc='upper left', title='User legend', fontsize=8)
    other.set_ylabel('Other')
    positions = [a.get_position().bounds for a in fig.axes]
    plot.timeseries('snow.swe', ax=ax, legend=False)
    assert ax.get_legend() is legend
    plot.timeseries('snow.swe', ax=ax)
    assert ax.get_legend().get_title().get_text() == 'User legend'
    assert ax.get_legend().get_texts()[0].get_fontsize() == 8
    assert other.get_ylabel() == 'Other'
    assert other.get_shared_x_axes().joined(ax, other)
    assert [a.get_position().bounds for a in fig.axes] == positions


def test_real_run_sources_and_unchanged_outputs(nrkw1_model):
    run = nrkw1_model
    before = run.sacsnow_states['swe'].copy(deep=True)
    ax = run.plot.timeseries(['sacsnow_states.swe', 'forcings.map'], unit_system='english',
                            cycle='day', window_days=2, alpha=.5)
    assert len(ax.lines) == before.shape[1] * 2
    assert all('(in)' in line.get_label() for line in ax.lines)
    assert ax.get_ylabel() == ''
    pd.testing.assert_frame_equal(run.sacsnow_states['swe'], before)


def test_source_specific_defaults_and_series_columns(monkeypatch):
    data = pd.Series([1., 2., 3., 4.], index=pd.date_range('2024-01-01 06:00', periods=4, freq='6h'))
    flow = _Source('flow', lambda _: data, units='mm', label='flow',
                   temporal='interval_mean', timestamp='interval_end', reducer='mean',
                   style=(('color', 'red'), ('linestyle', '--')))
    total = replace(flow, identifier='rain', label='rain', reducer='sum', style=(('color', 'green'),))
    plot = PlotAccessor(SimpleNamespace(), 'test')
    monkeypatch.setattr(plot, '_resolve', lambda _: [(flow, data), (total, data)])
    ax = plot.timeseries(['flow', 'rain'], resample='day', columns=['unused'])
    assert ax.lines[0].get_ydata()[0] == 2.5
    assert ax.lines[1].get_ydata()[0] == 10
    assert ax.lines[0].get_color() == 'red'
    assert ax.lines[1].get_color() == 'green'
    assert ax.lines[0].get_linestyle() == '--'


def test_conversion_precedes_log_validation(monkeypatch):
    data = pd.DataFrame({'x': [-10., 0., 10.]}, index=pd.date_range('2024-01-01', periods=3))
    plot, _, _ = accessor(monkeypatch, values=data, units='degC')
    ax = plot.timeseries('snow.swe', yscale='log', unit_system='english', nonpositive='raise')
    np.testing.assert_allclose(ax.lines[0].get_ydata(), [14, 32, 50])
    assert ax.lines[0].get_label().endswith('(degF)')


def test_public_source_validation_without_figures():
    ev = evaluation()
    for sources in ('unknown', ev.data, ['observed', 'unknown']):
        with pytest.raises((TypeError, ValueError)):
            ev.plot.timeseries(sources)
        assert not plt.get_fignums()


def test_legend_anchor_preserved(monkeypatch):
    plot, _, _ = accessor(monkeypatch)
    _, ax = plt.subplots()
    ax.plot(pd.date_range('2024-01-01', periods=2), [1, 2], label='old')
    previous = ax.legend(loc='upper left', bbox_to_anchor=(1.1, 1), framealpha=.4)
    bounds = previous.get_bbox_to_anchor().bounds
    plot.timeseries('snow.swe', ax=ax)
    np.testing.assert_allclose(ax.get_legend().get_bbox_to_anchor().bounds, bounds)
    assert ax.get_legend().get_frame().get_alpha() == .4


def test_explicit_axes_settings(monkeypatch):
    plot, _, _ = accessor(monkeypatch)
    ax = plot.timeseries('snow.swe', title='New', xlim=('2024-01-01', '2024-01-03'),
                         ylim=(.5, 10), yscale='log')
    assert ax.get_title() == 'New'
    np.testing.assert_allclose(ax.get_xlim(), mdates.date2num(pd.to_datetime(['2024-01-01', '2024-01-03'])))
    assert ax.get_ylim() == (.5, 10)
    plot.timeseries('snow.swe', ax=ax, yscale='linear')
    assert ax.get_yscale() == 'linear'


def test_different_parent_types_share_axes_without_unit_tracking():
    from nwsrfs_py.adjustq import AdjustQ
    daily = pd.Series([10., 12., 14.], index=pd.date_range('2024-01-01', periods=3))
    original = daily.copy()
    adjust = AdjustQ(daily_flow=daily, dt_hours=6)
    ax = adjust.plot.timeseries('obs_daily', unit_system='metric')
    np.testing.assert_allclose(ax.lines[0].get_ydata(), daily * .028316846592)
    ev = evaluation()
    assert ev.plot.timeseries('observed', ax=ax, kind='point') is ax
    assert ax.lines[0].get_label() == 'obs_daily (cms)'
    assert ax.lines[1].get_label() == 'observed'
    assert ax.get_ylabel() == ''
    assert len(plt.get_fignums()) == 1
    pd.testing.assert_series_equal(daily, original)


@pytest.mark.parametrize('kind', ['line', 'point', 'bar'])
@pytest.mark.parametrize('resample', [None, 'day'])
def test_chronological_window_rendering_and_selection(monkeypatch, kind, resample):
    data = pd.DataFrame({'x': [1., 3., 5., 7.]}, index=pd.date_range('2023-09-29', periods=4))
    plot, _, _ = accessor(monkeypatch, values=data)
    ax = plot.timeseries('snow.swe', kind=kind, window_days=3, resample=resample,
                         water_year=2024)
    expected = [3, 5]
    if kind == 'bar':
        actual = [patch.get_height() for patch in ax.containers[0]]
        assert ax.containers[0][0].get_x() + ax.containers[0][0].get_width()/2 == mdates.date2num(pd.Timestamp('2023-10-01'))
    else:
        actual = ax.lines[0].get_ydata()
        assert pd.Timestamp(ax.lines[0].get_xdata()[0]) == pd.Timestamp('2023-10-01')
    np.testing.assert_allclose(actual, expected)
    assert ax.get_ylabel() == ''


@pytest.mark.parametrize('explicit', [False, True])
@pytest.mark.parametrize('bottom', [None, .1])
def test_log_bars_rejected_before_drawing(monkeypatch, explicit, bottom):
    plot, _, _ = accessor(monkeypatch)
    _, ax = plt.subplots()
    existing = ax.plot([1, 2], [1, 2])[0]
    options = {'yscale': 'log'} if explicit else {}
    if not explicit:
        ax.set_yscale('log')
    if bottom is not None:
        options['bottom'] = bottom
    original_scale = ax.get_yscale()
    with pytest.raises(ValueError, match='not supported for bar'):
        plot.timeseries('snow.swe', kind='bar', ax=ax, **options)
    assert list(ax.lines) == [existing]
    assert not ax.containers
    assert ax.get_yscale() == original_scale
    assert len(plt.get_fignums()) == 1
    assert plot.timeseries('snow.swe', kind='bar', ax=ax, yscale='linear') is ax
    assert ax.get_yscale() == 'linear'


def test_default_single_axes():
    ax = _single_axes()
    assert ax.figure.axes == [ax]
    assert len(plt.get_fignums()) == 1
    assert ax.get_ylabel() == ''
    assert not ax.lines


def test_default_flow_bias_layout():
    axes = _flow_bias_axes()
    flow, bias = axes['flow'], axes['bias']
    assert list(axes) == ['flow', 'bias']
    assert flow.figure is bias.figure
    assert len(plt.get_fignums()) == 1
    assert flow.figure.axes == [flow, bias]
    assert flow.get_shared_x_axes().joined(flow, bias)
    assert not flow.get_shared_y_axes().joined(flow, bias)
    assert flow.get_position().height / bias.get_position().height == pytest.approx(2)
    assert not flow.lines and not bias.lines


@pytest.mark.parametrize('shared', [False, True])
def test_supplied_mapping_identity_and_preserved_state(shared):
    fig, panels = plt.subplots(3, sharex=shared)
    flow, bias, unrelated = panels
    artists = [a.plot([1, 2], [3, 4])[0] for a in panels]
    for i, ax in enumerate(panels):
        ax.set_title(f'Panel {i}')
        ax.set_ylabel(f'Units {i}')
        ax.set_xlim(0, 10)
        ax.set_ylim(1, 100)
        ax.set_yscale('log')
    positions = [a.get_position().bounds for a in panels]
    limits = [(a.get_xlim(), a.get_ylim()) for a in panels]
    before_figures = plt.get_fignums()
    # The recipe may use a subset of a larger, even immutable, caller mapping.
    supplied = MappingProxyType({'bias': bias, 'flow': flow, 'other': unrelated})
    selected = _flow_bias_axes(axes=supplied)
    assert selected == {'flow': flow, 'bias': bias}
    assert selected['flow'] is flow and selected['bias'] is bias
    assert set(supplied) == {'flow', 'bias', 'other'}
    assert plt.get_fignums() == before_figures
    assert len(fig.axes) == 3
    assert [a.get_position().bounds for a in panels] == positions
    assert [(a.get_xlim(), a.get_ylim()) for a in panels] == limits
    assert flow.get_shared_x_axes().joined(flow, bias) == shared
    for i, ax in enumerate(panels):
        assert list(ax.lines) == [artists[i]]
        assert ax.get_title() == f'Panel {i}'
        assert ax.get_ylabel() == f'Units {i}'
        assert ax.get_yscale() == 'log'


def test_single_axes_does_not_create_siblings_or_clear():
    fig, axes = plt.subplot_mosaic([['left', 'right']], sharey=True)
    old = axes['left'].plot([0, 1], [1, 2])[0]
    assert _single_axes(axes['left']) is axes['left']
    assert list(axes['left'].lines) == [old]
    assert len(fig.axes) == 2 and len(plt.get_fignums()) == 1
    assert axes['left'].get_shared_y_axes().joined(axes['left'], axes['right'])


def test_invalid_selectors_before_creation():
    for call, error, message in (
        (lambda: _single_axes(ax='invalid'), TypeError, 'Axes'),
        (lambda: _single_axes(axes={}), ValueError, 'single-panel'),
        (lambda: _single_axes(ax='invalid', axes={}), ValueError, 'mutually exclusive'),
        (lambda: _flow_bias_axes(ax='invalid'), ValueError, 'multi-panel'),
        (lambda: _flow_bias_axes(ax='invalid', axes={}), ValueError, 'mutually exclusive'),
        (lambda: _flow_bias_axes(axes=[]), TypeError, 'mapping'),
        (lambda: _flow_bias_axes(axes={}), ValueError, 'flow, bias'),
        (lambda: _flow_bias_axes(axes={'flow': None}), ValueError, 'bias'),
        (lambda: _flow_bias_axes(axes={'flow': None, 'bias': None}), TypeError, 'flow'),
    ):
        with pytest.raises(error, match=message):
            call()
        assert not plt.get_fignums()


def test_invalid_mapping_preserves_existing_axes():
    fig, ax = plt.subplots()
    old = ax.plot([1, 2], [3, 4])[0]
    for supplied in ({'flow': ax}, {'flow': ax, 'bias': 'bad'}, {'flow': ax, 'bias': ax}):
        with pytest.raises((ValueError, TypeError)):
            _flow_bias_axes(axes=supplied)
        assert len(fig.axes) == 1
        assert list(ax.lines) == [old]
        assert len(plt.get_fignums()) == 1
    with pytest.raises(ValueError, match='mutually exclusive'):
        _flow_bias_axes(ax=ax, axes={'flow': ax})
    assert len(fig.axes) == 1


def test_custom_matplotlib_layout_with_timeseries():
    data = pd.DataFrame({'obs': [1., 2., 3.], 'sim': [2., 3., 4.]},
                        index=pd.date_range('2024-01-01', periods=3))
    evaluation = Evaluation(data, 'obs', 'sim')
    fig, axes = plt.subplot_mosaic([['flow', 'unused'], ['bias', 'unused']], sharex=True)
    selected = _flow_bias_axes(axes=axes)
    unused = axes['unused'].plot([0, 1], [5, 6])[0]
    assert evaluation.plot.timeseries('observed', ax=selected['flow']) is axes['flow']
    assert evaluation.plot.timeseries('simulated', ax=selected['bias']) is axes['bias']
    assert list(axes['unused'].lines) == [unused]
    assert len(fig.axes) == 3 and len(plt.get_fignums()) == 1
    assert not hasattr(evaluation.plot, 'panels')


def test_layout_module_import_is_lazy():
    subprocess.run([sys.executable, '-c', '''
import sys
import nwsrfs_py._plotting.layout
assert 'matplotlib' not in sys.modules
assert 'matplotlib.pyplot' not in sys.modules
'''], check=True)
