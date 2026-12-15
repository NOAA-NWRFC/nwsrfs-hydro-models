"""Agg contracts for private known-layout helpers; no recipe calculations."""
from types import MappingProxyType
import subprocess
import sys

import matplotlib
matplotlib.use('Agg')
import matplotlib.pyplot as plt
import pytest

from nwsrfs_py._plot_layout import _single_axes, _flow_bias_axes
from nwsrfs_py.performance import Evaluation
import pandas as pd


@pytest.fixture(autouse=True)
def close_figures():
    yield
    plt.close('all')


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
    rc = dict(matplotlib.rcParams)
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
    assert dict(matplotlib.rcParams) == rc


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
    assert not hasattr(evaluation.plot, 'monthly_performance')
    assert not hasattr(evaluation.plot, 'panels')


def test_layout_helpers_do_not_show_save_or_modify_rc(monkeypatch):
    from matplotlib.figure import Figure
    def forbidden(*args, **kwargs):
        raise AssertionError('unexpected show/save')
    monkeypatch.setattr(plt, 'show', forbidden)
    monkeypatch.setattr(Figure, 'savefig', forbidden)
    before = dict(matplotlib.rcParams)
    _single_axes()
    _flow_bias_axes()
    assert dict(matplotlib.rcParams) == before


def test_layout_module_import_is_lazy():
    subprocess.run([sys.executable, '-c', '''
import sys
import nwsrfs_py._plot_layout
assert 'matplotlib' not in sys.modules
assert 'matplotlib.pyplot' not in sys.modules
'''], check=True)
