"""Lookup recipe coordinates, destination preservation and opt-in KDE contracts."""
import matplotlib
matplotlib.use('Agg')
import matplotlib.pyplot as plt
import numpy as np
import pandas as pd
import pytest
from scipy.stats import gaussian_kde
from nwsrfs_py._plotting.curve_prepare import _lagk_curves, _zone_curves


@pytest.fixture(autouse=True)
def close_figures():
    yield
    plt.close('all')


def test_uh_coordinates_conversion_padding_and_inputs(nrkw1_model):
    run = nrkw1_model
    table = run.uh.copy(deep=True)
    zone = table.columns[0]
    ax = run.plot.unit_hydrograph(zone=zone, unit_system='metric')
    end = np.flatnonzero(table[zone].notna())[-1] + 1
    np.testing.assert_allclose(ax.lines[0].get_xdata(), table.index[:end])
    np.testing.assert_allclose(ax.lines[0].get_ydata(), table[zone].iloc[:end] * .028316846592 / 25.4)
    assert ax.get_xlabel() == 'Elapsed time (hours)'
    assert ax.get_ylabel() == 'Unit hydrograph (cms/mm)'
    pd.testing.assert_frame_equal(run.uh, table)
    source, _ = run.plot._resolve('uh')[0]
    padded = pd.DataFrame({'zone': [1., np.nan, 2., np.nan, np.nan]}, index=[0, 6, 12, 18, 24])
    prepared, _, _ = _zone_curves(source, padded, None, None)
    np.testing.assert_allclose(prepared['zone'][1], [1, np.nan, 2], equal_nan=True)
    assert len(prepared['zone'][0]) == 3


def test_shared_ordinates_uh_uses_actual_columns(wgcm8_model):
    run = wgcm8_model
    ax = run.plot.unit_hydrograph()
    assert len(ax.lines) == run.uh.shape[1] == 1
    np.testing.assert_allclose(ax.lines[0].get_ydata(), run.uh.iloc[:, 0].dropna())
    with pytest.raises(ValueError, match='Unknown zone'):
        run.plot.unit_hydrograph(zone='not-a-uh-zone')


def test_adc_fixed_coordinates_and_zone_mapping(nrkw1_model):
    run = nrkw1_model
    table = run.adc_table.copy(deep=True)
    zone = table.columns.get_level_values(-1)[0]
    ax = run.plot.adc(zone=zone)
    np.testing.assert_allclose(ax.lines[0].get_xdata(), table.iloc[:, 0])
    np.testing.assert_allclose(ax.lines[0].get_ydata(), table.index)
    assert 'AESC' in ax.get_xlabel() and 'SWE/AI' in ax.get_ylabel()
    pd.testing.assert_frame_equal(run.adc_table, table)


@pytest.mark.parametrize('recipe', ['adc', 'unit_hydrograph'])
def test_zone_facets_and_supplied_axes_identity(nrkw1_model, recipe):
    run = nrkw1_model
    zones = list(run.uh.columns if recipe == 'unit_hydrograph' else run.zone_names)
    fig, grid = plt.subplots(len(zones) + 1, sharex=True)
    supplied = dict(zip(zones, grid))
    for ax in grid:
        ax.set_xlabel('Caller x')
        ax.set_ylabel('Caller y')
        ax.set_title('Caller title')
        ax.plot([0, 1], [0, 1], label='old')
        ax.set_xlim(0, 100)
    positions = [a.get_position().bounds for a in grid]
    result = getattr(run.plot, recipe)(axes=supplied)
    assert all(result[z] is supplied[z] for z in zones)
    assert len(fig.axes) == len(zones) + 1 and len(plt.get_fignums()) == 1
    assert len(grid[-1].lines) == 1
    assert [a.get_position().bounds for a in grid] == positions
    for ax in grid:
        assert ax.get_xlabel() == 'Caller x' and ax.get_ylabel() == 'Caller y'
        assert ax.get_title() == 'Caller title' and ax.get_xlim() == (0, 100)
    with pytest.raises(ValueError, match='missing'):
        getattr(run.plot, recipe)(axes={zones[0]: grid[0]})
    before = len(grid[0].lines)
    with pytest.raises(ValueError, match='mutually exclusive'):
        getattr(run.plot, recipe)(ax=grid[0], axes=supplied)
    assert len(grid[0].lines) == before
    plt.close(fig)
    created = getattr(run.plot, recipe)(zone=zones, facets=True)
    assert list(created) == zones and len(plt.get_fignums()) == 1


def test_lagk_lookup_conversion_and_single_reach_axes(nrkw1_model):
    run = nrkw1_model
    reach = run.upflow_names[0]
    table = run.lagk_table[reach].copy(deep=True)
    result = run.plot.lagk(reach=reach, unit_system='metric')
    assert list(result) == ['lag', 'k']
    assert result['lag'].get_shared_y_axes().joined(result['lag'], result['k'])
    assert not result['lag'].get_shared_x_axes().joined(result['lag'], result['k'])
    for panel in ('lag', 'k'):
        np.testing.assert_allclose(result[panel].lines[0].get_xdata(), table[panel])
        np.testing.assert_allclose(result[panel].lines[0].get_ydata(), table.index * .028316846592)
        assert '(hours)' in result[panel].get_xlabel()
        assert result[panel].get_ylabel() == ''
    assert result['lag'].figure._supylabel.get_text() == 'Discharge (cms)'
    pd.testing.assert_frame_equal(run.lagk_table[reach], table)


def test_lagk_multiple_reaches_and_supplied_layout(nrkw1_model):
    run = nrkw1_model
    reaches = list(run.upflow_names[:2])
    keys = [(r, p) for r in reaches for p in ('lag', 'k')]
    fig, grid = plt.subplots(1, 5)
    supplied = dict(zip(keys, grid))
    supplied['extra'] = grid[-1]
    grid[-1].set_title('Untouched')
    result = run.plot.lagk(reach=reaches, axes=supplied)
    assert list(result) == keys
    assert all(result[k] is supplied[k] for k in keys)
    assert grid[-1].get_title() == 'Untouched' and not grid[-1].lines
    assert len(fig.axes) == 5 and len(plt.get_fignums()) == 1
    assert not grid[0].get_shared_y_axes().joined(grid[0], grid[1])
    with pytest.raises(ValueError, match='missing'):
        run.plot.lagk(reach=reaches, axes={keys[0]: grid[0]})
    with pytest.raises(ValueError, match='multi-panel'):
        run.plot.lagk(reach=reaches, ax=grid[0])


def test_density_opt_in_without_kde(nrkw1_model, monkeypatch):
    run = nrkw1_model
    plot = run.plot
    original = plot._resolve
    calls = []
    def resolve(names):
        calls.append(names)
        return original(names)
    def forbidden(*args, **kwargs):
        raise AssertionError('unrequested density')
    monkeypatch.setattr(plot, '_resolve', resolve)
    monkeypatch.setattr('nwsrfs_py._plotting.curve_prepare.gaussian_kde', forbidden)
    assert set(plot.lagk(reach=run.upflow_names[0])) == {'lag', 'k'}
    assert calls == [['lagk_table', 'upflow']]


def test_density_matches_scipy_and_conversion(nrkw1_model):
    run = nrkw1_model
    reach = run.upflow_names[0]
    flows = run.upflow[[reach]].iloc[:100].copy()
    start, stop = flows.index[[0, -1]]
    selection = slice(start, stop)
    native = run.plot.lagk(reach=reach, density=True, time_slice=selection)
    metric = run.plot.lagk(reach=reach, density=True, time_slice=selection, unit_system='metric')
    x, y = native['density'].lines[0].get_data()
    valid = flows[reach].dropna().to_numpy()
    assert len(y) == 256
    np.testing.assert_allclose(y, np.linspace(valid.min(), valid.max(), 256))
    np.testing.assert_allclose(x, gaussian_kde(valid)(y))
    mx, my = metric['density'].lines[0].get_data()
    np.testing.assert_allclose(my, y * .028316846592)
    np.testing.assert_allclose(mx, x / .028316846592, rtol=1e-10)
    assert metric['density'].get_xlabel() == 'Density (1/(cms))'
    assert native['density'].get_shared_y_axes().joined(native['lag'], native['density'])
    pd.testing.assert_frame_equal(run.upflow[[reach]].iloc[:100], flows)


@pytest.mark.parametrize('values', [[1., 1., 1.], [np.nan, 1., np.nan], [1., np.inf, 2.], [np.nan] * 3])
def test_density_failure_before_drawing(nrkw1_model, monkeypatch, values):
    plot = nrkw1_model.plot
    lookup = plot._resolve('lagk_table')[0]
    reach = nrkw1_model.upflow_names[0]
    flow_source, _ = plot._resolve('upflow')[0]
    flows = pd.DataFrame({reach: values}, index=pd.date_range('2024-01-01', periods=3))
    monkeypatch.setattr(plot, '_resolve', lambda _: [lookup, (flow_source, flows)])
    _, grid = plt.subplots(1, 3)
    with pytest.raises(ValueError, match=reach):
        plot.lagk(reach=reach, density=True, axes=dict(zip(('lag', 'k', 'density'), grid)))
    assert all(not a.lines for a in grid)
    assert len(plt.get_fignums()) == 1


def test_missing_sources_invalid_options_before_creation(snai1_model, sfln2_model, nrkw1_model):
    for call in (lambda: snai1_model.plot.unit_hydrograph(), lambda: snai1_model.plot.adc(),
                 lambda: sfln2_model.plot.lagk(), lambda: nrkw1_model.plot.adc(zone='missing'),
                 lambda: nrkw1_model.plot.lagk(reach='missing'),
                 lambda: nrkw1_model.plot.unit_hydrograph(marker='not-a-marker')):
        with pytest.raises((ValueError, TypeError)):
            call()
        assert not plt.get_fignums()


def test_requested_density_estimator_failure_is_explicit(nrkw1_model, monkeypatch):
    def fail(*args, **kwargs):
        raise np.linalg.LinAlgError('singular test covariance')
    monkeypatch.setattr('nwsrfs_py._plotting.curve_prepare.gaussian_kde', fail)
    reach = nrkw1_model.upflow_names[0]
    with pytest.raises(ValueError, match=f'{reach}.*density estimation failed'):
        nrkw1_model.plot.lagk(reach=reach, density=True)
    assert not plt.get_fignums()


def test_all_reaches_validate_before_any_drawing(nrkw1_model, monkeypatch):
    plot = nrkw1_model.plot
    lookup = plot._resolve('lagk_table')[0]
    descriptor, _ = plot._resolve('upflow')[0]
    first, second = nrkw1_model.upflow_names[:2]
    flows = pd.DataFrame({first: [1., 2., 4.], second: [3., 3., 3.]},
                         index=pd.date_range('2024-01-01', periods=3))
    monkeypatch.setattr(plot, '_resolve', lambda _: [lookup, (descriptor, flows)])
    with pytest.raises(ValueError, match=second):
        plot.lagk(reach=[first, second], density=True)
    assert not plt.get_fignums()


def test_density_missing_values_period_and_year_selection(nrkw1_model, monkeypatch):
    plot = nrkw1_model.plot
    lookup = plot._resolve('lagk_table')[0]
    descriptor, _ = plot._resolve('upflow')[0]
    reach = nrkw1_model.upflow_names[0]
    flows = pd.DataFrame({reach: [np.inf, 1., np.nan, 3., 99.]},
                         index=pd.to_datetime(['2023-09-30', '2023-10-01', '2024-02-29',
                                               '2024-09-30', '2024-10-01']))
    monkeypatch.setattr(plot, '_resolve', lambda _: [lookup, (descriptor, flows)])
    axes = plot.lagk(reach=reach, density=True, water_year=2024)
    x, y = axes['density'].lines[0].get_data()
    assert y[0] == 1 and y[-1] == 3
    np.testing.assert_allclose(x, gaussian_kde([1., 3.])(y))


def test_recipes_never_show_save_or_modify_global_style(nrkw1_model, monkeypatch):
    from matplotlib.figure import Figure
    def forbidden(*args, **kwargs):
        raise AssertionError('unexpected show/save')
    monkeypatch.setattr(plt, 'show', forbidden)
    monkeypatch.setattr(Figure, 'savefig', forbidden)
    before = dict(matplotlib.rcParams)
    nrkw1_model.plot.unit_hydrograph()
    nrkw1_model.plot.adc()
    nrkw1_model.plot.lagk(reach=nrkw1_model.upflow_names[0])
    assert dict(matplotlib.rcParams) == before


def test_uh_time_unit_is_not_supported(nrkw1_model):
    import inspect
    assert 'time_unit' not in inspect.signature(nrkw1_model.plot.unit_hydrograph).parameters
    with pytest.raises((AttributeError, TypeError)):
        nrkw1_model.plot.unit_hydrograph(time_unit='days')
    assert not plt.get_fignums()


def test_uh_facets_share_x_only_for_created_axes(nrkw1_model):
    run = nrkw1_model
    created = run.plot.unit_hydrograph(facets=True)
    first, second = list(created.values())[:2]
    assert first.get_shared_x_axes().joined(first, second)
    assert not first.get_shared_y_axes().joined(first, second)
    plt.close(first.figure)
    fig, panels = plt.subplots(2, 1, sharex=False)
    zones = list(run.uh.columns[:2])
    supplied = dict(zip(zones, panels))
    result = run.plot.unit_hydrograph(zone=zones, facets=True, axes=supplied)
    assert all(result[z] is supplied[z] for z in zones)
    assert not panels[0].get_shared_x_axes().joined(*panels)
    assert len(plt.get_fignums()) == 1 and len(fig.axes) == 2


def test_uh_facets_label_only_bottom_axis(nrkw1_model):
    created = nrkw1_model.plot.unit_hydrograph(facets=True)
    panels = list(created.values())
    assert all(ax.get_xlabel() == '' for ax in panels[:-1])
    assert panels[-1].get_xlabel() == 'Elapsed time (hours)'
    assert all(ax.get_ylabel() == '' for ax in panels)
    assert panels[0].figure._supylabel.get_text() == 'Unit hydrograph (cfs/in)'
    plt.close(panels[0].figure)
    _, grid = plt.subplots(2, 1, sharex=True)
    grid[0].set_xlabel('Caller-provided upper label')
    zones = list(nrkw1_model.uh.columns[:2])
    nrkw1_model.plot.unit_hydrograph(zone=zones, facets=True, axes=dict(zip(zones, grid)))
    assert grid[0].get_xlabel() == 'Caller-provided upper label'
    assert grid[1].get_xlabel() == 'Elapsed time (hours)'


def test_uh_shared_ylabel_and_caller_labels(nrkw1_model):
    created = nrkw1_model.plot.unit_hydrograph(facets=True, unit_system='metric')
    panels = list(created.values())
    assert panels[0].figure._supylabel.get_text() == 'Unit hydrograph (cms/mm)'
    assert all(ax.get_ylabel() == '' for ax in panels)
    assert not panels[0].get_shared_y_axes().joined(*panels[:2])
    plt.close(panels[0].figure)
    fig, grid = plt.subplots(3)
    fig.supylabel('Caller figure label')
    grid[0].set_ylabel('Caller panel label')
    zones = list(nrkw1_model.uh.columns[:2])
    nrkw1_model.plot.unit_hydrograph(facets=True, axes=dict(zip(zones, grid)))
    assert fig._supylabel.get_text() == 'Caller figure label'
    assert grid[0].get_ylabel() == 'Caller panel label'
    assert grid[-1].get_ylabel() == ''
    assert not grid[-1].lines


@pytest.mark.parametrize('recipe', ['unit_hydrograph', 'adc'])
def test_zone_colors_distinct_stable_and_overridable(nrkw1_model, recipe):
    from matplotlib.colors import to_rgba
    run = nrkw1_model
    method = getattr(run.plot, recipe)
    zones = list(run.uh.columns if recipe == 'unit_hydrograph' else run.zone_names)
    ax = method()
    colors = {zone: to_rgba(line.get_color()) for zone, line in zip(zones, ax.lines)}
    assert len(set(colors.values())) == len(zones)
    subset = method(zone=zones[-1])
    assert to_rgba(subset.lines[0].get_color()) == colors[zones[-1]]
    reversed_plot = method(zone=zones[::-1])
    assert [to_rgba(line.get_color()) for line in reversed_plot.lines] == [colors[z] for z in zones[::-1]]
    facets = method(facets=True)
    assert all(to_rgba(facets[z].lines[0].get_color()) == colors[z] for z in zones)
    override = method(c='purple')
    assert all(to_rgba(line.get_color()) == to_rgba('purple') for line in override.lines)


def test_reach_colors_are_stable_across_panels_and_selection(nrkw1_model):
    from matplotlib.colors import to_rgba
    run = nrkw1_model
    reaches = list(run.upflow_names)
    axes = run.plot.lagk()
    colors = {reach: to_rgba(axes[(reach, 'lag')].lines[0].get_color()) for reach in reaches}
    assert len(set(colors.values())) == len(reaches)
    assert all(to_rgba(axes[(r, 'k')].lines[0].get_color()) == colors[r] for r in reaches)
    single = run.plot.lagk(reach=reaches[-1], density=True,
                           time_slice=slice(run.upflow.index[0], run.upflow.index[99]))
    assert all(to_rgba(ax.lines[0].get_color()) == colors[reaches[-1]] for ax in single.values())
    override = run.plot.lagk(reach=reaches[-1], color='orange')
    assert all(to_rgba(ax.lines[0].get_color()) == to_rgba('orange') for ax in override.values())


def test_curve_palette_extends_without_repeating_colors():
    from nwsrfs_py.plots import _curve_colors
    before = dict(matplotlib.rcParams)
    colors = _curve_colors(list(range(30)))
    assert len(colors) == len(set(colors.values())) == 30
    assert dict(matplotlib.rcParams) == before


@pytest.mark.parametrize('option,value', [('orientation', 'swe_x'), ('unit_system', 'metric')])
def test_adc_removed_options_are_not_supported(nrkw1_model, option, value):
    import inspect
    assert option not in inspect.signature(nrkw1_model.plot.adc).parameters
    with pytest.raises((AttributeError, TypeError)):
        nrkw1_model.plot.adc(**{option: value})
    assert not plt.get_fignums()


def test_adc_facets_share_x_and_both_axis_labels(nrkw1_model):
    created = nrkw1_model.plot.adc(facets=True)
    panels = list(created.values())
    figure = panels[0].figure
    assert panels[0].get_shared_x_axes().joined(*panels[:2])
    assert not panels[0].get_shared_y_axes().joined(*panels[:2])
    assert all(ax.get_xlabel() == '' and ax.get_ylabel() == '' for ax in panels)
    assert figure._supxlabel.get_text() == 'Areal snow cover fraction (AESC)'
    assert figure._supylabel.get_text() == 'Normalized SWE (SWE/AI)'
    plt.close(figure)
    fig, grid = plt.subplots(3, sharex=False)
    fig.supxlabel('Caller shared x')
    fig.supylabel('Caller shared y')
    grid[0].set_xlabel('Caller panel x')
    grid[0].set_ylabel('Caller panel y')
    zones = list(nrkw1_model.zone_names[:2])
    result = nrkw1_model.plot.adc(facets=True, axes=dict(zip(zones, grid)))
    assert result[zones[0]] is grid[0]
    assert not grid[0].get_shared_x_axes().joined(*grid[:2])
    assert fig._supxlabel.get_text() == 'Caller shared x'
    assert fig._supylabel.get_text() == 'Caller shared y'
    assert grid[0].get_xlabel() == 'Caller panel x'
    assert grid[0].get_ylabel() == 'Caller panel y'
    assert not grid[-1].lines
    assert len(plt.get_fignums()) == 1


def test_lagk_time_unit_is_not_supported(nrkw1_model):
    import inspect
    assert 'time_unit' not in inspect.signature(nrkw1_model.plot.lagk).parameters
    with pytest.raises((AttributeError, TypeError)):
        nrkw1_model.plot.lagk(time_unit='days')
    assert not plt.get_fignums()


def test_lagk_default_layout_shares_x_within_columns(nrkw1_model):
    run = nrkw1_model
    first, second = run.upflow_names[:2]
    axes = run.plot.lagk(reach=[first, second])
    lag1, lag2 = axes[(first, 'lag')], axes[(second, 'lag')]
    k1, k2 = axes[(first, 'k')], axes[(second, 'k')]
    assert lag1.get_shared_x_axes().joined(lag1, lag2)
    assert k1.get_shared_x_axes().joined(k1, k2)
    assert not lag1.get_shared_x_axes().joined(lag1, k1)
    assert lag1.get_shared_y_axes().joined(lag1, k1)
    assert not lag1.get_shared_y_axes().joined(lag1, lag2)


@pytest.mark.parametrize('density', [False, True])
def test_lagk_layout_shared_y_label_and_bottom_x_labels(nrkw1_model, density):
    run = nrkw1_model
    first, second = run.upflow_names[:2]
    options = {'time_slice': slice(run.upflow.index[0], run.upflow.index[99])} if density else {}
    result = run.plot.lagk(reach=[first, second], density=density, **options)
    panels = ('lag', 'k', 'density') if density else ('lag', 'k')
    assert all(ax.get_ylabel() == '' for ax in result.values())
    assert result[(first, 'lag')].figure._supylabel.get_text() == 'Discharge (cfs)'
    for panel in panels:
        assert result[(first, panel)].get_xlabel() == ''
        expected = 'Density (1/(cfs))' if panel == 'density' else ('Lag (hours)' if panel == 'lag' else 'K (hours)')
        assert result[(second, panel)].get_xlabel() == expected


def test_lagk_supplied_labels_are_preserved(nrkw1_model):
    run = nrkw1_model
    reaches = list(run.upflow_names[:2])
    fig, grid = plt.subplots(2, 2)
    fig.supylabel('Caller figure label')
    supplied = {(r, p): grid[i, j] for i, r in enumerate(reaches) for j, p in enumerate(('lag', 'k'))}
    for ax in grid.ravel():
        ax.set_xlabel('Caller x')
        ax.set_ylabel('Caller y')
    result = run.plot.lagk(reach=reaches, axes=supplied)
    assert all(ax.get_xlabel() == 'Caller x' and ax.get_ylabel() == 'Caller y' for ax in result.values())
    assert fig._supylabel.get_text() == 'Caller figure label'
    assert len(plt.get_fignums()) == 1


def test_flow_quantiles_use_each_selected_reach_and_period(nrkw1_model, monkeypatch):
    plot = nrkw1_model.plot
    lookup = plot._resolve('lagk_table')[0]
    descriptor, _ = plot._resolve('upflow')[0]
    first, second, unselected = nrkw1_model.upflow_names
    flows = pd.DataFrame({first: [999., 0., 10., 20., np.nan],
                          second: [999., 30., 40., 50., 999.], unselected: [99999.] * 5},
                         index=pd.date_range('2024-01-01', periods=5))
    original = flows.copy(deep=True)
    monkeypatch.setattr(plot, '_resolve', lambda _: [lookup, (descriptor, flows)])
    result = plot.lagk(reach=[first, second], flow_quantiles=(.1, .9),
                       time_slice=slice('2024-01-02', '2024-01-04'))
    expected = {first: (2, 18), second: (32, 48)}
    assert all(ax.get_ylim() == pytest.approx(expected[r]) for (r, _), ax in result.items())
    metric = plot.lagk(reach=[first, second], flow_quantiles=(.1, .9), unit_system='metric',
                       time_slice=slice('2024-01-02', '2024-01-04'))
    assert all(ax.get_ylim() == pytest.approx(np.array(expected[r]) * .028316846592)
               for (r, _), ax in metric.items())
    default = plot.lagk(reach=first, time_slice=slice('2024-01-02', '2024-01-04'))
    assert all(ax.get_ylim() == (0, 20) for ax in default.values())
    pd.testing.assert_frame_equal(flows, original)


@pytest.mark.parametrize('quantiles', [(1, 0), (0, 0), (-.1, 1), (0, 1.1),
                                       (0,), (0, .5, 1), (np.nan, 1), (0, np.inf),
                                       ('0', '1'), (False, True)])
def test_invalid_flow_quantiles_do_not_draw(nrkw1_model, quantiles):
    with pytest.raises(ValueError, match='flow_quantiles'):
        nrkw1_model.plot.lagk(flow_quantiles=quantiles)
    assert not plt.get_fignums()


def test_reach_flow_limits_apply_to_supplied_axes_and_density(nrkw1_model):
    run = nrkw1_model
    reaches = list(run.upflow_names[:2])
    fig, grid = plt.subplots(2, 3)
    supplied = {(r, p): grid[i, j] for i, r in enumerate(reaches) for j, p in enumerate(('lag', 'k', 'density'))}
    for ax in grid.ravel():
        ax.set_ylim(-1, 1)
    selected = run.upflow.iloc[:100][reaches]
    expected = {r: np.nanquantile(selected[r], [.1, .9]) for r in reaches}
    result = run.plot.lagk(reach=reaches, density=True, axes=supplied, flow_quantiles=[.1, .9],
                           time_slice=slice(selected.index[0], selected.index[-1]))
    assert all(ax.get_ylim() == pytest.approx(expected[r]) for (r, _), ax in result.items())
    assert all(result[key] is supplied[key] for key in supplied)
    assert len(fig.axes) == 6 and len(plt.get_fignums()) == 1


@pytest.mark.parametrize('values', [[np.nan] * 3, [2., 2., 2.]])
def test_missing_or_degenerate_flow_limits_fail_before_drawing(nrkw1_model, monkeypatch, values):
    plot = nrkw1_model.plot
    lookup = plot._resolve('lagk_table')[0]
    descriptor, _ = plot._resolve('upflow')[0]
    reach = nrkw1_model.upflow_names[0]
    flows = pd.DataFrame({reach: values}, index=pd.date_range('2024-01-01', periods=3))
    monkeypatch.setattr(plot, '_resolve', lambda _: [lookup, (descriptor, flows)])
    with pytest.raises(ValueError, match='flow_quantiles'):
        plot.lagk(reach=reach)
    assert not plt.get_fignums()


def test_lagk_rejects_cross_reach_shared_axes_with_different_limits(nrkw1_model):
    first, second = nrkw1_model.upflow_names[:2]
    _, grid = plt.subplots(2, 2, sharey=True)
    supplied = {(reach, panel): grid[i, j]
                for i, reach in enumerate((first, second))
                for j, panel in enumerate(('lag', 'k'))}
    with pytest.raises(ValueError, match='sharing y require equal reach limits'):
        nrkw1_model.plot.lagk(reach=[first, second], axes=supplied)
    assert all(not ax.lines for ax in supplied.values())
