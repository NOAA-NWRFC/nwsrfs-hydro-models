"""Resolve Matplotlib axes for the supported plot layouts.

Validate caller-supplied axes or create default layouts for forcing,
lookup curves, zone stacks, and evaluation scatter, flow/bias, rolling
performance, and volume panels. Return the actual Axes for drawing.
"""

from collections.abc import Mapping


def _single_axes(ax=None, *, axes=None):
    """Return a single-panel destination, creating one only when omitted.

    Parameters
    ----------
    ax : matplotlib.axes.Axes or None
        Caller-owned destination. None creates one axes using Matplotlib defaults.
    axes : object, optional
        Unsupported for single-panel plots; accepted here only to diagnose
        accidental multi-panel input or conflicting selectors before drawing.

    Returns
    -------
    matplotlib.axes.Axes
        The supplied axes unchanged, or one newly created axes. No sibling axes,
        sharing changes, clearing, showing, or saving is performed.
    """
    if ax is not None and axes is not None:
        raise ValueError("ax and axes are mutually exclusive")
    if axes is not None:
        raise ValueError("single-panel plots accept ax, not axes")
    from matplotlib.axes import Axes
    if ax is not None:
        if not isinstance(ax, Axes):
            raise TypeError("ax must be a Matplotlib Axes")
        return ax
    import matplotlib.pyplot as plt
    return plt.subplots()[1]


def _validate_axes(axes, required, *, ax=None):
    """Validate destinations for a known multi-panel recipe without creating axes.

    Parameters
    ----------
    axes : collections.abc.Mapping or None
        Caller-owned mapping from required panel names to Axes. Extra keys are
        ignored so a recipe can occupy part of a larger caller-owned layout.
    required : tuple of hashable keys
        Recipe-owned panel keys in return order, not a public layout specification.
    ax : object, optional
        Unsupported single-panel destination; detects misuse or conflicting inputs.

    Returns
    -------
    dict or None
        Required keys mapped to the original, distinct Axes objects, or None
        when destinations were omitted. The supplied mapping and axes are unchanged.
    """
    if ax is not None and axes is not None:
        raise ValueError("ax and axes are mutually exclusive")
    if ax is not None:
        raise ValueError("multi-panel recipes require an axes mapping, not ax")
    if axes is None:
        return None
    if not isinstance(axes, Mapping):
        raise TypeError("axes must be a mapping from required panel keys to Axes")
    missing = [key for key in required if key not in axes]
    if missing:
        raise ValueError(f"axes is missing required panel keys: {', '.join(map(str, missing))}")
    from matplotlib.axes import Axes
    selected = {key: axes[key] for key in required}
    for key, value in selected.items():
        if not isinstance(value, Axes):
            raise TypeError(f"axes[{key!r}] must be a Matplotlib Axes")
    if len({id(value) for value in selected.values()}) != len(selected):
        raise ValueError("required panels must use distinct Axes objects")
    return selected


def _flow_bias_axes(*, axes=None, ax=None):
    """Return the known flow/bias layout for monthly or annual performance recipes.

    Parameters
    ----------
    axes : collections.abc.Mapping or None
        Supplied axes under the stable keys 'flow' and 'bias'. None creates the
        default layout only after selector validation succeeds.
    ax : object, optional
        Unsupported here; a two-panel recipe requires axes rather than ax.

    Returns
    -------
    dict of str to matplotlib.axes.Axes
        Keys 'flow' and 'bias', preserving supplied axes identities and settings.
        The default is two vertical panels sharing x, with independent y and
        height ratios 2:1. Supplied layouts/sharing are never changed.
    """
    selected = _validate_axes(axes, ("flow", "bias"), ax=ax)
    if selected is not None:
        return selected
    import matplotlib.pyplot as plt
    _, panels = plt.subplots(2, 1, sharex=True, height_ratios=(2, 1))
    return {"flow": panels[0], "bias": panels[1]}


def _rolling_axes(metrics, *, axes=None, ax=None):
    """Resolve a flow panel and one panel for each rolling metric.

    Parameters
    ----------
    metrics : sequence of str
        Validated Evaluation metric names in requested order.
    axes : mapping, optional
        Destinations keyed by 'flow' and each selected metric. Omission
        creates a vertical stack sharing x with independent y axes.
    ax : object, optional
        Single-panel selector, rejected for this multi-panel recipe.

    Returns
    -------
    dict of str to matplotlib.axes.Axes
        The flow panel followed by the metric panels, preserving the
        identities of any supplied Axes.
    """
    keys = ("flow", *metrics)
    selected = _validate_axes(axes, keys, ax=ax)
    if selected is not None:
        return selected
    import matplotlib.pyplot as plt

    _, panels = plt.subplots(
        len(keys), 1, sharex=True, height_ratios=[2] + [1] * len(metrics),
        figsize=(8, 3 + len(metrics)), layout="constrained",
    )
    return dict(zip(keys, panels))


def _cumulative_axes(*, axes=None, ax=None):
    """Resolve the cumulative volume and signed error panels.

    Parameters
    ----------
    axes : mapping, optional
        Supplied destinations under the volume and error keys. Omission
        creates vertically stacked panels sharing dates with a 2:1 height ratio.
    ax : object, optional
        Single-panel selector, rejected for this two-panel recipe.

    Returns
    -------
    dict of str to matplotlib.axes.Axes
        The volume and error destinations, retaining any supplied Axes.
    """
    keys = ("volume", "error")
    selected = _validate_axes(axes, keys, ax=ax)
    if selected is not None:
        return selected
    import matplotlib.pyplot as plt

    _, panels = plt.subplots(2, 1, sharex=True, height_ratios=(2, 1), layout="constrained")
    return dict(zip(keys, panels))


def _scatter_axes(mode, *, ax=None, axes=None):
    """Resolve single or paired/ordered scatter destinations.

    Parameters
    ----------
    mode : {"paired", "ordered", "both"}
        Validated scatter mode.
    ax : matplotlib.axes.Axes, optional
        Supplied destination for a single panel.
    axes : mapping, optional
        Supplied destinations for both panels under paired and ordered keys.

    Returns
    -------
    dict of str to matplotlib.axes.Axes
        Panel keys mapped to the supplied Axes or new Axes. A new two-panel
        figure places the panels side by side and shares both scales.
    """
    if mode != "both":
        return {mode: _single_axes(ax, axes=axes)}
    keys = ("paired", "ordered")
    selected = _validate_axes(axes, keys, ax=ax)
    if selected is not None:
        return selected
    import matplotlib.pyplot as plt

    _, panels = plt.subplots(1, 2, sharex=True, sharey=True, figsize=(9, 4),
                             layout="constrained")
    return dict(zip(keys, panels))


def _forcing_axes(fields, *, axes=None, ax=None):
    """Resolve the forcing comparison panels in requested field order.

    Parameters
    ----------
    fields : sequence of str
        Selected forcing keys (``map``, ``mat``, ``pet``, or ``ptps``) in panel order.
    axes : mapping, optional
        Supplied axes keyed by each selected forcing field. Extra keys are ignored.
    ax : matplotlib.axes.Axes, optional
        Destination when exactly one field was selected. Mutually exclusive with ``axes``.

    Returns
    -------
    dict of str to matplotlib.axes.Axes
        Selected keys mapped to the supplied Axes or to new Axes. Newly
        created vertical panels share the month axis.
    """
    if len(fields) == 1 and axes is None:
        return {fields[0]: _single_axes(ax)}
    selected = _validate_axes(axes, fields, ax=ax)
    if selected is not None:
        return selected
    import matplotlib.pyplot as plt
    _, panels = plt.subplots(len(fields), 1, sharex=True, squeeze=False,
                             figsize=(7, 2.35 * len(fields)), layout="constrained")
    return dict(zip(fields, panels[:, 0]))


def _zone_curve_axes(zones, *, ax=None, axes=None, facets=False, sharex=False):
    """Return overlay or per-zone destinations for UH/ADC, preserving supplied axes.

    Parameters
    ----------
    zones : sequence
        Validated selected zone names, defining required facet keys and row order.
    ax, axes : Axes or mapping, optional
        Overlay destination or per-zone destinations; mutually exclusive.
    facets : bool, default False
        Request separate zone panels. A supplied axes mapping also enables facets.
    sharex : bool, default False
        Share x only when creating new facet panels; supplied axes are unchanged.

    Returns
    -------
    tuple
        Destination mapping and whether it is faceted. Overlay uses the None key;
        facets use selected zone names. No figure is created on invalid input.
    """
    if not isinstance(facets, bool):
        raise TypeError('facets must be bool')
    faceted = facets or axes is not None
    if not faceted:
        return {None: _single_axes(ax)}, False
    selected = _validate_axes(axes, tuple(zones), ax=ax)
    if selected is not None:
        return selected, True
    import matplotlib.pyplot as plt
    _, panels = plt.subplots(len(zones), 1, squeeze=False, sharex=sharex)
    return {zone: panels[i, 0] for i, zone in enumerate(zones)}, True


def _lagk_axes(reaches, *, density=False, ax=None, axes=None):
    """Return fixed lag/K/(density) columns, one row per selected reach.

    Single-reach mappings use panel names; multi-reach mappings use (reach, panel)
    tuples. New axes share x within each panel column and discharge y within
    each reach row; supplied sharing is untouched.

    Parameters
    ----------
    reaches : sequence
        Validated selected reach names in row order.
    density : bool, default False
        Include the third density column when requested by the recipe.
    ax : object, optional
        Rejected single-panel selector, used only to diagnose incompatible inputs.
    axes : mapping, optional
        Supplied destinations using panel or (reach, panel) keys.

    Returns
    -------
    dict
        Required keys mapped to original or newly created Axes objects.
    """
    panels = ('lag', 'k', 'density') if density else ('lag', 'k')
    keys = tuple(panel if len(reaches) == 1 else (reach, panel)
                 for reach in reaches for panel in panels)
    selected = _validate_axes(axes, keys, ax=ax)
    if selected is not None:
        return selected
    import matplotlib.pyplot as plt
    _, grid = plt.subplots(len(reaches), len(panels), sharex='col', sharey='row', squeeze=False)
    return {key: panel for key, panel in zip(keys, grid.ravel())}
