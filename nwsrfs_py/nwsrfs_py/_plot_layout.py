"""Small private axes helpers for known recipes; no rendering or analysis."""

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
    required : tuple of str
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
        raise ValueError(f"axes is missing required panel keys: {', '.join(missing)}")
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
