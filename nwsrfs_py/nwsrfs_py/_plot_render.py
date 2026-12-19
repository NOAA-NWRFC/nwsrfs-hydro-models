"""Render prepared curves and comparisons with Matplotlib.

Draw zone curves and stacks, forcing climatologies, AdjustQ hydrographs, and
evaluation comparison and rolling performance panels. Share style validation,
axis labels, and legends.
"""


def _legend(ax):
    """Update the legend in place, retaining distinct full labels.

    Parameters
    ----------
    ax : matplotlib.axes.Axes
        Axes whose labeled artists and existing legend entries are combined.
        The first handle found for each full label is retained.

    Returns
    -------
    None
    """
    handles, labels = ax.get_legend_handles_labels()
    previous = ax.get_legend()
    options = {}
    if previous is not None:
        # Include caller-created proxy entries as well as labeled axes artists.
        handles = list(previous.legend_handles) + handles
        labels = [text.get_text() for text in previous.get_texts()] + labels
        options = {"loc": previous._loc, "title": previous.get_title().get_text(),
                   "title_fontproperties": previous.get_title().get_fontproperties(),
                   "frameon": previous.get_frame_on(), "ncols": previous._ncols}
        if previous.get_texts():
            options["prop"] = previous.get_texts()[0].get_fontproperties()
        frame = previous.get_frame()
        options.update(framealpha=frame.get_alpha(), facecolor=frame.get_facecolor(),
                       edgecolor=frame.get_edgecolor(),
                       markerscale=previous.markerscale, numpoints=previous.numpoints,
                       scatterpoints=previous.scatterpoints,
                       borderpad=previous.borderpad, labelspacing=previous.labelspacing,
                       handlelength=previous.handlelength, handleheight=previous.handleheight,
                       handletextpad=previous.handletextpad,
                       borderaxespad=previous.borderaxespad,
                       columnspacing=previous.columnspacing)
        if previous._bbox_to_anchor is not None:
            from matplotlib.transforms import IdentityTransform
            options.update(bbox_to_anchor=previous.get_bbox_to_anchor(),
                           bbox_transform=IdentityTransform())
    unique = {}
    for handle, label in zip(handles, labels):
        if label and not label.startswith("_"):
            unique.setdefault(label, handle)
    if unique:
        ax.legend(list(unique.values()), list(unique), **options)


def _curve_style(source, overrides, *, defaults=None):
    """Combine line styles and validate them on an unattached artist.

    Parameters
    ----------
    source : _Source
        Descriptor providing default line properties.
    overrides : dict
        Caller-supplied Matplotlib Line2D properties, including aliases.
    defaults : dict, optional
        Recipe-specific defaults layered over the registered source style.

    Returns
    -------
    dict
        Matplotlib line properties. Caller overrides take precedence over
        recipe defaults, which take precedence over registered source defaults.
    """
    from matplotlib.lines import Line2D
    from matplotlib.cbook import normalize_kwargs
    properties = {**dict(source.style), **(defaults or {}), **normalize_kwargs(overrides, Line2D)}
    if any(k in properties for k in ('label', 'axes', 'figure', 'data')):
        raise ValueError('recipe labels and destinations are supplied by the recipe')
    Line2D([], [], **properties)
    return properties


def _draw_comparison(ax, lines, ylabel):
    """Draw validated comparison lines and update the legend.

    Parameters
    ----------
    ax : matplotlib.axes.Axes
        Destination for the comparison.
    lines : iterable of tuple
        Prepared (x, y, legend label, line properties) entries in drawing order.
    ylabel : str
        Label for the plotted quantity, applied when the y-axis label is blank.

    Returns
    -------
    matplotlib.axes.Axes
        The supplied Axes with the comparison lines added.
    """
    for x, y, label, properties in lines:
        ax.plot(x, y, label=label, **properties)
    _curve_labels(ax, None, ylabel)
    _legend(ax)
    return ax


def _draw_rolling_performance(axes, coordinates, lines, scores, *,
                              flow_label, window_days, rolling_mode, created):
    """Render rolling window means and unmodified scores as lines.

    Parameters
    ----------
    axes : dict of str to matplotlib.axes.Axes
        Flow destination followed by one destination per score column.
    coordinates : pandas.DatetimeIndex
        Artificial water-year dates for seasonal anchors or actual dates
        for chronological anchors.
    lines : iterable of tuple
        Prepared (x, y, legend label, line properties) entries for the flow panel.
    scores : pandas.DataFrame
        Direct Evaluation scores, in the requested metric order.
    flow_label : str
        Flow axis label including known display units.
    window_days : int
        Reported trailing width, including the anchor day.
    rolling_mode : {"seasonal", "chronological"}
        Calendar mode used for the title and date labels.
    created : bool
        Whether the date formatter and limits can be set on the default axes.

    Returns
    -------
    dict of str to matplotlib.axes.Axes
        The destinations used for drawing.
    """
    flow = _draw_comparison(axes["flow"], lines, flow_label)
    if not flow.get_title():
        flow.set_title(f"{window_days}-day backward {rolling_mode} windows")
    labels = {"pbias": "PBIAS (%)", "nse": "NSE", "r2": "R²", "kge": "KGE"}
    colors = _curve_colors(scores.columns, exclude=("tab:blue",))
    for name in scores:
        axes[name].plot(coordinates, scores[name], color=colors[name])
        _curve_labels(axes[name], None, labels.get(name, name))
    bottom = axes[scores.columns[-1]]
    seasonal = rolling_mode == "seasonal"
    _curve_labels(bottom, "Seasonal window end (month/day)" if seasonal else "Window end date", None)
    if created and seasonal:
        from matplotlib.dates import DateFormatter, MonthLocator

        bottom.xaxis.set_major_locator(MonthLocator())
        bottom.xaxis.set_major_formatter(DateFormatter("%b"))
        bottom.set_xlim(coordinates[0], coordinates[-1])
    return axes


def _draw_flow_bias(axes, coordinates, lines, bias, *, flow_label, monthly, created):
    """Render paired flow means and the supplied signed bias by period.

    Parameters
    ----------
    axes : dict of str to matplotlib.axes.Axes
        Flow and bias destinations.
    coordinates : pandas.Index
        Artificial water-year dates for months or integer ending water years.
    lines : iterable of tuple
        Prepared (x, y, label, properties) entries for the flow panel.
    bias : pandas.Series
        Supplied percent bias in coordinate order. Missing values leave gaps.
    flow_label : str
        Flow axis label including known display units.
    monthly : bool
        Whether to use seasonal calendar coordinates and month labels.
    created : bool
        Whether these are new default axes. Caller locators and limits are
        preserved on supplied axes.

    Returns
    -------
    dict of str to matplotlib.axes.Axes
        The flow and bias axes used for drawing.
    """
    from matplotlib.dates import DateFormatter, MonthLocator
    from matplotlib.ticker import MaxNLocator
    from pandas import Timedelta

    target = axes["bias"]
    if target.get_yscale() == "log":
        raise ValueError("the signed bias panel requires a scale that includes zero")
    _draw_comparison(axes["flow"], lines, flow_label)
    valid = bias.notna()
    target.bar(coordinates[valid], bias[valid], width=20 if monthly else 0.7, color="tab:blue")
    target.axhline(0, color="0.4", linewidth=0.8)
    _curve_labels(target, "Month" if monthly else "Water year", "PBIAS (%)")
    if created and monthly:
        target.xaxis.set_major_locator(MonthLocator())
        target.xaxis.set_major_formatter(DateFormatter("%b"))
        target.set_xlim(coordinates[0] - Timedelta(days=14), coordinates[-1] + Timedelta(days=14))
    if created and not monthly:
        target.xaxis.set_major_locator(MaxNLocator(integer=True))
        if len(coordinates):
            target.set_xlim(coordinates[0] - 0.5, coordinates[-1] + 0.5)
    return axes


def _scatter_limits(destinations, pairs):
    """Choose one linear interval for all axes of the scatter comparison.

    Parameters
    ----------
    destinations : mapping
        Comparison panel keys mapped to their Matplotlib Axes.
    pairs : numpy.ndarray
        Complete observed and simulated values in display units.

    Returns
    -------
    tuple of float
        Matched limits, using mutually consistent fixed limits when supplied
        or including both the selected values and existing data extents.
    """
    import numpy as np

    bounds = [pairs.min(), pairs.max()]
    fixed = []
    directions = set()
    for ax in destinations.values():
        if ax.get_xscale() != "linear" or ax.get_yscale() != "linear":
            raise ValueError("evaluation scatter requires linear axes")
        directions.update((ax.xaxis_inverted(), ax.yaxis_inverted()))
        if not ax.get_autoscalex_on():
            fixed.append(ax.get_xlim())
        if not ax.get_autoscaley_on():
            fixed.append(ax.get_ylim())
        for interval in (ax.dataLim.intervalx, ax.dataLim.intervaly):
            if np.isfinite(interval).all():
                bounds.extend(interval)
    if fixed:
        if any(limits != fixed[0] for limits in fixed[1:]):
            raise ValueError("supplied scatter axes must have matching fixed limits")
        return fixed[0]
    if len(directions) > 1:
        raise ValueError("supplied scatter axes must have matching axis directions")
    lower, upper = float(min(bounds)), float(max(bounds))
    pad = 0.05 * max(abs(lower), 1.0) if lower == upper else 0.04 * upper - 0.04 * lower
    finite_limit = np.finfo(float).max
    limits = max(-finite_limit, lower - pad), min(finite_limit, upper + pad)
    return limits[::-1] if True in directions else limits


def _draw_scatter(ax, points, *, mode, limits, unit, style, annotation=None, created=False):
    """Draw one evaluation scatter panel with a 1:1 reference line.

    Parameters
    ----------
    ax : matplotlib.axes.Axes
        Destination for the panel.
    points : numpy.ndarray
        Observed and simulated coordinates, either matched or independently sorted.
    mode : {"paired", "ordered"}
        Panel identity used for default axis labels and title.
    limits : tuple of float
        Matched limits for both dimensions and endpoints of the reference line.
    unit : str or None
        Known common display unit.
    style : dict
        Matplotlib marker properties for the scatter points.
    annotation : str, optional
        Text containing metrics from the paired sample.
    created : bool, default False
        Whether to set an equal aspect ratio on a newly created axes.

    Returns
    -------
    matplotlib.axes.Axes
        The destination with the scatter and reference line added.
    """
    ax.scatter(points[:, 0], points[:, 1], **style)
    ax.plot(limits, limits, color="0.35", linestyle="--", linewidth=1, zorder=1)
    ax.set_xlim(limits, auto=None)
    ax.set_ylim(limits, auto=None)
    if created:
        ax.set_aspect("equal", adjustable="box")
    ordered = mode == "ordered"
    observed = "Ordered observed" if ordered else "Observed"
    simulated = "Ordered simulated" if ordered else "Simulated"
    suffix = f" ({unit})" if unit not in (None, "1", "") else ""
    _curve_labels(ax, observed + suffix, simulated + suffix)
    if not ax.get_title():
        ax.set_title("Ordered distributional comparison" if ordered else "Paired comparison")
    if annotation:
        ax.text(0.04, 0.96, annotation, transform=ax.transAxes, va="top",
                bbox={"facecolor": ax.get_facecolor(), "edgecolor": "none", "alpha": 0.85})
    return ax


def _draw_zone_stacks(stacks, ylabel, *, seasonal, ax=None, axes=None, colors=None):
    """Draw one zero-baseline area stack per zone.

    Parameters
    ----------
    stacks : dict of str to pandas.DataFrame
        Zone to display values, with datetime coordinates and layer labels
        as columns. Missing values leave gaps in the stack.
    ylabel : str
        Quantity and units for an unlabeled y-axis.
    seasonal : bool
        Label newly created seasonal axes with month abbreviations.
    ax : matplotlib.axes.Axes, optional
        Destination when one zone was selected.
    axes : mapping, optional
        Caller-owned destinations keyed by zone. Mutually exclusive with ax.
    colors : sequence, optional
        Matplotlib colors in layer order. Omission assigns colors by layer.

    Returns
    -------
    matplotlib.axes.Axes or dict
        The single destination, or selected zone keys mapped to their Axes
        when multiple zones or an axes mapping were supplied.
    """
    from matplotlib.dates import DateFormatter, MonthLocator

    from ._plot_layout import _zone_curve_axes

    destinations, faceted = _zone_curve_axes(
        list(stacks), ax=ax, axes=axes, facets=len(stacks) > 1, sharex=True)
    created = ax is None and axes is None
    if colors is None:
        colors = list(_curve_colors(next(iter(stacks.values())).columns).values())
    for zone, values in stacks.items():
        target = destinations[zone if faceted else None]
        target.stackplot(values.index, values.to_numpy().T, labels=list(values), colors=colors)
        _curve_labels(target, None, ylabel)
        if not target.get_title():
            target.set_title(str(zone))
        if seasonal and created:
            target.margins(x=0)
            target.xaxis.set_major_locator(MonthLocator())
            target.xaxis.set_major_formatter(DateFormatter("%b"))
        if not created:
            _legend(target)
    if created:
        first = next(iter(destinations.values()))
        figure = first.figure
        figure.set_size_inches(figure.get_figwidth() + 2.5, figure.get_figheight())
        figure.set_layout_engine("constrained")
        handles, labels = first.get_legend_handles_labels()
        figure.legend(handles, labels, loc="outside right center")
    return destinations if faceted else destinations[None]


def _curve_labels(ax, xlabel, ylabel):
    """Fill in blank axis labels in place.

    Parameters
    ----------
    ax : matplotlib.axes.Axes
        Destination for the labels.
    xlabel, ylabel : str or None
        Default text for the corresponding axis. None leaves that label alone.

    Returns
    -------
    None
    """
    if xlabel is not None and not ax.get_xlabel():
        ax.set_xlabel(xlabel)
    if ylabel is not None and not ax.get_ylabel():
        ax.set_ylabel(ylabel)


def _curve_colors(identities, *, exclude=()):
    """Assign distinct colors in the given order.

    Start with the active Matplotlib color cycle; extend it with unique hues for
    larger inventories. Read styles without changing global rcParams.

    Parameters
    ----------
    identities : sequence
        Keys in the order in which colors should be assigned.
    exclude : sequence of color specifications, optional
        Colors reserved for other series.

    Returns
    -------
    dict
        Mapping from keys to RGBA color tuples.
    """
    from matplotlib import rcParams
    from matplotlib.colors import to_rgba, hsv_to_rgb
    reserved = {to_rgba(color) for color in exclude}
    cycle = rcParams['axes.prop_cycle'].by_key().get('color', [])
    palette = [color for color in dict.fromkeys(map(to_rgba, cycle)) if color not in reserved]
    index = 0
    while len(palette) < len(identities):
        color = (*hsv_to_rgb(((index * .61803398875) % 1, .65, .8)), 1.)
        if color not in palette and color not in reserved:
            palette.append(color)
        index += 1
    return dict(zip(identities, palette))


def _identity_style(properties, overrides, color):
    """Choose the line properties for a zone or reach.

    Parameters
    ----------
    properties : dict
        Validated line properties combining source defaults and caller overrides.
    overrides : dict
        Original caller options, checked for an explicit color or c alias.
    color : tuple
        Default RGBA color assigned to this zone or reach.

    Returns
    -------
    dict
        Original properties if the caller chose a color, otherwise a copy with
        the zone or reach color applied.
    """
    return properties if 'color' in overrides or 'c' in overrides else {**properties, 'color': color}


def _draw_zone_curves(source, prepared, *, ax, axes, facets, style, identities,
                      sharex=False, shared_xlabel=False):
    """Render prepared UH or ADC curves into zone destinations.

    Parameters
    ----------
    source : _Source
        Descriptor supplying the source label and default line style.
    prepared : tuple
        Mapping from zone to (x, y) arrays, followed by the x and y axis labels.
    ax : matplotlib.axes.Axes or None
        Destination for overlay mode.
    axes : mapping or None
        Supplied facet destinations keyed by zone. Mutually exclusive with ax.
    facets : bool
        Draw each zone on a separate panel. Supplying axes also enables facets.
    style : dict
        Caller-supplied line property overrides.
    identities : sequence
        Full lookup-table zone order used to assign stable colors.
    sharex : bool, default False
        Share x on new facets and use a shared figure-level y label. The default
        x label goes on the final zone panel unless a figure-level label is used.
    shared_xlabel : bool, default False
        Use a figure-level x label for newly created facets.

    Returns
    -------
    matplotlib.axes.Axes or dict
        Overlay axes, or the mapping from selected zones to their actual Axes.
    """
    from ._plot_layout import _zone_curve_axes
    curves, xlabel, ylabel = prepared
    properties = _curve_style(source, style)
    colors = _curve_colors(identities)
    destinations, faceted = _zone_curve_axes(list(curves), ax=ax, axes=axes,
                                            facets=facets, sharex=sharex)
    # A newly created facet figure belongs entirely to this recipe, so one
    # figure-level label can describe every panel without affecting caller axes.
    shared_ylabel = faceted and sharex and axes is None
    figure_xlabel = faceted and shared_xlabel and axes is None
    for zone, (x, y) in curves.items():
        target = destinations[zone if faceted else None]
        target.plot(x, y, label=f'{source.label} — {zone}',
                    **_identity_style(properties, style, colors[zone]))
        # Shared-x facets use a bottom-panel label unless a figure label is requested.
        # Leave caller-provided labels intact, including on supplied upper panels.
        panel_xlabel = None if figure_xlabel or (faceted and sharex and zone != next(reversed(curves))) else xlabel
        _curve_labels(target, panel_xlabel, None if shared_ylabel else ylabel)
    if shared_ylabel:
        next(iter(destinations.values())).figure.supylabel(ylabel)
    if figure_xlabel:
        next(iter(destinations.values())).figure.supxlabel(xlabel)
    for target in destinations.values():
        _legend(target)
    return destinations if faceted else destinations[None]
