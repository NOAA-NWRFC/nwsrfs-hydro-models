"""Render prepared curves and comparisons with Matplotlib.

Draw zone curves and stacks, forcing climatologies, and AdjustQ hydrographs
on their assigned axes. Share style validation, axis labels, and legends.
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


def _curve_colors(identities):
    """Assign distinct colors in full table order, independent of selection order.

    Start with the active Matplotlib color cycle; extend it with unique hues for
    larger inventories. Read styles without changing global rcParams.

    Parameters
    ----------
    identities : sequence
        All zone or reach keys in lookup-table order.

    Returns
    -------
    dict
        Mapping from zone or reach keys to RGBA color tuples.
    """
    from matplotlib import rcParams
    from matplotlib.colors import to_rgba, hsv_to_rgb
    palette = list(dict.fromkeys(to_rgba(color) for color in
                                rcParams['axes.prop_cycle'].by_key().get('color', [])))
    index = 0
    while len(palette) < len(identities):
        color = (*hsv_to_rgb(((index * .61803398875) % 1, .65, .8)), 1.)
        if color not in palette:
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
