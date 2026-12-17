"""Registered-source plotting with lazy Matplotlib imports and pure preparation."""

import warnings

import numpy as np
import pandas as pd

from ._plot_sources import _adapters
from ._plot_sources import _resolve as resolve_sources
from ._plot_prepare import _prepare
from ._plot_layout import _single_axes
from ._plot_render import (
    _curve_colors,
    _curve_labels,
    _curve_style,
    _draw_zone_curves,
    _identity_style,
    _legend,
)


def _coordinates(index, cycle):
    """Return date coordinates for plotting.

    Parameters
    ----------
    index : pandas.Index
        Prepared date coordinates, or month numbers for a monthly cycle.
    cycle : str or None
        Cycle mode used in preparation.

    Returns
    -------
    pandas.DatetimeIndex
        Monthly keys mapped to month starts in October 2098–September 2099,
        or the original date index for other modes.
    """
    if cycle == "month":
        return pd.DatetimeIndex([pd.Timestamp(year=2098 if month >= 10 else 2099,
                                              month=int(month), day=1) for month in index])
    return index


class PlotAccessor:
    """Plot registered sources bound to a model or evaluation without caching data.

    Obtain this accessor through the parent's ``.plot`` property.

    Parameters
    ----------
    parent : AdjustQ, NwsrfsRun or Evaluation
        Object whose registered data and configuration the accessor uses.
    kind : {"adjustq", "nwsrfsrun", "evaluation"}
        Identifier that selects the parent's source inventory.
    """

    def __init__(self, parent, kind):
        """Bind the accessor to the parent and inventory described on the class."""
        self._parent = parent
        self._kind = kind

    def available(self):
        """Return registered source metadata without calculating model outputs.

        Returns
        -------
        pandas.DataFrame
            One row per identifier, including availability, units, temporal
            semantics, default reducer/style, and known columns. Unknown columns
            are None. Lookup sources are reserved for recipes, not time series.
            Editing the returned catalog does not change adapter metadata.
        """
        return pd.DataFrame([source.metadata() for source in
                             _adapters(self._parent, self._kind).values()])

    def _resolve(self, sources):
        """Resolve registered sources for internal plotting consumers.

        Parameters
        ----------
        sources : str or sequence of str
            One registered source name or a nonempty sequence of names.

        Returns
        -------
        list of tuple
            Ordered (source descriptor, data) pairs for this accessor's parent.
            Each descriptor carries plotting metadata and the data come from
            its registered getter.
        """
        return resolve_sources(self._parent, self._kind, sources)

    def timeseries(self, sources, *, columns=None, ax=None, kind="line",
                   time_slice=None, water_year=None, resample=None, cycle=None,
                   window_days=None, aggregation=None, min_coverage=1.0,
                   unit_system=None, yscale=None, nonpositive="mask", label=None,
                   legend=True, title=None, xlim=None, ylim=None, **style):
        """Draw registered time series, adding artists to an existing axes if supplied.

        Parameters
        ----------
        sources : str or sequence of str
            Registered names from ``available()``; raw pandas inputs are rejected.
        columns : sequence or str, optional
            DataFrame columns in desired order, including actual MultiIndex keys.
            Omission selects all real numeric columns. Series ignore this option.
        ax : matplotlib.axes.Axes, optional
            Destination axes; omission creates one figure and axes after validation.
        kind : {"line", "point", "bar"}, default "line"
            Points have markers without connecting lines. Bars overlay without stacking.
        time_slice : slice, optional
            Actual chronological bounds, inclusive of date-only end strings.
        water_year : int, optional
            October–September ending year; mutually exclusive with time_slice.
        resample : {"day", "month", "water_year"}, optional
            Actual-period aggregation, using source semantics by default.
        cycle : {"day", "month", "timestep"}, optional
            Seasonal transformation after reference-period selection.
        window_days : int, optional
            Backward width 1–365. With cycle="day", use seasonal windows;
            with cycle=None and resample=None or "day", average chronological
            trailing daily summaries, retaining context before the selected period.
        aggregation : {"mean", "sum"}, optional
            Actual-period reducer override shared by all selected sources.
        min_coverage : float, default 1.0
            Required coverage of actual summary periods, from 0 to 1.
        unit_system : {"english", "metric"}, optional
            Display conversion from verified metadata; omission retains native units.
        yscale : {"linear", "log"}, optional
            Explicit y-axis scale; omission preserves the supplied scale.
            Logarithmic scales support lines and points, not bars.
        nonpositive : {"mask", "raise"}, default "mask"
            On log axes, mask converted nonpositive values with a counted warning,
            or reject them.
        label : str, optional
            Verbatim label for every curve in this call; defaults use source,
            column identity and known display units. Empty strings omit legend entries.
        legend : bool, default True
            Update the legend, deduplicating full labels; False leaves it untouched.
        title : str, optional
            Explicit replacement title; omission preserves the current title.
        xlim, ylim : pair, optional
            Explicit axis limits; omission respects existing fixed limits.
        **style : dict
            Call-wide Matplotlib Line2D properties for lines/points or Rectangle
            properties for bars. Bars also accept scalar width, align and bottom.
            Omitted styles use each source's defaults. Separate calls on the same
            axes permit different styles, preparations or kinds.

        Returns
        -------
        matplotlib.axes.Axes
            The supplied or newly created axes. The y-axis label is never changed;
            use ``ax.set_ylabel(...)``. No show, save or global style changes occur.
        """
        # Import plotting dependencies only when drawing is explicitly requested.
        try:
            from matplotlib.axes import Axes
            from matplotlib.lines import Line2D
            from matplotlib.patches import Rectangle
            from matplotlib.dates import date2num
            from matplotlib.colors import is_color_like
            from matplotlib.cbook import normalize_kwargs
        except ImportError as exc:
            raise ImportError("Install nwsrfspy[plot] to draw time series") from exc

        if kind not in ("line", "point", "bar"):
            raise ValueError("kind must be line, point, or bar")
        if ax is not None and not isinstance(ax, Axes):
            raise TypeError("ax must be a Matplotlib Axes")
        if yscale not in (None, "linear", "log") or nonpositive not in ("mask", "raise"):
            raise ValueError("invalid yscale or nonpositive policy")
        if label is not None and not isinstance(label, str):
            raise TypeError("label must be a string")
        if not isinstance(legend, bool) or (title is not None and not isinstance(title, str)):
            raise TypeError("legend must be bool and title must be str")
        if any(key in style for key in ("styles", "ylabel", "axes", "data")):
            raise ValueError("unsupported plotting option; use separate calls or ax.set_ylabel()")
        effective_scale = yscale or (ax.get_yscale() if ax is not None else "linear")
        if kind == "bar" and effective_scale == "log":
            raise ValueError("logarithmic scales are not supported for bar plots")
        bar_options = {key: style[key] for key in ("width", "align", "bottom") if key in style}
        if kind != "bar" and bar_options:
            raise ValueError("width, align and bottom apply only to bars")
        if kind == "bar":
            if bar_options.get("align", "center") not in ("center", "edge"):
                raise ValueError("bar align must be center or edge")
            for key in ("width", "bottom"):
                if key in bar_options and (not np.isscalar(bar_options[key])
                        or not np.isfinite(bar_options[key])):
                    raise ValueError(f"bar {key} must be a finite scalar")
            if "width" in bar_options and bar_options["width"] <= 0:
                raise ValueError("bar width must be positive")
        # Validate explicit limits without touching the destination axes.
        validated_limits = {}
        for limits, name in ((xlim, "xlim"), (ylim, "ylim")):
            if limits is not None:
                if len(limits) != 2:
                    raise ValueError(f"{name} must contain two bounds")
                converted = []
                for bound in limits:
                    if bound is None:
                        converted.append(None)
                        continue
                    number = (date2num(pd.Timestamp(bound)) if name == "xlim"
                              and not isinstance(bound, (int, float, np.number)) else float(bound))
                    if not np.isfinite(number) or (name == "ylim" and effective_scale == "log" and number <= 0):
                        raise ValueError(f"invalid {name} bound")
                    converted.append(number)
                validated_limits[name] = converted

        curves, units, timezones = [], set(), set()
        masked = 0
        overrides = normalize_kwargs(
            {key: value for key, value in style.items() if key not in bar_options},
            Rectangle if kind == "bar" else Line2D)
        if kind == "point" and overrides.get("linestyle", "None") not in (None, "None", "none", "", " "):
            raise ValueError("point plots cannot have connecting lines")
        for source, data in self._resolve(sources):
            if "timeseries" not in source.recipes:
                raise ValueError(f"{source.identifier!r} is not a time-series source")
            prepared = _prepare(
                source, data, columns=None if isinstance(data, pd.Series) else columns,
                time_slice=time_slice, water_year=water_year, resample=resample,
                cycle=cycle, window_days=window_days, aggregation=aggregation,
                min_coverage=min_coverage, unit_system=unit_system,
                timestep_hours=getattr(self._parent, "dt_hours", None))
            x = _coordinates(prepared.values.index, cycle)
            timezones.add(str(x.tz))
            defaults = dict(source.style)
            if kind == "point":
                defaults.update(linestyle="None", marker="o")
            defaults.update(overrides)
            # Validate renderer properties on unattached artists before any drawing.
            if kind == "bar":
                Rectangle((0, 0), 1, 1, **defaults)
            else:
                Line2D([], [], **defaults)
                if "color" in defaults and not is_color_like(defaults["color"]):
                    raise ValueError("invalid line color")
            for column in prepared.values:
                unit = prepared.units[column]
                units.add(None if unit in (None, "1") else unit)
                text = source.label or source.identifier
                if isinstance(data, pd.DataFrame):
                    text += f" — {column}"
                if unit not in (None, "1", ""):
                    text += f" ({unit})"
                y = prepared.values[column].to_numpy(copy=True)
                if effective_scale == "log":
                    invalid = y <= 0
                    masked += int(invalid.sum())
                    y[invalid] = np.nan
                curves.append((x, y, text if label is None else label, defaults.copy()))
        if len(units) > 1:
            raise ValueError("sources in one call must have compatible display units; use separate calls")
        if len(timezones) > 1:
            raise ValueError("sources in one call must have matching coordinate timezones")
        if masked and nonpositive == "raise":
            raise ValueError(f"{masked} nonpositive value(s) cannot be plotted on a log axis")
        if masked:
            warnings.warn(f"Masked {masked} nonpositive value(s) for log plotting", UserWarning, stacklevel=2)

        created = ax is None
        ax = _single_axes(ax)
        if created and cycle is not None:
            from matplotlib.dates import MonthLocator, DateFormatter
            ax.xaxis.set_major_locator(MonthLocator())
            ax.xaxis.set_major_formatter(DateFormatter("%b"))
        if yscale is not None:
            ax.set_yscale(yscale)
        for x, y, text, properties in curves:
            if kind == "bar":
                numeric = date2num(x.to_pydatetime())
                spacing = np.diff(np.sort(np.unique(numeric)))
                width = .8 * spacing.min() if len(spacing) else .8
                options = {"width": width, **bar_options}
                ax.bar(x, y, label=text, **properties, **options)
            else:
                ax.plot(x, y, label=text, **properties)
        if title is not None:
            ax.set_title(title)
        if xlim is not None:
            ax.set_xlim(validated_limits["xlim"])
        if ylim is not None:
            ax.set_ylim(validated_limits["ylim"])
        if legend:
            _legend(ax)
        return ax

    def unit_hydrograph(self, *, zone=None, unit_system=None,
                        ax=None, axes=None, facets=False, **style):
        """Draw existing unit hydrographs without padding them with zero tails.

        Parameters
        ----------
        zone : str or sequence, optional
            Actual UH column names; omission selects all, including a shared UH.
        unit_system : {None, "english", "metric"}
            Native/English cfs/in or metric cms/mm ordinates.
        ax, axes : Axes or mapping, optional
            Overlay on ax, or per-zone axes keyed by selected zone names.
        facets : bool, default False
            Create one panel per zone with shared x; supplied axes also enable
            this mode but retain their existing sharing. New facet figures use
            one shared y-axis label and an x-axis label on the bottom panel.
        **style : dict
            Call-wide Matplotlib line properties overriding source defaults.

        Returns
        -------
        Axes or dict
            Actual overlay axes or selected zone-to-Axes mapping.
        """
        from ._plot_curve_prepare import _zone_curves
        self._require_run_recipe()
        source, table = self._resolve('uh')[0]
        prepared = _zone_curves(source, table, zone, unit_system)
        return _draw_zone_curves(source, prepared, ax=ax, axes=axes, facets=facets,
                                 style=style, sharex=True, identities=list(table.columns))

    def adc(self, *, zone=None, ax=None, axes=None, facets=False, **style):
        """Draw existing areal-depletion tables with AESC on x and SWE/AI on y.

        Parameters
        ----------
        zone : str or sequence, optional
            Snow-zone names from the table's final column level; None selects all.
        ax, axes : Axes or mapping, optional
            Overlay destination or per-zone mapping keyed by selected zone names.
        facets : bool, default False
            Create one panel per selected zone with shared x and figure-level
            x/y labels. Supplied axes imply facets but retain caller settings.
        **style : dict
            Call-wide Matplotlib line properties overriding source defaults.

        Returns
        -------
        Axes or dict
            Actual overlay axes or selected zone-to-Axes mapping.
        """
        from ._plot_curve_prepare import _zone_curves
        self._require_run_recipe()
        source, table = self._resolve('adc_table')[0]
        prepared = _zone_curves(source, table, zone)
        identities = (list(table.columns.get_level_values(-1))
                      if isinstance(table.columns, pd.MultiIndex) else list(table.columns))
        return _draw_zone_curves(source, prepared, ax=ax, axes=axes, facets=facets,
                                 style=style, identities=identities, sharex=True,
                                 shared_xlabel=True)

    def lagk(self, *, reach=None, density=False, time_slice=None, water_year=None,
             unit_system=None, flow_quantiles=(0, 1), ax=None, axes=None, **style):
        """Draw lag/K lookup curves with optional upstream-flow density on x.

        Parameters
        ----------
        reach : str or sequence, optional
            Plot only the specified reach name or sequence of reach names.
            For example, reach="MFNW1" plots only MFNW1; reach=["MFNW1",
            "NFNW1"] plots only those two reaches. Omission selects all
            available routing reaches.
        density : bool, default False
            Add a Gaussian KDE using selected valid upstream samples,
        time_slice, water_year : optional
            Mutually exclusive reference selectors for flow limits and density.
        flow_quantiles : pair of float, default (0, 1)
            Calculate each reach's y limits from its valid upstream-flow samples
            in the selected period. For example, (0.1, 0.9) uses its 10th and 90th
            percentiles. Default bounds are its minimum and maximum. The limits
            apply to all panels for that reach, including supplied axes.
        unit_system : {None, "english", "metric"}
            Native/English cfs or metric cms discharge. KDE is fitted in displayed
            units and therefore has reciprocal discharge units.
        ax : optional
            Rejected: this recipe always requires multiple panels.
        axes : mapping, optional
            Single reach: lag/k/(density) keys. Multiple reaches: (reach, panel)
            tuple keys. New layouts share x within each panel column and
            discharge y within each reach row. New figures use one shared discharge
            label and x labels only on the bottom row. Supplied settings are preserved.
        **style : dict
            Call-wide Matplotlib line properties overriding source defaults.

        Returns
        -------
        dict
            Required keys mapped to actual Axes objects; supplied layout and artists
            remain intact. Invalid density samples fail before drawing any reach.
        """
        from ._plot_curve_prepare import _lagk_curves, _flow_limits
        from ._plot_layout import _lagk_axes
        self._require_run_recipe()
        if not isinstance(density, bool):
            raise TypeError('density must be bool')
        resolved = self._resolve(['lagk_table', 'upflow'])
        source, tables = resolved[0]
        flow_source, flows = resolved[1]
        prepared, flow_unit = _lagk_curves(
            source, tables, reach, unit_system, flow_source if density else None,
            flows if density else None,
            time_slice, water_year)
        limits, limit_unit = _flow_limits(flow_source, flows, list(prepared),
                                          flow_quantiles, unit_system, time_slice, water_year)
        if limit_unit != flow_unit:
            raise ValueError('lookup and upstream-flow limit units differ')
        properties = _curve_style(source, style)
        colors = _curve_colors(list(tables))
        destinations = _lagk_axes(list(prepared), density=density, ax=ax, axes=axes)
        panel_limits = {key: limits[key[0] if len(prepared) > 1 else next(iter(prepared))]
                        for key in destinations}
        if any(panel_limits[key][0] <= 0 and target.get_yscale() == 'log'
               for key, target in destinations.items()):
            raise ValueError('flow_quantiles must give positive limits for supplied logarithmic axes')
        if axes is not None:
            # Shared y axes cannot hold different limits without changing caller sharing.
            by_axis = {target: panel_limits[key] for key, target in destinations.items()}
            for target, bounds in by_axis.items():
                if any(sibling in by_axis and by_axis[sibling] != bounds
                       for sibling in target.get_shared_y_axes().get_siblings(target)):
                    raise ValueError('supplied axes sharing y require equal reach limits')
        created = axes is None
        for name, panels in prepared.items():
            for panel, (x, y) in panels.items():
                key = panel if len(prepared) == 1 else (name, panel)
                target = destinations[key]
                target.plot(x, y, label=f'{name} — {panel}',
                            **_identity_style(properties, style, colors[name]))
                xlabel = f'Density (1/({flow_unit}))' if panel == 'density' else f'{panel.upper() if panel == "k" else "Lag"} (hours)'
                # New layouts use one discharge label and bottom-row x labels.
                # Never clear caller-owned labels on supplied upper panels.
                panel_xlabel = xlabel if name == next(reversed(prepared)) else None
                _curve_labels(target, panel_xlabel, None if created else f'Discharge ({flow_unit})')
                _legend(target)
        for key, target in destinations.items():
            target.set_ylim(panel_limits[key])
        if created:
            next(iter(destinations.values())).figure.supylabel(f'Discharge ({flow_unit})')
        return destinations

    def _require_run_recipe(self):
        """Check that the accessor supports run lookup recipes.

        Returns
        -------
        None

        Raises
        ------
        ValueError
            If the parent is not a NwsrfsRun.
        """
        if self._kind != 'nwsrfsrun':
            raise ValueError('lookup recipes are available only on NwsrfsRun.plot')
