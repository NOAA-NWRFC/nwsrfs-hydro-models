"""Plot registered sources and model diagnostics through the ``.plot`` accessor.

Build time-series overlays, run lookup curves, forcing climatologies, runoff
and storage stacks, AdjustQ hydrographs, and evaluation diagnostics including
seasonal and chronological rolling performance plots.
Delegate preparation and layout to private helpers and import Matplotlib
when drawing is requested.
"""

import warnings
from numbers import Real

import numpy as np
import pandas as pd

from ._plotting.sources import _adapters, _names
from ._plotting.sources import _resolve as resolve_sources
from ._plotting.prepare import (
    _EmptyPeriod, _convert, _prepare, _scatter_pairs, _seasonal_day, _select, _selection,
)
from ._plotting.layout import (
    _cumulative_axes, _flow_bias_axes, _forcing_axes, _rolling_axes, _scatter_axes, _single_axes,
)
from ._plotting.render import (
    _curve_colors,
    _curve_labels,
    _curve_style,
    _draw_comparison,
    _draw_flow_bias,
    _draw_rolling_performance,
    _draw_scatter,
    _draw_zone_curves,
    _draw_zone_stacks,
    _identity_style,
    _legend,
    _scatter_limits,
)

_FORCING_LABELS = {
    "map": "Precipitation", "mat": "Air temperature",
    "pet": "PET", "ptps": "Precipitation snow fraction",
}

_RUNOFF_COLORS = {
    "ssur": "orangered",
    "sif": "mediumblue",
    "sdro": "yellow",
    "roimp": "green",
    "bfs": "deepskyblue",
    "bfp": "darkorange",
}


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

    @property
    def spinup_years(self):
        """Water years excluded by the run or evaluation, zero for AdjustQ."""
        return getattr(self._parent, "spinup_years", 0)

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
            Aggregation uses fixed 24-hour days. For sources with unknown
            cadence, the shortest observed spacing supplies the grid; missing
            intermediate samples can therefore obscure a finer cadence.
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
            Omitted styles use each source's defaults. Sources without a preferred
            color use the axes' Matplotlib color cycle. Separate calls on the same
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
            raise ImportError("Plotting requires Matplotlib. Run: pip install matplotlib") from exc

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

    def scatter(self, mode="paired", *, time_slice=None, water_year=None, unit_system=None,
                metrics=None, metric_options=None, ax=None, axes=None, color="tab:blue",
                marker="o", s=14, alpha=0.45):
        """Compare aligned evaluation discharge against a 1:1 reference line.

        The paired panel uses matched records. The ordered panel sorts each
        series independently over those same records to compare distributions.
        Both dimensions use a common interval on linear axes.

        Parameters
        ----------
        mode : {"paired", "ordered", "both"}, default "paired"
            Which comparison to draw.
        time_slice : slice, optional
            Actual date bounds, inclusive of date-only end strings.
        water_year : int, optional
            Ending water year. Mutually exclusive with time_slice.
        unit_system : {"english", "metric"}, optional
            Display units for evaluations with known discharge units.
            Omission preserves the native values.
        metrics : str or sequence of str, optional
            Existing Evaluation metric names to annotate on the paired panel.
            Metrics are calculated on the displayed paired values.
        metric_options : dict, optional
            Per-metric keyword dictionaries accepted by Evaluation.evaluate().
        ax : matplotlib.axes.Axes, optional
            Destination for a single-panel mode. Mutually exclusive with axes.
        axes : mapping, optional
            Destinations for both mode under the keys paired and ordered.
            Omission creates side-by-side panels that share x and y.
        color : matplotlib color, default "tab:blue"
            Marker color for both panels.
        marker : matplotlib marker, default "o"
            Shape used for the plotted points.
        s : float, default 14
            Marker area in points squared.
        alpha : float, default 0.45
            Marker opacity between zero and one.

        Returns
        -------
        matplotlib.axes.Axes or dict
            The actual destination for single-panel modes, or a mapping of
            paired and ordered keys to their Axes for both mode.
        """
        if self._kind != "evaluation":
            raise ValueError("scatter is available only on Evaluation.plot")
        if mode not in ("paired", "ordered", "both"):
            raise ValueError("scatter mode must be paired, ordered, or both")
        if metrics is not None and mode == "ordered":
            raise ValueError("metric annotations require a paired scatter panel")
        if metric_options is not None and metrics is None:
            raise ValueError("metric_options requires metrics")

        from matplotlib.colors import to_rgba
        from matplotlib.markers import MarkerStyle

        if not isinstance(s, Real) or not np.isfinite(s) or s < 0:
            raise ValueError("scatter marker area must be finite and nonnegative")
        if not isinstance(alpha, Real) or not 0 <= alpha <= 1:
            raise ValueError("scatter alpha must be between zero and one")
        style = {"color": to_rgba(color), "alpha": alpha, "marker": MarkerStyle(marker),
                 "s": s, "zorder": 2}
        source, data = self._resolve("data")[0]
        pairs, points, unit = _scatter_pairs(
            source, data, ordered=mode != "paired", time_slice=time_slice,
            water_year=water_year, unit_system=unit_system)
        annotation = None
        if metrics is not None:
            from .performance import Evaluation

            # Work on the retained display pairs so dimensional metrics use
            # the plotted units, while Evaluation keeps its metric rules.
            selected = Evaluation(pairs, observed="observed", simulated="simulated")
            scores = selected.evaluate(metrics=metrics, metric_options=metric_options)
            scores = scores.drop(columns=["n", "mean_observed", "mean_simulated"]).iloc[0]
            annotation = "\n".join(f"{name} = {value:.3g}" if np.isfinite(value)
                                   else f"{name} = undefined" for name, value in scores.items())

        destinations = _scatter_axes(mode, ax=ax, axes=axes)
        limits = _scatter_limits(destinations, points["paired"])
        for key, target in destinations.items():
            _draw_scatter(target, points[key], mode=key, limits=limits, unit=unit, style=style,
                          annotation=annotation if key == "paired" else None,
                          created=ax is None and axes is None)
        return destinations if mode == "both" else destinations[mode]

    def monthly_performance(self, *, min_coverage=1.0, timestep=None,
                            unit_system=None, axes=None, ax=None, **style):
        """Plot monthly climatological discharge and its signed percent bias.

        Use the paired climatology over the evaluation's reference record.
        Each eligible actual month contributes equally to its calendar month.

        Parameters
        ----------
        min_coverage : float, default 1.0
            Minimum paired coverage in each actual month.
        timestep : str or pandas.Timedelta, optional
            Sampling interval passed to the climatology when needed for coverage.
        unit_system : {"english", "metric"}, optional
            Display discharge in cfs or cms when native units are known.
            Omission preserves native values and units.
        axes : mapping, optional
            Distinct supplied Axes under flow and bias. Omission creates
            vertical panels sharing an October–September axis.
        ax : object, optional
            Single-axis selector, rejected for this two-panel recipe.
        **style : dict
            Matplotlib line properties applied to both discharge lines.

        Returns
        -------
        dict of str to matplotlib.axes.Axes
            The actual flow and bias Axes.
        """
        if self._kind != "evaluation":
            raise ValueError("monthly_performance is available only on Evaluation.plot")
        summary = self._parent.monthly_climatology(min_coverage=min_coverage, timestep=timestep)
        return self._plot_flow_bias(summary, monthly=True, unit_system=unit_system,
                                    axes=axes, ax=ax, style=style)

    def annual_performance(self, *, min_coverage=1.0, timestep=None,
                           unit_system=None, axes=None, ax=None, **style):
        """Plot paired water-year discharge means and their signed percent bias.

        Water years use ending-year labels. Missing and ineligible years
        remain gaps in the flow lines and bias bars.

        Parameters
        ----------
        min_coverage : float, default 1.0
            Minimum paired coverage in each water year.
        timestep : str or pandas.Timedelta, optional
            Sampling interval passed to the paired summary when needed.
        unit_system : {"english", "metric"}, optional
            Display discharge in cfs or cms when native units are known.
            Omission preserves native values and units.
        axes : mapping, optional
            Distinct supplied Axes under flow and bias. Omission creates
            vertical panels sharing a water-year axis.
        ax : object, optional
            Single-axis selector, rejected for this two-panel recipe.
        **style : dict
            Matplotlib line properties applied to both discharge lines.

        Returns
        -------
        dict of str to matplotlib.axes.Axes
            The actual flow and bias Axes.
        """
        if self._kind != "evaluation":
            raise ValueError("annual_performance is available only on Evaluation.plot")
        summary = self._parent.paired_summary(
            "water_year", min_coverage=min_coverage, timestep=timestep)
        return self._plot_flow_bias(summary, monthly=False, unit_system=unit_system,
                                    axes=axes, ax=ax, style=style)

    def _plot_flow_bias(self, summary, *, monthly, unit_system, axes, ax, style):
        """Convert flow means for display and draw a supplied S3 summary.

        Parameters
        ----------
        summary : pandas.DataFrame
            S3 output with paired mean columns, pbias, and units metadata.
        monthly : bool
            Use October–September dates for month keys when True, or integer
            water-year keys when False.
        unit_system : {"english", "metric"} or None
            Requested flow display units.
        axes : mapping or None
            Supplied flow and bias axes, or None to create them.
        ax : object
            Unsupported single-axis selector, passed for validation.
        style : dict
            Matplotlib properties for both flow lines.

        Returns
        -------
        dict of str to matplotlib.axes.Axes
            Flow and bias destinations after drawing.
        """
        columns = ["mean_observed", "mean_simulated"]
        flows, units = _convert(summary[columns], summary.attrs["units"], unit_system)
        unit = units["mean_observed"]
        suffix = f" ({unit})" if unit else ""
        coordinates = _coordinates(summary.index, "month") if monthly else summary.index
        lines = self._evaluation_lines(coordinates, flows, style)
        destinations = _flow_bias_axes(axes=axes, ax=ax)
        return _draw_flow_bias(destinations, coordinates, lines, summary["pbias"],
                               flow_label="Discharge" + suffix, monthly=monthly,
                               created=axes is None)

    def _evaluation_lines(self, coordinates, values, style):
        """Prepare styled observed and simulated lines in column order.

        Parameters
        ----------
        coordinates : pandas.Index
            Shared x coordinates supplied by the analysis result or recipe.
        values : pandas.DataFrame
            Observed and simulated values in display units, in that order.
        style : dict
            Caller-supplied line property overrides.

        Returns
        -------
        list of tuple
            Prepared (x, y, legend label, line properties) entries.
        """
        catalog = _adapters(self._parent, self._kind)
        lines = []
        for column, name, defaults in zip(
            values, ("observed", "simulated"),
            ({"linestyle": "--"}, {"color": "tab:blue"}), strict=True,
        ):
            properties = _curve_style(catalog[name], style, defaults=defaults)
            lines.append((coordinates, values[column], name.capitalize(), properties))
        return lines

    def rolling_performance(self, *, window_days=15, rolling_mode="seasonal",
                            metrics=("pbias", "nse", "r2", "kge"),
                            metric_options=None, time_slice=None, water_year=None,
                            unit_system=None, axes=None, ax=None, **style):
        """Plot paired flow means and scores over backward calendar-day windows.

        Scores and means come directly from the corresponding rolling evaluation.
        Period selection happens after evaluation so the first displayed
        window can use earlier records.

        Parameters
        ----------
        window_days : int, default 15
            Width from 1 to 365 calendar days, including the day that labels
            each window.
        rolling_mode : {"seasonal", "chronological"}, default "seasonal"
            Seasonal windows pool calendar positions across years and skip
            February 29. Chronological windows use actual trailing dates and
            retain leap days. Each plot uses the corresponding window end dates.
        metrics : str or sequence of str, default ('pbias', 'nse', 'r2', 'kge')
            Metric names accepted by the selected evaluation mode, in panel order.
        metric_options : dict, optional
            Per-metric keyword arguments forwarded to Evaluation.evaluate.
        time_slice : slice, optional
            Actual bounds on displayed window end dates. Date strings include
            both endpoints. Requires chronological mode and excludes water_year.
        water_year : int, optional
            Ending year of the October–September period to display. Requires
            chronological mode and excludes time_slice.
        unit_system : {"english", "metric"}, optional
            Display flow means in cfs or cms when native units are known.
            Omission preserves native units. Scores always use evaluation units.
        axes : mapping, optional
            Destinations keyed by 'flow' and by each selected metric name.
            Omission creates vertical panels with a shared date axis
            and independent y-axes. The flow panel is twice as tall as a
            metric panel.
        ax : matplotlib.axes.Axes, optional
            Single-panel selector, rejected for this multi-panel recipe.
        **style : dict
            Matplotlib line properties applied to both flow lines.

        Returns
        -------
        dict of str to matplotlib.axes.Axes
            Flow panel followed by the selected metric panels, retaining
            any supplied Axes objects.
        """
        if self._kind != "evaluation":
            raise ValueError("rolling_performance is only available for Evaluation")
        select_period = time_slice is not None or water_year is not None
        if select_period and rolling_mode != "chronological":
            raise ValueError("time_slice and water_year require rolling_mode='chronological'")
        summary = self._parent.evaluate(
            grouping="rolling", rolling_mode=rolling_mode, window_days=window_days,
            metrics=metrics, metric_options=metric_options,
        )
        if select_period:
            summary = _select(summary, time_slice, water_year)
        columns = ["mean_observed", "mean_simulated"]
        scores = summary.drop(columns=["n", *columns])
        source = _adapters(self._parent, self._kind)["data"]
        flows, units = _convert(summary[columns], source.units, unit_system)
        unit = units["mean_observed"]
        coordinates = summary.index
        if rolling_mode == "seasonal":
            coordinates = pd.DatetimeIndex([_seasonal_day(day) for day in coordinates])
        lines = self._evaluation_lines(coordinates, flows, style)
        destinations = _rolling_axes(scores.columns, axes=axes, ax=ax)
        return _draw_rolling_performance(
            destinations, coordinates, lines, scores,
            flow_label=f"Discharge ({unit})" if unit else "Discharge",
            window_days=window_days, rolling_mode=rolling_mode, created=axes is None,
        )

    def cumulative(self, *, time_slice=None, volume_unit="acre-ft", flow_semantics=None,
                   flow_unit=None, timestep=None, axes=None, ax=None, **style):
        """Plot cumulative paired discharge volumes and signed volume error.

        Daily labels and the running totals come from the evaluation's volume
        result. A missing day leaves a line gap; totals resume on the next
        eligible paired day.

        Parameters
        ----------
        time_slice : slice, optional
            Output day-start labels passed to cumulative_volume() before
            accumulation. Date-only end strings include the full final day.
        volume_unit : {"acre-ft", "cfs-days", "m3"}, default "acre-ft"
            Unit requested from the numerical volume API.
        flow_semantics : {"daily_mean", "instantaneous"}, optional
            Temporal meaning for directly supplied evaluation pairs.
        flow_unit : {"cfs", "cms"}, optional
            Rate unit for directly supplied evaluation pairs.
        timestep : str or pandas.Timedelta, optional
            Instantaneous sampling interval if needed for integration.
        axes : mapping, optional
            Distinct supplied Axes under volume and error. Omission creates
            vertical panels sharing a date axis.
        ax : object, optional
            Single-axis selector, rejected for this two-panel recipe.
        **style : dict
            Matplotlib line properties applied to the volume and error lines.

        Returns
        -------
        dict of str to matplotlib.axes.Axes
            The actual volume and error Axes.
        """
        if self._kind != "evaluation":
            raise ValueError("cumulative is available only on Evaluation.plot")
        summary = self._parent.cumulative_volume(
            time_slice=time_slice, volume_unit=volume_unit, flow_semantics=flow_semantics,
            flow_unit=flow_unit, timestep=timestep)
        lines = self._evaluation_lines(
            summary.index, summary[["cumulative_observed", "cumulative_simulated"]], style)
        units = summary.attrs["units"]
        error_source = _adapters(self._parent, self._kind)["simulated"]
        error_style = _curve_style(error_source, style, defaults={"color": "tab:orange"})
        destinations = _cumulative_axes(axes=axes, ax=ax)
        error = destinations["error"]
        if error.get_yscale() == "log":
            raise ValueError("the signed error panel requires a scale that includes zero")
        _draw_comparison(destinations["volume"], lines,
                         f"Cumulative volume ({units['cumulative_observed']})")
        error.plot(summary.index, summary["cumulative_error"], **error_style)
        error.axhline(0, color="0.4", linewidth=0.8)
        _curve_labels(error, "Date", f"Cumulative error ({units['cumulative_error']})")
        if axes is None and not summary.empty:
            margin = pd.Timedelta(hours=12)
            error.set_xlim(summary.index[0] - margin, summary.index[-1] + margin)
        return destinations

    def forcing_adjustment(self, sources=None, *, unit_system=None, ax=None,
                           axes=None, **style):
        """Compare baseline and adjusted monthly forcings with shaded FA limits.

        Use the run's basin climatology and monthly FA diagnostics. For enabled
        adjustments, show the effective bounds behind both curves in the same
        display units. The model's -999 sentinel selects climatology-based bounds.

        Parameters
        ----------
        sources : str or sequence of str, optional
            Select ``map``, ``mat``, ``pet``, or ``ptps`` from ``forcings_climo``
            and ``fa_factors``. The default includes all fields available on the
            run. Selecting ``ptps`` requires active SNOW-17.
        unit_system : {"english", "metric"}, optional
            Display units. The default retains native units for each panel.
        ax : matplotlib.axes.Axes, optional
            Destination for a single selected forcing. Mutually exclusive with axes.
        axes : mapping, optional
            Destinations keyed by selected forcing names. The default creates
            vertical panels sharing an October–September month axis.
        **style : dict
            Matplotlib line properties applied to both curves in each panel.
            The limit band keeps its own styling and stays behind the curves.

        Returns
        -------
        dict of str to matplotlib.axes.Axes
            Selected forcing keys mapped to their actual Axes in request order,
            including when a single Axes is supplied through ``ax``.
        """
        self._require_run_recipe()
        if not self._parent.localflow_logic:
            raise ValueError("forcing_adjustment requires active local-flow forcing diagnostics")
        available = tuple(_FORCING_LABELS)
        if not self._parent.snow17_logic:
            available = available[:-1]
        fields = available if sources is None else _names(sources)
        for field in fields:
            if field not in _FORCING_LABELS:
                raise ValueError(f"Unknown forcing source {field!r}")
            if field not in available:
                raise ValueError(f"Forcing source {field!r} is unavailable without SNOW-17")
        if len(set(fields)) != len(fields):
            raise ValueError("forcing sources must be unique")

        from matplotlib.dates import DateFormatter, MonthLocator
        from ._plotting.curve_prepare import _forcing_climatologies

        climatology, factors = self._resolve(("forcings_climo", "fa_factors"))
        limits = {field: self._parent.fa_pars[field].limits for field in fields
                  if field in self._parent.forcing_adj_types}
        curves = _forcing_climatologies(climatology, factors, fields, unit_system, limits)
        baseline = _curve_style(climatology[0], style,
                                defaults={"color": "0.35", "linestyle": "--"})
        adjusted = _curve_style(climatology[0], style, defaults={"color": "tab:blue"})
        destinations = _forcing_axes(fields, ax=ax, axes=axes)
        for field, (values, unit) in curves.items():
            target = destinations[field]
            x = _coordinates(values.index, "month")
            if "lower" in values and values["lower"].notna().any():
                line_zorder = baseline.get("zorder")
                band_zorder = 0 if line_zorder is None else min(0, line_zorder - 1)
                target.fill_between(x, values["lower"], values["upper"],
                                    color="0.5", alpha=0.18, linewidth=0,
                                    zorder=band_zorder, label="FA limits")
            _draw_comparison(target, (
                (x, values["baseline"], "Baseline climatology", baseline),
                (x, values["adjusted"], "FA-adjusted climatology", adjusted),
            ), _FORCING_LABELS[field] + (f" ({unit})" if unit != "1" else ""))
            if ax is None and axes is None:
                target.xaxis.set_major_locator(MonthLocator())
                target.xaxis.set_major_formatter(DateFormatter("%b"))
        return destinations

    def runoff_contribution(self, *, zone=None, normalize=True, time_slice=None,
                            water_year=None, cycle=None, unit_system=None, ax=None, axes=None):
        """Plot stacked SAC runoff components separately for each selected zone.

        Summarize each component on jointly valid native records and then
        calculate contributions from the prepared totals. Components are
        the model's depths before riparian vegetation adjustment. Daily
        summaries require complete joint coverage.

        Parameters
        ----------
        zone : str or sequence of str, optional
            Zone names in panel order. The default selects all local zones.
        normalize : bool, default True
            Display percent contributions. False stacks the prepared depths.
            A known zero total gives a gap in percent mode and zero in depth mode.
        time_slice : slice, optional
            Actual date bounds, inclusive of date-only end strings.
        water_year : int, optional
            October–September ending year. Mutually exclusive with time_slice.
        cycle : {"day"}, optional
            Sum native depths within each actual day, then average matching
            calendar days across years. Omission retains native intervals
            and actual dates.
        unit_system : {"english", "metric"}, optional
            Use inches or millimeters for raw depths. Normalized display uses percent.
        ax : matplotlib.axes.Axes, optional
            Destination when one zone is selected.
        axes : mapping, optional
            Destinations keyed by zone. Without supplied axes, multiple zones
            use vertical panels sharing x. Mutually exclusive with ax.

        Returns
        -------
        matplotlib.axes.Axes or dict
            The Axes for one zone, or a zone-keyed mapping when multiple
            zones or an axes mapping are requested.
        """
        from ._plotting.stack_prepare import _RUNOFF_COMPONENTS, _runoff_contributions

        self._require_run_recipe()
        if not self._parent.localflow_logic:
            raise ValueError("runoff_contribution requires active SAC local-flow modeling")
        if not isinstance(normalize, bool):
            raise TypeError("normalize must be bool")
        if cycle not in (None, "day"):
            raise ValueError('runoff_contribution cycle must be "day" or None')
        zones = _selection(zone, self._parent.zone_names, "zone")
        sources = self._resolve(tuple(f"sacsnow_states.{key}" for key in _RUNOFF_COMPONENTS))
        prepared = _runoff_contributions(
            sources, zones, normalize=normalize, time_slice=time_slice, water_year=water_year,
            cycle=cycle, unit_system=unit_system, timestep_hours=self._parent.dt_hours)
        stacks = {}
        for name, (values, _, fractions, unit) in prepared.items():
            display = fractions * 100 if normalize else values
            stacks[name] = display.rename(columns=_RUNOFF_COMPONENTS).set_axis(
                _coordinates(display.index, cycle))
        ylabel = "Runoff contribution (%)" if normalize else f"Runoff depth ({unit})"
        colors = [_RUNOFF_COLORS[key] for key in _RUNOFF_COMPONENTS]
        return _draw_zone_stacks(stacks, ylabel, seasonal=cycle is not None,
                                 ax=ax, axes=axes, colors=colors)

    def storage_percent_full(self, *, state="uztwc", zone=None, time_slice=None,
                             water_year=None, cycle=None, ax=None, axes=None):
        """Plot percent filled and empty for one SAC storage state per zone.

        Divide prepared storage by its same-zone capacity. Values within
        1e-6 of zero or one render at the boundary. Material violations raise
        an error identifying the zone, state, and offending coordinate.

        Parameters
        ----------
        state : {"uztwc", "uzfwc", "lztwc", "lzfsc", "lzfpc"}, default "uztwc"
            SAC storage state. Each state uses its corresponding SAC capacity.
        zone : str or sequence of str, optional
            Zone names in panel order. The default selects all local zones.
        time_slice : slice, optional
            Actual date bounds, inclusive of date-only end strings.
        water_year : int, optional
            October–September ending year. Mutually exclusive with time_slice.
        cycle : {"day"}, optional
            Average matching calendar days across years using daily means
            with complete coverage. Omission retains native timestamps.
        ax : matplotlib.axes.Axes, optional
            Destination when one zone is selected.
        axes : mapping, optional
            Destinations keyed by zone. Without supplied axes, multiple zones
            use vertical panels sharing x. Mutually exclusive with ax.

        Returns
        -------
        matplotlib.axes.Axes or dict
            The Axes for one zone, or a zone-keyed mapping when multiple
            zones or an axes mapping are requested.
        """
        from ._plotting.stack_prepare import _STORAGE_CAPACITIES, _storage_fractions, _storage_layers

        self._require_run_recipe()
        if not self._parent.localflow_logic:
            raise ValueError("storage_percent_full requires active SAC local-flow modeling")
        if not isinstance(state, str) or state not in _STORAGE_CAPACITIES:
            raise ValueError(f"state must be one of {', '.join(_STORAGE_CAPACITIES)}")
        if cycle not in (None, "day"):
            raise ValueError('storage_percent_full cycle must be "day" or None')
        zones = _selection(zone, self._parent.zone_names, "zone")
        parameter = _STORAGE_CAPACITIES[state]
        capacities = pd.Series(
            self._parent._parameter_arrays("sac", (parameter,), zones, "SAC storage")[parameter],
            index=zones, dtype=float)
        source, data = self._resolve(f"sacsnow_states.{state}")[0]
        fractions = _storage_fractions(
            source, data, capacities, time_slice=time_slice, water_year=water_year,
            cycle=cycle, timestep_hours=self._parent.dt_hours)
        stacks = {}
        for name, values in fractions.items():
            layers = _storage_layers(values, zone=name, state=state)
            stacks[name] = layers.set_axis(_coordinates(layers.index, cycle))
        return _draw_zone_stacks(stacks, f"{state.upper()} occupancy (%)",
                                 seasonal=cycle is not None, ax=ax, axes=axes,
                                 colors=("lightseagreen", "coral"))

    def hydrograph(self, sources=None, *, time_slice=None, water_year=None,
                   unit_system=None, ax=None, **style):
        """Compare raw AdjustQ inputs and adjusted output on their native grids.

        By default, draw simulation as a dash-dot line, instantaneous observations
        as points at their recorded times, and daily observations as steps through
        the following midnight. Adjusted discharge stays on the AdjustQ output
        grid and is labeled simulation-assisted when simulation was supplied.

        Parameters
        ----------
        sources : str or sequence of str, optional
            Select ``obs_daily``, ``obs_inst``, ``sim``, or ``adjustq``. The
            default includes inputs with records in the selected period and the
            adjusted output. Explicitly requested sources need records in that
            period.
        time_slice : slice, optional
            Actual date bounds, inclusive of date-only end strings.
        water_year : int, optional
            October–September ending year. Mutually exclusive with time_slice.
        unit_system : {"english", "metric"}, optional
            Display discharge in cfs or cms. The default retains cfs.
        ax : matplotlib.axes.Axes, optional
            Overlay destination. The default creates one axes.
        **style : dict
            Matplotlib line properties shared by all selected curves and points.

        Returns
        -------
        matplotlib.axes.Axes
            The supplied or newly created Axes with the selected series overlaid.
        """
        if self._kind != "adjustq":
            raise ValueError("hydrograph is available only on AdjustQ.plot")
        labels = {
            "obs_daily": "Raw daily observations",
            "obs_inst": "Raw instantaneous observations",
            "sim": "Input simulation",
            "adjustq": ("Adjusted discharge (simulation-assisted)" if self._parent.sim is not None
                        else "Adjusted discharge"),
        }
        if sources is None:
            catalog = _adapters(self._parent, self._kind)
            names = tuple(name for name in labels if catalog[name].available)
        else:
            names = _names(sources)
        for name in names:
            if name not in labels:
                raise ValueError(f"{name!r} is not a source for the AdjustQ hydrograph")

        lines = []
        for source, data in self._resolve(names):
            name = source.identifier
            try:
                prepared = _prepare(
                    source, data, timestep_hours=self._parent.dt_hours,
                    time_slice=time_slice, water_year=water_year, unit_system=unit_system,
                    regularize=name != "obs_inst")
            except _EmptyPeriod:
                # Optional inputs may span a shorter period than the adjusted output.
                if sources is None and name != "adjustq":
                    continue
                raise
            defaults = {}
            if name == "sim":
                defaults.update(color="tab:blue", linestyle="-.")
            if name == "obs_daily":
                defaults.update(linestyle="--", drawstyle="steps-post")
            if name == "obs_inst":
                defaults.update(marker=".", linestyle="None")
            properties = _curve_style(source, style, defaults=defaults)
            column = prepared.values.columns[0]
            unit = prepared.units[column]
            label = f"{labels[name]} ({unit})"
            x = prepared.values.index
            y = prepared.values[column]
            if name == "obs_daily" and properties["drawstyle"] == "steps-post":
                # Give the final daily mean its full interval, including in a one-day slice.
                x = x.append(pd.DatetimeIndex([x[-1] + pd.DateOffset(days=1)]))
                y = np.append(y.to_numpy(), y.iloc[-1])
            lines.append((x, y, label, properties))
        return _draw_comparison(_single_axes(ax), lines, f"Discharge ({unit})")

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
        from ._plotting.curve_prepare import _zone_curves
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
        from ._plotting.curve_prepare import _zone_curves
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
        from ._plotting.curve_prepare import _lagk_curves, _flow_limits
        from ._plotting.layout import _lagk_axes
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
