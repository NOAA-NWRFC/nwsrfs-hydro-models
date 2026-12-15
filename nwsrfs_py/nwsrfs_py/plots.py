"""Registered-source plotting with lazy Matplotlib imports and pure preparation."""

import warnings

import numpy as np
import pandas as pd

from ._plot_sources import _adapters, _resolve
from ._plot_prepare import _prepare


def _coordinates(index, cycle):
    """Return date coordinates, mapping monthly keys onto the seasonal calendar."""
    if cycle == "month":
        return pd.DatetimeIndex([pd.Timestamp(year=2098 if month >= 10 else 2099,
                                              month=int(month), day=1) for month in index])
    return index


def _legend(ax):
    """Combine existing and new legend entries, retaining distinct full labels."""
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


class PlotAccessor:
    """Plot registered sources bound to a model or evaluation without caching data.

    Obtain this accessor through the parent's ``.plot`` property.
    """

    def __init__(self, parent, kind):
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
        """Resolve names for internal plotting consumers; not a data-export API."""
        return _resolve(self._parent, self._kind, sources)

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
            import matplotlib.pyplot as plt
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
        if created:
            _, ax = plt.subplots()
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
