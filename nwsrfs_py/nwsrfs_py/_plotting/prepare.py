"""Prepare registered time series and evaluation scatter pairs for plotting.

Select columns and periods, aggregate with coverage checks, and organize
values into chronological series, trailing windows, or seasonal cycles.
Shared helpers handle period selection, seasonal dates, and display-unit conversion.
Native preparation can preserve irregular instantaneous observations for
the AdjustQ hydrograph and report sources with no records in the selected period.
"""

from collections.abc import Sequence
from dataclasses import dataclass
from numbers import Integral

import numpy as np
import pandas as pd
from pandas.api.indexers import BaseIndexer

from .._utils import _daily_mean
from ..performance import Groupings


@dataclass(frozen=True)
class _Prepared:
    """Carry prepared values and their interpretation to internal plot consumers.

    Parallel count/coverage frames describe the final reduction stage; the
    units mapping describes each column after display conversion.

    Parameters
    ----------
    values : pandas.DataFrame
        Prepared values indexed by chronological or seasonal coordinates.
    counts : pandas.DataFrame
        Valid contributor counts aligned with the prepared values.
    coverage : pandas.DataFrame
        Contributor coverage fractions aligned with the prepared values.
    units : dict
        Column-to-display-unit mapping after preparation and conversion.

    Returns
    -------
    _Prepared
        Container holding aligned values, counts and coverage frames plus per-column display units; contained pandas objects remain mutable.
    """
    values: pd.DataFrame
    counts: pd.DataFrame
    coverage: pd.DataFrame
    units: dict


def _convert(data, units, unit_system=None):
    """Convert a copy to known display units and return per-column unit labels.

    Use only adapter metadata and supported conversion pairs. Absolute
    temperatures include offsets; temperature differences use scaling only.

    Parameters
    ----------
    data : pandas.DataFrame
        Source values on a DatetimeIndex; missing values are retained as NaN.
    units : str, dict or None
        Verified native unit label or column-to-unit mapping; None means unknown.
    unit_system : {None, "english", "metric"}
        Requested display units; None preserves native units.

    Returns
    -------
    tuple of (pandas.DataFrame, dict)
        Converted copy and column-to-display-unit mapping. Native units are retained when no unit system is requested.
    """
    if unit_system not in (None, "english", "metric"):
        raise ValueError("unit_system must be english, metric, or None")
    result = data.copy(deep=True)
    output = {}
    pairs = (
        ("cfs", "cms", 0.028316846592, 0),
        ("in", "mm", 25.4, 0), ("ft", "m", 0.3048, 0),
        ("degF", "degC", 5 / 9, -32 * 5 / 9),
        ("delta_degF", "delta_degC", 5 / 9, 0),
        ("in/month", "mm/month", 25.4, 0),
        ("cfs/in", "cms/mm", 0.028316846592 / 25.4, 0),
    )
    for column in data:
        native = units.get(column) if isinstance(units, dict) else units
        target = native
        if unit_system is not None:
            matched = native in ("1", "%", "hours")
            for english, metric, factor, offset in pairs:
                if native in (english, metric):
                    matched = True
                    target = english if unit_system == "english" else metric
                    if native != target:
                        result[column] = (data[column] * factor + offset if target == metric
                                          else (data[column] - offset) / factor)
                    break
            if not matched:
                raise ValueError(f"No verified display conversion for units {native!r}")
        output[column] = target
    return result, output


class _EmptyPeriod(ValueError):
    """Signal that a valid chronological selection contains no records.

    Parameters
    ----------
    message : str
        Error text describing the empty selection.

    Returns
    -------
    _EmptyPeriod
        Exception identifying an empty period so callers can handle optional
        sources separately from other invalid plot requests.
    """


def _selection(request, available, noun):
    """Select existing zone or reach identifiers in order.

    Parameters
    ----------
    request : str, int, sequence or None
        One identifier or a nonempty sequence of distinct identifiers. None
        selects every available identifier.
    available : sequence
        Valid identifiers in lookup-table order.
    noun : str
        Entity name used in errors, such as "zone" or "reach".

    Returns
    -------
    list
        Validated identifiers in request order, or lookup-table order for None.
    """
    if request is None:
        selected = list(available)
    elif isinstance(request, (str, int, np.integer)):
        selected = [request]
    elif isinstance(request, Sequence):
        selected = list(request)
    else:
        raise TypeError(f"{noun} must be an identifier or sequence")
    if not selected or len(set(selected)) != len(selected):
        raise ValueError(f"{noun} selection must be nonempty and unique")
    for key in selected:
        if key not in available:
            raise ValueError(f"Unknown {noun} {key!r}; available: {list(available)}")
    return selected


def _select(data, time_slice=None, water_year=None):
    """Select a chronological output period independently of seasonal cycling.

    Accept an actual date slice or ending water year, preserving the source
    timezone and inclusive date-string slicing. Reject empty selections.

    Parameters
    ----------
    data : pandas.DataFrame
        Source values on a DatetimeIndex; missing values are retained as NaN.
    time_slice : slice or None
        Actual chronological bounds; date-only strings include the entire final date.
    water_year : int or None
        Ending year of the October–September period; excludes time_slice.

    Returns
    -------
    pandas.DataFrame
        Copy of records in the selected chronological period, preserving
        columns and the source timezone.

    Raises
    ------
    _EmptyPeriod
        If the selection contains no records.
    """
    if time_slice is not None and water_year is not None:
        raise ValueError("time_slice and water_year are mutually exclusive")
    if water_year is not None:
        if isinstance(water_year, bool) or not isinstance(water_year, Integral):
            raise ValueError("water_year must be an integer ending year")
        start = pd.Timestamp(year=int(water_year) - 1, month=10, day=1, tz=data.index.tz)
        end = pd.Timestamp(year=int(water_year), month=10, day=1, tz=data.index.tz)
        data = data.loc[(data.index >= start) & (data.index < end)]
    if time_slice is not None:
        if not isinstance(time_slice, slice) or time_slice.step is not None:
            raise ValueError("time_slice must be a date slice without a step")
        # pandas label slicing includes the whole final date for date-only strings.
        for bound in (time_slice.start, time_slice.stop):
            if bound is not None:
                stamp = pd.Timestamp(bound)
                if stamp.tz is not None and str(stamp.tz) != str(data.index.tz):
                    raise ValueError("slice timezone must match source timezone")
        data = data.loc[time_slice]
    if data.empty:
        raise _EmptyPeriod("selected plotting period contains no records")
    return data.copy()


def _scatter_pairs(source, data, *, ordered=False, time_slice=None, water_year=None,
                   unit_system=None):
    """Prepare complete pairs and optional ordered scatter coordinates.

    Parameters
    ----------
    source : _Source
        Registered evaluation-pair descriptor carrying native units.
    data : pandas.DataFrame
        Aligned values with the observed and simulated columns in that order.
    ordered : bool, default False
        Also sort the two columns independently for a distributional comparison.
    time_slice : slice, optional
        Actual chronological bounds, inclusive of date-only end strings.
    water_year : int, optional
        Ending water year. Mutually exclusive with time_slice.
    unit_system : {"english", "metric"}, optional
        Display units. Omission retains native values.

    Returns
    -------
    tuple of (pandas.DataFrame, dict, str or None)
        Chronological complete pairs for metrics, scatter arrays keyed by
        ``paired`` and optionally ``ordered``, and the common display unit.
        Directly constructed evaluations may have unknown units when no
        conversion is requested.
    """
    selected = _select(data, time_slice, water_year)
    values = selected.to_numpy(dtype=float, na_value=np.nan)
    if np.isinf(values).any():
        raise ValueError("scatter data must be finite or missing")
    pairs = pd.DataFrame(values, index=selected.index, columns=["observed", "simulated"]).dropna()
    if pairs.empty:
        raise ValueError("scatter requires at least one complete observed/simulated pair")
    native_units = source.units
    if isinstance(native_units, dict):
        native_units = {name: native_units.get(column)
                        for name, column in zip(pairs.columns, selected.columns)}
    pairs, units = _convert(pairs, native_units, unit_system)
    if units["observed"] != units["simulated"]:
        raise ValueError("scatter requires compatible observed and simulated units")
    points = {"paired": pairs.to_numpy()}
    if ordered:
        points["ordered"] = np.sort(points["paired"], axis=0)
    return pairs, points, units["observed"]


def _grid(data, source, timestep_hours):
    """Establish the native fixed-hour grid and expose missing samples as NaNs.

    Use daily semantics or the supplied model timestep before inferring spacing.
    Reject incompatible grids and changing timezone offsets rather than filling
    gaps with values or silently changing the fixed-day aggregation convention.

    Parameters
    ----------
    data : pandas.DataFrame
        Source values on a DatetimeIndex; missing values are retained as NaN.
    source : _Source
        Registered descriptor supplying temporal semantics, units and reduction defaults.
    timestep_hours : int or None
        Known native timestep; otherwise infer spacing, except for known daily sources.

    Returns
    -------
    tuple of (pandas.DataFrame, int)
        Frame reindexed to the native regular grid with missing samples as NaN, and the established timestep in hours.
    """
    if source.temporal == "daily_mean" or source.timestamp == "day_start":
        hours = 24
    elif timestep_hours is not None:
        hours = timestep_hours
    elif len(data) > 1:
        hours = (data.index[1:] - data.index[:-1]).min() / pd.Timedelta(hours=1)
    else:
        raise ValueError("aggregation requires a known regular timestep")
    if (isinstance(hours, bool) or not float(hours).is_integer()
            or hours < 1 or hours > 24 or 24 % hours):
        raise ValueError("timestep must be an integer-hour divisor of 24")
    step = pd.Timedelta(hours=hours)
    if any((data.index - data.index[0]) % step != pd.Timedelta(0)):
        raise ValueError("timestamps do not lie on the source grid")
    if data.index.tz is not None and len({t.utcoffset() for t in data.index}) > 1:
        raise ValueError("aggregation requires UTC or a fixed-offset timezone")
    grid = pd.date_range(data.index[0], data.index[-1], freq=step, name=data.index.name)
    return data.reindex(grid), int(hours)


def _daily(data, source, reducer, hours, threshold):
    """Form actual daily summaries, native-sample counts and coverage fractions.

    Assign interval-end records to their contributing intervals and reuse
    strict weighted-endpoint means for instantaneous flow. Keep full source
    context here; output-period selection happens after daily preparation.

    Parameters
    ----------
    data : pandas.DataFrame
        Source values on a DatetimeIndex; missing values are retained as NaN.
    source : _Source
        Registered descriptor supplying temporal semantics, units and reduction defaults.
    reducer : str or None
        Reduction rule: mean, sum or weighted_endpoint_mean; None means unknown.
    hours : int
        Established native interval in hours, an integer divisor of 24.
    threshold : float
        Minimum valid fraction of the complete actual period, from 0 to 1.

    Returns
    -------
    tuple of pandas.DataFrame
        Daily values, valid native-sample counts and coverage fractions, in that order. Frames share day-start labels and columns; ineligible values remain NaN.
    """
    expected = 24 // hours
    if reducer == "weighted_endpoint_mean":
        # A singleton cannot communicate a subdaily timestep to the shared helper.
        if len(data) == 1 and hours < 24:
            values = data.copy() * np.nan
            values.index = data.index.normalize()
            counts = data.notna().astype("int64")
            counts.index = values.index
        else:
            # Count samples in the same windows used for the means. Retain
            # incomplete boundary rows for coverage without creating partial means.
            values, counts = _daily_mean(
                data, return_counts=True, include_incomplete=True)
        # Midnight-aligned subdaily means require both endpoints of each day.
        if hours < 24 and (data.index == data.index.normalize()).any():
            expected += 1
        coverage = counts / expected
    else:
        labels = data.index
        # End-labeled intervals contribute to the calendar day of their start.
        if source.timestamp == "interval_end":
            labels = labels - pd.Timedelta(hours=hours)
        work = data.copy()
        work.index = labels
        counts = work.resample("D").count()
        coverage = counts / expected
        # Sum totals or average states/interval means; all-missing sums stay NaN.
        values = (work.resample("D").sum(min_count=1) if reducer == "sum"
                  else work.resample("D").mean())
    return values.where((coverage >= threshold) & (counts > 0)), counts, coverage


def _periods(data, period, reducer, threshold):
    """Reduce daily summaries into actual months or October–September years.

    Compare valid-day counts against complete calendar-period lengths, masking
    insufficient coverage and all-missing periods before seasonal averaging.

    Parameters
    ----------
    data : pandas.DataFrame
        Source values on a DatetimeIndex; missing values are retained as NaN.
    period : {"month", "water_year"}
        Actual calendar period to form from daily summaries.
    reducer : str or None
        Reduction rule: mean, sum or weighted_endpoint_mean; None means unknown.
    threshold : float
        Minimum valid fraction of the complete actual period, from 0 to 1.

    Returns
    -------
    tuple of pandas.DataFrame
        Actual-period values, valid-day counts and complete-period coverage fractions, in that order. Labels are month or water-year starts; ineligible values remain NaN.
    """
    freq = "MS" if period == "month" else "YS-OCT"
    groups = data.resample(freq)
    counts = groups.count()
    ends = counts.index + (pd.offsets.MonthBegin() if period == "month"
                           else pd.DateOffset(years=1))
    expected = pd.Series((ends - counts.index) / pd.Timedelta(days=1), index=counts.index)
    coverage = counts.div(expected, axis=0)
    values = groups.sum(min_count=1) if reducer == "sum" else groups.mean()
    return values.where((coverage >= threshold) & (counts > 0)), counts, coverage


def _seasonal_day(label):
    """Map a calendar-day label to the artificial plotting water year.

    Parameters
    ----------
    label : str
        Nonleap calendar day in MM-DD format.

    Returns
    -------
    pandas.Timestamp
        Date in October 2098 through September 2099.
    """
    return pd.Timestamp(f"{2098 if label >= '10-01' else 2099}-{label}")


def _cycle(data, cycle, window_days):
    """Average valid actual summaries into an October–September seasonal curve.

    Daily windows reuse Groupings' backward calendar membership; monthly cycles
    average actual months and timestep cycles preserve within-day phase. Return
    contributor counts and coverage alongside means, retaining missing groups.

    Parameters
    ----------
    data : pandas.DataFrame
        Actual daily/monthly summaries or native timestep values on a DatetimeIndex.
    cycle : {None, "day", "month", "timestep"}
        Seasonal coordinate mode; None retains chronological coordinates.
    window_days : int or None
        Backward seasonal width 1–365 for daily cycles only; None uses an ordinary daily cycle.

    Returns
    -------
    tuple of pandas.DataFrame
        Seasonal means, valid-summary counts and contributor coverage fractions, in that order. Empty groups have NaN means and coverage and zero counts.
    """
    if cycle == "month":
        groups = list(Groupings(data).groups(grouping="month"))
    elif cycle == "day":
        groups = list(Groupings(data).groups(
            "month_day" if window_days is None else "rolling",
            window_days=1 if window_days is None else window_days))
        groups = [(_seasonal_day(label), frame) for label, frame in groups]
    else:
        data = data.loc[~((data.index.month == 2) & (data.index.day == 29))]
        phase = data.index - data.index.normalize()
        phases = sorted(phase.unique())
        groups = []
        for day in pd.date_range("2098-10-01", "2099-09-30"):
            for offset in phases:
                mask = ((data.index.month == day.month) & (data.index.day == day.day)
                        & (phase == offset))
                groups.append((day + offset, data.loc[mask]))
    index = pd.Index([key for key, _ in groups], name=cycle)
    values = pd.DataFrame([frame.mean() for _, frame in groups], index=index, columns=data.columns)
    counts = pd.DataFrame([frame.count() for _, frame in groups], index=index, columns=data.columns)
    sizes = pd.Series([len(frame) for _, frame in groups], index=index).replace(0, np.nan)
    return values, counts, counts.div(sizes, axis=0)


class _TrailingIndexer(BaseIndexer):
    """Adapt shared chronological row bounds to pandas' compiled rolling engine.

    Parameters
    ----------
    left, right : numpy.ndarray of int
        Inclusive start and exclusive end row positions, one per prepared day.

    Returns
    -------
    _TrailingIndexer
        Internal pandas indexer retaining those same membership bounds.
    """

    def __init__(self, left, right):
        """Store validated row bounds supplied by the chronological helper."""
        super().__init__()
        self.left, self.right = left, right

    def get_window_bounds(self, num_values=0, min_periods=None, center=None,
                          closed=None, step=None):
        """Return precomputed bounds; pandas supplies its rolling options.

        Parameters
        ----------
        num_values : int
            Number of daily input rows supplied by pandas.
        min_periods : int or None
            Required valid count; applied by the reduction, not membership.
        center, closed, step : object, optional
            pandas rolling protocol options. The internal caller leaves these
            at their defaults; membership always follows the shared bounds.

        Returns
        -------
        tuple of numpy.ndarray
            Shared inclusive-start/exclusive-end row positions.
        """
        return self.left, self.right


def _trailing(data, window_days):
    """Average prepared daily values over shared chronological Groupings windows.

    Parameters
    ----------
    data : pandas.DataFrame
        Regular daily summaries, with gaps represented by NaNs.
    window_days : int
        Trailing calendar-day width, including the anchor day.

    Returns
    -------
    tuple of pandas.DataFrame
        Window means, valid-day counts and coverage against available calendar
        days. Initial windows are clipped to the actual prepared record start.
        Empty/all-missing windows retain NaN means and zero counts.
    """
    # Daily preparation supplies a regular grid with NaNs for gaps. Reuse the
    # exact Groupings membership without allocating a frame per anchor. pandas
    # handles missing values and stable rolling sums in its compiled engine.
    _, left, right = Groupings._chronological_bounds(data.index, window_days)
    rolling = data.rolling(_TrailingIndexer(left, right), min_periods=1)
    values = rolling.mean()
    counts = rolling.count().astype("int64")
    sizes = pd.Series(right - left, index=data.index)
    return values, counts, counts.div(sizes.replace(0, np.nan), axis=0)


def _prepare(source, data, *, columns=None, time_slice=None, water_year=None,
             resample=None, cycle=None, window_days=None, aggregation=None,
             min_coverage=1.0, unit_system=None, timestep_hours=None,
             regularize=True):
    """Prepare one resolved registered source without modifying its data.

    Returns private values/counts/coverage frames and per-column display units.
    Counts describe contributors at the last reduction stage. Missing periods
    remain missing; seasonal means use valid actual-period summaries equally.

    Parameters
    ----------
    source : _Source
        Registered descriptor supplying temporal semantics, units and reduction defaults.
    data : pandas.Series or pandas.DataFrame
        Source values on a DatetimeIndex; missing values are retained as NaN.
    columns : str, sequence or None
        Column labels to select in order; None selects all real numeric columns.
    time_slice : slice or None
        Actual chronological bounds; date-only strings include the entire final date.
    water_year : int or None
        Ending year of the October–September period; excludes time_slice.
    resample : {None, "day", "month", "water_year"}
        Chronological summary interval; when combined with a cycle, must match it.
    cycle : {None, "day", "month", "timestep"}
        Seasonal coordinate mode; None retains chronological coordinates.
    window_days : int or None
        Backward width 1–365. With cycle="day", pool seasonal daily positions;
        with cycle=None, implicitly prepare daily summaries and form actual
        trailing windows. None leaves the requested preparation unsmoothed.
    aggregation : {None, "mean", "sum"}
        Actual-period reducer override; None uses the registered source default.
    min_coverage : float
        Required actual-period coverage fraction, from 0 to 1; defaults to full coverage.
    unit_system : {None, "english", "metric"}
        Requested display units; None preserves native units.
    timestep_hours : int or None
        Known native timestep; otherwise infer spacing, except for known daily sources.
    regularize : bool, default True
        Reindex native chronological data to a regular grid with missing
        positions filled by NaN. False keeps the raw observation timestamps.
        Aggregation and cycles still establish the regular grid they require.

    Returns
    -------
    _Prepared
        Prepared values, contributor counts, coverage fractions and display-unit metadata. Counts describe the final reduction stage; source data are not modified.
    """
    if cycle not in (None, "day", "month", "timestep"):
        raise ValueError("unsupported cycle")
    if window_days is not None and (cycle not in (None, "day")
            or (cycle is None and resample not in (None, "day"))
            or isinstance(window_days, (bool, np.bool_))
            or not isinstance(window_days, Integral) or not 1 <= window_days <= 365):
        raise ValueError("window_days requires an integer width 1–365 and daily or chronological output")
    if resample not in (None, "day", "month", "water_year"):
        raise ValueError("unsupported resample")
    if cycle is not None and resample is not None and resample != cycle:
        raise ValueError("incompatible resample and cycle")
    if aggregation not in (None, "mean", "sum"):
        raise ValueError("aggregation must be mean, sum, or None")
    if isinstance(min_coverage, bool) or not np.isfinite(min_coverage) or not 0 <= min_coverage <= 1:
        raise ValueError("min_coverage must be between 0 and 1")
    if source.index_kind != "datetime" or not isinstance(data, (pd.Series, pd.DataFrame)):
        raise TypeError("time-series preparation requires a datetime source")
    frame = data.to_frame(name=data.name or source.identifier) if isinstance(data, pd.Series) else data.copy()
    if not isinstance(frame.index, pd.DatetimeIndex):
        raise TypeError("source must have a DatetimeIndex")
    if frame.index.hasnans or not frame.index.is_unique or not frame.columns.is_unique:
        raise ValueError("source timestamps and columns must be unique and nonmissing")
    if columns is None:
        columns = [c for c in frame if pd.api.types.is_numeric_dtype(frame[c])
                   and not pd.api.types.is_bool_dtype(frame[c])]
    elif isinstance(columns, str):
        columns = [columns]
    frame = frame.loc[:, list(columns)].sort_index().copy()
    if frame.empty or not len(frame.columns):
        raise ValueError("source has no selected numeric records")
    if any(not pd.api.types.is_numeric_dtype(t) or pd.api.types.is_bool_dtype(t)
           or pd.api.types.is_complex_dtype(t) for t in frame.dtypes):
        raise TypeError("selected columns must be real numeric values")
    frame = frame.astype(float)
    if np.isinf(frame.to_numpy()).any():
        raise ValueError("source values must be finite or missing")
    reducer = aggregation or source.reducer
    trailing = window_days is not None and cycle is None
    transforming = resample is not None or cycle is not None or trailing
    if transforming:
        if reducer is None:
            raise ValueError("unknown temporal semantics require explicit aggregation")
        frame, hours = _grid(frame, source, timestep_hours)
    elif regularize and source.temporal != "unknown" and len(frame) > 1:
        frame, _ = _grid(frame, source, timestep_hours)
    if resample is not None or cycle in ("day", "month") or trailing:
        frame, counts, coverage = _daily(frame, source, reducer, hours, min_coverage)
        # Chronological windows need earlier days outside the displayed selection.
        # Seasonal windows instead use the selected reference period as before.
        if trailing:
            frame, counts, coverage = _trailing(frame, window_days)
        frame = _select(frame, time_slice, water_year)
        counts, coverage = counts.loc[frame.index], coverage.loc[frame.index]
        if resample in ("month", "water_year") or cycle == "month":
            frame, counts, coverage = _periods(
                frame, "month" if cycle == "month" else resample,
                "sum" if reducer == "sum" else "mean", min_coverage)
    else:
        frame = _select(frame, time_slice, water_year)
        counts = frame.notna().astype(int)
        coverage = counts.astype(float)
    if cycle is not None:
        frame, counts, coverage = _cycle(frame, cycle, window_days)
    frame, units = _convert(frame, source.units, unit_system)
    return _Prepared(frame, counts, coverage, units)


def _prepare_sources(parent, kind, sources, **options):
    """Resolve registered names and prepare each source independently.

    Parameters
    ----------
    parent : AdjustQ, NwsrfsRun or Evaluation
        Owning object whose registered data and configuration are inspected.
    kind : str
        Parent discriminator: adjustq, nwsrfsrun or evaluation.
    sources : str or sequence of str
        Registered source name or nonempty sequence of registered names.
    **options : dict
        Preparation keyword options forwarded to _prepare for each resolved source.

    Returns
    -------
    list of tuple
        Ordered (source descriptor, _Prepared result) pairs, with each registered source prepared independently using the supplied options.
    """
    from .sources import _resolve
    options.setdefault("timestep_hours", getattr(parent, "dt_hours", None))
    return [(source, _prepare(source, data, **options))
            for source, data in _resolve(parent, kind, sources)]
