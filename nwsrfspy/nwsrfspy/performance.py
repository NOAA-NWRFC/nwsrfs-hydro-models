"""Grouped evaluation, paired calendar summaries, cumulative volumes, and metrics.

See :doc:`performance_references` for the publications behind these formulas.
"""

from datetime import date
from numbers import Real

import numpy as np
import pandas as pd
from scipy.stats import rankdata

# Public wildcard-import exports; explicit imports remain possible.
__all__ = ["Metric", "Groupings", "Evaluation"]

_DEFAULT_QUANTILES = (0, 50, 80, 90, 95, 100)


def _evaluation_grid(index, timestep):
    """Determine sampling cadence and phase for complete-period coverage.

    Parameters
    ----------
    index : pandas.DatetimeIndex
        Sorted, unique timestamps from the aligned evaluation.
    timestep : str or pandas.Timedelta or None
        Explicit fixed sampling interval, or None to infer it from the
        index frequency or smallest observed spacing.

    Returns
    -------
    tuple of (pandas.Timedelta, int)
        Grid spacing and phase in nanoseconds. Whole-day grids use the local
        calendar clock. Other intervals use elapsed time.
    """
    wall = index.tz_localize(None)
    day = pd.Timedelta(days=1)
    if timestep is not None:
        if isinstance(timestep, Real):
            raise TypeError("timestep must be a duration such as '6h' or '1D'")
        step = pd.Timedelta(timestep)
    elif isinstance(index.freq, pd.offsets.Day):
        step = pd.Timedelta(days=index.freq.n)
    elif index.freq is not None:
        try:
            step = pd.Timedelta(index.freq.nanos, unit="ns")
        except ValueError as exc:
            raise ValueError("evaluation coverage requires a fixed timestep") from exc
    elif len(index) > 1:
        wall_gaps = wall[1:] - wall[:-1]
        gaps = wall_gaps if (wall_gaps % day == pd.Timedelta(0)).all() else index[1:] - index[:-1]
        step = gaps.min()
    else:
        raise ValueError("supply timestep to calculate coverage from a single timestamp")
    if pd.isna(step) or step <= pd.Timedelta(0):
        raise ValueError("timestep must be a positive duration")
    clock = wall if step % day == pd.Timedelta(0) else index
    phase = clock[0].value % step.value
    if (clock.as_unit("ns").asi8 % step.value != phase).any():
        raise ValueError("evaluation timestamps must lie on one regular grid; supply timestep if needed")
    return step, phase


def _summary_expected(starts, period, step, phase):
    """Count sampling-grid positions in each complete calendar interval.

    Parameters
    ----------
    starts : pandas.DatetimeIndex
        Month starts or October water-year starts in the source timezone.
    period : {"month", "water_year"}
        Interval represented by each start.
    step : pandas.Timedelta
        Positive sampling interval.
    phase : int
        Sampling-grid phase in nanoseconds.

    Returns
    -------
    list of int
        Expected sample counts for the half-open intervals [start, end).
    """
    ends = starts + (pd.offsets.MonthBegin() if period == "month" else pd.DateOffset(years=1))
    if step % pd.Timedelta(days=1) == pd.Timedelta(0):
        starts, ends = starts.tz_localize(None), ends.tz_localize(None)
    # Difference of grid positions strictly before each boundary. This also
        # handles phase-offset samples and intervals that do not divide a day.
    spacing = step.value
    return [((end.value - phase - 1) // spacing - (start.value - phase - 1) // spacing)
            for start, end in zip(starts, ends)]


def _summary_bias(summary):
    """Compute unrounded percent bias from the means reported in each row.

    Parameters
    ----------
    summary : pandas.DataFrame
        Paired mean columns named mean_observed and mean_simulated.

    Returns
    -------
    pandas.Series
        Percent bias, with NaN for missing means or a zero observed mean.
    """
    observed = summary["mean_observed"]
    return 100 * (summary["mean_simulated"] - observed).div(observed.where(observed != 0))


def _volume_daily_pairs(data, flow_semantics, timestep):
    """Form daily means on jointly valid sampling windows.

    Parameters
    ----------
    data : pandas.DataFrame
        Aligned observed and simulated rates with a DatetimeIndex, in
        observation–simulation column order.
    flow_semantics : {"daily_mean", "instantaneous"}
        Interpretation of the aligned rates.
    timestep : str or pandas.Timedelta or None
        Fixed instantaneous sampling interval or None to infer it.

    Returns
    -------
    tuple of (pandas.DataFrame, pandas.Series, int)
        Daily paired rates, counts of valid matched samples per day, and
        the number of samples expected in each day. Timestamp-incomplete
        instantaneous boundary days are omitted.
    """
    from ._utils import _daily_mean, _integer_hours

    index = data.index
    paired = data.where(data.notna().all(axis=1), axis=0)
    if flow_semantics == "daily_mean":
        if not index.equals(index.normalize()):
            raise ValueError("daily mean flows must be labeled at local midnight")
        if len(index):
            days = pd.date_range(index[0], index[-1], freq="D", name=index.name)
            paired = paired.reindex(days)
        return paired, paired.iloc[:, 0].notna().astype("int64"), 1

    if len(index) < 2:
        return paired.iloc[:0], pd.Series(index=index[:0], dtype="int64"), 1
    step, _ = _evaluation_grid(index, timestep)
    if step % pd.Timedelta(hours=1):
        raise ValueError("instantaneous timestep must be a whole number of hours that divides 24")
    hours = _integer_hours(step // pd.Timedelta(hours=1), "instantaneous timestep")
    day = pd.Timedelta(days=1)
    grid = pd.date_range(index[0], index[-1], freq=step, name=index.name)
    wall = grid.tz_localize(None)
    if ((wall[1:] - wall[:-1] != step) | (grid[1:] - grid[:-1] != step)).any():
        raise ValueError("instantaneous volume requires UTC or a fixed offset across the record")
    paired = paired.reindex(grid)

    if step == day:
        if not grid.equals(grid.normalize()):
            raise ValueError("24-hour instantaneous samples must be at local midnight")
        # A 24-hour instantaneous window needs both endpoints, whereas the
        # daily-mean helper treats a 24-hour input value as a daily mean.
        valid = paired.iloc[:, 0].notna().astype("int64")
        counts = valid + valid.shift(-1, fill_value=0)
        means = paired * 0.5 + paired.shift(-1) * 0.5
        return means.iloc[:-1], counts.iloc[:-1], 2

    samples_per_day = int(24 // hours)
    expected = samples_per_day + int((grid == grid.normalize()).any())
    if len(grid) < samples_per_day:
        return paired.iloc[:0], pd.Series(index=grid[:0], dtype="int64"), expected
    means, counts = _daily_mean(paired, return_counts=True)
    return means, counts.iloc[:, 0], expected


class Evaluation:
    """Evaluate aligned flow pairs, summarize calendar periods, and integrate volumes.

    Parameters
    ----------
    data : pandas.DataFrame
        Time-series frame accepted by :class:`Groupings`.
    observed, simulated : str
        Names of the observed and simulated numeric columns. Missing pairs are
        removed independently within each group. Infinite values are rejected.

    Examples
    --------
    >>> data = pd.DataFrame(
    ...     {"obs": [1, 2, 3], "sim": [1, 2, 3]},
    ...     index=pd.date_range("2025-10-01", periods=3),
    ... )
    >>> evaluation = Evaluation(data, observed="obs", simulated="sim")
    >>> result = evaluation.evaluate(grouping="water_year", metrics=["nse", "kge"])
    >>> print(result.to_string())  # doctest: +NORMALIZE_WHITESPACE
                n  mean_observed  mean_simulated  nse  kge
    water_year
    2026        3            2.0             2.0  1.0  1.0
    """

    _METRICS = (
        "me", "mae", "mse", "rmse", "ub_rmse", "nrmse", "pbias", "npbias",
        "rsr", "r_sd", "nse", "m_nse", "r_nse", "w_nse", "ws_nse", "d",
        "dr", "md", "rd", "cp", "r_pearson", "r_spearman", "r2", "br2",
        "ve", "kge", "kge_lf", "kge_np", "kge_km", "lme", "lce",
    )

    @property
    def plot(self):
        """Plotting source catalog bound to this object; no outputs are cached."""
        from .plots import PlotAccessor

        return PlotAccessor(self, "evaluation")

    def __init__(self, data, observed, simulated):
        # Composition: Evaluation owns a grouper and creates a Metric per group.
        self._spinup_years = 0  # Directly supplied pairs have no run spin-up.
        self.groupings = Groupings(data)
        for name in (observed, simulated):
            if name not in data.columns:
                raise ValueError(f"column {name!r} is missing from data")
        # Validate even records that may be excluded from a seasonal grouping.
        Metric(data[observed], data[simulated])
        self.observed = observed
        self.simulated = simulated

    @property
    def spinup_years(self):
        """Number of initial water years excluded when creating this snapshot."""
        return self._spinup_years

    @property
    def data(self):
        """Copy of the observed and simulated columns, retaining missing pairs.

        Returns
        -------
        pandas.DataFrame
            The two columns used for evaluation, in observation–simulation
            order. Editing this copy does not change the evaluator. Evaluators
            constructed with :meth:`from_run` use ``observed`` and ``simulated``
            as column names and represent a snapshot of the run.
        """
        return self.groupings._data.loc[:, [self.observed, self.simulated]].copy()

    def paired_summary(self, period="month", *, min_coverage=1.0, timestep=None):
        """Summarize matched discharge pairs for actual months or water years.

        Both means use the same timestamps with observed and simulated values.
        Values receive equal weight at their existing cadence. The method uses
        the aligned snapshot and preserves the alignment and temporal meaning
        of daily means or instantaneous samples.

        Parameters
        ----------
        period : {"month", "water_year"}, default "month"
            Calendar period to summarize. Water years run October–September.
        min_coverage : float, default 1.0
            Minimum fraction of the complete period's expected sampling grid
            occupied by valid pairs. Zero permits any period with at least one pair.
        timestep : str or pandas.Timedelta, optional
            Sampling interval, such as "6h" or "1D". Daily run evaluations
            default to a calendar day. Otherwise use the fixed index frequency
            or smallest spacing. Supply the native interval when gaps obscure
            the cadence or a single timestamp has no frequency.

        Returns
        -------
        pandas.DataFrame
            Actual months are labeled by month start on a DatetimeIndex named
            ``month``; water years use integer ending years named ``water_year``.
            Include every period from the first through the last timestamp.
            Columns are ``n`` (valid pairs), ``n_expected`` (full-period grid
            size), ``coverage`` (their ratio), ``mean_observed``,
            ``mean_simulated``, and ``pbias``. Empty or ineligible periods
            retain counts and coverage with missing means and bias. Coverage
            is missing for a period with no expected samples. Bias is
            ``100 * (sim - obs) / obs`` from the returned means and is missing
            when the observed mean is zero. ``attrs["units"]`` maps the means
            to cfs for run evaluations or None for directly supplied data,
            ``pbias`` to percent, and counts and coverage to dimensionless units.

        Notes
        -----
        Whole-day grids follow local calendar time. Other grids use fixed
        elapsed intervals, with period boundaries in the data timezone. Both
        missing timestamps and incomplete pairs reduce coverage.
        Use ``evaluate()`` for metrics within groups of original records. Use
        ``Metric`` on these paired means to calculate a metric across periods.
        """
        if period not in ("month", "water_year"):
            raise ValueError("period must be 'month' or 'water_year'")
        if (isinstance(min_coverage, (bool, np.bool_)) or not isinstance(min_coverage, Real)
                or not 0 <= min_coverage <= 1):
            raise ValueError("min_coverage must be between 0 and 1")

        data = self.data
        semantics = getattr(self, "_plot_flow_semantics", None)
        frequency = "MS" if period == "month" else "YS-OCT"
        counts = data.resample(frequency).size()
        starts = counts.index
        expected = []
        if not data.empty:
            if timestep is None and semantics == "daily_mean":
                timestep = pd.Timedelta(days=1)
            step, phase = _evaluation_grid(data.index, timestep)
            expected = _summary_expected(starts, period, step, phase)

        if period == "water_year":
            years = pd.Index(starts.year + 1, name="water_year", dtype="int64")
            # The existing water-year evaluation already supplies matched
            # counts and means. Coverage also requires absent years.
            summary = self.evaluate("water_year", metrics="pbias").reindex(years)
            summary = summary.drop(columns="pbias")
            summary["n"] = summary["n"].fillna(0).astype("int64")
        else:
            means = ["mean_observed", "mean_simulated"]
            samples = pd.DataFrame(data.to_numpy(dtype=float, na_value=np.nan),
                                   index=data.index, columns=means)
            groups = samples.where(samples.notna().all(axis=1), axis=0).resample(frequency)
            summary = groups.mean().rename_axis("month")
            summary["n"] = groups.count()[means[0]]

        summary["n_expected"] = np.asarray(expected, dtype="int64")
        summary["coverage"] = summary["n"].div(summary["n_expected"].replace(0, np.nan))
        eligible = (summary["n"] > 0) & (summary["coverage"] >= min_coverage)
        means = ["mean_observed", "mean_simulated"]
        summary[means] = summary[means].where(eligible, axis=0)
        summary["pbias"] = _summary_bias(summary)
        summary = summary[["n", "n_expected", "coverage", *means, "pbias"]]
        flow_unit = "cfs" if semantics else None
        summary.attrs["units"] = {
            "n": "1", "n_expected": "1", "coverage": "1",
            "mean_observed": flow_unit, "mean_simulated": flow_unit, "pbias": "%",
        }
        return summary

    def monthly_climatology(self, *, min_coverage=1.0, timestep=None):
        """Average eligible actual-month paired means by calendar month.

        Each eligible actual month receives equal weight. Coverage is applied
        before averaging across years. Compute percent bias from the resulting
        climatological means.

        Parameters
        ----------
        min_coverage : float, default 1.0
            Minimum pair coverage for each actual month, as in
            :meth:`paired_summary`.
        timestep : str or pandas.Timedelta, optional
            Sampling interval passed to :meth:`paired_summary`.

        Returns
        -------
        pandas.DataFrame
            Twelve rows indexed by calendar month number (October through
            September). ``n`` and ``n_expected`` sum valid pairs and expected
            samples across all actual months in each group. ``coverage`` is
            their ratio. ``n_used`` counts pairs in eligible months only.
            ``n_periods`` and ``n_periods_expected`` count eligible and total
            actual months. ``mean_observed``, ``mean_simulated``, and ``pbias``
            are missing if no month is eligible. Bias is also missing when
            the climatological observed mean is zero. Units are available
            in ``attrs["units"]``.
        """
        monthly = self.paired_summary("month", min_coverage=min_coverage, timestep=timestep)
        month = monthly.index.month
        labels = pd.Index([10, 11, 12, 1, 2, 3, 4, 5, 6, 7, 8, 9], name="month")
        groups = monthly.groupby(month)
        summary = groups[["n", "n_expected"]].sum().reindex(labels, fill_value=0)
        summary["coverage"] = summary["n"].div(summary["n_expected"].replace(0, np.nan))
        eligible = monthly[["mean_observed", "mean_simulated"]].notna().all(axis=1)
        summary["n_used"] = monthly["n"].where(eligible, 0).groupby(month).sum().reindex(
            labels, fill_value=0)
        summary["n_periods"] = eligible.groupby(month).sum().reindex(labels, fill_value=0)
        summary["n_periods_expected"] = groups.size().reindex(labels, fill_value=0)
        means = ["mean_observed", "mean_simulated"]
        summary[means] = groups[means].mean().reindex(labels)
        summary["pbias"] = _summary_bias(summary)
        summary.attrs["units"] = {**monthly.attrs["units"], "n_used": "1",
                                  "n_periods": "1", "n_periods_expected": "1"}
        return summary

    def cumulative_volume(self, *, time_slice=None, volume_unit="cfs-days",
                          flow_semantics=None, flow_unit=None, timestep=None):
        """Integrate paired daily discharge and accumulate volume and error.

        Integrate both series over the same complete days. Cumulative values
        sum eligible days within the selection. Missing days show NaN and the
        next eligible day resumes from the last valid total.

        Parameters
        ----------
        time_slice : slice, optional
            Select output day-start labels before accumulation, inclusive of
            date-only end strings. Form daily means before applying this slice
            so neighboring samples can complete a selected day.
        volume_unit : {"cfs-days", "acre-ft", "m3"}, default "cfs-days"
            Unit for all daily and cumulative volumes and signed errors.
        flow_semantics : {"daily_mean", "instantaneous"}, optional
            Temporal meaning of directly supplied rates. For evaluations
            created from a run, use the known semantics of the aligned pairs.
        flow_unit : {"cfs", "cms"}, optional
            Units of both directly supplied rate columns. For run evaluations,
            the native unit is cfs.
        timestep : str or pandas.Timedelta, optional
            Native instantaneous sampling interval, such as "6h", when cadence
            cannot be inferred reliably. Use whole-hour intervals dividing 24.
            Daily mean inputs already represent calendar days.

        Returns
        -------
        pandas.DataFrame
            Day-start DatetimeIndex named ``date`` in the input timezone.
            ``n`` and ``n_expected`` count matched and expected samples per
            day, including shared midnight endpoints where applicable.
            ``coverage`` is their ratio. Daily columns are ``observed_volume``,
            ``simulated_volume``, and ``volume_error``. Cumulative columns are
            ``cumulative_observed``, ``cumulative_simulated``, and
            ``cumulative_error``. Both errors are simulation minus observation.
            A cumulative value includes the entire day at its label and all
            earlier eligible days in the selection.
            ``attrs["units"]`` records the units for each column.

        Notes
        -----
        Daily means are multiplied by the elapsed length of their calendar
        days. Instantaneous subdaily rates use the existing daily-mean
        convention, including weighted midnight endpoints or complete
        phase-offset days, on a grid without daylight-saving changes.
        Twenty-four-hour instantaneous rates require midnight endpoints
        and are integrated with the trapezoidal rule. Incomplete outer
        instantaneous days due to record extent are omitted. Missing
        timestamps and incomplete pairs within represented days reduce
        coverage and leave both daily volumes missing.
        """
        rate_to_cfs = {"cfs": 1.0, "cms": 1 / 0.028316846592}
        cfs_day_to_volume = {"cfs-days": 1.0, "acre-ft": 86400 / 43560,
                             "m3": 86400 * 0.028316846592}
        if volume_unit not in cfs_day_to_volume:
            raise ValueError("volume_unit must be 'cfs-days', 'acre-ft', or 'm3'")
        known_semantics = getattr(self, "_plot_flow_semantics", None)
        if known_semantics is not None:
            if flow_semantics not in (None, known_semantics) or flow_unit not in (None, "cfs"):
                raise ValueError("flow semantics and units must match the run evaluation")
            flow_semantics, flow_unit = known_semantics, "cfs"
        if flow_semantics not in ("daily_mean", "instantaneous"):
            raise ValueError("flow_semantics must be 'daily_mean' or 'instantaneous'")
        if flow_unit not in rate_to_cfs:
            raise ValueError("flow_unit must be 'cfs' or 'cms'")
        if flow_semantics == "daily_mean" and timestep is not None:
            raise ValueError("timestep applies only to instantaneous flows")
        if time_slice is not None and (not isinstance(time_slice, slice) or time_slice.step is not None):
            raise ValueError("time_slice must be a date slice without a step")

        pairs = self.data.astype(float)
        pairs.columns = ["observed_volume", "simulated_volume"]
        daily, n, expected = _volume_daily_pairs(pairs, flow_semantics, timestep)
        duration = pd.Series((daily.index + pd.DateOffset(days=1) - daily.index)
                             / pd.Timedelta(days=1), index=daily.index)
        factor = rate_to_cfs[flow_unit] * cfs_day_to_volume[volume_unit]
        result = daily.mul(duration * factor, axis=0)
        result.insert(0, "coverage", n / expected)
        result.insert(0, "n_expected", expected)
        result.insert(0, "n", n)
        if time_slice is not None:
            result = result.loc[time_slice].copy()
        result["volume_error"] = result["simulated_volume"] - result["observed_volume"]
        daily_columns = ["observed_volume", "simulated_volume", "volume_error"]
        cumulative_columns = ["cumulative_observed", "cumulative_simulated", "cumulative_error"]
        # Skip ineligible days in the running sum while keeping their rows missing.
        result[cumulative_columns] = result[daily_columns].cumsum(skipna=True)
        result = result.rename_axis("date")
        result.attrs["units"] = {
            "n": "1", "n_expected": "1", "coverage": "1",
            **dict.fromkeys([*daily_columns, *cumulative_columns], volume_unit),
        }
        return result

    @staticmethod
    def _run_flow(source, name, timezone=None, *, check_timezone=False):
        """Copy and validate a run's flow series before timestamp alignment."""
        if source is None:
            raise ValueError(f"{name} is not available")
        if isinstance(source, pd.DataFrame):
            if not source.columns.is_unique:
                raise ValueError(f"{name} must have unique column names")
            if "flow_cfs" in source.columns:
                source = source["flow_cfs"]
            elif source.shape[1] == 1:
                source = source.iloc[:, 0]
            else:
                raise ValueError(f"{name} must have a flow_cfs column or a single flow column")
        if not isinstance(source, pd.Series):
            raise TypeError(f"{name} must be a Series or DataFrame")
        if source.empty:
            raise ValueError(f"{name} is empty")
        index = source.index
        if not isinstance(index, pd.DatetimeIndex):
            raise TypeError(f"{name} must have a DatetimeIndex")
        if index.hasnans or not index.is_unique or not index.is_monotonic_increasing:
            raise ValueError(f"{name} timestamps must be unique, nonmissing and increasing")
        if check_timezone and str(index.tz) != str(timezone):
            raise ValueError(f"{name} and simulation must use the same timezone")
        if (not pd.api.types.is_numeric_dtype(source.dtype)
                or pd.api.types.is_bool_dtype(source.dtype)
                or pd.api.types.is_complex_dtype(source.dtype)):
            raise TypeError(f"{name} must contain real numeric flows")
        values = source.to_numpy(dtype=float, na_value=np.nan)
        if np.isinf(values).any():
            raise ValueError(f"{name} must not contain infinities")
        return pd.Series(values.copy(), index=index.as_unit("ns"), name=source.name)

    # Alternative constructor: cls is the class, rather than an existing instance.
    @classmethod
    def from_run(cls, run, observations="daily_flow", *, tolerance="15min",
                 adjustq_options=None, spinup_years=None):
        """Prepare aligned flow pairs from a simulation run.

        Parameters
        ----------
        run : nwsrfspy.simulation.NwsrfsRun
            Run whose current simulated flow is copied for evaluation.
        observations : {'daily_flow', 'inst_flow', 'adjustq'}, default 'daily_flow'
            Daily observations are paired by date with simulated daily means
            from complete windows. Subdaily grids with midnight samples give
            half weight to both midnight endpoints and full weight to interior
            samples. Other subdaily grids use calendar-day arithmetic means;
            24-hour values are used directly.
            Instantaneous observations are matched directly to simulation
            timestamps. AdjustQ combines the selected observation sources with
            simulation always excluded from the adjustment calculation.
        tolerance : str or pandas.Timedelta, default '15min'
            Maximum distance for nearest instantaneous matching, inclusive.
            Ties favor the earlier observation. Matched zero flows are retained;
            matched missing values remain missing, without seeking a farther
            observation. Only used with ``inst_flow``.
        adjustq_options : dict, optional
            Keyword arguments for ``run.adjustq``; only allowed with ``adjustq``.
            ``include_sim`` may only be False. The adjustment timestep must match
            the simulation. Source-selection flags can exclude daily or
            instantaneous observations, but at least one source must be available.
        spinup_years : int, optional
            Defaults to the run's setting. Omit initial water years starting
            with the year containing the first simulation timestamp. Use 0
            for the full record. Filtering follows observation alignment.

        Returns
        -------
        Evaluation
            Snapshot with ``observed`` and ``simulated`` columns accessible via
            :attr:`data`. After spin-up, pairs use the simulation grid or its
            complete daily means. Unmatched observations remain NaN.

        Raises
        ------
        ValueError
            Sources are unavailable, timestamps or timezones are incompatible,
            options are invalid, or simulation is requested in AdjustQ.
        TypeError
            Flow inputs or options have unsupported types.

        Notes
        -----
        No observation extrapolation or interpolation is performed by the
        alignment step. AdjustQ retains its own observation-processing behavior,
        including excluding zero instantaneous observations. Observation-only
        AdjustQ uses the simulation timestamps as its explicit grid, including
        offsets from midnight, without receiving any simulated flow values.
        Create a new evaluator after updating the run's parameters or inputs.
        """
        from . import _utils

        if observations not in ("daily_flow", "inst_flow", "adjustq"):
            raise ValueError("observations must be 'daily_flow', 'inst_flow', or 'adjustq'")
        if adjustq_options is not None and observations != "adjustq":
            raise ValueError("adjustq_options is only supported with observations='adjustq'")
        if adjustq_options is not None and not isinstance(adjustq_options, dict):
            raise TypeError("adjustq_options must be a dictionary")
        # None/empty options become {}; dict() copies keys so pop() cannot alter caller options.
        options = dict(adjustq_options or {})
        # pop removes and returns the supplied value; False is only the missing-key default.
        include_sim = options.pop("include_sim", False)
        if not isinstance(include_sim, (bool, np.bool_)) or include_sim:
            raise ValueError("include_sim must be False for evaluation")

        # Validate simulation first to establish the reference timezone for observations.
        sim = cls._run_flow(run.sim, "simulated")
        if spinup_years is None:
            spinup_years = getattr(run, "spinup_years", 0)
        spinup_years = _utils._spinup_years(spinup_years)
        start = sim.index[0]
        timezone = sim.index.tz

        # Closure: cls, run and timezone come from this enclosing from_run() call.
        # Reuse flow validation, adding a timezone comparison for each observation source.
        def read_source(name):
            return cls._run_flow(getattr(run, name, None), name,
                                 timezone, check_timezone=True)

        if observations == "daily_flow":
            obs = read_source("daily_flow")
            if not obs.index.equals(obs.index.normalize()):
                raise ValueError("daily_flow timestamps must be at midnight")
            sim = _utils._daily_mean(sim)
            obs = obs.reindex(sim.index)
        elif observations == "inst_flow":
            obs = read_source("inst_flow")
            obs = _utils._nearest_flow(sim.index, obs, tolerance=tolerance)
        else:
            available = False
            for name in ("daily_flow", "inst_flow"):
                # get leaves options unchanged; absent source-selection keys default to True.
                selected = options.get(f"include_{name}", True)
                if not isinstance(selected, (bool, np.bool_)):
                    raise TypeError(f"include_{name} must be a boolean")
                if selected and getattr(run, name, None) is not None:
                    source = read_source(name)
                    if name == "daily_flow" and not source.index.equals(source.index.normalize()):
                        raise ValueError("daily_flow timestamps must be at midnight")
                    available = True
            if not available:
                raise ValueError("no selected observation source is available for AdjustQ")
            if "grid" in options:
                raise ValueError("evaluation supplies its grid from simulation; do not override grid")
            # Pass timestamps, not simulated values: this preserves offset grids without
            # introducing simulation into the observation target. No midnight alignment is required.
            adjusted = run.adjustq(include_sim=False, grid=sim.index, **options)
            obs = cls._run_flow(adjusted, "adjustq", timezone, check_timezone=True)
            obs = obs.reindex(sim.index)

        paired = pd.DataFrame({"observed": obs, "simulated": sim}, index=sim.index)
        paired = _utils._after_spinup(paired, start, spinup_years)
        result = cls(paired, observed="observed", simulated="simulated")
        result._spinup_years = spinup_years
        # Private flow provenance for summaries and plotting. Directly
        # constructed evaluators deliberately have unknown units/semantics.
        result._plot_flow_semantics = (
            "daily_mean" if observations == "daily_flow" else "instantaneous")
        return result

    # The bare * makes the remaining options keyword-only.
    def evaluate(self, grouping="period_of_record", metrics=('pbias',"nse", "r2", "kge"), *,
                 window_days=15, metric_options=None, quantiles=_DEFAULT_QUANTILES,
                 date_slice=None, rolling_mode="seasonal"):
        """Return one row per group, with flow summaries, counts and metrics.

        Parameters
        ----------
        grouping : str, default 'period_of_record'
            Grouping name accepted by :meth:`Groupings.groups`.
        metrics : sequence of str or str, default ('pbias', 'nse', 'r2', 'kge')
            Scalar :class:`Metric` method names, in desired column order.
            Names must be unique. ``gof`` is not a scalar metric.
        window_days : int, default 15
            Backward calendar-day window size for ``rolling``, including the anchor date.
        rolling_mode : {"seasonal", "chronological"}, default "seasonal"
            For ``rolling``, pool seasonal positions across years or select actual
            trailing calendar-day windows. Chronological metrics use original
            valid pairs, without daily aggregation; see :meth:`Groupings.groups`.
        metric_options : dict, optional
            Per-metric keyword arguments, for example
            ``{'kge': {'method': '2012'}, 'npbias': {'dec': None}}``.
        quantiles : sequence of float, default (0, 50, 80, 90, 95, 100)
            Percentile boundaries for ``flow_quantile``; see
            :meth:`Groupings.groups` for boundary and tie handling. Thresholds
            use all nonmissing observed flows, independently of missing simulated
            flows. Metrics then use only valid pairs within each band.
        date_slice : tuple or list of two str, optional
            Recurring inclusive ``(start, end)`` dates in ``MM-DD`` format,
            for example ``("04-01", "09-30")`` for April–September. Supported
            with ``period_of_record`` (pool all selected records) and
            ``water_year`` (evaluate selected records within each water year).
            See :meth:`Groupings.groups` for calendar and empty-group behavior.

        Returns
        -------
        pandas.DataFrame
            Index contains group labels, named after the grouping. Column ``n``
            counts valid pairs. Non-quantile groups include ``mean_observed``
            and ``mean_simulated``, computed from those same pairs (NaN when
            none remain). Flow-quantile groups instead include ``quantile_min``
            and ``quantile_max``: the observed-flow thresholds defining each
            band, not the extrema of its retained records. Thresholds remain
            available for empty bands, or are NaN when all observations are
            missing. Summary columns use input flow units. Remaining columns
            use the requested metric names.
            Even one metric or an empty input returns a DataFrame. Values are
            not additionally rounded; individual metric defaults still apply.

        Notes
        -----
        ``cp`` is rejected for seasonal and flow-quantile groupings and whenever
        ``date_slice`` is supplied, because selected periods can create artificial
        persistence transitions. For chronological rolling, unsliced period-of-record
        and water-year groups it retains Metric's consecutive-retained-pair semantics; gaps in
        the original data are not filled.
        """
        # inspect is standard-library introspection; signature reads callable parameters.
        from inspect import signature

        # Wrap a single name; list("nse") would incorrectly split it into characters.
        names = [metrics] if isinstance(metrics, str) else list(metrics)
        if not names or any(name not in self._METRICS for name in names):
            raise ValueError(f"metrics must contain names from {self._METRICS}")
        if len(set(names)) != len(names):
            raise ValueError("metric names must be unique")
        if "cp" in names and (
            date_slice is not None
            or grouping in ("month", "month_day", "flow_quantile")
            or (grouping == "rolling" and rolling_mode == "seasonal")
        ):
            raise ValueError("cp is not supported for discontinuous groups")
        options = {} if metric_options is None else metric_options
        # Iterating a dict yields its keys; any() flags options for an unrequested metric.
        if not isinstance(options, dict) or any(name not in names for name in options):
            raise ValueError("metric_options must map selected metric names to keyword dictionaries")
        for name in names:
            # {} is an empty dictionary (an empty set is set()); absent options use defaults.
            kwargs = options.get(name, {})
            if not isinstance(kwargs, dict):
                raise TypeError("each metric's options must be a dictionary")
            # getattr selects Metric.kge, etc.; signature().bind checks arguments without
            # executing the method. None fills self; **kwargs expands keyword arguments.
            # Catch invalid argument names even when there are no water years.
            signature(getattr(Metric, name)).bind(None, **kwargs)

        summary_columns = (
            ["quantile_min", "quantile_max"] if grouping == "flow_quantile"
            else ["mean_observed", "mean_simulated"]
        )
        labels, rows = [], []
        for label, frame in self.groupings.groups(
            grouping, window_days=window_days,
            flow_column=self.observed, quantiles=quantiles, date_slice=date_slice,
            rolling_mode=rolling_mode,
        ):
            # frame is this group's DataFrame; the stored column names select its two Series.
            fit = Metric(frame[self.observed], frame[self.simulated])
            labels.append(label)
            if grouping == "flow_quantile":
                # Group metadata becomes columns in the returned evaluation table.
                summary = [frame.attrs[column] for column in summary_columns]
            else:
                # Use the same valid pairs as the metrics, avoiding a second missing-data filter.
                summary = [fit._mean(fit.observed), fit._mean(fit.simulated)]
            rows.append([fit.observed.size, *summary] + [
                getattr(fit, name)(**options.get(name, {})) for name in names
            ])
        # Always return a DataFrame: one row per group, even with only one requested metric.
        index = (pd.DatetimeIndex(labels, tz=self.groupings._data.index.tz, name=grouping)
                 if grouping == "rolling" and rolling_mode == "chronological"
                 else pd.Index(labels, name=grouping))
        result = pd.DataFrame(rows, index=index,
                              columns=["n", *summary_columns, *names])
        return result.astype({
            "n": "int64",
            **{name: "float64" for name in [*summary_columns, *names]},
        })

class Groupings:
    """Select time-series records without aggregating or averaging flows.

    Parameters
    ----------
    data : pandas.DataFrame
        Frame with a unique, nonmissing DatetimeIndex. A copy is sorted in
        chronological order. Calendar boundaries use the index's timezone.

    Notes
    -----
    Seasonal daily groups use a 365-day calendar: February 29 is excluded from
    ``month_day`` and seasonal ``rolling`` only. All other groupings retain leap days
    when they fall within the requested ``date_slice``.
    """

    _KINDS = (
        "period_of_record", "water_year", "month", "month_day", "rolling",
        "flow_quantile",
    )
    _QUANTILES = _DEFAULT_QUANTILES
    _CALENDAR = pd.date_range("2001-10-01", "2002-09-30", freq="D").strftime("%m-%d")

    def __init__(self, data):
        if not isinstance(data, pd.DataFrame):
            raise TypeError("data must be a pandas DataFrame")
        if not isinstance(data.index, pd.DatetimeIndex):
            raise TypeError("data must have a DatetimeIndex")
        if data.index.hasnans or not data.index.is_unique:
            raise ValueError("timestamps must be unique and nonmissing")
        if not data.columns.is_unique:
            raise ValueError("column names must be unique")
        self._data = data.sort_index().copy(deep=True)

    def groups(self, grouping="period_of_record", *, window_days=15,
               flow_column=None, quantiles=_QUANTILES, date_slice=None,
               rolling_mode="seasonal"):
        """Yield ``(label, DataFrame)`` pairs for the selected grouping.

        Parameters
        ----------
        grouping : str, default 'period_of_record'
            ``period_of_record`` yields all records; ``water_year`` yields each
            October–September year labeled by its ending year. ``month`` pools
            across years, labeled 10, 11, 12, 1, ..., 9. ``month_day`` pools by
            MM-DD, ordered October–September. ``rolling`` groups records in
            trailing day windows defined by ``window_days`` and ``rolling_mode``.
            ``flow_quantile`` pools records by flow percentile bands over the
            entire period of record, in increasing flow order.
        window_days : int, default 15
            Width of each rolling window in calendar days, from 1 to 365,
            including the day that labels the window.
        rolling_mode : {"seasonal", "chronological"}, default "seasonal"
            Controls which records belong to each window for ``grouping="rolling"``.

            - ``"seasonal"`` yields one window per month and day in October–September
              order. A 15-day window labeled ``"10-01"`` pools records from September
              17 through October 1 across all years. Windows wrap across
              September–October and December–January. They skip February 29.
            - ``"chronological"`` yields one window per actual date from the first
              through the last source date, including dates with no records. A
              15-day window labeled October 1, 2025 uses records from September
              17 through October 1, 2025. Windows can cross year and water-year
              boundaries, retain leap days, and can be shorter at the start of
              the record. Each label is local midnight, and each window includes
              the full anchor day up to the next local midnight, including when
              the clock changes for daylight saving time.
        flow_column : str, optional
            Required for ``flow_quantile``: numeric column defining the bands.
            Missing flows are excluded; infinite flows are rejected.
        quantiles : sequence of float, default (0, 50, 80, 90, 95, 100)
            Percentile boundaries for ``flow_quantile``, strictly increasing
            from 0 to 100. Thresholds use linear interpolation of all nonmissing
            flows in ``flow_column``.
        date_slice : tuple or list of two str, optional
            Recurring inclusive ``(start, end)`` in ``MM-DD`` format. Only
            supported with ``period_of_record`` and ``water_year``. For example,
            ``("04-01", "09-30")`` selects April–September in every year;
            ``("11-01", "03-31")`` wraps across December–January. Both boundary
            dates include every time of day in the index's timezone. Equal
            bounds select one calendar day. February 29 is valid and is selected
            only in leap years. Omit this option to retain all dates.

        Yields
        ------
        tuple
            Group label and a copy of its records, retaining timestamp order.
            Month and daily groupings include empty groups. Water years include
            only years present in the original data; partial years are retained,
            including empty groups when no records match ``date_slice``.
            Flow-quantile groups also include empty bands. Their DataFrame
            ``attrs`` contain ``quantile_min`` and ``quantile_max``, the flow
            thresholds defining the band (NaN if no observations are available).

        Notes
        -----
        Quantile bands include their upper threshold and exclude their lower
        threshold, except the first includes the minimum. Ties stay together
        in the lowest matching band; duplicate thresholds may leave empty
        bands.
        A date slice does not change water-year boundaries: a season crossing
        September–October is split between its corresponding water years.
        """
        if grouping not in self._KINDS:
            raise ValueError(f"grouping must be one of {self._KINDS}")
        if rolling_mode not in ("seasonal", "chronological"):
            raise ValueError("rolling_mode must be seasonal or chronological")
        if rolling_mode != "seasonal" and grouping != "rolling":
            raise ValueError("rolling_mode='chronological' requires grouping='rolling'")
        if grouping == "rolling" and (
            isinstance(window_days, (bool, np.bool_))
            or not isinstance(window_days, (int, np.integer))
            or not 1 <= window_days <= 365
        ):
            raise ValueError("window_days must be an integer between 1 and 365")
        data = self._data
        keep = np.ones(len(data), dtype=bool)
        if date_slice is not None:
            if grouping not in ("period_of_record", "water_year"):
                raise ValueError(
                    "date_slice is only supported with period_of_record or water_year"
                )
            if not isinstance(date_slice, (tuple, list)) or len(date_slice) != 2:
                raise ValueError("date_slice must contain two MM-DD strings")
            bounds = []
            for boundary in date_slice:
                if (not isinstance(boundary, str) or len(boundary) != 5
                        or boundary[2] != "-"):
                    raise ValueError("date_slice bounds must be valid MM-DD strings")
                try:
                    # A leap-year reference permits February 29 without shifting other dates.
                    parsed = date.fromisoformat(f"2000-{boundary}")
                except ValueError as exc:
                    raise ValueError("date_slice bounds must be valid MM-DD strings") from exc
                bounds.append(parsed.month * 100 + parsed.day)
            start, end = bounds
            month_day = data.index.month * 100 + data.index.day
            if start <= end:
                keep = (month_day >= start) & (month_day <= end)
            else:
                keep = (month_day >= start) | (month_day <= end)
        # yield makes this a generator: each caller iteration gets one (label, frame),
        # then execution pauses here until the next group is requested.
        if grouping == "period_of_record":
            yield "all", data.loc[keep].copy()
        elif grouping == "water_year":
            years = data.index.year + (data.index.month >= 10)
            for year in np.unique(years):
                yield int(year), data.loc[(years == year) & keep].copy()
        elif grouping == "month":
            for month in (10, 11, 12, 1, 2, 3, 4, 5, 6, 7, 8, 9):
                yield month, data.loc[data.index.month == month].copy()
        elif grouping == "rolling" and rolling_mode == "chronological":
            if data.empty:
                return
            # Share membership bounds with plotting's compiled daily reductions.
            anchors, left, right = self._chronological_bounds(data.index, window_days)
            for anchor, first, last in zip(anchors, left, right):
                yield anchor, data.iloc[first:last].copy()
        elif grouping == "flow_quantile":
            if flow_column is None or flow_column not in data.columns:
                raise ValueError("flow_column must name a column in data")
            boundaries = np.asarray(quantiles, dtype=float)
            if (
                boundaries.ndim != 1 or boundaries.size < 2
                or not np.isfinite(boundaries).all()
                or boundaries[0] != 0 or boundaries[-1] != 100
                or not (np.diff(boundaries) > 0).all()
            ):
                raise ValueError("quantiles must strictly increase from 0 to 100")
            flow = data[flow_column].to_numpy(dtype=float, na_value=np.nan)
            if np.isinf(flow).any():
                raise ValueError("flow_column must not contain infinities")
            valid = ~np.isnan(flow)
            bands = np.full(len(data), -1, dtype=int)
            thresholds = np.full(boundaries.size, np.nan)
            if valid.any():
                thresholds = np.percentile(flow[valid], boundaries, method="linear")
                # Four internal flow thresholds define five zero-based bands. left puts
                # exact threshold matches in the lower band; index 4 is the highest band.
                bands[valid] = np.searchsorted(thresholds[1:-1], flow[valid], side="left")
            for band, (low, high) in enumerate(zip(boundaries[:-1], boundaries[1:])):
                group = data.loc[bands == band].copy()
                # attrs is DataFrame metadata, not columns; retain bounds even for empty bands.
                group.attrs.update(
                    quantile_min=float(thresholds[band]),
                    quantile_max=float(thresholds[band + 1]),
                )
                # :g omits trailing decimal zeros, e.g. 50.0 becomes 50 in the label.
                yield f"q{low:g}-q{high:g}", group
        else:
            # -1 marks February 29, which is absent from the seasonal calendar.
            positions = self._CALENDAR.get_indexer(data.index.strftime("%m-%d"))
            # month_day is the same selection as a one-day rolling window.
            width = window_days if grouping == "rolling" else 1
            for anchor, label in enumerate(self._CALENDAR):
                # Modulo gives backward calendar distance: +2 stays 2; -2 becomes 363.
                # Offsets 0..width-1 include the anchor and wrap across Sep/Oct, not future days.
                keep = (positions >= 0) & ((anchor - positions) % 365 < width)
                yield label, data.loc[keep].copy()

    @staticmethod
    def _chronological_bounds(index, window_days):
        """Locate trailing calendar-day windows without copying records.

        Parameters
        ----------
        index : pandas.DatetimeIndex
            Nonempty, sorted, unique timestamps, validated by the caller.
        window_days : int
            Validated trailing width, including each anchor day.

        Returns
        -------
        tuple
            Daily midnight anchors and integer left/right row bounds. Right bounds
            are exclusive; initial windows are clipped to available records.
            Calendar offsets preserve local-day membership across DST transitions.
        """
        anchors = pd.date_range(index[0].normalize(), index[-1].normalize(), freq="D")
        starts = anchors - pd.DateOffset(days=int(window_days) - 1)
        ends = anchors + pd.DateOffset(days=1)
        return (anchors, index.searchsorted(starts, side="left"),
                index.searchsorted(ends, side="left"))

# Metric calculations are instance methods: self holds this pair of input arrays.
class Metric:
    """Evaluate a simulation against observations.

    Parameters
    ----------
    observed : array_like of float, shape (n,)
        Observed values as a one-dimensional numeric sequence, such as a list,
        NumPy array, or pandas Series.
    simulated : array_like of float, shape (n,)
        Simulated values of the same length, paired with observations by position.

    Attributes
    ----------
    observed : numpy.ndarray of float, shape (m,)
        Read-only copy of observations after pairwise NaN removal.
    simulated : numpy.ndarray of float, shape (m,)
        Read-only copy of simulations after pairwise NaN removal.

    Raises
    ------
    ValueError
        If inputs are not equal-length one-dimensional numeric sequences or
        contain infinities.

    Notes
    -----
    Inputs are copied and pandas indexes are ignored; align timestamps first.
    Pairs where either value is NaN are always removed before calculation.
    Standard deviations use ``ddof=1``. Undefined metrics (including zero
    denominators, fewer than two values for correlations, and empty samples)
    return NaN. Persistence uses consecutive retained pairs after NaN removal.
    Negative values are accepted, but flow-specific transforms may be undefined.
    The constructor takes observations first.

    Examples
    --------
    >>> fit = Metric(observed=[1, 2, 3], simulated=[1, 2, 3])
    >>> fit.nse()
    1.0
    """

    def __init__(self, observed, simulated):
        obs = np.array(observed, dtype=float, copy=True)
        sim = np.array(simulated, dtype=float, copy=True)
        if obs.ndim != 1 or sim.ndim != 1 or obs.shape != sim.shape:
            raise ValueError("observed and simulated must be equal-length 1-D sequences")
        if np.isinf(obs).any() or np.isinf(sim).any():
            raise ValueError("observed and simulated must not contain infinities")
        keep = ~np.isnan(obs) & ~np.isnan(sim)
        obs, sim = obs[keep], sim[keep]
        obs.setflags(write=False)
        sim.setflags(write=False)
        self.observed, self.simulated = obs, sim

    @property
    def _valid(self):
        return bool(self.observed.size and
                    np.isfinite(self.observed).all() and
                    np.isfinite(self.simulated).all())

    @staticmethod
    def _ratio(a, b):
        if not np.isfinite(a) or not np.isfinite(b) or b == 0:
            return float("nan")
        return float(a / b)

    @staticmethod
    def _mean(x):
        return np.mean(x) if x.size else np.nan

    @staticmethod
    def _sd(x):
        return np.std(x, ddof=1) if x.size > 1 else np.nan

    @staticmethod
    def _power(j):
        if not np.isfinite(j) or j <= 0:
            raise ValueError("j must be positive and finite")

    def _efficiency(self, numerator, denominator):
        return 1.0 - self._ratio(numerator, denominator) if self._valid else np.nan

    def me(self):
        """Mean error; positive values indicate overprediction.

        Returns
        -------
        float
            Mean signed error in input units; positive values indicate overprediction.
            Returns NaN when the metric is undefined.
        """
        return float(self._mean(self.simulated - self.observed))

    def mae(self):
        """Mean absolute error, in the units of the inputs.

        Returns
        -------
        float
            Mean absolute error in input units.
            Returns NaN when the metric is undefined.
        """
        return float(self._mean(abs(self.simulated - self.observed)))

    def mse(self):
        """Mean squared error.

        Returns
        -------
        float
            Mean squared error in squared input units.
            Returns NaN when the metric is undefined.
        """
        return float(self._mean((self.simulated - self.observed) ** 2))

    def rmse(self):
        """Root mean squared error.

        Returns
        -------
        float
            Root mean squared error in input units.
            Returns NaN when the metric is undefined.
        """
        return float(np.sqrt(self.mse()))

    def ub_rmse(self):
        """RMSE after removing mean bias (computed using centered errors).

        Returns
        -------
        float
            Root mean squared centered error in input units.
            Returns NaN when the metric is undefined.
        """
        error = self.simulated - self.observed
        return float(np.sqrt(self._mean((error - self._mean(error)) ** 2)))

    def nrmse(self, norm="sd", dec=1):
        """RMSE as a percentage of observed sample SD or range (``maxmin``).

        Parameters
        ----------
        norm : {"sd", "maxmin"}, default "sd"
            Normalize by the observed sample standard deviation or observed range.
        dec : int or None, default 1
            Number of decimal places used for rounding; None disables rounding.

        Returns
        -------
        float
            Normalized RMSE expressed as a percentage.
            Returns NaN when the metric is undefined.
        """
        if norm not in ("sd", "maxmin"):
            raise ValueError("norm must be 'sd' or 'maxmin'")
        spread = self._sd(self.observed) if norm == "sd" else (
            np.ptp(self.observed) if self.observed.size else np.nan)
        value = 100 * self._ratio(self.rmse(), spread)
        return value if dec is None else float(np.round(value, dec))

    def pbias(self, dec=None):
        """Percent bias; positive values indicate overprediction.

        Parameters
        ----------
        dec : int or None, default None
            Return full precision by default. Pass an integer to round the
            result to that many decimal places.

        Returns
        -------
        float
            Percent bias; positive values indicate overprediction.
            Returns NaN when the metric is undefined.

        Notes
        -----
        Computed as ``100 * sum(simulated - observed) / sum(observed)``.
        For positive total observed flow, positive values indicate net
        overprediction and negative values indicate net underprediction.
        This follows hydroGOF's sign convention, opposite to Moriasi et al.
        (2007), whose numerator is observed minus simulated. Absolute PBIAS
        magnitudes are unchanged by the choice of sign convention.
        """
        value = 100 * self._ratio(np.sum(self.simulated - self.observed),
                                  np.sum(self.observed))
        return value if dec is None else float(np.round(value, dec))

    def npbias(self, dec=1):
        """Normalized percent bias: ``1 - abs(pbias) / 100``.

        Parameters
        ----------
        dec : int or None, default 1
            Decimal places used to round PBIAS before normalization; None disables rounding.

        Returns
        -------
        float
            Dimensionless normalized bias score; 1 indicates zero net bias.
            Returns NaN when the metric is undefined.

        Notes
        -----
        The score is 0 for 100 percent absolute bias and negative for larger
        absolute biases. Opposing errors can cancel, so this measures net bias
        rather than agreement at individual timesteps.
        """
        return 1.0 - abs(self.pbias(dec=dec)) / 100.0

    def rsr(self):
        """Ratio of RMSE to observed sample standard deviation.

        Returns
        -------
        float
            Dimensionless ratio of RMSE to observed sample standard deviation.
            Returns NaN when the metric is undefined.

        Notes
        -----
        RMSE divides squared-error sum by ``n``, while observed sample variance
        divides squared deviations by ``n - 1`` (``ddof=1``). Here ``n`` is
        the number of valid pairs after missing-value removal.
        Thus, when defined, ``rsr() = sqrt((n - 1) / n * (1 - nse()))``.
        Moriasi et al. (2007, equation 3) use the ratio of square roots of
        sums, equivalent to ``sqrt(1 - nse())``. This implementation is smaller
        by a factor of ``sqrt((n - 1) / n)``; account for this difference when
        comparing with their RSR performance thresholds, especially for small
        groups. The returned value retains the hydroGOF sample-SD convention.
        """
        return self._ratio(self.rmse(), self._sd(self.observed))

    def r_sd(self):
        """Ratio of simulated to observed sample standard deviations.

        Returns
        -------
        float
            Dimensionless ratio of simulated to observed sample standard deviations.
            Returns NaN when the metric is undefined.
        """
        return self._ratio(self._sd(self.simulated), self._sd(self.observed))

    def nse(self):
        """Nash–Sutcliffe efficiency (Nash and Sutcliffe, 1970).

        Returns
        -------
        float
            Nash–Sutcliffe efficiency, with an ideal value of 1.
            Returns NaN when the metric is undefined.
        """
        return self.m_nse(j=2)

    def m_nse(self, j=1):
        """Modified NSE with positive error exponent ``j`` (default absolute error).

        Parameters
        ----------
        j : float, default 1
            Positive finite exponent applied to the absolute errors and reference deviations.

        Returns
        -------
        float
            Modified Nash–Sutcliffe efficiency, with an ideal value of 1.
            Returns NaN when the metric is undefined.
        """
        self._power(j)
        o, s = self.observed, self.simulated
        return self._efficiency(np.sum(abs(o - s) ** j),
                                np.sum(abs(o - self._mean(o)) ** j))

    def r_nse(self):
        """Relative NSE, emphasizing low flows; zero observations yield NaN.

        Returns
        -------
        float
            Relative Nash–Sutcliffe efficiency, with an ideal value of 1.
            Returns NaN when the metric is undefined.
        """
        o, s = self.observed, self.simulated
        with np.errstate(divide="ignore", invalid="ignore"):
            return self._efficiency(np.sum(((o - s) / o) ** 2),
                                    np.sum(((o - self._mean(o)) / self._mean(o)) ** 2))

    def w_nse(self):
        """NSE with squared errors weighted by observed flow.

        Returns
        -------
        float
            Observed-flow-weighted Nash–Sutcliffe efficiency, with an ideal value of 1.
            Returns NaN when the metric is undefined.
        """
        o, s = self.observed, self.simulated
        return self._efficiency(np.sum(o * (o - s) ** 2),
                                np.sum(o * (o - self._mean(o)) ** 2))

    def ws_nse(self, j=2, weight=0.95, low_flow_threshold=0.6,
               high_flow_threshold=0.1):
        """Weighted seasonal NSE (Zambrano-Bigiarini and Bellin, 2012).

        Parameters
        ----------
        j : float, default 2
            Positive finite exponent applied to weighted errors, including their weights.
        weight : float, default 0.95
            High-flow weight between 0 and 1; values above 0.5 emphasize high flows.
        low_flow_threshold : float, default 0.6
            Low-flow exceedance probability, greater than high_flow_threshold and at most 1.
        high_flow_threshold : float, default 0.1
            High-flow exceedance probability, at least 0 and below low_flow_threshold.

        Returns
        -------
        float
            Seasonally weighted Nash–Sutcliffe efficiency, with an ideal value of 1.
            Returns NaN when the metric is undefined.

        Notes
        -----
        Weights ramp from ``1 - weight`` to ``weight`` between the low- and
        high-flow quantiles. The exponent applies to the weighted errors,
        including the weights.
        """
        self._power(j)
        if not 0 <= weight <= 1:
            raise ValueError("weight must be between 0 and 1")
        if not 0 <= high_flow_threshold < low_flow_threshold <= 1:
            raise ValueError("require 0 <= high_flow_threshold < low_flow_threshold <= 1")
        if not self._valid:
            return np.nan
        o, s = self.observed, self.simulated
        lo, hi = np.quantile(o, [1 - low_flow_threshold, 1 - high_flow_threshold])
        if hi == lo:
            w = np.where(o >= hi, weight, 1 - weight)
        else:
            w = np.where(o >= hi, weight, np.where(o <= lo, 1 - weight,
                         1 - weight + (2 * weight - 1) * (o - lo) / (hi - lo)))
        return self._efficiency(np.sum(abs(w * (o - s)) ** j),
                                np.sum(abs(w * (o - np.mean(o))) ** j))

    def d(self):
        """Willmott's original index of agreement (1981).

        Returns
        -------
        float
            Index of agreement, with an ideal value of 1.
            Returns NaN when the metric is undefined.
        """
        return self.md(j=2)

    def dr(self):
        """Refined index of agreement, ranging from -1 to 1 (Willmott et al., 2012).

        Returns
        -------
        float
            Refined index of agreement between -1 and 1, with an ideal value of 1.
            Returns NaN when the metric is undefined.
        """
        o, s = self.observed, self.simulated
        a, b = np.sum(abs(s - o)), 2 * np.sum(abs(o - self._mean(o)))
        if not self._valid:
            return np.nan
        return 1 - self._ratio(a, b) if a <= b else self._ratio(b, a) - 1

    def md(self, j=1):
        """Modified index of agreement with positive error exponent ``j``.

        Parameters
        ----------
        j : float, default 1
            Positive finite exponent applied to the absolute errors and reference deviations.

        Returns
        -------
        float
            Modified index of agreement, with an ideal value of 1.
            Returns NaN when the metric is undefined.
        """
        self._power(j)
        o, s = self.observed, self.simulated
        mu = self._mean(o)
        return self._efficiency(np.sum(abs(o - s) ** j),
                                np.sum((abs(s - mu) + abs(o - mu)) ** j))

    def rd(self):
        """Relative index of agreement; zero observations yield NaN.

        Returns
        -------
        float
            Relative index of agreement, with an ideal value of 1.
            Returns NaN when the metric is undefined.
        """
        o, s = self.observed, self.simulated
        mu = self._mean(o)
        with np.errstate(divide="ignore", invalid="ignore"):
            return self._efficiency(np.sum(((o - s) / o) ** 2),
                                    np.sum(((abs(s - mu) + abs(o - mu)) / mu) ** 2))

    def cp(self):
        """Efficiency against persistence of the previous retained observation.

        Returns
        -------
        float
            Persistence efficiency; 1 is ideal and 0 matches the persistence baseline.
            Returns NaN when the metric is undefined.
        """
        o, s = self.observed, self.simulated
        return self._efficiency(np.sum((o[1:] - s[1:]) ** 2), np.sum(np.diff(o) ** 2))

    def r_pearson(self):
        """Pearson correlation; undefined for constant or fewer than two pairs.

        Returns
        -------
        float
            Pearson correlation coefficient between -1 and 1.
            Returns NaN when the metric is undefined.
        """
        if not self._valid or self.observed.size < 2:
            return np.nan
        o = self.observed - np.mean(self.observed)
        s = self.simulated - np.mean(self.simulated)
        return self._ratio(np.sum(o * s), np.sqrt(np.sum(o * o) * np.sum(s * s)))

    def r_spearman(self):
        """Spearman correlation, using average ranks for ties.

        Returns
        -------
        float
            Spearman rank correlation coefficient between -1 and 1.
            Returns NaN when the metric is undefined.
        """
        if not self._valid:
            return np.nan
        return Metric(rankdata(self.observed), rankdata(self.simulated)).r_pearson()

    def r2(self):
        """Squared Pearson correlation between observed and simulated flows.

        Returns
        -------
        float
            Squared Pearson correlation, between 0 and 1. Unlike NSE, this
            measures linear association and does not penalize additive or
            multiplicative bias; negative correlation is also squared.
            Returns NaN for constant series or fewer than two valid pairs.
        """
        return self.r_pearson() ** 2

    def br2(self):
        """Squared Pearson correlation weighted by the regression slope magnitude.

        The regression slope is fitted through the origin.

        Returns
        -------
        float
            Slope-weighted coefficient of determination, with an ideal value of 1.
            Returns NaN when the metric is undefined.
        """
        o, s = self.observed, self.simulated
        b = abs(self._ratio(np.sum(s * o), np.sum(o ** 2)))
        return b * self.r2() if b <= 1 else self._ratio(self.r2(), b)

    def ve(self):
        """Volumetric efficiency (Criss and Winston, 2008).

        Returns
        -------
        float
            Volumetric efficiency, with an ideal value of 1.
            Returns NaN when the metric is undefined.
        """
        return self._efficiency(np.sum(abs(self.simulated - self.observed)),
                                np.sum(self.observed))

    @staticmethod
    def _score(deviations, s):
        scales = np.asarray(s, dtype=float)
        if scales.shape != (3,) or not np.isfinite(scales).all():
            raise ValueError("s must contain three finite correlation, variability, bias scales")
        if not np.isfinite(deviations).all():
            return np.nan
        return float(1 - np.linalg.norm(scales * deviations))

    def _deviations(self, method, knowable=False):
        if method not in ("2009", "2012", "2021"):
            raise ValueError("method must be '2009', '2012', or '2021'")
        if not self._valid:
            return np.full(3, np.nan)
        o, s = self.observed, self.simulated
        def dispersion(x):
            if not knowable:
                return self._sd(x)
            n = x.size
            value = self._ratio(4 * np.sum(np.arange(n) * np.sort(x)), n * (n - 1))
            return np.sqrt(value) if value >= 0 else np.nan
        so, ss = dispersion(o), dispersion(s)
        mo, ms = np.mean(o), np.mean(s)
        variability = (self._ratio(self._ratio(ss, ms), self._ratio(so, mo))
                       if method == "2012" else self._ratio(ss, so))
        bias = self._ratio(ms - mo, so) if method == "2021" else self._ratio(ms, mo) - 1
        return np.array([self.r_pearson() - 1, variability - 1, bias])

    def kge(self, s=(1, 1, 1), method="2009"):
        """Kling–Gupta efficiency, with correlation, variability and bias scales.

        Parameters
        ----------
        s : array_like of float, shape (3,), default (1, 1, 1)
            Finite scaling factors for the correlation, variability, and bias terms, in that order.
        method : {"2009", "2012", "2021"}, default "2009"
            KGE variant: 2009 uses SD ratios, 2012 uses CV ratios, and 2021 standardizes bias.

        Returns
        -------
        float
            Kling–Gupta efficiency, with an ideal value of 1.
            Returns NaN when the metric is undefined.

        Notes
        -----
        The 2009 variant uses dispersion ratios and mean ratios; the 2012
        variant uses coefficient-of-variation ratios and mean ratios; the 2021
        variant uses dispersion ratios and standardized mean differences.
        """
        return self._score(self._deviations(method), s)

    def kge_lf(self, s=(1, 1, 1), method="2009",
               epsilon_type="Pushpalatha2012", epsilon_value=None):
        """Mean KGE of flows and reciprocal flows (Garcia et al., 2017).

        Parameters
        ----------
        s : array_like of float, shape (3,), default (1, 1, 1)
            Finite scaling factors for the correlation, variability, and bias terms, in that order.
        method : {"2009", "2012", "2021"}, default "2009"
            KGE variant: 2009 uses SD ratios, 2012 uses CV ratios, and 2021 standardizes bias.
        epsilon_type : {"Pushpalatha2012", "otherFactor", "otherValue", "none"}, default "Pushpalatha2012"
            Rule selecting the offset added to both series before taking reciprocals.
        epsilon_value : float or None, default None
            Finite multiplier for otherFactor or additive offset for otherValue; ignored otherwise.

        Returns
        -------
        float
            Mean efficiency of original and reciprocal flows, with an ideal value of 1.
            Returns NaN when the metric is undefined.

        Notes
        -----
        The 2009 variant uses dispersion ratios and mean ratios; the 2012
        variant uses coefficient-of-variation ratios and mean ratios; the 2021
        variant uses dispersion ratios and standardized mean differences.
        The offset is observed mean / 100 for ``Pushpalatha2012``,
        ``epsilon_value * observed mean`` for ``otherFactor``,
        ``epsilon_value`` for ``otherValue``, and zero for ``none``.
        It is applied only before inversion; zero denominators yield NaN.
        """
        if epsilon_type not in ("Pushpalatha2012", "otherFactor", "otherValue", "none"):
            raise ValueError("unknown epsilon_type")
        if epsilon_type in ("otherFactor", "otherValue"):
            if epsilon_value is None or not np.isfinite(epsilon_value):
                raise ValueError("epsilon_value must be finite for the selected epsilon_type")
        high = self.kge(s=s, method=method)
        if not self._valid:
            return np.nan
        mu = np.mean(self.observed)
        eps = {"Pushpalatha2012": mu / 100, "none": 0,
               "otherValue": epsilon_value}.get(epsilon_type)
        if epsilon_type == "otherFactor":
            eps = epsilon_value * mu
        with np.errstate(divide="ignore", invalid="ignore", over="ignore"):
            o, sim = 1 / (self.observed + eps), 1 / (self.simulated + eps)
        if not np.isfinite(o).all() or not np.isfinite(sim).all():
            return np.nan
        return (high + Metric(o, sim).kge(s=s, method=method)) / 2

    def kge_np(self, s=(1, 1, 1)):
        """Nonparametric KGE using ranks and normalized flow duration curves.

        Parameters
        ----------
        s : array_like of float, shape (3,), default (1, 1, 1)
            Finite scaling factors for the correlation, variability, and bias terms, in that order.

        Returns
        -------
        float
            Nonparametric Kling–Gupta efficiency, with an ideal value of 1.
            Returns NaN when the metric is undefined.
        """
        o, sim = self.observed, self.simulated
        with np.errstate(divide="ignore", invalid="ignore"):
            distance = -0.5 * np.sum(abs(np.sort(sim) / np.sum(sim) -
                                       np.sort(o) / np.sum(o)))
        deviations = np.array([self.r_spearman() - 1, distance,
                               self._ratio(self._mean(sim), self._mean(o)) - 1])
        return self._score(deviations, s)

    def kge_km(self, s=(1, 1, 1), method="2009"):
        """KGE using second-knowable-moment dispersion (Pizarro and Jorquera, 2024).

        Parameters
        ----------
        s : array_like of float, shape (3,), default (1, 1, 1)
            Finite scaling factors for the correlation, variability, and bias terms, in that order.
        method : {"2009", "2012", "2021"}, default "2009"
            KGE variant: 2009 uses knowable-moment dispersion ratios; 2012
            uses ratios of dispersion divided by the corresponding mean;
            2021 uses dispersion ratios and standardizes the mean difference
            by observed knowable-moment dispersion.

        Returns
        -------
        float
            Knowable-moment Kling–Gupta efficiency, with an ideal value of 1.
            Returns NaN when the metric is undefined.

        Notes
        -----
        All dispersion terms use the square root of twice the second knowable
        moment, rather than sample standard deviation. The 2009 and 2012
        variants use simulated-to-observed mean ratios for bias; the 2021
        variant uses the mean difference divided by observed dispersion.
        All variants retain Pearson correlation.
        """
        return self._score(self._deviations(method, knowable=True), s)

    def lme(self):
        """Liu mean efficiency (2020).

        Returns
        -------
        float
            Liu mean efficiency, with an ideal value of 1.
            Returns NaN when the metric is undefined.
        """
        beta = self._ratio(self._mean(self.simulated), self._mean(self.observed))
        return float(1 - np.hypot(self.r_pearson() * self.r_sd() - 1, beta - 1))

    def lce(self):
        """Least-squares combined efficiency (Lee and Choi, 2022).

        Returns
        -------
        float
            Least-squares combined efficiency, with an ideal value of 1.
            Returns NaN when the metric is undefined.
        """
        r, alpha = self.r_pearson(), self.r_sd()
        beta = self._ratio(self._mean(self.simulated), self._mean(self.observed))
        return float(1 - np.linalg.norm([r * alpha - 1, self._ratio(r, alpha) - 1, beta - 1]))

    def gof(self, j=1, weight=0.95, norm="sd", s=(1, 1, 1), method="2009",
            low_flow_threshold=0.6, high_flow_threshold=0.1, digits=2):
        """Return the 29-metric summary as a named pandas Series.

        Parameters
        ----------
        j : float, default 1
            Positive finite error exponent for modified NSE, seasonal NSE, and modified agreement.
        weight : float, default 0.95
            High-flow weight between 0 and 1; values above 0.5 emphasize high flows.
        norm : {"sd", "maxmin"}, default "sd"
            Observed spread used to normalize RMSE: sample standard deviation or range.
        s : array_like of float, shape (3,), default (1, 1, 1)
            Finite scaling factors for the correlation, variability, and bias terms, in that order.
        method : {"2009", "2012", "2021"}, default "2009"
            KGE variant: 2009 uses SD ratios, 2012 uses CV ratios, and 2021 standardizes bias.
        low_flow_threshold : float, default 0.6
            Low-flow exceedance probability, greater than high_flow_threshold and at most 1.
        high_flow_threshold : float, default 0.1
            High-flow exceedance probability, at least 0 and below low_flow_threshold.
        digits : int or None, default 2
            Decimal places for the final summary values; None disables final rounding.

        Returns
        -------
        pandas.Series
            Series named "value" with metric labels as its index and floating-point scores as values.
            Undefined metrics are NaN.

        Notes
        -----
        PBIAS uses only the final summary rounding. Set ``digits=None`` for
        full-precision PBIAS. NRMSE retains its one-decimal rounding.
        The seasonal NSE uses ``j=1`` by default here,
        whereas its standalone default is 2. Low-flow KGE uses no epsilon.
        Spearman correlation and normalized bias are available separately via
        :meth:`r_spearman` and :meth:`npbias`.
        """
        values = {
            "ME": self.me(), "MAE": self.mae(), "MSE": self.mse(),
            "RMSE": self.rmse(), "ubRMSE": self.ub_rmse(),
            "NRMSE %": self.nrmse(norm), "PBIAS %": self.pbias(),
            "RSR": self.rsr(), "rSD": self.r_sd(), "NSE": self.nse(),
            "mNSE": self.m_nse(j), "rNSE": self.r_nse(), "wNSE": self.w_nse(),
            "wsNSE": self.ws_nse(j, weight, low_flow_threshold, high_flow_threshold),
            "d": self.d(), "dr": self.dr(), "md": self.md(j), "rd": self.rd(),
            "cp": self.cp(), "r": self.r_pearson(), "R2": self.r2(),
            "bR2": self.br2(), "VE": self.ve(), "KGE": self.kge(s, method),
            "KGElf": self.kge_lf(s, method, epsilon_type="none"),
            "KGEnp": self.kge_np(s), "KGEkm": self.kge_km(s, method),
            "LME": self.lme(), "LCE": self.lce(),
        }
        result = pd.Series(values, name="value", dtype=float)
        return result if digits is None else result.round(digits)
