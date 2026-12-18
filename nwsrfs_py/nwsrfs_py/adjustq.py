"""Prepare upstream flow series from observations and simulation.

AdjustQ combines daily mean observations, instantaneous observations, and
simulated discharge for use in routing and calibration workflows. Its gap
adjustment and daily-volume correction procedures are based on the CHPS FEWS
AdjustQ transformations. Access the result through :attr:`AdjustQ.adjustq`,
use :meth:`AdjustQ.load_example` for bundled NRKW1 inputs, or use
``adjustq.plot.hydrograph()`` on an instance to compare its inputs and output.
"""

import warnings
import numbers
import pandas as pd, numpy as np
from . import _utils
#import pdb; pdb.set_trace()

class _AdjustQPrep:

    """Load and validate the sources used by :class:`AdjustQ`.

    Omitted sources remain None. Supplied sources become separate Series; DataFrame
    and Series inputs are copied. Each source must have at least two valid, unique, increasing
    timestamps and real, nonnegative flow values. Boolean and complex values are
    rejected. Observation flows may be NaN; simulation must be finite. Daily records
    must be at midnight, and all sources must use the same timezone convention.

    Index storage is normalized to nanoseconds for pandas alignment without changing
    clock times, timezones, or the model timestep. Input formats and public arguments
    are documented on :class:`AdjustQ`.
    """

    def __init__(self,
                daily_flow: pd.Series | pd.DataFrame | None = None,
                inst_flow: pd.Series | pd.DataFrame | None = None,
                nwsrfs_sim: pd.Series | pd.DataFrame | None = None):
        
        if daily_flow is None and inst_flow is None and nwsrfs_sim is None:
            raise ValueError("At least one of daily_flow, inst_flow, or nwsrfs_sim must be supplied.")

        self.obs_daily = self._flow_series(daily_flow, "daily_flow")
        self.obs_inst = self._flow_series(inst_flow, "inst_flow")
        self.sim = self._flow_series(nwsrfs_sim, "nwsrfs_sim")

        series = [(name, flow) for name, flow in (
            ("obs_daily", self.obs_daily), ("obs_inst", self.obs_inst), ("sim", self.sim)
        ) if flow is not None]
        for name, flow in series:
            self._validate_flow_series(flow, name, allow_missing=name != "sim")
            # Match datetime storage units for merging; leave clock times unchanged.
            flow.index = flow.index.as_unit('ns')
        # Normalizing leaves the index unchanged only when every time is midnight.
        if self.obs_daily is not None and not self.obs_daily.index.equals(self.obs_daily.index.normalize()):
            raise ValueError("obs_daily timestamps must be at midnight.")
        # The set must contain one timezone convention, including naive (None).
        if len({str(flow.index.tz) for _, flow in series}) != 1:
            raise ValueError("obs_daily, obs_inst, and sim must use the same timezone.")

    @staticmethod
    def _validate_flow_series(flow: pd.Series, name: str, allow_missing: bool):
        """Validate a loaded source's timestamps and numeric flow values.

        Require at least two rows and a DatetimeIndex with no NaT, duplicate, or reversed
        timestamps. Reject nonnumeric, boolean, complex, infinite, and negative values.
        With ``allow_missing=True``, exclude NaN observations from the value checks;
        otherwise require every value to be finite. Do not modify the Series.
        """
        if len(flow) < 2:
            raise ValueError(f"{name} must contain at least two rows.")
        if not isinstance(flow.index, pd.DatetimeIndex):
            raise TypeError(f"{name} must have a DatetimeIndex.")
        if flow.index.hasnans:
            raise ValueError(f"{name} index must not contain NaT.")
        if flow.index.has_duplicates or not flow.index.is_monotonic_increasing:
            raise ValueError(f"{name} timestamps must be unique and sorted in increasing order.")
        if (not pd.api.types.is_numeric_dtype(flow.dtype)
                or pd.api.types.is_bool_dtype(flow.dtype)
                or pd.api.types.is_complex_dtype(flow.dtype)):
            raise TypeError(f"{name} must contain real numeric flow values, not booleans.")
        values = flow.to_numpy(dtype=float, na_value=np.nan)
        checked = values[~np.isnan(values)] if allow_missing else values
        if not np.all(np.isfinite(checked)):
            raise ValueError(f"{name} must contain only finite flow values"
                             + (" or missing observations." if allow_missing else "."))
        if not _utils._validate_positive_values(checked, allow_zero=True):
            raise ValueError(f"{name} flow values must be non-negative (zero is allowed).")

    @staticmethod
    def _flow_series(source, argument: str) -> pd.Series | None:
        """Copy a Series or the first DataFrame column; reject file inputs."""
        if source is None:
            return None
        if isinstance(source, pd.DataFrame):
            if source.shape[1] == 0:
                raise ValueError(f"{argument} DataFrame must contain a flow column.")
            source = source.iloc[:, 0]
        if not isinstance(source, pd.Series):
            raise TypeError(f"{argument} must be a pandas Series, DataFrame, or None; paths are not supported.")
        return source.copy(deep=True)

class AdjustQ(_AdjustQPrep):

    """Combine observed and simulated discharge into an upstream flow series.

    Supply any combination of daily observations, instantaneous observations, and
    simulation. Instantaneous observations take priority, simulation fills gaps,
    and daily means supply remaining values. Where the required inputs exist,
    AdjustQ shapes gaps using simulation and corrects flows to observed daily means.

    Parameters
    ----------
    daily_flow : pandas.Series, pandas.DataFrame or None, optional
        Daily mean observed discharge, as a datetime-indexed Series or DataFrame.
        Default is None.
    inst_flow : pandas.Series, pandas.DataFrame or None, optional
        Instantaneous observed discharge, as a datetime-indexed Series or DataFrame.
        Default is None.
    nwsrfs_sim : pandas.Series, pandas.DataFrame or None, optional
        Simulated discharge, as a datetime-indexed Series or DataFrame. Default is None.
    blend : int, optional
        Threshold separating short and long observation gaps, and the number of
        timesteps used to blend simulation toward each end of a long gap. Gap
        length counts intervals between observations. Zero disables gap adjustment.
        Default is 10.
    interp_type : {'ratio', 'difference'}, optional
        How to adjust simulation across short observation gaps: interpolate
        observed-to-simulated ratios or observed-minus-simulated differences.
        Default is 'ratio'.
    error_tol : float, optional
        Controls how closely adjusted daily averages must match observed daily
        means before iterative correction stops. Expressed as a fraction:
        0.01 means 1%. Default is 0.01.
    max_iterations : int, optional
        Maximum number of rescaling passes used to match observed daily means.
        Correction stops when the tolerance is met or this limit is reached.
        Zero disables daily correction. Default is 15.
    grid : pandas.DatetimeIndex, optional
        Exact output timestamps when nwsrfs_sim is omitted. Must contain at least
        two regularly spaced timestamps with a supported whole-hour timestep and
        the same timezone as observations. Offsets from midnight are supported.
        The timestep is inferred; dt_hours must be omitted.
    tolerance : str or pandas.Timedelta, optional
        Nearest instantaneous observation matching tolerance, inclusive. Default
        is "15min". Must be nonnegative; zero requires exact timestamps.
    dt_hours : int or None, optional
        Output timestep in hours: 1, 2, 3, 4, 6, 8, 12, or 24. Inferred from
        simulation or grid when omitted; required when neither is supplied. An
        explicit value is only allowed without simulation or grid. Default is None.

    Attributes
    ----------
    obs_daily : pandas.Series or None
        Loaded daily observations in cfs.
    obs_inst : pandas.Series or None
        Loaded instantaneous observations in cfs.
    sim : pandas.Series or None
        Loaded simulation in cfs.

    Notes
    -----
    At least one source is required. Supplied inputs must have at least two rows,
    unique increasing timestamps, and nonnegative numeric flows. Missing observed
    flows are allowed; simulation must be finite and regularly spaced. Use the same
    timezone convention across sources. Naive timestamps remain naive.

    .. rubric:: Series and DataFrame inputs

    Use a pandas ``DatetimeIndex`` and discharge in cfs. Series names are arbitrary.
    For DataFrames, the first column is used and additional columns are ignored.
    Daily observations must be indexed at midnight. Inputs are copied and either
    type can be used independently for each source. :class:`NwsrfsRun` has access
    to AdjustQ via ``NwsrfsRun.adjustq()``.

    .. rubric:: Output

    Access :attr:`adjustq` for a cached pandas Series in cfs. The regular output grid
    uses ``grid`` exactly when supplied; otherwise it covers all supplied source
    periods, including complete daily-observation dates. Simulation determines
    alignment when supplied; without simulation or a grid it aligns to midnight. 
    Simulation is not extrapolated beyond its original coverage.

    Instantaneous observations are matched within ``tolerance`` of each grid point;
    zero instantaneous values are treated as unavailable. Daily correction may
    rescale selected observations. At 24 hours, enabled daily correction assigns
    available observed daily means directly. Negative calculated flows are clipped
    to zero. With only one source, values are mapped to the grid without correction.

    .. rubric:: Missing data

    Missing output values remain NaN; timestamps are never dropped to hide gaps.
    A UserWarning reports the number of missing timesteps once per calculation.
    Reading the cached :attr:`adjustq` result does not repeat the warning.

    Examples
    --------
    Run the bundled example, with or without simulation (these data use six hours):

    >>> from nwsrfs_py.adjustq import AdjustQ
    >>> model = AdjustQ.load_example()
    >>> flow = model.adjustq
    >>> observed_model = AdjustQ.load_example(sim=False)

    See :doc:`adjust_flow` for custom inputs and observation-only grids.
    """

    @property
    def plot(self):
        """Plotting source catalog bound to this object; no outputs are cached."""
        from .plots import PlotAccessor

        return PlotAccessor(self, "adjustq")

    def __init__(self,
                daily_flow: pd.Series | pd.DataFrame | None = None,
                inst_flow: pd.Series | pd.DataFrame | None = None,
                nwsrfs_sim: pd.Series | pd.DataFrame | None = None,
                blend: int = 10,
                interp_type: str = 'ratio',
                error_tol: float = 0.01,
                max_iterations: int = 15,
                dt_hours: int | None = None,
                *, tolerance="15min", grid=None):
        
        #Get input timeseries 
        super().__init__(daily_flow, inst_flow, nwsrfs_sim)

        #Set options
        if isinstance(interp_type, str) and interp_type in ('ratio', 'difference'):
            self.interp_type = interp_type
        else:
            msg = "interp_type input must be either 'ratio' or 'difference'.  Default is 'ratio'"
            raise ValueError(msg)
        self.blend = self._nonnegative_integer(blend, "blend")
        self.max_iterations = self._nonnegative_integer(max_iterations, "max_iterations")
        if (isinstance(error_tol, (bool, np.bool_))
                or not isinstance(error_tol, numbers.Real)
                or not np.isfinite(error_tol) or error_tol < 0):
            raise ValueError("error_tol must be a finite, non-negative number.")
        self.error_tol = float(error_tol)
        self._grid = None
        if grid is not None:
            if self.sim is not None:
                raise ValueError("grid is only supported without nwsrfs_sim")
            if not isinstance(grid, pd.DatetimeIndex):
                raise TypeError("grid must be a DatetimeIndex")
            if len(grid) < 2 or grid.hasnans or not grid.is_unique or not grid.is_monotonic_increasing:
                raise ValueError("grid must contain at least two unique, increasing timestamps without NaT")
            for source in (self.obs_daily, self.obs_inst):
                if source is not None and str(source.index.tz) != str(grid.tz):
                    raise ValueError("grid and observations must use the same timezone")
            self._grid = grid.as_unit("ns").copy()
        self.dt_hours = self._resolve_dt_hours(dt_hours)
        self.tolerance = _utils._sampling_tolerance(tolerance)

        #Set raw_output to None until run function is executed
        self.__raw_output = None

    @staticmethod
    def _nonnegative_integer(value, name: str) -> int:
        """Accept whole numeric scalars without silently truncating fractions."""
        if (isinstance(value, (bool, np.bool_))
                or not isinstance(value, numbers.Real)
                or not np.isfinite(value) or value < 0 or value != int(value)):
            raise ValueError(f"{name} must be a non-negative integer.")
        return int(value)

    def _resolve_dt_hours(self, dt_hours) -> int:
        """Validate an explicit timestep or infer it exclusively from an index.

        Without simulation or grid, dt_hours is required. With either index,
        dt_hours is forbidden and every interval must match the inferred,
        supported whole-hour timestep.
        """
        index = self.sim.index if self.sim is not None else self._grid
        # Without a grid/simulation there is no spacing to infer; require an explicit value.
        if index is None:
            if dt_hours is None:
                raise ValueError("dt_hours is required when neither simulation nor grid is supplied.")
            return int(_utils._integer_hours(
                self._nonnegative_integer(dt_hours, "dt_hours"), "dt_hours"
            ))

        # With an index, inference is exclusive: even a matching explicit timestep is rejected.
        if dt_hours is not None:
            raise ValueError("dt_hours cannot be supplied with grid or nwsrfs_sim; the timestep is inferred")

        intervals = index[1:] - index[:-1]
        inferred = intervals[0] / pd.Timedelta(hours=1)
        dt_hours = int(_utils._integer_hours(
            self._nonnegative_integer(inferred, "dt_hours"), "dt_hours"
        ))
        # One interval determines the candidate step; every interval must agree.
        if not (intervals == pd.Timedelta(hours=dt_hours)).all():
            source = "sim" if self.sim is not None else "grid"
            raise ValueError(
                f"{source} timestamps must step by exactly {dt_hours} hour(s) "
                "with no gaps, duplicates, or reversed timestamps."
            )
        return dt_hours

    def _build_output_grid(self) -> pd.DatetimeIndex:
        """Cover the represented periods of all sources on one regular grid.

        Use the simulation phase (offset from the midnight-aligned timestep grid), or
        zero phase without simulation. Daily records represent complete dates. On a
        midnight-aligned subdaily grid, their bounds run from one step after the first
        midnight through the midnight following the last date. With nonzero phase, use
        the samples inside each calendar day. At 24 hours use one phase-aligned sample
        per date.

        Take the earliest represented start and latest represented end, then round
        outward to the selected phase. Observation timestamps with NaN values still
        contribute bounds. Instantaneous and simulation coverage use their original
        first and last timestamps; grid expansion does not extrapolate source values.
        """
        # An explicit grid sets both extent and phase, including offsets from midnight.
        if self._grid is not None:
            return self._grid.copy()
        step = pd.Timedelta(hours=self.dt_hours)
        day = pd.Timedelta(days=1)
        phase = pd.Timedelta(0)  # Without simulation, anchor the grid to midnight.
        if self.sim is not None:
            # Preserve offsets such as 06:00/18:00 on a 12-hour grid.
            phase = (self.sim.index[0] - self.sim.index[0].normalize()) % step

        bounds = []
        if self.obs_daily is not None:
            first = self.obs_daily.index[0]
            last = self.obs_daily.index[-1]
            if self.dt_hours < 24 and phase == pd.Timedelta(0):
                # Daily intervals end at the following midnight, including the final day.
                bounds.append((first + step, last + day))
            else:
                # Shifted and 24-hour samples stay within each represented date.
                bounds.append((first + phase, last + day - step + phase))
        for source in (self.obs_inst, self.sim):
            if source is not None:
                bounds.append((source.index[0], source.index[-1]))

        begin = min(first for first, _ in bounds)
        end = max(last for _, last in bounds)
        # Round outward to cover all sources: begin at/before, end at/after.
        anchor = begin.normalize() + phase
        begin = anchor + (begin - anchor).floor(step)
        end = anchor + (end - anchor).ceil(step)
        return pd.date_range(begin, end, freq=step, name='datetime_local_tz', unit='ns')

    def _format_daily_flow(self, grid: pd.DatetimeIndex) -> pd.Series:
        """Map daily means to a caller-supplied regular grid.

        Midnight-aligned subdaily samples at midnight belong to the previous
        daily record. Other subdaily samples and all 24-hour samples use their
        calendar date. Missing dates and dates outside daily coverage remain NaN.
        An omitted source returns an all-NaN Series. Inputs are not modified.
        """
        if self.obs_daily is None:
            return pd.Series(np.nan, index=grid, name='daily_flow')
        dates = grid.normalize()
        if self.dt_hours < 24:
            # Midnight uses the previous daily record; output timestamps stay unchanged.
            dates = dates.where(grid != dates, dates - pd.Timedelta(days=1))
        # Look up one value per grid row, repeating daily means and retaining missing dates.
        values = self.obs_daily.reindex(dates).to_numpy(dtype=float, na_value=np.nan)
        # Attach lookup values to output timestamps, not the daily lookup dates.
        return pd.Series(values, index=grid, name='daily_flow')

    def _format_inst_flow(self, grid: pd.DatetimeIndex) -> pd.Series:
        """Snap validated observations to a caller-supplied regular grid.

        Use the nearest timestamp within ``self.tolerance``, inclusive; ties favor the
        earlier timestamp. Missing or zero selected flow remains NaN rather than
        choosing a farther positive observation. An omitted source returns NaN
        at every grid point. Inputs are not modified.
        """
        if self.obs_inst is None:
            return pd.Series(np.nan, index=grid, name='observed')
        formatted = _utils._nearest_flow(
            grid, self.obs_inst.rename('observed'), tolerance=self.tolerance,
        )
        # Reject unavailable values after matching; do not seek a farther observation.
        return formatted.where(formatted > 0)

    def _format_sim_flow(self, grid: pd.DatetimeIndex) -> pd.Series:
        """Align simulation to a caller-supplied regular grid without extension.

        Preserve supplied values at matching timestamps. Other timestamps remain
        NaN; no interpolation or extrapolation is performed. An omitted source
        returns an all-NaN Series. Inputs are not modified.
        """
        if self.sim is None:
            return pd.Series(np.nan, index=grid, name='simulated')
        # Grid expansion leaves simulation unavailable outside its supplied period.
        return self.sim.reindex(grid).copy().rename('simulated')

    @property
    def adjustq(self) -> pd.Series:
        """Return adjusted flow, calculating and caching it on first access.

        Returns
        -------
        pandas.Series
            Discharge in cfs, named ``AdjustQ_Inst``, on the shared DatetimeIndex named
            ``datetime_local_tz``. Missing values remain NaN. Subsequent property reads
            reuse this Series without repeating calculation or warnings. Call
            :meth:`adjustq_calc` to explicitly recalculate.
        """
        if self.__raw_output is None:
            self.adjustq_calc()
        return self.__raw_output


    def _adjustq_inst_smallgaps(self,obs_sim_working,gap_list):

        """Adjust simulation within observation gaps shorter than ``blend``.

        Parameters
        ----------
        obs_sim_working : pandas.DataFrame
            Shared regular grid with ``simulated``, ``Inst_Ratio``, ``Inst_Difference``,
            and ``AdjustQ_Inst`` columns. Updated in place.
        gap_list : pandas.DataFrame
            Gaps in chronological order, indexed by their ending observation. The
            ``Period_Gap`` column counts timestep intervals between observed endpoints.

        Returns
        -------
        pandas.DataFrame
            The working frame with interior gap values adjusted.

        Notes
        -----
        Require simulation support throughout the gap; otherwise leave it for the
        caller's source fallback. Interpolate endpoint ratios or differences linearly.
        Use difference interpolation when requested, when either endpoint ratio is
        nonfinite, when their absolute difference exceeds 2, or when either exceeds 5.
        Only interior samples change; preserve both observed endpoints.
        """

        for end, row in gap_list.iterrows():
            start = end - pd.Timedelta(hours=row.Period_Gap * self.dt_hours)
            interp_period = obs_sim_working.loc[start:end]
            # The shared grid may extend beyond simulation; unsupported gaps use fallback.
            if interp_period.simulated.isna().any():
                continue
            start_ratio = interp_period.Inst_Ratio.iloc[0]
            end_ratio = interp_period.Inst_Ratio.iloc[-1]

            # Avoid unstable ratios, including division by zero simulated flow.
            use_difference = (
                self.interp_type == 'difference'
                or not np.isfinite(start_ratio)
                or not np.isfinite(end_ratio)
                or abs(start_ratio - end_ratio) > 2
                or max(start_ratio, end_ratio) > 5
            )
            if use_difference:
                correction = np.linspace(interp_period.Inst_Difference.iloc[0],
                                         interp_period.Inst_Difference.iloc[-1],
                                         len(interp_period))
                adjusted = interp_period.simulated + correction
            else:
                correction = np.linspace(start_ratio, end_ratio, len(interp_period))
                adjusted = interp_period.simulated * correction
            # Fill only the gap interior, preserving its observed endpoints.
            interior = interp_period.index[1:-1]
            obs_sim_working.loc[interior, 'AdjustQ_Inst'] = adjusted.loc[interior]

        return obs_sim_working


    def _adjustq_inst_largegaps(self,obs_sim_working:pd.DataFrame,gap_list:pd.DataFrame):

        """Blend simulation within observation gaps of at least ``blend`` steps.

        Parameters
        ----------
        obs_sim_working : pandas.DataFrame
            Shared regular grid with ``simulated``, ``Inst_Difference``, and
            ``AdjustQ_Inst`` columns. Updated in place.
        gap_list : pandas.DataFrame
            Chronological gaps indexed by their ending observation. ``Period_Gap``
            counts timestep intervals between observed endpoints.

        Returns
        -------
        pandas.DataFrame
            The working frame with supported interior blend values updated.

        Notes
        -----
        Apply each endpoint's observed-minus-simulated difference with a linear weight
        that declines to zero over ``blend`` timesteps. Apply the back window before
        the front window; the front window takes precedence in their overlap. Skip
        endpoints with missing differences. Update only interior samples with simulation
        support, preserving observed endpoints even when the windows reach them.
        With ``blend=0``, return unchanged and let the caller apply source fallback.
        """
        
        # Leave gaps for ordinary simulation/daily fallback when blending is disabled.
        if self.blend == 0:
            return obs_sim_working

        step = pd.Timedelta(hours=self.dt_hours)
        for end, row in gap_list.iterrows():
            start = end - row.Period_Gap * step

            # Two blend windows can overlap when the gap is less than 2 * blend.
            # Apply back then front so the front correction wins in the overlap.
            end_period = obs_sim_working.loc[end - self.blend * step:end]
            # Exclude both observations, even when blend equals the gap length.
            end_period = end_period.loc[
                (end_period.index > start) & (end_period.index < end)
                & end_period.simulated.notna()
            ]
            end_diff = obs_sim_working.loc[end, 'Inst_Difference']
            # Each endpoint needs its own simulation value to anchor a correction.
            if pd.notna(end_diff):
                # Timestamp subtraction gives duration; divide by step for interval count.
                weights = 1 - (end - end_period.index) / step / self.blend
                obs_sim_working.loc[end_period.index, 'AdjustQ_Inst'] = (
                    end_period.simulated + weights * end_diff
                )

            start_period = obs_sim_working.loc[start:start + self.blend * step]
            start_period = start_period.loc[
                (start_period.index > start) & (start_period.index < end)
                & start_period.simulated.notna()
            ]
            start_diff = obs_sim_working.loc[start, 'Inst_Difference']
            # The start can supply a correction even if the end cannot.
            if pd.notna(start_diff):
                weights = 1 - (start_period.index - start) / step / self.blend
                obs_sim_working.loc[start_period.index, 'AdjustQ_Inst'] = (
                    start_period.simulated + weights * start_diff
                )

        return obs_sim_working

    def _adjustq_daily(self,obs_sim_working:pd.DataFrame):

        """Correct selected flows to the observed daily means.

        Parameters
        ----------
        obs_sim_working : pandas.DataFrame
            Nonempty regular output grid with an ``AdjustQ_Inst`` column. It may contain
            NaN flows and incomplete boundary days. Updated in place. The caller invokes
            this method only when daily observations and another source are supplied.

        Returns
        -------
        pandas.DataFrame
            The working frame after daily correction. Final negative-flow clipping is
            performed by :meth:`adjustq_calc`.

        Notes
        -----
        At 24 hours, assign available daily observations directly by calendar date and
        retain fallback values where observations are missing. ``max_iterations=0``
        bypasses this assignment as well as subdaily correction.

        For midnight-aligned subdaily grids, a complete day uses ``k + 1`` samples,
        where ``k = 24 // dt_hours``. Give the two midnight endpoints half weight and
        interior samples full weight, then divide by k. Interior timestamps receive
        their day's observed-to-calculated ratio; midnight samples receive the mean of
        the available adjacent-day ratios.

        For grids without exact midnight samples, use calendar-day arithmetic means
        only for dates with k samples. In both branches, skip days with missing samples,
        nonfinite or nonpositive calculated means, or missing daily observations. NaN
        flows remain NaN. Valid neighboring days may still adjust a shared midnight.

        Each pass measures ``abs(calculated - observed) / calculated`` before applying
        its correction ratios. Stop after the pass when the largest eligible error is
        within ``error_tol``, when no eligible days remain, or at ``max_iterations``.
        The final clipped output is not guaranteed to meet the tolerance for every day.
        """

        if self.max_iterations == 0:
            return obs_sim_working

        index = obs_sim_working.index
        dates = index.normalize()
        if self.dt_hours == 24:
            # A daily observation is already the target daily mean. Match by
            # date so phase-shifted daily timestamps receive the same treatment.
            observed = self.obs_daily.reindex(dates).to_numpy(dtype=float, na_value=np.nan)
            available = ~np.isnan(observed)
            obs_sim_working.loc[available, 'AdjustQ_Inst'] = observed[available]
            return obs_sim_working

        # Short subdaily grids cannot supply a daily correction. In particular,
        # do not let _daily_mean interpret a lone subdaily sample as a daily value.
        if len(index) < 24 // self.dt_hours:
            return obs_sim_working

        is_midnight = index == dates  # One boolean per timestamp.
        q = obs_sim_working.AdjustQ_Inst.to_numpy(dtype=float, na_value=np.nan).copy()
        for _ in range(self.max_iterations):
            means = _utils._daily_mean(pd.Series(q, index=index, name='AdjustQ_Inst'))
            correction_dates = means.index
            daily_mean = means.to_numpy()
            # Align targets to complete days; absent observations become NaN.
            observed = self.obs_daily.reindex(correction_dates).to_numpy(dtype=float, na_value=np.nan)
            # One eligibility flag per day; NaN fails the finite check.
            valid = np.isfinite(daily_mean) & (daily_mean > 0) & np.isfinite(observed)
            # Stop only when no days can be corrected; skip individual invalid days.
            if not valid.any():
                break
            day_ratios = pd.Series(np.nan, index=correction_dates)
            day_ratios.iloc[np.flatnonzero(valid)] = observed[valid] / daily_mean[valid]
            max_error = np.max(np.abs((daily_mean[valid] - observed[valid]) / daily_mean[valid]))

            # Map each sample to its calendar day's ratio.
            # Reindexing supplies NaN for days without a correction ratio.
            ratios = day_ratios.reindex(dates).to_numpy(copy=True)
            if is_midnight.any():
                # Midnight combines available ratios from adjacent calendar days.
                boundary = (
                    # Include absent dates and the final midnight before averaging.
                    day_ratios.reindex(dates.unique())
                    .rolling(window=2, min_periods=1)  # Either adjacent ratio is enough.
                    .mean()
                    .reindex(dates)  # Repeat each boundary ratio for its day's samples.
                    .to_numpy()
                )
                ratios[is_midnight] = boundary[is_midnight]
            usable = np.isfinite(ratios)
            q[usable] *= ratios[usable]
            if max_error <= self.error_tol:
                break

        obs_sim_working['AdjustQ_Inst'] = q
        return obs_sim_working


    def adjustq_calc(self):
        """Calculate adjusted flow and replace the cached result.

        Apply the source selection, gap adjustment, and daily correction described
        on :class:`AdjustQ`. Direct calls recalculate; :attr:`adjustq` reuses the
        cached result.

        Returns
        -------
        pandas.Series
            Adjusted discharge in cfs on the shared output grid. Use :attr:`adjustq`
            to access this result without recalculating.

        Warns
        -----
        UserWarning
            Once per calculation if output timesteps remain NaN, reporting their count.
        """
        grid = self._build_output_grid()
        obs_step = self._format_inst_flow(grid).to_frame()
        sim = self._format_sim_flow(grid)
        daily_step = self._format_daily_flow(grid)
        working = pd.concat([obs_step, sim], axis=1)

        working['AdjustQ_Inst'] = working['observed']

        # Gap corrections need both observed endpoints and a simulated shape.
        if self.obs_inst is not None and self.sim is not None:
            working['Inst_Ratio'] = working['observed'] / working['simulated']
            working['Inst_Difference'] = working['observed'] - working['simulated']
            # Count intervals between observations, not the number of missing rows.
            obs_gaps = obs_step.loc[~obs_step.observed.isna()].copy()
            obs_gaps['Period_Gap'] = obs_gaps.index.to_series().diff() / pd.Timedelta(hours=self.dt_hours)
            obs_gaps = obs_gaps.loc[obs_gaps.Period_Gap>1,['Period_Gap']]
        
            obs_gaps_interp = obs_gaps.loc[obs_gaps.Period_Gap<self.blend]
            obs_gaps_blend = obs_gaps.loc[obs_gaps.Period_Gap>=self.blend]
        
            #Adjust gaps in the observed data less than the blend length
            working = self._adjustq_inst_smallgaps(working,obs_gaps_interp)
        
            #Adjust gaps at least as long as the blend length
            working = self._adjustq_inst_largegaps(working,obs_gaps_blend)
        
        # Preserve observations outside simulation coverage, then use simulation
        # and daily means for remaining gaps without removing any grid rows.
        working['AdjustQ_Inst'] = (
            working.AdjustQ_Inst.combine_first(working.observed)
            .combine_first(working.simulated).combine_first(daily_step)
        )

        # Daily correction scales the selected shape; single-source inputs need none.
        if self.obs_daily is not None and (self.obs_inst is not None or self.sim is not None):
            working = self._adjustq_daily(working)

        # Finalize every input combination identically: retain the grid and NaN,
        # clip negative calculated flows, and cache the named output series.
        self.__raw_output = working.AdjustQ_Inst.clip(lower=0)
        missing_count = int(self.__raw_output.isna().sum())
        if missing_count:
            warnings.warn(
                f"AdjustQ returned timeseries contains {missing_count} missing timestep(s) "
                "due to missing flow data.",
                UserWarning,
                stacklevel=2,
            )

        return self.__raw_output

    def inst_mean_q_merge(self):
        """Recalculate adjusted flow through the compatibility entry point.

        .. deprecated:: 1.1.0
            Use :attr:`adjustq` for cached output or :meth:`adjustq_calc` to recalculate.

        Accepts the same source combinations as the main calculation. Each explicit
        call emits a DeprecationWarning and replaces the cached result; no removal
        version has been selected.

        Returns
        -------
        pandas.Series
            Adjusted discharge in cfs.
        """
        warnings.warn(
            "inst_mean_q_merge() is deprecated; use adjustq or adjustq_calc() instead.",
            DeprecationWarning,
            stacklevel=2,
        )
        return self.adjustq_calc()

    @classmethod
    def load_example(cls, sim: bool = True, **kwargs):
        """Create AdjustQ using the bundled NRKW1 observations and simulation.

        NRKW1 is the Nooksack River at North Cedarville, Washington (USGS-12210700).
        The optional simulation comes from the bundled autocalibration results.

        Parameters
        ----------
        sim : bool, optional
            Include the bundled simulation. Default is True. When False, use
            the example's six-hour timestep unless ``dt_hours`` or ``grid`` is supplied.
        **kwargs
            Calculation settings passed to :class:`AdjustQ`, such as ``blend``,
            ``interp_type``, ``error_tol``, ``max_iterations``, ``dt_hours``,
            ``grid``, and ``tolerance``.

        Returns
        -------
        AdjustQ
            An initialized instance; access :attr:`adjustq` to calculate its flow series.

        Examples
        --------
        >>> model = AdjustQ.load_example()
        >>> flow = model.adjustq
        >>> observed = AdjustQ.load_example(sim=False).adjustq
        """

        # Load bundled files internally; constructor inputs are always pandas objects.
        from pathlib import Path
        from .simulation import NwsrfsRun

        if not sim and kwargs.get("dt_hours") is None and kwargs.get("grid") is None:
            kwargs["dt_hours"] = 6

        with _utils._get_example_dir('NRKW1') as example_dir:
            inputs = []
            for kind in ('daily', 'instantaneous'):
                frame = pd.read_csv(Path(example_dir) / f'flow_{kind}_NRKW1.csv')
                columns = ['year', 'month', 'day']
                if kind == 'instantaneous':
                    columns.append('hour')
                flow = pd.Series(frame.flow_cfs.to_numpy(), index=pd.DatetimeIndex(
                    pd.to_datetime(frame[columns]), name='date' if kind == 'daily' else 'datetime'
                ), name='flow_cfs')
                inputs.append(flow)
            simulation = NwsrfsRun(example_dir, 'results_por_02').sim if sim else None
            return cls(*inputs, simulation, **kwargs)
