"""Prepare upstream flow series from observations and simulation.

AdjustQ combines daily mean observations, instantaneous observations, and
simulated discharge for use in routing and calibration workflows. Its gap
adjustment and daily-volume correction procedures are based on the CHPS FEWS
AdjustQ transformations. Use :class:`AdjustQ` to load inputs and access the
result through :attr:`AdjustQ.adjustq`.
"""

import os, sys, argparse, warnings
import numbers
import pandas as pd, numpy as np
from .simulation import NwsrfsRun
from . import utils
#import pdb; pdb.set_trace()

class _AdjustQPrep:

    """Load and validate the sources used by :class:`AdjustQ`.

    Omitted sources remain None. Supplied sources become separate Series; DataFrame
    inputs are copied. Each source must have at least two valid, unique, increasing
    timestamps and real, nonnegative flow values. Boolean and complex values are
    rejected. Observation flows may be NaN; simulation must be finite. Daily records
    must be at midnight, and all sources must use the same timezone convention.

    Index storage is normalized to nanoseconds for pandas alignment without changing
    clock times, timezones, or the model timestep. Input formats and public arguments
    are documented on :class:`AdjustQ`.
    """

    def __init__(self,
                daily_flow: str | os.PathLike | pd.DataFrame | None = None,
                inst_flow: str | os.PathLike | pd.DataFrame | None = None,
                nwsrfs_sim: str | os.PathLike | pd.DataFrame | None = None):
        
        if daily_flow is None and inst_flow is None and nwsrfs_sim is None:
            raise ValueError("At least one of daily_flow, inst_flow, or nwsrfs_sim must be supplied.")

        self.obs_daily = (
            self._read_observations(daily_flow, "daily_flow", daily=True)
            if daily_flow is not None else None
        )
        self.obs_inst = (
            self._read_observations(inst_flow, "inst_flow", daily=False)
            if inst_flow is not None else None
        )

        if isinstance(nwsrfs_sim, pd.DataFrame):
            self.sim = self._flow_from_frame(nwsrfs_sim, "nwsrfs_sim")
        elif nwsrfs_sim is not None:
            ac_path, run_name = os.path.split(nwsrfs_sim)
            self.sim = NwsrfsRun(ac_path, run_name).sim
        else:
            self.sim = None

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
        if not utils._validate_positive_values(checked, allow_zero=True):
            raise ValueError(f"{name} flow values must be non-negative (zero is allowed).")

    @staticmethod
    def _flow_from_frame(frame: pd.DataFrame, argument: str) -> pd.Series:
        """Copy the first column; loaded series are validated after preparation."""
        # Require a column before selecting it; row counts are checked separately.
        if frame.shape[1] == 0:
            raise ValueError(f"{argument} DataFrame must contain a flow column.")
        return frame.iloc[:, 0].copy(deep=True)

    @classmethod
    def _read_observations(cls, source, argument: str, daily: bool) -> pd.Series:
        """Load an observation CSV or copy an in-memory flow column."""
        # cls is the calling class; use its shared DataFrame loader.
        if isinstance(source, pd.DataFrame):
            return cls._flow_from_frame(source, argument)
        frame = pd.read_csv(source)
        columns = ["year", "month", "day"]
        index_name = "date" if daily else "datetime"
        if not daily:
            columns.append("hour")
        frame[index_name] = pd.to_datetime(frame[columns])
        frame.set_index(index_name, inplace=True)
        return frame.flow_cfs

class AdjustQ(_AdjustQPrep):

    """Combine observed and simulated discharge into an upstream flow series.

    Supply any combination of daily observations, instantaneous observations, and
    simulation. Instantaneous observations take priority, simulation fills gaps,
    and daily means supply remaining values. Where the required inputs exist,
    AdjustQ shapes gaps using simulation and corrects flows to observed daily means.

    Parameters
    ----------
    daily_flow : str, os.PathLike, pandas.DataFrame or None, optional
        Daily mean observed discharge, as an observation CSV path or a DataFrame.
        Default is None.
    inst_flow : str, os.PathLike, pandas.DataFrame or None, optional
        Instantaneous observed discharge, as an observation CSV path or a DataFrame.
        Default is None.
    nwsrfs_sim : str, os.PathLike, pandas.DataFrame or None, optional
        Simulated discharge, as an autocalibration results-directory path or a
        DataFrame. Default is None.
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
    dt_hours : int or None, optional
        Output timestep in hours: 1, 2, 3, 4, 6, 8, 12, or 24. Inferred from
        simulation when omitted; required without simulation. An explicit value
        must match the simulation spacing. Default is None.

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

    .. rubric:: CSV and results-directory inputs

    Paths use the
    `nwsrfs-hydro-autocalibration <https://github.com/NOAA-NWRFC/nwsrfs-hydro-autocalibration>`_
    format. Daily observation CSVs contain ``year``, ``month``, ``day``, and
    ``flow_cfs``; instantaneous CSVs also contain ``hour``. The simulation path
    identifies a results directory, such as ``results_por_02``, rather than a CSV.

    .. rubric:: DataFrame inputs

    Use a pandas ``DatetimeIndex`` and put discharge in cfs in the first column.
    Column names are arbitrary; additional columns are ignored. Daily observations
    must be indexed at midnight. DataFrames are copied and can be mixed with paths.

    .. rubric:: Output

    Access :attr:`adjustq` for a cached pandas Series in cfs. The regular output grid
    covers all supplied source periods, including complete daily-observation dates.
    Simulation determines grid alignment when supplied; otherwise it aligns to
    midnight. Simulation is not extrapolated beyond its original coverage.

    Instantaneous observations are matched within 15 minutes of each grid point;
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
    >>> observed_model = AdjustQ.load_example(sim=False, dt_hours=6)

    Pass your own datetime-indexed DataFrames, or mix them with paths:

    .. code-block:: python

        model = AdjustQ(daily_flow=daily_df, inst_flow=inst_df, nwsrfs_sim=sim_df)
        flow = model.adjustq

        # A single source is sufficient; specify the timestep without simulation.
        daily_only = AdjustQ(daily_flow=daily_df, dt_hours=6).adjustq
        mixed = AdjustQ("flow_daily_NRKW1.csv", inst_df, dt_hours=6).adjustq
    """

    def __init__(self,
                daily_flow: str | os.PathLike | pd.DataFrame | None = None,
                inst_flow: str | os.PathLike | pd.DataFrame | None = None,
                nwsrfs_sim: str | os.PathLike | pd.DataFrame | None = None,
                blend: int = 10,
                interp_type: str = 'ratio',
                error_tol: float = 0.01,
                max_iterations: int = 15,
                dt_hours: int | None = None):
        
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
        self.dt_hours = self._resolve_dt_hours(dt_hours)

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
        """Infer or validate a supported timestep against every simulation interval."""
        if dt_hours is not None:
            dt_hours = int(utils._integer_hours(
                self._nonnegative_integer(dt_hours, "dt_hours"), "dt_hours"
            ))
        if self.sim is None:
            if dt_hours is None:
                raise ValueError("dt_hours is required when simulation is not supplied.")
            return dt_hours

        intervals = self.sim.index[1:] - self.sim.index[:-1]
        if dt_hours is None:
            inferred = intervals[0] / pd.Timedelta(hours=1)
            dt_hours = int(utils._integer_hours(
                self._nonnegative_integer(inferred, "dt_hours"), "dt_hours"
            ))
        if not (intervals == pd.Timedelta(hours=dt_hours)).all():
            raise ValueError(
                f"sim timestamps must step by exactly {dt_hours} hour(s) "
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

        Use the nearest timestamp within 15 minutes, inclusive; ties favor the
        earlier timestamp. Missing or zero selected flow remains NaN rather than
        choosing a farther positive observation. An omitted source returns NaN
        at every grid point. Inputs are not modified.
        """
        if self.obs_inst is None:
            return pd.Series(np.nan, index=grid, name='observed')
        observations = self.obs_inst.rename('observed').to_frame()
        # Nearest matching favors the earlier observation on ties.
        formatted = pd.merge_asof(
            pd.DataFrame(index=grid), observations,
            left_index=True, right_index=True,
            tolerance=pd.Timedelta(minutes=15), direction='nearest',
        )['observed']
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

        k = 24 // self.dt_hours  # Integer sample count for array indexing.
        is_midnight = index == dates  # One boolean per timestamp.
        arithmetic_mean = not is_midnight.any()  # No midnight endpoints to half-weight.

        if arithmetic_mean:
            # Keep only calendar days with exactly k samples. np.mean retains
            # NaN, so a day with a missing flow cannot supply a correction ratio.
            groups = pd.Series(np.arange(len(index)), index=dates).groupby(level=0)
            full_days = [(date, rows.to_numpy()) for date, rows in groups if len(rows) == k]
            correction_dates = pd.DatetimeIndex([date for date, _ in full_days])
            if not full_days:
                return obs_sim_working
            # One row of sample positions per complete calendar day.
            positions = np.stack([rows for _, rows in full_days])
        else:
            starts = np.flatnonzero(is_midnight)  # Integer positions of midnight samples.
            # Keep starts with a following midnight; the shared grid is already regular.
            starts = starts[starts + k < len(index)]
            # [:, None] makes starts a column; add k + 1 offsets, sharing midnights.
            positions = starts[:, None] + np.arange(k + 1)
            correction_dates = dates[starts]

        # Align daily targets to eligible days; absent observations become NaN.
        observed = self.obs_daily.reindex(correction_dates).to_numpy(dtype=float, na_value=np.nan)
        q = obs_sim_working.AdjustQ_Inst.to_numpy(dtype=float, na_value=np.nan).copy()
        for _ in range(self.max_iterations):
            samples = q[positions]  # Rows are days; columns are samples within each day.
            if arithmetic_mean:
                daily_mean = samples.mean(axis=1)  # Reduce each day to one mean.
            else:
                daily_mean = (0.5 * samples[:, 0] + samples[:, 1:-1].sum(axis=1)
                              + 0.5 * samples[:, -1]) / k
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
            if not arithmetic_mean:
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
            Include the bundled simulation. Default is True. When False, supply
            ``dt_hours`` explicitly through keyword arguments.
        **kwargs
            Calculation settings passed to :class:`AdjustQ`, such as ``blend``,
            ``interp_type``, ``error_tol``, ``max_iterations``, and ``dt_hours``.

        Returns
        -------
        AdjustQ
            An initialized instance; access :attr:`adjustq` to calculate its flow series.

        Examples
        --------
        >>> model = AdjustQ.load_example()
        >>> flow = model.adjustq
        >>> observed = AdjustQ.load_example(sim=False, dt_hours=6).adjustq
        """

        # Bundled NRKW1 source locations.
        config = {
            'daily_flow_csv': 'flow_daily_NRKW1.csv',
            'inst_flow_csv': 'flow_instantaneous_NRKW1.csv',
            'sim_flow_dir': 'results_por_02',
        }

        #If the sim option is set to False then set the sim_flow_dir key to None
        if not sim:
            config['sim_flow_dir'] = None


        # Load the inputs while the bundled example directory is available.
        with utils._get_example_dir('NRKW1') as example_dir:
            # Construct paths before loading the sources.
            daily_flow = os.path.join(example_dir,config['daily_flow_csv'])
            inst_flow = os.path.join(example_dir,config['inst_flow_csv'])
            #If the sim option is set to False then set the sim_path to None
            if sim:
                sim_path = os.path.join(example_dir,config['sim_flow_dir'])
            else:
                sim_path = None

            return cls(daily_flow, inst_flow, sim_path, **kwargs)
