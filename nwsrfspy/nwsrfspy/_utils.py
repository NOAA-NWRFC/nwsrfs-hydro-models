import os, numbers
from dataclasses import is_dataclass, fields
from importlib import resources
from contextlib import contextmanager
from pathlib import Path
from typing import Any, List
import pandas as pd
import numpy as np


def _spinup_years(value):
    """Validate the number of initial October–September water years to omit."""
    if isinstance(value, bool) or not isinstance(value, numbers.Integral) or value < 0:
        raise ValueError("spinup_years must be a nonnegative integer")
    return int(value)


def _after_spinup(data, start, years):
    """Use the simulation start for every source, including partial first years."""
    if not years:
        return data
    first = start.year + (start.month >= 10)
    water_year = data.index.year + (data.index.month >= 10)
    return data.loc[water_year >= first + years]


def _sampling_tolerance(tolerance):
    """Normalize a nonnegative nearest-observation matching tolerance."""
    tolerance = pd.Timedelta(tolerance)
    if pd.isna(tolerance) or tolerance < pd.Timedelta(0):
        raise ValueError("tolerance must be a nonnegative duration")
    return tolerance


def _nearest_flow(grid: pd.DatetimeIndex, observations: pd.Series,
                  tolerance="15min") -> pd.Series:
    """Sample observations at grid timestamps using nearest matching.

    Parameters
    ----------
    grid : pandas.DatetimeIndex
        Unique, increasing, nonmissing target timestamps.
    observations : pandas.Series
        Flow values with a unique, increasing, nonmissing DatetimeIndex using
        the same timezone as grid. Callers validate numeric flow eligibility.
    tolerance : str or pandas.Timedelta, default '15min'
        Nonnegative maximum timestamp distance, inclusive.

    Returns
    -------
    pandas.Series
        Observations on the target grid, preserving the observation name.
        Unmatched targets are NaN. Ties favor the earlier observation. Selected
        zero or missing values are retained; no farther observation is sought.
        Inputs are not modified. Flow filtering remains the caller's responsibility.
    """
    tolerance = _sampling_tolerance(tolerance)
    if not isinstance(observations, pd.Series):
        raise TypeError("observations must be a Series")
    for index in (grid, observations.index):
        if not isinstance(index, pd.DatetimeIndex):
            raise TypeError("grid and observations must use DatetimeIndex")
        if index.hasnans or not index.is_unique or not index.is_monotonic_increasing:
            raise ValueError("timestamps must be unique, nonmissing and increasing")
    if str(grid.tz) != str(observations.index.tz):
        raise ValueError("grid and observations must use the same timezone")
    source = observations.rename("observed").to_frame()
    source.index = source.index.as_unit("ns")
    # The left grid retains every target timestamp; nearest matches within tolerance
    # supply observations, otherwise NaN. The final column selection returns a Series.
    result = pd.merge_asof(
        pd.DataFrame(index=grid.as_unit("ns")), source,
        left_index=True, right_index=True,
        tolerance=tolerance, direction="nearest",
    )["observed"]
    result.index = grid.copy()
    return result.rename(observations.name)


def _daily_mean(data: pd.DataFrame | pd.Series, *, return_counts=False,
                include_incomplete=False):
    """Average a regular time series using the AdjustQ daily-mean convention.

    Parameters
    ----------
    data : pandas.DataFrame or pandas.Series
        Real numeric values on a unique, increasing, regular DatetimeIndex.
        A single row is assumed to represent a 24-hour value. For multiple rows,
        infer the interval from the timestamps: it must be 1, 2, 3, 4, 6, 8, 12,
        or 24 hours, with at least ``24 // interval_hours`` rows by default
        (for example, four rows for a six-hour interval). Empty inputs are rejected.
        Missing values are allowed. Select the columns to average before calling.
        The input is not modified.

    return_counts : bool, default False
        Return (means, counts), with nonmissing sample counts per column and day.
        Both midnight endpoints count as samples, regardless of their half weights.
    include_incomplete : bool, default False
        Retain incomplete boundary days with NaN means and available counts.
        Allow records shorter than one daily window; never compute partial means.
        A singleton still follows the existing 24-hour-value assumption.

    Returns
    -------
    pandas.DataFrame or pandas.Series, or tuple
        With return_counts=True, return (means, counts) in the input's container
        type, with matching indexes/names and integer counts. Otherwise return
        only means. Counts exclude NaNs but retain other values, as does the
        existing calculation. Incomplete days are omitted unless requested.
        Floating-point daily means in the same type as the input, preserving
        DataFrame columns or the Series name. Midnight date labels preserve the
        index name and timezone. By default only complete days are returned; a missing value
        makes that column's mean NaN for that day. If no days are complete, return
        an empty result of the same type.

    Notes
    -----
    For subdaily grids containing exact midnight samples, use ``k + 1`` samples
    per day, where ``k = 24 // dt_hours``. Give both midnight endpoints half
    weight and the interior samples full weight, then divide by k. Adjacent days
    share their midnight sample. Without exact midnight samples, use arithmetic
    means of calendar days containing exactly k samples. At a 24-hour timestep,
    return each value under its calendar date without averaging adjacent days.
    The minimum input count does not guarantee a complete averaging window:
    four six-hour samples starting at midnight are accepted, but produce no mean
    without the next midnight endpoint. Samples split across partial calendar
    days can likewise produce an empty result.

    This convention assumes fixed 24-hour days; use UTC or a fixed-offset timezone
    for data spanning daylight-saving changes. Missing timestamps are rejected;
    reindex to a regular grid with NaN values to represent gaps. Missing values
    are never silently dropped from a mean. Negative and nonfinite values are
    retained in the calculation; flow-specific eligibility checks belong to the
    caller.

    Examples
    --------
    >>> frame = pd.DataFrame(
    ...     {"flow": [0., 10., 20., 30., 80.]},
    ...     index=pd.date_range("2020-01-01", periods=5, freq="6h"),
    ... )
    >>> _daily_mean(frame).iloc[0, 0]
    np.float64(25.0)
    """
    # Require explicit Boolean flags rather than interpreting arbitrary truthy values.
    if not isinstance(return_counts, (bool, np.bool_)) or not isinstance(include_incomplete, (bool, np.bool_)):
        raise TypeError("return_counts and include_incomplete must be booleans")
    # Perform the calculation once in DataFrame form, then restore Series outputs.
    # Restore the original name explicitly, including None and non-string names.
    if isinstance(data, pd.Series):
        result = _daily_mean(data.to_frame(), return_counts=return_counts,
                             include_incomplete=include_incomplete)

        def as_series(frame):
            """Restore the original Series name for means or counts."""
            series = frame.iloc[:, 0]
            series.name = data.name
            return series
        return tuple(as_series(frame) for frame in result) if return_counts else as_series(result)
    if not isinstance(data, pd.DataFrame):
        raise TypeError("data must be a pandas DataFrame or Series")
    # Positional window indexing requires ordered, unique, valid timestamps.
    # Callers must represent missing timestamps as NaNs on a regular grid first.
    index = data.index
    if not isinstance(index, pd.DatetimeIndex):
        raise TypeError("data must have a DatetimeIndex")
    if index.hasnans:
        raise ValueError("data index must not contain NaT")
    if index.has_duplicates or not index.is_monotonic_increasing:
        raise ValueError("data timestamps must be unique and sorted in increasing order")
    # Validate every column before converting to floating-point sample arrays.
    for dtype in data.dtypes:
        if (not pd.api.types.is_numeric_dtype(dtype)
                or pd.api.types.is_bool_dtype(dtype)
                or pd.api.types.is_complex_dtype(dtype)):
            raise TypeError("data columns must contain real numeric values, not booleans")

    if len(index) == 0:
        raise ValueError("data must contain at least one row")
    # Preserve the established singleton convention: one row is a daily value.
    # Otherwise infer a fixed timestep and require an integer-hour divisor of 24.
    dt_hours = 24
    if len(index) > 1:
        step = index[1] - index[0]
        if not (index[1:] - index[:-1] == step).all():
            raise ValueError("data timestamps must have equal timesteps")
        if step % pd.Timedelta(hours=1):
            raise ValueError("data timestep must be a whole number of hours that divides 24")
        dt_hours = int(_integer_hours(int(step // pd.Timedelta(hours=1)), "data timestep"))
    k = 24 // dt_hours  # Number of intervals in a fixed 24-hour day.
    # Keep the original minimum-length validation unless boundary retention is enabled.
    # Enough rows alone do not guarantee a complete midnight-to-midnight window.
    if len(index) < k and not include_incomplete:
        raise ValueError(f"data must contain at least {k} rows for a {dt_hours}-hour timestep")

    # Calendar labels preserve the timezone; numerical work uses rows × columns.
    dates = index.normalize()
    values = data.to_numpy(dtype=float, na_value=np.nan)
    if dt_hours == 24:
        # Daily values need no endpoint averaging, only normalized date labels.
        # Their optional counts are 1 for present values and 0 for NaNs.
        means = pd.DataFrame(values.copy(), index=dates, columns=data.columns)
        return (means, means.notna().astype("int64")) if return_counts else means

    # Locate each calendar day's candidate window independently of flow NaNs.
    is_midnight = index == dates
    midnight = is_midnight.any()
    # Midnight grids share endpoints: six-hour data need five samples per day.
    # Shifted grids have no midnight endpoints and use four samples per day instead.
    width = k + 1 if midnight else k
    if midnight:
        # Each recorded midnight starts a candidate window, including the final
        # midnight even when no subsequent samples complete its day.
        starts = np.flatnonzero(is_midnight)
        # Include a candidate for a leading day whose midnight precedes the record.
        if index[0] != dates[0]:
            offset = int((index[0] - dates[0]) // pd.Timedelta(hours=dt_hours))
            starts = np.r_[-offset, starts]
        # A negative start represents an unobserved midnight. Use the first
        # available sample only to recover that window's calendar label.
        days = dates[np.maximum(starts, 0)]
        # Completeness depends on timestamps, independently of NaNs in any column.
        complete = (starts >= 0) & (starts + k < len(index))
    else:
        # Factorize consecutive dates to locate calendar-day blocks without a
        # Python loop. sizes counts timestamps, whereas return_counts counts values.
        groups, days = dates.factorize(sort=False)
        days = days.rename(index.name)
        sizes = np.bincount(groups)
        starts = np.cumsum(sizes) - sizes
        # Shifted grids can also have an incomplete leading calendar day.
        starts[0] -= int((index[0] - dates[0]) // pd.Timedelta(hours=dt_hours))
        complete = sizes == k

    # Omit incomplete timestamp windows, not complete windows with missing flows.
    if not include_incomplete:
        starts, days = starts[complete], days[complete]
    else:
        # Retain every date touched by the record, including incomplete edge days.
        days = pd.date_range(dates[0], dates[-1], freq="D", name=index.name)
    # Broadcasting constructs a days × window-width matrix of source row positions.
    # Gathering values below adds a column axis: days × samples × source columns.
    positions = starts[:, None] + np.arange(width)
    if not include_incomplete or complete.all():
        # Complete windows can be gathered directly, avoiding padding overhead.
        samples = values[positions]
    else:
        # Retained boundary windows use NaN padding to prevent partial means.
        valid = (positions >= 0) & (positions < len(index))
        # Clip only to make the array lookup safe; the validity mask subsequently
        # replaces out-of-record positions with NaNs, never repeated edge values.
        clipped = np.clip(positions, 0, len(index) - 1)
        if not midnight:
            # On shifted grids, an in-range row may belong to a neighboring day.
            # Compare integer timestamps to retain only this window's calendar date.
            sample_dates = dates.take(clipped.ravel()).asi8.reshape(positions.shape)
            valid &= sample_dates == days.asi8[:, None]
        samples = values[clipped]
        samples[~valid] = np.nan

    # Both boundary policies share exactly the same mean and optional count calculation.
    # Half-weight the midnight endpoints and divide by k intervals; otherwise use
    # the arithmetic mean. Ordinary sum/mean deliberately propagate NaNs, so neither
    # incomplete windows nor windows with missing flow values yield partial means.
    means = ((0.5 * samples[:, 0] + samples[:, 1:-1].sum(axis=1)
              + 0.5 * samples[:, -1]) / k if midnight else samples.mean(axis=1))
    result = pd.DataFrame(means, index=days, columns=data.columns)
    if return_counts:
        # Count nonmissing samples independently for each day and source column.
        # Both half-weight endpoints count as whole samples here; these are counts,
        # not integration weights. Skip this array reduction when counts are unneeded.
        counts = pd.DataFrame(np.count_nonzero(~np.isnan(samples), axis=1),
                              index=result.index, columns=data.columns)
        return result, counts
    return result


def _validate_nd_array(*args: np.ndarray, ndim: int = 1):
    """
    Check whether all provided NumPy arrays match the expected dimension.

    Args:
        ndim (int): Expected number of dimensions (e.g., 1, 2, 3)
        *args (np.ndarray): Numpy arrays to check shape.
    Returns:
        bool: Returns ``True`` if all the numpy array shapes are 1d, and returns ``False``
        if any of the numpy arrays are not.
    """
    for arg in args:

        if not isinstance(arg, np.ndarray):
            raise TypeError(f"Expected np.ndarray, got {type(arg).__name__}")
        if arg.ndim != ndim:
            return False
    return True

def _validate_array_length(arg1:np.ndarray, *args:np.ndarray):
    """
    Check to make sure all the numpy arrays have the same length. This function is flexible to compare multiple
    arrays.

    Args:
        arg1 (np.ndarray): The reference numpy array.
        *args (np.ndarray): Numpy arrays to compare length.
    Returns:
        bool: Returns ``True`` if all the numpy array lengths are the same, and returns ``False``
        if any of the numpy arrays are not.
    """
    check_len = len(arg1)
    for arg in args:
        if not check_len == len(arg):
            return False
    return True

def _validate_positive_values(*args: np.ndarray, allow_zero: bool = True):
    """
    Check to make sure all the numpy arrays have only positive values. This function is flexible to check multiple
    arrays.

    Args:
        *args (np.ndarray): Numpy arrays to check for positive values.
        allow_zero (bool, optional): If ``True`` (default), values must be non-negative (>= 0).
            If ``False``, values must be strictly positive (> 0).
    Returns:
        bool: ``True`` if all elements in all arrays meet the condition; ``False`` otherwise.s.
    """
    for arg in args:
        if not isinstance(arg, np.ndarray):
            raise TypeError(f"Expected np.ndarray, got {type(arg).__name__}")

        # Choose operator based on allow_zero flag
        is_valid = (arg >= 0) if allow_zero else (arg > 0)

        if not np.all(is_valid):
            return False

    return True

def _validate_time_arrays(instance, time_fields=("year", "month", "day", "hour")):
    """Validate time fields before timestep inference or integer conversion.

    Args:
        instance: Object containing the named time arrays. Call
            ``_validate_finite_fields`` first to check numeric, finite inputs.
        time_fields (tuple[str, ...]): Time fields to check. Daily models can
            pass ``("year", "month", "day")`` to omit the hour array.

    Raises:
        TypeError: If a time field is not a NumPy array.
        ValueError: If arrays are not one-dimensional, have unequal lengths,
            contain fewer than two timestamps, or have non-integer values.

    This function does not modify inputs or check calendar dates, timestep
    support, or continuity; those checks remain with the caller.
    """
    time_arrays = tuple(getattr(instance, name) for name in time_fields)

    if not _validate_nd_array(*time_arrays):
        raise ValueError("Time arrays must be 1D numpy arrays")

    if not _validate_array_length(*time_arrays):
        raise ValueError("Time arrays must have equal lengths")

    if len(time_arrays[0]) < 2:
        raise ValueError(
            f"{type(instance).__name__} requires at least two timestamps to infer the timestep"
        )

    for name, values in zip(time_fields, time_arrays):
        if not np.all(values == np.floor(values)):
            raise ValueError(f"{name} must contain integer values")


def _datetime_conversion(year,month,day,hour=0):
    """
    Converts time arrays to a datetime datatype within a pandas Series. This function is flexible to handle daily or 
    subdaily time arrays data.

    Args:
        year (np.ndarray): Array of years for each timestep (units: time).
        month (np.ndarray): Array of months corresponding to each timestep (units: time).
        day (np.ndarray): Array of days for each timestep (units: time).
        hour (np.ndarray | int): Array of hours corresponding to each timestep (units: time). Default: 0.
    Returns:
        pd.Series: Returns Series with a column named `datetime` with the time array converted 
        to datetime format.
    """
    df_datetime = pd.DataFrame({'year':year,'month':month,'day':day,'hour':hour})

    return pd.to_datetime(df_datetime).rename('datetime')

def _validate_timestep(dt_sec: int, year: np.ndarray, month: np.ndarray, 
                        day: np.ndarray, hour: np.ndarray | int = 0):
    """
    Converts time arrays to a datetime datatype and checks to make sure all time steps associated with the datetime match ``dt_sec``.
    
    Args:
        dt_sec (int): Timestep to verify in seconds (units: time).
        year (np.ndarray): Array of years for each timestep.
        month (np.ndarray): Array of months corresponding to each timestep.
        day (np.ndarray): Array of days for each timestep.
        hour (np.ndarray | int): Array of hours corresponding to each timestep. Default: 0.
    Returns:
        bool: Returns ``True`` if all the datetime timesteps are equal to ``dt_sec``, and returns ``False``
        if any of the timesteps do not equal ``dt_sec``.
    """
    df_datetime_check = _datetime_conversion(year,month,day,hour)

    # [1:] ignores the first NaT result from the diff
    datetime_check = df_datetime_check.diff().dt.total_seconds()[1:].astype(int)

    if not (datetime_check == dt_sec).all():
        return False

    return True

def _integer_hours(value, name):
    """
    Validate an hourly timestep and convert it to a 32-bit integer.

    Args:
        value (int): Timestep in hours. Must be one of 1, 2, 3, 4, 6, 8, 12, or 24.
        name (str): Parameter name to include in validation errors.
    Returns:
        np.int32: The validated timestep in hours.
    Raises:
        ValueError: If ``value`` is not an integer-hour divisor of 24, or is a boolean.
    """
    if (isinstance(value, (bool, np.bool_)) or
            not isinstance(value, numbers.Integral)):
        raise ValueError(f"{name} must be a positive integer number of hours that divides 24")
    if value <= 0 or value > 24 or 24 % value != 0:
        raise ValueError(f"{name} must be a positive integer number of hours that divides 24")
    return np.int32(value)

def _validate_finite_fields(instance, *, exclude_fields=()):
    """
    Check that every supplied dataclass field contains finite values.

    Fields set to None are skipped to support optional parameters.

    Args:
        instance: Dataclass instance containing numeric inputs.
        exclude_fields (tuple[str, ...]): Nonnumeric fields validated separately.

    Raises:
        TypeError: If instance is not a dataclass instance or a field
            contains unsupported nonnumeric values.
        ValueError: If a field contains NaN or infinity.
    """
    if isinstance(instance, type) or not is_dataclass(instance):
        raise TypeError("Expected a dataclass instance")

    for field in fields(instance):
        if field.name in exclude_fields:
            continue
        value = getattr(instance, field.name)

        if value is None:
            continue

        try:
            finite = np.isfinite(value)
        except TypeError as exc:
            raise TypeError(
                f"{field.name} must contain numeric values"
            ) from exc

        if not np.all(finite):
            raise ValueError(
                f"{field.name} must contain only finite values"
            )
            

def _define_timestep_sec(year: np.ndarray, month: np.ndarray,
                        day: np.ndarray, hour: np.ndarray | int = 0):
    """
    Converts time arrays to a datetime datatype and calculates the average timestep.

    Args:
        year (np.ndarray): Array of years for each timestep.
        month (np.ndarray): Array of months corresponding to each timestep.
        day (np.ndarray): Array of days for each timestep.
        hour (np.ndarray | int): Array of hours corresponding to each timestep. Default: 0.
    Returns:
        int: Returns the average timestep in seconds.
    """
    df_datetime = _datetime_conversion(year,month,day,hour)
    # [1:] ignores the first NaT result from the diff
    datetime_delta = df_datetime.diff().dt.total_seconds()[1:]
    return int(datetime_delta.mean())

def _dtype_conversion(arg:  np.ndarray, new_dtype: type):
    """
    Converts the values to the dtype specified by ``new_dtype``.

    Args:
        arg (np.ndarray | numbers.Number): Array or number to convert to new dtype.
        new_dtype (type): The dtype to convert to.
    Returns:
        np.ndarray | numbers.Number: Returns a new numpy array or scalar with values converted to ``new_dtype``.
    """
    try:
        if isinstance(arg, np.ndarray):
            return arg.astype(new_dtype)
        else:
            return new_dtype(arg)
    except TypeError as e:
        print(f"Error: Invalid dtype specified. {e}")
        raise
    except Exception as e:
        print(f"An unexpected error occurred during conversion: {e}")
        raise

def _dtype_conversion_batch(arg,  new_dtype: type, batch: list):
    """
    Batch conversion of values to a new datatype. The values are fields in a dataclass.

    Args:
        arg (object): Dataclass instance with fields listed in ``batch``.
        new_dtype (type): The dtype to convert to.
        batch (list): A list of field names within the dataclass.
    """
    if not is_dataclass(arg):
        raise TypeError(f"Expected a dataclass instance, got {type(arg).__name__}")
    
    dc_field_names = {x.name for x in fields(arg)} 
    
    #Check if the batch_field are all in the dataclass
    if not set(batch).issubset(dc_field_names):
        raise AttributeError(f"one or more of the field in the batch list are not in the dataclass")
    
    for field in batch:
        current_attr = getattr(arg, field)
        new_attr = _dtype_conversion(current_attr, new_dtype)
        #Update the dtype
        setattr(arg, field, new_attr)

def _add_dimension_batch(arg, batch: list):
    """
    Batch conversion of 1D :class:`numpy.ndarray` to 2D :class:`numpy.ndarray`.

    Args:
        arg (object): Dataclass instance with fields listed in ``batch``.
        batch (list): A list of field names within the dataclass that are :class:`numpy.ndarray`.
    """
    if not is_dataclass(arg):
        raise TypeError(f"Expected a dataclass instance, got {type(arg).__name__}")
    
    dc_field_names = {x.name for x in fields(arg)} 
    
    #Check if the batch_field are all in the dataclass
    if not set(batch).issubset(dc_field_names):
        raise AttributeError(f"one or more of the field in the batch list are not in the dataclass")
    
    for field in batch:
        current_attr = getattr(arg, field)
        
        if not isinstance(current_attr, np.ndarray):
            raise TypeError(f"Field '{field}' must be a np.ndarray, got {type(current_attr).__name__}")
        
        if current_attr.ndim == 1:
            setattr(arg, field, current_attr[:, np.newaxis])
        elif current_attr.ndim != 2:
            raise ValueError(f"Field '{field}' has ndim={current_attr.ndim}, expected 1 or 2")

def _arrayasfortran(arg, *, exclude_fields=()):
    """
    Batch conversion of all array fields to a FORTRAN friendly format.

    Args:
        arg (object): Dataclass instance to perform conversion on.
        exclude_fields (tuple[str, ...]): Fields not passed to Fortran.
    """
    if not is_dataclass(arg):
        raise TypeError(f"Expected a dataclass instance, got {type(arg).__name__}")

    for field in fields(arg):
        if field.name in exclude_fields:
            continue
        current_attr = getattr(arg, field.name)

        if np.isscalar(current_attr) or current_attr is None:
            continue

        try:
            new_attr = np.asfortranarray(current_attr)
            setattr(arg, field.name, new_attr)
        except Exception:
            continue

@contextmanager
def _get_example_dir(subfolder):
    """
    Returns the absolute path to a bundled data directory.
    Example: get_example_dir("NRKW1") returns the path to nwsrfspy/data/NRKW1
    """
    # We target the __init__.py within the subfolder to find the directory
    pkg = f"nwsrfspy.data.{subfolder}"
    init_file = resources.files(pkg) / "__init__.py"
    with resources.as_file(init_file) as p:
        yield str(Path(p).parent)

