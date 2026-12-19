"""Prepare lookup curves and monthly forcing diagnostics for plotting.

Convert unit hydrograph, ADC, and LAG-K tables into plot coordinates,
including per-reach flow limits and optional LAG-K density. Prepare forcing
climatologies and effective adjustment bounds on an October–September axis.
"""

from collections.abc import Sequence

import numpy as np
import pandas as pd
from scipy.stats import gaussian_kde

from ._plot_prepare import _convert, _select

# Sample the KDE over the observed range for display while keeping its original
# normalization, including probability outside that range.
_DENSITY_GRID_SIZE = 256


def _forcing_climatologies(climatology, factors, fields, unit_system, limits):
    """Prepare baseline and adjusted forcing climatologies and bounds.

    Add MAT temperature differences and multiply MAP, PET, and PTPS by their
    monthly factors. Resolve the model's default bounds in native units before
    converting the curves and bounds together.

    Parameters
    ----------
    climatology, factors : tuple
        Registered (descriptor, table) pairs for forcings_climo and fa_factors.
    fields : sequence of str
        Forcing columns in panel order.
    unit_system : {None, "english", "metric"}
        Display units for both curves, applied after adjustment in native units.
    limits : dict of str to numpy.ndarray
        Enabled forcing fields mapped to 12-by-2 arrays of lower and upper
        bounds in native units, ordered January through December. A bound
        of -999 selects the model's climatology-based default for that month.

    Returns
    -------
    dict
        Pairs of (frame, display unit) keyed by forcing field. The frames
        contain ``baseline`` and ``adjusted`` columns and, for fields in
        ``limits``, ``lower`` and ``upper`` columns. Rows are ordered
        October through September. Missing or reversed bounds are masked.
    """
    source, baseline = climatology
    factor_source, adjustments = factors
    months = (10, 11, 12, 1, 2, 3, 4, 5, 6, 7, 8, 9)
    output = {}
    for field in fields:
        original = _numeric(baseline.loc[list(months), [field]], f"{field} climatology")[field]
        adjustment = _numeric(adjustments.loc[list(months), [field]], f"{field} adjustment")[field]
        adjusted = (original + adjustment if factor_source.units[field] == "delta_degC"
                    else original * adjustment)
        values = pd.DataFrame({"baseline": original, "adjusted": adjusted})
        if field in limits:
            columns = ["lower", "upper"]
            configured = pd.DataFrame(limits[field], index=range(1, 13), columns=columns)
            configured = configured.loc[list(months)]
            # FA resolves sentinel bounds against the native climatology. For
            # negative MAT, the larger multiplier produces the lower bound.
            multipliers = (0.75, 1.25) if field == "ptps" else (0.9, 1.1)
            defaults = original.to_numpy()[:, None] * multipliers
            if field == "mat":
                defaults.sort(axis=1)
            effective = configured.where(configured != -999.0, defaults)
            values[columns] = effective.where(effective["lower"] <= effective["upper"], axis=0)
        curves, units = _convert(values, source.units[field], unit_system)
        output[field] = curves, units["baseline"]
    return output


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


def _numeric(data, context):
    """Copy real numeric table values, allowing NaNs but rejecting infinities.

    Parameters
    ----------
    data : pandas.DataFrame
        Table whose columns must contain real numeric values.
    context : str
        Source or operation name included in validation errors.

    Returns
    -------
    pandas.DataFrame
        Independent floating-point copy with the original labels.
    """
    if any(not pd.api.types.is_numeric_dtype(t) or pd.api.types.is_bool_dtype(t)
           or pd.api.types.is_complex_dtype(t) for t in data.dtypes):
        raise TypeError(f"{context} must contain real numeric values")
    result = data.astype(float).copy()
    if np.isinf(result.to_numpy()).any():
        raise ValueError(f"{context} contains infinite values")
    return result


def _zone_curves(source, table, zone, unit_system=None):
    """Prepare registered UH or ADC curves without changing lookup data.

    Parameters
    ----------
    source : _Source
        Descriptor identifying the lookup type, index meaning, and native units.
    table : pandas.DataFrame
        UH ordinates indexed by elapsed hours, or ADC values indexed by SWE/AI.
        For an ADC MultiIndex, the final column level identifies the zones.
    zone : str, int, sequence or None
        Zone identifiers to prepare. None selects every table zone.
    unit_system : {None, "english", "metric"}
        Display system for UH ordinates. ADC coordinates are dimensionless.

    Returns
    -------
    tuple
        Ordered zone-to-(x,y) arrays and known x/y axis labels. UH padding is
        trimmed after each last valid ordinate; internal missing values remain gaps.
    """
    if not isinstance(table, pd.DataFrame) or table.empty:
        raise ValueError(f"{source.identifier} requires a nonempty lookup table")
    data = table.copy(deep=True)
    if source.index_kind == 'swe/ai' and isinstance(data.columns, pd.MultiIndex):
        data.columns = data.columns.get_level_values(-1)
    if not data.columns.is_unique:
        raise ValueError('lookup zone names must be unique')
    selected = _selection(zone, list(data.columns), 'zone')
    data = _numeric(data.loc[:, selected], source.identifier)
    x = np.asarray(data.index, dtype=float)
    if not np.isfinite(x).all():
        raise ValueError('lookup coordinates must be finite')
    curves = {}
    if source.index_kind != 'swe/ai':
        if source.index_kind != 'elapsed_hours' or source.units != 'cfs/in':
            raise ValueError('UH requires verified elapsed_hours and cfs/in metadata')
        data, units = _convert(data, source.units, unit_system)
        for key in selected:
            y = data[key].to_numpy()
            valid = np.flatnonzero(~np.isnan(y))
            if not len(valid):
                raise ValueError(f'UH zone {key!r} has no valid ordinates')
            end = valid[-1] + 1
            curves[key] = (x[:end].copy(), y[:end].copy())
        return curves, 'Elapsed time (hours)', f'Unit hydrograph ({units[selected[0]]})'
    if source.index_kind != 'swe/ai' or source.units != '1':
        raise ValueError('ADC requires verified dimensionless SWE/AI metadata')
    for key in selected:
        y = data[key].to_numpy()
        if np.isnan(y).all():
            raise ValueError(f'ADC zone {key!r} has no valid values')
        curves[key] = (y.copy(), x.copy())
    labels = ('Areal snow cover fraction (AESC)', 'Normalized SWE (SWE/AI)')
    return curves, *labels


def _flow_limits(source, flows, reaches, quantiles, unit_system,
                 time_slice=None, water_year=None):
    """Return upstream-flow quantile limits for each reach in display units.

    Parameters
    ----------
    source : _Source
        Registered upstream-flow descriptor with verified native units.
    flows : pandas.DataFrame
        Original observations; only selected reaches and period contribute.
    reaches : sequence
        Validated reach names selected for the lookup plots.
    quantiles : pair of float
        Increasing non-exceedance probabilities between zero and one inclusive.
    unit_system : str or None
        Requested display conversion applied before calculating limits.
    time_slice, water_year : optional
        Mutually exclusive reference-period selectors shared with density.

    Returns
    -------
    tuple
        Reach-to-(lower, upper) discharge bounds and their display unit. NaNs are
        omitted; infinite, absent or degenerate selected samples raise before drawing.
    """
    bounds = np.asarray(quantiles)
    if (bounds.shape != (2,) or not np.issubdtype(bounds.dtype, np.number)
            or np.issubdtype(bounds.dtype, np.complexfloating)
            or not np.isfinite(bounds).all()
            or not 0 <= bounds[0] < bounds[1] <= 1):
        raise ValueError('flow_quantiles must contain two increasing probabilities between 0 and 1')
    if any(reach not in flows for reach in reaches):
        raise ValueError('selected reaches must have registered upstream-flow columns')
    selected = _select(flows.loc[:, reaches], time_slice, water_year)
    selected = _numeric(selected, 'upstream-flow limits')
    selected, units = _convert(selected, source.units, unit_system)
    if len(set(units.values())) != 1:
        raise ValueError('selected upstream-flow units must agree')
    limits = {}
    for reach in reaches:
        values = selected[reach].dropna().to_numpy()
        if not len(values):
            raise ValueError(f'Reach {reach!r}: flow_quantiles require valid upstream-flow samples')
        low, high = np.quantile(values, bounds, method='linear')
        if not np.isfinite((low, high)).all() or not low < high:
            raise ValueError(f'Reach {reach!r}: flow_quantiles must give finite, increasing limits')
        limits[reach] = (float(low), float(high))
    return limits, next(iter(units.values()))


def _lagk_curves(source, tables, reach, unit_system, flow_source=None,
                 flows=None, time_slice=None, water_year=None):
    """Prepare reach lookup curves and optional converted-flow KDE before rendering.

    Parameters
    ----------
    source : _Source
        Descriptor identifying lag and K in hours and the discharge index in cfs.
    tables : mapping
        Reach keys mapped to lookup tables with a discharge index and lag and k
        columns.
    reach : str, int, sequence or None
        Reach identifiers to prepare. None selects every lookup reach.
    unit_system : {None, "english", "metric"}
        Display system for discharge and its reciprocal density units.
    flow_source : _Source or None
        Upstream-flow descriptor providing native units when flows are supplied.
    flows : pandas.DataFrame or None
        Timestamp-indexed upstream samples keyed by reach. Supplying samples adds
        a density curve for each selected reach.
    time_slice : slice or None
        Actual-date selection for density samples.
    water_year : int or None
        Ending year of the October–September density period, mutually exclusive
        with time_slice.

    Returns
    -------
    tuple
        Reach-to-panel curve mappings and discharge unit. Density
        panels use x=density, y=flow on the fixed selected-minimum/maximum grid.
    """
    if source.index_kind != 'streamflow_cfs' or source.units != 'hours':
        raise ValueError('LAG-K requires verified streamflow_cfs and hours metadata')
    selected = _selection(reach, list(tables), 'reach')
    result = {}
    unit = None
    for key in selected:
        table = tables[key]
        if not isinstance(table, pd.DataFrame) or table.empty or not {'lag', 'k'} <= set(table):
            raise ValueError(f'Reach {key!r} requires lag and k lookup columns')
        data = _numeric(table[['lag', 'k']], f'Reach {key!r} lookup')
        q = pd.DataFrame({'flow': np.asarray(table.index, dtype=float)})
        if not np.isfinite(q.to_numpy()).all():
            raise ValueError(f'Reach {key!r} lookup flow must be finite')
        q, units = _convert(q, 'cfs', unit_system)
        unit = units['flow']
        result[key] = {panel: (data[panel].to_numpy(copy=True), q.flow.to_numpy(copy=True))
                       for panel in ('lag', 'k')}
        if flows is not None:
            if key not in flows:
                raise ValueError(f'Reach {key!r} has no registered upstream-flow column')
            try:
                observations = _select(flows[[key]], time_slice, water_year)
            except (ValueError, TypeError) as exc:
                raise ValueError(f'Reach {key!r} density period: {exc}') from exc
            observations = _numeric(observations, f'Reach {key!r} density')
            observations, flow_units = _convert(observations, flow_source.units, unit_system)
            if flow_units[key] != unit:
                raise ValueError(f'Reach {key!r} density and lookup units differ')
            values = observations[key].dropna().to_numpy()
            with np.errstate(over='ignore', invalid='ignore'):
                variance = np.var(values, ddof=1) if len(values) >= 2 else np.nan
            if len(values) < 2 or not np.isfinite(variance) or variance <= 0:
                raise ValueError(f'Reach {key!r} density requires >=2 samples and finite positive variance')
            try:
                estimator = gaussian_kde(values)
                grid = np.linspace(values.min(), values.max(), _DENSITY_GRID_SIZE)
                density = estimator(grid)
                if not np.isfinite(density).all():
                    raise ValueError('nonfinite density')
            except Exception as exc:
                raise ValueError(f'Reach {key!r} density estimation failed: {exc}') from exc
            result[key]['density'] = (density, grid)
    return result, unit
