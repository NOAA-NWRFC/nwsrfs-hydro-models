"""Prepare separate zone stacks for runoff contribution and SAC storage occupancy.

Apply joint runoff coverage before time aggregation. Calculate storage fractions
from matching zone capacities and keep their unrounded values separate from
the layers used for rendering.
"""

import numpy as np
import pandas as pd

from ._plot_prepare import _prepare

# In bottom-to-top stack order.
_RUNOFF_COMPONENTS = {
    "ssur": "Surface runoff",
    "sif": "Interflow",
    "sdro": "Direct runoff",
    "roimp": "Impervious runoff",
    "bfs": "Supplemental baseflow",
    "bfp": "Primary baseflow",
}

_STORAGE_CAPACITIES = {
    "uztwc": "uztwm",
    "uzfwc": "uzfwm",
    "lztwc": "lztwm",
    "lzfsc": "lzfsm",
    "lzfpc": "lzfpm",
}

# About eight float32 epsilons, allowing for SAC state and capacity rounding.
_STORAGE_TOLERANCE = 1e-6


def _runoff_contributions(resolved, zones, *, normalize=True, **options):
    """Prepare zone-specific runoff values and optional fractions on joint support.

    Parameters
    ----------
    resolved : sequence of tuple
        Registered (descriptor, data) pairs for the six runoff components.
        The sources share the same interval-total semantics and units.
    zones : sequence of str
        Selected zone columns in panel order.
    normalize : bool, default True
        Compute fractions of the jointly prepared total when requested.
    **options : dict
        Time selection, aggregation, coverage, and display options for _prepare.

    Returns
    -------
    dict
        Each zone maps to (component values, total, fractions or None, depth
        unit). A zero total has missing fractions, while jointly observed raw
        zeros remain zero.
    """
    frames = {source.label: data for source, data in resolved}
    source = resolved[0][0]
    results = {}
    for zone in zones:
        native = pd.concat({key: frame[zone] for key, frame in frames.items()}, axis=1)
        # Every component must use the same native samples, even with relaxed
        # coverage or when a seasonal bucket pools summaries across years.
        joint = native.where(native.notna().all(axis=1), axis=0)
        prepared = _prepare(source, joint, columns=list(frames), **options)
        values = prepared.values
        total = values.sum(axis=1, min_count=len(frames))
        fractions = values.div(total.where(total != 0), axis=0) if normalize else None
        results[zone] = values, total, fractions, prepared.units[source.label]
    return results


def _storage_fractions(source, data, capacities, **options):
    """Compute unrounded filled and empty fractions using same-zone capacity.

    Parameters
    ----------
    source : _Source
        Descriptor of the registered SAC storage state.
    data : pandas.DataFrame
        Storage depths with one column per zone, in mm.
    capacities : pandas.Series
        Positive finite SAC capacities in mm, indexed by selected zone.
    **options : dict
        Time selection, aggregation, and coverage options for _prepare.

    Returns
    -------
    dict of str to pandas.DataFrame
        Each selected zone maps to unrounded Filled and Empty fractions,
        retaining missing values and possible excursions outside [0, 1].
    """
    invalid = ~np.isfinite(capacities) | (capacities <= 0)
    if invalid.any():
        zones = ", ".join(map(str, capacities.index[invalid]))
        raise ValueError(f"Storage capacity for {source.label!r} must be finite and positive: {zones}")
    values = _prepare(source, data, columns=capacities.index, **options).values
    full = values.div(capacities, axis=1)
    return {zone: pd.DataFrame({"Filled": full[zone], "Empty": 1 - full[zone]})
            for zone in capacities.index}


def _storage_layers(fractions, *, zone, state):
    """Validate storage fractions and convert them to percentage layers.

    Parameters
    ----------
    fractions : pandas.DataFrame
        Unrounded filled and empty fractions for one zone.
    zone, state : str
        Zone and SAC state identifiers used in consistency errors.

    Returns
    -------
    pandas.DataFrame
        Filled and Empty percentages. Fractions within 1e-6 of an endpoint
        render at that endpoint. The input fractions remain unchanged.

    Raises
    ------
    ValueError
        If a filled fraction lies more than 1e-6 outside [0, 1].
    """
    full = fractions["Filled"]
    invalid = (full < -_STORAGE_TOLERANCE) | (full > 1 + _STORAGE_TOLERANCE)
    if invalid.any():
        time = full.index[invalid][0]
        raise ValueError(
            f"Storage state {state!r} in zone {zone!r} has a filled fraction "
            f"of {full.loc[time]:.8g} at {time}, outside [0, 1] "
            f"with tolerance {_STORAGE_TOLERANCE:g}"
        )
    display = full.mask(full.abs() <= _STORAGE_TOLERANCE, 0)
    display = display.mask((display - 1).abs() <= _STORAGE_TOLERANCE, 1)
    return pd.DataFrame({"Filled": display * 100, "Empty": (1 - display) * 100})
