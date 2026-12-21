"""Register plotting sources and resolve them against a model or evaluation.

Source definitions describe names, units, labels, plotting defaults, and the recipes that use each source.
Adapters report availability and retrieve the corresponding data on demand.
Run adapters include local discharge from the existing unit-hydrograph
output and the combined discharge before CHANLOSS and CONS_USE.
They also register the component and state series used by the SAC stacks.
"""

from collections.abc import Sequence
from dataclasses import asdict, dataclass, field
from typing import Callable

from .._utils import _after_spinup


# Static records describe sources; runtime adapters supply availability and data.
@dataclass(frozen=True)
class _SourceDefinition:
    """Describe any registered source using a common static inventory schema.

    Parameters
    ----------
    identifier : str
        Full registered name, including dictionary-field prefixes.
    requirement : str
        Model/input requirement checked without calculating outputs.
    units : str, dict or None
        Native units; chanloss_units is resolved from stored configuration.
    temporal, timestamp : str
        Value meaning and timestamp convention used by preparation.
    reducer : str or None
        Default actual-period aggregation rule; None for lookup/unknown data.
    data_kind, index_kind : str
        Container kind and index meaning.
    attribute, key : str or None
        Controlled attribute route and optional dictionary field. A missing
        attribute uses identifier; fixed method sources override the getter.
    columns_field : str or None
        Stored parent field supplying known zone/reach labels.
    color : str or None
        Preferred color. None uses Matplotlib's color cycle.
    linestyle : str
        Default line style.
    recipes : tuple of str
        Intended consumers, including timeseries where applicable.

    Returns
    -------
    _SourceDefinition
        Static descriptor shared by time-series and lookup inventories.
    """
    identifier: str
    requirement: str = "always"
    units: object = None
    temporal: str = "unknown"
    timestamp: str = "unknown"
    reducer: str | None = None
    data_kind: str = "frame"
    index_kind: str = "datetime"
    attribute: str | None = None
    key: str | None = None
    columns_field: str | None = None
    color: str | None = None
    linestyle: str = "-"
    recipes: tuple = ("timeseries",)


# Run inputs, model outputs and lookup tables with full controlled access routes.
_RUN_SOURCES = (
    _SourceDefinition("sim", units="cfs", temporal="instantaneous", timestamp="sample",
        reducer="weighted_endpoint_mean", data_kind="series", color=None),
    _SourceDefinition("daily_flow", requirement="input:daily_flow", units="cfs",
        temporal="daily_mean", timestamp="day_start", reducer="mean", color="black", linestyle="--"),
    _SourceDefinition("inst_flow", requirement="input:inst_flow", units="cfs",
        temporal="instantaneous", timestamp="sample", reducer="weighted_endpoint_mean",
        color="black"),
    _SourceDefinition("upflow", requirement="input:upflow", units="cfs", temporal="instantaneous",
        timestamp="sample", reducer="weighted_endpoint_mean", columns_field="upflow_names",
        color=None),
    _SourceDefinition("lagk_route", requirement="routing", units="cfs", temporal="instantaneous",
        timestamp="sample", reducer="weighted_endpoint_mean", columns_field="upflow_names",
        color=None),
    _SourceDefinition("chanloss_qadj", requirement="chanloss", units="cfs",
        temporal="instantaneous", timestamp="sample", reducer="weighted_endpoint_mean",
        data_kind="series", color=None),
    _SourceDefinition("chanloss_adj", requirement="chanloss", units="cfs", temporal="instantaneous",
        timestamp="sample", reducer="weighted_endpoint_mean", data_kind="series", color=None),
    _SourceDefinition("consuse_qadj", requirement="consuse", units="cfs", temporal="daily_mean",
        timestamp="day_start", reducer="mean", data_kind="series", color=None),
    # Raw and adjusted zonal forcing fields.
    _SourceDefinition("forcings_raw.map", requirement="raw:map", units="mm",
        temporal="interval_total", timestamp="interval_end", reducer="sum",
        attribute="forcings_raw", key="map", columns_field="zone_names", color=None),
    _SourceDefinition("forcings_raw.mat", requirement="raw:mat", units="degC",
        temporal="interval_mean", timestamp="interval_end", reducer="mean",
        attribute="forcings_raw", key="mat", columns_field="zone_names", color="tab:red"),
    _SourceDefinition("forcings_raw.ptps", requirement="raw:ptps", units="1",
        temporal="interval_mean", timestamp="interval_end", reducer="mean",
        attribute="forcings_raw", key="ptps", columns_field="zone_names", color=None),
    _SourceDefinition("forcings.map", requirement="localflow", units="mm",
        temporal="interval_total", timestamp="interval_end", reducer="sum", attribute="forcings",
        key="map", columns_field="zone_names", color=None),
    _SourceDefinition("forcings.mat", requirement="localflow", units="degC",
        temporal="interval_mean", timestamp="interval_end", reducer="mean", attribute="forcings",
        key="mat", columns_field="zone_names", color="tab:red"),
    _SourceDefinition("forcings.ptps", requirement="localflow", units="1", temporal="interval_mean",
        timestamp="interval_end", reducer="mean", attribute="forcings", key="ptps",
        columns_field="zone_names", color=None),
    _SourceDefinition("forcings.pet", requirement="localflow", units="mm",
        temporal="interval_total", timestamp="interval_end", reducer="sum", attribute="forcings",
        key="pet", columns_field="zone_names", color="tab:orange"),
    _SourceDefinition("forcings.etd", requirement="localflow", units="mm",
        temporal="interval_total", timestamp="interval_end", reducer="sum", attribute="forcings",
        key="etd", columns_field="zone_names", color="tab:orange"),
    # Additional forcing and local-runoff outputs.
    _SourceDefinition("forcing_ptps", requirement="elevation", units="1", temporal="interval_mean",
        timestamp="interval_end", reducer="mean", columns_field="zone_names", color=None),
    _SourceDefinition("sacsnow_tci", requirement="localflow", units="mm", temporal="interval_total",
        timestamp="interval_end", reducer="sum", columns_field="zone_names", color=None),
    # SAC/SNOW interval totals, storage depths and snow-covered fraction.
    _SourceDefinition("sacsnow_states.map_pxadj", requirement="localflow", units="mm",
        temporal="interval_total", timestamp="interval_end", reducer="sum",
        attribute="sacsnow_states", key="map_pxadj", columns_field="zone_names", color=None),
    _SourceDefinition("sacsnow_states.etd_peadj", requirement="localflow", units="mm",
        temporal="interval_total", timestamp="interval_end", reducer="sum",
        attribute="sacsnow_states", key="etd_peadj", columns_field="zone_names", color=None),
    _SourceDefinition("sacsnow_states.tci", requirement="localflow", units="mm",
        temporal="interval_total", timestamp="interval_end", reducer="sum",
        attribute="sacsnow_states", key="tci", columns_field="zone_names", color=None),
    _SourceDefinition("sacsnow_states.aet", requirement="localflow", units="mm",
        temporal="interval_total", timestamp="interval_end", reducer="sum",
        attribute="sacsnow_states", key="aet", columns_field="zone_names", color="tab:green"),
    _SourceDefinition("sacsnow_states.roimp", requirement="localflow", units="mm",
        temporal="interval_total", timestamp="interval_end", reducer="sum",
        attribute="sacsnow_states", key="roimp", columns_field="zone_names", color=None,
        recipes=("timeseries", "runoff_contribution")),
    _SourceDefinition("sacsnow_states.sdro", requirement="localflow", units="mm",
        temporal="interval_total", timestamp="interval_end", reducer="sum",
        attribute="sacsnow_states", key="sdro", columns_field="zone_names", color=None,
        recipes=("timeseries", "runoff_contribution")),
    _SourceDefinition("sacsnow_states.ssur", requirement="localflow", units="mm",
        temporal="interval_total", timestamp="interval_end", reducer="sum",
        attribute="sacsnow_states", key="ssur", columns_field="zone_names", color=None,
        recipes=("timeseries", "runoff_contribution")),
    _SourceDefinition("sacsnow_states.sif", requirement="localflow", units="mm",
        temporal="interval_total", timestamp="interval_end", reducer="sum",
        attribute="sacsnow_states", key="sif", columns_field="zone_names", color=None,
        recipes=("timeseries", "runoff_contribution")),
    _SourceDefinition("sacsnow_states.bfs", requirement="localflow", units="mm",
        temporal="interval_total", timestamp="interval_end", reducer="sum",
        attribute="sacsnow_states", key="bfs", columns_field="zone_names", color=None,
        recipes=("timeseries", "runoff_contribution")),
    _SourceDefinition("sacsnow_states.bfp", requirement="localflow", units="mm",
        temporal="interval_total", timestamp="interval_end", reducer="sum",
        attribute="sacsnow_states", key="bfp", columns_field="zone_names", color=None,
        recipes=("timeseries", "runoff_contribution")),
    _SourceDefinition("sacsnow_states.raim", requirement="localflow", units="mm",
        temporal="interval_total", timestamp="interval_end", reducer="sum",
        attribute="sacsnow_states", key="raim", columns_field="zone_names", color=None),
    _SourceDefinition("sacsnow_states.psfall", requirement="snow17", units="mm",
        temporal="interval_total", timestamp="interval_end", reducer="sum",
        attribute="sacsnow_states", key="psfall", columns_field="zone_names", color=None),
    _SourceDefinition("sacsnow_states.prain", requirement="localflow", units="mm",
        temporal="interval_total", timestamp="interval_end", reducer="sum",
        attribute="sacsnow_states", key="prain", columns_field="zone_names", color=None),
    _SourceDefinition("sacsnow_states.uztwc", requirement="localflow", units="mm", temporal="state",
        timestamp="interval_end", reducer="mean", attribute="sacsnow_states", key="uztwc",
        columns_field="zone_names", color=None,
        recipes=("timeseries", "storage_percent_full")),
    _SourceDefinition("sacsnow_states.uzfwc", requirement="localflow", units="mm", temporal="state",
        timestamp="interval_end", reducer="mean", attribute="sacsnow_states", key="uzfwc",
        columns_field="zone_names", color=None,
        recipes=("timeseries", "storage_percent_full")),
    _SourceDefinition("sacsnow_states.lztwc", requirement="localflow", units="mm", temporal="state",
        timestamp="interval_end", reducer="mean", attribute="sacsnow_states", key="lztwc",
        columns_field="zone_names", color=None,
        recipes=("timeseries", "storage_percent_full")),
    _SourceDefinition("sacsnow_states.lzfsc", requirement="localflow", units="mm", temporal="state",
        timestamp="interval_end", reducer="mean", attribute="sacsnow_states", key="lzfsc",
        columns_field="zone_names", color=None,
        recipes=("timeseries", "storage_percent_full")),
    _SourceDefinition("sacsnow_states.lzfpc", requirement="localflow", units="mm", temporal="state",
        timestamp="interval_end", reducer="mean", attribute="sacsnow_states", key="lzfpc",
        columns_field="zone_names", color=None,
        recipes=("timeseries", "storage_percent_full")),
    _SourceDefinition("sacsnow_states.adimc", requirement="localflow", units="mm", temporal="state",
        timestamp="interval_end", reducer="mean", attribute="sacsnow_states", key="adimc",
        columns_field="zone_names", color=None),
    _SourceDefinition("sacsnow_states.swe", requirement="snow17", units="mm", temporal="state",
        timestamp="interval_end", reducer="mean", attribute="sacsnow_states", key="swe",
        columns_field="zone_names", color="tab:cyan"),
    _SourceDefinition("sacsnow_states.aesc", requirement="snow17", units="1", temporal="state",
        timestamp="interval_end", reducer="mean", attribute="sacsnow_states", key="aesc",
        columns_field="zone_names", color="tab:purple"),
    _SourceDefinition("sacsnow_states.neghs", requirement="snow17", units="mm", temporal="state",
        timestamp="interval_end", reducer="mean", attribute="sacsnow_states", key="neghs",
        columns_field="zone_names", color=None),
    _SourceDefinition("sacsnow_states.liqw", requirement="snow17", units="mm", temporal="state",
        timestamp="interval_end", reducer="mean", attribute="sacsnow_states", key="liqw",
        columns_field="zone_names", color=None),
    # Local flow with fixed instantaneous/interval-mean method options.
    _SourceDefinition("sacsnow_sf", requirement="localflow", units="cfs", temporal="instantaneous",
        timestamp="sample", reducer="weighted_endpoint_mean", columns_field="uh_zone_names",
        color=None),
    _SourceDefinition("sacsnow_sf.mean", requirement="localflow", units="cfs",
        temporal="interval_mean", timestamp="interval_start", reducer="mean",
        columns_field="uh_zone_names", color=None),
    _SourceDefinition("local_flow", requirement="localflow", units="cfs",
        temporal="instantaneous", timestamp="sample", reducer="weighted_endpoint_mean",
        data_kind="series", color=None),
    _SourceDefinition("unadjusted_flow", units="cfs", temporal="instantaneous",
        timestamp="sample", reducer="weighted_endpoint_mean", data_kind="series",
        attribute="_sacsnow_lagk_sim", color=None),
    # LAG-K flow and routing-state diagnostics.
    _SourceDefinition("lagk_states.routed", requirement="routing", units="cfs",
        temporal="instantaneous", timestamp="sample", reducer="weighted_endpoint_mean",
        attribute="lagk_states", key="routed", columns_field="upflow_names", color=None),
    _SourceDefinition("lagk_states.lag_time", requirement="routing", units="hours",
        temporal="state", timestamp="sample", reducer="mean", attribute="lagk_states",
        key="lag_time", columns_field="upflow_names", color=None),
    _SourceDefinition("lagk_states.k_inflow", requirement="routing", units="cfs",
        temporal="instantaneous", timestamp="sample", reducer="weighted_endpoint_mean",
        attribute="lagk_states", key="k_inflow", columns_field="upflow_names", color=None),
    _SourceDefinition("lagk_states.k_storage", requirement="routing", units="cfs", temporal="state",
        timestamp="sample", reducer="mean", attribute="lagk_states", key="k_storage",
        columns_field="upflow_names", color=None),
    # CONS_USE daily rates, depth totals and return-flow storage.
    _SourceDefinition("consuse_states.qadj", requirement="consuse", units="cfs",
        temporal="daily_mean", timestamp="day_start", reducer="mean", data_kind="series",
        attribute="consuse_states", key="qadj", color=None),
    _SourceDefinition("consuse_states.qdiv", requirement="consuse", units="cfs",
        temporal="daily_mean", timestamp="day_start", reducer="mean", attribute="consuse_states",
        key="qdiv", columns_field="consuse_names", color=None),
    _SourceDefinition("consuse_states.qrf_in", requirement="consuse", units="cfs",
        temporal="daily_mean", timestamp="day_start", reducer="mean", attribute="consuse_states",
        key="qrf_in", columns_field="consuse_names", color=None),
    _SourceDefinition("consuse_states.qrf_out", requirement="consuse", units="cfs",
        temporal="daily_mean", timestamp="day_start", reducer="mean", attribute="consuse_states",
        key="qrf_out", columns_field="consuse_names", color=None),
    _SourceDefinition("consuse_states.qol", requirement="consuse", units="cfs",
        temporal="daily_mean", timestamp="day_start", reducer="mean", attribute="consuse_states",
        key="qol", columns_field="consuse_names", color=None),
    _SourceDefinition("consuse_states.qcd", requirement="consuse", units="cfs",
        temporal="daily_mean", timestamp="day_start", reducer="mean", attribute="consuse_states",
        key="qcd", columns_field="consuse_names", color=None),
    _SourceDefinition("consuse_states.ce", requirement="consuse", units="mm",
        temporal="interval_total", timestamp="day_start", reducer="sum", attribute="consuse_states",
        key="ce", columns_field="consuse_names", color=None),
    _SourceDefinition("consuse_states.rfstor", requirement="consuse", units="mm", temporal="state",
        timestamp="day_start", reducer="mean", attribute="consuse_states", key="rfstor",
        columns_field="consuse_names", color=None),
    # Parameter and lookup tables reserved for diagnostic recipes.
    _SourceDefinition("pars", temporal="lookup", timestamp="not_applicable", index_kind="parameter",
        recipes=(), color=None),
    _SourceDefinition("uh", requirement="localflow", units="cfs/in", temporal="lookup",
        timestamp="not_applicable", index_kind="elapsed_hours", recipes=("unit_hydrograph",), color=None),
    _SourceDefinition("adc_table", requirement="snow17", units="1", temporal="lookup",
        timestamp="not_applicable", index_kind="swe/ai", recipes=("adc",), color=None),
    _SourceDefinition("lagk_table", requirement="routing", units="hours", temporal="lookup",
        timestamp="not_applicable", data_kind="mapping", index_kind="streamflow_cfs",
        recipes=("lagk",), color=None),
    _SourceDefinition("fa_factors", requirement="localflow",
        units={"map": "1", "mat": "delta_degC", "pet": "1", "ptps": "1"}, temporal="lookup",
        timestamp="not_applicable", index_kind="month", recipes=("forcing_adjustment",),
        color=None),
    _SourceDefinition("forcings_climo", requirement="localflow",
        units={"map": "mm/month", "mat": "degC", "pet": "mm/month", "ptps": "1"}, temporal="lookup",
        timestamp="not_applicable", index_kind="month", recipes=("forcing_adjustment",),
        color=None),
    _SourceDefinition("peadj_table", requirement="localflow", units="1", temporal="lookup",
        timestamp="not_applicable", index_kind="month", recipes=(), color=None),
    _SourceDefinition("adj_table", requirement="chanloss", units="chanloss_units",
        temporal="lookup", timestamp="not_applicable", index_kind="month",
        recipes=(), color=None),
    _SourceDefinition("area_elev_table", requirement="elevation", units="m", temporal="lookup",
        timestamp="not_applicable", index_kind="area_fraction", recipes=(), color=None),
)

# AdjustQ observations, optional simulation and adjusted daily flow.
_ADJUSTQ_SOURCES = (
    _SourceDefinition("obs_daily", requirement="input:obs_daily", units="cfs",
        temporal="daily_mean", timestamp="day_start", reducer="mean", data_kind="series",
        attribute="obs_daily", color="black", recipes=("timeseries", "hydrograph")),
    _SourceDefinition("obs_inst", requirement="input:obs_inst", units="cfs",
        temporal="instantaneous", timestamp="sample", reducer="weighted_endpoint_mean",
        data_kind="series", attribute="obs_inst", color="black",
        recipes=("timeseries", "hydrograph")),
    _SourceDefinition("sim", requirement="input:sim", units="cfs", temporal="instantaneous",
        timestamp="sample", reducer="weighted_endpoint_mean", data_kind="series", attribute="sim",
        recipes=("timeseries", "hydrograph"), color=None),
    _SourceDefinition("adjustq", units="cfs", temporal="instantaneous", timestamp="sample",
        reducer="weighted_endpoint_mean", data_kind="series", attribute="adjustq", color="tab:green",
        recipes=("timeseries", "hydrograph")),
)

# Evaluation pairs and individual series; runtime provenance supplies known units.
_EVALUATION_SOURCES = (
    _SourceDefinition("data", color="black", recipes=("timeseries", "scatter")),
    _SourceDefinition("observed", data_kind="series", color="black",
        recipes=("timeseries", "scatter")),
    _SourceDefinition("simulated", data_kind="series", recipes=("timeseries", "scatter"),
        color=None),
)

@dataclass(frozen=True)
class _Source:
    """Bind a controlled data getter to the metadata needed by plotting code.

    Adapters create these descriptors without evaluating lazy model outputs.
    Resolution invokes the getter only after validating requested source names
    and availability; preparation consumes the temporal and unit metadata.

    Parameters
    ----------
    identifier : str
        Registered source name used by the controlled resolver.
    getter : callable or None
        Controlled callable accepting the parent and returning source data.
    description : str
        Human-readable source description for the catalog.
    data_kind : str
        Expected data container kind, such as series, frame or mapping.
    index_kind : str
        Meaning of the index, such as datetime, month or parameter.
    units : str, dict or None
        Verified native unit label or column-to-unit mapping; None means unknown.
    temporal : str
        Meaning of each value, such as instantaneous, daily_mean, interval_total or state.
    timestamp : str
        Timestamp convention: sample, interval_start, interval_end or day_start.
    reducer : str or None
        Reduction rule: mean, sum or weighted_endpoint_mean; None means unknown.
    label : str
        Default display label for the source.
    style : tuple of pairs
        Default plotting style options stored as key/value pairs.
    columns : tuple or None
        Known source column labels for the catalog; None means not known in advance.
    available : bool or None
        Known availability; None defers the check until resolution.
    reason : str
        Explanation of an unavailable or deferred source.
    recipes : tuple of str
        Intended plotting consumers for this source.

    Returns
    -------
    _Source
        Immutable adapter descriptor holding a controlled getter and plotting metadata; construction does not resolve data.
    """
    identifier: str
    getter: Callable = field(repr=False, compare=False)
    description: str = ""
    data_kind: str = "frame"
    index_kind: str = "datetime"
    units: object = None
    temporal: str = "unknown"
    timestamp: str = "unknown"
    reducer: str | None = None
    label: str = ""
    style: tuple = (("linewidth", 1.5), ("linestyle", "-"))
    columns: tuple | None = None
    available: bool | None = None
    reason: str = "Availability checked on resolution"
    recipes: tuple = ("timeseries",)

    def metadata(self):
        """Return catalog metadata, omitting the internal callable getter.

        Copy nested metadata so editing the catalog cannot change the adapter.

        Returns
        -------
        dict
            Catalog metadata copied from the descriptor, excluding the getter and expressing style options as a dictionary.
        """
        result = asdict(self)
        del result["getter"]
        result["style"] = dict(self.style)
        return result


def _names(sources):
    """Normalize registered-name requests to a nonempty tuple of strings.

    Reject raw data and mapping specifications before any source is resolved.

    Parameters
    ----------
    sources : str or sequence of str
        Registered source name or nonempty sequence of registered names.

    Returns
    -------
    tuple of str
        Validated source names in request order.
    """
    if isinstance(sources, str):
        return (sources,)
    if (not isinstance(sources, Sequence) or isinstance(sources, (bytes, bytearray))
            or not all(isinstance(name, str) for name in sources)):
        raise TypeError("sources must be a registered name or a sequence of names")
    if not sources:
        raise ValueError("sources must not be empty")
    return tuple(sources)


def _run_requirement(name, fields):
    """Check whether stored run configuration enables a source requirement.

    Inspect flags and input presence without triggering lazy model properties.

    Parameters
    ----------
    name : str
        Registered name or named requirement being processed.
    fields : dict
        Explicit instance fields from vars(parent), including flags and supplied inputs.

    Returns
    -------
    bool
        Whether the required model configuration or input is present.
    """
    local = fields["localflow_logic"]
    if name.startswith("raw:"):
        raw = fields.get("forcings_raw")
        return local and raw is not None and raw.get(name.partition(":")[2]) is not None
    snow = local and fields["snow17_logic"]
    requirements = {
        "always": True,
        "localflow": local,
        "snow17": snow,
        "routing": fields["upflow_logic"],
        "consuse": fields["consuse_logic"],
        "chanloss": fields["chanloss_logic"],
        "elevation": snow and not fields["ptps_logic"],
    }
    if name.startswith("input:"):
        return fields.get(name.partition(":")[2]) is not None
    return requirements[name]


def _adapters(parent, kind):
    """Build the registered source catalog for a supported parent type.

    Use explicit instance fields to determine availability, labels and known
    semantics without calling data getters or calculating model outputs.

    Parameters
    ----------
    parent : AdjustQ, NwsrfsRun or Evaluation
        Owning object whose registered data and configuration are inspected.
    kind : str
        Parent discriminator: adjustq, nwsrfsrun or evaluation.

    Returns
    -------
    dict of str to _Source
        Registered descriptors keyed by source identifier, without calculating their data.
    """
    inventories = {"nwsrfsrun": _RUN_SOURCES, "adjustq": _ADJUSTQ_SOURCES,
                   "evaluation": _EVALUATION_SOURCES}
    if kind not in inventories:
        raise ValueError(f"Unknown plot parent kind: {kind!r}")
    fields = vars(parent)
    entries = {}
    for definition in inventories[kind]:
        name = definition.identifier
        # Availability depends on stored flags/inputs, never on resolving data.
        if kind == "nwsrfsrun":
            active = _run_requirement(definition.requirement, fields)
        else:
            active = (definition.requirement == "always" or
                      fields.get(definition.requirement.partition(":")[2]) is not None)
        getter = _getter(definition)
        columns = None
        # Zone/reach names belong to the current parent, not the static inventory.
        if definition.columns_field is not None:
            labels = fields.get(definition.columns_field)
            columns = tuple(labels) if labels is not None else ()
        units = definition.units
        # CHANLOSS adjustment units depend on the configured loss formulation.
        if units == "chanloss_units":
            pars = fields.get("chanloss_pars")
            units = ("1" if pars.cl_type == 1 else "cfs") if pars is not None else None
        temporal, timestamp, reducer = definition.temporal, definition.timestamp, definition.reducer
        if kind == "evaluation":
            # Evaluation column names and flow provenance are instance-specific.
            getter = ((lambda obj: obj.data) if name == "data" else
                      lambda obj, name=name: obj.data[getattr(obj, name)])
            columns = (parent.observed, parent.simulated) if name == "data" else None
            semantics = fields.get("_plot_flow_semantics")
            if semantics:
                units, temporal = "cfs", semantics
                timestamp = "day_start" if semantics == "daily_mean" else "sample"
                reducer = "mean" if semantics == "daily_mean" else "weighted_endpoint_mean"
        style = {"linewidth": 1.5, "linestyle": definition.linestyle}
        if definition.color is not None:
            style["color"] = definition.color
        entries[name] = _Source(
            name, getter, description=name.replace("_", " "),
            data_kind=definition.data_kind, index_kind=definition.index_kind,
            units=units, temporal=temporal, timestamp=timestamp, reducer=reducer,
            label=name.rsplit(".", 1)[-1], columns=columns,
            available=bool(active), reason="" if active else "Required model or input is inactive",
            style=tuple(style.items()), recipes=definition.recipes,
        )
    return entries


def _getter(definition):
    """Build a controlled getter without evaluating the registered source.

    Parameters
    ----------
    definition : _SourceDefinition
        Static attribute/dictionary route or explicitly supported method name.

    Returns
    -------
    callable
        Parent-to-data getter; method options are fixed by the registered name.
    """
    if definition.identifier in ("sacsnow_sf", "sacsnow_sf.mean"):
        instantaneous = definition.identifier == "sacsnow_sf"
        return lambda obj: obj.sacsnow_sf(return_inst=instantaneous)
    if definition.identifier == "local_flow":
        def local_total(obj):
            """Sum instantaneous unit-hydrograph discharge across local zones.

            Parameters
            ----------
            obj : NwsrfsRun
                Run with active local-flow modeling. Its existing
                ``sacsnow_sf()`` method applies the run's timing convention.

            Returns
            -------
            pandas.Series
                Total local discharge in cfs at the original timestamps.
                The total is missing wherever any zone's discharge is missing.
            """
            flow = obj.sacsnow_sf()
            return flow.sum(axis=1, min_count=len(flow.columns)).rename("local_flow")

        return local_total

    def getter(obj):
        """Read the descriptor's controlled route from the owning parent.

        Parameters
        ----------
        obj : object
            Parent holding the registered attribute and optional dictionary.

        Returns
        -------
        object or None
            Existing data, or None if the attribute/dictionary entry is absent.
        """
        value = getattr(obj, definition.attribute or definition.identifier)
        return value if definition.key is None or value is None else value.get(definition.key)

    return getter


def _resolve(parent, kind, sources):
    """Validate registered names, then return their descriptors and live data.

    Validate the whole request before invoking getters so an invalid name or
    inactive source does not trigger unrelated lazy model calculations.

    Parameters
    ----------
    parent : AdjustQ, NwsrfsRun or Evaluation
        Owning object whose registered data and configuration are inspected.
    kind : str
        Parent discriminator: adjustq, nwsrfsrun or evaluation.
    sources : str or sequence of str
        Registered source name or nonempty sequence of registered names.

    Returns
    -------
    list of tuple
        Ordered (source descriptor, resolved data) pairs. Run time series
        exclude the configured spin-up period.
    """
    names = _names(sources)
    entries = _adapters(parent, kind)
    # Validate the entire request before triggering any lazy calculation.
    for name in names:
        if name not in entries:
            raise ValueError(f"Unknown plotting source {name!r}; see plot.available()")
        if entries[name].available is False:
            raise ValueError(f"Source {name!r} is unavailable: {entries[name].reason}")
    resolved = []
    for name in names:
        source = entries[name]
        data = source.getter(parent)
        if data is None:
            raise ValueError(f"Source {name!r} is unavailable")
        # Evaluation snapshots already exclude spin-up. Keep lookup tables intact.
        if kind == "nwsrfsrun" and source.index_kind == "datetime" and parent.spinup_years:
            data = _after_spinup(data, parent.dates[0], parent.spinup_years)
        resolved.append((source, data))
    return resolved
