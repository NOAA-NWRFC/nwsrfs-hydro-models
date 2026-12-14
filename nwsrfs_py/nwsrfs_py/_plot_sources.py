"""Private, controlled plotting adapters. No rendering or model-output caches."""

from collections.abc import Sequence
from dataclasses import asdict, dataclass, field, replace
from typing import Callable


# Static source inventory. Availability requirements and column selectors are
# interpreted separately below; these descriptors never inspect model outputs.
@dataclass(frozen=True)
class _SourceDefinition:
    """Describe a registered time series without inspecting or calculating data.

    Inventory entries specify availability requirements, temporal meaning,
    native units and default reduction so adapters can resolve sources safely.

    Parameters
    ----------
    identifier : str
        Registered source name used by the controlled resolver.
    requirement : str
        Named model requirement or input-presence check for availability.
    data_kind : str
        Expected data container kind, such as series, frame or mapping.
    temporal : str
        Meaning of each value, such as instantaneous, daily_mean, interval_total or state.
    timestamp : str
        Timestamp convention: sample, interval_start, interval_end or day_start.
    reducer : str or None
        Reduction rule: mean, sum or weighted_endpoint_mean; None means unknown.
    units : str, dict or None
        Verified native unit label or column-to-unit mapping; None means unknown.
    attribute : str or None
        Stored parent attribute supplying this source, when specified.
    color : str
        Default Matplotlib color name for the source.
    recipe : str
        Additional intended recipe consuming this source.

    Returns
    -------
    _SourceDefinition
        Immutable inventory entry describing a time-series source and its defaults.
    """
    identifier: str
    requirement: str
    data_kind: str
    temporal: str
    timestamp: str
    reducer: str | None
    units: object = "cfs"
    attribute: str | None = None
    color: str = "tab:blue"
    recipe: str = "timeseries"


@dataclass(frozen=True)
class _FieldDefinition:
    """Describe one field of a model's dictionary of time-series outputs.

    Shared field definitions keep units, reducers and model requirements
    consistent when constructing zonal forcing and state adapters.

    Parameters
    ----------
    key : str
        Dictionary field name identifying one model output.
    units : str, dict or None
        Verified native unit label or column-to-unit mapping; None means unknown.
    temporal : str
        Meaning of each value, such as instantaneous, daily_mean, interval_total or state.
    reducer : str or None
        Reduction rule: mean, sum or weighted_endpoint_mean; None means unknown.
    requirement : str
        Named model requirement or input-presence check for availability.

    Returns
    -------
    _FieldDefinition
        Immutable description of one forcing or state field and its aggregation semantics.
    """
    key: str
    units: str
    temporal: str
    reducer: str
    requirement: str = "localflow"


@dataclass(frozen=True)
class _LookupDefinition:
    """Describe a non-time-series table reserved for specific plot recipes.

    Index meaning and supported recipes distinguish parameter curves and
    lookup tables from sources eligible for generic time-series preparation.

    Parameters
    ----------
    identifier : str
        Registered source name used by the controlled resolver.
    requirement : str
        Named model requirement or input-presence check for availability.
    units : str, dict or None
        Verified native unit label or column-to-unit mapping; None means unknown.
    index_kind : str
        Meaning of the index, such as datetime, month or parameter.
    recipes : tuple of str
        Intended plotting consumers for this source.
    data_kind : str
        Expected data container kind, such as series, frame or mapping.

    Returns
    -------
    _LookupDefinition
        Immutable inventory entry describing a lookup table and its intended recipes.
    """
    identifier: str
    requirement: str
    units: object
    index_kind: str
    recipes: tuple[str, ...]
    data_kind: str = "frame"



# Run flow inputs and outputs, with model requirements and averaging conventions.
_RUN_FLOW_SOURCES = (
    _SourceDefinition("sim", "always", "series", "instantaneous", "sample", "weighted_endpoint_mean"),
    _SourceDefinition("daily_flow", "input:daily_flow", "frame", "daily_mean", "day_start", "mean"),
    _SourceDefinition("inst_flow", "input:inst_flow", "frame", "instantaneous", "sample", "weighted_endpoint_mean"),
    _SourceDefinition("upflow", "input:upflow", "frame", "instantaneous", "sample", "weighted_endpoint_mean"),
    _SourceDefinition("lagk_route", "routing", "frame", "instantaneous", "sample", "weighted_endpoint_mean"),
    _SourceDefinition("chanloss_qadj", "chanloss", "series", "instantaneous", "sample", "weighted_endpoint_mean"),
    _SourceDefinition("chanloss_adj", "chanloss", "series", "instantaneous", "sample", "weighted_endpoint_mean"),
    _SourceDefinition("consuse_qadj", "consuse", "series", "daily_mean", "day_start", "mean"),
)
# Forcing fields shared by raw and adjusted zonal time-series adapters.
_FORCING_SOURCES = tuple(
    _FieldDefinition(key, units, temporal, reducer)
    for key, units, temporal, reducer in (
        ("map", "mm", "interval_total", "sum"),
        ("mat", "degC", "interval_mean", "mean"),
        ("ptps", "1", "interval_mean", "mean"),
        ("pet", "mm", "interval_total", "sum"),
        ("etd", "mm", "interval_total", "sum"),
    )
)
# SAC/SNOW interval water-depth totals, summed during temporal aggregation.
_SAC_TOTALS = tuple(
    _FieldDefinition(key, "mm", "interval_total", "sum",
                     "snow17" if key == "psfall" else "localflow")
    for key in ("map_pxadj", "etd_peadj", "tci", "aet", "roimp", "sdro", "ssur",
                "sif", "bfs", "bfp", "raim", "psfall", "prain")
)
# SAC/SNOW storage depths and snow-covered fraction, averaged over time.
_SAC_STORES = tuple(
    _FieldDefinition(key, "1" if key == "aesc" else "mm", "state", "mean",
                     "snow17" if key in {"swe", "aesc", "neghs", "liqw"} else "localflow")
    for key in ("uztwc", "uzfwc", "lztwc", "lzfsc", "lzfpc", "adimc",
                "swe", "aesc", "neghs", "liqw")
)
# LAG-K routing diagnostics, distinguishing instantaneous flows from stored states.
_LAGK_STATES = (
    _FieldDefinition("routed", "cfs", "instantaneous", "weighted_endpoint_mean", "routing"),
    _FieldDefinition("lag_time", "hours", "state", "mean", "routing"),
    _FieldDefinition("k_inflow", "cfs", "instantaneous", "weighted_endpoint_mean", "routing"),
    _FieldDefinition("k_storage", "cfs", "state", "mean", "routing"),
)
# CONS_USE daily flow rates, consumptive-use depth totals, and return-flow storage.
_CONSUSE_STATES = (
    _FieldDefinition("qadj", "cfs", "daily_mean", "mean", "consuse"),
    _FieldDefinition("qdiv", "cfs", "daily_mean", "mean", "consuse"),
    _FieldDefinition("qrf_in", "cfs", "daily_mean", "mean", "consuse"),
    _FieldDefinition("qrf_out", "cfs", "daily_mean", "mean", "consuse"),
    _FieldDefinition("qol", "cfs", "daily_mean", "mean", "consuse"),
    _FieldDefinition("qcd", "cfs", "daily_mean", "mean", "consuse"),
    _FieldDefinition("ce", "mm", "interval_total", "sum", "consuse"),
    _FieldDefinition("rfstor", "mm", "state", "mean", "consuse"),
)
# Run parameter and lookup tables reserved for specific diagnostic plot recipes.
_RUN_LOOKUPS = (
    _LookupDefinition("pars", "always", None, "parameter", ()),
    _LookupDefinition("uh", "localflow", "cfs/in", "elapsed_hours", ("uh",)),
    _LookupDefinition("adc_table", "snow17", "1", "swe/ai", ("adc",)),
    _LookupDefinition("lagk_table", "routing", "hours", "streamflow_cfs", ("lagk",), "mapping"),
    _LookupDefinition("fa_factors", "localflow", {"map": "1", "mat": "delta_degC", "pet": "1", "ptps": "1"}, "month", ("forcing_adjust",)),
    _LookupDefinition("forcings_climo", "localflow", {"map": "mm/month", "mat": "degC", "pet": "mm/month", "ptps": "1"}, "month", ("forcing_adjust",)),
    _LookupDefinition("peadj_table", "localflow", "1", "month", ("forcing_adjust",)),
    _LookupDefinition("adj_table", "chanloss", "chanloss_units", "month", ("flow_components",)),
    _LookupDefinition("area_elev_table", "elevation", "m", "area_fraction", ()),
)
# AdjustQ observations, optional simulation, and adjusted daily-flow result.
_ADJUSTQ_SOURCES = (
    _SourceDefinition("obs_daily", "input:obs_daily", "series", "daily_mean", "day_start", "mean", attribute="obs_daily", color="black", recipe="hydrograph"),
    _SourceDefinition("obs_inst", "input:obs_inst", "series", "instantaneous", "sample", "weighted_endpoint_mean", attribute="obs_inst", color="black", recipe="hydrograph"),
    _SourceDefinition("sim", "input:sim", "series", "instantaneous", "sample", "weighted_endpoint_mean", attribute="sim", recipe="hydrograph"),
    _SourceDefinition("adjustq", "always", "series", "daily_mean", "day_start", "mean", attribute="adjustq", color="tab:green", recipe="hydrograph"),
)
# Evaluation's paired frame and individual series; provenance supplies known units.
_EVALUATION_SOURCES = (
    _SourceDefinition("data", "always", "frame", "unknown", "unknown", None, units=None, color="black", recipe="scatter"),
    _SourceDefinition("observed", "always", "series", "unknown", "unknown", None, units=None, color="black", recipe="scatter"),
    _SourceDefinition("simulated", "always", "series", "unknown", "unknown", None, units=None, recipe="scatter"),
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
    style: tuple = (("color", "tab:blue"), ("linewidth", 1.5), ("linestyle", "-"))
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
    entries = {}
    fields = vars(parent)

    def add(name, *, attr=None, key=None, getter=None, active=None, **metadata):
        """Add a descriptor with a controlled getter and default label/style.

        Attribute and dictionary-key routes are developer-owned constants;
        method-derived sources supply an explicit getter instead.

        Parameters
        ----------
        name : str
            Registered name or named requirement being processed.
        attr : str or None
            Developer-owned parent attribute name; defaults to the registered name.
        key : str
            Dictionary field name identifying one model output.
        getter : callable or None
            Controlled callable accepting the parent and returning source data.
        active : bool or None
            Known availability flag; None leaves availability deferred.
        **metadata : dict
            Additional source metadata forwarded to the _Source descriptor.

        Returns
        -------
        None
            Adds a descriptor to the enclosing entries dictionary; returns no value.
        """
        # attr/key are developer-owned constants, never parsed user expressions.
        if getter is None:
            attr = attr or name

            def getter(obj, attr=attr, key=key):
                """Read the registered attribute and optional dictionary field.

                Parameters
                ----------
                obj : object
                    Parent instance from which the registered attribute is read.
                attr : str or None
                    Developer-owned parent attribute name; defaults to the registered name.
                key : str
                    Dictionary field name identifying one model output.

                Returns
                -------
                object or None
                    Existing parent attribute or selected dictionary value; None indicates unavailable data.
                """
                value = getattr(obj, attr)
                return value if key is None or value is None else value.get(key)

        if active is not None:
            metadata.update(available=bool(active),
                            reason="" if active else "Required model or input is inactive")
        metadata.setdefault("description", name.replace("_", " "))
        leaf = name.rsplit(".", 1)[-1]
        metadata.setdefault("label", leaf)
        color = {
            "daily_flow": "black", "inst_flow": "black", "mat": "tab:red",
            "swe": "tab:cyan", "pet": "tab:orange", "etd": "tab:orange",
            "aet": "tab:green", "aesc": "tab:purple",
        }.get(leaf, "tab:blue")
        metadata.setdefault("style", (("color", color), ("linewidth", 1.5),
                                      ("linestyle", "--" if leaf == "daily_flow" else "-")))
        entries[name] = _Source(name, getter, **metadata)

    def flow(name, *, daily=False, **kwargs):
        """Add a cfs source with daily-mean or instantaneous flow semantics.

        Parameters
        ----------
        name : str
            Registered name or named requirement being processed.
        daily : bool
            Whether the flow contains day-start daily means rather than instantaneous samples.
        **kwargs : dict
            Remaining source metadata forwarded to the adapter builder.

        Returns
        -------
        None
            Adds a flow descriptor to the enclosing inventory; returns no value.
        """
        add(name, units="cfs", temporal="daily_mean" if daily else "instantaneous",
            timestamp="day_start" if daily else "sample", reducer="mean" if daily
            else "weighted_endpoint_mean", **kwargs)

    if kind == "adjustq":
        for definition in _ADJUSTQ_SOURCES:
            present = (True if definition.requirement == "always" else
                       fields.get(definition.requirement.partition(":")[2]) is not None)
            getter = lambda obj, attr=definition.attribute: getattr(obj, attr)
            add(definition.identifier, getter=getter, active=present,
                data_kind=definition.data_kind, units=definition.units,
                temporal=definition.temporal, timestamp=definition.timestamp,
                reducer=definition.reducer,
                style=(("color", definition.color), ("linewidth", 1.5), ("linestyle", "-")),
                recipes=("timeseries", definition.recipe))
        return entries

    if kind == "evaluation":
        semantics = fields.get("_plot_flow_semantics")
        for definition in _EVALUATION_SOURCES:
            name = definition.identifier
            getter = ((lambda obj: obj.data) if name == "data" else
                      lambda obj, name=name: obj.data[getattr(obj, name)])
            add(name, getter=getter, active=True, data_kind=definition.data_kind,
                columns=((parent.observed, parent.simulated) if name == "data" else None),
                units="cfs" if semantics else definition.units,
                temporal=semantics or definition.temporal,
                timestamp=("day_start" if semantics == "daily_mean" else
                           "sample" if semantics else definition.timestamp),
                reducer=("mean" if semantics == "daily_mean" else
                         "weighted_endpoint_mean" if semantics else definition.reducer),
                recipes=("timeseries", definition.recipe),
                style=(("color", definition.color), ("linewidth", 1.5), ("linestyle", "-")))
        return entries

    if kind != "nwsrfsrun":
        raise ValueError(f"Unknown plot parent kind: {kind!r}")

    local = _run_requirement("localflow", fields)
    snow = _run_requirement("snow17", fields)
    routing = _run_requirement("routing", fields)
    cu = _run_requirement("consuse", fields)
    cl = _run_requirement("chanloss", fields)
    elevation = _run_requirement("elevation", fields)

    def labels(field_name):
        """Copy stored zone/reach names for metadata without resolving outputs.

        Parameters
        ----------
        field_name : str
            Stored configuration field containing zone or reach names.

        Returns
        -------
        tuple
            Stored zone or reach labels, or an empty tuple when the field is absent.
        """
        value = fields.get(field_name)
        return tuple(value) if value is not None else ()

    columns_for = {"upflow": labels("upflow_names"),
                   "lagk_route": labels("upflow_names")}
    for definition in _RUN_FLOW_SOURCES:
        available = _run_requirement(definition.requirement, fields)
        add(definition.identifier, active=available, units=definition.units,
            data_kind=definition.data_kind, columns=columns_for.get(definition.identifier),
            temporal=definition.temporal, timestamp=definition.timestamp,
            reducer=definition.reducer)

    for group in ("forcings_raw", "forcings"):
        for definition in _FORCING_SOURCES:
            key = definition.key
            if group == "forcings_raw" and key in ("pet", "etd"):
                continue
            raw_forcings = fields.get("forcings_raw")
            present = (raw_forcings is not None and raw_forcings.get(key) is not None
                       if group == "forcings_raw" else local)
            add(f"{group}.{key}", attr=group, key=key, active=local and present,
                columns=labels("zone_names"), units=definition.units,
                temporal=definition.temporal, timestamp="interval_end",
                reducer=definition.reducer)

    add("forcing_ptps", active=elevation, columns=labels("zone_names"), units="1",
        temporal="interval_mean", timestamp="interval_end", reducer="mean")
    add("sacsnow_tci", active=local, columns=labels("zone_names"), units="mm",
        temporal="interval_total", timestamp="interval_end", reducer="sum")
    for definition in _SAC_TOTALS + _SAC_STORES:
        add(f"sacsnow_states.{definition.key}", attr="sacsnow_states",
            key=definition.key,
            active=_run_requirement(definition.requirement, fields),
            columns=labels("zone_names"), units=definition.units,
            temporal=definition.temporal, timestamp="interval_end",
            reducer=definition.reducer)

    for instantaneous, name in ((True, "sacsnow_sf"), (False, "sacsnow_sf.mean")):
        flow(name, active=local,
             getter=lambda obj, value=instantaneous: obj.sacsnow_sf(return_inst=value),
             columns=labels("uh_zone_names"))
        if not instantaneous:
            entries[name] = replace(entries[name], temporal="interval_mean",
                                    timestamp="interval_start", reducer="mean")

    for definition in _LAGK_STATES:
        add(f"lagk_states.{definition.key}", attr="lagk_states", key=definition.key,
            active=_run_requirement(definition.requirement, fields),
            columns=labels("upflow_names"), units=definition.units,
            temporal=definition.temporal, timestamp="sample", reducer=definition.reducer)
    for definition in _CONSUSE_STATES:
        add(f"consuse_states.{definition.key}", attr="consuse_states",
            key=definition.key,
            active=_run_requirement(definition.requirement, fields),
            data_kind="series" if definition.key == "qadj" else "frame",
            columns=None if definition.key == "qadj" else labels("consuse_names"),
            units=definition.units, temporal=definition.temporal,
            timestamp="day_start", reducer=definition.reducer)

    for definition in _RUN_LOOKUPS:
        available = _run_requirement(definition.requirement, fields)
        units = definition.units
        if units == "chanloss_units":
            pars = fields.get("chanloss_pars")
            units = ("1" if pars.cl_type == 1 else "cfs") if pars is not None else None
        add(definition.identifier, active=available, units=units,
            index_kind=definition.index_kind, data_kind=definition.data_kind,
            temporal="lookup", timestamp="not_applicable",
            recipes=definition.recipes)
    return entries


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
        Ordered (source descriptor, resolved data) pairs. Data are existing parent outputs and are not copied here.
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
        resolved.append((source, data))
    return resolved
