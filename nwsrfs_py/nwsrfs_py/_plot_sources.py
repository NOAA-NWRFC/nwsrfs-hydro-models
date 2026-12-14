"""Private, controlled plotting adapters. No rendering or model-output caches."""

from collections.abc import Sequence
from dataclasses import asdict, dataclass, field, replace
from typing import Callable


# Static source inventory. Availability requirements and column selectors are
# interpreted separately below; these descriptors never inspect model outputs.
@dataclass(frozen=True)
class _SourceDefinition:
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
    key: str
    units: str
    temporal: str
    reducer: str
    requirement: str = "localflow"


@dataclass(frozen=True)
class _LookupDefinition:
    identifier: str
    requirement: str
    units: object
    index_kind: str
    recipes: tuple[str, ...]
    data_kind: str = "frame"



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
_SAC_TOTALS = tuple(
    _FieldDefinition(key, "mm", "interval_total", "sum",
                     "snow17" if key == "psfall" else "localflow")
    for key in ("map_pxadj", "etd_peadj", "tci", "aet", "roimp", "sdro", "ssur",
                "sif", "bfs", "bfp", "raim", "psfall", "prain")
)
_SAC_STORES = tuple(
    _FieldDefinition(key, "1" if key == "aesc" else "mm", "state", "mean",
                     "snow17" if key in {"swe", "aesc", "neghs", "liqw"} else "localflow")
    for key in ("uztwc", "uzfwc", "lztwc", "lzfsc", "lzfpc", "adimc",
                "swe", "aesc", "neghs", "liqw")
)
_LAGK_STATES = (
    _FieldDefinition("routed", "cfs", "instantaneous", "weighted_endpoint_mean", "routing"),
    _FieldDefinition("lag_time", "hours", "state", "mean", "routing"),
    _FieldDefinition("k_inflow", "cfs", "instantaneous", "weighted_endpoint_mean", "routing"),
    _FieldDefinition("k_storage", "cfs", "state", "mean", "routing"),
)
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
_ADJUSTQ_SOURCES = (
    _SourceDefinition("obs_daily", "input:obs_daily", "series", "daily_mean", "day_start", "mean", attribute="obs_daily", color="black", recipe="hydrograph"),
    _SourceDefinition("obs_inst", "input:obs_inst", "series", "instantaneous", "sample", "weighted_endpoint_mean", attribute="obs_inst", color="black", recipe="hydrograph"),
    _SourceDefinition("sim", "input:sim", "series", "instantaneous", "sample", "weighted_endpoint_mean", attribute="sim", recipe="hydrograph"),
    _SourceDefinition("adjustq", "always", "series", "daily_mean", "day_start", "mean", attribute="adjustq", color="tab:green", recipe="hydrograph"),
)
_EVALUATION_SOURCES = (
    _SourceDefinition("data", "always", "frame", "unknown", "unknown", None, units=None, color="black", recipe="scatter"),
    _SourceDefinition("observed", "always", "series", "unknown", "unknown", None, units=None, color="black", recipe="scatter"),
    _SourceDefinition("simulated", "always", "series", "unknown", "unknown", None, units=None, recipe="scatter"),
)



@dataclass(frozen=True)
class _Source:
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
        result = asdict(self)
        del result["getter"]
        result["style"] = dict(self.style)
        return result


def _names(sources):
    if isinstance(sources, str):
        return (sources,)
    if (not isinstance(sources, Sequence) or isinstance(sources, (bytes, bytearray))
            or not all(isinstance(name, str) for name in sources)):
        raise TypeError("sources must be a registered name or a sequence of names")
    if not sources:
        raise ValueError("sources must not be empty")
    return tuple(sources)


def _run_requirement(name, fields):
    """Resolve named run-source requirements from stored configuration only."""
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
    """Build metadata from explicit instance fields only; never call a getter."""
    entries = {}
    fields = vars(parent)

    def add(name, *, attr=None, key=None, getter=None, active=None, **metadata):
        # attr/key are developer-owned constants, never parsed user expressions.
        if getter is None:
            attr = attr or name

            def getter(obj, attr=attr, key=key):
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
