Plotting source catalog
=======================

``AdjustQ``, ``NwsrfsRun``, and ``Evaluation`` expose a thin ``.plot`` accessor.
This release implements source discovery and internal adapters only. Time-series
preparation, drawing methods, and canned recipes are not implemented yet.
The catalog works without Matplotlib. The optional plotting dependency is declared
for the forthcoming renderers::

    pip install 'nwsrfspy[plot]'

Discover sources without computing model outputs::

    from nwsrfs_py.simulation import NwsrfsRun

    nwsrfsrun = NwsrfsRun.load_example("NRKW1")
    catalog = nwsrfsrun.plot.available()
    print(catalog[["identifier", "units", "temporal", "available", "reason"]])

``available()`` returns a fresh DataFrame with identifiers, descriptions, data and
index kinds, native units, temporal semantics, timestamp convention, default
reducer, label, style, known columns, availability/reason, and relevant planned
recipes. Recipe names describe intended consumers, not currently callable methods.
Unknown columns are ``None``. The catalog reads only explicit stored configuration
and input-presence information; it does not calculate outputs to discover columns.
Inactive model sources remain listed and raise an informative error when selected.

Source names
------------

A source name is a short identifier for data that already belongs to the object
before ``.plot``. The name you can use depends on which object owns the accessor.
For example, ``nwsrfsrun.plot`` resolves sources registered for a
:class:`~nwsrfs_py.simulation.NwsrfsRun` object, while
``evaluation.plot`` resolves sources registered for a
:class:`~nwsrfs_py.performance.Evaluation` object. Names are passed as strings; the resolver does not
accept a pandas object or a Python expression.

For an ``AdjustQ`` object, the registered names are:

* ``obs_daily``: daily observations.
* ``obs_inst``: instantaneous observations.
* ``sim``: the simulation series supplied to AdjustQ, if present.
* ``adjustq``: the adjusted-flow result.

For a ``NwsrfsRun`` object, direct time-series names include ``sim``,
``daily_flow``, ``inst_flow``, ``upflow``, ``forcing_ptps``, ``sacsnow_tci``,
``lagk_route``, ``chanloss_qadj``, ``chanloss_adj``, and ``consuse_qadj``.
A source can be listed while unavailable when its model/input is inactive; the
catalog's ``available`` and ``reason`` columns explain that case.

Some run properties return dictionaries of DataFrames. To select one DataFrame
from such a property, write the property name, a dot, then the dictionary key.
For example, ``sacsnow_states.swe`` means the ``"swe"`` DataFrame from
``nwsrfsrun.sacsnow_states``. Other registered dictionary entries include:

* ``forcings_raw.map``, ``forcings_raw.mat``, and ``forcings_raw.ptps``.
* ``forcings.map``, ``forcings.mat``, ``forcings.pet``, ``forcings.ptps``, and
  ``forcings.etd``.
* ``sacsnow_states.<key>``, ``lagk_states.<key>``, and
  ``consuse_states.<key>`` for the documented keys in those state dictionaries.

The angle-bracket part above is explanatory: replace it with a real key, such as
``lagk_states.routed``. A dot here is only the adapter's naming convention; it
is not evaluated as Python attribute access or arbitrary code. Pass the complete
name as a string. The dictionary roots (such as ``sacsnow_states`` by itself)
are not time-series sources.

Some run sources describe lookup tables used by later plot recipes rather than
ordinary time series: ``pars``, ``uh``, ``adc_table``, ``lagk_table``,
``fa_factors``, ``forcings_climo``, ``peadj_table``, ``adj_table``, and
``area_elev_table``. For example, ``lagk_table`` is a reach-keyed mapping with a
separate flow grid for each reach. These are registered for specific recipe use;
they are not all suitable for generic time-series plotting. ``pars`` has no
single known unit because its rows contain different parameters.

For an ``Evaluation`` object, use ``data`` for the observed and simulated pair,
or ``observed`` and ``simulated`` to select either Series individually. These
names refer to the evaluator's configured columns even when the underlying
column names differ. An Evaluation constructed directly from a DataFrame has
unknown flow units and temporal meaning; ``Evaluation.from_run()`` records the
known semantics of the flow pair it creates.

The registered identifiers appear in ``nwsrfsrun.plot.available()`` and can
be passed to the plotting methods planned for later steps. P2 does not yet expose
a public method for drawing data. Raw pandas Series/DataFrames, dictionary
objects/specifications, and quoted expressions such as
``"sacsnow_states['swe']"`` are not source identifiers. There is no public
registration or data-export API.

Method-derived sources have fixed, explicit options:

* ``sacsnow_sf`` calls ``nwsrfsrun.sacsnow_sf(return_inst=True)``.
* ``sacsnow_sf.mean`` calls ``nwsrfsrun.sacsnow_sf(return_inst=False)``. This is the
  existing adjacent-endpoint average, labeled at the **start** of the interval;
  the final endpoint is repeated by the existing method. Both adapters honor
  the NwsrfsRun object's ``shift_sf`` setting without modifying it.
* ``uh`` uses the existing property at ``nwsrfsrun.dt_hours``. Arbitrary
  ``return_uh(tstep)`` and ``return_sf(tci)`` calls are not source identifiers.
  Evaluation recipes will call ``evaluate()`` explicitly in later steps;
  arbitrary method invocation is not supported by source resolution.

Semantics and lifetime
----------------------

Flow sources use cfs; CONS_USE's documented ``cfsd`` outputs are daily mean
rates in cfs, not accumulated volumes. Daily flows use day-start calendar labels.
Instantaneous flow uses sample timestamps and the existing weighted-endpoint
mean convention for future daily aggregation. Interval precipitation, evaporation,
and runoff depths use mm and a sum reducer; SAC/SNOW stored depths use mm and a
mean reducer. Forcings and SAC/SNOW outputs use interval-end labels, consistent
with the midnight-to-previous-day forcing treatment in the simulation. CONS_USE
``ce`` is a daily total depth; ``rfstor`` is a day-start storage state.
Fractions use ``1``. Temperature adjustments are differences (``delta_degC``),
not absolute temperatures. Lookup sources have no temporal reducer.

An independently constructed Evaluation has unknown units and temporal meaning;
column names and magnitudes never imply cfs. ``Evaluation.from_run()`` retains
private plotting provenance for daily-mean or instantaneous cfs pairs. This does
not introduce package-wide unit metadata or change evaluation calculations.
Future preparation must reject conversions or aggregations that require unknown
metadata.

An accessor retains its parent but caches no data. Saved run accessors therefore
resolve updated parameters on every call, including after ``update_pars()``.
Existing lazy properties keep their own cache behavior. Evaluation remains a
snapshot; create a new Evaluation after updating a run. Catalog creation and
source resolution import neither Matplotlib nor Pint. No selection, resampling,
conversion, or drawing occurs in this step.

.. autoclass:: nwsrfs_py.plots.PlotAccessor
   :members: available
