Plotting source catalog
=======================

``AdjustQ``, ``NwsrfsRun``, and ``Evaluation`` expose a thin ``.plot`` accessor.
This release implements source discovery, internal adapters, and private
time-series preparation. Drawing methods and canned recipes are not implemented yet.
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
Preparation rejects conversions or aggregations that require unknown
metadata.

An accessor retains its parent but caches no data. Saved run accessors therefore
resolve updated parameters on every call, including after ``update_pars()``.
Existing lazy properties keep their own cache behavior. Evaluation remains a
snapshot; create a new Evaluation after updating a run. Catalog creation and
source resolution import neither Matplotlib nor Pint.

Internal preparation conventions
--------------------------------

Preparation is private infrastructure for forthcoming rendering methods, not a
public analysis or data-export API. It operates on copies of registered sources
and selects all real numeric columns by default. Explicit column selection
preserves column order. Indexes are sorted on a copy; duplicate timestamps,
NaT, duplicate columns, complex values, booleans and infinities are rejected
when selected. Missing values remain gaps.

Actual ``time_slice`` and ending ``water_year`` selection are mutually exclusive.
Date-only string endpoints include the entire last date, while timestamp
endpoints include that timestamp. WY 2024 spans October 1, 2023 through
September 30, 2024. Bounds use the source timezone; incompatible aware timezones
are rejected. Empty selections raise an error.

Chronological summaries support day, month and water year. Daily means for
instantaneous discharge reuse the existing weighted-midnight-endpoint helper;
preparation retains adjacent source samples before selecting the daily output
period. Missing endpoints or interior values invalidate that daily mean even
with relaxed coverage. Interval-end totals are assigned to the preceding
interval before calendar aggregation. Precipitation, evaporation and runoff
depths sum; temperatures, stores, fractions and daily flows average.

The private daily-mean helper accepts ``return_counts=True`` to return matching
means and nonmissing-sample counts, and ``include_incomplete=True`` to retain
boundary days with NaN means and their available counts. Both flags default to
False, preserving existing callers. Plot preparation requests both flags to
calculate coverage from the same sample windows used for daily means, including
shared midnight endpoints. Boundary retention never enables partial flow means.

Coverage defaults to 1.0 and is calculated separately per column against the
complete calendar period and native grid. Missing timestamps are represented by
NaNs, never zeros. Explicit thresholds from 0 to 1 permit partial arithmetic
summaries, but all-missing periods remain NaN. Monthly and water-year summaries
reduce prepared daily values and measure coverage against all calendar days in
the actual month or water year, including February 29. Selection can therefore
leave an incomplete edge month/year ineligible at full coverage.

Daily sources use a 24-hour grid; other sources use the model timestep when
available, otherwise the smallest observed spacing. Gaps must be multiples of
an integer-hour divisor of 24. This inference cannot detect a finer grid when
every intermediate sample is absent. Aggregation of a singleton needs known
daily semantics or an internal timestep. Aggregation assumes fixed 24-hour days
and rejects indexes spanning daylight-saving offset changes.

Seasonal transformations are separate from reference-period selection. A daily
cycle averages valid actual daily summaries, a monthly cycle averages valid
actual monthly summaries, and a timestep cycle averages corresponding
month/day/time positions. Each valid actual summary contributes equally.
Coordinates run October–September; daily and timestep coordinates use the
artificial nonleap year October 2098–September 2099 and omit February 29.
Monthly cycles retain leap-day contributions in their actual monthly summaries.
Monthly coordinates are month numbers ordered October–September.

``window_days=None`` is the default. Daily cycles accept integer widths 1–365,
excluding booleans, using existing backward seasonal ``Groupings`` rolling
membership on daily summaries. Width 1 equals the ordinary daily cycle. The
window reduction averages valid daily summaries, including daily precipitation
totals, and retains empty groups as NaN. Calendar wrapping and leap-day exclusion
follow ``Groupings``. Supplying ``window_days`` with any cycle other than
``"day"`` raises an error.

``resample`` is optional when using ``cycle``: daily and monthly cycles already
prepare daily and monthly summaries, respectively. If both options are supplied,
they must match: ``resample="day", cycle="day"`` or
``resample="month", cycle="month"``. Timestep cycles preserve within-day
positions and require ``resample=None``.

Private results retain values, contributor counts, coverage and display units.
Daily counts describe native samples (including both endpoints for weighted
means); larger-period counts describe valid days; cycle counts describe valid
actual summaries. Cycle coverage describes valid contributors relative to
selected calendar positions, including missing grid records. Eligibility is
applied to actual summaries before seasonal averaging.

Display conversion preserves native values when no unit system is requested.
Verified pairs include cfs/cms, mm/in, m/ft, absolute degC/degF and temperature
differences delta_degC/delta_degF; differences use no temperature offset.
Monthly depth and unit-hydrograph conversion preserve their dimensional
denominators. Hours, fractions and percentages are unchanged. Mixed-unit frames
use per-column metadata. Unknown units are preserved natively and raise an error
when conversion is requested; names and magnitudes never imply units. No Pint
dependency or public rendering method is introduced.

.. autoclass:: nwsrfs_py.plots.PlotAccessor
   :members: available
