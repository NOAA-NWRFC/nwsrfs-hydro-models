Time-series plots and source catalog
====================================

``AdjustQ``, ``NwsrfsRun``, and ``Evaluation`` expose a thin ``.plot`` accessor.
Use ``timeseries()`` to draw registered sources as lines, points or bars.
Canned recipes are reserved for later releases. Source discovery works without
Matplotlib; install the optional dependency to draw plots::

    pip install 'nwsrfspy[plot]'

Discover sources without computing model outputs::

    from nwsrfs_py.simulation import NwsrfsRun

    nwsrfsrun = NwsrfsRun.load_example("NRKW1")
    catalog = nwsrfsrun.plot.available()
    print(catalog[["identifier", "units", "temporal", "available", "reason"]])

``available()`` returns a fresh DataFrame with identifiers, descriptions, data and
index kinds, native units, temporal semantics, timestamp convention, default
reducer, label, style, known columns, availability/reason, and relevant planned
recipes. The ``timeseries`` recipe is implemented; other recipe names describe
intended future consumers.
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
be passed to ``timeseries()``. Raw pandas Series/DataFrames, dictionary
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
mean convention for daily aggregation. Interval precipitation, evaporation,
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

Preparation is private infrastructure consumed by ``timeseries()``, not a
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
follow ``Groupings``. With ``cycle=None``, a supplied ``window_days`` instead
prepares daily summaries and averages a chronological trailing window, whether
``resample`` is omitted or equals ``"day"``. Other cycles and month/water-year
resampling reject a supplied width.

``resample`` is optional when using ``cycle``: daily and monthly cycles already
prepare daily and monthly summaries, respectively. If both options are supplied,
they must match: ``resample="day", cycle="day"`` or
``resample="month", cycle="month"``. Timestep cycles preserve within-day
positions and require ``resample=None``.

Private results retain values, contributor counts, coverage and display units.
Daily counts describe native samples (including both endpoints for weighted
means); larger-period counts describe valid days; cycle counts describe valid
actual summaries. Chronological-window counts describe valid daily summaries; coverage is valid
days divided by available calendar days, clipped at the actual record start.
Cycle coverage describes valid contributors relative to
selected calendar positions, including missing grid records. Eligibility is
applied to actual summaries before seasonal averaging.

Display conversion preserves native values when no unit system is requested.
Verified pairs include cfs/cms, mm/in, m/ft, absolute degC/degF and temperature
differences delta_degC/delta_degF; differences use no temperature offset.
Monthly depth and unit-hydrograph conversion preserve their dimensional
denominators. Hours, fractions and percentages are unchanged. Mixed-unit frames
use per-column metadata. Unknown units are preserved natively and raise an error
when conversion is requested; names and magnitudes never imply units. No Pint
dependency is required for preparation.

Drawing and overlays
--------------------

All explicit options apply to the whole call. Omitted aggregation and style
options use each source's metadata. DataFrame sources select all numeric columns
by default; ``columns`` selects their actual keys, including tuples for MultiIndex
columns. Series ignore ``columns``. Default styles stay fixed per source, so
selecting fewer columns or changing source order does not change their colors.
Use separate calls to customize individual curves.

A shared-option multi-source call can draw SWE and precipitation with common
selection, conversion and style options::

    import matplotlib.pyplot as plt
    from nwsrfs_py.simulation import NwsrfsRun

    run = NwsrfsRun.load_example("NRKW1")
    fig, ax = plt.subplots()
    run.plot.timeseries(
        ["sacsnow_states.swe", "forcings.map"],
        ax=ax, cycle="day", window_days=15, unit_system="metric", alpha=0.6,
    )
    ax.set_ylabel("Water depth (mm)")

For mixed line/bar overlays, make separate calls with the same axes::

    fig, ax = plt.subplots()
    run.plot.timeseries(
        "sacsnow_states.swe", ax=ax, kind="line", resample="day",
        unit_system="english", color="tab:blue",
    )
    run.plot.timeseries(
        "forcings.map", ax=ax, kind="bar", resample="day",
        unit_system="english", alpha=0.25, width=0.8,
    )
    ax.set_ylabel("Water depth (in)")

Lines, points and bars use the same P3 preparation, including ``cycle`` and
``window_days``. Points default to circles without connecting lines. Bars use
datetime coordinates and overlay columns without automatic grouping or stacking.
Their default width is 80% of the smallest positive date spacing, or 0.8 day for
a singleton. ``width``, ``align`` and ``bottom`` override bar geometry; width is
in days and bottom is a finite scalar. Bars follow Matplotlib semantics: the
prepared value is the height and bottom shifts its top.

Only renderer-appropriate Matplotlib style options are accepted. For example,
``marker`` applies to lines/points, and ``width``/``align``/``bottom`` apply to
bars. Invalid source requests, preparation combinations, incompatible units,
styles and scale compatibility are validated before adding artists.

``timeseries()`` accepts an existing ``ax`` and returns that same axes. Without
one, it creates one figure and axes. Repeated calls can use different parent
objects. Artists, shared axes, layout, titles, fixed limits, scales and y-labels
are preserved unless their supported options are explicitly overridden. Generic
plots never set a y-label, including on new axes; use ``ax.set_ylabel(...)``.
No show/save operation or global style change occurs.

Default legend labels contain the source label, the DataFrame column identity,
and known prepared/display units, for example ``swe — zone1 (mm)`` or
``swe — zone1 (in)``. Series use the source label alone before the unit suffix.
Unknown and dimensionless units are omitted; percentages retain ``(%)``.
``label="Custom label"`` is used verbatim for every curve in the call, while
``label=""`` omits those curves from the legend. Repeated calls deduplicate full
labels, so different-unit labels remain distinct. ``legend=False`` leaves legend
management to the caller.

Current-call sources must have compatible display units and chronological
coordinate timezones; independently sampled grids are preserved. Unknown units
can be drawn together but cannot be combined with known units in one call.
The plotter stores no axes history and does not inspect existing artists for
units or coordinates. Across calls, the caller is responsible for compatible
units and chronological/seasonal coordinates. Use separate calls for differing
kinds, labels, columns, preparation or styles; there is no per-source styles
mapping, raw-pandas plotting route or generic panels/layout interface.

Chronological trailing windows
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

To draw a trailing daily mean over actual dates, omit ``cycle``::

    fig, ax = plt.subplots()
    run.plot.timeseries(
        "forcings.map", ax=ax, window_days=15,
        time_slice=slice("2000-10-01", "2001-09-30"),
    )
    ax.set_ylabel("Mean daily precipitation (mm)")

``resample="day"`` can be supplied explicitly with the same result. Native
subdaily sources first use their normal daily aggregation, including weighted
endpoint means for instantaneous flow and daily totals for precipitation.
The window then averages valid daily summaries; precipitation is a mean of daily
totals, not an accumulated N-day amount. All rendering kinds use this preparation.

Daily preparation and chronological rolling happen before ``time_slice`` or
``water_year`` selects displayed dates. The first displayed day can therefore
use earlier data outside the requested period, including any required midnight
endpoint samples. At the actual source beginning, use the available days rather
than require N preceding days. Missing/all-ineligible windows stay NaN; other
windows average their available valid days. ``min_coverage`` determines daily
eligibility, not a second window-level threshold. A missing anchor day can have
a trailing mean from earlier valid days. Counts and coverage retain these gaps;
no missing value is replaced by zero.

``cycle=None, window_days=15`` activates a chronological trailing window,
averaging daily summaries over the current day and the preceding 14 calendar
days. ``resample`` can be omitted or set to ``"day"``.
In contrast, ``cycle="day", window_days=15`` selects its reference period
first and pools backward seasonal positions across years on the nonleap
artificial calendar.  Plot preparation uses the same calendar-window bounds with compiled pandas
reductions, avoiding a separate DataFrame mean/count calculation for every day.

Log scales
~~~~~~~~~~

``yscale=None`` preserves the supplied axes scale. Use ``yscale="log"`` or
``"linear"`` to change it explicitly. Log eligibility is checked after unit
conversion. ``nonpositive="mask"`` replaces zero/negative displayed values
with missing values and warns with the masked count; ``nonpositive="raise"``
rejects them before drawing. Source data remain unchanged. The same checks apply
when drawing into an already-logarithmic axes.

Logarithmic scales are supported for lines and points only. Bar plots reject
``yscale="log"`` and supplied axes already using a logarithmic y-scale, before
adding artists. Use a linear axis for bars; ``yscale="linear"`` explicitly
changes a supplied axis back to linear.

Custom layouts and supplied axes
--------------------------------

Use Matplotlib to arrange panels, then pass each destination to an ordinary
``timeseries(..., ax=...)`` call. For example, ``subplots()`` creates two panels
with shared chronological coordinates::

    fig, panels = plt.subplots(2, 1, sharex=True, height_ratios=[2, 1])
    run.plot.timeseries("sacsnow_states.swe", ax=panels[0], resample="day")
    run.plot.timeseries("forcings.map", ax=panels[1], kind="bar", resample="day")
    panels[0].set_ylabel("SWE (mm)")
    panels[1].set_ylabel("Daily precipitation (mm)")

``subplot_mosaic()`` gives the caller named destinations::

    fig, axes = plt.subplot_mosaic(
        [["snow"], ["rain"]], sharex=True, height_ratios=[2, 1],
    )
    run.plot.timeseries("sacsnow_states.swe", ax=axes["snow"], cycle="day")
    run.plot.timeseries("forcings.map", ax=axes["rain"], cycle="day", kind="bar")
    axes["snow"].set_ylabel("SWE (mm)")
    axes["rain"].set_ylabel("Mean daily precipitation (mm)")

The returned value from each call is the exact supplied Axes. Matplotlib owns
the layout and sharing; plotting does not clear panels, join/unjoin their axes,
or create hidden siblings. Coordinate and unit compatibility across calls
remains the caller's responsibility. There is no ``panels()`` method or public
layout configuration schema.

Known canned layout contract
~~~~~~~~~~~~~~~~~~~~~~~~~~~~

Private layout helpers are available for later recipes. This step does not add
public canned plotting methods or their numerical preparation APIs. The reserved
keys for monthly and annual performance recipes are:

.. list-table:: Stable performance-panel keys
   :header-rows: 1

   * - Planned recipe
     - Required keys
     - Panel contents
   * - ``monthly_performance``
     - ``flow``, ``bias``
     - Monthly seasonal flow comparison and percent bias
   * - ``annual_performance``
     - ``flow``, ``bias``
     - Water-year flow comparison and percent bias

When those recipes are implemented, omitted ``axes`` will create two vertical
panels, with shared x, independent y, and 2:1 heights for flow and bias. A supplied
mapping must contain distinct Matplotlib Axes under both required keys. The
helpers return a new dictionary containing the required keys and the original
Axes objects; extra mapping keys belong to unrelated caller panels and remain
untouched. Existing layouts, sharing, artists, labels, limits and scales are
preserved, including when supplied panels are not shared.

Single-panel recipes retain ``ax``. Multi-panel recipes require an ``axes``
mapping; a lone ``ax`` cannot stand in for multiple panels. Conflicting ``ax`` and
``axes``, missing required keys, incorrect value types and duplicate destinations
raise before axes creation or drawing. Each later recipe defines its remaining
keys and any zone/reach facets within its own implementation step. Monthly and
annual recipes still require the separate paired-summary work before rendering.

.. autoclass:: nwsrfs_py.plots.PlotAccessor
   :members: available, timeseries
