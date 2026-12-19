Time-series plots and source catalog
====================================

``AdjustQ``, ``NwsrfsRun``, and ``Evaluation`` expose a thin ``.plot`` accessor.
Use ``timeseries()`` to draw registered sources as lines, points or bars.
Use the canned recipes for lookup curves, forcing comparisons, runoff and
storage stacks, AdjustQ hydrographs, and evaluation plots.
Source discovery works without Matplotlib. Install the optional dependency to
draw plots::

    pip install 'nwsrfspy[plot]'

Discover sources without computing model outputs::

    from nwsrfs_py.simulation import NwsrfsRun

    nwsrfsrun = NwsrfsRun.load_example("NRKW1")
    catalog = nwsrfsrun.plot.available()
    print(catalog[["identifier", "units", "temporal", "available", "reason"]])

``available()`` returns a fresh DataFrame with identifiers, descriptions, data and
index kinds, native units, temporal semantics, timestamp convention, default
reducer, label, style, known columns, availability/reason, and relevant planned
recipes. Some recipe names describe intended future consumers.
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
* ``adjustq``: adjusted discharge on the AdjustQ timestep grid.

For a ``NwsrfsRun`` object, direct time-series names include ``sim``,
``daily_flow``, ``inst_flow``, ``upflow``, ``forcing_ptps``, ``sacsnow_tci``,
``lagk_route``, ``local_flow``, ``unadjusted_flow``, ``chanloss_qadj``,
``chanloss_adj``, and ``consuse_qadj``.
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

Some run sources describe lookup tables rather than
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
* ``local_flow`` sums instantaneous UH discharge across the modeled local zones,
  leaving the total missing when any zone's contribution is missing.
  ``unadjusted_flow`` is the existing modeled local and routed total before
  CHANLOSS and CONS_USE.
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
columns. Series ignore ``columns``. Sources with a preferred color use that
color. Otherwise Matplotlib assigns a color to each series from the destination
axes' color cycle, in drawing order. An explicit ``color=`` applies to every
series in the call. Use separate calls to customize individual curves.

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

Use these keys when supplying axes for the evaluation performance recipes:

.. list-table:: Stable performance-panel keys
   :header-rows: 1

   * - Recipe
     - Required keys
     - Panel contents
   * - ``monthly_performance``
     - ``flow``, ``bias``
     - Monthly seasonal flow comparison and percent bias
   * - ``annual_performance``
     - ``flow``, ``bias``
     - Water-year flow comparison and percent bias
   * - ``rolling_performance``
     - ``flow`` and each selected metric name
     - Paired flow means and one score panel per metric
   * - ``cumulative``
     - ``volume``, ``error``
     - Cumulative observed and simulated volumes and signed volume error

Omitting ``axes`` creates vertical panels with shared x and independent y.
The top panel is twice as tall as each lower panel. A supplied
mapping must contain distinct Matplotlib Axes under all required keys. The
helpers return a new dictionary containing the required keys and the original
Axes objects; extra mapping keys belong to unrelated caller panels and remain
untouched. Existing layouts, sharing, artists, labels, limits and scales are
preserved, including when supplied panels are not shared.

Single-panel recipes retain ``ax``. Multi-panel recipes require an ``axes``
mapping; a lone ``ax`` cannot stand in for multiple panels. Conflicting ``ax`` and
``axes``, missing required keys, incorrect value types and duplicate destinations
raise before axes creation or drawing.

Lookup recipes
--------------

These methods on ``NwsrfsRun.plot`` consume registered lookup sources without
changing model calculations. Unknown/inactive sources and invalid density inputs
raise before drawing. Lookup curves do not use time-series resampling or cycles.

.. list-table:: Sources and coordinates
   :header-rows: 1

   * - Method
     - Registered sources
     - Coordinates and conversions
   * - ``unit_hydrograph``
     - ``uh``
     - Elapsed hours on x; cfs/in or metric cms/mm on y
   * - ``adc``
     - ``adc_table``
     - AESC fraction on x, normalized SWE (SWE/AI) on y; dimensionless
   * - ``lagk``
     - ``lagk_table`` and ``upflow`` (limits and optional density)
     - Lag/K hours on x, cfs or metric cms discharge on y;
       optional inverse-discharge density on x

For UH and LAG-K, ``unit_system=None`` preserves verified native units;
``"english"`` uses native English units and ``"metric"`` converts discharge/depth
ordinates.
UH elapsed time and LAG-K lag/K values stay in native hours.
ADC coordinates are dimensionless and have no
unit-conversion option. No unknown units
are inferred from values or column names.

Unit hydrographs and depletion curves
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

Pass ``zone`` as a name or sequence; omission overlays all existing table columns.
For a shared UH, select its actual shared column name from ``run.uh.columns``,
not an individual SAC zone. UH padded NaNs after the last valid ordinate are
omitted per zone; internal missing values remain gaps, never zero tails::

    run = NwsrfsRun.load_example("NRKW1")
    ax = run.plot.unit_hydrograph(unit_system="metric")

    fig, ax = plt.subplots()
    run.plot.adc(zone=run.zone_names[0], ax=ax)

``adc()`` always plots dimensionless AESC on x and normalized SWE (SWE/AI) on y.
It selects snow-zone names from the final level of its existing MultiIndex
columns and does not recompute or transpose the curve.

Newly created ADC facets share the x-axis and use figure-level x and y labels.
Their y-scales remain independent. Supplied axes retain caller-defined labels
and sharing.

Both methods accept ``ax`` and return that Axes for overlays. ``facets=True``
creates one panel per selected zone. Newly created UH facets share their x-axis
and add the default elapsed-time label only to the bottom panel. A single
figure-level y-axis label describes all newly created UH facets, while their
y-scales remain independent;
a supplied ``axes`` mapping preserves its existing sharing and also enables
facets, using selected zone names as stable keys::

    zones = list(run.uh.columns)
    fig, panels = plt.subplots(len(zones), 1, squeeze=False)
    axes = {zone: panels[i, 0] for i, zone in enumerate(zones)}
    returned = run.plot.unit_hydrograph(zone=zones, axes=axes)
    assert returned[zones[0]] is axes[zones[0]]

LAG-K and optional density
~~~~~~~~~~~~~~~~~~~~~~~~~~

``reach`` accepts a name or sequence, defaulting to all routing reaches. A single
reach uses axes keys ``lag``, ``k`` and, when requested, ``density``. Multiple
reaches use tuple keys ``(reach, panel)``. Default geometry is one row per reach,
with x shared within each panel column and discharge y shared within each row.
Lag and K keep separate horizontal scales. Newly created layouts use one
figure-level discharge label, with x-axis labels only on the bottom row. Supplied
axes retain their geometry, sharing and caller-defined labels; a lone ``ax`` is
rejected::

    reach = run.upflow_names[0]
    axes = run.plot.lagk(reach=reach)  # Flow limits without density estimation.

    fig, panels = plt.subplots(1, 3, sharey=True)
    axes = dict(zip(("lag", "k", "density"), panels))
    returned = run.plot.lagk(
        reach=reach, density=True, axes=axes, unit_system="metric",
        time_slice=slice("2000-01-01", "2000-12-31"),
    )
    assert returned["density"] is axes["density"]

``flow_quantiles=(0, 1)`` sets each reach's discharge range using its own valid
upstream-flow samples from the selected period. The default uses that reach's
minimum and maximum. For example::

    axes = run.plot.lagk(
        reach=run.upflow_names[:2], flow_quantiles=(0.1, 0.9),
        time_slice=slice("2000-01-01", "2000-12-31"),
    )

This uses the 10th and 90th **non-exceedance** percentiles of each reach's
retained samples, calculated with linear interpolation. Samples are equally weighted; missing values
are omitted and infinities are rejected. Limits are calculated in display units
and applied to every panel for that reach, including supplied axes, overriding
existing y limits. Supplied axes with different reach limits must not share y.
Other supplied settings are preserved. Probabilities must be increasing within
[0, 1]; no valid observations or coincident resulting bounds raise before drawing.
The limits do not change lookup values, KDE fitting samples or KDE normalization.

Density is opt-in: ``density=False`` does not fit an estimator. Upstream
observations are still read to calculate reach-specific discharge limits. ``density=True`` fits ``scipy.stats.gaussian_kde`` with default
Scott bandwidth on equally weighted valid samples for each selected reach and
period. Missing values are omitted; infinities, fewer than two valid samples,
nonfinite/nonpositive sample variance, or estimator failures raise a reach-specific
error before any selected reach is drawn. No alternate estimator or silent
fallback is used. Irregular samples are not duration-weighted or interpolated.
``time_slice`` and ``water_year`` select upstream samples for both limits and
optional density, including when ``density=False``. Lookup coordinates remain
unchanged; the shared limits control their visible range.

Density uses a fixed internal **256-point grid** from the selected minimum to
maximum flow, inclusive. Gaussian tails extend beyond that displayed range,
possibly below zero near low flows. Their absence from the displayed curve does
not mean the density is zero there. No boundary correction or cropped-curve
renormalization is performed. Fitting in converted discharge units ensures the
x-axis density has reciprocal units, such as ``1/(cms)``: when the flow grid is
multiplied by a conversion factor, density ordinates are divided by that factor.
Kernel, bandwidth, weights and grid configuration are not public options.

All three recipes assign distinct default colors by zone or reach using the
full lookup inventory order, so subsets, reordered selections and facets keep
the same identities. LAG-K uses the same reach color for lag, K and density.
Colors start with the active Matplotlib cycle and extend with unique hues for
larger inventories. An explicit ``color=`` (or ``c=``) overrides every curve in
the call; use separate calls to customize individual identities.

All three recipes accept call-wide line styles, preserve existing artists,
sharing, titles and limits, and supply known axis labels only when blank. They
return actual Axes objects without showing/saving or changing global styles.
Supplied maps must contain distinct required Axes; extra unrelated keys remain
untouched. Use separate calls on supplied axes for individual curve styles.

Forcing adjustment
------------------

``NwsrfsRun.plot.forcing_adjustment()`` compares period-of-record monthly basin
climatologies. It uses ``forcings_climo`` and ``fa_factors`` from the run. MAP,
PET, and PTPS multiply the baseline by their reported monthly factors. MAT adds
the reported temperature difference in degrees Celsius before converting both
absolute temperature curves to the requested units. The curves show the
monthly diagnostics. The model interpolates adjustments between months and
bounds the applied rain/snow fraction when calculating timestep forcings.
The PET baseline is the model's PET climatology before the PET adjustment,
computed using adjusted air temperature. It comes from the diagnostic table.

For each enabled adjustment, a shaded band shows the monthly lower and upper
FA limits behind the two curves. Bounds use the same display units as the
curves, including the absolute temperature conversion for MAT. The model's
``-999`` sentinel uses climatology-based bounds of ±10% for MAP, MAT and PET,
and ±25% for PTPS. Months with missing or reversed bounds leave gaps. Panels
with the adjustment disabled have no band.

The default stacks ``map``, ``mat``, ``pet`` and, when SNOW-17 is active,
``ptps`` on an October–September axis. Select panel keys with ``sources``.
An explicit request for ``ptps`` requires SNOW-17. When a forcing adjustment is
disabled, its diagnostic curves coincide. English display changes monthly
depth from mm/month to in/month and MAT from degC to degF. PTPS remains a
fraction. The method returns a mapping keyed by forcing field. Supply
``axes`` with those keys to use a custom layout, or ``ax`` for one field::

    import matplotlib.dates as mdates

    fig, axes = plt.subplot_mosaic([["map", "mat"]], sharex=True)
    run.plot.forcing_adjustment(("map", "mat"), axes=axes, unit_system="english")
    for target in axes.values():
        target.xaxis.set_major_formatter(mdates.DateFormatter("%b"))

Supplied axes keep their formatters.

Comparing flow components
-------------------------

Use ``NwsrfsRun.plot.timeseries()`` to compare the local total, individual routed
reaches, and final simulated discharge. The local total preserves the run's
UH timing shift. The routed source draws one line per upstream reach.

.. code-block:: python

    run = NwsrfsRun.load_example("NRKW1")
    ax = run.plot.timeseries(
        ("local_flow", "lagk_route", "sim"), water_year=2011, unit_system="metric",
    )
    ax.set_ylabel("Discharge (cms)")

When CHANLOSS or CONS_USE is active, compare ``unadjusted_flow`` with
``sim`` to see the combined effect of the adjustments. Use separate calls
to give each series its own legend label::

    run = NwsrfsRun.load_example("SFLN2")
    options = dict(water_year=2011, unit_system="metric")
    ax = run.plot.timeseries("unadjusted_flow", label="Before adjustments", **options)
    run.plot.timeseries("sim", ax=ax, label="Final simulation", **options)
    ax.set_ylabel("Discharge (cms)")

``chanloss_adj`` gives the realized input-minus-output discharge after limits.
Positive values indicate removals. The ``adj_table`` lookup holds configured
monthly multipliers or amounts. CONS_USE discharge sources such as
``consuse_states.qdiv`` and ``consuse_states.qrf_out`` retain their day-start
timestamps. Use ``resample="day"`` to compare them with daily summaries of
instantaneous discharge using weighted endpoints.

Runoff contribution and storage occupancy
-----------------------------------------

Both recipes select all local SAC zones by default and keep one stack per zone.
Pass a single ``zone`` and optionally ``ax`` to draw one panel and return its
Axes. Multiple zones use separate vertical panels sharing x by default and
return a mapping keyed by zone name. A supplied ``axes`` mapping may also hold
one zone and returns a mapping. It uses the actual zone names as keys and
preserves the supplied layout and sharing. A new figure places one shared legend
outside the panels.

``runoff_contribution()`` uses component depths before riparian vegetation
adjustment. From bottom to top, the stack shows surface runoff (``ssur``),
interflow (``sif``), direct runoff (``sdro``), impervious runoff (``roimp``),
supplemental baseflow (``bfs``), and primary baseflow (``bfp``). Their colors
are orange-red, medium blue, yellow, green, deep sky blue, and dark orange,
respectively.
All six components must be present at a native timestamp for it to count toward
coverage.
Use ``cycle="day"`` to sum component depths for days with complete joint
coverage, then average matching calendar days across years.
The default ``normalize=True``
divides each prepared component by the sum of the prepared components and shows
percent. Ineligible periods and zero totals leave gaps. With
``normalize=False``, known zero totals remain zero, and depths are displayed
in mm or in inches with ``unit_system="english"``.

.. code-block:: python

    run = NwsrfsRun.load_example("NRKW1")
    zone = run.zone_names[0]
    ax = run.plot.runoff_contribution(zone=zone, cycle="day")

    fig, ax = plt.subplots()
    run.plot.runoff_contribution(
        zone=zone, normalize=False, water_year=2011,
        unit_system="english", ax=ax,
    )

``storage_percent_full()`` plots the filled and empty shares of one storage
state. It uses ``uztwc`` by default. The filled layer is light sea green, and
the empty layer is coral. Each state is divided by its matching capacity
from the same run and zone.

.. list-table::
   :header-rows: 1

   * - Storage state
     - Capacity parameter
   * - ``uztwc``
     - ``uztwm``
   * - ``uzfwc``
     - ``uzfwm``
   * - ``lztwc``
     - ``lztwm``
   * - ``lzfsc``
     - ``lzfsm``
   * - ``lzfpc``
     - ``lzfpm``

Capacities must be finite and positive. Filled and empty storage are displayed
as percentages. The daily cycle uses daily means with complete coverage, and
missing values leave gaps. The fraction tolerance is ``1e-6`` in
fraction units, about eight times the single-precision epsilon used to
account for SAC state and capacity rounding. Unrounded fractions are kept
in preparation. The displayed layers snap values within the tolerance of
zero or one to that endpoint. Fractions farther outside the valid range
raise an error identifying the state, zone, and plotted coordinate.

.. code-block:: python

    fig, panels = plt.subplots(len(run.zone_names), sharex=True)
    zone_axes = dict(zip(run.zone_names, panels))
    run.plot.storage_percent_full(state="lztwc", cycle="day", axes=zone_axes)

Both plots preserve native timestamps when no transformation is requested.
Both accept ``time_slice`` or ``water_year`` and ``cycle="day"``.

AdjustQ hydrograph
------------------

``AdjustQ.plot.hydrograph()`` overlays the available ``obs_daily``,
``obs_inst``, and ``sim`` inputs with ``adjustq`` on one Axes. Daily
observations use dashed steps spanning midnight to the following midnight,
including the last plotted day. Missing daily values leave gaps.
Instantaneous observations use points at their original sample times,
and the input simulation uses a dash-dot line. Adjusted discharge stays on
the output timestep grid. When simulation was supplied, the adjusted curve is labeled
simulation-assisted. It is a preprocessing diagnostic and must not be used
as an independent observed target for evaluating that simulation.

Use ``sources`` to choose a subset. Explicitly requested inputs must be
present in the selected period. The method returns the supplied ``ax``
or creates one. It accepts date slices or ending water years, cfs/cms
display, and call-wide Matplotlib line overrides. Existing labels and
artists are retained. For example::

    from nwsrfs_py.adjustq import AdjustQ

    adjusted = AdjustQ.load_example()
    fig, ax = plt.subplots()
    adjusted.plot.hydrograph(time_slice=slice("2010-04-01", "2010-04-14"), ax=ax)

.. _evaluation-scatter:

Evaluation scatter
------------------

``Evaluation.plot.scatter()`` reads the aligned ``Evaluation.data`` snapshot.
It drops a record from both series when either value is missing. The default
``mode="paired"`` plots each observation against its matched simulation.
``mode="ordered"`` sorts observed and simulated values independently across
the same complete sample and pairs them by rank for a distributional comparison.
The axes label these as ordered values.

Both views use a 1:1 reference line and matching x/y limits on linear axes.
``mode="both"`` defaults to two side-by-side panels with shared x and y
and returns a mapping under ``paired`` and ``ordered``. Supply an ``axes``
mapping with these keys for a custom layout. Either single-panel mode accepts
and returns one ``ax``. Supplied axes retain their layout, sharing, and
existing artists. Fixed limits, when present, define the common interval
and must agree across fixed axes.

Select records with ``time_slice`` or ``water_year``. Evaluators created from
a run carry cfs metadata and can display cms with ``unit_system="metric"``.
Directly constructed evaluators retain their values without unit labels.
Marker overrides apply to both panels. To annotate existing metrics, pass
``metrics`` and optional ``metric_options`` for the paired panel. The
annotations use the retained paired values in display units.

.. code-block:: python

    evaluation = run.evaluation(observations="daily_flow")
    evaluation.plot.scatter(water_year=2011, unit_system="metric", metrics=("r2", "nse"))

    fig, axes = plt.subplot_mosaic([["paired", "ordered"]], sharex=True, sharey=True)
    evaluation.plot.scatter("both", water_year=2011, axes=axes, unit_system="metric")

.. _evaluation-performance-plots:

Monthly and annual performance
------------------------------

``Evaluation.plot.monthly_performance()`` draws the paired climatological
means and percent bias from ``Evaluation.monthly_climatology()`` on an
October–September axis. Each eligible actual month has equal weight in the
climatology. ``annual_performance()`` uses ``Evaluation.paired_summary("water_year")``
and labels water years by their ending year. Both pass ``min_coverage`` and
``timestep`` to the numerical methods. Missing flow means break the lines,
and missing bias values leave blank bar positions. Positive bias indicates
simulation overprediction.

``unit_system="metric"`` converts known cfs flow means to cms. The bias
bars use the reported percent values in either unit system. Directly
constructed evaluations can display their native values with unknown units.
Line-style overrides apply to both flow lines.

.. code-block:: python

    evaluation = run.evaluation(observations="daily_flow")
    axes = evaluation.plot.monthly_performance(unit_system="metric")

    fig, axes = plt.subplot_mosaic([["flow"], ["bias"]], sharex=True)
    evaluation.plot.annual_performance(min_coverage=0.9, axes=axes)

Rolling performance
-------------------

``Evaluation.plot.rolling_performance()`` defaults to ``rolling_mode="seasonal"``.
Each window includes its labeled day and the preceding ``window_days - 1``
calendar days, pooled across all years. For example, a 15-day window ending
October 1 uses September 17 through October 1 across the record. The
October–September axis displays seasonal window ends using the nonleap
October 2098–September 2099 plotting calendar. February 29 is excluded.

With ``rolling_mode="chronological"``, the x-axis shows actual window end dates
from the first through the last date in the evaluation record, including leap
days. Initial windows may span fewer days than the requested width. The evaluator
computes scores for each day, which can take longer on multi-year records.
Use ``time_slice`` or an ending ``water_year`` to limit the displayed window
end dates in chronological mode. These options are mutually exclusive.
The plot selects dates after evaluating the full record, so the first
displayed window can include earlier records.

The ``flow`` panel draws the evaluator's paired means. Each selected metric
has its own panel keyed by the metric name, in the requested order. The
defaults are ``pbias``, ``nse``, ``r2``, and ``kge``. Metrics are
computed from the original valid pairs within each window. Missing means
and undefined scores leave gaps. ``metric_options`` is forwarded to
``Evaluation.evaluate()``. Display-unit conversion applies only to flow
means with verified units. Metrics retain their original values and units.
Line-style overrides apply to both flow lines.

.. code-block:: python

    axes = evaluation.plot.rolling_performance(window_days=15)

    fig, axes = plt.subplot_mosaic([["flow"], ["r2"], ["kge"]], sharex=True)
    evaluation.plot.rolling_performance(
        window_days=30,
        metrics=("r2", "kge"),
        metric_options={"kge": {"method": "2012"}},
        unit_system="metric",
        axes=axes,
    )
    # Optional: label the supplied date axis with month names.
    import matplotlib.dates as mdates
    axes["kge"].xaxis.set_major_locator(mdates.MonthLocator())
    axes["kge"].xaxis.set_major_formatter(mdates.DateFormatter("%b"))

    # Use actual dates for trailing windows through the record.
    axes = evaluation.plot.rolling_performance(
        window_days=360, rolling_mode="chronological", metrics="nse",
        time_slice=slice("1981-10-01", "2024-09-30"))
    )

Cumulative volume and error
---------------------------

``Evaluation.plot.cumulative()`` draws the cumulative observed and simulated
volumes in the ``volume`` panel and simulation-minus-observation cumulative
error in the ``error`` panel. It passes ``time_slice``, ``volume_unit``, and
any rate semantics, units, or timestep supplied by the caller to
``Evaluation.cumulative_volume()``. Both panels use the returned day-start
timestamps and volume units. Each plotted cumulative value includes the
labeled day. Missing days remain line gaps and totals resume on the next
complete paired day. A date slice starts a new accumulation.

.. code-block:: python

    fig, axes = plt.subplot_mosaic([["volume"], ["error"]], sharex=True)
    evaluation.plot.cumulative(
        time_slice=slice("2010-10-01", "2011-09-30"),
        volume_unit="acre-ft",
        axes=axes,
    )

The signed bias and error panels have a zero reference line. Supplied panels
for these quantities must use a scale that can represent zero.

.. autoclass:: nwsrfs_py.plots.PlotAccessor
   :members: available, timeseries, scatter, monthly_performance, annual_performance, rolling_performance, cumulative, unit_hydrograph, adc, lagk, forcing_adjustment, runoff_contribution, storage_percent_full, hydrograph
