Plot streamflow and model diagnostics
=====================================

Use ``.plot`` on a simulation run, an AdjustQ instance, or an evaluation.
The examples below use Matplotlib 3.7 or newer. If you need Matplotlib,
run ``pip install matplotlib``. See the :ref:`plotting-api-reference` for
all method options.

.. contents:: On this page
   :local:
   :depth: 1

Plot simulated discharge
------------------------

Start with the NRKW1 run. This example converts six-hour discharge to
daily means and displays them in cubic meters per second (cms).

.. code-block:: python

   import matplotlib.pyplot as plt
   from nwsrfspy.simulation import NwsrfsRun

   run = NwsrfsRun.load_example("NRKW1")
   ax = run.plot.timeseries(
       "sim", water_year=2011, resample="day", unit_system="metric",
   )
   ax.set_ylabel("Daily mean discharge (cms)")
   plt.show()

The remaining examples reuse ``run`` and ``plt``. Run them in order.
In a script, call ``plt.show()`` to display a figure or
``ax.figure.savefig("discharge.png")`` to save it.

.. _plot-source-catalog:

Find a data source
------------------

Call ``available()`` on the object you want to plot. The catalog includes
units, timestamps, columns, and the plotting methods that accept each
source. Check ``reason`` if a source is unavailable. You can inspect the
catalog without installing Matplotlib.

.. code-block:: python

   catalog = run.plot.available()
   print(catalog[["identifier", "units", "available", "reason"]])

Pass a source name or a list of names to ``timeseries()``. For a dictionary
of DataFrames, use a dotted name such as ``"sacsnow_states.swe"`` to select
``run.sacsnow_states["swe"]``. Pass the full identifier as a string.
Raw pandas objects and Python expressions are invalid.

.. list-table:: Common time-series sources
   :header-rows: 1
   :widths: 32 68

   * - Data
     - Source names
   * - Run discharge
     - ``sim``, ``daily_flow``, ``inst_flow``, ``upflow``, ``lagk_route``,
       ``local_flow``, ``unadjusted_flow``
   * - Channel and consumptive-use adjustments
     - ``chanloss_qadj``, ``chanloss_adj``, ``consuse_qadj``,
       ``consuse_states.qdiv``, ``consuse_states.qrf_out``
   * - Raw forcings
     - ``forcings_raw.map``, ``forcings_raw.mat``, ``forcings_raw.ptps``
   * - Model forcings
     - ``forcings.map``, ``forcings.mat``, ``forcings.ptps``, ``forcings.pet``,
       ``forcings.etd``. Use ``forcing_ptps`` for the calculated snow fraction
       when ``RSnwElev`` is active.
   * - Runoff, snow, and routing
     - ``sacsnow_tci``, ``sacsnow_sf``, ``sacsnow_sf.mean``,
       ``sacsnow_states.swe``, ``lagk_states.routed``
   * - AdjustQ inputs and output
     - ``obs_daily``, ``obs_inst``, ``sim``, ``adjustq``
   * - Evaluation pairs
     - ``observed``, ``simulated``, or ``data`` for both columns

The evaluation names work even if your DataFrame uses other column names.
To plot lookup tables such as ``uh``, ``adc_table``, and ``lagk_table``,
see :ref:`plot-model-curves`.

Choose dates, aggregation, and units
------------------------------------

Time-based run plots skip the first October–September water year by
default, even if it is partial. Set ``run.spinup_years = 0`` to include
all dates. This cutoff applies before filtering, aggregation, and rolling
windows. Evaluation plots use the period retained when you created the
evaluation. Standalone AdjustQ plots and model lookup tables have no
spin-up cutoff.

Use ``water_year=2011`` for October 1, 2010 through September 30, 2011,
or ``time_slice=slice("2011-04-01", "2011-06-30")`` for a date range.
Choose one. A date-only end includes the entire final day. A timestamp
end includes that instant. Use the source time zone.

.. list-table:: Choose the time axis for ``timeseries()``
   :header-rows: 1
   :widths: 44 56

   * - Option
     - Result
   * - No time aggregation
     - Original values at their own timestamps.
   * - ``resample="day"``, ``"month"``, or ``"water_year"``
     - A summary for each day, month, or water year in the record.
   * - ``cycle="day"`` or ``cycle="month"``
     - An October–September curve averaging matching days or months
       across the selected years.
   * - ``cycle="timestep"``
     - A seasonal curve that preserves the time of day at each step.
   * - ``window_days=15``
     - A trailing mean of daily summaries on actual dates.
   * - ``cycle="day", window_days=15``
     - A seasonal mean pooling 15 calendar days across years.

Daily and monthly cycles already perform the corresponding resampling.
If you specify both ``cycle`` and ``resample``, they must match. Omit
``resample`` for timestep cycles. Seasonal plots use October 2098 through
September 2099 for axis positions. Daily and timestep cycles skip
February 29. Monthly means include leap days.

How daily values are calculated
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

* **Discharge.** Instantaneous flows use the
  :ref:`daily weighting rules <evaluation-observation-sources>`.
  A day with a missing endpoint or interior sample has no weighted
  mean. Daily flows, including CONS_USE rates, use day-start labels.
* **Depths.** Precipitation, evaporation, and runoff depths add over
  each day. Forcings and SAC-Snow outputs use interval-end timestamps.
  An interval ending at midnight belongs to the preceding day.
* **States and averages.** Temperature, stored water, snow fractions,
  and daily flow rates use arithmetic means when aggregated.

Aggregation requires a regular grid with 24-hour days. Coverage is
calculated separately for each column. The default ``min_coverage=1.0``
requires complete periods. Lower the threshold to allow partial sums
or arithmetic means. Weighted discharge means still need complete days.
Missing values remain NaN, including periods with no valid samples.

Monthly and water-year summaries use daily values. Coverage counts all
days in the calendar period, so selecting part of a month can leave a
gap at the edge of a plot. Each eligible day or month has equal weight
in a seasonal average.

Display units
~~~~~~~~~~~~~

Omit ``unit_system`` to keep native units, or choose ``"metric"`` or
``"english"``. Discharge converts between cfs and cms, depths between
millimeters and inches, and elevation between meters and feet.
Temperature differences use the scale factor alone. Hours, fractions,
and percentages stay unchanged.

An evaluation created from a run records discharge in cfs. An evaluation
created directly from a DataFrame has no recorded units or sampling
convention. Plot its native values and supply ``aggregation="mean"`` or
``"sum"`` when you need to aggregate them. Unit conversion requires
known units.

Plot a trailing mean
--------------------

To show mean daily precipitation over the current day and the previous
14 days, omit ``cycle``. The plot averages the daily totals.

.. code-block:: python

   ax = run.plot.timeseries(
       "forcings.map", window_days=15,
       time_slice=slice("2000-10-01", "2001-09-30"),
   )
   ax.set_ylabel("Mean daily precipitation (mm)")

A chronological window can include data from before the displayed period.
At the start of the record, it uses the days available. ``min_coverage``
applies to each daily summary. A missing day can still have a trailing
mean if the window includes other valid days.

For a seasonal comparison, add ``cycle="day"``. The plot first selects
the reference period and then pools matching calendar windows across
years. Both modes accept integer widths from 1 through 365 days.

Overlay series and arrange panels
---------------------------------

Pass several names in one call when the series share display units,
time zones, and plotting options. Use ``columns`` to select DataFrame
columns, including tuples for a MultiIndex. By default all numeric
columns appear. Series ignore ``columns``.

To combine different styles, call ``timeseries()`` twice with the same
``ax``. This example overlays snow water equivalent (SWE) and daily
precipitation for one zone.

.. code-block:: python

   fig, ax = plt.subplots()
   options = dict(ax=ax, columns=[run.zone_names[0]], water_year=2011, resample="day")
   run.plot.timeseries("sacsnow_states.swe", color="tab:blue", **options)
   run.plot.timeseries("forcings.map", kind="bar", alpha=0.35, **options)
   ax.set_ylabel("Water depth (mm)")

``timeseries()`` returns the supplied Matplotlib axes or creates one.
It leaves the y-axis label to you. When adding curves in separate calls,
check that the units and time axes agree.

* **Styles.** Choose ``kind="line"``, ``"point"``, or ``"bar"``. Style
  options apply to every series in the call. Bars overlap by default.
  Their width is measured in days.
* **Legends.** Default labels include the source, column name when
  applicable, and known units. Repeated labels appear once. Use
  ``label=""`` to omit a series or ``legend=False`` to manage the legend
  yourself.
* **Log scales.** Lines and points accept ``yscale="log"``. By default
  nonpositive values are masked after unit conversion and a warning
  reports the count. Use ``nonpositive="raise"`` to reject them. Bars
  require a linear axis.

To give each series its own panel, create the layout in Matplotlib.

.. code-block:: python

   fig, axes = plt.subplot_mosaic(
       [["snow"], ["rain"]], sharex=True, height_ratios=[2, 1],
   )
   run.plot.timeseries("sacsnow_states.swe", ax=axes["snow"], cycle="day")
   run.plot.timeseries("forcings.map", ax=axes["rain"], cycle="day", kind="bar")
   axes["snow"].set_ylabel("Mean SWE (mm)")
   axes["rain"].set_ylabel("Mean daily precipitation (mm)")

For a single panel, pass ``ax``. For a method that draws several panels,
pass ``axes`` with a distinct Matplotlib axes object for each required
key. This preserves your layout and axis sharing. Examples of the keys
appear below.

Compare flow components
-----------------------

``local_flow`` sums instantaneous unit hydrograph discharge over all
local zones and respects ``shift_sf``. A missing contribution leaves a
gap in the total. ``lagk_route`` gives one line per upstream reach.
Compare both with outlet flow (``sim``).

.. code-block:: python

   ax = run.plot.timeseries(
       ["local_flow", "lagk_route", "sim"], water_year=2011, unit_system="metric",
   )
   ax.set_ylabel("Discharge (cms)")

For individual hydrographs, use ``sacsnow_sf`` for instantaneous flow or
``sacsnow_sf.mean`` for the mean of adjacent endpoints. The latter labels
each interval at its start and repeats the final endpoint.

To isolate the combined effect of CHANLOSS and CONS_USE, compare
``unadjusted_flow`` with ``sim`` for SFLN2.

.. code-block:: python

   sfln2 = NwsrfsRun.load_example("SFLN2")
   options = dict(water_year=2011, unit_system="metric")
   ax = sfln2.plot.timeseries("unadjusted_flow", label="Before adjustments", **options)
   sfln2.plot.timeseries("sim", ax=ax, label="Final simulation", **options)
   ax.set_ylabel("Discharge (cms)")

``chanloss_adj`` reports flow removed after applying limits. Positive
values indicate losses. ``chanloss_qadj`` reports the adjusted flow.
Use ``resample="day"`` to compare instantaneous discharge with daily
CONS_USE diversions and return flows.

.. _plot-model-curves:

.. _inspect-model-curves:

Inspect model curves
--------------------

Unit hydrographs and snow depletion
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

``unit_hydrograph()`` plots discharge per unit depth against elapsed hours.
Use ``unit_system="metric"`` for cms/mm or ``"english"`` for cfs/in.
``adc()`` plots normalized SWE on the vertical axis and the fraction of
the zone covered by snow on the horizontal axis.

.. code-block:: python

   fig, (uh_ax, adc_ax) = plt.subplots(1, 2, layout="constrained")
   run.plot.unit_hydrograph(ax=uh_ax, unit_system="metric")
   run.plot.adc(zone=run.zone_names[0], ax=adc_ax)

Both methods overlay zones by default. Select one or more with ``zone``.
For a shared hydrograph, use the shared name in ``run.uh.columns``.
Set ``facets=True`` for a panel per zone or supply ``axes`` keyed by
zone name. Colors stay consistent when you select a subset of zones.

LAG-K routing
~~~~~~~~~~~~~

``lagk()`` plots lag and K in hours against discharge for each selected
reach. The optional density panel shows how frequently upstream flow
falls in different parts of the displayed range.

.. code-block:: python

   reach = run.upflow_names[0]
   axes = run.plot.lagk(
       reach=reach, density=True, unit_system="metric",
       time_slice=slice("2000-01-01", "2000-12-31"),
   )

Pass a name or sequence to ``reach``. The default includes every reach.
For custom layouts, use the keys ``lag``, ``k``, and, if requested,
``density``. For multiple reaches, use ``(reach, panel)`` keys.

By default, each reach's discharge limits span its valid upstream samples.
Set ``flow_quantiles=(0.1, 0.9)`` to display the 10th through 90th
percentiles. These limits override existing y-axis limits. Share the
y-axis only within a reach or between reaches with identical limits.

``time_slice`` or ``water_year`` selects samples for both the limits and
the density estimate. The lookup curves stay unchanged. With
``density=True``, the plot fits a Gaussian kernel density estimate with
Scott's bandwidth in the displayed units. Each valid sample has equal
weight. The fit requires at least two samples with positive variance.
Changing the visible range leaves the fit and its normalization unchanged.
The Gaussian tails can extend beyond the displayed range.

.. _compare-forcing-adjustments:

Compare forcing adjustments
---------------------------

``forcing_adjustment()`` compares baseline and adjusted monthly basin
climatologies. By default it shows precipitation (``map``), air temperature
(``mat``), potential evapotranspiration (``pet``), and, when SNOW-17 is
active, the fraction of precipitation falling as snow (``ptps``).

.. code-block:: python

   import matplotlib.dates as mdates

   fig, axes = plt.subplot_mosaic([["map", "mat"]], sharex=True)
   run.plot.forcing_adjustment(("map", "mat"), axes=axes, unit_system="english")
   for target in axes.values():
       target.xaxis.set_major_formatter(mdates.DateFormatter("%b"))

Temperature adjustments add a difference in °C. The other adjustments
multiply the baseline by a monthly factor. Baseline PET already reflects
adjusted air temperature. The model interpolates adjustments between
months and bounds the snow fraction at each timestep.

Shading indicates monthly limits for enabled adjustments. A limit of
``-999`` selects climatology-based bounds of ±10% for precipitation,
temperature, and PET, or ±25% for snow fraction. Missing or reversed
bounds leave gaps. With an adjustment disabled, the curves coincide
and the panel has no shading.

.. _inspect-runoff-and-storage-by-zone:

Inspect runoff and storage by zone
----------------------------------

Both plots use one panel per local SAC-SMA zone. Pass ``zone`` to select
zones, ``ax`` for one zone, or ``axes`` keyed by zone name. They retain
the model timestamps unless you request a daily cycle.

Runoff contributions
~~~~~~~~~~~~~~~~~~~~

``runoff_contribution()`` stacks six depths before the riparian vegetation
adjustment. From bottom to top they represent surface runoff (``ssur``),
interflow (``sif``), direct runoff (``sdro``), impervious runoff (``roimp``),
supplemental baseflow (``bfs``), and primary baseflow (``bfp``).

.. code-block:: python

   zone = run.zone_names[0]
   ax = run.plot.runoff_contribution(zone=zone, cycle="day")
   depths = run.plot.runoff_contribution(
       zone=zone, normalize=False, water_year=2011, unit_system="english",
   )

The daily cycle sums each component on days with complete data for all
six components, then averages matching days across years. By default,
each layer shows its percentage of the resulting total. A zero total
leaves a gap. With ``normalize=False``, the plot retains zeros and shows
depths in millimeters or, for English units, inches.

Storage as a percentage of capacity
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

``storage_percent_full()`` compares stored water with capacity in the
same zone. The default state is ``uztwc``. The daily cycle averages
complete daily means. Gaps indicate missing data.

.. list-table::
   :header-rows: 1

   * - Storage
     - State
     - Capacity
   * - Upper zone tension water
     - ``uztwc``
     - ``uztwm``
   * - Upper zone free water
     - ``uzfwc``
     - ``uzfwm``
   * - Lower zone tension water
     - ``lztwc``
     - ``lztwm``
   * - Lower zone supplemental free water
     - ``lzfsc``
     - ``lzfsm``
   * - Lower zone primary free water
     - ``lzfpc``
     - ``lzfpm``

.. code-block:: python

   fig, panels = plt.subplots(len(run.zone_names), sharex=True)
   zone_axes = dict(zip(run.zone_names, panels))
   run.plot.storage_percent_full(state="lztwc", cycle="day", axes=zone_axes)

Capacity must be finite and positive. To allow for rounding, fractions
within ``1e-6`` of zero or one display at that boundary. Larger excursions
outside the valid range raise an error identifying the state and zone.

.. _check-an-adjustq-hydrograph:

Check an AdjustQ hydrograph
---------------------------

``hydrograph()`` overlays the available observations, simulation, and
adjusted discharge. Daily means appear as steps from midnight to
midnight, instantaneous observations as points, and simulated discharge
as a dash-dot line. The adjusted curve follows its output grid.

.. code-block:: python

   from nwsrfspy.adjustq import AdjustQ

   adjusted = AdjustQ.load_example()
   ax = adjusted.plot.hydrograph(time_slice=slice("2010-04-01", "2010-04-14"))

Use ``sources`` to select a subset of ``obs_daily``, ``obs_inst``, ``sim``,
and ``adjustq``. A curve labeled *simulation-assisted* includes simulated
discharge in the adjustment. For an independent evaluation, use
:ref:`adjusted observations without simulation <evaluation-observation-sources>`.

.. _evaluation-scatter:

Compare flows by date or rank
-----------------------------

Use ``scatter()`` to compare observed and simulated discharge. Both panels
use the same complete pairs, a 1:1 reference line, and matching axis limits.

* **Paired** compares values at the same timestamp. Use this view to
  assess agreement on individual days.
* **Ordered** sorts each series independently and compares matching ranks.
  This shows how the flow distributions differ even when the timing of
  individual events differs.

.. code-block:: python

   evaluation = run.evaluation(observations="daily_flow")
   fig, axes = plt.subplot_mosaic([["paired", "ordered"]], sharex=True, sharey=True)
   evaluation.plot.scatter(
       mode="both", water_year=2011, axes=axes, unit_system="metric",
       metrics=("r2", "nse"),
   )

For one panel, use ``mode="paired"`` (the default) or ``mode="ordered"``
and optionally supply ``ax``. Metrics appear on the paired panel and
use the selected pairs in display units. Keep both axes linear and use
matching limits if you set them manually.

.. _evaluation-performance-plots:

Plot performance and volume errors
----------------------------------

The examples below use ``evaluation = run.evaluation(observations="daily_flow")``.
Each method returns a dictionary of Matplotlib axes. For a custom layout,
pass ``axes`` with these keys.

.. list-table::
   :header-rows: 1

   * - Method
     - Panel keys
   * - ``monthly_performance()`` and ``annual_performance()``
     - ``flow`` and ``bias``
   * - ``rolling_performance()``
     - ``flow`` and each requested metric name
   * - ``cumulative()``
     - ``volume`` and ``error``

Monthly and annual performance
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

``monthly_performance()`` plots an October–September climatology. Each
eligible monthly mean carries equal weight. ``annual_performance()`` shows
each water year separately, labeled by its ending year. Both plots use
:ref:`paired-flow-summaries`. A positive bias indicates overprediction.
Periods below ``min_coverage`` leave gaps in the flow and bias panels.

.. code-block:: python

   evaluation = run.evaluation(observations="daily_flow")
   axes = evaluation.plot.monthly_performance(unit_system="metric")

   fig, axes = plt.subplot_mosaic([["flow"], ["bias"]], sharex=True)
   evaluation.plot.annual_performance(min_coverage=0.9, axes=axes)

.. _plot-rolling-performance:

Rolling performance
~~~~~~~~~~~~~~~~~~~

``rolling_performance()`` draws the paired flow means above one panel per
metric. The defaults are ``pbias``, ``nse``, ``r2``, and ``kge``. Each score
uses the original valid pairs in its window. Display conversion affects
only the flow panel.

The default seasonal view pools calendar windows across years and skips
February 29. This example displays a 30-day window and selects the 2012
form of KGE.

.. code-block:: python

   import matplotlib.dates as mdates

   fig, axes = plt.subplot_mosaic([["flow"], ["r2"], ["kge"]], sharex=True)
   evaluation.plot.rolling_performance(
       window_days=30,
       metrics=("r2", "kge"),
       metric_options={"kge": {"method": "2012"}},
       unit_system="metric",
       axes=axes,
   )
   axes["kge"].xaxis.set_major_locator(mdates.MonthLocator())
   axes["kge"].xaxis.set_major_formatter(mdates.DateFormatter("%b"))

Use chronological mode to see how performance changes over actual dates.
``water_year`` or ``time_slice`` limits the displayed window ends. The
calculation uses the full record, so earlier data can contribute to the
first visible window. See :ref:`evaluation-windows` for both conventions.

.. code-block:: python

   axes = evaluation.plot.rolling_performance(
       window_days=30, rolling_mode="chronological", metrics="nse",
       water_year=2011,
   )

Cumulative volume and error
~~~~~~~~~~~~~~~~~~~~~~~~~~~

``cumulative()`` compares observed and simulated volume and shows their
difference (simulation minus observation). Each date includes the full
day's volume. A missing day leaves a gap, and accumulation resumes on
the next complete day. Select a date range to restart the totals at
the beginning of that period.

.. code-block:: python

   fig, axes = plt.subplot_mosaic([["volume"], ["error"]], sharex=True)
   evaluation.plot.cumulative(
       time_slice=slice("2010-10-01", "2011-09-30"),
       volume_unit="acre-ft",
       axes=axes,
   )

The plot defaults to acre-feet. The numerical method
``evaluation.cumulative_volume()`` defaults to cfs-days. Set
``volume_unit`` explicitly when comparing the two. See
:ref:`flow-volumes` for integration rules and input units.
