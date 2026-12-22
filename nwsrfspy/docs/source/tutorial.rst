Run and evaluate a bundled basin
=================================

Simulate discharge at the Sauk River near Sauk, Washington (SAKW1,
USGS 12189500). Compare local runoff with upstream flow, evaluate
daily discharge against gauge observations, and identify when the model
overpredicts or underpredicts flow.

The basin includes two elevation zones and upstream flow from WCHW1.
All inputs come with the package. Install :doc:`NWSRFSpy <index>` and
Matplotlib, then run the examples in order in one Python session.

Run the basin
-------------

.. code-block:: python

   from nwsrfspy.simulation import NwsrfsRun

   run = NwsrfsRun.load_example("SAKW1")
   print(run.sim.head())
   print(run.dt_hours)

``run.sim`` contains outlet discharge in cubic feet per second (cfs)
every six hours for the full record. Evaluation and time-based plots
skip the first water year by default to allow model states to stabilize.
Pass ``spinup_years=0`` to ``load_example()`` to include that year.

Inspect the model curves
------------------------

Plot the unit hydrographs and SNOW-17 areal depletion curves side by side.
The unit hydrograph shows how runoff is distributed over time. The depletion
curve relates normalized snow water equivalent to the fraction of the zone
covered by snow.

.. code-block:: python

   import matplotlib.pyplot as plt

   fig, (uh_ax, adc_ax) = plt.subplots(1, 2, figsize=(9, 3.5), layout="constrained")
   run.plot.unit_hydrograph(ax=uh_ax)
   run.plot.adc(ax=adc_ax)
   uh_ax.set_title("Unit hydrographs")
   adc_ax.set_title("Areal depletion curves")
   plt.show()

.. figure:: _static/sakw1-model-curves.png
   :alt: Side-by-side plots of unit hydrographs and snow-cover depletion curves for both SAKW1 zones.

   Both unit hydrographs peak at six hours. The peak is higher in
   SAKW1-1, and the two zones have different snow depletion curves.

Compare forcing adjustments
---------------------------

The four panels show how monthly adjustments affect precipitation, air
temperature, potential evapotranspiration, and the fraction of precipitation
falling as snow. Shaded bands mark the limits for each enabled adjustment.

.. code-block:: python

   forcing_axes = run.plot.forcing_adjustment(unit_system="metric")
   forcing_axes["map"].figure.set_size_inches(8, 8.5)
   plt.show()

.. figure:: _static/sakw1-forcing-adjustment.png
   :alt: Four monthly panels compare baseline and adjusted SAKW1 forcings, with shaded adjustment limits.

   Adjusted precipitation is lower in every month. The snow fraction
   curves overlap because this run calculates snow fractions from
   temperature and elevation and skips monthly adjustments to them.

Compare local and upstream flow
-------------------------------

How closely does local runoff follow the seasonal pattern of flow from
the upper Sauk River? ``local_flow`` combines the two local zones after
unit hydrograph routing. ``lagk_states.routed`` gives discharge from WCHW1
after LAG-K routing.

With ``cycle="day"``, ``timeseries()`` first computes daily mean discharge,
then averages matching calendar days across the record. The result follows
the October–September water year and excludes February 29.

.. code-block:: python

   import matplotlib.dates as mdates

   fig, ax = plt.subplots(figsize=(9, 4), layout="constrained")
   run.plot.timeseries(
       ["local_flow", "lagk_states.routed"], ax=ax, cycle="day", unit_system="english",
   )
   ax.set_ylabel("Mean daily discharge (cfs)")
   ax.set_xlabel("Water-year month")
   ax.margins(x=0)
   ax.xaxis.set_major_locator(mdates.MonthLocator())
   ax.xaxis.set_major_formatter(mdates.DateFormatter("%b"))
   plt.show()

.. figure:: _static/sakw1-cyclical-flow-components.png
   :alt: Daily seasonal discharge curves for combined local flow and the routed upstream flow from WCHW1, from October through September.

   Both seasonal curves peak in late May. The local zones contribute
   more discharge than the upstream reach at that peak.

Identify runoff sources
-----------------------

The next plot separates runoff into six SAC-SMA components for each
zone. For each component, ``cycle="day"`` totals the depth on days with
complete data for all six components, then averages matching calendar
days across years. The plot expresses each of these averages as a
percentage of their sum.

.. code-block:: python

   runoff_axes = run.plot.runoff_contribution(cycle="day")
   first_zone = run.zone_names[0]
   runoff_axes[first_zone].figure.set_size_inches(9, 5)
   bottom = runoff_axes[run.zone_names[-1]]
   bottom.margins(x=0)
   bottom.xaxis.set_major_locator(mdates.MonthLocator())
   bottom.xaxis.set_major_formatter(mdates.DateFormatter("%b"))
   bottom.set_xlabel("Water-year month")
   plt.show()

.. figure:: _static/sakw1-runoff-contribution.png
   :alt: Two stacked area panels show the seasonal percent contribution of six SAC-SMA runoff components, one panel per SAKW1 zone.

   The stacks show the mix of runoff components in each zone. Each day with
   a nonzero total sums to 100%.

Evaluate simulated discharge
----------------------------

Water-year scores
~~~~~~~~~~~~~~~~~

Compare daily mean discharge for the five water years ending in 2018–2022.
Each water year begins October 1 and takes its name from the year it ends.
The calculation includes days with a complete simulated mean and a matching
observation.

.. code-block:: python

   evaluation = run.evaluation(observations="daily_flow")
   scores = evaluation.evaluate(
       grouping="water_year", metrics=("pbias", "nse", "r2", "kge"),
   )
   recent = scores.loc[2018:2022, ["n", "pbias", "nse", "r2", "kge"]]
   performance = recent.round({"pbias": 1, "nse": 3, "r2": 3, "kge": 3})
   print(performance.to_string())

Check ``n`` before comparing scores. For example, water year 2022 has
363 paired days out of 365. Rounding here affects only the displayed table.

.. code-block:: text

                 n  pbias    nse     r2    kge
   water_year
   2018        365  -14.1  0.803  0.838  0.737
   2019        365   -8.7  0.793  0.808  0.799
   2020        366    7.5  0.833  0.855  0.884
   2021        365    1.4  0.793  0.799  0.890
   2022        363    8.6  0.830  0.849  0.881

The model underpredicts total discharge on paired days in 2018 and
2019 (negative PBIAS) and overpredicts it in 2020–2022 (positive PBIAS).
Nash–Sutcliffe efficiency (NSE) is highest in 2020, while Kling–Gupta
efficiency (KGE) is highest in 2021. See :doc:`evaluate_flow` for guidance
on interpreting the metrics.

Daily hydrograph
~~~~~~~~~~~~~~~~

Plot the aligned daily series for water year 2022 to compare the timing and
magnitude of flow events.

.. code-block:: python

   fig, ax = plt.subplots(figsize=(9, 4), layout="constrained")
   evaluation.plot.timeseries(
       ["observed", "simulated"], water_year=2022, unit_system="english", ax=ax,
   )
   ax.set_ylabel("Daily mean discharge (cfs)")
   plt.show()

.. figure:: _static/sakw1-daily-hydrograph.png
   :alt: Observed and simulated daily mean discharge at SAKW1 over water year 2022.

   The largest simulated daily mean occurs on November 12, 2021.
   The observed maximum follows three days later, on November 15.
   Despite the positive annual bias on paired days, the model
   underpredicts the highest daily flow.

Monthly discharge and bias
~~~~~~~~~~~~~~~~~~~~~~~~~~

Which months have the largest average bias? Return to the
full evaluation period and compare monthly means. Each month that meets
the coverage threshold contributes equally to the climatology for that
calendar month.

.. code-block:: python

   axes = evaluation.plot.monthly_performance(unit_system="english")
   axes["flow"].figure.set_size_inches(8, 5)
   axes["flow"].figure.set_layout_engine("constrained")
   plt.show()

.. figure:: _static/sakw1-monthly-performance.png
   :alt: Observed and simulated monthly discharge lines above signed percent bias bars from October through September.

   The upper panel compares discharge in cfs. In the lower panel,
   January has the largest negative bias (−4.7%) and August the largest
   positive bias (+8.5%).

Paired and ordered scatter
~~~~~~~~~~~~~~~~~~~~~~~~~~

For water year 2022, the paired panel compares simulated and observed daily
discharge on the same dates. The ordered panel sorts both series over those
same valid days and compares flows at matching ranks.

.. code-block:: python

   fig, axes = plt.subplot_mosaic(
       [["paired", "ordered"]], figsize=(9, 4), layout="constrained",
   )
   evaluation.plot.scatter(mode="both", water_year=2022, axes=axes, unit_system="metric")
   plt.show()

.. figure:: _static/sakw1-flow-scatter.png
   :alt: Paired and ordered scatter plots for water year 2022, each with a 1:1 reference line.

   Points below the 1:1 line show lower simulated flow at the corresponding
   date or rank. The ordered panel highlights differences in the distribution
   of low and high flows.

Next steps
----------

Use :doc:`configure_simulation` to run your own basin or :doc:`adjust_flow`
to combine observation sources. After changing parameters or flow inputs,
create a new evaluation before calculating scores or drawing
:doc:`diagnostic plots <plot_sources>`.
