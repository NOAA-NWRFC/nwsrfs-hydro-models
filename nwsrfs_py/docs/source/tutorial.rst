Run and evaluate a bundled basin
=================================

Run the bundled Sauk River basin (SAKW1) and compare simulated discharge
with daily observations at the Sauk River near Sauk gauge (USGS 12189500).
The example uses two elevation zones, a six-hour simulation timestep, and
upstream flow from WCHW1. No external input files are needed.

Run the code blocks in order in the same Python session. See :doc:`index`
for installation and :doc:`plot_sources` for plotting setup.

Run the basin
-------------

.. code-block:: python

   from nwsrfs_py.simulation import NwsrfsRun

   run = NwsrfsRun.load_example("SAKW1")
   print(run.sim.head())
   print(run.dt_hours)

Loading the example runs the configured models. ``run.sim`` contains
simulated outlet discharge in cfs at the native timestep. See
:doc:`example_basins` for other bundled configurations.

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

   The supplied axes place two model diagnostics in the same figure.

Forcing adjustment
------------------

Compare the baseline and adjusted monthly basin climatologies for
precipitation, air temperature, potential evapotranspiration, and the
fraction of precipitation falling as snow. Shading shows the adjustment
limits for enabled forcings.

.. code-block:: python

   forcing_axes = run.plot.forcing_adjustment(unit_system="metric")
   forcing_axes["map"].figure.set_size_inches(8, 8.5)
   plt.show()

.. figure:: _static/sakw1-forcing-adjustment.png
   :alt: Four monthly panels compare baseline and adjusted SAKW1 forcings, with shaded adjustment limits.

   The monthly climatologies show how the adjustment varies through the
   water year.

Cyclical flow components
------------------------

Compare the seasonal timing of local flow and routed flow from each upstream
reach. ``local_flow`` combines runoff routed through the local zones' unit
hydrographs. Each column in ``lagk_states.routed`` contains discharge from a
separate upstream reach after LAG-K routing.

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

   Each line shows the mean discharge for that calendar day across years.

The curves show how the timing of local runoff compares with flow routed
from the upper Sauk River at WCHW1.

Runoff contribution
-------------------

Look within the local zones to see which SAC-SMA runoff pathways contribute
to runoff throughout the water year. With ``cycle="day"``, the recipe totals
each component on days with complete data across all components, then averages
matching calendar days across years. Each stack shows the components as
percentages of the resulting total for that zone and calendar day.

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

Inspect flow performance
------------------------

Water-year scores
~~~~~~~~~~~~~~~~~

.. code-block:: python

   evaluation = run.evaluation(observations="daily_flow")
   scores = evaluation.evaluate(
       grouping="water_year", metrics=("pbias", "nse", "r2", "kge"),
   )
   recent = scores.loc[2018:2022, ["n", "pbias", "nse", "r2", "kge"]]
   performance = recent.round({"pbias": 1, "nse": 3, "r2": 3, "kge": 3})
   print(performance.to_string())

``performance`` is a pandas DataFrame indexed by water year. The column ``n``
counts paired days, and ``pbias`` is expressed as a percentage. In a notebook,
use ``display(performance)`` for a formatted DataFrame.

.. code-block:: text

                 n  pbias    nse     r2    kge
   water_year
   2018        365  -14.1  0.803  0.838  0.737
   2019        365   -8.7  0.793  0.808  0.799
   2020        366    7.5  0.833  0.855  0.884
   2021        365    1.4  0.793  0.799  0.890
   2022        363    8.6  0.830  0.849  0.881

``run.evaluation(observations="daily_flow")`` forms complete simulated daily
means and matches them to observations by date. Each score uses the valid
daily pairs for its water year, which runs from October through September
and is labeled by its ending year. Check the pair count before comparing
years. For example, water year 2022 has 363 paired days out of 365.

Among the years shown, NSE is highest in 2020 and KGE is highest in 2021.
PBIAS is negative in 2018 and 2019 and positive in 2020–2022. The sign indicates
whether the simulation underpredicts or overpredicts total discharge over the
paired days. See :doc:`evaluate_flow` for alignment and metric conventions.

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

   The hydrograph shows when differences in the daily flows occur.

Monthly discharge and bias
~~~~~~~~~~~~~~~~~~~~~~~~~~

Use monthly performance to see whether the bias is concentrated in particular
months. This recipe uses the full evaluation record. Each eligible actual
month contributes equally to the October–September climatology.

.. code-block:: python

   axes = evaluation.plot.monthly_performance(unit_system="english")
   axes["flow"].figure.set_size_inches(8, 5)
   axes["flow"].figure.set_layout_engine("constrained")
   plt.show()

.. figure:: _static/sakw1-monthly-performance.png
   :alt: Observed and simulated monthly discharge lines above signed percent bias bars from October through September.

   The upper panel shows monthly discharge in cubic feet per second.
   The lower panel shows bias calculated from the paired climatological means.

In this climatology, January has the most negative bias, and August has
the most positive bias.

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

See :doc:`plot_sources` for additional recipes, including rolling performance,
cumulative volume error, and storage occupancy.

Create a new evaluator after changing model parameters or flow inputs.
For your own basin, see :doc:`configure_simulation`. For adjusted flows, see
:doc:`adjust_flow`.
