Run and evaluate a bundled basin
================================

This walkthrough uses NRKW1, a two-zone basin with upstream routing and a
six-hour timestep. Install the package as described on the :doc:`index` page.
No external input files are needed.

Load and inspect discharge
--------------------------

.. code-block:: python

   from nwsrfs_py.simulation import NwsrfsRun

   run = NwsrfsRun.load_example("NRKW1")
   print(run.sim.head())
   print(run.dt_hours)

Loading the example executes its configured models. ``run.sim`` contains
simulated discharge in cfs. See :doc:`example_basins` for other configurations.

Compare with daily observations
-------------------------------

.. code-block:: python

   evaluation = run.evaluation(observations="daily_flow")
   print(evaluation.data.head())
   results = evaluation.evaluate(grouping="water_year", metrics=["nse", "kge"])
   print(results)

The evaluator aligns daily observations with complete daily simulated means.
Inspect the pair count ``n`` alongside the scores: missing observations reduce
coverage, and a water-year row can represent a partial year. NSE and KGE have
an ideal value of one; neither alone describes all aspects of hydrograph fit.
See :doc:`evaluate_flow` for other observation sources and grouping choices.

Inspect the hydrograph
----------------------

With Matplotlib installed, plot a manageable portion of the aligned series:

.. code-block:: python

   import matplotlib.pyplot as plt

   ax = evaluation.data.dropna().iloc[:365].plot(ylabel="Discharge (cfs)")
   ax.set_title("NRKW1: daily observed and simulated discharge")
   plt.show()

Compare timing, peak magnitude, and low-flow behavior as well as aggregate
scores. Create a new evaluator after changing model parameters or flow inputs.
For your own basin, continue with :doc:`configure_simulation`; for adjusted flows, see :doc:`adjust_flow`.
