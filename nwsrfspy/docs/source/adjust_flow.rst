Adjust streamflow
=================

Use :class:`~nwsrfspy.adjustq.AdjustQ` to combine discharge records on a
regular time grid. AdjustQ gives priority to instantaneous observations,
uses simulated discharge to fill gaps, and uses daily means for remaining
gaps. When daily observations are available, it can also adjust subdaily
flows to match those means.

Choose the flow sources
-----------------------

For a loaded basin, ``run.adjustq()`` returns a pandas Series in cubic feet
per second (cfs). Each call uses the selected sources without changing the
run. At least one source must be available.

.. code-block:: python

   from nwsrfspy.simulation import NwsrfsRun

   run = NwsrfsRun.load_example("NRKW1")
   adjusted_flow = run.adjustq()
   observed_flow = run.adjustq(include_sim=False, tolerance="20min")
   daily_only = run.adjustq(include_inst_flow=False, include_sim=False)

The default call uses the simulation to help fill gaps in upstream flow.
For an independent comparison with that simulation, use
``run.evaluation(observations="adjustq")``. It uses the simulation timestamps
but excludes simulated values. See :ref:`evaluation-observation-sources`.

By default, AdjustQ matches the nearest instantaneous observation within
15 minutes of each grid point. Set ``tolerance="0min"`` for exact matches.
AdjustQ treats zero instantaneous flows as unavailable. Without daily
observations, it skips daily correction.

Use pandas inputs directly
--------------------------

Supply a Series or DataFrame with a ``DatetimeIndex`` for each source.
AdjustQ uses the first data column of each DataFrame. Use the same time
zone for all sources and label daily observations at midnight.

Choose the timestep in one of three ways.

* Supply ``nwsrfs_sim`` to use the simulation's spacing and alignment.
* Supply ``grid`` to specify exact output timestamps for observations alone.
* Supply ``dt_hours`` when you have neither a simulation nor an explicit grid.
  Supported intervals are 1, 2, 3, 4, 6, 8, 12, and 24 hours.

The following calls use the NRKW1 data loaded above. Read the cached
result from the ``adjustq`` property on an ``AdjustQ`` instance.

.. code-block:: python

   from nwsrfspy.adjustq import AdjustQ

   model = AdjustQ(
       daily_flow=run.daily_flow,
       inst_flow=run.inst_flow,
       nwsrfs_sim=run.sim,
   )
   adjusted = model.adjustq
   daily_only = AdjustQ(daily_flow=run.daily_flow, dt_hours=6).adjustq

Without an explicit grid, the output spans the supplied records, including
complete days for daily observations. AdjustQ never extends simulated
values beyond their original coverage. Unresolved gaps remain NaN and
trigger a warning.

Set an observation-only grid
----------------------------

Use at least two regularly spaced timestamps in the observations' time
zone. Here, each observation arrives five minutes after its grid time,
within the default 15-minute tolerance. The output uses the requested
times of 01:00, 07:00, 13:00, and 19:00.

.. code-block:: python

   import pandas as pd
   from nwsrfspy.adjustq import AdjustQ

   grid = pd.date_range("2025-01-01 01:00", periods=4, freq="6h")
   times = grid + pd.Timedelta(minutes=5)
   observations = pd.Series([10.0, 12.0, 9.0, 11.0], index=times)
   adjusted = AdjustQ(inst_flow=observations, grid=grid).adjustq
   print(adjusted)

For the bundled NRKW1 observations, ``AdjustQ.load_example(sim=False)``
uses six hours unless you supply ``dt_hours`` or ``grid``. See
:doc:`adjustq` for gap interpolation, blending, and daily correction options.
