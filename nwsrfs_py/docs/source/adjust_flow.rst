Adjust flow and choose observation sources
==========================================

:class:`~nwsrfs_py.adjustq.AdjustQ` merges daily and subdaily observations,
optionally supplemented with simulated discharge. For observations already
loaded into a run, use :meth:`~nwsrfs_py.simulation.NwsrfsRun.adjustq`:

.. code-block:: python

   from nwsrfs_py.simulation import NwsrfsRun

   run = NwsrfsRun.load_example("NRKW1")
   adjusted_flow = run.adjustq()
   adjusted_flow = run.adjustq(blend=5, interp_type="difference")
   observed_flow = run.adjustq(include_sim=False, tolerance="20min")
   daily_only = run.adjustq(include_inst_flow=False, include_sim=False)
   simulated_only = run.adjustq(include_daily_flow=False, include_inst_flow=False)


Use source-selection switches to omit a source for one call without changing
stored run data. For complete input and output rules, see
:meth:`~nwsrfs_py.simulation.NwsrfsRun.adjustq`.

Use pandas inputs directly
--------------------------

When flow data are already loaded, use :class:`~nwsrfs_py.adjustq.AdjustQ`:

.. code-block:: python

   from nwsrfs_py.adjustq import AdjustQ

   adjusted = AdjustQ(
       daily_flow=run.daily_flow,
       inst_flow=run.inst_flow,
       nwsrfs_sim=run.sim,
   ).adjustq
   daily_only = AdjustQ(daily_flow=run.daily_flow, dt_hours=6).adjustq

Observation-only output grids
-----------------------------

Pass ``grid`` without ``nwsrfs_sim`` to select exact output timestamps and infer
the timestep. The grid must contain at least two regularly spaced timestamps
at a supported whole-hour interval, with the same timezone as observations.
Offsets from midnight are supported. Data outside the grid do not extend it;
unresolved gaps remain NaN.

.. code-block:: python

   import pandas as pd
   from nwsrfs_py.adjustq import AdjustQ

   grid = pd.date_range("2025-01-01 01:00", periods=20, freq="6h")
   observations = pd.Series([10.0, 12.0], index=grid[[0, -1]])
   adjusted = AdjustQ(inst_flow=observations, grid=grid).adjustq

``dt_hours`` is available for observation-only calls without a grid.
Supplying it with either a grid or simulation raises ValueError.

The bundled NRKW1 example supplies its six-hour timestep when you omit the
simulation. You can also pass your own ``dt_hours`` or ``grid``::

   observed = AdjustQ.load_example(sim=False)
   observed_flow = observed.adjustq
