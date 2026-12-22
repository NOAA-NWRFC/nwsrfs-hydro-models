Bundled example basins
======================

Choose a basin by the process you want to explore. Pass its station ID to
:meth:`~nwsrfspy.simulation.NwsrfsRun.load_example`. Each basin includes
its own inputs and calibrated parameters.

.. code-block:: python

   from nwsrfspy.simulation import NwsrfsRun

   run = NwsrfsRun.load_example("DSBT2")
   print(run.dt_hours, run.snow17_logic)  # 3 False

All examples use a six-hour timestep except DSBT2, which uses three hours.
The zone counts refer to local runoff zones.

.. list-table::
   :header-rows: 1
   :widths: 15 38 47

   * - ID
     - Gauge and USGS station
     - Configuration
   * - **DSBT2**
     - Sabana River near De Leon, TX (08099300)
     - One zone, rain only, with supplied unit hydrograph ordinates.
   * - **FSSO3**
     - Nehalem River at Foss, OR (14301000)
     - One zone with a gamma unit hydrograph. ``RSnwElev`` calculates the
       snow fraction from temperature and elevation.
   * - **NRKW1**
     - Nooksack River at North Cedarville, WA (12210700)
     - Two zones with gamma unit hydrographs and LAG-K routing of
       upstream flow.
   * - **SAKW1**
     - Sauk River near Sauk, WA (12189500)
     - Two zones with gamma unit hydrographs, calculated snow fractions,
       and LAG-K routing from WCHW1. See the :doc:`tutorial`.
   * - **SFLN2**
     - Salmon Falls Creek near San Jacinto, NV (13105000)
     - Two runoff zones with gamma unit hydrographs, one consumptive-use
       zone, and channel losses.
   * - **SNAI1**
     - Snake River at Blackfoot, ID (13062500)
     - Routing only. LAG-K routes flow from SHYI1 and CHANLOSS adjusts
       the routed flow.
   * - **WCHW1**
     - Sauk River above White Chuck River, WA (12186000)
     - Two zones share a gamma unit hydrograph.
   * - **WGCM8**
     - Middle Fork Flathead River near West Glacier, MT (12358500)
     - Two zones share a unit hydrograph with supplied ordinates.

By default, local-runoff examples apply monthly forcing adjustments.
The DSBT2 parameters leave forcings unchanged even with ``forcing_adj=True``.
SNAI1 uses upstream timestamps and needs no local forcings.
See :doc:`configure_simulation` for file formats and model options.

.. _historical-streamflow:

Compare with historical NWRFC streamflow
----------------------------------------

NRKW1 and SFLN2 include historical six-hour simulations. Both use the
NWRFC autocalibration timing convention. Set ``shift_sf=True`` to match
that timing when comparing a new run with the archived values. The
default is ``False``.

.. code-block:: python

   from importlib.resources import files

   import pandas as pd
   from nwsrfspy.simulation import NwsrfsRun

   run = NwsrfsRun.load_example("NRKW1", shift_sf=True)
   results = files("nwsrfspy.data") / "NRKW1" / "results_por_02"
   path = results / "optimal_6hr_inst.csv"
   with path.open("r") as stream:
       reference = pd.read_csv(stream)
   reference.index = pd.to_datetime(reference[["year", "month", "day", "hour"]])
   comparison = pd.DataFrame(
       {"historical": reference["sim_flow_cfs"], "current": run.sim}
   )
   print(comparison.head())

For **SFLN2**, use ``SFLN2`` in both places and ``results_por_01`` as the
results directory. Compare through the last midnight. The historical
CONS_USE calculation averaged the final incomplete day, while the current
model carries forward the last complete day's adjustment.
