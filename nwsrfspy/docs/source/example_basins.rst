Bundled example basins
======================

Eight examples demonstrate different model configurations. Timesteps
are inferred from the forcing data, or from upstream flow timestamps
for routing-only runs. Model components are selected from the parameter
files.

* **DSBT2**: Sabana River near De Leon, TX (USGS 08099300).
  One zone with a 3-hour timestep. Uses
  :class:`~nwsrfspy.nwsrfs.SacSnow` and
  :class:`~nwsrfspy.nwsrfs.OrdinatesUh`, with snow modeling disabled
  (``snow17_logic = False``).
* **FSSO3**: Nehalem River at Foss, OR (USGS 14301000).
  One zone with a 6-hour timestep. Uses
  :class:`~nwsrfspy.nwsrfs.RSnwElev`,
  :class:`~nwsrfspy.nwsrfs.SacSnow`, and
  :class:`~nwsrfspy.nwsrfs.GammaUh`. Precipitation typing is derived
  from temperature and the area-elevation distribution.
* **NRKW1**: Nooksack River at North Cedarville, WA (USGS 12210700).
  Two zones with a 6-hour timestep. Uses
  :class:`~nwsrfspy.nwsrfs.SacSnow`,
  :class:`~nwsrfspy.nwsrfs.GammaUh`, and
  :class:`~nwsrfspy.nwsrfs.Lagk` to include upstream flow.
* **SAKW1**: Sauk River near Sauk, WA (USGS 12189500).
  Two zones with a 6-hour timestep. Uses
  :class:`~nwsrfspy.nwsrfs.RSnwElev`,
  :class:`~nwsrfspy.nwsrfs.SacSnow`,
  :class:`~nwsrfspy.nwsrfs.GammaUh`, and
  :class:`~nwsrfspy.nwsrfs.Lagk`. Precipitation typing is derived
  from temperature and the area-elevation distribution, and upstream
  flow is supplied from WCHW1.
* **SFLN2**: Salmon Falls Creek near San Jacinto, NV (USGS 13105000).
  Two basin zones and one consumptive-use zone with a 6-hour timestep.
  Uses :class:`~nwsrfspy.nwsrfs.SacSnow`,
  :class:`~nwsrfspy.nwsrfs.GammaUh`,
  :class:`~nwsrfspy.nwsrfs.Chanloss`, and
  :class:`~nwsrfspy.nwsrfs.Consuse`.
* **SNAI1**: Snake River at Blackfoot, ID (USGS 13062500).
  A routing-only example with a 6-hour timestep. Uses
  :class:`~nwsrfspy.nwsrfs.Lagk` and
  :class:`~nwsrfspy.nwsrfs.Chanloss` with upstream flow from SHYI1.
  No local runoff is modeled (``localflow_logic = False``), and
  forcing data are not required.
* **WCHW1**: Sauk River above White Chuck River, WA (USGS 12186000).
  Two zones with a 6-hour timestep. Uses
  :class:`~nwsrfspy.nwsrfs.SacSnow` and a shared
  :class:`~nwsrfspy.nwsrfs.GammaUh` (``shared_uh_logic = True``).
* **WGCM8**: Middle Fork Flathead River near West Glacier, MT
  (USGS 12358500). Two zones with a 6-hour timestep. Uses
  :class:`~nwsrfspy.nwsrfs.SacSnow` and a shared
  :class:`~nwsrfspy.nwsrfs.OrdinatesUh` (``shared_uh_logic = True``).

Monthly climatological forcing adjustments are enabled by default for
local-runoff examples via :class:`~nwsrfspy.nwsrfs.FA`; they do not
apply to the routing-only **SNAI1** example. For **DSBT2**, the bundled
FA parameters leave the forcings unchanged, effectively disabling these
adjustments even when ``forcing_adj=True``. Optional arguments to
:class:`NwsrfsRun` can be passed as keyword arguments.


See :meth:`~nwsrfspy.simulation.NwsrfsRun.load_example` for loading options.

Comparing with historical NWRFC streamflow
------------------------------------------

``load_example()`` runs the model with ``shift_sf=False`` by default. Only
**NRKW1** and **SFLN2** include historical six-hour streamflow CSVs. Both
use the NWRFC autocalibration convention, so pass ``shift_sf=True`` when
comparing a new simulation with those files. Read the stored values separately
using Python's package resources.

.. code-block:: python

   from importlib.resources import files

   import pandas as pd
   from nwsrfspy.simulation import NwsrfsRun

   run = NwsrfsRun.load_example("NRKW1", shift_sf=True)
   path = files("nwsrfspy.data") / "NRKW1" / "results_por_02" / "optimal_6hr_inst.csv"
   with path.open("r") as stream:
       reference = pd.read_csv(stream)
   reference.index = pd.to_datetime(reference[["year", "month", "day", "hour"]])
   comparison = pd.DataFrame({"historical": reference["sim_flow_cfs"], "current": run.sim})
   print(comparison.head())

For **SFLN2**, use ``SFLN2`` in both places and ``results_por_01`` as the
results directory. Compare through the last midnight. The historical
CONS_USE calculation averaged the final incomplete day, while the current
model carries forward the last complete day's adjustment.
