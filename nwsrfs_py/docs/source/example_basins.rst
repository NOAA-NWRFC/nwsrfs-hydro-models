Bundled example basins
======================

Eight examples demonstrate different model configurations. Timesteps
are inferred from the forcing data, or from upstream flow timestamps
for routing-only runs. Model components are selected from the parameter
files.

* **DSBT2**: Sabana River near De Leon, TX (USGS 08099300).
  One zone with a 3-hour timestep. Uses
  :class:`~nwsrfs_py.nwsrfs.SacSnow` and
  :class:`~nwsrfs_py.nwsrfs.OrdinatesUh`, with snow modeling disabled
  (``snow17_logic = False``).
* **FSSO3**: Nehalem River at Foss, OR (USGS 14301000).
  One zone with a 6-hour timestep. Uses
  :class:`~nwsrfs_py.nwsrfs.RSnwElev`,
  :class:`~nwsrfs_py.nwsrfs.SacSnow`, and
  :class:`~nwsrfs_py.nwsrfs.GammaUh`. Precipitation typing is derived
  from temperature and the area-elevation distribution.
* **NRKW1**: Nooksack River at North Cedarville, WA (USGS 12210700).
  Two zones with a 6-hour timestep. Uses
  :class:`~nwsrfs_py.nwsrfs.SacSnow`,
  :class:`~nwsrfs_py.nwsrfs.GammaUh`, and
  :class:`~nwsrfs_py.nwsrfs.Lagk` to include upstream flow.
* **SAKW1**: Sauk River near Sauk, WA (USGS 12189500).
  Two zones with a 6-hour timestep. Uses
  :class:`~nwsrfs_py.nwsrfs.RSnwElev`,
  :class:`~nwsrfs_py.nwsrfs.SacSnow`,
  :class:`~nwsrfs_py.nwsrfs.GammaUh`, and
  :class:`~nwsrfs_py.nwsrfs.Lagk`. Precipitation typing is derived
  from temperature and the area-elevation distribution, and upstream
  flow is supplied from WCHW1.
* **SFLN2**: Salmon Falls Creek near San Jacinto, NV (USGS 13105000).
  Two basin zones and one consumptive-use zone with a 6-hour timestep.
  Uses :class:`~nwsrfs_py.nwsrfs.SacSnow`,
  :class:`~nwsrfs_py.nwsrfs.GammaUh`,
  :class:`~nwsrfs_py.nwsrfs.Chanloss`, and
  :class:`~nwsrfs_py.nwsrfs.Consuse`.
* **SNAI1**: Snake River at Blackfoot, ID (USGS 13062500).
  A routing-only example with a 6-hour timestep. Uses
  :class:`~nwsrfs_py.nwsrfs.Lagk` and
  :class:`~nwsrfs_py.nwsrfs.Chanloss` with upstream flow from SHYI1.
  No local runoff is modeled (``localflow_logic = False``), and
  forcing data are not required.
* **WCHW1**: Sauk River above White Chuck River, WA (USGS 12186000).
  Two zones with a 6-hour timestep. Uses
  :class:`~nwsrfs_py.nwsrfs.SacSnow` and a shared
  :class:`~nwsrfs_py.nwsrfs.GammaUh` (``shared_uh_logic = True``).
* **WGCM8**: Middle Fork Flathead River near West Glacier, MT
  (USGS 12358500). Two zones with a 6-hour timestep. Uses
  :class:`~nwsrfs_py.nwsrfs.SacSnow` and a shared
  :class:`~nwsrfs_py.nwsrfs.OrdinatesUh` (``shared_uh_logic = True``).

Monthly climatological forcing adjustments are enabled by default for
local-runoff examples via :class:`~nwsrfs_py.nwsrfs.FA`; they do not
apply to the routing-only **SNAI1** example. For **DSBT2**, the bundled
FA parameters leave the forcings unchanged, effectively disabling these
adjustments even when ``forcing_adj=True``. Optional arguments to
:class:`NwsrfsRun` can be passed as keyword arguments.


See :meth:`~nwsrfs_py.simulation.NwsrfsRun.load_example` for loading options.
