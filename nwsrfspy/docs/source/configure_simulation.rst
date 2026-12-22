Configure simulation inputs
===========================

Use :class:`~nwsrfspy.simulation.NwsrfsRun` to load a basin in the
`NWRFC autocalibration format <https://github.com/NOAA-NWRFC/nwsrfs-hydro-autocalibration>`_.
The parameter file determines which models run. You can start with a copy
of a :doc:`bundled basin <example_basins>` or download sample calibration
data from `Zenodo <https://doi.org/10.5281/zenodo.18829935>`_.

Load a basin directory
----------------------

This example opens the NRKW1 basin and selects its calibration results.
For your own basin, set ``autocalb_dir`` to the basin directory and
``run_dir`` to the name of its results folder.

.. code-block:: python

   from importlib.resources import files

   from nwsrfspy.simulation import NwsrfsRun

   basin = files("nwsrfspy.data") / "NRKW1"
   run = NwsrfsRun(autocalb_dir=str(basin), run_dir="results_por_02")
   print(run.sim.head())

Place ``pars_optimal.csv`` in the results folder. If you omit ``run_dir``,
``NwsrfsRun`` selects the first ``results_*`` folder in alphabetical order.
Keep a copy of the original inputs before editing them.

Prepare the input files
-----------------------

Use the zone and reach names in ``pars_optimal.csv`` exactly as written
when naming files. For example, the zone ``NRKW1-1`` uses
``forcing_por_NRKW1-1.csv``. The following paths are relative to
``autocalb_dir``.

.. list-table::
   :header-rows: 1
   :widths: 42 58

   * - File
     - When to include it
   * - ``<run_dir>/pars_optimal.csv``
     - Every run.
   * - ``forcing_por_<zone>.csv``
     - One per local SAC-SMA zone. Include precipitation (``map_mm``)
       and air temperature (``mat_degc``). For SNOW-17 without ``RSnwElev``,
       include the :ref:`snow fraction <input-ptps>` (``ptps``) in every
       forcing file.
   * - ``upflow_<reach>.csv``
     - One per upstream LAG-K reach. Supply discharge in ``flow_cfs``.
   * - ``area_elev*.csv``
     - One per basin when calculating the :ref:`snow fraction <input-ptps>`
       from temperature and elevation.
   * - ``flow_daily*.csv``
     - Optional daily mean observations, at most one file.
   * - ``flow_instantaneous*.csv``
     - Optional instantaneous observations, at most one file.

Time series use ``year``, ``month``, ``day``, and ``hour`` columns.
Daily observations need only the first three date fields. Use ``flow_cfs``
for observed discharge. If you omit an observation file, the corresponding
``run.daily_flow`` or ``run.inst_flow`` attribute is ``None``.

All upstream reaches must have the same timestamps, in increasing order
without duplicates. When you model local runoff, upstream timestamps must
also match the forcing data.

Timesteps and record length
---------------------------

``NwsrfsRun`` infers the timestep from the forcing data or, for routing-only
runs, from upstream flow. The models have been validated at a six-hour
timestep. SAC-Snow requires at least 365 days of input.

Local-runoff simulations support timesteps of 1, 2, 3, 4, 6, 8, or 12 hours.
With one temperature sample per day, the daily minimum and maximum are
equal, so the Hargreaves–Samani calculation gives zero potential
evapotranspiration (PET). Routing-only runs also support 24 hours
because they do not require PET.

Streamflow timing
-----------------

By default, ``shift_sf=False`` leaves local unit hydrograph output
unshifted. To reproduce NWRFC autocalibration timing, set ``shift_sf=True``.
This moves local flow forward one timestep and repeats the first value
at the start of the record. Upstream routing and observation timestamps
stay the same. See :ref:`historical-streamflow` for a comparison.

Evaluation and plotting period
------------------------------

By default, ``spinup_years=1`` excludes the first October–September water
year from evaluation and time-based plots. A partial first year counts.
Pass ``spinup_years=0`` to ``NwsrfsRun`` or ``load_example()`` to include
the full record. This setting is independent of ``shift_sf``. It leaves
``run.sim``, states, forcings, and minimum input lengths unchanged.

.. _input-snow:

Rain-only simulations
---------------------

To treat all precipitation as rain, omit the ``type == 'snow'`` parameters
except ``alat``. Each zone still needs its latitude for the PET calculation.
Omit ``ptps`` columns and area-elevation files. The model starts with zero
snow storage, sets the snow fraction to zero, and skips monthly adjustments
to that fraction. The DSBT2 example uses this configuration
(``run.snow17_logic`` is ``False``).

.. _input-ptps:

Snow fraction with SNOW-17
--------------------------

Choose one source for the fraction of precipitation falling as snow (PTPS).

Supplying both complete PTPS inputs and an area-elevation file raises
``ValueError``, as does supplying multiple area-elevation files or
omitting both sources.

Supply the snow fraction directly
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

Include a ``ptps`` column in every forcing file and omit the area-elevation
file. With this option, ``run.ptps_logic`` is ``True`` and you can skip the
``RSnwElev`` setup.

Calculate the snow fraction with RSnwElev
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

Supply one ``area_elev*.csv`` file and the zone parameters described below.
If any forcing file lacks ``ptps``, ``RSnwElev`` calculates the fraction for
all zones and ignores any supplied ``ptps`` columns.

In the area-elevation file, use the first column for the fraction of each
zone's area at or below a given elevation. The model reads this column as
the ``quantile`` index. Add one column per zone, named for the zone, with
elevations in meters. The row for ``1.0`` gives each zone's maximum elevation.

In ``pars_optimal.csv``, supply ``pxtemp`` and ``talr`` with
``type == 'rsnwelev'`` for each zone. The snow parameter ``elev`` supplies
``taelev``.

To see the calculated fractions, load FSSO3 and inspect ``run.forcing_ptps``.

.. _input-uh:

Unit hydrograph parameters
--------------------------

Choose one method for rows with ``type == 'uh'`` in ``pars_optimal.csv``.

* **Gamma.** Supply ``unit_shape``, ``unit_toc``, and ``unit_toc_adj``.
  The run reports ``uh_type == 'gamma'``.
* **Supplied ordinates.** Name the parameters ``uh_0``, ``uh_1``, and so
  on, starting at zero with no gaps in each set. Supply values in cfs/in
  at the model timestep. The run reports ``uh_type == 'ordinate'`` and
  pads shorter hydrographs with trailing NaN values.

Mixing the two methods or omitting both raises ``ValueError``. Supply
exactly one ``zone_area`` in km² for every SAC-SMA zone, even when zones
share a hydrograph. Set ``type == 'uh'`` and use the SAC-SMA zone name
in the ``zone`` column.

For **individual hydrographs**, provide one parameter set per zone with
matching zone names. This also applies to a single-zone basin.

For **a shared hydrograph**, provide one parameter set for all zones.
``return_sf()`` weights each zone's total channel inflow by area before
routing the combined flow. Supplied ordinates must represent the combined
area. The run sets ``shared_uh_logic`` to ``True`` only when multiple
zones share one set. Compare ``run.uh`` for WGCM8 (supplied ordinates)
and WCHW1 (gamma).

.. _input-routing:

Routing-only simulations
------------------------

Supply one upstream flow file per reach and put the routing parameters
in ``pars_optimal.csv``.
Routing-only runs ignore local forcing files and need no snow fraction.
CONS_USE requires local forcings for PET, so it cannot run in this
configuration.

SNAI1 routes upstream discharge through LAG-K and then applies CHANLOSS.
Compare the routed discharge by reach with the final outlet discharge.

.. code-block:: python

   from nwsrfspy.simulation import NwsrfsRun

   run = NwsrfsRun.load_example("SNAI1")
   print(run.localflow_logic)  # False
   print(run.lagk_route.head())
   print(run.sim.head())
