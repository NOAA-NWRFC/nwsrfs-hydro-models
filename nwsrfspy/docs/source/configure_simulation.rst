Configure simulation inputs
===========================

Configure a basin by preparing its input files and loading them with
:class:`~nwsrfspy.simulation.NwsrfsRun`. Make configuration changes in a copy
of your input directory.

Directory structure and observations
------------------------------------

Files and folders in ``autocalb_dir`` follow the
`NWRFC autocalibration tools <https://github.com/NOAA-NWRFC/nwsrfs-hydro-autocalibration>`_.
Sample calibration data is available on
`Zenodo <https://doi.org/10.5281/zenodo.18829935>`_.

Place model parameters in ``autocalb_dir/run_dir/pars_optimal.csv``.
If ``run_dir`` is omitted, the first sorted ``results_*`` directory is used.
Daily and instantaneous observations are optional. Supply at most one CSV
prefixed with ``flow_daily`` and one prefixed with ``flow_instantaneous``;
omitted sources remain ``None``.

.. code-block:: python

   from nwsrfspy.simulation import NwsrfsRun

   run = NwsrfsRun(autocalb_dir="path/to/basin", run_dir="results_calibration")
   print(run.sim.head())

Accepted model time steps are 1, 2, 3, 4, 6, 8, 12, or 24 hours.
Validation is at a 6-hour simulation timestep.

Streamflow timing
-----------------

Both ``NwsrfsRun`` and ``NwsrfsRun.load_example()`` leave local unit hydrograph
output unshifted by default (``shift_sf=False``). Set ``shift_sf=True`` only
when reproducing the NWRFC autocalibration timing convention. This moves
local flow forward one model timestep and repeats the first value at the
start of the record. It leaves upstream routing and observation timestamps
unchanged. See :doc:`example_basins` for a reference comparison.

Evaluation and plotting period
------------------------------

``NwsrfsRun`` and ``NwsrfsRun.load_example()`` default to ``spinup_years=1``.
The first water year, even if partial, is excluded from performance
evaluation and time-based plots. Pass ``spinup_years=0`` for the full record.
This setting leaves ``run.sim``, states, forcings, and the model's minimum
input length unchanged. It is independent of ``shift_sf``.

Local-runoff forcing requirements
---------------------------------

Local-flow inputs require exactly one ``forcing_por_<zone>.csv`` per
SAC-SMA zone, with ``map_mm`` and ``mat_degc`` columns in every file.
Filenames must match the parameter zone names; columns are aligned by
those identities rather than file position.

.. _input-snow:

Optional SNOW-17
----------------

To disable snow modeling, omit all parameters with ``type == 'snow'``
except ``alat``, which remains required for each zone by forcing adjustments
and PET calculation. Omit PTPS columns and area-elevation CSV files in this
configuration. Precipitation is treated as rain and PTPS adjustments are
disabled. The combined SAC-Snow wrapper still runs with dummy snow parameters
and zero initial snow storage.

The bundled DSBT2 example demonstrates this rain-only configuration. After
loading it, ``run.snow17_logic`` is False. See :doc:`example_basins` for basin
details.

.. _input-ptps:

Precipitation typing inputs
---------------------------

The following precipitation typing requirements apply when SNOW-17 is enabled.

The ``ptps`` column supplies the fraction of precipitation falling as snow
and must be present in every ``forcing_por*`` CSV file to use supplied
precipitation typing (``ptps_logic = True``). If any forcing file lacks
``ptps``, provide a single CSV file whose name starts with ``area_elev``
in ``autocalb_dir``. The area-elevation CSV must contain one column per
zone, labeled with the zone name and containing elevations in meters.
The first CSV column, regardless of its header, is loaded as the index
and named ``quantile``; zone columns are sorted alphabetically. The index
represents the nonexceedance fraction: the fraction of the zone's area
at or below the corresponding elevation. For example,
a fraction of ``1.0`` corresponds to the maximum elevation in each zone.
To calculate precipitation typing with ``RSnwElev``, also provide the
parameters ``pxtemp`` and ``talr`` with ``type == 'rsnwelev'`` in
``autocalb_dir/run_dir/pars_optimal.csv`` for each zone. The ``taelev``
input uses that zone's ``elev`` parameter with ``type == 'snow'``;
a separate ``taelev`` parameter is not required.

Multiple ``area_elev*`` CSV files are ambiguous and raise :exc:`ValueError`.
Supplying both an ``area_elev*`` CSV and ``ptps`` in every forcing file
also raises :exc:`ValueError`. If only some forcing files contain ``ptps``,
supplied PTPS is ignored and the area-elevation input is required.
A :exc:`ValueError` is also raised if ``ptps`` is missing from any forcing
file and no area-elevation CSV is available.

FSSO3 demonstrates calculated precipitation typing. After loading the run,
inspect ``run.forcing_ptps`` for the resulting snow fractions.

.. _input-uh:

Unit hydrograph parameters
--------------------------

The unit hydrograph method is determined from the ``name`` column of
``pars_optimal.csv``, considering only rows where ``type == 'uh'``:

* ``unit_shape`` identifies a gamma unit hydrograph
  (``uh_type = 'gamma'``).
* Numbered ordinate parameters named ``uh_0``, ``uh_1``, and so on
  identify an ordinate unit hydrograph (``uh_type = 'ordinate'``).
  Numbering must be consecutive from ``uh_0`` within each zone.
  Values are in cfs/in at the model timestep; shorter zone hydrographs
  are padded with trailing NaN values.

Supply either one gamma or ordinate UH parameter set for all SAC-Snow
zones, or one UH parameter set per SAC-Snow zone. A gamma set contains
``unit_shape``, ``unit_toc``, and ``unit_toc_adj``; an ordinate set
contains the numbered ``uh_0``, ``uh_1``, ... parameters.

In both cases, provide exactly one ``zone_area`` parameter (in km2)
with ``type == 'uh'`` for every SAC-Snow zone, using that zone's name
in the ``zone`` column. These individual areas are required by forcing
adjustments even when the UH parameters are shared. For a shared UH,
the areas are summed before being passed to the UH dataclass, and
``return_sf()`` area-weights TCI across zones before routing it through the UH.
Supplied ordinates for a shared UH must represent the combined area.

``shared_uh_logic`` is ``True`` only when multiple SAC-Snow zones use
one UH parameter set. A single SAC-Snow zone is not considered shared;
its UH parameter set must use the same zone name. When multiple UH
parameter sets are supplied, their zone names must match the SAC-Snow
zone names.

Providing both ``unit_shape`` and any numbered ``uh_<number>`` entry
raises :exc:`ValueError` because the method is ambiguous. If neither
``unit_shape`` nor ``uh_0`` is present, :exc:`ValueError` is raised because
the method cannot be determined.

WGCM8 demonstrates shared ordinates; WCHW1 demonstrates a shared gamma
hydrograph. Inspect ``run.uh_type``, ``run.shared_uh_logic``, and ``run.uh``
after loading a configuration.

.. _input-routing:

Routing-only inputs and example
-------------------------------

Routing-only runs use the timestamps in ``upflow_*`` CSV files and do not
require forcing files or precipitation typing. Existing forcing files are
ignored. Supply routing parameters in ``pars_optimal.csv`` using the directory
structure above.

The bundled SNAI1 example routes upstream flow through Lag-K and applies
channel losses without modeling local runoff:

.. code-block:: python

   from nwsrfspy.simulation import NwsrfsRun

   run = NwsrfsRun.load_example("SNAI1")
   print(run.localflow_logic)  # False: no local SAC-SMA/SNOW-17 runoff.
   print(run.lagk_route.head())  # Routed upstream discharge by reach.
   print(run.sim.head())  # Final simulated discharge in cfs.

See :doc:`example_basins` for the SNAI1 basin details.
