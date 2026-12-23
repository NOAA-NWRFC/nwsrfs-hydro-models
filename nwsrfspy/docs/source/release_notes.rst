Release notes
=============

1.1.1
-----

Version-synchronization release aligning ``nwsrfspy`` with ``nwsrfsr`` 1.1.1
(which vectorized calendar-date parsing to satisfy CRAN check timing limits).
No functional changes to ``nwsrfspy``.

1.1.0
-----

NWSRFSpy 1.1.0 adds streamflow evaluation, diagnostic plots, and six
bundled basins. It also changes the default timing of local streamflow
and the period used for evaluation. If you compare runs across versions,
review both settings before interpreting differences in the results.

Upgrading from 1.0
~~~~~~~~~~~~~~~~~~

Installation and imports
^^^^^^^^^^^^^^^^^^^^^^^^

* Python 3.11 or newer is required. The release targets Python
  3.11–3.15 on Linux, macOS, and Windows. The macOS wheels target
  macOS 11 or later and include the Fortran runtime.
* Install and import the package as ``nwsrfspy``. For example, replace
  ``from nwsrfs_py import simulation`` with ``from nwsrfspy import simulation``.
  The old import emits a ``DeprecationWarning`` and will be removed in 2.0.0.
* The package directory has moved to ``nwsrfspy/``. If you use an editable
  Pixi installation, run ``pixi run install-py`` from the repository root.

Streamflow timing and evaluation period
^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^

* **Local streamflow timing.** ``NwsrfsRun`` and ``load_example()`` now default
  to ``shift_sf=False``. Set ``shift_sf=True`` to reproduce the previous NWRFC
  autocalibration convention, which shifts local unit hydrograph output
  forward one model timestep. Upstream routing and observation timestamps
  are unchanged.
* **Model spin-up.** Evaluation and time-based plots created from a run
  now skip the first October–September water year, even if it is partial.
  Set ``spinup_years=0`` to include the full record. The simulation itself
  retains every timestep.

The following example uses the previous streamflow timing and evaluates
the full record. You can set either option independently.

.. code-block:: python

   from nwsrfspy.simulation import NwsrfsRun

   run = NwsrfsRun.load_example("NRKW1", shift_sf=True, spinup_years=0)
   scores = run.evaluation(observations="daily_flow").evaluate("water_year")

Simulation inputs and output names
^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^

* Match ``forcing_por_<zone>.csv`` and ``upflow_<reach>.csv`` to the zone and
  reach names in the parameter file. Missing, extra, or mismatched files
  now raise an error. Each local forcing file must include ``map_mm`` and
  ``mat_degc``. Upstream timestamps must agree across reaches and with
  local forcings when present.
* Replace ``NwsrfsRun.gammauh_pars`` with ``NwsrfsRun.uh_pars`` for both gamma
  and supplied-ordinate unit hydrographs.
* Remove the ``_fa`` suffix from ``FA.forcings`` keys, ``_fac`` from
  ``fa_factors`` columns, and ``_climo`` from ``forcings_climo`` columns.
  The values and the keys in ``NwsrfsRun.forcings`` are unchanged.
* Pass unit hydrograph timesteps as integers, such as ``6`` instead of
  ``6.0``. Local-runoff simulations require a timestep of 1, 2, 3, 4, 6, 8,
  or 12 hours for the PET calculation, even with ``forcing_adj=False``.
  Routing-only simulations also support 24 hours.
* SAC-Snow requires at least 365 days of input at the selected timestep.
  The ``Consuse`` wrapper requires at least 365 daily samples. Shorter
  inputs now raise ``ValueError``.

AdjustQ inputs and results
^^^^^^^^^^^^^^^^^^^^^^^^^^

``AdjustQ`` now accepts datetime-indexed pandas Series or DataFrames.
Passing file or directory paths raises ``TypeError``. If you have already
loaded a run, use ``run.adjustq()``. For direct calls, replace
``daily_flow_path``, ``inst_flow_path``, and ``ac_run_path`` with ``daily_flow``,
``inst_flow``, and ``nwsrfs_sim``, respectively.

You can supply any combination of the three flow sources. Each source
needs at least two unique, increasing timestamps. Choose exactly one
of ``nwsrfs_sim``, ``grid``, or ``dt_hours`` to set the timestep. The example
below uses observations alone and specifies a six-hour timestep.

.. code-block:: python

   from nwsrfspy.adjustq import AdjustQ
   from nwsrfspy.simulation import NwsrfsRun

   run = NwsrfsRun.load_example("NRKW1")
   adjusted = AdjustQ(
       daily_flow=run.daily_flow, inst_flow=run.inst_flow, dt_hours=6
   ).adjustq

* Without an explicit grid, output can extend beyond the simulation
  period to cover observations. Simulation values are used only within
  their original coverage. Gaps that remain after adjustment produce
  a warning and appear as NaN.
* Gap interpolation and daily-mean correction now account for timestep
  and grid alignment. Adjusted flows can differ near gaps and record
  boundaries. The default tolerance for matching instantaneous
  observations is 15 minutes.
* ``inst_mean_q_merge()`` is deprecated. Use ``adjustq`` for cached results
  or ``adjustq_calc()`` to recalculate.

See :doc:`adjust_flow` for examples of source selection and output grids.

New features
~~~~~~~~~~~~

Simulation and diagnostics
^^^^^^^^^^^^^^^^^^^^^^^^^^

* ``NwsrfsRun`` supports rain-only simulations with SNOW-17 disabled.
  When snow modeling is enabled, ``RSnwElev`` can calculate the fraction
  of precipitation falling as snow from temperature and area-elevation
  data. Parameter updates trigger recalculation.
* Unit hydrographs can use gamma distributions or supplied ordinates.
  Multiple zones can share one hydrograph, which routes area-weighted
  runoff and produces one routed-flow column. Runoff and model states
  remain available by zone.
* Daily and instantaneous observations are optional. Routing-only runs
  use upstream timestamps and require no local forcing files. Consumptive
  use still requires local forcings for PET.
* ``chanloss_adj`` reports flow removed by CHANLOSS in cfs. Positive
  values indicate losses and negative values indicate gains.
  ``chanloss_qadj`` continues to report adjusted streamflow.
* New tables expose snow depletion curves, lag and K values, evaporation
  adjustments, channel losses, and area-elevation inputs. See
  :doc:`nwsrfs` for the wrapper properties.

See :doc:`configure_simulation` for setup instructions. The six new
:doc:`example_basins` are ``DSBT2``, ``FSSO3``, ``SAKW1``, ``SNAI1``, ``WCHW1``,
and ``WGCM8``.

Streamflow evaluation
^^^^^^^^^^^^^^^^^^^^^

* ``NwsrfsRun.evaluation()`` and ``Evaluation.from_run()`` compare simulated
  discharge with daily means, instantaneous observations, or AdjustQ
  output derived solely from observations. Create a new evaluation after
  changing model inputs or parameters.
* ``Evaluation.evaluate()`` reports valid pair counts and defaults to
  PBIAS, NSE, R², and KGE. Group results by water year, month, calendar
  day, rolling window, or observed flow quantile. Use ``date_slice`` for
  recurring seasons. Rolling windows pool calendar days across years by
  default. Set ``rolling_mode="chronological"`` for trailing windows along
  the actual record.
* ``Metric.gof()`` summarizes 29 metrics. ``r2()`` returns squared Pearson
  correlation. ``pbias()`` returns full precision by default, while
  ``npbias()`` rounds PBIAS to one decimal place before normalization
  unless you pass ``dec=None``.
* ``paired_summary()``, ``monthly_climatology()``, and ``cumulative_volume()``
  report flow, coverage, bias, and volume errors over time.

See :doc:`evaluate_flow` for alignment rules and metric conventions.

Plotting
^^^^^^^^

The new ``.plot`` accessor on ``NwsrfsRun``, ``AdjustQ``, and ``Evaluation``
supports time series and diagnostic plots. Install Matplotlib with
``pip install matplotlib`` to use these features.

* Plot time series as lines, points, or bars with seasonal or
  chronological windows.
* Inspect unit hydrographs, snow depletion curves, LAG-K routing,
  forcing adjustments, runoff contributions, and storage by zone.
* Compare observed and adjusted flows, plot paired or ordered discharge,
  and examine monthly, annual, or rolling performance and cumulative
  volume errors.

See :doc:`plot_sources` for examples and Matplotlib layout options.

Routing and validation fixes
~~~~~~~~~~~~~~~~~~~~~~~~~~~~

* LAG-K now uses the selected timestep instead of assuming six hours.
  The update corrects pure-lag routing when attenuation is zero, expands
  storage for long lags and short records, and prevents negative
  intermediate flows during attenuation.
* Gamma unit hydrographs with small initial ordinates no longer end
  before the peak. The duration calculation uses the last nonzero
  ordinate, and the scale search accommodates longer durations.
* ``update_pars()`` preserves the existing model if validation or setup
  fails. Missing replacement values retain their previous values.
* SAC-SMA now accepts negative ``SIDE`` values. Disabled forcing adjustments
  no longer require monthly limit parameters.
