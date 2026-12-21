Release notes
=============

1.1.0 (unreleased)
------------------

Compatibility and installation
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

* Run-based evaluation and time-based plots now skip the first water year
  by default, including a partial first year. Pass ``spinup_years=0`` to
  ``NwsrfsRun`` or ``load_example()`` to restore the full analysis period.
  Raw simulation outputs still include every timestep.

* Use ``nwsrfspy`` for both installation and imports. Replace
  ``from nwsrfs_py import simulation`` with ``from nwsrfspy import simulation``.
  The old import emits a ``DeprecationWarning`` starting in 1.1.0 and works
  through all remaining 1.x releases. It will be removed in 2.0.0.
  The repository directory is now ``nwsrfspy/``. Run ``pixi run install-py``
  to refresh an existing editable installation.
* Require Python 3.11 or newer, dropping Python 3.10 support. Extend CI and
  wheel builds through Python 3.15.
* Build macOS wheels with static Fortran runtime libraries from a macOS 11
  toolchain to match their deployment target. Add checks that the compiled
  extension targets macOS 11 and does not depend on Fortran runtime dylibs.

Time-series plotting
~~~~~~~~~~~~~~~~~~~~

* Add ``.plot.timeseries()`` for registered sources on AdjustQ, NwsrfsRun and
  Evaluation, with line, point and bar rendering into new or supplied axes.
  Reuse source-specific preparation, display units and seasonal windows;
  support call-wide style overrides and repeated overlays. Legends include
  known display units, while y-axis labels remain caller-controlled.
* Allow ``window_days`` without a cycle, implicitly preparing daily summaries
  and averaging chronological trailing windows. Display-period selection retains
  earlier window context; precipitation windows average daily totals.
  Use compiled rolling reductions with shared Groupings membership bounds to
  avoid per-day DataFrame reduction overhead on long simulation records.
* Add explicit log-scale masking/error handling for lines and points. Bar plots
  require a non-logarithmic axis. Plotting imports Matplotlib lazily through the ``plot`` extra.

* Add private helpers for supplied axes validation and the known flow/bias
  layout, with stable ``flow`` and ``bias`` keys for monthly/annual performance.
  Preserve supplied axes identities, layouts and sharing, and document custom
  layouts using Matplotlib.

* Add UH, ADC and LAG-K lookup plotting recipes with zone/reach selection,
  supplied axes, known unit conversions and optional per-zone/reach panels.
  Opt-in upstream-flow density uses Gaussian KDE with Scott bandwidth and a fixed
  256-point selected-range grid; invalid density inputs fail before drawing.
  ``flow_quantiles`` sets each reach's discharge limits from its upstream samples;
  the default (0, 1) uses the full selected range for that reach.
* Add forcing climatology and AdjustQ hydrograph comparisons
  with registered source selection, display units, and caller-supplied axes.
  Keep raw AdjustQ observations separate from the adjusted timestep series.
  Select local and pre-adjustment discharge through the ``local_flow`` and
  ``unadjusted_flow`` time-series sources.
* Add per-zone runoff contribution and SAC storage occupancy plots. Compare
  normalized or raw runoff depths using joint coverage, and plot filled and
  empty storage against the matching zone capacity.
* Add paired and ordered evaluation scatter plots on the same complete
  sample, with matched limits, display units, and optional paired metrics.
* Add monthly and water-year flow and bias plots and a cumulative volume
  and error plot. Reuse the paired analysis results and support caller axes.

Simulation workflow
~~~~~~~~~~~~~~~~~~~

* Add ``Chanloss.chanloss_adj`` and ``NwsrfsRun.chanloss_adj`` for the
  time series of flow removed by CHANLOSS in cfs (input minus adjusted
  flow, after flow limits). Positive values mean removal and negative
  values mean added flow. ``chanloss_qadj`` continues to return adjusted
  streamflow. Both are properties accessed without parentheses;
  ``NwsrfsRun.chanloss_adj`` returns ``None`` when CHANLOSS is inactive.
* Add ``NwsrfsRun.evaluation()`` and ``Evaluation.from_run()`` for comparing
  simulations with daily observations, nearest instantaneous observations, or
  observation-only AdjustQ output. Preserve the simulation grid (complete daily
  means for daily comparisons), retain unmatched observations as NaN, and expose
  the paired columns through ``evaluation.data``. Simulation is always excluded
  from AdjustQ observation targets.
* Simplify FA output names: ``FA.forcings`` uses ``map``, ``mat``, ``ptps``,
  ``pet``, and ``etd`` keys instead of names ending in ``_fa``.
  ``fa_factors`` and ``forcings_climo`` use ``map``, ``mat``, ``pet``, and
  ``ptps`` columns instead of names ending in ``_fac`` and ``_climo``.
  Update direct key and column lookups accordingly; numerical values are
  unchanged. ``NwsrfsRun.forcings`` retains its existing keys.
* Make SNOW-17 optional in ``NwsrfsRun``. To model precipitation as rain,
  omit all ``type == 'snow'`` parameters except ``alat``, which remains
  required for each zone by forcing adjustments and PET calculation. Also
  omit ``ptps`` columns and ``area_elev*`` CSV files. This interim solution
  uses the combined SAC-Snow wrapper with dummy snow parameters, zero initial
  snow storage, and zero PTPS; monthly PTPS adjustments are disabled.
  Separating the SNOW-17 and SAC-SMA Fortran wrappers remains future work.
* Add supplied-ordinate unit hydrographs to ``NwsrfsRun``, alongside gamma
  hydrographs. Select the method through ``type == 'uh'`` parameter rows:
  ``unit_shape`` selects gamma, while consecutive ``uh_0``, ``uh_1``, ...
  parameters select supplied ordinates. Ambiguous or incomplete definitions
  raise an error.
* Support one shared unit hydrograph across multiple SAC-Snow zones, as well
  as one hydrograph per zone. Shared routing uses area-weighted runoff and
  the combined zone area. Individual ``zone_area`` parameters are still
  required for every SAC-Snow zone.
* When SNOW-17 is enabled, calculate the fraction of precipitation falling
  as snow (PTPS) with ``RSnwElev`` when it is not supplied in every forcing
  file. This requires
  one ``area_elev*`` CSV and the zone parameters ``pxtemp``, ``talr``, and
  snow-model ``elev``. Calculated PTPS is regenerated after parameter updates
  and is not subjected to monthly PTPS forcing adjustments. Supplying both
  complete PTPS inputs and an area-elevation CSV raises an ambiguity error.
* Validate required parameters by model and zone, reporting missing or
  duplicate entries and aligning arrays with the corresponding zones or
  upstream reaches. Disabled forcing adjustments no longer require their
  monthly limit parameters.
* Make ``update_pars()`` preserve the existing model if validation or model
  setup fails. Updates change existing parameter values while retaining
  metadata; missing replacement values retain the previous value. Unknown,
  duplicate, or missing parameter names are rejected.
* Fix routing-only initialization without local forcing files. These runs use
  upstream-flow timestamps and ignore existing forcing files; precipitation
  typing is not required. Daily and instantaneous observations are optional. The
  ``fa_factors``, ``forcings_climo``, and ``peadj_table`` diagnostics return
  ``None``. Consumptive use requires local forcings for PET and is rejected
  in routing-only configurations.
* Make daily observation CSVs optional for all simulation configurations,
  matching optional instantaneous observations. Omitted observation sources
  are represented by ``None``. ``adjustq()`` skips daily-mean correction when
  daily observations are absent and uses simulation alone when both observation
  sources are absent.
* Match forcing files to SAC-SMA zones and upstream-flow files to Lag-K
  reaches by name rather than position. Require ``map_mm`` and ``mat_degc``
  in every local forcing file. Upstream timestamps must be unique,
  increasing, contain at least two rows, and agree across reaches and with
  local forcing timestamps when local flow is modeled.

Updating simulation calls
^^^^^^^^^^^^^^^^^^^^^^^^^

Use ``NwsrfsRun.uh_pars`` instead of ``NwsrfsRun.gammauh_pars`` to access
the selected hydrograph's parameters. ``uh``, ``return_uh()``, and
``return_sf()`` now use the selected hydrograph method. With a shared
hydrograph, hydrograph and routed-flow outputs have one column for the shared
parameter set; SAC-Snow runoff and states retain their individual zone columns.

Rename input files if needed so that each ``forcing_por_<zone>.csv`` matches
a SAC-SMA parameter zone and each ``upflow_<reach>.csv`` matches a Lag-K
parameter reach. Missing, extra, or mismatched files now raise an error.

See :class:`~nwsrfspy.simulation.NwsrfsRun` for the input-file conventions.

Bundled examples
~~~~~~~~~~~~~~~~

* Add six calibrated datasets to ``NwsrfsRun.load_example()`` alongside
  ``NRKW1`` and ``SFLN2``:

  * ``DSBT2``: One zone at a 3-hour timestep, with SNOW-17 disabled and a
    supplied-ordinate unit hydrograph.
  * ``FSSO3``: One zone at a 6-hour timestep, with PTPS calculated from
    temperature and an area-elevation distribution, and a gamma hydrograph.
  * ``SAKW1``: Two zones at a 6-hour timestep, with PTPS calculated from
    zone-specific temperatures and area-elevation distributions, separate
    gamma hydrographs, and Lag-K routing of upstream flow from WCHW1.
  * ``SNAI1``: A routing-only configuration at a 6-hour timestep, with Lag-K
    routing of upstream flow from SHYI1 followed by CHANLOSS. No local
    forcing files are required.
  * ``WCHW1``: Two zones at a 6-hour timestep sharing one gamma hydrograph.
  * ``WGCM8``: Two zones at a 6-hour timestep sharing one supplied-ordinate
    hydrograph.

Model wrappers
~~~~~~~~~~~~~~

* Add ``OrdinatesUhPars`` and ``OrdinatesUh`` for routing runoff through
  supplied unit hydrograph ordinates in cfs/in. Support multiple zones,
  trailing NaN padding for shorter hydrographs, and timestep conversion
  through ``return_uh()``. Validation checks nonnegative ordinates and a
  hydrograph volume equivalent to one inch of runoff, within 0.1 inch.
* Standardize timestep validation on whole-hour divisors of a day:
  1, 2, 3, 4, 6, 8, 12, and 24 hours. ``FA`` supports only the subdaily
  choices (1 through 12 hours); ``Consuse`` requires daily inputs.
  Because local-flow ``NwsrfsRun`` configurations use ``FA``, they also
  require a supported subdaily timestep, even with forcing adjustments off.
* Fix Lag-K routing to use the selected timestep instead of hardcoded
  six-hour timing. Correct pure-lag routing when attenuation is zero, expand
  storage and carryover capacity for long lags and short runs, and prevent
  negative intermediate flows during quarter-step attenuation calculations.
* Reject fractional, boolean, or unsupported unit hydrograph timesteps
  instead of silently truncating them. Pass integer values such as ``6``
  rather than floats such as ``6.0``. Hydrograph output indexes express
  elapsed hours as integers.
* Fix premature truncation of gamma hydrographs whose initial ordinates
  fall below the numerical cutoff before the peak. Preserve leading zeros
  and apply early termination only on the receding tail. Determine
  hydrograph duration from the last nonzero ordinate, and expand the scale
  search when needed for longer requested durations while retaining the
  existing search interval when it is sufficient. The correction is in the
  underlying Fortran routines.
* Validate minimum input lengths before model execution: SAC-Snow requires
  at least 365 days of samples at the selected timestep, and CONSUSE requires
  at least 365 daily samples for return-flow storage spin-up. Shorter inputs
  raise ``ValueError`` before reaching the compiled routines.
* Fix invalid-timestamp checks in SAC-Snow, routing, forcing-adjustment,
  precipitation-typing, and consumptive-use wrappers to raise ``ValueError``
  rather than failing on misspelled exception names. Also fix the ``FAPars``
  check for insufficient monthly coverage when climatology is not supplied.
* Allow negative SAC-SMA ``SIDE`` values by excluding that parameter from
  the general nonnegative-parameter check.
* Add DataFrame accessors for inspecting input tables: ``FA.peadj_table``,
  ``Consuse.peadj_table``, ``Chanloss.adj_table``, and
  ``RSnwElev.area_elev_table``.
* Add ``SacSnow.adc_table`` to inspect areal snow-cover depletion curves.
  Invert ``swe/ai = a * AESC**b + (1 - a) * AESC**c`` at SWE index values
  from 0 to 1 in increments of 0.1, where ``ai = min(SWE_max, si)``.
  Fix the first and last AESC rows to exactly 0.05 and 1.0. Columns use a
  MultiIndex with ``Areal Exent of Snow Cover (AESC)`` at level 0 and zone
  names, or ``aesc_1``, ``aesc_2``, ..., at level 1.
* Add ``Lagk.lagk_table`` to inspect lag and K lookup tables as a dictionary
  keyed by reach name, or integer position when names are not supplied.
  Each DataFrame contains 11 streamflow-indexed rows in cfs and ``lag`` and
  ``k`` columns in hours. Evaluate ``a * (Q - d)**2 + b * Q + c`` using
  normalized flow from 0 to 1, clip results to [0, 1], and scale them to
  each reach's configured lag and K limits.

Performance evaluation
~~~~~~~~~~~~~~~~~~~~~~

* Add ``rolling_mode="chronological"`` for ``Groupings.groups("rolling")`` and
  ``Evaluation.evaluate("rolling")``, selecting original records in actual
  trailing calendar-day windows. Seasonal rolling remains the default.

* Add ``nwsrfspy.performance`` with ``Metric``, ``Groupings``, and ``Evaluation``.
  ``Metric(observed, simulated)`` provides error, bias, correlation, agreement,
  NSE, KGE, volumetric, Liu mean, and least-squares combined efficiency metrics
  through snake_case methods.
  ``gof()`` returns a pandas Series with the 29-metric summary.
  ``npbias()`` computes ``1 - abs(pbias) / 100``. It rounds PBIAS to one decimal
  before normalization by default. Use ``dec=None`` to disable rounding.
* Pair metric inputs by position, including pandas Series, and always remove
  pairs containing NaN. Use sample standard deviations (``ddof=1``), reject
  infinite inputs, and return NaN for undefined metrics. ``r2()`` uses squared
  Pearson correlation. This also updates ``br2()`` and the ``R2``/``bR2`` entries
  in ``gof()`` from their previous NSE-based definitions.
* Default ``Evaluation.evaluate()`` metrics to ``pbias``, ``nse``, ``r2``, and
  ``kge``, in that order.
* Add ``period_of_record``, ``water_year``, ``month``, ``month_day``, ``rolling``,
  and ``flow_quantile`` groupings. Water years run October–September and use
  the ending year as their label. Month and calendar-date groups pool records
  across years and are ordered October–September.
* Add ``date_slice=("04-01", "09-30")`` to ``Groupings.groups()`` and
  ``Evaluation.evaluate()`` for recurring seasonal selection. Combine it with
  ``period_of_record`` to pool selected pairs or ``water_year`` for annual
  metrics. Bounds are inclusive, support leap days and December–January wraps,
  and preserve water-year boundaries and empty years. Persistence (``cp``) is
  unavailable when a date slice is supplied.
* Define rolling groups as backward seasonal windows, including the anchor
  date, pooling raw flow pairs across all years before computing metrics.
  ``window_days=15`` at October 1 covers September 17–October 1 inclusive.
  Daily seasonal groups use a 365-day calendar that excludes February 29;
  other groupings retain leap days. Windows wrap across calendar boundaries.
* Group flow by observed non-exceedance percentiles, with default bands
  ``q0-q50``, ``q50-q80``, ``q80-q90``, ``q90-q95``, and ``q95-q100``.
  Customize percentile boundaries with ``quantiles``. Thresholds use all
  nonmissing observations; shared boundary values enter the lower band.
  Ties stay together, and empty bands remain in the output.
* Make ``Evaluation.evaluate()`` always return a DataFrame, with one row per
  group, valid-pair count ``n``, and requested metric columns. Non-quantile
  groups include ``mean_observed`` and ``mean_simulated`` from the valid pairs.
  Quantile groups instead include ``quantile_min`` and ``quantile_max`` for
  the observed-flow thresholds defining each band. ``metric_options`` accepts
  per-metric settings. Persistence (``cp``) is rejected for discontinuous
  seasonal and flow-quantile groups.
* Connect runs through ``NwsrfsRun.evaluation()`` or ``Evaluation.from_run()``.
  Daily comparisons use daily means from complete simulation windows, with half
  weight at midnight endpoints and full weight at interior samples for subdaily
  grids containing midnight samples. Grids without midnight samples use calendar-day
  arithmetic means; 24-hour values are used directly. Instantaneous comparisons
  use direct nearest matching, with a configurable ``tolerance`` defaulting to
  15 minutes.
  AdjustQ targets always exclude simulation values and use the simulation
  timestamps as an explicit grid, including offsets from midnight.
* Retain unmatched observations as NaN on the evaluation grid. Expose a copy
  of just the paired columns through ``evaluation.data``. Evaluators are
  snapshots; create a new one after changing model parameters or inputs.
* Add ``Evaluation.paired_summary()`` for actual monthly or water-year means,
  valid-pair counts, coverage, and bias. Add ``monthly_climatology()`` to
  average coverage-eligible actual months with equal weight.
* Add ``Evaluation.cumulative_volume()`` for paired daily and cumulative
  discharge volumes, signed error, and coverage. Totals are missing on
  missing days and resume with the next complete day.

.. code-block:: python

   evaluation = run.evaluation(observations="daily_flow")
   pairs = evaluation.data
   results = evaluation.evaluate(grouping="water_year", metrics=["nse", "kge"])

   adjusted = run.evaluation(
       observations="adjustq", adjustq_options={"tolerance": "20min"},
   )
   by_flow = adjusted.evaluate(grouping="flow_quantile", metrics=["npbias"])

See :doc:`performance` for usage and :doc:`performance_references` for the
metric publications.

AdjustQ
~~~~~~~

* Accept datetime-indexed Series and DataFrames for all three flow inputs.
  Remove observation CSV and autocalibration-directory path inputs; these now
  raise ``TypeError``. Any combination of daily observations, instantaneous
  observations, and simulation can be supplied. Inputs are copied; DataFrames
  use their first column, while Series names are arbitrary.
* Support timesteps of 1, 2, 3, 4, 6, 8, 12, and 24 hours. Infer the timestep
  from simulation or an explicit grid. Require ``dt_hours`` when neither is
  provided; supplying it with ``grid`` or ``nwsrfs_sim`` raises ``ValueError``,
  even when it matches the inferred spacing.
* Accept an explicit ``grid`` when simulation is omitted. Use its exact extent
  and alignment, including offsets from midnight. Require at least two unique,
  increasing timestamps with regular supported spacing and a timezone matching
  the observations. Supplying both ``grid`` and ``nwsrfs_sim`` is invalid.
* Without an explicit grid, build a regular output grid covering all supplied
  source periods, including complete daily-observation dates. Retain missing
  output values as NaN and warn when gaps remain. Simulation is used only
  within its supplied coverage.
* Share nearest-timestamp sampling with evaluation through
  ``_utils._nearest_flow()``. Expose ``tolerance="15min"`` on ``AdjustQ`` and
  ``NwsrfsRun.adjustq()``. Tolerance is inclusive, ties favor the earlier
  observation, and zero tolerance requires exact timestamps. AdjustQ continues
  to treat matched zero flows as unavailable; direct instantaneous evaluation
  retains them. Neither path searches for a farther value when the nearest
  observation is missing.
* Make gap interpolation and blending timestep-aware. Fall back to difference
  interpolation when endpoint ratios are unsuitable, and preserve observed
  endpoints during gap adjustment. Setting ``blend=0`` disables gap adjustment.
* Correct subdaily flows to observed daily means using the selected timestep
  and grid alignment. At 24 hours, assign available daily observations directly.
  Setting ``max_iterations=0`` disables daily correction.

Updating existing calls
^^^^^^^^^^^^^^^^^^^^^^^

The input arguments are now named ``daily_flow``, ``inst_flow``, and
``nwsrfs_sim``. Update calls using the former ``daily_flow_path``,
``inst_flow_path``, or ``ac_run_path`` keyword names. Pass pandas Series or
DataFrames instead of paths. Use
``NwsrfsRun.adjustq()`` for a loaded run, or read files into pandas first.

Positional calls retain the same input order. If you used the interim
``ac_run`` keyword during development, replace it with ``nwsrfs_sim`` as well.

Supply ``dt_hours`` explicitly only when neither simulation nor a grid is
supplied, for example:

.. code-block:: python

   from nwsrfspy.adjustq import AdjustQ

   model = AdjustQ(daily_flow=daily_df, inst_flow=inst_df, dt_hours=6)
   flow = model.adjustq

   # Infer the timestep from a simulation Series.
   flow = AdjustQ(inst_flow=run.inst_flow, nwsrfs_sim=run.sim).adjustq

   # Use the simulation timestamps without its flow values.
   observed = AdjustQ(
       daily_flow=run.daily_flow, inst_flow=run.inst_flow, grid=run.sim.index,
   ).adjustq

``AdjustQ.load_example()`` remains available; it loads the bundled files
internally before supplying pandas inputs to the constructor.

Inputs and parameters are validated before calculation. Supplied sources need
at least two rows with valid, unique, increasing timestamps and nonnegative
numeric flows. Missing observation values are allowed; simulation must be
finite and regularly spaced. Fractional or boolean values are rejected for
``blend`` and ``max_iterations`` instead of being silently converted to integers.

``inst_mean_q_merge()`` is deprecated. Use :attr:`~nwsrfspy.adjustq.AdjustQ.adjustq`
for cached output or :meth:`~nwsrfspy.adjustq.AdjustQ.adjustq_calc` to recalculate.

Output coverage and adjusted values may differ from earlier versions,
particularly near source boundaries and missing observations. Output can now
extend beyond simulation coverage when no explicit grid is supplied and
observations cover a longer period;
simulation endpoint values are not carried into those extra timestamps.
Handle NaN values when downstream processing requires uninterrupted flow.
See
:class:`~nwsrfspy.adjustq.AdjustQ` for input formats, parameter descriptions,
and examples.

Testing
~~~~~~~

* Add metric regression fixtures, plus grouping, quantile-boundary,
  missing-pair, and run-alignment checks.
  Cover Series/DataFrame combinations, rejected path inputs, explicit output
  grids, timestep exclusivity, and configurable instantaneous sampling.
* Expand regression coverage for AdjustQ input validation, source combinations,
  timestep handling, gap filling, daily-volume correction, and output boundaries.
* Exercise all eight bundled simulation configurations, including multi-zone
  precipitation typing and zone alignment, shared hydrographs, routing-only
  channel losses, and parameter updates and rollback after failed setup.
* Add direct wrapper tests for invalid shapes, lengths, values, and incompatible
  inputs; supplied FA climatology; CONSUSE diversion limits and return-flow
  storage; CHANLOSS seasonal interpolation and flow limits; and diagnostic
  tables and state outputs. Check gamma hydrograph shapes against independent
  probability densities, including delayed peaks and duration-based scale
  selection, alongside existing numerical baselines.
