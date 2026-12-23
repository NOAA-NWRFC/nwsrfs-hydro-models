# nwsrfsr 1.1.1

* Replace `as.Date(sprintf(...))` (`strptime`) calls in timestamp validation,
  daily aggregation, `adjustq()`, and plotting helpers with a vectorized integer
  Gregorian calendar helper (`.ymd_to_date()`). This speeds up `load_example()`,
  `nwsrfs_run()`, and low-level wrapper validation by ~8--12x on macOS and
  eliminates Windows `R CMD check` example timing notes.

# nwsrfsr 1.1.0

* **Breaking change (streamflow timing default):** `nwsrfs_run()` and
  `load_example()` (and therefore `adjustq_load_example(sim = TRUE)`) now
  default to `shift_sf = FALSE`, matching `nwsrfspy` 1.1.0. Set
  `shift_sf = TRUE` explicitly when reproducing historical NWRFC
  autocalibration timing conventions (which shift local UH flow forward one
  model timestep). `update_pars()` preserves whichever `shift_sf` value was
  configured on the run.
* Add multi-timestep support (`1`, `2`, `3`, `4`, `6`, `8`, `12`, and `24` hours;
  `1`--`12` hours for `fa_nwrfc()`) across `nwsrfs_run()`, `sac_snow()`, `uh()`,
  `lagk()`, `chanloss()`, `consuse()`, and `adjustq()`, including updated `Lag-K`
  Fortran routing routines (`pin7`, `pina7`, `flag7`, `fka7`, `lagk_run`),
  general subdaily-to-daily `consuse()` alignment, and direct `"nwsrfs_run"`
  simulation input to `adjustq()`.
* Add ordinate unit hydrograph (`uh_0`, `uh_1`, ...) and shared basin unit
  hydrograph routing in `uh()` and `nwsrfs_run()`, plus exported
  `uh_ordinates()` with S-hydrograph and monotone cubic Hermite (PCHIP)
  timestep resampling and updated `plot_uh()` support.
* Add four calibrated example basins to `load_example()` alongside `NRKW1` and
  `SFLN2`, matching `nwsrfspy` 1.1.0:
  - `DSBT2` (Sabana River near De Leon, TX; USGS 08099300): 1 zone at a 3-hour
    timestep, SNOW-17 disabled (`snow17_logic = FALSE`), supplied-ordinate UH.
  - `FSSO3` (Nehalem River at Foss, OR; USGS 14301000): 1 zone at a 6-hour
    timestep, `ptps` derived via `rsnwelev()` from `fsso3_area_elev`, gamma UH.
  - `WCHW1` (Sauk River above White Chuck River, WA; USGS 12186000): 2 zones at
    a 6-hour timestep sharing one gamma UH (`shared_uh_logic = TRUE`).
  - `WGCM8` (Middle Fork Flathead River near West Glacier, MT; USGS 12358500):
    2 zones at a 6-hour timestep sharing one supplied-ordinate UH
    (`shared_uh_logic = TRUE`).
* Make SNOW-17 optional in both `nwsrfs_run()` and low-level `sac_snow()` /
  `fa_nwrfc()` (matching `nwsrfspy` 1.1.0, interim solution for #25). Omit all
  `type == "snow"` parameters except `alat` (still required by `fa_nwrfc()` /
  `nwsrfs_run()` for PET calculation), along with `ptps` forcing columns and
  `area_elev*` CSV files, to model all precipitation as rain using dummy snow
  parameters, zero initial SWE, and zero `ptps` with monthly `"ptps"` forcing
  adjustments disabled. Exposes `snow17_logic` on `"nwsrfs_run"` objects,
  matches forcing and upflow filenames strictly to zone/reach names, requires
  `map_mm` and `mat_degc` in every local forcing file, verifies exact timestamp
  alignment between forcings and upflows, supports routing-only runs without
  forcing files (ignoring legacy forcing files), makes `flow_daily_*.csv`
  optional in `nwsrfs_run()` (returning `NULL` when omitted), supports `-999.0`
  default climatology bounds in `fa_nwrfc()`, and handles snowless runs cleanly
  in plotting helpers.
* Enforce minimum 365-day spin-up input lengths in `sac_snow()` (`365 * 24 / dt_hours`
  timesteps) and `consuse()` (`365` daily rows) before calling Fortran, align
  `nwsrfs_run()` `consuse()` daily averaging with Python's complete-day
  `utils._daily_mean()` convention (omitting trailing incomplete days rather
  than carrying the final flow sample forward), and preserve leading zeros on
  delayed-peak gamma unit hydrographs in `uh2p()` and shared Fortran `duamel.f`
  (matching `uh_optim.f90` / `uh2p_get_scale.f90`).
* Align `sim_to_daily()`, `flow_metrics(by = "quantile")`, and
  `plot_cumulative()` with `nwsrfspy` 1.1.0: count `spinup_years` from the
  original simulation start timestamp before omitting partial boundary days,
  use timestep-aware complete-day means (half-weighted shared midnight endpoints
  on midnight grids, unweighted `k`-sample means on phase-offset or
  period-average grids, direct dates for 24-hour series, and retained `NA` rows
  for complete days with missing interior samples), compute observed-flow
  quantile thresholds (type 7, ties to lower band) from all nonmissing
  observations before dropping missing simulations, and retain visible `NA`
  gaps with common-sample multi-run pairing in `plot_cumulative()`.
* Integrate `area_elev*.csv` precipitation typing via `rsnwelev()` into
  `nwsrfs_run()` and `update_pars()` (`ptps_logic`, `area_elev_logic`,
  `area_elev`), automatically excluding `ptps` from `fa_nwrfc()` adjustments
  without requiring `ptps_lower_*` / `ptps_upper_*` limit rows when `ptps` is
  derived via `rsnwelev()`.
* Add parameter lookup tables (`uh`, `area_elev`, `peadj_table`,
  `consuse_peadj_table`, `chanloss_table`) and UH metadata (`uh_type`,
  `uh_zone_names`, `shared_uh_logic`) to `"nwsrfs_run"` objects, and strengthen
  input, timestamp, and parameter bounds validation across wrappers and
  `update_pars()` to match `nwsrfspy` 1.1.0.
* Add hydrological alignment, skill-metric, and `ggplot2` diagnostic utilities
  (`sim_to_daily()`, `flow_metrics()`, `plot.nwsrfs_run()`, `theme_nwsrfs()`,
  `plot_hydrograph()`, `plot_water_year()`, `plot_fdc()`, `plot_monthly_bias()`,
  `plot_cumulative()`, `plot_scatter()`, `plot_water_supply()`, `plot_states()`,
  `plot_runoff_regime()`, `plot_water_balance()`, `plot_forcing_adjust()`,
  `plot_uh()`, `plot_adc()`, and `plot_lagk()`).
* Add Quarto walkthrough vignette (`vignette("nwsrfsr")`) covering basin input
  and parameter setup, physical unit hydrograph and SNOW-17 depletion curves,
  climatological forcing adjustments, internal SNOW-17 and SAC-SMA state
  interpretation, daily gauge alignment and validation diagnostics, R native
  pipe (`|>`) workflows across high-level and low-level interfaces, channel
  losses, and consumptive use.
* Validate area-elevation curve dimensions, monotonic area/elevation values,
  and positive temperature lapse rates (`talr > 0`) in `rsnwelev()`, matching
  the Python `RSnwElevPars` checks.
* **Breaking change in `adjustq()`:** `dt_hours` is now required whenever
  `sim = NULL`, rather than defaulting silently to `6L`. Update direct
  observation-only calls to pass `dt_hours` explicitly, e.g.
  `adjustq(daily_flow = ..., inst_flow = ..., dt_hours = 6L)`. The bundled
  helper `adjustq_load_example(sim = FALSE)` continues to default to the NRKW1
  example's 6-hour timestep (`dt_hours = 6L`, overridable via `...`), matching
  Python's `AdjustQ.load_example(sim=False)`.
* Refactor `adjustq()` to match `nwsrfspy` 1.1.0:
  - Make `daily_flow`, `inst_flow`, and `sim` all optional (requiring at least
    one) and unify all seven non-empty combinations onto one calculation path.
  - Accept `date` (`Date` or midnight `POSIXct`) and `datetime` (`POSIXct`)
    columns alongside `year`/`month`/`day`[/`hour`] columns, enabling
    sub-hourly instantaneous observations for the 15-minute snapping window.
  - Validate supplied inputs strictly (at least two rows, valid unique strictly
    increasing timestamps, consistent timezones, real non-negative flows, finite
    simulation values, and midnight daily timestamps).
  - Build one regular output time axis covering the union of all supplied input
    periods (preserving simulation time-of-day alignment, or midnight without
    simulation), stop extrapolating simulation values beyond the simulation
    dates, retain `NA` rows instead of dropping them, and emit a single warning
    reporting the number of missing timesteps.
  - Preserve observed gap endpoints during both small-gap interpolation and
    large-gap blending, require valid simulation support across gaps before
    adjusting, guard against non-finite ratios (falling back to difference
    interpolation when simulated flow is zero), directly assign available daily
    observations at `dt_hours = 24L` when `max_iterations > 0`, detect exact
    midnight (`00:00:00`), and adjust complete phase-shifted calendar days even
    when other days are incomplete.

# nwsrfsr 1.0.4

* Fix `forcing_adj` being ignored by `load_example()` and `nwsrfs_run()`. The
  argument was accepted and stored on the returned object, but the model chain
  always called `fa_nwrfc()` with the calibrated adjustment parameters, so
  `forcing_adj = FALSE` returned the adjusted simulation. Python's
  `forcing_adj=False` changes the NRKW1 simulation by about 6 percent, which is
  why R and Python disagreed on the same call.
* `forcing_adj` now also accepts a character vector naming a subset of "map",
  "mat", "ptps" and "pet", matching the Python package. `fa_nwrfc()` and
  `fa_adj_nwrfc()` gained a corresponding `adjust` argument; `dry_run = TRUE`
  is unchanged and remains shorthand for adjusting nothing.
* Add `return_inst` to `load_example()`, `nwsrfs_run()` and `uh()`, matching
  Python. With `return_inst = FALSE` the unit hydrograph returns period average
  flow, the mean of each timestep and the one after it with the final value
  carried forward, computed before the `shift_sf` shift and before Lag-K
  routing is added. Default TRUE, which is the previous behaviour.
* Drop the `n_clmods` bookkeeping row from the `pars` table carried on an
  "nwsrfs_run" object, so it matches the Python parameter table row for row.
  `chanloss()` now infers the module count from the `cl_factor_##` rows when
  that row is absent, and still honours it when present.

# nwsrfsr 1.0.3

* Fix a segfault (`memory not mapped`) reached by the `rsnwelev()` example on
  the CRAN gcc build. The example passed zero-length `talr`/`pxtemp` vectors to
  the Fortran routine, which reads them as `dimension(n_hrus)`, causing an
  out-of-bounds read. `rsnwelev()` now selects one parameter value per forcing
  zone and raises a clear R error when `elev`, `talr` or `pxtemp` are missing,
  and the example supplies the required parameters.
* Fix uninitialised-memory reads reported by valgrind in the Lag/K routines.
  `pin7`/`fka7` compared an uninitialised dimension string (setup calls were
  disabled in the wrapper port) and `flag7` read unwritten slots of its scratch
  array; all three are now initialised. Model output is unchanged.
* Fix two `-Wlto-type-mismatch` warnings reported by the CRAN LTO and gcc-ASAN
  builds. The SNOW-17 `/SNUP19/` common block left its first member `MFC`
  implicitly typed (INTEGER) in `aesc19` while it is REAL elsewhere, and
  `/SNCO19/` carried an extra trailing `TAPREV` member in `zero19` that the
  other units do not (in this port `TAPREV` is a subroutine argument, not a
  common member). Both are now declared consistently. Model output is unchanged.
* Declare the `umemst` dummy array as assumed-size (`IARRAY(*)`) instead of the
  legacy `IARRAY(1)`, which made a `gfortran -fcheck=all` build abort with a
  spurious out-of-bounds error on the first real write. This lets the package
  run under Fortran runtime bounds checking. Model output is unchanged.
* Disable floating-point expression contraction so simulation results agree
  across platforms. Compilers may fuse `a*b+c` into a single-rounding fused
  multiply-add, and whether they do varies by compiler version and CPU; in this
  iterated single-precision model chain the one-ulp differences are amplified
  by snow model thresholds into visibly different simulations (macOS/arm64 vs
  Linux/x86-64 differed by up to a few hundred cfs at individual flow peaks
  over a 43 year run). A new `configure` script probes the Fortran compiler
  for `-ffp-contract=off` and applies it via a generated `src/Makevars`
  (`Makevars.win` sets it directly since Rtools is always gfortran). With
  contraction off, results agree across macOS, Linux, x86-64 and arm64 to
  within libm rounding, which totals ~1e-4 mm of runoff over four decades.
  Model output changes very slightly on platforms that previously contracted.

# nwsrfsr 1.0.2

* Fix installation failure under parallel make (`make -j`) by declaring the
  missing Fortran module dependencies (`sorting.o: types.o` and
  `sac_snow.o: utilities.o`) in `src/Makevars` and `src/Makevars.win`.

# nwsrfsr 1.0.0

* Initial CRAN release
* Low-level Fortran wrappers: sac_snow(), uh(), lagk(), chanloss(), consuse(), fa_nwrfc()
* High-level orchestration: nwsrfs_run(), load_example(), update_pars()
* AdjustQ preprocessing: adjustq(), adjustq_load_example()
* Bundled example data for NRKW1 and SFLN2 stations
