# nwsrfsr parity checklist for v1.1.0

This handoff covers the remaining R work for [issue #46](https://github.com/NOAA-NWRFC/nwsrfs-hydro-models/issues/46).
The comparison used commit `654e803`. If working on another branch, check that
the Python reference includes these changes before interpreting test failures.

| Python commit | Behavior to match |
|---|---|
| `e3c5dd5` | General simulations use `shift_sf=False`. Historical NWRFC comparisons explicitly enable the shift. |
| `76dde14` | Run-based evaluation and time-based plots omit the first water year by default. Raw simulation outputs retain all timesteps. |
| `654e803` | PBIAS uses full precision by default, as R already does. |

**Release goal** — Given the same inputs and timing convention, both packages
should score the same dated pairs and produce equivalent metrics. Start with
the timing decision, then fix daily aggregation and the spin-up cutoff together.
Keep the work in R and the cross-package tests. No shared Fortran changes are
expected. Additional metrics, plot types, model accessors, and bundled examples
can wait until after v1.1.0.

## 1. Resolve the streamflow timing default

The NWRFC autocalibration convention shifts local unit hydrograph output forward
one model timestep. This is independent of the water years excluded from scoring.

- [ ] **Confirm the compatibility decision with the R maintainer.** The recommended
  general default is `shift_sf = FALSE`. R currently uses `TRUE`, and the original
  issue asks to preserve defaults. If accepted, update `nwsrfs_run()`,
  `load_example()`, and `.run_model_chain()` in [nwsrfs-run.R](../nwsrfsr/R/nwsrfs-run.R).
  Verify that `update_pars()` preserves the selected setting. Update roxygen and
  [NEWS.md](../nwsrfsr/NEWS.md) with the explicit `TRUE` setting for existing NWRFC
  workflows. If deferred, document the different defaults and specify both
  packages' arguments in all comparisons.
- [ ] Pin `shift_sf = TRUE` for the NRKW1 and SFLN2 historical
  `optimal_6hr_inst.csv` tests. Continue comparing SFLN2 through the last midnight
  because the historical CONS_USE calculation averaged the final incomplete day.
  Retain separate live checks for the trailing hours.
- [ ] Audit implicit R defaults in [test-cross-package.R](test-cross-package.R).
  [python-v110-parity.py](python-v110-parity.py) explicitly enables the shift.
  Even cases labeled `default` in [python-sim-matrix.py](python-sim-matrix.py)
  explicitly pass `True`. Test omitted arguments separately from both explicit
  settings, including period-average local flow.
- [ ] Check [adjustq_load_example()](../nwsrfsr/R/adjustq.R) with `sim = TRUE`.
  It calls `load_example("NRKW1")` and inherits the R default. If that changes,
  extend [python-adjustq-parity.py](python-adjustq-parity.py) to export
  `nrkw1_model_default.adjustq` separately for the unshifted end-to-end test.
  Keep the existing shifted `nrkw1_py_sim.csv` and `nrkw1_w_sim.csv` together
  for the identical-input AdjustQ test.

**Quick check** — Run from an updated R installation. With the full evaluation
period, DSBT2 should yield 9,130 valid pairs in both cases. NSE should be about
0.364494 unshifted and 0.442252 shifted. Choose timing from the calibration
convention, regardless of which score is higher.

```r
library(nwsrfsr)
for (shift in c(FALSE, TRUE)) {
  run = load_example("DSBT2", shift_sf = shift)
  scores = flow_metrics(run, spinup_years = 0L)
  print(data.frame(shift_sf = shift, n = scores$n, NSE = scores$NSE))
}
```

## 2. Fix daily aggregation and spin-up boundaries together

Work in [plots.R](../nwsrfsr/R/plots.R), especially `.period_avg_daily()` and
`sim_to_daily()`. Reference Python's `_daily_mean()` and `_after_spinup()` in
[_utils.py](../nwsrfspy/nwsrfspy/_utils.py). The R CONS_USE path already
implements complete-day averaging. Preserve its model behavior.

- [ ] Determine the first water year from the **original simulation start**
  before dropping partial days or missing values. A water year starts October 1
  and is labeled by its ending year. Keep years at or above the initial label
  plus `spinup_years`. Preserve the default of `1L` and allow `0L`.
- [ ] Use the run timestep and timestamps to identify complete windows. Check
  outlet, local, and routed flows. Keep period-average inputs separate from
  instantaneous flows. LAG-K output is instantaneous even when local output
  is period-averaged.
- [ ] Preserve the numeric-vector interface. Its documented timestamp input
  currently requires only year, month, and day. Document and test how missing
  hour information is handled when a grid cannot be inferred unambiguously.
- [ ] Omit incomplete boundary windows. Retain a complete day's timestamp with
  `NA` when a required value is missing. Avoid dropping those rows globally in
  `sim_to_daily()` before downstream grouping and plotting.

Use these regression cases with spin-up disabled unless indicated.

| Input | Expected daily result |
|---|---|
| Six-hour instantaneous values 0, 10, 20, 30, 80 from midnight to midnight | 25 cfs. Half-weight each midnight and divide the weighted sum by four. |
| Six-hour values 10 through 80 in steps of 10 at 03, 09, 15, 21 over two days | 25 and 65 cfs. Average each complete calendar day. |
| Three 24-hour values 10, 30, 50 | 10, 30, 50 cfs. Preserve the final day. |
| Complete six-hour grid with one missing interior value | Keep the affected date with a missing mean. |
| DSBT2 starts at noon on 2000-09-30 | Omit the partial day. With either zero or one year excluded, retain 2000-10-01. With two excluded, start on 2001-10-01. |

The DSBT2 case catches an extra year of data loss if the spin-up cutoff is
calculated from the first complete day. Also test a partial day with a valid
observation, a missing first daily mean, leap day, and an empty retained period.

## 3. Align grouping and missing-data handling

Use [performance.py](../nwsrfspy/nwsrfspy/performance.py) as the reference for
`Groupings.groups()` and `Evaluation.cumulative_volume()`.

- [ ] In `flow_metrics(by = "quantile")`, apply period and observation-source
  filters first. Compute linear percentiles (R type 7) at 0, 50, 80, 90, 95,
  and 100 using all nonmissing observations. Assign ties to the lower band.
  Then use valid observed/simulated pairs within each band for counts and scores.
  Test repeated thresholds, empty bands, and missing simulations. For example,
  observations 1, 2, 3, 4, 5 with a missing simulation at 5 must still give
  a median threshold of 3.
- [ ] In `plot_cumulative()`, retain missing dates as visible gaps. Accumulate
  both volumes only on paired days and resume from the previous total after
  a gap. Verify signed error as simulated minus observed, with consistent
  volume units. Test both flow and error panels, including multiple runs with
  different missing dates. Ensure the observed curve represents the same
  sample as the simulated curves it is compared with.

## 4. Verify the release candidate

- [ ] Add small deterministic cases to [test-plots.R](../nwsrfsr/tests/testthat/test-plots.R).
  Compare calculated values and plot data, including gap positions.
- [ ] Extend [test-cross-package.R](test-cross-package.R) to compare daily
  pairs and grouped scores against live Python. Check dates, missingness, group
  labels, and valid counts exactly before comparing floating-point values.
  Use identical input pairs to isolate metric formulas from simulation noise.
- [ ] Exercise NRKW1, SFLN2, DSBT2, FSSO3, WCHW1, and WGCM8 with matched timing.
  Compare overall, monthly, water-year, and observed-flow quantile results for
  NSE, KGE 2009, Pearson correlation, PBIAS, RMSE, and MAE. Use unrounded
  `Evaluation.evaluate()` results. Document tolerances per metric and compare
  undefined values explicitly.

Run from the repository root after regenerating any changed roxygen documentation.

```bash
(cd nwsrfsr && Rscript -e 'roxygen2::roxygenize()')
pixi run test-r
pixi run test-cross
pixi run check-r
```

Record the tested commits, the timing decision, and any outstanding differences
in issue #46. Keep cross-package checks in `dev/` so CRAN tests remain independent
of the Python installation.
