## Submission

* This is version 1.1.1, a feature and housekeeping release updating
  version 1.0.3 on CRAN (incorporating the unreleased 1.0.4 and 1.1.0 changes
  plus a vectorized calendar-date parsing optimization in 1.1.1).

## Changes in this version

* **Calendar-date parsing optimization (1.1.1):** Replaced `as.Date(sprintf(...))`
  (`strptime`) calls in timestamp validation, daily aggregation, `adjustq()`, and
  plotting helpers with a vectorized integer Gregorian calendar conversion,
  reducing full-record simulation and check times by roughly an order of
  magnitude (particularly on Windows).

* **Multi-timestep and routing support:** Generalized `nwsrfs_run()`,
  `sac_snow()`, `uh()`, `lagk()`, `chanloss()`, `consuse()`, and `adjustq()`
  across 1, 2, 3, 4, 6, 8, 12, and 24-hour timesteps (1–12 hours for
  `fa_nwrfc()`). Added unit hydrographs with supplied ordinates (`uh_0`, `uh_1`, ...),
  shared multi-zone unit hydrographs, `uh_ordinates()` resampling, optional
  SNOW-17 (rain-only) runs, routing-only runs, and integrated `rsnwelev()`
  precipitation typing from area-elevation curves.
* **Forcing-adjustment and simulation fixes (from unreleased 1.0.4):** Fixed
  `forcing_adj` being ignored by `load_example()` and `nwsrfs_run()`, added
  subset character-vector `forcing_adj` and `return_inst`, and dropped the
  `n_clmods` bookkeeping row from `pars`.
* **Fortran updates:** Updated Lag-K routines (`pin7.f`, `pina7.f`, `flag7.f`,
  `fka7.f`, `lagk_run.f90`) for multi-timestep routing, expanded carryover/table
  capacity, and zero attenuation pass-through; updated gamma unit hydrograph
  routines (`duamel.f`, `uh_optim.f90`, `uh2p_get_scale.f90`) to preserve
  leading zeros on delayed peak hydrographs and guard against premature
  truncation before the peak. No changes to `configure`, `cleanup`, or the
  `Makevars` build flags.
* **AdjustQ refactor:** Made `daily_flow`, `inst_flow`, and `sim` optional
  (requiring at least one), added `Date`/`POSIXct` input column support,
  strengthened input validation, and aligned output grid construction and
  gap-filling with the companion Python package (`nwsrfspy` 1.1.0).
* **Diagnostics, vignette, and examples:** Added `sim_to_daily()`,
  `flow_metrics()`, `plot.nwsrfs_run()`, and `ggplot2` hydrological diagnostic
  plots (with `ggplot2` in `Suggests`), a Quarto introductory vignette
  (`vignettes/nwsrfsr.qmd`, with `knitr` and `quarto` in `Suggests`), and four
  additional calibrated example basins (`DSBT2`, `FSSO3`, `WCHW1`, `WGCM8`)
  alongside `NRKW1` and `SFLN2`.
* **Breaking changes:** `nwsrfs_run()` and `load_example()` now default to
  `shift_sf = FALSE` (matching `nwsrfspy` 1.1.0; set `shift_sf = TRUE` for the
  historical NWRFC autocalibration timing shift), and direct calls to
  `adjustq()` with `sim = NULL` now require `dt_hours` explicitly.

## R CMD check results

0 errors | 0 warnings | 0 notes (see platform and size notes below)

* Checked locally with `R CMD check --as-cran` on macOS Tahoe 26.5
  (R 4.6.2, `aarch64-apple-darwin23`, `gfortran 14.2.0`): 0 errors, 0 notes;
  all 639 `testthat` assertions (`11s`), examples (including `--run-donttest`,
  all `< 0.6s`), URL checks, and Quarto vignette rebuilds pass. The only local
  finding is the missing `checkbashisms` script on macOS (`configure` and
  `cleanup` are unchanged POSIX `sh` scripts and pass cleanly on Linux).
* Checked on `win-builder.r-project.org` (Windows Server 2022 `x86_64-w64-mingw32`,
  GCC/GFortran 14.3.0) with both `R-devel` (`2026-12-21 r91136 ucrt`: examples
  `29s`, tests `51s`, vignette `16s`) and `R-release` (`4.6.2 ucrt`: examples
  `32s`, tests `49s`, vignette `18s`): **`Status: OK`** (`0 errors | 0 warnings
  | 0 notes` on both).
* Checked on GitHub Actions across `ubuntu-latest` (R-devel, R-release,
  R-oldrel-1, plus non-executable `GNU_STACK` and parallel `make -j` Fortran
  module-ordering checks), `macos-latest` (R-release), and `windows-latest`
  (R-release), as well as CRAN-style instrumented checks (`R CMD INSTALL
  --use-LTO` with zero `-Wlto-type-mismatch` warnings, `gfortran -fcheck=all`,
  `gcc-asan`, and Valgrind `CRAN memtest`).
* Installed package size is 6.3 Mb (`data` 4.1 Mb, `doc` 1.5 Mb; source tarball
  4.6 Mb). The `data` directory contains `xz`-compressed multi-decade forcing,
  parameter, and gauge datasets for six calibrated operational basins covering
  all supported model configurations (3-hour rain-only ordinate UH, `rsnwelev`,
  multi-reach Lag-K, channel loss/consumptive use, and shared gamma/ordinate
  UHs); `doc` contains the rendered Quarto walkthrough vignette with diagnostic
  figures.

## Downstream dependencies

There are currently no downstream dependencies for this package on CRAN.

## Previous submissions

* Version 1.0.3 fixed the memory issues found by the additional CRAN checks
  (r-devel gcc and valgrind) on version 1.0.2: a segfault (`memory not mapped`)
  from an example that passed zero-length parameter vectors to a Fortran routine
  which read past the end of the arrays, and conditional jumps on uninitialised
  values in the Lag/K routines (`pin7`, `flag7`, `fka7`) from setup calls that
  were disabled when the legacy code was ported to a standalone wrapper. A
  GitHub CI build with valgrind was added to catch similar issues before
  submission. That version also added the `configure` script, which probes
  whether the Fortran compiler accepts `-ffp-contract=off` and generates
  `src/Makevars` from `src/Makevars.in` with the result.
* Version 1.0.2 declared the missing Fortran module dependencies explicitly in
  `src/Makevars` and `src/Makevars.win` to fix a parallel-make (`make -j`)
  install failure on the CRAN build machines, and added a CI step that installs
  under a parallel make so this cannot regress.
* The initial submission (1.0.0) credited every contributor whose code is included
  in the package with `ctb` roles and the copyright holders as `cph` (NOAA for
  USG-authored legacy code, Battelle Memorial Institute for the PNNL-authored
  wrapper). A file-by-file breakdown with upstream license notices is in
  `inst/COPYRIGHTS`. All included code in the package is Apache-2 compatible.
