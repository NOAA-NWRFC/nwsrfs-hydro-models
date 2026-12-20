# Developer tooling

Helpers for maintaining the R package. Not part of the package or the CRAN
build.

## Python support

We aim to support CPython versions receiving bug fixes or security updates
when compatible dependencies and compiled wheels are available. We recommend
Python 3.14 for new installations.

The package requires Python 3.11 or newer. CI and wheel builds cover Python
3.11–3.15 on Linux, macOS, and Windows. Pixi provides matching environments:

```bash
pixi run -e py311 test-py
pixi run -e py312 test-py
pixi run -e py313 test-py
pixi run -e py314 test-py
pixi run -e py315 test-py
```

When changing support, keep `nwsrfspy/pyproject.toml`, `nwsrfspy/meson.build`,
`pixi.toml`, the Python test and wheel workflows, and installation docs aligned.
The package metadata has no Python upper bound; add newer versions to CI and
wheel builds after validating dependency and compiler compatibility.

### Local Python wheel builds

Clean shared Fortran build artifacts before building a wheel directly. R builds
can leave `.mod` files in `model_source/` that a different Fortran compiler cannot
read. The `install-py` tasks already perform this cleanup.

```bash
pixi run clean-py-src-artifacts
pixi run python -m pip wheel ./nwsrfspy --no-build-isolation --no-deps --wheel-dir /tmp/nwsrfs-wheels
```

On macOS, if Meson's compiler check fails and the linker reports an unknown
`arm64e.x1` architecture in SDK `.tbd` files, the selected SDK is newer than the
Pixi linker supports. Select a compatible installed SDK for the command. For
example, this SDK works with the current local toolchain:

```bash
SDKROOT=/Library/Developer/CommandLineTools/SDKs/MacOSX26.5.sdk pixi run python -m pip wheel ./nwsrfspy --no-build-isolation --no-deps --wheel-dir /tmp/nwsrfs-wheels
```

Use an SDK path present on your machine; this override does not change the
system-wide Command Line Tools selection.

## R development environment

R is not managed by pixi. Install and switch R versions with
[rig](https://github.com/r-lib/rig):

    rig list             # installed versions
    rig add release      # install the current release
    rig default 4.6      # pick the default R

Two one time prerequisites:

1. CRAN's Fortran toolchain, which R's Makeconf expects at `/opt/gfortran`. On macOS, install it with:

       curl -fLO https://mac.r-project.org/tools/gfortran-14.2-universal.pkg
       sudo installer -pkg gfortran-14.2-universal.pkg -target /

2. The R development packages (`devtools`, `ggplot2`, `knitr`, `pkgdown`,
   `quarto`, `roxygen2`, `testthat`), managed declaratively by
   [rv](https://github.com/A2-ai/rv) via `nwsrfsr/rproject.toml` and locked in
   `nwsrfsr/rv.lock`:

       cd nwsrfsr && rv sync

`rproject.toml` points to Posit Package Manager
(`https://packagemanager.posit.co/cran/latest`), which serves precompiled
binaries for macOS, Windows, and major Linux distros, so `rv sync` installs in
seconds without compiling from source. `nwsrfsr/.Rprofile` activates the
project library under `nwsrfsr/rv/library/` whenever R starts in `nwsrfsr/`.
The pixi R tasks (`pixi run test-r` and friends) use the system R and this `rv`
library; only the Python/docs toolchain comes from conda-forge.

## Cross-package test suite

- `dev/test-cross-package.R` holds the R vs Python comparisons that used to
  live in the R package test suite (two strict simulation baselines, two
  adjustq baselines), plus the argument matrix described below. Run with
  `pixi run test-cross` (installs both packages first). These only make sense
  in the monorepo, so they are not part of the CRAN package tests.
- `dev/regenerate-adjustq-baselines.py` regenerates
  `nwsrfspy/nwsrfspy/data/Adjustq_check/*.csv` from the current Python
  build (`pixi run 'python dev/regenerate-adjustq-baselines.py'`).
- `dev/python-sim-matrix.py` generates the Python side of the argument matrix
  into a temporary directory. `test-cross-package.R` invokes it; there is no
  need to run it by hand.

### The argument matrix

The strict baselines only ever called `load_example()` with default arguments.
That is how the R package came to accept `forcing_adj` and ignore it: every
default-argument comparison still passed, while `forcing_adj = FALSE` returned
the adjusted simulation and differed from Python by 6 percent.

The matrix varies each non-default argument on its own, plus one case with all
of them at once, for both sites: twelve cases, and the two parameter tables. It
compares against live Python rather than committed CSVs, since twelve full 43
year runs would be about 12 MB of baselines. `dev/python-sim-matrix.py` owns the
case list and emits `cases.csv`, which the R side reads and drives from, so the
two languages cannot disagree about what is covered.

The comparison is normalized (total absolute difference over total flow) so one
threshold covers both sites and every case. Cases currently land near 1e-8
against a 1e-6 threshold. For scale, the `forcing_adj` defect the matrix was
written to catch scores 6.8e-2.

## `check-local.sh` — CRAN-style instrumented checks in Docker

Runs the two fast instrumented checks from
`.github/workflows/cran-instrumented.yml` locally, so the problem classes that
only appear on CRAN's Linux builds are caught before pushing:

```bash
dev/check-local.sh          # lto, then bounds
dev/check-local.sh lto      # LTO only  (~2-4 min)
dev/check-local.sh bounds   # -fcheck=all only  (~4-6 min)
```

- **lto** — `R CMD INSTALL --use-LTO`; fails on `-Wlto-type-mismatch`
  (inconsistent Fortran `COMMON` layouts / call signatures).
- **bounds** — `R CMD check` with `-fcheck=all`; a runtime out-of-bounds array
  access aborts with a precise `file:line`.

Requires Docker (Desktop or OrbStack) running. Uses `rocker/r-ver` pinned to
`--platform linux/amd64` so the toolchain matches CRAN; on Apple Silicon this
runs under emulation (first run pulls the image and installs `testthat`).

The slower **gcc-ASAN** and **valgrind** checks are intentionally left out — under
emulation they take 30-60 min and many hours. Run those in CI
(`cran-instrumented.yml`, `valgrind.yml`) or via r-hub.

### Why the bounds check does not compare against Python baselines

`check-local.sh` checks the tarball in isolation, so the R package's own
tests must be self-contained: none of them depend on the sibling
`nwsrfspy/` directory being present. The R vs Python comparisons live
outside the package, in `dev/test-cross-package.R` (see "Cross-package test
suite" above), and only run when invoked directly with `pixi run
test-cross`.

## Cross-platform floating-point reproducibility

Before 1.0.3 the simulation differed between macOS and Linux by up to a few
hundred cfs at individual flow peaks. A bit-level trace of every
transcendental call in the SAC/SNOW17 path found two causes:

1. Floating-point contraction, the dominant effect. Compilers may fuse
   `a*b+c` into a fused multiply-add with a single rounding. Whether they do
   varies by gfortran version (13 vs 14/16 decide differently) and by CPU
   (aarch64 fuses, baseline x86-64 cannot). The one-ulp differences are
   amplified by snow model thresholds and the spin-up loop into visibly
   different simulations.
2. libm rounding, the small residual. Apple libm and glibc differ by one ulp
   on some arguments of `powf` (SAC percolation, `sac1.f`), `expf`
   (`rout19.f`, `PACK19.f`) and double `pow` (ADC table setup). Most of these
   are absorbed by `int()` quantization; the survivors grow to only ~1e-4 mm
   of total channel inflow over a 43 year run.

The fix is `-ffp-contract=off` for all Fortran compiles. On Unix the package
`configure` script probes the compiler and substitutes the flag into a
generated `src/Makevars` (from `Makevars.in`); `Makevars.win` sets it directly
because Rtools is always gfortran. The Python package applies the same flag
through meson. With contraction off, results agree across macOS, Linux,
x86-64 and arm64 to within the libm residual, and the baseline CSVs
(regenerated once from the non-contracting build) match on every platform.

The R-vs-Python agreement carries a fixed residual worth knowing about. The
strict baseline tests in `dev/test-cross-package.R` compare the R simulation against
CSVs produced by the Python package, with total absolute tolerances of 2 cfs
(NRKW1) and 0.25 cfs (SFLN2) over the full 43 year runs. They currently sit
at about 1.9 and 0.235 cfs, identically on every platform. That 94-96% margin
is the genuine difference between the two wrapper layers around the shared
Fortran (R glue vs pandas time handling), not platform noise or flakiness, so
treat any movement in these totals as a real regression in one of the
wrappers.

Two traps to remember:

- The explicit rules in `Makevars.in` for the legacy `.f` files bypass R's
  implicit rule, so they must carry `$(PKG_FFLAGS)` themselves. Before the
  fix they dropped user FFLAGS entirely, which is why earlier `~/.R/Makevars`
  experiments with `-ffp-contract` appeared to have no effect (`exsnow19.f`
  is in the hot path).
- The flag must never appear literally in a shipped `PKG_FFLAGS`: R CMD check
  warns about any `-f*` flag there. The `@FPCONTRACT@` placeholder in
  `Makevars.in` is what the check sees, and the generated `src/Makevars` is
  excluded from the tarball by `.Rbuildignore` and removed by `cleanup`.

The configure indirection is the only mechanism that works. The seemingly
simpler alternatives all fail: a literal flag in `PKG_FFLAGS` draws the
"Non-portable flags" WARNING (verified; it blocks a CRAN submission);
overriding R's implicit `.f.o`/`.f90.o` rules from `Makevars` is silently
ignored because R prepends `Makevars` to the make invocation and `Makeconf`,
read afterwards, wins (verified: no implicit-rule compile received the flag);
and target-specific `foo.o: PKG_FFLAGS = ...` assignments are both
GNU-make-specific and explicitly linted by the same check. The last resort,
explicit rules for every one of the ~38 Fortran files, would work but is
longer than the configure script and silently loses the flag for any new
source file.

## Full CRAN platform matrix on demand — r-hub v2

rhub v2 runs on the R-Consortium runners from a locally built tarball, so the
monorepo stays intact (no need to move the R package to a repo root, which would
fork the shared `model_source` symlink). `dev/rhub-submit.sh` wraps the whole
flow: it assembles a clean package tree (symlinks materialized, `rv` and stale
artifacts stripped), runs `R CMD build`, and submits the tarball:

```bash
dev/rhub-submit.sh                # build + submit to the default set:
                                  #   gcc-asan clang-asan valgrind nold ubuntu-next
dev/rhub-submit.sh valgrind       # specific platforms
dev/rhub-submit.sh --list         # show all available platforms
dev/rhub-submit.sh --build-only   # just build the tarball, no submission
```

One-time setup:

```r
install.packages("rhub")
rhub::rc_new_token()   # email token; the submit email defaults to the
                       # DESCRIPTION maintainer, set RHUB_EMAIL to override
```

Results and the tarball become public on the `r-hub2` GitHub org; allow at least
five minutes between submissions. The script prompts before submitting for this
reason (pass `--yes` to skip).

## Minting DOIs with Zenodo and GitHub Releases

Repository-level Zenodo metadata lives in `.zenodo.json` at the repo root (authors,
ORCIDs, license, and links to the 2026 JAWRA article and sample calibration dataset).
Once the repository is linked in Zenodo, each published GitHub Release automatically
mints a versioned DOI and updates the concept DOI.

One-time link setup (requires GitHub org admin permissions for `NOAA-NWRFC`):

1. Sign in at <https://zenodo.org> with GitHub.
2. Open **GitHub** under account settings (<https://zenodo.org/account/settings/github/>),
   flip the toggle on for `NOAA-NWRFC/nwsrfs-hydro-models`, and click **Sync now**.
3. Publish a GitHub Release from a version tag (for example `v1.1.0`). Zenodo archives
   the release tarball using `.zenodo.json` and assigns a DOI; add the resulting
   concept DOI badge to `README.md` after the first archived release.
