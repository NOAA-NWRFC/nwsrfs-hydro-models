# nwsrfsr

<!-- badges: start -->
[![CRAN status](https://www.r-pkg.org/badges/version/nwsrfsr)](https://cran.r-project.org/package=nwsrfsr)
[![Test R Package](https://github.com/NOAA-NWRFC/nwsrfs-hydro-models/actions/workflows/test-r.yml/badge.svg)](https://github.com/NOAA-NWRFC/nwsrfs-hydro-models/actions/workflows/test-r.yml)
<!-- badges: end -->

R package interface to the NWSRFS (National Weather Service River Forecast System)
Fortran hydrologic models: SAC-SMA, SNOW-17, Unit Hydrograph, Lag-K, Chanloss, and Consuse.

Provides both [low-level Fortran wrappers](#running-individual-model-components) and a
[high-level orchestration layer](#quick-start) that reads NWRFC autocalibration
directories, auto-detects model components, and runs the full model chain. Also includes
[plotting and validation utilities](#plotting-and-validation-utilities) (`ggplot2`) and
an [AdjustQ module](#adjustq-preprocessing) for preprocessing upstream flow.

[Full documentation](https://noaa-nwrfc.github.io/nwsrfs-hydro-models/r/) | `vignette("nwsrfsr")`

## Installation

From [CRAN](https://cran.r-project.org/package=nwsrfsr):

```r
install.packages("nwsrfsr")
```

For development, using [pixi](https://pixi.prefix.dev/) to run the repo tasks:

```bash
pixi run install-r
```

R itself is a system install, not managed by pixi. See the
[top-level README](https://github.com/NOAA-NWRFC/nwsrfs-hydro-models#development-environment-for-compiling-from-source)
and `dev/README.md` for one-time setup.

Or the development version from R:

```r
# install.packages("devtools")
devtools::install_github("NOAA-NWRFC/nwsrfs-hydro-models", subdir = "nwsrfsr")
```

Or from a local clone:

```bash
R CMD INSTALL nwsrfsr
```

Installing from source requires `gfortran` for compiling the Fortran code.

## Quick Start

[`load_example()`](https://noaa-nwrfc.github.io/nwsrfs-hydro-models/r/reference/load_example.html)
runs the full model chain on bundled data and returns an `nwsrfs_run` object:

```r
library(nwsrfsr)

# NRKW1: Nooksack River — 2 SAC-SMA/SNOW-17 zones + 3 Lag-K upstream tribs
run = load_example("NRKW1")
print(run)
#> NWSRFS Model Run
#>   Zones:     NRKW1-1, NRKW1-2
#>   UH type:   gamma
#>   Timestep:  6 hours
#>   Length:    62820 timesteps
#>   Components:
#>     SAC-SMA/SNOW17/UH: TRUE
#>     SNOW-17:           TRUE
#>     RSnwElev (PTPS):   FALSE
#>     Lag-K:             TRUE
#>     Chanloss:          FALSE
#>     Consuse:           FALSE

# SFLN2: Salmon Falls Creek — 2 zones + CU zone, chanloss, consumptive use
run2 = load_example("SFLN2")
print(run2)
#> NWSRFS Model Run
#>   Zones:     SFLN2-1, SFLN2-2, SFLN2-CU
#>   UH type:   gamma
#>   Timestep:  6 hours
#>   Length:    62828 timesteps
#>   Components:
#>     SAC-SMA/SNOW17/UH: TRUE
#>     SNOW-17:           TRUE
#>     RSnwElev (PTPS):   FALSE
#>     Lag-K:             FALSE
#>     Chanloss:          TRUE
#>     Consuse:           TRUE
```

The `$sim` element is the simulated streamflow vector (cfs, at the model timestep):

```r
summary(run$sim)
#>    Min. 1st Qu.  Median    Mean 3rd Qu.    Max.
#>   561.2  1897.2  2898.7  3590.3  4312.9 49823.1

plot(run$sim, type = "l", ylab = "Flow (cfs)", main = "NRKW1 Simulated Flow")
```

You can also run from an NWRFC autocalibration directory on disk via
[`nwsrfs_run()`](https://noaa-nwrfc.github.io/nwsrfs-hydro-models/r/reference/nwsrfs_run.html):

```r
# Example, assuming you have downloaded the sample data: https://doi.org/10.5281/zenodo.18829935
run = nwsrfs_run("nwsrfs-ac-sample-runs/1zone/FSSO3")
```

Sample autocalibration data for 5 basins is available from the
[autocalibration repository](https://github.com/NOAA-NWRFC/nwsrfs-hydro-autocalibration)
and archived on [Zenodo (DOI: 10.5281/zenodo.18829935)](https://doi.org/10.5281/zenodo.18829935).

## Exploring Bundled Data

The package ships example data for six calibrated basins (see
[Bundled Datasets](#bundled-datasets)). The parameter tables have columns
`p_name` (unique ID), `name`, `type` (model component), `zone`, and `value`:

```r
head(nrkw1_pars)
#>            p_name      name type  zone       value
#> 1   init_co_MFNW1   init_co lagk MFNW1 247.4027145
#> 2   init_if_MFNW1   init_if lagk MFNW1 111.5698487
#> 3   init_of_MFNW1   init_of lagk MFNW1 391.9661841
#> 4 init_stor_MFNW1 init_stor lagk MFNW1 113.7500227
#> 5    ktbl_a_MFNW1    ktbl_a lagk MFNW1  -0.7160900
#> 6    ktbl_b_MFNW1    ktbl_b lagk MFNW1  -0.1514212
```

Forcing data is a named list of data.frames, one per zone, with 6-hour timesteps
(3-hour for `DSBT2`):

```r
names(nrkw1_forcing)
#> [1] "NRKW1-1" "NRKW1-2"

head(nrkw1_forcing[["NRKW1-1"]])
#>   year month day hour map_mm mat_degc ptps
#> 1 1979    10   1    0      0    9.278    0
#> 2 1979    10   1    6      0   12.759    0
#> 3 1979    10   1   12      0   17.602    0
#> 4 1979    10   1   18      0   10.296    0
#> 5 1979    10   2    0      0    7.491    0
#> 6 1979    10   2    6      0   10.907    0
```

Upstream flow data (`NRKW1`) is a named list of data.frames for each Lag-K reach:

```r
names(nrkw1_upflow)
#> [1] "MFNW1" "NFNW1" "NSSW1"

head(nrkw1_upflow[["MFNW1"]])
#>   year month day hour flow_cfs
#> 1 1979    10   1    0 209.3404
#> 2 1979    10   1    6 209.3404
#> 3 1979    10   1   12 202.4441
#> 4 1979    10   1   18 179.9215
#> 5 1979    10   2    0 181.8996
#> 6 1979    10   2    6 189.0886
```

## Running Individual Model Components

The model chain can be run step-by-step using the low-level wrappers. This follows
the same sequence the high-level
[`load_example()`](https://noaa-nwrfc.github.io/nwsrfs-hydro-models/r/reference/load_example.html)
uses internally: FA -> SAC-SMA/SNOW-17 -> UH -> Lag-K.

```r
library(nwsrfsr)
dt_hours = 6

# 1. Apply forcing adjustments (monthly climatological corrections + PET)
forcing_adj = fa_nwrfc(dt_hours, nrkw1_forcing, nrkw1_pars)
head(forcing_adj[["NRKW1-1"]])
#>   year month day hour map_mm  mat_degc ptps    pet_mm    etd_mm
#> 1 1979    10   1    0      0  8.063764    0 0.5458438 0.5108825
#> 2 1979    10   1    6      0 11.544764    0 0.5458438 0.5108825
#> 3 1979    10   1   12      0 16.387764    0 0.5458438 0.5108825
#> 4 1979    10   1   18      0  9.081764    0 0.5458438 0.5108825
#> 5 1979    10   2    0      0  6.275488    0 0.6351838 0.5918346
#> 6 1979    10   2    6      0  9.691488    0 0.6351838 0.5918346

# 2. SAC-SMA / SNOW-17 — returns total channel inflow (mm) per zone
tci = sac_snow(dt_hours, forcing_adj, nrkw1_pars)
dim(tci)
#> [1] 62820     2
head(tci)
#>           [,1]      [,2]
#> [1,] 0.2462325 0.9752563
#> [2,] 0.2488699 0.9984781
#> [3,] 0.2476989 0.9733128
#> [4,] 0.2465621 0.9494683
#> [5,] 0.2454517 0.9268678
#> [6,] 0.2443759 0.9054463

# 3. Unit Hydrograph routing — converts TCI to streamflow (cfs)
local_flow = uh(dt_hours, tci, nrkw1_pars,
                sum_zones = TRUE, start_of_timestep = FALSE)
head(local_flow)
#> [1] 485.2846 629.8530 661.1905 661.5767 653.3307 642.8175

# 4. Lag-K routing of upstream tributaries
lagk_flow = lagk(dt_hours, nrkw1_upflow, nrkw1_pars, sum_routes = TRUE)
head(lagk_flow)
#> [1] 887.7466 979.0988 672.8225 674.2631 635.2833 633.9531

# 5. Combine local + routed upstream flow
sim = local_flow + lagk_flow
head(sim)
#> [1] 1373.031 1608.952 1334.013 1335.840 1288.614 1276.771

# Equivalent pipeline using R's native pipe |> (naming dt_hours and pars)
local_piped =
  nrkw1_forcing |>
  fa_nwrfc(dt_hours = 6, pars = nrkw1_pars) |>
  sac_snow(dt_hours = 6, pars = nrkw1_pars) |>
  uh(dt_hours = 6, pars = nrkw1_pars, start_of_timestep = FALSE)
```

See the API reference for each function:
[`fa_nwrfc()`](https://noaa-nwrfc.github.io/nwsrfs-hydro-models/r/reference/fa_nwrfc.html),
[`sac_snow()`](https://noaa-nwrfc.github.io/nwsrfs-hydro-models/r/reference/sac_snow.html),
[`uh()`](https://noaa-nwrfc.github.io/nwsrfs-hydro-models/r/reference/uh.html),
[`lagk()`](https://noaa-nwrfc.github.io/nwsrfs-hydro-models/r/reference/lagk.html),
[`chanloss()`](https://noaa-nwrfc.github.io/nwsrfs-hydro-models/r/reference/chanloss.html),
[`consuse()`](https://noaa-nwrfc.github.io/nwsrfs-hydro-models/r/reference/consuse.html)

## Updating Parameters

[`update_pars()`](https://noaa-nwrfc.github.io/nwsrfs-hydro-models/r/reference/update_pars.html)
modifies parameters in an existing run and re-runs the model chain. Pass a data.frame
with `p_name` and `value` columns:

```r
run = load_example("NRKW1")

# See current uztwm (upper zone tension water max) values
nrkw1_pars[nrkw1_pars$name == "uztwm", ]
#>            p_name  name type    zone    value
#> 199 uztwm_NRKW1-1 uztwm  sac NRKW1-1 25.12025
#> 346 uztwm_NRKW1-2 uztwm  sac NRKW1-2 25.05820

# Update zone 1 uztwm and re-run
new_pars = data.frame(p_name = "uztwm_NRKW1-1", value = 120.0)
run2 = update_pars(run, new_pars)

mean(run$sim)   # 3590.3
mean(run2$sim)  # 3572.0

# High-level functions take the run object first for native |> pipelines
load_example("NRKW1") |>
  update_pars(data.frame(p_name = "uztwm_NRKW1-1", value = 120.0)) |>
  sim_to_daily(spinup_years = 1L) |>
  flow_metrics(source = "USGS_12210700")
```

## Plotting and Validation Utilities

When `ggplot2` is installed, `nwsrfsr` provides daily timestamp alignment,
goodness-of-fit tables (`NSE`, `logNSE`, `KGE`, `PBIAS`, `RMSE`, `MAE`), and
ready-made hydrological and validation diagnostics:

```r
run = load_example("NRKW1")

# Period-averaged daily discharge aligned with USGS gauges + skill metrics
daily = sim_to_daily(run, spinup_years = 1L)
flow_metrics(run, source = "USGS_12210700")
flow_metrics(run, by = "quantile", source = "USGS_12210700")

# Streamflow, regime, and validation plots (or use plot(run, type = ...))
plot_hydrograph(run, water_year = 2011, decompose = TRUE)
plot_water_year(run, log = TRUE)
plot_fdc(run, source = "USGS_12210700")
plot_monthly_bias(run, source = "USGS_12210700")
plot_water_supply(run, months = 4:9, source = "USGS_12210700")
plot_cumulative(run, type = "error")
plot_scatter(run, quantile_min = 0.95, source = "USGS_12210700")

# Parameter curves, forcing adjustments, internal states, and water balance
plot_uh(run)
plot_adc(run)
plot_lagk(run)
plot_forcing_adjust(run, zone = "NRKW1-2")
plot_states(run, water_year = 2011)
plot_runoff_regime(run, normalize = TRUE)
plot_water_balance(run, type = "budyko")
```

## AdjustQ Preprocessing

[AdjustQ](https://noaa-nwrfc.github.io/nwsrfs-hydro-models/r/reference/adjustq.html)
replicates the CHPS FEWS AdjustQ tool, creating upstream flow time series (at
`1`, `2`, `3`, `4`, `6`, `8`, `12`, or `24`-hour model timesteps) from any
non-empty combination of daily observations, instantaneous observations, and
simulation output. Inputs accept either `year`/`month`/`day`[/`hour`] columns
or `date` (`Date`) / `datetime` (`POSIXct`) columns.

The quickest way to run it is with
[`adjustq_load_example()`](https://noaa-nwrfc.github.io/nwsrfs-hydro-models/r/reference/adjustq_load_example.html),
which uses bundled NRKW1 data:

```r
# With simulation (runs load_example("NRKW1") internally; dt_hours inferred as 6L)
aq = adjustq_load_example(sim = TRUE)
head(aq)
#>              datetime flow_cfs
#> 1 1979-10-01 00:00:00 1052.927
#> 2 1979-10-01 06:00:00 1233.846
#> 3 1979-10-01 12:00:00 1023.005
#> 4 1979-10-01 18:00:00 1024.406
#> 5 1979-10-02 00:00:00 1015.121
#> 6 1979-10-02 06:00:00 1032.590

# Without simulation (observation-only merge; defaults to 6L for bundled NRKW1)
aq2 = adjustq_load_example(sim = FALSE)
```

To call [`adjustq()`](https://noaa-nwrfc.github.io/nwsrfs-hydro-models/r/reference/adjustq.html)
manually with your own data (supplying any non-empty subset of `daily_flow`,
`inst_flow`, and `sim` as an `nwsrfs_run` object or data.frame, and passing
`dt_hours` explicitly whenever `sim = NULL`):

```r
run = load_example("NRKW1")

result = adjustq(
  daily_flow = nrkw1_daily_flow,
  inst_flow = nrkw1_inst_flow,
  sim = run
)
```

## Bundled Datasets

| Object | Description |
|--------|-------------|
| [`dsbt2_pars`](https://noaa-nwrfc.github.io/nwsrfs-hydro-models/r/reference/dsbt2_pars.html), `dsbt2_forcing`, `dsbt2_daily_flow`, `dsbt2_inst_flow` | DSBT2 3-hour rain-only ordinate-UH example (1 zone) |
| [`fsso3_pars`](https://noaa-nwrfc.github.io/nwsrfs-hydro-models/r/reference/fsso3_pars.html), `fsso3_forcing`, `fsso3_area_elev`, `fsso3_daily_flow`, `fsso3_inst_flow` | FSSO3 6-hour `rsnwelev()` + gamma-UH example (1 zone) |
| [`nrkw1_pars`](https://noaa-nwrfc.github.io/nwsrfs-hydro-models/r/reference/nrkw1_pars.html), `nrkw1_forcing`, `nrkw1_upflow`, `nrkw1_daily_flow`, `nrkw1_inst_flow` | NRKW1 6-hour 2-zone + 3-reach Lag-K example |
| [`sfln2_pars`](https://noaa-nwrfc.github.io/nwsrfs-hydro-models/r/reference/sfln2_pars.html), `sfln2_forcing`, `sfln2_daily_flow`, `sfln2_inst_flow`, `area_elev_curve` | SFLN2 6-hour 2-zone + CU + Chanloss + Consuse example |
| [`wchw1_pars`](https://noaa-nwrfc.github.io/nwsrfs-hydro-models/r/reference/wchw1_pars.html), `wchw1_forcing`, `wchw1_daily_flow`, `wchw1_inst_flow` | WCHW1 6-hour 2-zone shared gamma-UH example |
| [`wgcm8_pars`](https://noaa-nwrfc.github.io/nwsrfs-hydro-models/r/reference/wgcm8_pars.html), `wgcm8_forcing`, `wgcm8_daily_flow`, `wgcm8_inst_flow` | WGCM8 6-hour 2-zone shared ordinate-UH example |

- **DSBT2** — Sabana River near De Leon, TX (USGS-08099300). 1-zone 3-hour
  SAC-SMA + supplied-ordinate UH model with SNOW-17 disabled.
- **FSSO3** — Nehalem River at Foss, OR (USGS-14301000). 1-zone 6-hour
  RSnwElev + SAC-SMA/SNOW-17 + gamma UH model deriving `ptps` from an
  area-elevation curve.
- **NRKW1** — Nooksack River at North Cedarville, WA (USGS-12210700). 2-zone
  6-hour SAC-SMA/SNOW-17/UH model with 3-reach Lag-K routing, no chanloss or
  consuse.
- **SFLN2** — Salmon Falls Creek NR San Jacinto, NV (USGS-13105000). 2-zone
  6-hour SAC-SMA/SNOW-17/UH model with chanloss and consumptive use, no
  upstream flow.
- **WCHW1** — Sauk River above White Chuck River, WA (USGS-12186000). 2-zone
  6-hour SAC-SMA/SNOW-17 model with a shared gamma UH.
- **WGCM8** — Middle Fork Flathead River near West Glacier, MT (USGS-12358500).
  2-zone 6-hour SAC-SMA/SNOW-17 model with a shared supplied-ordinate UH.

## Citation

```r
citation("nwsrfsr")
```

This includes the software citation and the published 2026 JAWRA paper reference.
Repository-level citation metadata is in [`CITATION.cff`](https://github.com/NOAA-NWRFC/nwsrfs-hydro-models/blob/main/CITATION.cff) (repo root).

## Testing & Building

```bash
pixi run test-r          # run R tests (testthat)
pixi run check-r         # R CMD check (no manual)
pixi run build-r         # build R source tarball
pixi run check-r-cran    # CRAN submission check on built tarball
```

Or from R:

```r
devtools::test("nwsrfsr")
```

## Documentation

[**Live documentation site**](https://noaa-nwrfc.github.io/nwsrfs-hydro-models/r/)

Build locally with pixi:

```bash
pixi run build-docs-r    # build pkgdown site
pixi run build-docs      # build all docs (Python + R)
```

Or from R, in a session started in `nwsrfsr/` (pkgdown comes from the `rv` library activated there):

```r
pkgdown::build_site(pkg = "nwsrfsr", install = FALSE, preview = FALSE)
```

## Legal

- Package license: [`LICENSE`](https://github.com/NOAA-NWRFC/nwsrfs-hydro-models/blob/main/LICENSE)
- Package notice: [`NOTICE`](https://github.com/NOAA-NWRFC/nwsrfs-hydro-models/blob/main/NOTICE)
