#' nwsrfsr: NWS River Forecast System Hydrologic Models
#'
#' R interface to NWSRFS Fortran hydrologic models used operationally by NOAA's
#' National Weather Service River Forecast Centers. Includes SAC-SMA soil moisture
#' accounting, SNOW-17 snow accumulation/ablation, gamma unit hydrograph routing,
#' Lag-K channel routing, channel loss/gain, and consumptive use modules.
#'
#' @section Low-level model wrappers:
#' Individual model components callable via Fortran interface:
#' [sac_snow()], [uh()], [uh_ordinates()], [rsnwelev()], [lagk()], [chanloss()], [consuse()], [fa_nwrfc()]
#'
#' @section High-level orchestration:
#' [nwsrfs_run()] reads NWRFC autocalibration directories and runs the full
#' model chain. [load_example()] provides bundled example data for six
#' calibrated basins (`DSBT2`, `FSSO3`, `NRKW1`, `SFLN2`, `WCHW1`, and `WGCM8`).
#'
#' @section AdjustQ preprocessing:
#' [adjustq()] replicates the CHPS FEWS AdjustQ tool for creating upstream
#' flow timeseries from observed and simulated data.
#'
#' @name nwsrfsr
#' @useDynLib nwsrfsr
"_PACKAGE"

utils::globalVariables(c(
  "dsbt2_pars",
  "dsbt2_forcing",
  "dsbt2_daily_flow",
  "dsbt2_inst_flow",
  "fsso3_pars",
  "fsso3_forcing",
  "fsso3_area_elev",
  "fsso3_daily_flow",
  "fsso3_inst_flow",
  "nrkw1_pars",
  "nrkw1_forcing",
  "nrkw1_upflow",
  "nrkw1_daily_flow",
  "nrkw1_inst_flow",
  "sfln2_pars",
  "sfln2_forcing",
  "sfln2_daily_flow",
  "sfln2_inst_flow",
  "wchw1_pars",
  "wchw1_forcing",
  "wchw1_daily_flow",
  "wchw1_inst_flow",
  "wgcm8_pars",
  "wgcm8_forcing",
  "wgcm8_daily_flow",
  "wgcm8_inst_flow"
))
