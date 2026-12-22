# %%
# --- NRKW1 example data ---

#' NRKW1 optimal parameters
#'
#' Optimal parameters from NWRFC autocalibration for Nooksack River at
#' North Cedarville, WA (USGS-12210700). 2-zone SAC-SMA/SNOW17/UH model
#' with 3-reach Lag-K routing (6 hour timestep).
#'
#' @format A data.frame with 5 columns:
#' \describe{
#'   \item{p_name}{Unique parameter identifier}
#'   \item{name}{Parameter name}
#'   \item{type}{Model type (sac, snow, uh, fa, lagk)}
#'   \item{zone}{Zone or upstream reach name}
#'   \item{value}{Parameter value}
#' }
#' @name nrkw1_pars
"nrkw1_pars"

#' NRKW1 forcing data
#'
#' 6-hour forcing data for Nooksack River at North Cedarville (NRKW1),
#' 2 zones, period of record.
#'
#' @format A named list of 2 data.frames (NRKW1-1, NRKW1-2), each with columns:
#' \describe{
#'   \item{year,month,day,hour}{Datetime columns}
#'   \item{map_mm}{Mean areal precipitation (mm)}
#'   \item{mat_degc}{Mean areal temperature (deg C)}
#'   \item{ptps}{Fraction of precipitation as snow}
#' }
#' @name nrkw1_forcing
"nrkw1_forcing"

#' NRKW1 upstream flow data
#'
#' 6-hour upstream flow timeseries for 3 upstream reaches (MFNW1, NFNW1, NSSW1)
#' routed via Lag-K to Nooksack River at North Cedarville.
#'
#' @format A named list of 3 data.frames, each with columns:
#' \describe{
#'   \item{year,month,day,hour}{Datetime columns}
#'   \item{flow_cfs}{Streamflow (cfs)}
#' }
#' @name nrkw1_upflow
"nrkw1_upflow"

#' NRKW1 observed daily flow
#'
#' Daily average observed streamflow at NRKW1.
#'
#' @format A data.frame with columns:
#' \describe{
#'   \item{year,month,day}{Date columns}
#'   \item{flow_cfs}{Daily average streamflow (cfs)}
#'   \item{Source}{Data source identifier}
#' }
#' @name nrkw1_daily_flow
"nrkw1_daily_flow"

#' NRKW1 observed instantaneous flow
#'
#' Instantaneous (6-hour) observed streamflow at NRKW1.
#'
#' @format A data.frame with columns:
#' \describe{
#'   \item{year,month,day,hour}{Datetime columns}
#'   \item{flow_cfs}{Instantaneous streamflow (cfs)}
#'   \item{Source}{Data source identifier}
#' }
#' @name nrkw1_inst_flow
"nrkw1_inst_flow"

# %%
# --- SFLN2 example data ---

#' SFLN2 optimal parameters
#'
#' Optimal parameters from NWRFC autocalibration for Salmon Falls Creek
#' NR San Jacinto NV (USGS-13105000). 2-zone SAC-SMA/SNOW17/UH model
#' with chanloss and consuse (6 hour timestep).
#'
#' @format A data.frame with 5 columns:
#' \describe{
#'   \item{p_name}{Unique parameter identifier}
#'   \item{name}{Parameter name}
#'   \item{type}{Model type (sac, snow, uh, fa, chanloss, consuse)}
#'   \item{zone}{Zone name}
#'   \item{value}{Parameter value}
#' }
#' @name sfln2_pars
"sfln2_pars"

#' SFLN2 forcing data
#'
#' 6-hour forcing data for Salmon Falls Creek (SFLN2), 2 zones plus
#' a consumptive use zone, period of record.
#'
#' @format A named list of 3 data.frames (SFLN2-1, SFLN2-2, SFLN2-CU),
#' each with columns:
#' \describe{
#'   \item{year,month,day,hour}{Datetime columns}
#'   \item{map_mm}{Mean areal precipitation (mm)}
#'   \item{mat_degc}{Mean areal temperature (deg C)}
#'   \item{ptps}{Fraction of precipitation as snow}
#' }
#' @name sfln2_forcing
"sfln2_forcing"

#' SFLN2 observed daily flow
#'
#' Daily average observed streamflow at SFLN2.
#'
#' @format A data.frame with columns:
#' \describe{
#'   \item{year,month,day}{Date columns}
#'   \item{flow_cfs}{Daily average streamflow (cfs)}
#'   \item{Source}{Data source identifier}
#' }
#' @name sfln2_daily_flow
"sfln2_daily_flow"

#' SFLN2 observed instantaneous flow
#'
#' Instantaneous (6-hour) observed streamflow at SFLN2.
#'
#' @format A data.frame with columns:
#' \describe{
#'   \item{year,month,day,hour}{Datetime columns}
#'   \item{flow_cfs}{Instantaneous streamflow (cfs)}
#'   \item{Source}{Data source identifier}
#' }
#' @name sfln2_inst_flow
"sfln2_inst_flow"

# %%
# --- Area-elevation curve (used by rsnwelev) ---

#' Area-elevation curve for the zones of SFLN2
#'
#' A dataset containing the percent area covered at a complete range of
#' elevations for the two zones of Salmon Falls Creek (SFLN2). Used as
#' input to [rsnwelev()].
#'
#' @format A data.frame with 21 rows and 3 columns:
#' \describe{
#'   \item{quantile}{Cumulative area fraction of the basin below the reference elevation}
#'   \item{SFLN2-1}{Reference elevations for zone 1 (ft)}
#'   \item{SFLN2-2}{Reference elevations for zone 2 (ft)}
#' }
#' @name area_elev_curve
"area_elev_curve"

# %%
# --- DSBT2 example data ---

#' DSBT2 optimal parameters
#'
#' Optimal parameters from NWRFC autocalibration for Sabana River near De Leon,
#' TX (USGS-08099300). 1-zone SAC-SMA + supplied-ordinate UH model at a 3-hour
#' timestep with SNOW-17 disabled (`snow17_logic = FALSE`). Bundled FA
#' parameters leave forcings unchanged.
#'
#' @format A data.frame with 5 columns:
#' \describe{
#'   \item{p_name}{Unique parameter identifier}
#'   \item{name}{Parameter name}
#'   \item{type}{Model type (`sac`, `snow` (`alat` only), `uh`, `fa`, `fa_limit`)}
#'   \item{zone}{Zone name}
#'   \item{value}{Parameter value}
#' }
#' @name dsbt2_pars
"dsbt2_pars"

#' DSBT2 forcing data
#'
#' 3-hour forcing data for Sabana River near De Leon, TX (DSBT2), 1 zone,
#' period of record (without `ptps` since SNOW-17 is disabled).
#'
#' @format A named list of 1 data.frame (`DSBT2-1`) with columns:
#' \describe{
#'   \item{year,month,day,hour}{Datetime columns}
#'   \item{map_mm}{Mean areal precipitation (mm)}
#'   \item{mat_degc}{Mean areal temperature (deg C)}
#' }
#' @name dsbt2_forcing
"dsbt2_forcing"

#' DSBT2 observed daily flow
#'
#' Daily average observed streamflow at DSBT2 (USGS-08099300).
#'
#' @format A data.frame with columns:
#' \describe{
#'   \item{year,month,day}{Date columns}
#'   \item{flow_cfs}{Daily average streamflow (cfs)}
#'   \item{Source}{Data source identifier}
#' }
#' @name dsbt2_daily_flow
"dsbt2_daily_flow"

#' DSBT2 observed instantaneous flow
#'
#' Instantaneous (3-hour) observed streamflow at DSBT2 (USGS-08099300).
#'
#' @format A data.frame with columns:
#' \describe{
#'   \item{year,month,day,hour}{Datetime columns}
#'   \item{flow_cfs}{Instantaneous streamflow (cfs)}
#'   \item{Source}{Data source identifier}
#' }
#' @name dsbt2_inst_flow
"dsbt2_inst_flow"

# %%
# --- FSSO3 example data ---

#' FSSO3 optimal parameters
#'
#' Optimal parameters from NWRFC autocalibration for Nehalem River at Foss, OR
#' (USGS-14301000). 1-zone RSnwElev + SAC-SMA/SNOW-17 + gamma UH model at a
#' 6-hour timestep, deriving `ptps` from temperature and [fsso3_area_elev].
#'
#' @format A data.frame with 5 columns:
#' \describe{
#'   \item{p_name}{Unique parameter identifier}
#'   \item{name}{Parameter name}
#'   \item{type}{Model type (`sac`, `snow`, `rsnwelev`, `uh`, `fa`, `fa_limit`, `chanloss`)}
#'   \item{zone}{Zone name}
#'   \item{value}{Parameter value}
#' }
#' @name fsso3_pars
"fsso3_pars"

#' FSSO3 forcing data
#'
#' 6-hour forcing data for Nehalem River at Foss, OR (FSSO3), 1 zone, period of
#' record (without `ptps`, which is derived via [rsnwelev()] from
#' [fsso3_area_elev]).
#'
#' @format A named list of 1 data.frame (`FSSO3-1`) with columns:
#' \describe{
#'   \item{year,month,day,hour}{Datetime columns}
#'   \item{map_mm}{Mean areal precipitation (mm)}
#'   \item{mat_degc}{Mean areal temperature (deg C)}
#' }
#' @name fsso3_forcing
"fsso3_forcing"

#' FSSO3 area-elevation curve
#'
#' Basin area-elevation distribution for Nehalem River at Foss, OR (`FSSO3-1`),
#' used by [rsnwelev()] to compute `ptps` from air temperature.
#'
#' @format A data.frame with 21 rows and 2 columns:
#' \describe{
#'   \item{quantile}{Cumulative area fraction below the reference elevation}
#'   \item{FSSO3-1}{Reference elevation for zone `FSSO3-1` (m)}
#' }
#' @name fsso3_area_elev
"fsso3_area_elev"

#' FSSO3 observed daily flow
#'
#' Daily average observed streamflow at FSSO3 (USGS-14301000).
#'
#' @format A data.frame with columns:
#' \describe{
#'   \item{year,month,day}{Date columns}
#'   \item{flow_cfs}{Daily average streamflow (cfs)}
#'   \item{Source}{Data source identifier}
#' }
#' @name fsso3_daily_flow
"fsso3_daily_flow"

#' FSSO3 observed instantaneous flow
#'
#' Instantaneous (6-hour) observed streamflow at FSSO3 (USGS-14301000).
#'
#' @format A data.frame with columns:
#' \describe{
#'   \item{year,month,day,hour}{Datetime columns}
#'   \item{flow_cfs}{Instantaneous streamflow (cfs)}
#'   \item{Source}{Data source identifier}
#' }
#' @name fsso3_inst_flow
"fsso3_inst_flow"

# %%
# --- WCHW1 example data ---

#' WCHW1 optimal parameters
#'
#' Optimal parameters from NWRFC autocalibration for Sauk River above White
#' Chuck River, WA (USGS-12186000). 2-zone SAC-SMA/SNOW-17 model sharing one
#' gamma UH (`shared_uh_logic = TRUE`) at a 6-hour timestep.
#'
#' @format A data.frame with 5 columns:
#' \describe{
#'   \item{p_name}{Unique parameter identifier}
#'   \item{name}{Parameter name}
#'   \item{type}{Model type (`sac`, `snow`, `uh`, `fa`, `fa_limit`, `chanloss`)}
#'   \item{zone}{Zone name}
#'   \item{value}{Parameter value}
#' }
#' @name wchw1_pars
"wchw1_pars"

#' WCHW1 forcing data
#'
#' 6-hour forcing data for Sauk River above White Chuck River, WA (WCHW1),
#' 2 zones, period of record.
#'
#' @format A named list of 2 data.frames (`WCHW1-1`, `WCHW1-2`), each with columns:
#' \describe{
#'   \item{year,month,day,hour}{Datetime columns}
#'   \item{map_mm}{Mean areal precipitation (mm)}
#'   \item{mat_degc}{Mean areal temperature (deg C)}
#'   \item{ptps}{Fraction of precipitation as snow}
#' }
#' @name wchw1_forcing
"wchw1_forcing"

#' WCHW1 observed daily flow
#'
#' Daily average observed streamflow at WCHW1 (USGS-12186000).
#'
#' @format A data.frame with columns:
#' \describe{
#'   \item{year,month,day}{Date columns}
#'   \item{flow_cfs}{Daily average streamflow (cfs)}
#'   \item{Source}{Data source identifier}
#' }
#' @name wchw1_daily_flow
"wchw1_daily_flow"

#' WCHW1 observed instantaneous flow
#'
#' Instantaneous (6-hour) observed streamflow at WCHW1 (USGS-12186000).
#'
#' @format A data.frame with columns:
#' \describe{
#'   \item{year,month,day,hour}{Datetime columns}
#'   \item{flow_cfs}{Instantaneous streamflow (cfs)}
#'   \item{Source}{Data source identifier}
#' }
#' @name wchw1_inst_flow
"wchw1_inst_flow"

# %%
# --- WGCM8 example data ---

#' WGCM8 optimal parameters
#'
#' Optimal parameters from NWRFC autocalibration for Middle Fork Flathead River
#' near West Glacier, MT (USGS-12358500). 2-zone SAC-SMA/SNOW-17 model sharing
#' one supplied-ordinate UH (`shared_uh_logic = TRUE`) at a 6-hour timestep.
#'
#' @format A data.frame with 5 columns:
#' \describe{
#'   \item{p_name}{Unique parameter identifier}
#'   \item{name}{Parameter name}
#'   \item{type}{Model type (`sac`, `snow`, `uh`, `fa`, `fa_limit`, `chanloss`)}
#'   \item{zone}{Zone name}
#'   \item{value}{Parameter value}
#' }
#' @name wgcm8_pars
"wgcm8_pars"

#' WGCM8 forcing data
#'
#' 6-hour forcing data for Middle Fork Flathead River near West Glacier, MT
#' (WGCM8), 2 zones, period of record.
#'
#' @format A named list of 2 data.frames (`WGCM8-1`, `WGCM8-2`), each with columns:
#' \describe{
#'   \item{year,month,day,hour}{Datetime columns}
#'   \item{map_mm}{Mean areal precipitation (mm)}
#'   \item{mat_degc}{Mean areal temperature (deg C)}
#'   \item{ptps}{Fraction of precipitation as snow}
#' }
#' @name wgcm8_forcing
"wgcm8_forcing"

#' WGCM8 observed daily flow
#'
#' Daily average observed streamflow at WGCM8 (USGS-12358500).
#'
#' @format A data.frame with columns:
#' \describe{
#'   \item{year,month,day}{Date columns}
#'   \item{flow_cfs}{Daily average streamflow (cfs)}
#'   \item{Source}{Data source identifier}
#' }
#' @name wgcm8_daily_flow
"wgcm8_daily_flow"

#' WGCM8 observed instantaneous flow
#'
#' Instantaneous (6-hour) observed streamflow at WGCM8 (USGS-12358500).
#'
#' @format A data.frame with columns:
#' \describe{
#'   \item{year,month,day,hour}{Datetime columns}
#'   \item{flow_cfs}{Instantaneous streamflow (cfs)}
#'   \item{Source}{Data source identifier}
#' }
#' @name wgcm8_inst_flow
"wgcm8_inst_flow"
