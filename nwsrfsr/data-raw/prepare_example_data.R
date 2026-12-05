# %%
# Prepare bundled example datasets from Python package CSVs
# Stations: NRKW1, SFLN2, DSBT2, FSSO3, WCHW1, WGCM8 (plus SFLN2 area_elev_curve)
# Run from repo root: Rscript nwsrfsr/data-raw/prepare_example_data.R

py_data = file.path("nwsrfs_py", "nwsrfs_py", "data")
r_data = file.path("nwsrfsr", "data")

save_dataset = function(name, obj) {
  assign(name, obj)
  save(list = name, file = file.path(r_data, paste0(name, ".rda")), compress = "xz")
}

prepare_station = function(lid, results_dir, zones, upflow_reaches = NULL, area_elev_file = NULL) {
  st_dir = file.path(py_data, lid)
  prefix = tolower(lid)

  pars = read.csv(file.path(st_dir, results_dir, "pars_optimal.csv"), stringsAsFactors = FALSE)
  save_dataset(paste0(prefix, "_pars"), pars)

  forcing = lapply(zones, \(z) read.csv(file.path(st_dir, paste0("forcing_por_", z, ".csv"))))
  names(forcing) = zones
  save_dataset(paste0(prefix, "_forcing"), forcing)

  if (!is.null(upflow_reaches)) {
    upflow = lapply(upflow_reaches, \(r) read.csv(file.path(st_dir, paste0("upflow_", r, ".csv"))))
    names(upflow) = upflow_reaches
    save_dataset(paste0(prefix, "_upflow"), upflow)
  }

  daily_flow = read.csv(file.path(st_dir, paste0("flow_daily_", lid, ".csv")), stringsAsFactors = FALSE)
  save_dataset(paste0(prefix, "_daily_flow"), daily_flow)

  inst_flow = read.csv(
    file.path(st_dir, paste0("flow_instantaneous_", lid, ".csv")),
    stringsAsFactors = FALSE
  )
  save_dataset(paste0(prefix, "_inst_flow"), inst_flow)

  if (!is.null(area_elev_file)) {
    ae = read.csv(
      file.path(st_dir, area_elev_file),
      check.names = FALSE,
      stringsAsFactors = FALSE
    )
    names(ae)[1L] = "quantile"
    save_dataset(paste0(prefix, "_area_elev"), ae)
  }

  cat(lid, "data saved\n")
}

# %%
# --- Existing stations ---
prepare_station(
  lid = "NRKW1",
  results_dir = "results_por_02",
  zones = c("NRKW1-1", "NRKW1-2"),
  upflow_reaches = c("MFNW1", "NFNW1", "NSSW1")
)

prepare_station(
  lid = "SFLN2",
  results_dir = "results_por_01",
  zones = c("SFLN2-1", "SFLN2-2", "SFLN2-CU")
)

# %%
# --- New v1.1.0 stations ---
prepare_station(
  lid = "DSBT2",
  results_dir = "results_por_01",
  zones = "DSBT2-1"
)

prepare_station(
  lid = "FSSO3",
  results_dir = "results_por_01",
  zones = "FSSO3-1",
  area_elev_file = "area_elevation_FSSO3.csv"
)

prepare_station(
  lid = "WCHW1",
  results_dir = "results_por_01",
  zones = c("WCHW1-1", "WCHW1-2")
)

prepare_station(
  lid = "WGCM8",
  results_dir = "results_por_01",
  zones = c("WGCM8-1", "WGCM8-2")
)

# %%
# --- Area-elevation curve for SFLN2 (used by rsnwelev example) ---
# col1 = cumulative area quantile, subsequent cols = elevation per zone (ft)
area_elev_curve = read.csv(
  file.path("nwsrfsr", "data-raw", "area_elev_curve.csv"),
  check.names = FALSE,
  stringsAsFactors = FALSE
)
save_dataset("area_elev_curve", area_elev_curve)

cat("area_elev_curve data saved\n")
cat("Done.\n")
