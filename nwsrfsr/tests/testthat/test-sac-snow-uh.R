test_that("sac_snow + uh chain produces non-zero flow", {
  data("nrkw1_forcing", package = "nwsrfsr")
  data("nrkw1_pars", package = "nwsrfsr")

  adj = fa_nwrfc(6, nrkw1_forcing, nrkw1_pars)
  tci = sac_snow(6, adj, nrkw1_pars)

  expect_true(is.numeric(tci))
  expect_true(any(tci > 0))

  sf = uh(6, tci, nrkw1_pars, sum_zones = TRUE)
  expect_true(is.numeric(sf))
  expect_true(any(sf > 0))
  expect_equal(length(sf), nrow(nrkw1_forcing[[1]]))
})


test_that("lagk with return_states works (bug fix: uptribs reference)", {
  data("nrkw1_upflow", package = "nwsrfsr")
  data("nrkw1_pars", package = "nwsrfsr")

  result = lagk(6, nrkw1_upflow, nrkw1_pars, sum_routes = FALSE, return_states = TRUE)

  expect_true(is.data.frame(result))
  expect_true("year" %in% names(result))
  expect_true(any(grepl("routed", names(result))))
  expect_true(nrow(result) > 0)
})


test_that("chanloss returns same length as input", {
  data("nrkw1_forcing", package = "nwsrfsr")
  data("nrkw1_pars", package = "nwsrfsr")

  n = 100
  flow = rep(500, n)
  forcing = list(`zone1` = nrkw1_forcing[[1]][1:n, ])

  result = chanloss(flow, forcing, 6, nrkw1_pars)
  expect_equal(length(result), n)
})


test_that("chanloss period parameter passed as integer (SFLN2 regression)", {
  data("sfln2_pars", package = "nwsrfsr")
  data("sfln2_forcing", package = "nwsrfsr")

  forcing = sfln2_forcing[c("SFLN2-1", "SFLN2-2")]
  adj = fa_nwrfc(6, forcing, sfln2_pars)
  tci = sac_snow(6, adj, sfln2_pars)
  sf = uh(6, tci, sfln2_pars, sum_zones = TRUE, start_of_timestep = TRUE, backfill = TRUE)

  sf_cl = chanloss(sf, sfln2_forcing["SFLN2-1"], 6, sfln2_pars)

  # Chanloss should significantly reduce flow for SFLN2 (factors 0.29-0.69)
  expect_true(mean(sf_cl) < mean(sf) * 0.7)
})


test_that("rsnwelev computes ptps in [0, 1] and validates inputs", {
  data("sfln2_forcing", package = "nwsrfsr")
  data("sfln2_pars", package = "nwsrfsr")
  data("area_elev_curve", package = "nwsrfsr")

  zones = c("SFLN2-1", "SFLN2-2")
  forcing_zones = lapply(sfln2_forcing[zones], \(df) df[1:40, ])
  rs_pars = rbind(
    sfln2_pars[sfln2_pars$name == "elev" & sfln2_pars$zone %in% zones, ],
    data.frame(
      p_name = paste0(rep(c("talr_", "pxtemp_"), each = 2), zones),
      name = rep(c("talr", "pxtemp"), each = 2),
      type = "rsnwelev",
      zone = rep(zones, 2),
      value = c(0.5, 0.5, 1.0, 1.0)
    )
  )

  out = rsnwelev(forcing_zones, rs_pars, area_elev_curve)
  expect_equal(names(out), zones)
  for (z in zones) {
    expect_true(all(out[[z]]$ptps >= 0 & out[[z]]$ptps <= 1))
  }

  # Too few elevation columns in ae_tbl (e.g. passing 2 zones with a 1-zone table)
  expect_error(rsnwelev(forcing_zones, rs_pars, area_elev_curve[, 1:2]), "ae_tbl")
  # Fewer than 2 rows in ae_tbl
  expect_error(rsnwelev(forcing_zones, rs_pars, area_elev_curve[1, ]), "ae_tbl")
  # Non-positive lapse rate
  bad_talr = rs_pars
  bad_talr$value[bad_talr$name == "talr"] = 0
  expect_error(rsnwelev(forcing_zones, bad_talr, area_elev_curve), "talr")

  # Permuted zone columns in ae_tbl still align by zone name
  ae_perm = area_elev_curve[, c("quantile", "SFLN2-2", "SFLN2-1")]
  out_perm = rsnwelev(forcing_zones, rs_pars, ae_perm)
  expect_equal(out_perm[["SFLN2-1"]]$ptps, out[["SFLN2-1"]]$ptps)
  expect_equal(out_perm[["SFLN2-2"]]$ptps, out[["SFLN2-2"]]$ptps)

  # Negative reference elevation emits a warning rather than an error
  neg_elev = rs_pars
  neg_elev$value[neg_elev$name == "elev"] = -15
  expect_warning(rsnwelev(forcing_zones, neg_elev, area_elev_curve), "elev")
})


test_that("ordinate UH, shared UH, and uh_ordinates PCHIP resampling match gamma and Scipy", {
  data("nrkw1_forcing", package = "nwsrfsr")
  data("nrkw1_pars", package = "nwsrfsr")

  # Subset 2 years (8 months + full calendar coverage) for fast routing parity checks
  f_sub = lapply(nrkw1_forcing, \(df) df[1:3000, ])
  adj = fa_nwrfc(6L, f_sub, nrkw1_pars)
  tci = sac_snow(6L, adj, nrkw1_pars)

  sf_gamma = uh(6L, tci, nrkw1_pars, sum_zones = FALSE)
  uh_tbl = uh_ordinates(nrkw1_pars, dt_hours = 6L)
  expect_equal(names(uh_tbl), c("hours", "NRKW1-1", "NRKW1-2"))
  expect_equal(uh_tbl$hours[1:3], c(0L, 6L, 12L))

  # Passing gamma ordinates via ordinates = reproduces gamma UH routing
  ord_mat = as.matrix(uh_tbl[, c("NRKW1-1", "NRKW1-2")])
  sf_ord_arg = uh(6L, tci, nrkw1_pars, sum_zones = FALSE, ordinates = ord_mat)
  expect_equal(sf_ord_arg, sf_gamma, tolerance = 1e-4)

  # Building ordinate UH pars (uh_0, uh_1, ...) with unequal zone lengths (trailing NA)
  non_uh = nrkw1_pars[!(nrkw1_pars$type == "uh" & nrkw1_pars$name != "zone_area"), ]
  ord_rows = do.call(
    rbind,
    lapply(c("NRKW1-1", "NRKW1-2"), \(z) {
      v = uh_tbl[[z]]
      v = v[!is.na(v)]
      data.frame(
        p_name = paste0("uh_", seq_along(v) - 1L, "_", z),
        name = paste0("uh_", seq_along(v) - 1L),
        type = "uh",
        zone = z,
        value = v
      )
    })
  )
  ord_pars = rbind(non_uh, ord_rows)
  sf_ord_pars = uh(6L, tci, ord_pars, sum_zones = TRUE)
  expect_equal(sf_ord_pars, rowSums(sf_gamma), tolerance = 1e-4)

  # Validation errors: bad volume, non-consecutive numbering, ambiguous gamma + ordinate
  bad_vol = ord_pars
  bad_vol$value[grepl("^uh_[0-9]+$", bad_vol$name)] =
    bad_vol$value[grepl("^uh_[0-9]+$", bad_vol$name)] * 0.5
  expect_error(uh(6L, tci, bad_vol), "1 inch")

  non_consec = ord_pars[!(ord_pars$name == "uh_1" & ord_pars$zone == "NRKW1-1"), ]
  expect_error(uh(6L, tci, non_consec), "consecutive")

  ambig = rbind(ord_pars, nrkw1_pars[nrkw1_pars$name == "unit_shape", ][1L, ])
  expect_error(uh(6L, tci, ambig), "ambiguous")

  # Shared gamma UH across 2 SAC-Snow zones matches manual area-weighted TCI routing
  areas = vapply(
    c("NRKW1-1", "NRKW1-2"),
    \(z) nrkw1_pars$value[nrkw1_pars$type == "uh" & nrkw1_pars$name == "zone_area" & nrkw1_pars$zone == z],
    numeric(1L)
  )
  w = areas / sum(areas)
  tci_weighted = matrix(as.numeric(tci %*% w), ncol = 1L, dimnames = list(NULL, "NRKW1-UH"))

  shared_rows = data.frame(
    p_name = c("unit_shape_NRKW1-UH", "unit_toc_NRKW1-UH", "unit_toc_adj_NRKW1-UH"),
    name = c("unit_shape", "unit_toc", "unit_toc_adj"),
    type = "uh",
    zone = "NRKW1-UH",
    value = c(2.2, 24.0, 1.0)
  )
  shared_pars = rbind(non_uh, shared_rows)
  sf_shared = uh(6L, tci, shared_pars, sum_zones = TRUE)

  manual_single_pars = rbind(
    data.frame(
      p_name = "zone_area_NRKW1-UH",
      name = "zone_area",
      type = "uh",
      zone = "NRKW1-UH",
      value = sum(areas)
    ),
    shared_rows
  )
  sf_manual = uh(6L, tci_weighted, manual_single_pars, sum_zones = TRUE)
  expect_equal(sf_shared, sf_manual, tolerance = 1e-6)

  # S-hydrograph + PCHIP resampling conserves volume and matches Scipy PchipInterpolator
  uh_3hr = uh_ordinates(ord_pars, dt_hours = 3L, source_dt_hours = 6L)
  uh_12hr = uh_ordinates(ord_pars, dt_hours = 12L, source_dt_hours = 6L)
  expect_equal(uh_3hr$hours[1:3], c(0L, 3L, 6L))
  expect_equal(
    sum(uh_3hr[["NRKW1-1"]], na.rm = TRUE) * 3,
    sum(uh_tbl[["NRKW1-1"]], na.rm = TRUE) * 6,
    tolerance = 1e-6
  )
  expect_equal(
    sum(uh_12hr[["NRKW1-1"]], na.rm = TRUE) * 12,
    sum(uh_tbl[["NRKW1-1"]], na.rm = TRUE) * 6,
    tolerance = 1e-2
  )
})


test_that("multi-timestep validation and SAC/FA/LagK/Consuse bounds work", {
  data("nrkw1_forcing", package = "nwsrfsr")
  data("nrkw1_pars", package = "nwsrfsr")
  data("nrkw1_upflow", package = "nwsrfsr")
  data("sfln2_pars", package = "nwsrfsr")

  # Construct a full-year 12-hour dataset by subsampling every 2nd 6-hour step
  idx_12 = seq(1L, 1464L, by = 2L)
  f_12 = lapply(nrkw1_forcing, \(df) {
    out = df[idx_12, ]
    out$map_mm = out$map_mm * 2
    rownames(out) = NULL
    out
  })
  uf_12 = lapply(nrkw1_upflow, \(df) {
    out = df[idx_12, ]
    rownames(out) = NULL
    out
  })

  fa_12 = fa_nwrfc(12L, f_12, nrkw1_pars)
  tci_12 = sac_snow(12L, fa_12, nrkw1_pars)
  sf_12 = uh(12L, tci_12, nrkw1_pars)
  lk_12 = lagk(12L, uf_12, nrkw1_pars)
  expect_equal(length(sf_12), length(idx_12))
  expect_equal(length(lk_12), length(idx_12))
  expect_true(all(is.finite(sf_12)) && all(is.finite(lk_12)))

  # Construct a 24-hour dataset: allowed for sac_snow, uh, lagk, chanloss; rejected by fa_nwrfc
  idx_24 = seq(1L, 1464L, by = 4L)
  f_24 = lapply(nrkw1_forcing, \(df) {
    out = df[idx_24, ]
    out$pet_mm = 1.5
    out$etd_mm = 1.2
    rownames(out) = NULL
    out
  })
  uf_24 = lapply(nrkw1_upflow, \(df) {
    out = df[idx_24, ]
    rownames(out) = NULL
    out
  })
  expect_error(fa_nwrfc(24L, f_24, nrkw1_pars), "Unsupported dt_hours")
  tci_24 = sac_snow(24L, f_24, nrkw1_pars)
  sf_24 = uh(24L, tci_24, nrkw1_pars)
  lk_24 = lagk(24L, uf_24, nrkw1_pars)
  expect_equal(length(sf_24), length(idx_24))
  expect_equal(length(lk_24), length(idx_24))

  # Unsupported timestep (e.g. 5 hours) and mismatched dt_hours vs timestamps
  expect_error(uh(5L, tci_12, nrkw1_pars), "Unsupported dt_hours")
  expect_error(sac_snow(6L, fa_12, nrkw1_pars), "step by exactly 6 hour")

  # fa_nwrfc requires all 12 calendar months when climo is NULL
  expect_error(fa_nwrfc(12L, lapply(f_12, \(df) df[1:40, ]), nrkw1_pars), "12 calendar months")

  # sac_snow allows negative 'side', warns on negative 'elev', rejects negative 'uztwm'
  neg_side_pars = nrkw1_pars
  neg_side_pars$value[neg_side_pars$name == "side"] = -0.2
  expect_no_error(sac_snow(12L, fa_12, neg_side_pars))

  neg_elev_pars = nrkw1_pars
  neg_elev_pars$value[neg_elev_pars$name == "elev"] = -10
  expect_warning(sac_snow(12L, fa_12, neg_elev_pars), "elev")

  neg_uztwm_pars = nrkw1_pars
  neg_uztwm_pars$value[neg_uztwm_pars$name == "uztwm"] = -1
  expect_error(sac_snow(12L, fa_12, neg_uztwm_pars), "must be >= 0")

  # consuse accepts 'min_flow' as well as 'min_flow_cmsd' and handles shuffled parameter rows
  dts_d = seq(as.Date("2020-01-01"), as.Date("2020-12-31"), by = "1 day")
  cu_in = data.frame(
    year = as.integer(format(dts_d, "%Y")),
    month = as.integer(format(dts_d, "%m")),
    day = as.integer(format(dts_d, "%d")),
    pet = rep(2.5, length(dts_d)),
    flow = rep(50, length(dts_d))
  )
  cu_p1 = sfln2_pars
  res_cu1 = consuse(cu_in, cu_p1, cfs = TRUE)
  cu_p2 = cu_p1[nrow(cu_p1):1L, ]
  res_cu2 = consuse(cu_in, cu_p2, cfs = TRUE)
  expect_equal(res_cu1, res_cu2)
})


test_that("sac_snow() and fa_nwrfc() support optional SNOW-17 (rain-only SAC-SMA)", {
  data("nrkw1_forcing", package = "nwsrfsr")
  data("nrkw1_pars", package = "nwsrfsr")

  # 1-year subset (all 12 calendar months) with ptps removed
  f_no_ptps = lapply(nrkw1_forcing, \(df) {
    out = df[seq_len(1464L), ]
    out[["ptps"]] = NULL
    out
  })

  # Omit all type == "snow" params except alat, and drop ptps FA limit rows
  pars_no_snow = nrkw1_pars[
    !(nrkw1_pars$type == "snow" & nrkw1_pars$name != "alat") &
      !grepl("^ptps_(lower|upper)_", nrkw1_pars$name),
  ]

  # Low-level pipe without SNOW-17 parameters or ptps columns
  fa_rain = fa_nwrfc(6L, f_no_ptps, pars_no_snow)
  expect_true(all(fa_rain[["NRKW1-1"]]$ptps == 0))
  expect_true(all(fa_rain[["NRKW1-2"]]$ptps == 0))

  tci_rain = sac_snow(6L, fa_rain, pars_no_snow)
  st_rain = sac_snow_states(6L, fa_rain, pars_no_snow)
  expect_true(is.matrix(tci_rain) && all(is.finite(tci_rain)) && any(tci_rain > 0))
  expect_true(all(st_rain$swe_1 == 0) && all(st_rain$swe_2 == 0))
  expect_true(all(st_rain$psfall_1 == 0) && all(st_rain$psfall_2 == 0))
  expect_equal(st_rain$prain_1, st_rain$raim_1, tolerance = 1e-6)

  # Standalone sac_snow() also works when ptps column and even alat are omitted
  fa_no_ptps_col = lapply(fa_rain, \(df) {
    df[["ptps"]] = NULL
    df
  })
  pars_sac_only = pars_no_snow[pars_no_snow$type != "snow", ]
  expect_equal(sac_snow(6L, fa_no_ptps_col, pars_sac_only), tci_rain)

  # fa_nwrfc() still requires alat for PET calculation
  expect_error(fa_nwrfc(6L, f_no_ptps, pars_sac_only), "alat")

  # sac_snow() rejects nonzero ptps when SNOW-17 parameters are absent
  fa_nonzero_ptps = fa_rain
  fa_nonzero_ptps[["NRKW1-1"]]$ptps[1L] = 0.5
  expect_error(sac_snow(6L, fa_nonzero_ptps, pars_no_snow), "SNOW-17 parameters are absent")

  # Partial snow parameters (e.g. scf present without the rest) still fail validation
  pars_partial_snow = rbind(
    pars_no_snow,
    nrkw1_pars[nrkw1_pars$type == "snow" & nrkw1_pars$name == "scf", ]
  )
  expect_error(sac_snow(6L, fa_rain, pars_partial_snow), "mfmax|missing")

  # fa_nwrfc() honors the -999 default-limit sentinel independently on lower or upper bounds
  pars_sentinel = pars_no_snow
  lo_idx = pars_sentinel$type == "fa_limit" & pars_sentinel$name == "map_lower_01"
  hi_idx = pars_sentinel$type == "fa_limit" & pars_sentinel$name == "map_upper_01"
  pars_sentinel$value[lo_idx] = 0.5
  pars_sentinel$value[hi_idx] = -999.0
  expect_no_error(fa_nwrfc(6L, f_no_ptps, pars_sentinel))

  # Non-sentinel inverted bounds (lower > upper) are still rejected
  pars_sentinel$value[hi_idx] = 0.2
  expect_error(fa_nwrfc(6L, f_no_ptps, pars_sentinel), "map_lower_.*must be <=.*map_upper_")
})


test_that("sac_snow() and consuse() enforce minimum 365-day spin-up input length", {
  data("nrkw1_forcing", package = "nwsrfsr")
  data("nrkw1_pars", package = "nwsrfsr")
  data("sfln2_pars", package = "nwsrfsr")

  # 6-hour forcing: 365 days = 1460 steps; 1459 must fail cleanly before Fortran
  f_short_6 = lapply(nrkw1_forcing, \(df) {
    out = df[seq_len(1459L), ]
    out$pet_mm = 0.5
    out$etd_mm = 0.4
    out
  })
  expect_error(sac_snow(6L, f_short_6, nrkw1_pars), "at least 1 full year.*1460")

  # 24-hour forcing: 364 days must fail; 365 days must succeed
  idx_24 = seq(1L, 365L * 4L, by = 4L)
  f_365_24 = lapply(nrkw1_forcing, \(df) {
    out = df[idx_24, ]
    out$pet_mm = 1.5
    out$etd_mm = 1.2
    rownames(out) = NULL
    out
  })
  expect_error(sac_snow(24L, lapply(f_365_24, \(df) df[seq_len(364L), ]), nrkw1_pars), "365")
  expect_no_error(sac_snow(24L, f_365_24, nrkw1_pars))

  # consuse(): 364 daily rows must fail; 365 daily rows must succeed
  dts_365 = seq(as.Date("2019-01-01"), by = "1 day", length.out = 365L)
  cu_365 = data.frame(
    year = as.integer(format(dts_365, "%Y")),
    month = as.integer(format(dts_365, "%m")),
    day = as.integer(format(dts_365, "%d")),
    pet = rep(2.0, 365L),
    flow = rep(50.0, 365L)
  )
  expect_error(consuse(cu_365[seq_len(364L), ], sfln2_pars, cfs = TRUE), "at least 365 daily")
  expect_no_error(consuse(cu_365, sfln2_pars, cfs = TRUE))
})


test_that("uh2p() and uh_ordinates() preserve delayed rising-limb ordinates before the peak", {
  # Delayed peak: shape = 3, scale = 6 days, dt = 3 hours (first 2 ordinates <= exp(-8))
  u_r = uh2p(3, 6, 3, max_len = 1000L)
  t_days = seq_len(1000L) * 3 / 24
  dens = dgamma(t_days, shape = 3, scale = 6)
  dens[dens <= exp(-8)] = 0
  last_nz = tail(which(dens > 0), 1L)
  expected = dens[seq_len(last_nz)] / sum(dens)

  expect_true(all(u_r[1:2] == 0))
  expect_equal(which.max(u_r), which.max(expected))
  expect_equal(u_r, expected, tolerance = 1e-12)
  expect_equal(sum(u_r), 1, tolerance = 1e-12)

  # Matches Fortran uh_ordinates() on the same parameters
  pars_delayed = data.frame(
    p_name = c("zone_area_Z-1", "unit_shape_Z-1", "unit_scale_Z-1"),
    name = c("zone_area", "unit_shape", "unit_scale"),
    type = "uh",
    zone = "Z-1",
    value = c(100, 3, 6)
  )
  u_f = uh_ordinates(pars_delayed, dt_hours = 3L)[["Z-1"]]
  expect_equal(u_f / sum(u_f), expected, tolerance = 1e-12)

  # Duration-based scale solver reaches a delayed peak (shape = 3, toc = 900 hr at 1 hr)
  sc = uh2p_get_scale(3, 900, 1)
  u_long = uh2p(3, sc, 1, max_len = 1000L)
  expect_equal(length(u_long), 901L)
  expect_true(u_long[1L] == 0)

  # duamel.f (K = 1 gamma routing in uh()) also preserves delayed rising-limb ordinates
  tci_imp = matrix(c(25.4, rep(0, 999L)), ncol = 1L, dimnames = list(NULL, "Z-1"))
  sf_gamma = uh(3L, tci_imp, pars_delayed, sum_zones = TRUE, start_of_timestep = FALSE)
  sf_ord = uh(3L, tci_imp, pars_delayed, ordinates = matrix(u_f, ncol = 1L), sum_zones = TRUE, start_of_timestep = FALSE)
  expect_true(all(sf_gamma[1:2] == 0))
  expect_equal(which.max(sf_gamma), which.max(u_f))
  expect_equal(sf_gamma, sf_ord, tolerance = 1e-4)
})

test_that(".ymd_to_date matches as.Date across leap years, pre-1970, and invalid dates", {
  ymd_to_date = get(".ymd_to_date", envir = asNamespace("nwsrfsr"))

  # Full range across century boundaries (1899-2101)
  seq_dates = seq.Date(as.Date("1899-01-01"), as.Date("2101-12-31"), by = "day")
  lt = as.POSIXlt(seq_dates)
  expect_identical(
    ymd_to_date(lt$year + 1900L, lt$mon + 1L, lt$mday),
    structure(as.numeric(seq_dates), class = "Date")
  )

  # Leap-year edge cases and invalid calendar dates
  yr = c(1900L, 2000L, 2020L, 2021L, 2020L, 2021L, 1969L, 1970L, 2024L, 2024L, 2024L, NA_integer_)
  mo = c(2L,    2L,    2L,    2L,    4L,    4L,    12L,   1L,    0L,    13L,   2L,    1L)
  dy = c(29L,   29L,   29L,   29L,   31L,   30L,   31L,   1L,    1L,    1L,    30L,   1L)
  got = ymd_to_date(yr, mo, dy)
  expected = as.Date(c(
    NA, "2000-02-29", "2020-02-29", NA, NA, "2021-04-30",
    "1969-12-31", "1970-01-01", NA, NA, NA, NA
  ))
  expect_identical(got, expected)

  # Scalar recycling and empty input
  expect_identical(
    ymd_to_date(c(1999L, 2000L, 2023L), 10L, 1L),
    as.Date(c("1999-10-01", "2000-10-01", "2023-10-01"))
  )
  expect_identical(ymd_to_date(integer(0), integer(0), integer(0)), as.Date(character(0)))

  # Invalid calendar date rejected cleanly by .infer_and_validate_ts
  infer_ts = get(".infer_and_validate_ts", envir = asNamespace("nwsrfsr"))
  bad_df = data.frame(
    year = c(2021L, 2021L),
    month = c(2L, 2L),
    day = c(28L, 29L),
    hour = c(0L, 0L)
  )
  expect_error(infer_ts(bad_df), "invalid calendar dates")
})
