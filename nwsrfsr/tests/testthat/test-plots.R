# %%
# Tests for hydrological alignment, validation metrics, and ggplot2 diagnostics

test_that("sim_to_daily aligns 6-hour runs and removes spin-up water years", {
  run_nrkw1 = load_example("NRKW1")

  d_post = sim_to_daily(run_nrkw1, spinup_years = 1L)
  d_all = sim_to_daily(run_nrkw1, spinup_years = 0L)

  expect_true(all(c("year", "month", "day", "date", "wy", "sim_cfs", "obs_cfs", "Source", "local_cfs", "lagk_cfs") %in% names(d_post)))
  expect_equal(min(d_all$wy), 1980L)
  expect_equal(min(d_post$wy), 1981L)
  expect_false(anyNA(d_post$sim_cfs))

  # At NRKW1 (no chanloss/consuse), daily outlet flow equals local + routed Lag-K
  expect_equal(d_post$sim_cfs, d_post$local_cfs + d_post$lagk_cfs, tolerance = 1e-6)

  # Numeric vector interface matches nwsrfs_run interface
  d_vec = sim_to_daily(run_nrkw1$sim, obs = FALSE, ts = run_nrkw1$forcings[[1L]], spinup_years = 1L)
  expect_equal(d_vec$sim_cfs, d_post$sim_cfs)
  expect_false("obs_cfs" %in% names(d_vec))
})

test_that("flow_metrics computes overall, monthly, quantile, water-year, and multi-run tables", {
  run_nrkw1 = load_example("NRKW1")

  m_all = flow_metrics(run_nrkw1)
  expect_equal(nrow(m_all), 1L)
  expect_true(all(c("n", "NSE", "logNSE", "KGE", "r", "alpha", "beta", "PBIAS", "RMSE", "MAE") %in% names(m_all)))
  expect_gt(m_all$NSE, 0.75)
  expect_gt(m_all$KGE, 0.80)

  m_usgs = flow_metrics(run_nrkw1, source = "USGS_12210700")
  expect_lt(m_usgs$n, m_all$n)
  expect_gt(m_usgs$NSE, 0.80)

  m_mon = flow_metrics(run_nrkw1, by = "month", source = "USGS_12210700")
  expect_equal(nrow(m_mon), 12L)
  expect_equal(as.character(m_mon$month_label[1L]), "Oct")
  expect_equal(as.character(m_mon$month_label[12L]), "Sep")

  m_q = flow_metrics(run_nrkw1, by = "quantile", source = "USGS_12210700")
  expect_equal(nrow(m_q), 5L)
  expect_equal(sum(m_q$n), m_usgs$n)

  m_wy = flow_metrics(run_nrkw1, by = "water_year")
  expect_equal(nrow(m_wy), 42L)

  run_pert = update_pars(run_nrkw1, data.frame(p_name = "mfmax_NRKW1-2", value = 1.5))
  m_multi = flow_metrics(list(Baseline = run_nrkw1, Perturbed = run_pert), source = "USGS_12210700")
  expect_equal(m_multi$run, c("Baseline", "Perturbed"))
})

test_that("all plotting utilities build valid ggplot objects on NRKW1 and SFLN2", {
  skip_if_not_installed("ggplot2")

  run_nrkw1 = load_example("NRKW1")
  run_sfln2 = load_example("SFLN2")
  run_pert = update_pars(run_nrkw1, data.frame(p_name = "mfmax_NRKW1-2", value = 1.5))

  assert_builds = function(p) {
    expect_s3_class(p, "gg")
    built = ggplot2::ggplot_build(p)
    expect_gt(length(built$data), 0L)
  }

  # Parameter, routing, and forcing plots
  assert_builds(plot_uh(run_nrkw1))
  assert_builds(plot_adc(run_nrkw1))
  assert_builds(plot_lagk(run_nrkw1))
  expect_error(plot_lagk(run_sfln2), "No Lag-K")
  assert_builds(plot_forcing_adjust(run_nrkw1, zone = "NRKW1-2"))
  assert_builds(plot_forcing_adjust(run_nrkw1))

  # Internal state, runoff pathway, and water-balance plots
  assert_builds(plot_states(run_nrkw1, water_year = 2011L))
  assert_builds(plot_runoff_regime(run_nrkw1, normalize = TRUE, by_zone = TRUE))
  assert_builds(plot_water_balance(run_nrkw1, type = "budyko"))
  assert_builds(plot_water_balance(run_sfln2, type = "bars"))

  # Streamflow and validation report plots
  assert_builds(plot(run_nrkw1, water_year = 2011L, decompose = TRUE))
  assert_builds(plot_hydrograph(run_nrkw1, start = "2003-10-01", end = "2005-09-30", shade_source = "Data_Ranger"))
  assert_builds(plot_hydrograph(
    list(Baseline = run_nrkw1, Perturbed = run_pert),
    start = "2011-03-01",
    end = "2011-09-30",
    component = "local",
    obs = FALSE
  ))
  assert_builds(plot_water_year(run_nrkw1, log = TRUE))
  assert_builds(plot_water_year(run_sfln2, stages = TRUE))
  assert_builds(plot_monthly_bias(run_nrkw1, source = "USGS_12210700"))
  assert_builds(plot_fdc(list(Baseline = run_nrkw1, Perturbed = run_pert), source = "USGS_12210700"))
  assert_builds(plot_scatter(run_nrkw1, quantile_min = 0.95, source = "USGS_12210700"))
  assert_builds(plot_cumulative(run_nrkw1, type = "flow"))
  assert_builds(plot_cumulative(run_nrkw1, type = "error"))
  assert_builds(plot_water_supply(run_nrkw1, months = 4L:9L, type = "scatter"))
  assert_builds(plot_water_supply(run_nrkw1, months = 4L:9L, type = "timeseries"))

  # plot_uh supports custom resampled dt_hours, ordinate UH, and shared UH
  assert_builds(plot_uh(run_nrkw1, dt_hours = 3L))
  non_uh = nrkw1_pars[!(nrkw1_pars$type == "uh" & nrkw1_pars$name != "zone_area"), ]
  shared_pars = rbind(
    non_uh,
    data.frame(
      p_name = c("unit_shape_NRKW1-UH", "unit_toc_NRKW1-UH", "unit_toc_adj_NRKW1-UH"),
      name = c("unit_shape", "unit_toc", "unit_toc_adj"),
      type = "uh",
      zone = "NRKW1-UH",
      value = c(2.2, 24.0, 1.0)
    )
  )
  assert_builds(plot_uh(shared_pars))

  # Plotting helpers handle optional-SNOW-17 (rain-only) runs cleanly
  pars_nosnow = nrkw1_pars[
    !(nrkw1_pars$type == "snow" & nrkw1_pars$name != "alat") &
      !(nrkw1_pars$type == "fa" & grepl("^ptps_", nrkw1_pars$name)) &
      !(nrkw1_pars$type == "fa_limit" & grepl("^ptps_", nrkw1_pars$name)),
  ]
  f_nosnow = lapply(nrkw1_forcing, \(df) {
    out = df[seq_len(2924L), ]
    out[["ptps"]] = NULL
    out
  })
  run_nosnow = nwsrfsr:::.run_model_chain(
    pars = pars_nosnow,
    forcing_raw = f_nosnow,
    upflow = lapply(nrkw1_upflow, \(df) df[seq_len(2924L), ]),
    daily_flow = nrkw1_daily_flow[1:731, ],
    inst_flow = NULL,
    forcing_adj = TRUE,
    shift_sf = FALSE,
    return_inst = TRUE
  )
  expect_false(run_nosnow$snow17_logic)
  assert_builds(plot_forcing_adjust(run_nosnow))
  assert_builds(plot_states(run_nosnow, water_year = 1981L))
  assert_builds(plot_runoff_regime(run_nosnow))
  assert_builds(plot_water_balance(run_nosnow, type = "bars"))
  expect_error(plot_adc(run_nosnow), "SNOW-17 is disabled")
})


test_that("sim_to_daily handles midnight, phase-offset, 24h, missing, partial, and spinup edge cases", {
  # 1. Six-hour instantaneous midnight-to-midnight: 0, 10, 20, 30, 80 -> 25 cfs
  ts_mid = data.frame(
    year = c(2020L, 2020L, 2020L, 2020L, 2020L),
    month = c(1L, 1L, 1L, 1L, 1L),
    day = c(1L, 1L, 1L, 1L, 2L),
    hour = c(0L, 6L, 12L, 18L, 0L)
  )
  d_mid = sim_to_daily(c(0, 10, 20, 30, 80), ts = ts_mid, spinup_years = 0L)
  expect_equal(nrow(d_mid), 1L)
  expect_equal(d_mid$date, as.Date("2020-01-01"))
  expect_equal(d_mid$sim_cfs, 25)

  # 2. Six-hour phase-offset (03, 09, 15, 21) over two days -> 25 and 65 cfs
  ts_off = data.frame(
    year = rep(2020L, 8L),
    month = rep(1L, 8L),
    day = rep(c(1L, 2L), each = 4L),
    hour = rep(c(3L, 9L, 15L, 21L), 2L)
  )
  d_off = sim_to_daily(seq(10, 80, by = 10), ts = ts_off, spinup_years = 0L)
  expect_equal(d_off$date, as.Date(c("2020-01-01", "2020-01-02")))
  expect_equal(d_off$sim_cfs, c(25, 65))

  # 3. Three 24-hour values 10, 30, 50 -> 10, 30, 50 (preserves final day), with or without hour
  ts_24_hr = data.frame(year = 2020L, month = 1L, day = 1:3, hour = 0L)
  ts_24_nohr = data.frame(year = 2020L, month = 1L, day = 1:3)
  d_24_hr = sim_to_daily(c(10, 30, 50), ts = ts_24_hr, spinup_years = 0L)
  d_24_nohr = sim_to_daily(c(10, 30, 50), ts = ts_24_nohr, spinup_years = 0L)
  expect_equal(d_24_hr$sim_cfs, c(10, 30, 50))
  expect_equal(d_24_nohr, d_24_hr)

  # Subdaily numeric vector without hour column is rejected unambiguously
  expect_error(sim_to_daily(seq(10, 80, by = 10), ts = ts_off[, c("year", "month", "day")], spinup_years = 0L), "hour")

  # 4. Complete 6-hour grid with missing interior value retains date with NA mean
  ts_2d = data.frame(
    year = rep(2020L, 9L),
    month = rep(1L, 9L),
    day = c(1L, 1L, 1L, 1L, 2L, 2L, 2L, 2L, 3L),
    hour = c(0L, 6L, 12L, 18L, 0L, 6L, 12L, 18L, 0L)
  )
  d_na = sim_to_daily(c(0, NA, 20, 30, 80, 10, 20, 30, 40), ts = ts_2d, spinup_years = 0L)
  expect_equal(d_na$date, as.Date(c("2020-01-01", "2020-01-02")))
  expect_true(is.na(d_na$sim_cfs[1L]))
  expect_equal(d_na$sim_cfs[2L], (0.5 * 80 + 10 + 20 + 30 + 0.5 * 40) / 4)

  # 5. Partial first day (with valid obs) omitted; spinup counts from original simulation start
  ts_partial = data.frame(
    year = c(2000L, 2000L, 2000L, 2000L, 2000L, 2000L, 2000L),
    month = c(9L, 9L, 10L, 10L, 10L, 10L, 10L),
    day = c(30L, 30L, 1L, 1L, 1L, 1L, 2L),
    hour = c(12L, 18L, 0L, 6L, 12L, 18L, 0L)
  )
  obs_partial = data.frame(year = 2000L, month = c(9L, 10L), day = c(30L, 1L), flow_cfs = c(99, 42))
  d_p0 = sim_to_daily(c(5, 5, 10, 20, 30, 40, 50), obs = obs_partial, ts = ts_partial, spinup_years = 0L)
  d_p1 = sim_to_daily(c(5, 5, 10, 20, 30, 40, 50), obs = obs_partial, ts = ts_partial, spinup_years = 1L)
  d_p2 = sim_to_daily(c(5, 5, 10, 20, 30, 40, 50), obs = obs_partial, ts = ts_partial, spinup_years = 2L)
  expect_equal(d_p0$date, as.Date("2000-10-01"))
  expect_equal(d_p0$obs_cfs, 42)
  expect_equal(d_p1, d_p0)
  expect_equal(nrow(d_p2), 0L)
  expect_true(all(c("date", "wy", "sim_cfs", "obs_cfs") %in% names(d_p2)))

  # Missing first daily mean does not shift spinup cutoff
  ts_wy = data.frame(
    year = c(2000L, 2000L, 2000L, 2000L, 2000L, 2000L, 2000L, 2000L, 2000L),
    month = rep(10L, 9L),
    day = c(1L, 1L, 1L, 1L, 2L, 2L, 2L, 2L, 3L),
    hour = c(0L, 6L, 12L, 18L, 0L, 6L, 12L, 18L, 0L)
  )
  d_first_na0 = sim_to_daily(c(10, NA, 20, 30, 40, 50, 60, 70, 80), ts = ts_wy, spinup_years = 0L)
  d_first_na1 = sim_to_daily(c(10, NA, 20, 30, 40, 50, 60, 70, 80), ts = ts_wy, spinup_years = 1L)
  expect_equal(d_first_na0$date, as.Date(c("2000-10-01", "2000-10-02")))
  expect_true(is.na(d_first_na0$sim_cfs[1L]))
  expect_equal(nrow(d_first_na1), 0L)

  # Leap day is retained
  ts_leap = data.frame(
    year = rep(2000L, 9L),
    month = c(rep(2L, 8L), 3L),
    day = c(28L, 28L, 28L, 28L, 29L, 29L, 29L, 29L, 1L),
    hour = c(0L, 6L, 12L, 18L, 0L, 6L, 12L, 18L, 0L)
  )
  d_leap = sim_to_daily(rep(10, 9L), ts = ts_leap, spinup_years = 0L)
  expect_equal(d_leap$date, as.Date(c("2000-02-28", "2000-02-29")))

  # DSBT2 starts at noon on 2000-09-30: omit partial day; spinup 0 and 1 start 2000-10-01; spinup 2 starts 2001-10-01
  dsbt = load_example("DSBT2")
  d_dsbt0 = sim_to_daily(dsbt, spinup_years = 0L)
  d_dsbt1 = sim_to_daily(dsbt, spinup_years = 1L)
  d_dsbt2 = sim_to_daily(dsbt, spinup_years = 2L)
  expect_equal(d_dsbt0$date[1L], as.Date("2000-10-01"))
  expect_equal(d_dsbt1$date[1L], as.Date("2000-10-01"))
  expect_equal(d_dsbt2$date[1L], as.Date("2001-10-01"))
  expect_equal(nrow(d_dsbt1), nrow(d_dsbt0))

  # Period-average local flow (return_inst = FALSE) keeps local unweighted while lagk stays instantaneous
  run_pa = load_example("NRKW1", return_inst = FALSE)
  d_pa = sim_to_daily(run_pa, spinup_years = 0L)
  expect_true(all(c("sim_cfs", "local_cfs", "lagk_cfs") %in% names(d_pa)))
  # Final calendar day (00..18, no next midnight) has period-average local_cfs but NA instantaneous lagk_cfs
  expect_false(is.na(tail(d_pa$local_cfs, 1L)))
  expect_true(is.na(tail(d_pa$lagk_cfs, 1L)))
})


test_that("flow_metrics(by = 'quantile') computes thresholds from all observations with tie handling", {
  # obs 1..5 with missing sim at 5 must still yield median threshold = 3
  # (q0-q50 contains 1, 2, 3 -> n = 3; q50-q80 contains 4 -> n = 1; q95-q100 has obs 5 with NA sim -> n = 0)
  m_miss = flow_metrics(c(1, 2, 3, 4, NA_real_), obs = c(1, 2, 3, 4, 5), by = "quantile")
  expect_equal(as.character(m_miss$quantile_bin), c("q0-q50", "q50-q80", "q80-q90", "q90-q95", "q95-q100"))
  expect_equal(m_miss$n, c(3L, 1L, 0L, 0L, 0L))
  expect_equal(m_miss$NSE[1L], 1)
  expect_true(all(is.na(m_miss$NSE[2:5])))

  # Repeated thresholds (many tied zeros): shared boundary values go to lower band, leaving empty bands
  obs_ties = c(rep(0, 9L), 10)
  sim_ties = c(rep(0.1, 9L), 10.5)
  m_ties = flow_metrics(sim_ties, obs = obs_ties, by = "quantile")
  expect_equal(m_ties$n, c(9L, 0L, 0L, 0L, 1L))
  expect_true(all(is.na(m_ties$NSE[2:4])))
})


test_that("plot_cumulative retains visible NA gaps and uses a common paired sample across runs", {
  skip_if_not_installed("ggplot2")
  cfsd_to_kaf = 86400 / 43560 / 1000

  make_synth_run = function(daily_sim, daily_obs) {
    n_d = length(daily_sim)
    ts = data.frame(year = rep(2020L, n_d), month = rep(1L, n_d), day = seq_len(n_d), hour = rep(0L, n_d))
    obs_df = data.frame(year = ts$year, month = ts$month, day = ts$day, flow_cfs = daily_obs)
    structure(
      list(
        sim = daily_sim,
        forcings = list(`Z-1` = ts),
        daily_flow = obs_df,
        dt_hours = 24L,
        localflow_logic = TRUE,
        .return_inst = TRUE
      ),
      class = "nwsrfs_run"
    )
  }

  # Single run with an interior missing observed day (day 3)
  r1 = make_synth_run(c(10, 20, 30, 40, 50), c(10, 15, NA, 35, 45))
  p_flow = plot_cumulative(r1, type = "flow", spinup_years = 0L)
  p_err = plot_cumulative(r1, type = "error", spinup_years = 0L)

  df_flow = p_flow$data
  obs_kaf = df_flow$kaf[df_flow$series == "Observed"]
  sim_kaf = df_flow$kaf[df_flow$series == "Simulated"]
  err_kaf = p_err$data$kaf

  expect_equal(obs_kaf, c(10, 25, NA, 60, 105) * cfsd_to_kaf)
  expect_equal(sim_kaf, c(10, 30, NA, 70, 120) * cfsd_to_kaf)
  expect_equal(err_kaf, c(0, 5, NA, 10, 15) * cfsd_to_kaf)
  expect_equal(err_kaf, sim_kaf - obs_kaf)
  # ggplot_build succeeds cleanly and preserves NA rows at gap dates
  expect_true(anyNA(ggplot2::ggplot_build(p_flow)$data[[1L]]$y))
  expect_true(anyNA(ggplot2::ggplot_build(p_err)$data[[2L]]$y))

  # Multiple runs with DIFFERENT missing days pair on the common valid days (days 1, 2, 5)
  ra = make_synth_run(c(10, 20, NA, 40, 50), c(10, 15, 25, 35, 45))
  rb = make_synth_run(c(12, 22, 32, NA, 52), c(10, 15, 25, 35, 45))
  p_multi_flow = plot_cumulative(list(A = ra, B = rb), type = "flow", spinup_years = 0L)
  p_multi_err = plot_cumulative(list(A = ra, B = rb), type = "error", spinup_years = 0L)

  mf = p_multi_flow$data
  me = p_multi_err$data
  expect_equal(mf$kaf[mf$series == "Observed"], c(10, 25, NA, NA, 70) * cfsd_to_kaf)
  expect_equal(mf$kaf[mf$series == "A"], c(10, 30, NA, NA, 80) * cfsd_to_kaf)
  expect_equal(mf$kaf[mf$series == "B"], c(12, 34, NA, NA, 86) * cfsd_to_kaf)
  expect_equal(me$kaf[me$series == "A"], c(0, 5, NA, NA, 10) * cfsd_to_kaf)
  expect_equal(me$kaf[me$series == "B"], c(2, 9, NA, NA, 16) * cfsd_to_kaf)
})
