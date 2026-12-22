test_that("adjustq with simulation runs without error (data.frame and nwsrfs_run)", {
  run = load_example("NRKW1")
  sim_df = data.frame(
    run$forcings[[1]][, c("year", "month", "day", "hour")],
    flow_cfs = run$sim
  )

  result = adjustq(
    daily_flow = nrkw1_daily_flow,
    inst_flow = nrkw1_inst_flow,
    sim = sim_df
  )
  result_run = adjustq(
    daily_flow = nrkw1_daily_flow,
    inst_flow = nrkw1_inst_flow,
    sim = run
  )

  expect_true(is.data.frame(result))
  expect_equal(names(result), c("datetime", "flow_cfs"))
  expect_true(nrow(result) == 62821L)
  expect_false(anyNA(result$flow_cfs))
  expect_true(all(result$flow_cfs >= 0))
  expect_equal(result, result_run)
})


test_that("adjustq without simulation requires explicit dt_hours and example defaults to 6L", {
  expect_error(
    adjustq(daily_flow = nrkw1_daily_flow, inst_flow = nrkw1_inst_flow, sim = NULL),
    "dt_hours.*required"
  )

  result = adjustq(
    daily_flow = nrkw1_daily_flow,
    inst_flow = nrkw1_inst_flow,
    sim = NULL,
    dt_hours = 6L
  )
  result_ex_default = adjustq_load_example(sim = FALSE)
  result_ex_explicit = adjustq_load_example(sim = FALSE, dt_hours = 6L)
  result_ex_3hr = adjustq_load_example(sim = FALSE, dt_hours = 3L)

  expect_true(is.data.frame(result))
  expect_equal(nrow(result), 62820L)
  expect_false(anyNA(result$flow_cfs))
  expect_true(all(result$flow_cfs >= 0))
  expect_equal(result, result_ex_default)
  expect_equal(result, result_ex_explicit)
  expect_equal(unique(as.numeric(diff(result_ex_3hr$datetime), units = "hours")), 3)
})


test_that("adjustq supports all 7 input combinations across all 8 timesteps", {
  supported_dts = c(1L, 2L, 3L, 4L, 6L, 8L, 12L, 24L)
  daily_dates = seq(as.Date("2020-01-01"), as.Date("2020-01-08"), by = "1 day")
  target_daily = 100 + 25 * sin(seq_len(length(daily_dates)) * 0.6)
  daily_df = data.frame(
    year = as.integer(format(daily_dates, "%Y")),
    month = as.integer(format(daily_dates, "%m")),
    day = as.integer(format(daily_dates, "%d")),
    flow_cfs = target_daily
  )

  inst_dts_full = seq(
    as.POSIXct("2020-01-01 00:00:00", tz = "UTC"),
    as.POSIXct("2020-01-09 00:00:00", tz = "UTC"),
    by = 3600
  )
  inst_vals = 95 + 30 * sin(seq_along(inst_dts_full) * 2 * pi / 24)
  drop_small = inst_dts_full >= as.POSIXct("2020-01-03 06:00:00", tz = "UTC") &
    inst_dts_full <= as.POSIXct("2020-01-03 18:00:00", tz = "UTC")
  drop_large = inst_dts_full >= as.POSIXct("2020-01-05 00:00:00", tz = "UTC") &
    inst_dts_full <= as.POSIXct("2020-01-06 18:00:00", tz = "UTC")
  inst_keep = !(drop_small | drop_large)
  inst_dts = inst_dts_full[inst_keep]
  inst_df = data.frame(
    year = as.integer(format(inst_dts, "%Y")),
    month = as.integer(format(inst_dts, "%m")),
    day = as.integer(format(inst_dts, "%d")),
    hour = as.integer(format(inst_dts, "%H")),
    flow_cfs = inst_vals[inst_keep]
  )

  daily_volume_check = function(res_df, dt_hr) {
    if (dt_hr == 24L) {
      return(data.frame(date = as.Date(res_df$datetime), daily_mean = res_df$flow_cfs))
    }
    k = 24L %/% dt_hr
    t_sec = as.numeric(res_df$datetime)
    is_mid = t_sec %% 86400 == 0
    dts = as.Date(res_df$datetime)
    idx0 = which(is_mid)
    valid = idx0[idx0 + k <= nrow(res_df)]
    means = vapply(valid, \(i0) {
      (0.5 * res_df$flow_cfs[i0] +
        sum(res_df$flow_cfs[(i0 + 1L):(i0 + k - 1L)]) +
        0.5 * res_df$flow_cfs[i0 + k]) / k
    }, numeric(1L))
    data.frame(date = dts[valid], daily_mean = means)
  }

  for (dt_hr in supported_dts) {
    sim_dts = seq(
      as.POSIXct("2020-01-01 00:00:00", tz = "UTC"),
      as.POSIXct("2020-01-09 00:00:00", tz = "UTC") - dt_hr * 3600,
      by = dt_hr * 3600
    )
    sim_df = data.frame(
      year = as.integer(format(sim_dts, "%Y")),
      month = as.integer(format(sim_dts, "%m")),
      day = as.integer(format(sim_dts, "%d")),
      hour = as.integer(format(sim_dts, "%H")),
      flow_cfs = 80 + 20 * cos(seq_along(sim_dts) * 2 * pi / (24 / dt_hr))
    )
    b = max(2L, 24L %/% dt_hr)

    # 1. Daily only
    r_d = adjustq(daily_flow = daily_df, dt_hours = dt_hr)
    expect_equal(unique(as.numeric(diff(r_d$datetime), units = "hours")), dt_hr)
    expect_false(anyNA(r_d$flow_cfs))
    expected_d_len = length(daily_dates) * (24L %/% dt_hr)
    expect_equal(nrow(r_d), expected_d_len)

    # 2. Instantaneous only (contains gaps -> retains NAs and warns once)
    expect_warning(
      r_i <- adjustq(inst_flow = inst_df, dt_hours = dt_hr),
      "missing timestep"
    )
    expect_equal(unique(as.numeric(diff(r_i$datetime), units = "hours")), dt_hr)
    expect_true(anyNA(r_i$flow_cfs))

    # 3. Simulation only (exact passthrough, infers dt_hours)
    r_s = adjustq(sim = sim_df)
    expect_equal(r_s$datetime, sim_dts)
    expect_equal(r_s$flow_cfs, sim_df$flow_cfs)

    # 4. Daily + instantaneous
    r_di = adjustq(
      daily_flow = daily_df,
      inst_flow = inst_df,
      dt_hours = dt_hr,
      error_tol = 0.01,
      max_iterations = 25L
    )
    expect_equal(unique(as.numeric(diff(r_di$datetime), units = "hours")), dt_hr)
    expect_false(anyNA(r_di$flow_cfs))
    td_di = merge(
      daily_volume_check(r_di, dt_hr),
      data.frame(date = daily_dates, obs = target_daily),
      by = "date"
    )
    expect_lt(max(abs(td_di$daily_mean - td_di$obs) / td_di$obs), 0.02)

    # 5. Daily + simulation
    r_ds = adjustq(
      daily_flow = daily_df,
      sim = sim_df,
      error_tol = 0.01,
      max_iterations = 25L
    )
    expect_equal(unique(as.numeric(diff(r_ds$datetime), units = "hours")), dt_hr)
    expect_false(anyNA(r_ds$flow_cfs))
    td_ds = merge(
      daily_volume_check(r_ds, dt_hr),
      data.frame(date = daily_dates, obs = target_daily),
      by = "date"
    )
    expect_lt(max(abs(td_ds$daily_mean - td_ds$obs) / td_ds$obs), 0.02)

    # 6. Instantaneous + simulation
    r_is = adjustq(inst_flow = inst_df, sim = sim_df, blend = b)
    expect_equal(unique(as.numeric(diff(r_is$datetime), units = "hours")), dt_hr)
    expect_false(anyNA(r_is$flow_cfs))

    # 7. All three (auto vs explicit dt_hours)
    r_all = adjustq(
      daily_flow = daily_df,
      inst_flow = inst_df,
      sim = sim_df,
      blend = b,
      error_tol = 0.01,
      max_iterations = 25L
    )
    r_all_exp = adjustq(
      daily_flow = daily_df,
      inst_flow = inst_df,
      sim = sim_df,
      blend = b,
      error_tol = 0.01,
      max_iterations = 25L,
      dt_hours = dt_hr
    )
    expect_equal(r_all, r_all_exp)
    expect_false(anyNA(r_all$flow_cfs))
    td_all = merge(
      daily_volume_check(r_all, dt_hr),
      data.frame(date = daily_dates, obs = target_daily),
      by = "date"
    )
    expect_lt(max(abs(td_all$daily_mean - td_all$obs) / td_all$obs), 0.02)
  }
})


test_that("adjustq supports Date/POSIXct columns and 15-minute snapping rules", {
  # Daily with Date column + inst with sub-hourly POSIXct + sim with POSIXct
  daily_df = data.frame(
    date = as.Date(c("2020-01-01", "2020-01-02")),
    flow_cfs = c(100, 120)
  )
  # Test exact 15-min boundary, tie favoring earlier, and nearest-zero/NA not skipping to farther positive
  inst_df = data.frame(
    datetime = as.POSIXct(
      c(
        "2020-01-01 05:44:59", # > 15 min from 06:00 -> ignored
        "2020-01-01 05:45:00", # exact 15 min from 06:00 -> accepted (10)
        "2020-01-01 11:50:00", # tie at 12:00 (-10 min) -> earlier wins (20)
        "2020-01-01 12:10:00", # tie at 12:00 (+10 min) -> loses (999)
        "2020-01-01 17:55:00", # nearest to 18:00 (-5 min) is 0 -> unavailable, must NOT pick 18:10
        "2020-01-01 18:10:00", # farther positive (+10 min) -> must NOT be used
        "2020-01-01 23:55:00", # nearest to 00:00 (-5 min) is NA -> unavailable, must NOT pick 00:10
        "2020-01-02 00:10:00", # farther positive (+10 min) -> must NOT be used
        "2020-01-02 06:15:00", # exact +15 min from 06:00 -> accepted (30)
        "2020-01-02 12:15:01"  # > 15 min from 12:00 -> ignored
      ),
      tz = "UTC"
    ),
    flow_cfs = c(5, 10, 20, 999, 0, 50, NA_real_, 60, 30, 70)
  )

  expect_warning(
    res_inst <- adjustq(inst_flow = inst_df, dt_hours = 6L),
    "missing timestep"
  )
  expect_equal(
    res_inst$datetime,
    seq(
      as.POSIXct("2020-01-01 00:00:00", tz = "UTC"),
      as.POSIXct("2020-01-02 18:00:00", tz = "UTC"),
      by = "6 hours"
    )
  )
  expect_equal(res_inst$flow_cfs, c(NA, 10, 20, NA, NA, 30, NA, NA))

  # Daily with midnight POSIXct matches Date input identically
  daily_posix = data.frame(
    datetime = as.POSIXct(c("2020-01-01 00:00:00", "2020-01-02 00:00:00"), tz = "UTC"),
    flow_cfs = c(100, 120)
  )
  expect_equal(
    adjustq(daily_flow = daily_df, dt_hours = 6L),
    adjustq(daily_flow = daily_posix, dt_hours = 6L)
  )

  # Non-midnight daily POSIXct is rejected
  bad_daily = data.frame(
    datetime = as.POSIXct(c("2020-01-01 00:00:00", "2020-01-02 00:00:01"), tz = "UTC"),
    flow_cfs = c(100, 120)
  )
  expect_error(adjustq(daily_flow = bad_daily, dt_hours = 6L), "midnight")

  # Mismatched timezones across POSIXct sources are rejected
  sim_la = data.frame(
    datetime = seq(
      as.POSIXct("2020-01-01 00:00:00", tz = "America/Los_Angeles"),
      by = "6 hours",
      length.out = 4
    ),
    flow_cfs = rep(80, 4)
  )
  expect_error(
    adjustq(daily_flow = daily_posix, sim = sim_la),
    "same timezone"
  )
})


test_that("adjustq covers union periods without sim extrapolation and warns on NA gaps", {
  # Daily covers Jan 1-3; sim covers Jan 2 only (no sim edge extrapolation)
  daily_df = data.frame(
    date = as.Date(c("2020-01-01", "2020-01-02", "2020-01-03")),
    flow_cfs = c(100, 200, 300)
  )
  sim_df = data.frame(
    datetime = seq(
      as.POSIXct("2020-01-02 00:00:00", tz = "UTC"),
      as.POSIXct("2020-01-02 18:00:00", tz = "UTC"),
      by = "6 hours"
    ),
    flow_cfs = c(50, 60, 70, 80)
  )
  res_partial = adjustq(daily_flow = daily_df, sim = sim_df, max_iterations = 0L)
  expect_equal(min(res_partial$datetime), as.POSIXct("2020-01-01 06:00:00", tz = "UTC"))
  expect_equal(max(res_partial$datetime), as.POSIXct("2020-01-04 00:00:00", tz = "UTC"))
  expect_equal(res_partial$flow_cfs[1:3], c(100, 100, 100)) # Jan 1 daily fallback
  expect_equal(res_partial$flow_cfs[4:7], c(50, 60, 70, 80)) # Jan 2 sim
  expect_equal(res_partial$flow_cfs[8:12], c(200, 300, 300, 300, 300)) # Jan 3 00:00 = Jan 2 daily, then Jan 3 daily

  # Daily Jan 1 and Jan 3 with Jan 2 missing -> Jan 2 rows remain NA and warn
  daily_gap = data.frame(
    date = as.Date(c("2020-01-01", "2020-01-03")),
    flow_cfs = c(100, 300)
  )
  expect_warning(
    res_gap <- adjustq(daily_flow = daily_gap, dt_hours = 6L),
    "4 missing timestep"
  )
  expect_equal(nrow(res_gap), 12L)
  expect_equal(sum(is.na(res_gap$flow_cfs)), 4L)
  expect_true(all(is.na(res_gap$flow_cfs[5:8])))

  # Off-grid inst-only at 03:00 and 09:00 with dt_hours = 6 -> midnight phase -> all NA + warning
  inst_off = data.frame(
    datetime = as.POSIXct(c("2020-01-01 03:00:00", "2020-01-01 09:00:00"), tz = "UTC"),
    flow_cfs = c(50, 60)
  )
  expect_warning(
    res_off <- adjustq(inst_flow = inst_off, dt_hours = 6L),
    "3 missing timestep"
  )
  expect_equal(
    res_off$datetime,
    as.POSIXct(c("2020-01-01 00:00:00", "2020-01-01 06:00:00", "2020-01-01 12:00:00"), tz = "UTC")
  )
  expect_true(all(is.na(res_off$flow_cfs)))

  # Inst extending before and after sim retains outer obs and leaves intervening gaps NA
  inst_wide = data.frame(
    datetime = as.POSIXct(
      c("2020-01-01 00:00:00", "2020-01-02 00:00:00", "2020-01-02 18:00:00", "2020-01-03 18:00:00"),
      tz = "UTC"
    ),
    flow_cfs = c(40, 55, 75, 90)
  )
  expect_warning(
    res_wide <- adjustq(inst_flow = inst_wide, sim = sim_df, blend = 10L),
    "6 missing timestep"
  )
  expect_equal(res_wide$flow_cfs[1L], 40)
  expect_equal(res_wide$flow_cfs[nrow(res_wide)], 90)
  expect_true(all(is.na(res_wide$flow_cfs[2:4])))
  expect_true(all(is.na(res_wide$flow_cfs[9:11])))

  # All-NA observation tables still determine grid bounds and warn
  all_na_daily = data.frame(
    date = as.Date(c("2020-01-01", "2020-01-02")),
    flow_cfs = c(NA, NA)
  )
  expect_warning(
    res_all_na <- adjustq(daily_flow = all_na_daily, dt_hours = 12L),
    "4 missing timestep"
  )
  expect_equal(nrow(res_all_na), 4L)
  expect_true(all(is.na(res_all_na$flow_cfs)))
})


test_that("adjustq gap filling preserves endpoints and requires simulation support", {
  dts = seq(as.POSIXct("2020-01-01 00:00:00", tz = "UTC"), by = "6 hours", length.out = 20)
  sim_df = data.frame(datetime = dts, flow_cfs = c(rep(0, 6), rep(10, 14)))

  # Small gap where sim == 0 at endpoints falls back to difference and preserves endpoints
  inst_small = data.frame(
    datetime = dts[c(1, 5, 6:20)],
    flow_cfs = c(10, 20, rep(12, 15))
  )
  res_zero_sim = adjustq(inst_flow = inst_small, sim = sim_df, blend = 10L)
  expect_false(anyNA(res_zero_sim$flow_cfs))
  expect_equal(res_zero_sim$flow_cfs[1], 10)
  expect_equal(res_zero_sim$flow_cfs[5], 20)
  expect_equal(res_zero_sim$flow_cfs[2:4], c(12.5, 15, 17.5))

  # Large gap with period == blend must NOT overwrite observed endpoints
  sim_const = data.frame(datetime = dts[1:10], flow_cfs = rep(10, 10))
  inst_eq_blend = data.frame(
    datetime = dts[c(1, 5, 10)],
    flow_cfs = c(40, 80, 50)
  )
  res_eq = adjustq(inst_flow = inst_eq_blend, sim = sim_const, blend = 4L)
  expect_equal(res_eq$flow_cfs[1], 40)
  expect_equal(res_eq$flow_cfs[5], 80)
  expect_equal(res_eq$flow_cfs[10], 50)
  # Front window wins over back window in overlap (gap 1..5 has length 4 == blend)
  expect_equal(res_eq$flow_cfs[2:4], c(10 + 0.75 * 30, 10 + 0.5 * 30, 10 + 0.25 * 30))

  # blend = 0 disables gap adjustment while preserving observed endpoints
  res_b0 = adjustq(inst_flow = inst_eq_blend, sim = sim_const, blend = 0L)
  expect_equal(res_b0$flow_cfs[c(1, 5, 10)], c(40, 80, 50))
  expect_equal(res_b0$flow_cfs[2:4], c(10, 10, 10))
  expect_equal(res_b0$flow_cfs[6:9], c(10, 10, 10, 10))

  # Small gap without sim at an endpoint is skipped (not filled with NA over observed)
  sim_short = data.frame(datetime = dts[3:10], flow_cfs = rep(10, 8))
  inst_span = data.frame(datetime = dts[c(1, 4, 10)], flow_cfs = c(40, 80, 50))
  expect_warning(
    res_skip <- adjustq(inst_flow = inst_span, sim = sim_short, blend = 5L),
    "1 missing timestep"
  )
  expect_equal(res_skip$flow_cfs[1], 40)
  expect_true(is.na(res_skip$flow_cfs[2]))
  expect_equal(res_skip$flow_cfs[3], 10)
  expect_equal(res_skip$flow_cfs[4], 80)
})


test_that("adjustq daily matching handles 24h direct assignment, phase shifts, and exact midnight", {
  # 24-hour direct daily assignment vs max_iterations = 0
  daily_df = data.frame(
    date = as.Date(c("2020-01-01", "2020-01-02", "2020-01-03")),
    flow_cfs = c(100, NA_real_, 0)
  )
  inst_df = data.frame(
    datetime = as.POSIXct(c("2020-01-01 00:00:00", "2020-01-02 00:00:00"), tz = "UTC"),
    flow_cfs = c(120, 150)
  )
  sim_df = data.frame(
    datetime = as.POSIXct(
      c("2020-01-01 00:00:00", "2020-01-02 00:00:00", "2020-01-03 00:00:00"),
      tz = "UTC"
    ),
    flow_cfs = c(90, 80, 0)
  )

  res_24 = adjustq(daily_flow = daily_df, inst_flow = inst_df, sim = sim_df, max_iterations = 15L)
  expect_equal(res_24$flow_cfs, c(100, 150, 0))

  res_24_noiter = adjustq(daily_flow = daily_df, inst_flow = inst_df, sim = sim_df, max_iterations = 0L)
  expect_equal(res_24_noiter$flow_cfs, c(120, 150, 0))

  # Phase-shifted 12h sim (06:00/18:00) preserves phase over union and matches complete days
  sim_12_shift = data.frame(
    datetime = seq(
      as.POSIXct("2020-01-02 06:00:00", tz = "UTC"),
      as.POSIXct("2020-01-03 18:00:00", tz = "UTC"),
      by = "12 hours"
    ),
    flow_cfs = c(80, 120, 60, 140)
  )
  daily_3 = data.frame(
    date = as.Date(c("2020-01-01", "2020-01-02", "2020-01-03")),
    flow_cfs = c(50, 200, 100)
  )
  res_shift = adjustq(daily_flow = daily_3, sim = sim_12_shift)
  expect_equal(
    res_shift$datetime,
    seq(
      as.POSIXct("2020-01-01 06:00:00", tz = "UTC"),
      as.POSIXct("2020-01-03 18:00:00", tz = "UTC"),
      by = "12 hours"
    )
  )
  expect_equal(res_shift$flow_cfs, c(50, 50, 160, 240, 60, 140))

  # Exact midnight detection: 00:30 start has hour == 0 but is NOT midnight -> arithmetic mean
  sim_0030 = data.frame(
    datetime = seq(
      as.POSIXct("2020-01-01 00:30:00", tz = "UTC"),
      as.POSIXct("2020-01-02 18:30:00", tz = "UTC"),
      by = "6 hours"
    ),
    flow_cfs = c(10, 20, 30, 40, 50, 50, 50, 50)
  )
  daily_2 = data.frame(
    date = as.Date(c("2020-01-01", "2020-01-02")),
    flow_cfs = c(50, 100)
  )
  res_0030 = adjustq(daily_flow = daily_2, sim = sim_0030)
  # Day 1 arithmetic mean = 25 -> ratio 2 -> (20, 40, 60, 80); Day 2 mean = 50 -> ratio 2 -> (100, ...)
  expect_equal(res_0030$flow_cfs, c(20, 40, 60, 80, 100, 100, 100, 100))
})


test_that("adjustq strictly validates inputs and does not mutate caller data", {
  daily_ok = data.frame(
    date = as.Date(c("2020-01-01", "2020-01-02")),
    flow_cfs = c(100, 120)
  )
  inst_ok = data.frame(
    datetime = as.POSIXct(c("2020-01-01 00:00:00", "2020-01-01 06:00:00"), tz = "UTC"),
    flow_cfs = c(90, 110)
  )
  sim_ok = data.frame(
    datetime = as.POSIXct(c("2020-01-01 00:00:00", "2020-01-01 06:00:00"), tz = "UTC"),
    flow_cfs = c(85, 105)
  )

  # All sources NULL
  expect_error(adjustq(), "at least one")

  # Fewer than 2 rows
  expect_error(adjustq(daily_flow = daily_ok[1, , drop = FALSE], dt_hours = 6L), "at least two")
  expect_error(adjustq(inst_flow = inst_ok[0, , drop = FALSE], dt_hours = 6L), "at least two")
  expect_error(adjustq(sim = sim_ok[1, , drop = FALSE]), "at least two")

  # Duplicate / reversed / NA timestamps
  expect_error(
    adjustq(daily_flow = data.frame(date = as.Date(c("2020-01-01", "2020-01-01")), flow_cfs = c(10, 20)), dt_hours = 6L),
    "unique"
  )
  expect_error(
    adjustq(daily_flow = data.frame(date = as.Date(c("2020-01-02", "2020-01-01")), flow_cfs = c(10, 20)), dt_hours = 6L),
    "increasing"
  )
  expect_error(
    adjustq(daily_flow = data.frame(date = as.Date(c("2020-01-01", NA)), flow_cfs = c(10, 20)), dt_hours = 6L),
    "NA"
  )
  expect_error(
    adjustq(daily_flow = data.frame(year = c(2020, 2020), month = c(2, 3), day = c(30, 1), flow_cfs = c(10, 20)), dt_hours = 6L),
    "invalid calendar"
  )

  # Invalid flows (negative, Inf, NA in sim, boolean, character)
  expect_error(
    adjustq(daily_flow = data.frame(date = daily_ok$date, flow_cfs = c(-1, 10)), dt_hours = 6L),
    "non-negative"
  )
  expect_error(
    adjustq(daily_flow = data.frame(date = daily_ok$date, flow_cfs = c(Inf, 10)), dt_hours = 6L),
    "finite"
  )
  expect_error(
    adjustq(sim = data.frame(datetime = sim_ok$datetime, flow_cfs = c(NA_real_, 10))),
    "finite"
  )
  expect_error(
    adjustq(daily_flow = data.frame(date = daily_ok$date, flow_cfs = c(TRUE, FALSE)), dt_hours = 6L),
    "numeric"
  )
  expect_error(
    adjustq(daily_flow = data.frame(date = daily_ok$date, flow_cfs = c("10", "20")), dt_hours = 6L),
    "numeric"
  )

  # Invalid scalar options and dt_hours
  expect_error(adjustq(daily_flow = daily_ok, dt_hours = 5L), "Unsupported dt_hours")
  expect_error(adjustq(daily_flow = daily_ok, dt_hours = 0L), "Unsupported|positive integer")
  expect_error(adjustq(sim = sim_ok, dt_hours = 12L), "step by exactly 12 hour")
  expect_error(adjustq(daily_flow = daily_ok, dt_hours = 6L, blend = 1.5), "non-negative integer")
  expect_error(adjustq(daily_flow = daily_ok, dt_hours = 6L, blend = TRUE), "non-negative integer")
  expect_error(adjustq(daily_flow = daily_ok, dt_hours = 6L, max_iterations = -1L), "non-negative integer")
  expect_error(adjustq(daily_flow = daily_ok, dt_hours = 6L, error_tol = -0.01), "non-negative")
  expect_error(adjustq(daily_flow = daily_ok, dt_hours = 6L, interp_type = "linear"), "interp_type")

  # Caller inputs are not mutated
  daily_copy = daily_ok
  inst_copy = inst_ok
  sim_copy = sim_ok
  invisible(adjustq(daily_flow = daily_ok, inst_flow = inst_ok, sim = sim_ok))
  expect_identical(daily_ok, daily_copy)
  expect_identical(inst_ok, inst_copy)
  expect_identical(sim_ok, sim_copy)
})
