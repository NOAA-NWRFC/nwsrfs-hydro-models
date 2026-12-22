# %%
# AdjustQ: Replicates the CHPS FEWS AdjustQ tool
# Used as preprocessing step to create upstream flow for Lag-K reaches

#' AdjustQ: Create upstream flow timeseries from observations and simulation
#'
#' Replicates the CHPS FEWS AdjustQ tool, combining any non-empty subset of
#' daily mean observations (`daily_flow`), instantaneous gauge observations
#' (`inst_flow`), and simulated discharge (`sim`) onto one evenly spaced output
#' time axis at `1`, `2`, `3`, `4`, `6`, `8`, `12`, or `24`-hour timesteps.
#'
#' @details
#' At least one of `daily_flow`, `inst_flow`, or `sim` must be supplied. All
#' seven non-empty combinations are supported:
#' - Single-input calls map that input onto the regular output time axis without
#'   gap filling or daily volume matching.
#' - Gap filling runs when both `inst_flow` and `sim` are supplied and
#'   `blend > 0`.
#' - Daily volume matching runs when `daily_flow` and at least one other input
#'   are supplied and `max_iterations > 0`.
#'
#' Output timestamps cover the union of all supplied input periods (including
#' full calendar days for `daily_flow` and rows whose observed flows are `NA`),
#' aligned to `sim`'s time-of-day offset when `sim` is supplied or midnight
#' (`00:00:00`) otherwise. Simulation values are never extrapolated beyond the
#' supplied simulation timestamps. Flows are assembled in priority order:
#' snapped instantaneous observations (nearest reading within 15 minutes,
#' treating zero or `NA` as unavailable), gap-filled simulation, unadjusted
#' simulation, and expanded daily means, followed by daily volume matching and
#' clipping negative values to zero. Output rows with no available flow remain
#' `NA` and trigger a single warning reporting the missing count.
#'
#' **Breaking change in 1.1.0:** `dt_hours` is now required whenever
#' `sim = NULL` (previously `adjustq()` defaulted to `6L`). Calls without
#' simulation must specify `dt_hours` explicitly, e.g.
#' `adjustq(daily_flow, inst_flow, dt_hours = 6L)`.
#'
#' @param daily_flow Optional `data.frame` of daily mean observations containing
#'   `flow_cfs` and either a `date` (`Date` or midnight `POSIXct`), a `datetime`
#'   (midnight `POSIXct`), or integer `year`, `month`, `day` columns. Must have
#'   at least two rows with valid, unique, strictly increasing dates and
#'   non-negative numeric flows (`NA` allowed). Default `NULL`.
#' @param inst_flow Optional `data.frame` of instantaneous gauge observations
#'   containing `flow_cfs` and either a `datetime` (`POSIXct`) column or integer
#'   `year`, `month`, `day`, `hour` columns. Using a `POSIXct` `datetime` column
#'   supports sub-hourly readings for the 15-minute snapping window. Must have
#'   at least two rows with valid, unique, strictly increasing timestamps and
#'   non-negative numeric flows (`NA` allowed). Default `NULL`.
#' @param sim Optional simulated flow: a `data.frame` containing `flow_cfs` and
#'   either a `datetime` (`POSIXct`) column or integer `year`, `month`, `day`,
#'   `hour` columns, an `"nwsrfs_run"` object, or `NULL`. Must have at least two
#'   regularly spaced timestamps with finite, non-negative flows. Default `NULL`.
#' @param blend Non-negative integer; threshold separating short and long
#'   instantaneous observation gaps (in timesteps) and the linear blend window
#'   length for long gaps. Set `0L` to disable gap adjustment. Default `10L`.
#' @param interp_type `"ratio"` or `"difference"` for short-gap simulation
#'   adjustment. Default `"ratio"`.
#' @param error_tol Non-negative finite numeric; daily volume matching tolerance
#'   as a fraction (`0.01` = 1%). Default `0.01`.
#' @param max_iterations Non-negative integer; maximum passes for daily volume
#'   matching (`0L` disables daily volume matching, including direct 24-hour
#'   daily assignment). Default `15L`.
#' @param dt_hours Optional integer model timestep in hours (`1`, `2`, `3`, `4`,
#'   `6`, `8`, `12`, or `24`). Inferred from `sim` when `sim` is supplied and
#'   `dt_hours = NULL` (and validated against `sim` when supplied). **Required**
#'   when `sim = NULL`.
#'
#' @return A `data.frame` with columns `datetime` (`POSIXct`) and `flow_cfs`
#'   (adjusted discharge in cfs; missing steps remain `NA`).
#' @examples
#' # With simulation (dt_hours inferred from the 6-hour simulation)
#' run = load_example("NRKW1")
#' aq_sim = adjustq(
#'   daily_flow = nrkw1_daily_flow,
#'   inst_flow = nrkw1_inst_flow,
#'   sim = run
#' )
#' head(aq_sim)
#'
#' # Without simulation: dt_hours must be supplied explicitly (breaking change in 1.1.0)
#' aq_obs = adjustq(
#'   daily_flow = nrkw1_daily_flow,
#'   inst_flow = nrkw1_inst_flow,
#'   dt_hours = 6L
#' )
#' head(aq_obs)
#'
#' # Daily-only or Date/POSIXct inputs are also supported
#' daily_sub = data.frame(
#'   date = as.Date(c("2020-01-01", "2020-01-02", "2020-01-03")),
#'   flow_cfs = c(100, 120, 110)
#' )
#' adjustq(daily_flow = daily_sub, dt_hours = 6L)
#' @export
adjustq = function(
  daily_flow = NULL,
  inst_flow = NULL,
  sim = NULL,
  blend = 10L,
  interp_type = "ratio",
  error_tol = 0.01,
  max_iterations = 15L,
  dt_hours = NULL
) {
  if (is.null(daily_flow) && is.null(inst_flow) && is.null(sim)) {
    stop(
      "adjustq(): at least one of 'daily_flow', 'inst_flow', or 'sim' must be supplied.",
      call. = FALSE
    )
  }

  # Validate tuning parameters
  if (
    !is.character(interp_type) ||
      length(interp_type) != 1L ||
      is.na(interp_type) ||
      !interp_type %in% c("ratio", "difference")
  ) {
    stop("adjustq(): 'interp_type' must be 'ratio' or 'difference'.", call. = FALSE)
  }
  blend = .adjustq_nonneg_int(blend, "blend")
  max_iterations = .adjustq_nonneg_int(max_iterations, "max_iterations")
  if (
    is.logical(error_tol) ||
      !is.numeric(error_tol) ||
      length(error_tol) != 1L ||
      !is.finite(error_tol) ||
      error_tol < 0
  ) {
    stop("adjustq(): 'error_tol' must be a finite, non-negative number.", call. = FALSE)
  }
  error_tol = as.double(error_tol)

  # Parse and validate supplied sources
  daily_src = if (!is.null(daily_flow)) {
    .parse_adjustq_daily(daily_flow)
  } else {
    NULL
  }
  inst_src = if (!is.null(inst_flow)) {
    .parse_adjustq_subdaily(inst_flow, label = "inst_flow", allow_missing = TRUE)
  } else {
    NULL
  }
  sim_src = if (!is.null(sim)) {
    .parse_adjustq_sim(sim)
  } else {
    NULL
  }

  # Enforce a single timezone convention across all supplied sources
  tz_tags = c(
    if (!is.null(daily_src)) daily_src$tz else NA_character_,
    if (!is.null(inst_src)) inst_src$tz else NA_character_,
    if (!is.null(sim_src)) sim_src$tz else NA_character_
  )
  explicit_tzs = unique(tz_tags[!is.na(tz_tags)])
  if (length(explicit_tzs) > 1L) {
    stop(
      "adjustq(): 'daily_flow', 'inst_flow', and 'sim' must use the same timezone.",
      call. = FALSE
    )
  }
  out_tz = if (length(explicit_tzs) == 1L) explicit_tzs else "UTC"

  # Finalize daily epoch seconds in the resolved timezone (for Date / YMD inputs)
  if (!is.null(daily_src) && is.null(daily_src$t_sec)) {
    daily_src$t_sec = .dates_to_t_sec(daily_src$dates, out_tz)
  }

  # Resolve and validate timestep
  dt_hours = .resolve_adjustq_dt_hours(sim_src, dt_hours)

  # Build one regular output time axis covering all supplied sources
  grid = .build_adjustq_grid(daily_src, inst_src, sim_src, dt_hours, out_tz)
  grid_sec = grid$t_sec
  grid_dt = grid$datetime

  # Map each supplied source independently onto the shared time axis
  observed = .format_inst_flow(inst_src, grid_sec, tol_sec = 900)
  simulated = .format_sim_flow(sim_src, grid_sec)
  daily_step = .format_daily_flow(daily_src, grid_sec, dt_hours, out_tz)

  # Assemble in priority order: inst -> gap-adjusted -> observed -> sim -> daily
  adj = observed

  if (!is.null(inst_src) && !is.null(sim_src)) {
    adj = .adjustq_fill_gaps(
      adj = adj,
      observed = observed,
      simulated = simulated,
      blend = blend,
      interp_type = interp_type
    )
  }

  na_adj = is.na(adj)
  if (any(na_adj)) {
    adj[na_adj] = observed[na_adj]
    na_adj = is.na(adj)
  }
  if (any(na_adj)) {
    adj[na_adj] = simulated[na_adj]
    na_adj = is.na(adj)
  }
  if (any(na_adj)) {
    adj[na_adj] = daily_step[na_adj]
  }

  # Daily volume matching requires daily observations plus at least one other source
  if (!is.null(daily_src) && (!is.null(inst_src) || !is.null(sim_src))) {
    adj = .adjustq_daily(
      adj = adj,
      grid_sec = grid_sec,
      daily_src = daily_src,
      error_tol = error_tol,
      max_iterations = max_iterations,
      dt_hours = dt_hours,
      tz = out_tz
    )
  }

  # Clip negative calculated values to zero while preserving NA
  adj = pmax(adj, 0)

  missing_count = sum(is.na(adj))
  if (missing_count > 0L) {
    warning(
      "adjustq(): returned timeseries contains ",
      missing_count,
      " missing timestep(s) due to missing flow data.",
      call. = FALSE
    )
  }

  data.frame(datetime = grid_dt, flow_cfs = adj)
}


#' Load AdjustQ example
#'
#' Runs [adjustq()] using the bundled NRKW1 daily observations, instantaneous
#' observations, and (optionally) model simulation.
#'
#' @details
#' **Breaking change in 1.1.0:** when `sim = TRUE`, the bundled NRKW1
#' simulation inherits `load_example()`'s new `shift_sf = FALSE` default
#' (matching `nwsrfspy` 1.1.0). Pass a run from
#' `load_example("NRKW1", shift_sf = TRUE)` to [adjustq()] directly if you
#' need the historical NWRFC autocalibration shift.
#'
#' When `sim = FALSE`, the bundled NRKW1 example supplies its 6-hour timestep
#' (`dt_hours = 6L`) by default unless a different `dt_hours` is passed via
#' `...`, matching Python's `AdjustQ.load_example(sim=False)`. Direct calls to
#' [adjustq()] with `sim = NULL` still require `dt_hours` explicitly.
#'
#' @param sim Logical; include the bundled NRKW1 simulation (`TRUE`) or run an
#'   observation-only merge (`FALSE`). Default `TRUE`. When `FALSE`, `dt_hours`
#'   defaults to `6L` (the bundled NRKW1 observation timestep) unless overridden
#'   via `...`.
#' @param ... Additional arguments passed to [adjustq()] (such as `dt_hours`,
#'   `blend`, `interp_type`, `error_tol`, or `max_iterations`).
#'
#' @return A `data.frame` (see [adjustq()]).
#' @examples
#' # With simulation (dt_hours inferred as 6L)
#' aq_sim = adjustq_load_example(sim = TRUE)
#' head(aq_sim)
#'
#' # Without simulation (defaults to dt_hours = 6L for the bundled NRKW1 example)
#' aq_obs = adjustq_load_example(sim = FALSE)
#' head(aq_obs)
#' @export
adjustq_load_example = function(sim = TRUE, ...) {
  if (!is.logical(sim) || length(sim) != 1L || is.na(sim)) {
    stop("adjustq_load_example(): 'sim' must be TRUE or FALSE.", call. = FALSE)
  }

  dots = list(...)
  if (sim) {
    run = load_example("NRKW1")
    sim_df = data.frame(
      run$forcings[[1L]][, c("year", "month", "day", "hour")],
      flow_cfs = run$sim
    )
  } else {
    sim_df = NULL
    if (is.null(dots[["dt_hours"]])) {
      dots[["dt_hours"]] = 6L
    }
  }

  do.call(
    adjustq,
    c(
      list(
        daily_flow = nrkw1_daily_flow,
        inst_flow = nrkw1_inst_flow,
        sim = sim_df
      ),
      dots
    )
  )
}


# %%
# Internal: parameter, timezone, and source input validation helpers

.adjustq_nonneg_int = function(value, name) {
  if (
    is.logical(value) ||
      !is.numeric(value) ||
      length(value) != 1L ||
      !is.finite(value) ||
      value < 0 ||
      value != floor(value)
  ) {
    stop("adjustq(): '", name, "' must be a non-negative integer.", call. = FALSE)
  }
  as.integer(value)
}

.is_utc_tz = function(tz) {
  tz %in% c("UTC", "GMT", "Etc/UTC", "Etc/GMT")
}

.posix_tz = function(x) {
  tz = attr(x, "tzone")
  if (is.null(tz) || length(tz) == 0L || !nzchar(tz[1L])) {
    ""
  } else {
    tz[1L]
  }
}

.dates_to_t_sec = function(dates, tz) {
  if (.is_utc_tz(tz)) {
    as.numeric(dates) * 86400
  } else {
    as.numeric(as.POSIXct(paste0(format(dates, "%Y-%m-%d"), " 00:00:00"), tz = tz))
  }
}

.dates_from_t_sec = function(t_sec, tz) {
  if (.is_utc_tz(tz)) {
    structure(floor(t_sec / 86400), class = "Date")
  } else {
    lt = as.POSIXlt(as.POSIXct(t_sec, origin = "1970-01-01", tz = tz), tz = tz)
    as.Date(sprintf("%04d-%02d-%02d", lt$year + 1900L, lt$mon + 1L, lt$mday), format = "%Y-%m-%d")
  }
}

.normalize_t_sec = function(t_sec, tz) {
  if (.is_utc_tz(tz)) {
    floor(t_sec / 86400) * 86400
  } else {
    .dates_to_t_sec(.dates_from_t_sec(t_sec, tz), tz)
  }
}

.is_midnight_t_sec = function(t_sec, tz) {
  if (.is_utc_tz(tz)) {
    t_sec == floor(t_sec / 86400) * 86400
  } else {
    lt = as.POSIXlt(as.POSIXct(t_sec, origin = "1970-01-01", tz = tz), tz = tz)
    lt$hour == 0L & lt$min == 0L & lt$sec == 0
  }
}

.validate_adjustq_flow_col = function(df, label, allow_missing) {
  if (!"flow_cfs" %in% names(df)) {
    stop("adjustq(): '", label, "' must contain column 'flow_cfs'.", call. = FALSE)
  }
  vals = df$flow_cfs
  if (is.logical(vals)) {
    if (allow_missing && all(is.na(vals))) {
      vals = rep(NA_real_, length(vals))
    } else {
      stop(
        "adjustq(): '",
        label,
        "$flow_cfs' must contain real numeric flow values, not booleans.",
        call. = FALSE
      )
    }
  } else if (is.complex(vals) || !is.numeric(vals)) {
    stop(
      "adjustq(): '",
      label,
      "$flow_cfs' must contain real numeric flow values, not booleans.",
      call. = FALSE
    )
  }
  vals = as.double(vals)

  if (allow_missing) {
    checked = vals[!is.na(vals)]
    if (any(!is.finite(checked))) {
      stop(
        "adjustq(): '",
        label,
        "$flow_cfs' must contain only finite flow values or missing observations.",
        call. = FALSE
      )
    }
  } else {
    if (any(!is.finite(vals))) {
      stop(
        "adjustq(): '",
        label,
        "$flow_cfs' must contain only finite flow values.",
        call. = FALSE
      )
    }
    checked = vals
  }

  if (any(checked < 0)) {
    stop(
      "adjustq(): '",
      label,
      "$flow_cfs' flow values must be non-negative (zero is allowed).",
      call. = FALSE
    )
  }
  vals
}

.validate_ymd_columns = function(df, label, require_hour) {
  req_cols = if (require_hour) c("year", "month", "day", "hour") else c("year", "month", "day")
  missing_cols = setdiff(req_cols, names(df))
  if (length(missing_cols) > 0L) {
    stop(
      "adjustq(): '",
      label,
      "' is missing required time column(s): ",
      paste(missing_cols, collapse = ", "),
      ".",
      call. = FALSE
    )
  }
  for (col in req_cols) {
    vals = df[[col]]
    if (is.logical(vals) || !is.numeric(vals) || any(!is.finite(vals)) || any(vals != floor(vals))) {
      stop(
        "adjustq(): '",
        label,
        "' column '",
        col,
        "' must contain finite integer values.",
        call. = FALSE
      )
    }
  }

  yr = as.integer(df$year)
  mo = as.integer(df$month)
  dy = as.integer(df$day)
  hr = if (require_hour) as.integer(df$hour) else integer(nrow(df))

  if (any(mo < 1L | mo > 12L) || any(dy < 1L | dy > 31L) || any(hr < 0L | hr > 23L)) {
    stop("adjustq(): '", label, "' contains out-of-range calendar date/hour values.", call. = FALSE)
  }
  dates = as.Date(sprintf("%04d-%02d-%02d", yr, mo, dy), format = "%Y-%m-%d")
  if (anyNA(dates)) {
    stop("adjustq(): '", label, "' contains invalid calendar dates.", call. = FALSE)
  }
  list(dates = dates, hour = hr)
}

.validate_increasing_ts = function(t_sec, label) {
  if (anyNA(t_sec) || any(!is.finite(t_sec))) {
    stop("adjustq(): '", label, "' timestamps must not contain NA.", call. = FALSE)
  }
  if (any(diff(t_sec) <= 0)) {
    stop(
      "adjustq(): '",
      label,
      "' timestamps must be unique and sorted in strictly increasing order.",
      call. = FALSE
    )
  }
}

.parse_adjustq_daily = function(daily_flow) {
  if (!is.data.frame(daily_flow)) {
    stop("adjustq(): 'daily_flow' must be a data.frame.", call. = FALSE)
  }
  df = as.data.frame(daily_flow)
  if (nrow(df) < 2L) {
    stop("adjustq(): 'daily_flow' must contain at least two rows.", call. = FALSE)
  }
  flow_cfs = .validate_adjustq_flow_col(df, "daily_flow", allow_missing = TRUE)

  if ("date" %in% names(df) || "datetime" %in% names(df)) {
    col_name = if ("date" %in% names(df)) "date" else "datetime"
    ts_col = df[[col_name]]

    if (inherits(ts_col, "Date")) {
      d_num = as.numeric(ts_col)
      if (anyNA(d_num) || any(!is.finite(d_num))) {
        stop("adjustq(): 'daily_flow' timestamps must not contain NA.", call. = FALSE)
      }
      if (any(d_num != floor(d_num))) {
        stop("adjustq(): 'daily_flow' timestamps must be at midnight.", call. = FALSE)
      }
      .validate_increasing_ts(d_num, "daily_flow")
      return(list(
        dates = ts_col,
        t_sec = NULL,
        tz = NA_character_,
        flow_cfs = flow_cfs
      ))
    }

    if (inherits(ts_col, "POSIXt")) {
      ts_ct = as.POSIXct(ts_col)
      tz = .posix_tz(ts_ct)
      t_sec = as.numeric(ts_ct)
      .validate_increasing_ts(t_sec, "daily_flow")
      if (!all(.is_midnight_t_sec(t_sec, tz))) {
        stop("adjustq(): 'daily_flow' timestamps must be at midnight.", call. = FALSE)
      }
      dates = .dates_from_t_sec(t_sec, tz)
      return(list(
        dates = dates,
        t_sec = t_sec,
        tz = tz,
        flow_cfs = flow_cfs
      ))
    }

    stop(
      "adjustq(): 'daily_flow$",
      col_name,
      "' must be a Date or POSIXct vector.",
      call. = FALSE
    )
  }

  ymd = .validate_ymd_columns(df, "daily_flow", require_hour = FALSE)
  .validate_increasing_ts(as.numeric(ymd$dates), "daily_flow")
  list(
    dates = ymd$dates,
    t_sec = NULL,
    tz = NA_character_,
    flow_cfs = flow_cfs
  )
}

.parse_adjustq_subdaily = function(df, label, allow_missing) {
  if (!is.data.frame(df)) {
    stop("adjustq(): '", label, "' must be a data.frame.", call. = FALSE)
  }
  df = as.data.frame(df)
  if (nrow(df) < 2L) {
    stop("adjustq(): '", label, "' must contain at least two rows.", call. = FALSE)
  }
  flow_cfs = .validate_adjustq_flow_col(df, label, allow_missing = allow_missing)

  if ("datetime" %in% names(df)) {
    ts_col = df$datetime
    if (!inherits(ts_col, "POSIXt")) {
      stop("adjustq(): '", label, "$datetime' must be a POSIXct vector.", call. = FALSE)
    }
    ts_ct = as.POSIXct(ts_col)
    tz = .posix_tz(ts_ct)
    t_sec = as.numeric(ts_ct)
    .validate_increasing_ts(t_sec, label)
    return(list(
      t_sec = t_sec,
      tz = tz,
      flow_cfs = flow_cfs
    ))
  }

  ymd = .validate_ymd_columns(df, label, require_hour = TRUE)
  t_sec = as.numeric(ymd$dates) * 86400 + ymd$hour * 3600
  .validate_increasing_ts(t_sec, label)
  list(
    t_sec = t_sec,
    tz = "UTC",
    flow_cfs = flow_cfs
  )
}

.parse_adjustq_sim = function(sim) {
  if (inherits(sim, "nwsrfs_run")) {
    ts_src = if (!is.null(sim$forcings) && length(sim$forcings) > 0L) {
      sim$forcings[[1L]]
    } else if (!is.null(sim$upflow) && length(sim$upflow) > 0L) {
      sim$upflow[[1L]]
    } else {
      stop("adjustq(): 'nwsrfs_run' object contains no timestamp source.", call. = FALSE)
    }
    sim = data.frame(
      ts_src[, c("year", "month", "day", "hour")],
      flow_cfs = as.double(sim$sim)
    )
  }
  .parse_adjustq_subdaily(sim, label = "sim", allow_missing = FALSE)
}

.resolve_adjustq_dt_hours = function(sim_src, dt_hours) {
  if (!is.null(dt_hours)) {
    dt_hours = .integer_hours(dt_hours, name = "dt_hours", supported = .supported_dt_hours)
  }
  if (is.null(sim_src)) {
    if (is.null(dt_hours)) {
      stop(
        "adjustq(): 'dt_hours' is required when 'sim' is not supplied.",
        call. = FALSE
      )
    }
    return(dt_hours)
  }

  diffs = diff(sim_src$t_sec)
  if (is.null(dt_hours)) {
    inferred = diffs[1L] / 3600
    dt_hours = .integer_hours(inferred, name = "dt_hours", supported = .supported_dt_hours)
  }
  dt_sec = dt_hours * 3600
  if (!all(diffs == dt_sec)) {
    stop(
      "adjustq(): 'sim' timestamps must step by exactly ",
      dt_hours,
      " hour(s) with no gaps, duplicates, or reversed timestamps.",
      call. = FALSE
    )
  }
  dt_hours
}


# %%
# Internal: build one regular output time axis covering all supplied sources

.build_adjustq_grid = function(daily_src, inst_src, sim_src, dt_hours, tz) {
  step_sec = dt_hours * 3600
  day_sec = 86400

  # Use simulation time-of-day offset when simulation is supplied; otherwise midnight
  phase_sec = if (!is.null(sim_src)) {
    (sim_src$t_sec[1L] - .normalize_t_sec(sim_src$t_sec[1L], tz)) %% step_sec
  } else {
    0
  }

  starts = numeric(0)
  ends = numeric(0)

  if (!is.null(daily_src)) {
    first = daily_src$t_sec[1L]
    last = daily_src$t_sec[length(daily_src$t_sec)]
    if (dt_hours < 24L && phase_sec == 0) {
      # Interval-ending daily convention on midnight-aligned subdaily grids
      starts = c(starts, first + step_sec)
      ends = c(ends, last + day_sec)
    } else {
      # Phase-shifted subdaily and 24-hour samples stay within each represented date
      starts = c(starts, first + phase_sec)
      ends = c(ends, last + day_sec - step_sec + phase_sec)
    }
  }

  if (!is.null(inst_src)) {
    starts = c(starts, inst_src$t_sec[1L])
    ends = c(ends, inst_src$t_sec[length(inst_src$t_sec)])
  }

  if (!is.null(sim_src)) {
    starts = c(starts, sim_src$t_sec[1L])
    ends = c(ends, sim_src$t_sec[length(sim_src$t_sec)])
  }

  begin_raw = min(starts)
  end_raw = max(ends)

  # Round outward to align to the selected phase without dropping any source span
  anchor = .normalize_t_sec(begin_raw, tz) + phase_sec
  begin_sec = anchor + floor((begin_raw - anchor) / step_sec) * step_sec
  end_sec = anchor + ceiling((end_raw - anchor) / step_sec) * step_sec

  n_grid = as.integer(round((end_sec - begin_sec) / step_sec)) + 1L
  grid_sec = begin_sec + (seq_len(n_grid) - 1L) * step_sec
  grid_dt = as.POSIXct(grid_sec, origin = "1970-01-01", tz = tz)

  list(t_sec = grid_sec, datetime = grid_dt)
}


# %%
# Internal: independent source-to-grid mappers

.format_daily_flow = function(daily_src, grid_sec, dt_hours, tz) {
  n_grid = length(grid_sec)
  if (is.null(daily_src) || n_grid == 0L) {
    return(rep(NA_real_, n_grid))
  }
  lookup_dates = .dates_from_t_sec(grid_sec, tz)
  if (dt_hours < 24L) {
    is_mid = .is_midnight_t_sec(grid_sec, tz)
    lookup_dates[is_mid] = lookup_dates[is_mid] - 1L
  }
  daily_src$flow_cfs[match(lookup_dates, daily_src$dates)]
}

.format_inst_flow = function(inst_src, grid_sec, tol_sec = 900) {
  n_grid = length(grid_sec)
  if (is.null(inst_src) || n_grid == 0L) {
    return(rep(NA_real_, n_grid))
  }

  t_obs = inst_src$t_sec
  f_obs = inst_src$flow_cfs
  m = length(t_obs)

  idx_l = findInterval(grid_sec, t_obs)
  idx_l_safe = pmax(idx_l, 1L)
  idx_r = pmin(idx_l + 1L, m)

  d_l = ifelse(idx_l >= 1L, grid_sec - t_obs[idx_l_safe], Inf)
  d_r = ifelse(idx_l < m, t_obs[idx_r] - grid_sec, Inf)
  use_l = d_l <= d_r
  closest = ifelse(use_l, idx_l_safe, idx_r)
  min_d = ifelse(use_l, d_l, d_r)

  val = f_obs[closest]
  ifelse(min_d <= tol_sec & !is.na(val) & val > 0, val, NA_real_)
}

.format_sim_flow = function(sim_src, grid_sec) {
  n_grid = length(grid_sec)
  if (is.null(sim_src) || n_grid == 0L) {
    return(rep(NA_real_, n_grid))
  }
  sim_src$flow_cfs[match(grid_sec, sim_src$t_sec)]
}


# %%
# Internal: gap adjustment (small-gap interpolation and large-gap blending)

.adjustq_fill_gaps = function(adj, observed, simulated, blend, interp_type) {
  has_obs = which(!is.na(observed))
  if (length(has_obs) <= 1L) {
    return(adj)
  }

  gap_periods = diff(has_obs)
  gap_mask = gap_periods > 1L
  gap_end_idx = has_obs[-1L][gap_mask]
  gap_sizes = gap_periods[gap_mask]
  if (length(gap_end_idx) == 0L) {
    return(adj)
  }

  inst_ratio = observed / simulated
  inst_diff = observed - simulated

  small_gaps = which(gap_sizes < blend)
  large_gaps = which(gap_sizes >= blend)

  # Short gaps (< blend): require simulation support across the full gap span
  if (length(small_gaps) > 0L) {
    for (g in small_gaps) {
      end_i = gap_end_idx[g]
      period = gap_sizes[g]
      start_i = end_i - period
      span = start_i:end_i

      if (anyNA(simulated[span])) {
        next
      }

      start_ratio = inst_ratio[start_i]
      end_ratio = inst_ratio[end_i]

      use_difference =
        interp_type == "difference" ||
          !is.finite(start_ratio) ||
          !is.finite(end_ratio) ||
          abs(start_ratio - end_ratio) > 2 ||
          max(start_ratio, end_ratio) > 5

      if (use_difference) {
        correction = seq(inst_diff[start_i], inst_diff[end_i], length.out = length(span))
        adjusted = simulated[span] + correction
      } else {
        correction = seq(start_ratio, end_ratio, length.out = length(span))
        adjusted = simulated[span] * correction
      }

      # Update only the gap interior; preserve both observed endpoints
      if (length(span) > 2L) {
        interior_pos = 2L:(length(span) - 1L)
        adj[span[interior_pos]] = adjusted[interior_pos]
      }
    }
  }

  # Large gaps (>= blend): back window first, front window second (front wins overlap)
  if (length(large_gaps) > 0L && blend > 0L) {
    for (g in large_gaps) {
      end_i = gap_end_idx[g]
      period = gap_sizes[g]
      start_i = end_i - period

      # Back window: interior steps with simulation support only
      end_diff = inst_diff[end_i]
      if (!is.na(end_diff)) {
        b_lo = max(end_i - blend, start_i + 1L)
        b_hi = end_i - 1L
        if (b_lo <= b_hi) {
          end_idx = b_lo:b_hi
          end_idx = end_idx[!is.na(simulated[end_idx])]
          if (length(end_idx) > 0L) {
            weights = 1 - (end_i - end_idx) / blend
            adj[end_idx] = simulated[end_idx] + weights * end_diff
          }
        }
      }

      # Front window: interior steps with simulation support only
      start_diff = inst_diff[start_i]
      if (!is.na(start_diff)) {
        f_lo = start_i + 1L
        f_hi = min(start_i + blend, end_i - 1L)
        if (f_lo <= f_hi) {
          start_idx = f_lo:f_hi
          start_idx = start_idx[!is.na(simulated[start_idx])]
          if (length(start_idx) > 0L) {
            weights = 1 - (start_idx - start_i) / blend
            adj[start_idx] = simulated[start_idx] + weights * start_diff
          }
        }
      }
    }
  }

  adj
}


# %%
# Internal: daily volume matching (direct at 24h; iterative subdaily)

.adjustq_daily = function(adj, grid_sec, daily_src, error_tol, max_iterations, dt_hours, tz) {
  n = length(adj)
  if (n == 0L || max_iterations == 0L) {
    return(adj)
  }

  dates = .dates_from_t_sec(grid_sec, tz)

  # 24-hour timestep: directly assign available daily observations by calendar date
  if (dt_hours == 24L) {
    obs_matched = daily_src$flow_cfs[match(dates, daily_src$dates)]
    avail = !is.na(obs_matched)
    adj[avail] = obs_matched[avail]
    return(adj)
  }

  k = 24L %/% dt_hours
  is_midnight = .is_midnight_t_sec(grid_sec, tz)
  arithmetic_mean = !any(is_midnight)

  if (arithmetic_mean) {
    # Phase-shifted grid without midnight: keep calendar days with exactly k samples
    r = rle(as.numeric(dates))
    full_runs = which(r$lengths == k)
    if (length(full_runs) == 0L) {
      return(adj)
    }
    run_ends = cumsum(r$lengths)
    run_starts = run_ends - r$lengths + 1L
    correction_dates = structure(r$values[full_runs], class = "Date")
    positions = outer(run_starts[full_runs], seq.int(0L, k - 1L), `+`)
  } else {
    # Midnight-aligned grid: complete days span k + 1 consecutive samples
    starts = which(is_midnight)
    starts = starts[starts + k <= n]
    if (length(starts) == 0L) {
      return(adj)
    }
    correction_dates = dates[starts]
    positions = outer(starts, seq.int(0L, k), `+`)
  }

  observed = daily_src$flow_cfs[match(correction_dates, daily_src$dates)]
  q = adj
  n_days = nrow(positions)
  n_cols = ncol(positions)
  date_to_day = match(dates, correction_dates)
  prev_date_to_day = match(dates - 1L, correction_dates)

  for (iter in seq_len(max_iterations)) {
    samples = matrix(q[positions], nrow = n_days, ncol = n_cols)
    if (arithmetic_mean) {
      daily_mean = rowMeans(samples, na.rm = FALSE)
    } else {
      daily_mean =
        (0.5 * samples[, 1L] +
          rowSums(samples[, 2L:k, drop = FALSE], na.rm = FALSE) +
          0.5 * samples[, k + 1L]) /
        k
    }

    valid = is.finite(daily_mean) & (daily_mean > 0) & is.finite(observed)
    if (!any(valid)) {
      break
    }

    day_ratios = rep(NA_real_, n_days)
    day_ratios[valid] = observed[valid] / daily_mean[valid]
    max_error = max(abs((daily_mean[valid] - observed[valid]) / daily_mean[valid]))

    ratios = day_ratios[date_to_day]
    if (!arithmetic_mean) {
      r_prev = day_ratios[prev_date_to_day[is_midnight]]
      r_curr = day_ratios[date_to_day[is_midnight]]
      ratios[is_midnight] = ifelse(
        !is.na(r_prev) & !is.na(r_curr),
        0.5 * (r_prev + r_curr),
        ifelse(!is.na(r_prev), r_prev, r_curr)
      )
    }

    usable = is.finite(ratios)
    q[usable] = q[usable] * ratios[usable]

    if (max_error <= error_tol) {
      break
    }
  }

  q
}
