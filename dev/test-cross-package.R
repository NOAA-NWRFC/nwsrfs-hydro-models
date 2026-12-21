# %%
# Cross-package R vs Python comparisons (dev only)
#
# These compare live R model output against Python-generated baselines
# bundled in nwsrfspy. They live outside the package test suite (rather than
# nwsrfsr/tests/testthat/) because they depend on another package's example
# data, and the simulation comparisons each run a full ~43-year simulation
# that is too slow for routine `R CMD check`/CRAN runs.
#
# Run with cwd nwsrfsr so .Rprofile activates rv:
#   Rscript ../dev/test-cross-package.R
# or via:
#   pixi run test-cross
#
# A failing expectation causes testthat to signal an error, which halts the
# script with a nonzero exit code.

library(testthat)
library(nwsrfsr)

repo_root = normalizePath(file.path(getwd(), ".."))
py_data_dir = file.path(repo_root, "nwsrfspy", "nwsrfspy", "data")

if (!dir.exists(py_data_dir)) {
  stop(
    "Python package data directory not found at ", py_data_dir,
    ". Run this script with cwd set to nwsrfsr (e.g. `pixi run test-cross`)."
  )
}

read_py_baseline = function(path) {
  if (!file.exists(path)) {
    stop("Python baseline CSV not found: ", path)
  }
  read.csv(path)
}


# %%
# Strict simulation baselines (moved verbatim from test-nwsrfs-run.R)

test_that("NRKW1 historical shifted simulation matches Python baseline within tolerance", {
  run = load_example("NRKW1", shift_sf = TRUE)
  py_baseline = read_py_baseline(
    file.path(py_data_dir, "NRKW1", "results_por_02", "optimal_6hr_inst.csv")
  )

  n = min(length(run$sim), nrow(py_baseline))
  total_diff = sum(abs(run$sim[1:n] - py_baseline$sim_flow_cfs[1:n]), na.rm = TRUE)
  cat(sprintf("NRKW1 historical shifted sim total abs diff: %.4f cfs over %d timesteps\n", total_diff, n))
  expect_lt(total_diff, 2) # < 2 cfs total absolute difference
})


test_that("SFLN2 historical shifted simulation matches Python baseline within tolerance", {
  run = load_example("SFLN2", shift_sf = TRUE)
  py_baseline = read_py_baseline(
    file.path(py_data_dir, "SFLN2", "results_por_01", "optimal_6hr_inst.csv")
  )

  # The legacy CSV baseline averaged the final incomplete day in CONS_USE;
  # matching Python 1.1.0 (5fe118a), compare through the final midnight sample
  # (the trailing incomplete day is verified against live Python below).
  ts = run$forcings[[1L]]
  last_mid = tail(which(as.integer(ts$hour) == 0L), 1L)
  n = min(length(run$sim), nrow(py_baseline), last_mid)
  total_diff = sum(abs(run$sim[1:n] - py_baseline$sim_flow_cfs[1:n]), na.rm = TRUE)
  cat(sprintf("SFLN2 historical shifted sim total abs diff: %.4f cfs over %d timesteps (through last midnight)\n", total_diff, n))
  expect_lt(total_diff, 0.25)
})


# %%
# AdjustQ live R vs Python parity (NRKW1 + all 7 combinations x 8 timesteps + edge cases)
#
# Uses dev/python-adjustq-parity.py to compare live R adjustq() against live
# Python AdjustQ on complete timestamp indexes, missingness (NA/NaN), missing-data
# warnings, and numeric flow values.

generate_adjustq_parity = function() {
  outdir = file.path(tempdir(), "py-adjustq-parity")
  script = file.path(repo_root, "dev", "python-adjustq-parity.py")

  cat("Generating live Python AdjustQ parity baselines ...\n")
  status = system2("python", c(shQuote(script), shQuote(outdir)), stdout = FALSE)
  if (!identical(status, 0L)) {
    stop("dev/python-adjustq-parity.py failed (exit ", status, ").")
  }
  outdir
}

adjq_dir = generate_adjustq_parity()

test_that("adjustq with identical NRKW1 simulation matches live Python to machine precision", {
  py_sim = read_py_baseline(file.path(adjq_dir, "nrkw1_py_sim.csv"))
  sim_df = data.frame(
    datetime = as.POSIXct(py_sim$datetime, tz = "UTC"),
    flow_cfs = as.double(py_sim$flow_cfs)
  )
  r_exact = adjustq(daily_flow = nrkw1_daily_flow, inst_flow = nrkw1_inst_flow, sim = sim_df)
  py = read_py_baseline(file.path(adjq_dir, "nrkw1_w_sim.csv"))

  expect_equal(nrow(r_exact), nrow(py))
  expect_identical(format(r_exact$datetime, "%Y-%m-%d %H:%M:%S", tz = "UTC"), py$datetime)
  expect_identical(is.na(r_exact$flow_cfs), is.na(py$flow_cfs))

  abs_diff = abs(r_exact$flow_cfs - py$flow_cfs)
  total_diff = sum(abs_diff, na.rm = TRUE)
  max_diff = max(abs_diff, na.rm = TRUE)
  cat(sprintf(
    "adjustq w_sim (identical sim input): %d rows, total abs diff %.6e cfs, max diff %.6e cfs\n",
    nrow(r_exact),
    total_diff,
    max_diff
  ))

  expect_lt(max_diff, 1e-8)
  expect_lt(total_diff, 1e-5)

  # End-to-end adjustq_load_example(sim = TRUE) uses the unshifted default in both R and Python
  py_def = read_py_baseline(file.path(adjq_dir, "nrkw1_default_w_sim.csv"))
  r_live = adjustq_load_example(sim = TRUE)
  expect_identical(format(r_live$datetime, "%Y-%m-%d %H:%M:%S", tz = "UTC"), py_def$datetime)
  live_diff = abs(r_live$flow_cfs - py_def$flow_cfs)
  cat(sprintf(
    "adjustq_load_example(sim = TRUE) vs live Python default: total abs diff %.4f cfs, max diff %.6e cfs\n",
    sum(live_diff, na.rm = TRUE),
    max(live_diff, na.rm = TRUE)
  ))
  expect_lt(max(live_diff, na.rm = TRUE), 1e-2)
  expect_lt(sum(live_diff, na.rm = TRUE), 2)
})


test_that("adjustq without sim matches live Python exactly", {
  r_result = adjustq_load_example(sim = FALSE, dt_hours = 6L)
  py = read_py_baseline(file.path(adjq_dir, "nrkw1_wout_sim.csv"))

  expect_equal(nrow(r_result), nrow(py))
  expect_identical(format(r_result$datetime, "%Y-%m-%d %H:%M:%S", tz = "UTC"), py$datetime)
  expect_identical(is.na(r_result$flow_cfs), is.na(py$flow_cfs))

  abs_diff = abs(r_result$flow_cfs - py$flow_cfs)
  total_diff = sum(abs_diff, na.rm = TRUE)
  max_diff = max(abs_diff, na.rm = TRUE)
  cat(sprintf(
    "adjustq wout_sim vs live Python: %d rows, total abs diff %.6e cfs, max diff %.6e cfs\n",
    nrow(r_result),
    total_diff,
    max_diff
  ))

  expect_lt(max_diff, 1e-6)
  expect_lt(total_diff, 1e-3)
})


test_that("adjustq matches live Python across all 7 combinations, 8 timesteps, and edge cases", {
  manifest = jsonlite::fromJSON(file.path(adjq_dir, "manifest.json"), simplifyVector = FALSE)

  for (entry in manifest) {
    cid = entry$case_id
    cdir = file.path(adjq_dir, cid)

    daily_df = if (!is.null(entry$daily_file)) {
      d = read.csv(file.path(cdir, entry$daily_file), stringsAsFactors = FALSE)
      data.frame(date = as.Date(d$date), flow_cfs = as.double(d$flow_cfs))
    } else {
      NULL
    }
    inst_df = if (!is.null(entry$inst_file)) {
      d = read.csv(file.path(cdir, entry$inst_file), stringsAsFactors = FALSE)
      data.frame(datetime = as.POSIXct(d$datetime, tz = "UTC"), flow_cfs = as.double(d$flow_cfs))
    } else {
      NULL
    }
    sim_df = if (!is.null(entry$sim_file)) {
      d = read.csv(file.path(cdir, entry$sim_file), stringsAsFactors = FALSE)
      data.frame(datetime = as.POSIXct(d$datetime, tz = "UTC"), flow_cfs = as.double(d$flow_cfs))
    } else {
      NULL
    }

    warns = character(0)
    r_res = withCallingHandlers(
      adjustq(
        daily_flow = daily_df,
        inst_flow = inst_df,
        sim = sim_df,
        blend = entry$blend,
        interp_type = entry$interp_type,
        error_tol = entry$error_tol,
        max_iterations = entry$max_iterations,
        dt_hours = entry$dt_hours
      ),
      warning = function(w) {
        warns <<- c(warns, conditionMessage(w))
        invokeRestart("muffleWarning")
      }
    )

    py = read.csv(file.path(cdir, "expected.csv"), stringsAsFactors = FALSE)
    py_flow = as.double(py$flow_cfs)

    expect_equal(nrow(r_res), nrow(py), info = cid)
    expect_identical(
      format(r_res$datetime, "%Y-%m-%d %H:%M:%S", tz = "UTC"),
      py$datetime,
      info = cid
    )
    expect_identical(is.na(r_res$flow_cfs), is.na(py_flow), info = cid)
    expect_identical(length(warns) > 0L, isTRUE(entry$expected_warn), info = cid)
    if (isTRUE(entry$expected_warn)) {
      expect_equal(length(warns), 1L, info = cid)
    }

    non_na = !is.na(py_flow)
    if (any(non_na)) {
      max_err = max(abs(r_res$flow_cfs[non_na] - py_flow[non_na]))
      expect_lt(max_err, 1e-9, label = paste0(cid, " max_err"))
    }
  }

  cat(sprintf("All %d synthetic AdjustQ R-vs-Python parity cases matched exactly.\n", length(manifest)))
})


# %%
# Argument matrix: R vs live Python across non-default load_example() arguments
#
# The strict baselines above only exercise default arguments, which is how
# `forcing_adj` being ignored by the R package went unnoticed. dev/python-sim-matrix.py
# owns the case list and generates the Python side into a temporary directory,
# so the two languages cannot drift apart on which cases are covered.

parse_forcing_adj = function(x) {
  if (x == "TRUE") {
    TRUE
  } else if (x == "FALSE") {
    FALSE
  } else {
    strsplit(x, "|", fixed = TRUE)[[1]]
  }
}

generate_python_matrix = function() {
  outdir = file.path(tempdir(), "py-sim-matrix")
  script = file.path(repo_root, "dev", "python-sim-matrix.py")

  cat("Generating Python simulations for the argument matrix ...\n")
  status = system2("python", c(shQuote(script), shQuote(outdir)), stdout = FALSE)
  if (!identical(status, 0L)) {
    stop(
      "dev/python-sim-matrix.py failed (exit ", status, "). ",
      "Run this script inside the pixi environment, e.g. `pixi run test-cross`."
    )
  }

  outdir
}

matrix_dir = generate_python_matrix()
cases = read.csv(file.path(matrix_dir, "cases.csv"), stringsAsFactors = FALSE)

for (i in seq_len(nrow(cases))) {
  case = cases[i, ]

  test_that(paste("simulation matches Python for case", case$case_id), {
    forcing_adj = parse_forcing_adj(case$forcing_adj)
    run = if (identical(case$shift_sf, "OMIT")) {
      load_example(case$lid, forcing_adj = forcing_adj)
    } else {
      load_example(
        case$lid,
        forcing_adj = forcing_adj,
        shift_sf = as.logical(case$shift_sf)
      )
    }

    py = read_py_baseline(file.path(matrix_dir, paste0("sim_", case$case_id, ".csv")))$sim
    expect_equal(length(run$sim), length(py))

    abs_diff = abs(run$sim - py)
    # Normalized so one threshold covers both sites and every case. The two
    # wrappers differ only in floating point noise, which lands near 1e-8 here;
    # the forcing_adj defect this matrix was written to catch was 6e-2.
    rel_total = sum(abs_diff) / sum(abs(py))
    max_rel = max(abs_diff / pmax(abs(py), 1e-9))
    cat(sprintf(
      "%-24s total abs diff %8.4f cfs, normalized %.2e, max relative %.2e\n",
      case$case_id,
      sum(abs_diff),
      rel_total,
      max_rel
    ))

    expect_lt(rel_total, 1e-6)
    expect_lt(max_rel, 1e-4)
  })
}


# %%
# Parameter table parity

for (lid in c("NRKW1", "SFLN2")) {
  test_that(paste("pars matches the Python parameter table for", lid), {
    r_pars = load_example(lid)$pars
    py_pars = read_py_baseline(file.path(matrix_dir, paste0("pars_", lid, ".csv")))

    # Same parameters, same order, same values. The "name" and "zone" columns
    # are deliberately not compared: Python rewrites chanloss rows to
    # name "cl_factor" / zone "<LID>_CL01" where R keeps name "cl_factor_01" /
    # zone "<LID>", and the R chanloss() implementation looks parameters up by
    # the latter convention.
    expect_equal(nrow(r_pars), nrow(py_pars))
    expect_setequal(r_pars$p_name, py_pars$p_name)

    merged = merge(r_pars, py_pars, by = "p_name", suffixes = c("_r", "_py"))
    expect_equal(nrow(merged), nrow(py_pars))
    expect_equal(merged$value_r, merged$value_py)

    cat(sprintf("%s pars: %d rows, values identical\n", lid, nrow(merged)))
  })

  test_that(paste("period-average local flow matches Python sacsnow_sf(return_inst=False) for", lid), {
    for (mode in c("omit", "false", "true")) {
      r_sf = if (mode == "omit") {
        load_example(lid, return_inst = FALSE)$sacsnow_sf
      } else {
        load_example(lid, shift_sf = (mode == "true"), return_inst = FALSE)$sacsnow_sf
      }
      py_sf = read_py_baseline(file.path(matrix_dir, paste0("sf_peravg_", lid, "_", mode, ".csv")))$sf
      expect_equal(length(r_sf), length(py_sf), info = paste(lid, mode))
      rel_total = sum(abs(r_sf - py_sf)) / sum(abs(py_sf))
      expect_lt(rel_total, 1e-6)
    }
  })
}


# %%
# v1.1.0 feature parity: lookup tables, ordinate UH + PCHIP, shared UH, RSnwElev, 12-hour runs

generate_v110_parity = function() {
  outdir = file.path(tempdir(), "py-v110-parity")
  script = file.path(repo_root, "dev", "python-v110-parity.py")

  cat("Generating Python v1.1.0 parity baselines ...\n")
  status = system2("python", c(shQuote(script), shQuote(outdir)), stdout = FALSE)
  if (!identical(status, 0L)) {
    stop("dev/python-v110-parity.py failed (exit ", status, ").")
  }
  outdir
}

v110_dir = generate_v110_parity()

test_that("lookup tables (uh, peadj_table, chanloss_table) match Python", {
  r_nrkw1 = load_example("NRKW1")
  r_sfln2 = load_example("SFLN2")

  py_uh_n = read.csv(file.path(v110_dir, "uh_NRKW1.csv"), check.names = FALSE)
  py_uh_s = read.csv(file.path(v110_dir, "uh_SFLN2.csv"), check.names = FALSE)
  expect_equal(r_nrkw1$uh, py_uh_n, tolerance = 1e-6)
  expect_equal(r_sfln2$uh, py_uh_s, tolerance = 1e-6)

  py_pe_n = read.csv(file.path(v110_dir, "peadj_NRKW1.csv"), check.names = FALSE)
  py_pe_s = read.csv(file.path(v110_dir, "peadj_SFLN2.csv"), check.names = FALSE)
  expect_equal(unname(as.matrix(r_nrkw1$peadj_table[, -1L])), unname(as.matrix(py_pe_n[, -1L])), tolerance = 1e-12)
  expect_equal(unname(as.matrix(r_sfln2$peadj_table[, -1L])), unname(as.matrix(py_pe_s[, -1L])), tolerance = 1e-12)

  py_cl_s = read.csv(file.path(v110_dir, "chanloss_SFLN2.csv"))
  expect_equal(r_sfln2$chanloss_table$chanloss_adj, py_cl_s$Chanloss_Adj, tolerance = 1e-12)
})

test_that("ordinate UH routing and PCHIP timestep resampling match Python", {
  r_ord = nwsrfs_run(file.path(v110_dir, "case_ordinate_uh"), "results_por_01")
  py_sim = read_py_baseline(file.path(v110_dir, "sim_ordinate_uh.csv"))$sim

  expect_equal(r_ord$uh_type, "ordinate")
  expect_false(r_ord$shared_uh_logic)
  expect_lt(sum(abs(r_ord$sim - py_sim)) / sum(abs(py_sim)), 1e-6)

  r_uh3 = uh_ordinates(r_ord, dt_hours = 3L)
  py_uh3 = read.csv(file.path(v110_dir, "uh_ordinate_3hr.csv"), check.names = FALSE)
  expect_equal(r_uh3, py_uh3, tolerance = 1e-10)

  r_uh12 = uh_ordinates(r_ord, dt_hours = 12L)
  py_uh12 = read.csv(file.path(v110_dir, "uh_ordinate_12hr.csv"), check.names = FALSE)
  expect_equal(r_uh12, py_uh12, tolerance = 1e-10)
})

test_that("shared basin UH routing matches Python", {
  r_sh = nwsrfs_run(file.path(v110_dir, "case_shared_uh"), "results_por_02")
  py_sim = read_py_baseline(file.path(v110_dir, "sim_shared_uh.csv"))$sim
  py_uh = read.csv(file.path(v110_dir, "uh_shared.csv"), check.names = FALSE)

  expect_true(r_sh$shared_uh_logic)
  expect_equal(r_sh$uh_zone_names, "NRKW1-UH")
  expect_equal(r_sh$uh, py_uh, tolerance = 1e-6)
  expect_lt(sum(abs(r_sh$sim - py_sim)) / sum(abs(py_sim)), 1e-6)
})

test_that("area_elev + RSnwElev precipitation typing and update_pars match Python", {
  r_rs = nwsrfs_run(file.path(v110_dir, "case_rsnwelev"), "results_por_01")
  py_init = read_py_baseline(file.path(v110_dir, "sim_rsnwelev_init.csv"))$sim

  expect_false(r_rs$ptps_logic)
  expect_true(r_rs$area_elev_logic)
  expect_lt(sum(abs(r_rs$sim - py_init)) / sum(abs(py_init)), 1e-6)

  r_rs2 = update_pars(
    r_rs,
    data.frame(p_name = c("pxtemp_SFLN2-1", "talr_SFLN2-2"), value = c(2.5, 0.75))
  )
  py_upd = read_py_baseline(file.path(v110_dir, "sim_rsnwelev_updated.csv"))$sim
  expect_lt(sum(abs(r_rs2$sim - py_upd)) / sum(abs(py_upd)), 1e-6)
})

test_that("multi-timestep (12-hour) NRKW1 and SFLN2 simulations match Python", {
  r_n12 = nwsrfs_run(file.path(v110_dir, "case_nrkw1_12hr"), "results_por_02")
  py_n12 = read_py_baseline(file.path(v110_dir, "sim_nrkw1_12hr.csv"))$sim
  expect_equal(r_n12$dt_hours, 12L)
  expect_lt(sum(abs(r_n12$sim - py_n12)) / sum(abs(py_n12)), 1e-6)

  r_s12 = nwsrfs_run(file.path(v110_dir, "case_sfln2_12hr"), "results_por_01")
  py_s12 = read_py_baseline(file.path(v110_dir, "sim_sfln2_12hr.csv"))$sim
  expect_equal(r_s12$dt_hours, 12L)
  expect_lt(sum(abs(r_s12$sim - py_s12)) / sum(abs(py_s12)), 1e-6)
})

test_that("optional SNOW-17 (rain-only) nwsrfs_run matches Python (#25)", {
  r_nrk_ns = nwsrfs_run(file.path(v110_dir, "case_nrkw1_nosnow"), "results_por_02")
  py_nrk_ns = read_py_baseline(file.path(v110_dir, "sim_case_nrkw1_nosnow.csv"))$sim
  expect_true(r_nrk_ns$localflow_logic)
  expect_false(r_nrk_ns$snow17_logic)
  expect_false(r_nrk_ns$ptps_logic)
  expect_lt(sum(abs(r_nrk_ns$sim - py_nrk_ns)) / sum(abs(py_nrk_ns)), 1e-6)

  r_sfl_ns = nwsrfs_run(file.path(v110_dir, "case_sfln2_nosnow"), "results_por_01")
  py_sfl_ns = read_py_baseline(file.path(v110_dir, "sim_case_sfln2_nosnow.csv"))$sim
  expect_true(r_sfl_ns$localflow_logic)
  expect_false(r_sfl_ns$snow17_logic)
  expect_false(r_sfl_ns$ptps_logic)
  expect_lt(sum(abs(r_sfl_ns$sim - py_sfl_ns)) / sum(abs(py_sfl_ns)), 1e-6)
})

test_that("routing-only nwsrfs_run (no forcing or daily flow files) matches Python", {
  r_rt = nwsrfs_run(file.path(v110_dir, "case_nrkw1_routing_only"), "results_por_02")
  py_rt = read_py_baseline(file.path(v110_dir, "sim_case_nrkw1_routing_only.csv"))$sim

  expect_false(r_rt$localflow_logic)
  expect_true(r_rt$upflow_logic)
  expect_null(r_rt$forcings)
  expect_null(r_rt$daily_flow)
  expect_equal(length(r_rt$sim), length(py_rt))
  expect_lt(sum(abs(r_rt$sim - py_rt)) / sum(abs(py_rt)), 1e-6)
})

for (lid in c("DSBT2", "FSSO3", "WCHW1", "WGCM8")) {
  test_that(paste("bundled example", lid, "matches live Python (sim, uh, peadj, pars)"), {
    r_ex = load_example(lid)
    py_sim = read_py_baseline(file.path(v110_dir, paste0("sim_", lid, ".csv")))$sim
    py_uh = read.csv(file.path(v110_dir, paste0("uh_", lid, ".csv")), check.names = FALSE)
    py_pe = read.csv(file.path(v110_dir, paste0("peadj_", lid, ".csv")), check.names = FALSE)
    py_pars = read_py_baseline(file.path(v110_dir, paste0("pars_", lid, ".csv")))

    expect_equal(length(r_ex$sim), length(py_sim))
    abs_diff = abs(r_ex$sim - py_sim)
    rel_total = sum(abs_diff) / sum(abs(py_sim))
    cat(sprintf(
      "%s live Python parity: total abs diff %.4f cfs over %d steps (normalized %.2e)\n",
      lid,
      sum(abs_diff),
      length(py_sim),
      rel_total
    ))
    expect_lt(rel_total, 1e-6)
    expect_equal(r_ex$uh, py_uh, tolerance = 1e-6)
    expect_equal(unname(as.matrix(r_ex$peadj_table[, -1L])), unname(as.matrix(py_pe[, -1L])), tolerance = 1e-12)

    expect_equal(nrow(r_ex$pars), nrow(py_pars))
    expect_setequal(r_ex$pars$p_name, py_pars$p_name)
    merged = merge(r_ex$pars, py_pars, by = "p_name", suffixes = c("_r", "_py"))
    expect_equal(merged$value_r, merged$value_py)

    if (lid == "FSSO3") {
      py_ptps = read.csv(file.path(v110_dir, "ptps_FSSO3.csv"), check.names = FALSE)[["FSSO3-1"]]
      expect_equal(r_ex$forcings[["FSSO3-1"]]$ptps, py_ptps, tolerance = 1e-6)
    }
  })
}

test_that("Python-only SAKW1 and SNAI1 example directories match live Python", {
  # SAKW1: 2-zone, 6-hour, RSnwElev + area_elev + gamma UH + Lag-K
  r_sak = nwsrfs_run(file.path(py_data_dir, "SAKW1"), "results_por_01")
  py_sak_sim = read_py_baseline(file.path(v110_dir, "sim_SAKW1.csv"))$sim
  py_sak_uh = read.csv(file.path(v110_dir, "uh_SAKW1.csv"), check.names = FALSE)
  py_sak_pe = read.csv(file.path(v110_dir, "peadj_SAKW1.csv"), check.names = FALSE)
  py_sak_ptps = read.csv(file.path(v110_dir, "ptps_SAKW1.csv"), check.names = FALSE)

  expect_equal(r_sak$zone_names, c("SAKW1-1", "SAKW1-2"))
  expect_true(r_sak$area_elev_logic)
  expect_false(r_sak$ptps_logic)
  expect_true(r_sak$upflow_logic)
  sak_rel = sum(abs(r_sak$sim - py_sak_sim)) / sum(abs(py_sak_sim))
  cat(sprintf(
    "SAKW1 live Python parity: total abs diff %.4f cfs over %d steps (normalized %.2e)\n",
    sum(abs(r_sak$sim - py_sak_sim)),
    length(py_sak_sim),
    sak_rel
  ))
  expect_lt(sak_rel, 1e-6)
  expect_equal(r_sak$uh, py_sak_uh, tolerance = 1e-6)
  expect_equal(unname(as.matrix(r_sak$peadj_table[, -1L])), unname(as.matrix(py_sak_pe[, -1L])), tolerance = 1e-12)
  for (z in r_sak$zone_names) {
    expect_equal(r_sak$forcings[[z]]$ptps, py_sak_ptps[[z]], tolerance = 1e-6)
  }

  # SNAI1: routing-only, 6-hour, Lag-K + Chanloss (no local forcing files)
  r_sna = nwsrfs_run(file.path(py_data_dir, "SNAI1"), "results_por_01")
  py_sna_sim = read_py_baseline(file.path(v110_dir, "sim_SNAI1.csv"))$sim
  py_sna_cl = read.csv(file.path(v110_dir, "chanloss_SNAI1.csv"))

  expect_false(r_sna$localflow_logic)
  expect_true(r_sna$upflow_logic)
  expect_true(r_sna$chanloss_logic)
  expect_null(r_sna$uh)
  expect_null(r_sna$peadj_table)
  sna_rel = sum(abs(r_sna$sim - py_sna_sim)) / sum(abs(py_sna_sim))
  cat(sprintf(
    "SNAI1 live Python parity: total abs diff %.4f cfs over %d steps (normalized %.2e)\n",
    sum(abs(r_sna$sim - py_sna_sim)),
    length(py_sna_sim),
    sna_rel
  ))
  expect_lt(sna_rel, 1e-6)
  expect_equal(r_sna$chanloss_table$chanloss_adj, py_sna_cl$Chanloss_Adj, tolerance = 1e-12)
})

# %%
# Daily pair and grouped performance metric parity across all 6 R-bundled examples
#
# Tolerances (combined absolute + relative scale so large-magnitude unbounded
# metrics such as low-flow quantile NSE/PBIAS use proportional tolerances):
#   - Identical-input pairs (Python's evaluation.data fed to R flow_metrics()):
#     max(1e-10, 1e-10 * abs(py)) across all metrics.
#   - Live end-to-end runs (R load_example() -> sim_to_daily() -> flow_metrics()
#     vs Python Evaluation.evaluate()):
#       NSE, KGE (2009), r: max(1e-5, 1e-5 * abs(py));
#       PBIAS, RMSE, MAE:   max(1e-4, 1e-5 * abs(py)).

compare_metric_tables = function(r_tbl, py_tbl, label_col_r, label_col_py, context, identical_inputs = FALSE) {
  expect_equal(nrow(r_tbl), nrow(py_tbl), info = context)
  if (!is.null(label_col_r)) {
    expect_identical(as.character(r_tbl[[label_col_r]]), as.character(py_tbl[[label_col_py]]), info = context)
  }
  expect_identical(as.integer(r_tbl$n), as.integer(py_tbl$n), info = context)

  metric_map = c(
    NSE = "nse",
    KGE = "kge",
    r = "r_pearson",
    PBIAS = "pbias",
    RMSE = "rmse",
    MAE = "mae"
  )
  for (r_col in names(metric_map)) {
    py_col = metric_map[[r_col]]
    rv = as.double(r_tbl[[r_col]])
    pv = as.double(py_tbl[[py_col]])
    expect_identical(is.na(rv), is.na(pv), info = paste(context, r_col, "NA mask"))
    ok = !is.na(rv)
    if (any(ok)) {
      if (identical_inputs) {
        tol = pmax(1e-10, 1e-10 * abs(pv[ok]))
      } else if (r_col %in% c("NSE", "KGE", "r")) {
        tol = pmax(1e-5, 1e-5 * abs(pv[ok]))
      } else {
        tol = pmax(1e-4, 1e-5 * abs(pv[ok]))
      }
      diffs = abs(rv[ok] - pv[ok])
      expect_true(
        all(diffs <= tol),
        info = sprintf("%s %s max diff %.3e exceeded tol", context, r_col, max(diffs))
      )
    }
  }
}

eval_cases = list(
  list(lid = "NRKW1", tag = "NRKW1", spinup = 1L),
  list(lid = "SFLN2", tag = "SFLN2", spinup = 1L),
  list(lid = "DSBT2", tag = "DSBT2", spinup = 1L),
  list(lid = "DSBT2", tag = "DSBT2_su0", spinup = 0L),
  list(lid = "FSSO3", tag = "FSSO3", spinup = 1L),
  list(lid = "WCHW1", tag = "WCHW1", spinup = 1L),
  list(lid = "WGCM8", tag = "WGCM8", spinup = 1L)
)

for (ec in eval_cases) {
  test_that(paste("daily pairs and grouped metrics match Python for", ec$tag), {
    r_run = load_example(ec$lid)
    r_daily = sim_to_daily(r_run, spinup_years = ec$spinup)
    py_pairs = read.csv(file.path(v110_dir, paste0("eval_pairs_", ec$tag, ".csv")), stringsAsFactors = FALSE)

    # 1. Daily pair alignment (dates, missingness, and values)
    expect_equal(nrow(r_daily), nrow(py_pairs), info = ec$tag)
    expect_identical(format(r_daily$date, "%Y-%m-%d"), py_pairs$date, info = ec$tag)
    expect_identical(is.na(r_daily$sim_cfs), is.na(py_pairs$simulated), info = ec$tag)
    expect_identical(is.na(r_daily$obs_cfs), is.na(py_pairs$observed), info = ec$tag)

    ok_obs = !is.na(py_pairs$observed)
    if (any(ok_obs)) {
      expect_lt(max(abs(r_daily$obs_cfs[ok_obs] - py_pairs$observed[ok_obs])), 1e-10)
    }
    ok_sim = !is.na(py_pairs$simulated)
    sim_rel = sum(abs(r_daily$sim_cfs[ok_sim] - py_pairs$simulated[ok_sim])) / sum(abs(py_pairs$simulated[ok_sim]))
    expect_lt(sim_rel, 1e-6)

    # Build an R daily data.frame from Python's exact pairs to isolate metric formulas
    py_daily_df = data.frame(
      date = as.Date(py_pairs$date),
      year = as.integer(substr(py_pairs$date, 1L, 4L)),
      month = as.integer(substr(py_pairs$date, 6L, 7L)),
      day = as.integer(substr(py_pairs$date, 9L, 10L)),
      obs_cfs = as.double(py_pairs$observed),
      sim_cfs = as.double(py_pairs$simulated)
    )
    py_daily_df$wy = py_daily_df$year + as.integer(py_daily_df$month >= 10L)

    # 2. Grouped metrics: identical-input formula parity AND live end-to-end parity
    group_specs = list(
      list(by = "overall", py_grp = "period_of_record", lr = NULL, lp = NULL),
      list(by = "month", py_grp = "month", lr = "month", lp = "group"),
      list(by = "water_year", py_grp = "water_year", lr = "wy", lp = "group"),
      list(by = "quantile", py_grp = "flow_quantile", lr = "quantile_bin", lp = "group")
    )
    for (gs in group_specs) {
      py_tbl = read.csv(
        file.path(v110_dir, paste0("eval_", ec$tag, "_", gs$py_grp, ".csv")),
        stringsAsFactors = FALSE
      )
      r_ident = flow_metrics(py_daily_df, by = gs$by)
      compare_metric_tables(
        r_ident, py_tbl, gs$lr, gs$lp,
        context = paste(ec$tag, gs$by, "identical"),
        identical_inputs = TRUE
      )
      r_live = flow_metrics(r_run, by = gs$by, spinup_years = ec$spinup)
      compare_metric_tables(
        r_live, py_tbl, gs$lr, gs$lp,
        context = paste(ec$tag, gs$by, "live"),
        identical_inputs = FALSE
      )
    }

    cat(sprintf(
      "%s daily pairs (%d days, sim rel diff %.2e) & all 4 metric groupings matched Python.\n",
      ec$tag,
      nrow(r_daily),
      sim_rel
    ))
  })
}

cat("All cross-package comparisons passed.\n")
