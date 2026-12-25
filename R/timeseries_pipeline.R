# Phase 10 orchestration (time-series half): data check, weekly-data plan and SIMULATED
# demonstration. Smoke and full do the same work.
load_timeseries_modules <- function(root, envir = parent.frame()) {
  source(file.path(root, "R/experiment_pipeline.R"), local = envir)
  load_design_modules(root, envir = envir)
  for (f in c("13_timeseries_proposal.R", "timeseries_reporting.R")) {
    if (file.exists(file.path(root, "R", f))) sys.source(file.path(root, "R", f), envir = envir)
  }
}

# Everything except the data check. Repeated fits run side by side; each one has its own seed, so
# the number of workers cannot change a result.
ts_compute <- function(root, s, panel) {
  workers <- parallel::makePSOCKcluster(max(1L, min(8L, parallel::detectCores() - 1L)))
  on.exit(parallel::stopCluster(workers))
  parallel::clusterCall(
    workers,
    function(root) {
      for (f in c("04_statistical_inference.R", "predictive_metrics.R", "13_timeseries_proposal.R")) {
        sys.source(file.path(root, "R", f), envir = globalenv())
      }
    },
    root
  )
  spread <- function(x, f) {
    environment(f) <- list2env(as.list(environment(f))[c("one")], parent = globalenv())
    parallel::parLapplyLB(workers, x, f, chunk.size = 5)
  }
  recovery <- ts_recovery(s, spread)
  warning <- ts_early_warning(panel, s)
  detection <- ts_detection(s)
  list(
    recovery = recovery,
    repeats = ts_warning_repeats(s, spread),
    components = ts_components(panel, s),
    demand = ts_demand(panel, s),
    warning = warning$table,
    predictions = warning$predictions,
    leaving = ts_leaving_model(panel, s),
    detection = detection$by_week,
    limits = detection$limits,
    needed = ts_students_needed(s)
  )
}

run_timeseries <- function(root, mode = "smoke") {
  started <- Sys.time()
  load_timeseries_modules(root, envir = environment(run_timeseries))
  for (p in c("ggplot2", "testthat", "nlme")) require_project_package(p)
  out <- file.path(root, "outputs/timeseries")
  tests <- file.path(out, "tests")
  dir.create(tests, recursive = TRUE, showWarnings = FALSE)
  config <- ts_config(root)
  s <- config$settings
  invisible(verify_preservation(root))
  source(file.path(root, "tests/cases/timeseries_cases.R"), local = TRUE)
  test_file <- file.path(root, "tests/cases/run_cases.R")
  fixtures <- inf_run_cases(ts_fixture_cases(root, config), test_file, tests, "fixtures")
  if (any(fixtures$status != "PASS")) {
    stop("Time-series fixture tests failed; nothing was computed", call. = FALSE)
  }

  cat("Phase 10 time series: checking whether the project data have a time order\n")
  source_check <- ts_source_check(
    load_dataset(data_file(root), expected_rows = 100000L),
    "student_id"
  )
  if (source_check$time_series_possible) {
    stop(
      "The project data now look like a time series; the protocol assumes they are not",
      call. = FALSE
    )
  }
  cat("Phase 10 time series: SIMULATED weekly panel and method checks\n")
  panel <- ts_simulate(s, s$panel_seed)
  problems <- ts_validate(panel, config$schema)
  if (length(problems)) {
    stop(
      paste("The simulated panel breaks its own plan:", paste(problems, collapse = "; ")),
      call. = FALSE
    )
  }
  result <- c(
    list(source = source_check, weekly_rows = nrow(panel$weekly)),
    ts_compute(root, s, panel)
  )

  export <- function(z, name) {
    z$simulated <- TRUE
    write_table(z, file.path(out, paste0(name, ".csv")))
  }
  write_table(data.frame(source_check, synthetic = TRUE), file.path(out, "source_check.csv"))
  for (k in names(panel)) export(panel[[k]], paste0("SIMULATED_", k))
  export(result$recovery, "trend_recovery")
  export(result$components, "trend_components")
  export(result$demand$weeks, "demand_forecast")
  export(result$demand$errors, "demand_errors")
  export(result$warning, "early_warning")
  export(result$repeats, "early_warning_repeats")
  export(result$leaving, "leaving_model")
  export(result$detection, "trend_flags")
  export(result$limits, "trend_limits")
  export(result$needed, "students_needed")
  ts_write_figures(result, s, out)
  ts_write_report(result, config, root)

  checks <- inf_run_cases(ts_result_cases(root, result, config), test_file, tests, "results")
  all_tests <- rbind(
    data.frame(suite = "timeseries_fixtures", fixtures),
    data.frame(suite = "timeseries_results", checks)
  )
  write_table(all_tests, file.path(out, "all_tests.csv"))
  writeLines(capture.output(sessionInfo()), file.path(out, "session_info.txt"))
  count <- function(x) sum(all_tests$status == x)
  write_table(
    data.frame(
      phase = 10,
      part = "time series",
      mode = mode,
      real_weekly_records = 0,
      simulated_weekly_records = nrow(panel$weekly),
      tests = nrow(all_tests),
      passed = count("PASS"),
      failed = count("FAIL"),
      skipped = count("SKIP"),
      elapsed_seconds = as.numeric(difftime(Sys.time(), started, units = "secs")),
      finished_utc = format(Sys.time(), tz = "UTC", usetz = TRUE),
      simulated = TRUE
    ),
    file.path(out, "run_manifest.csv")
  )
  if (any(all_tests$status != "PASS")) {
    stop("Time-series part incomplete; see outputs/timeseries/all_tests.csv", call. = FALSE)
  }
  cat(
    sprintf(
      "Phase 10 %s complete (time series): %d tests passed, 0 failed, 0 skipped. All weekly records are SIMULATED.\n",
      mode,
      nrow(all_tests)
    )
  )
  invisible(result)
}
