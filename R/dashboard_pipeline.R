# Phase 11 orchestration: export saved results for the dashboard, then test the app and start it
# once. Smoke and full do the same work; nothing is fitted.
load_dashboard_modules <- function(root, envir = parent.frame()) {
  source(file.path(root, "R/decision_pipeline.R"), local = envir)
  load_decision_modules(root, envir = envir)
  for (f in c(
      "R/14_artifact_export.R",
      file.path("dashboard/modules", c("logic.R", "plots.R", "ui.R", "server.R"))
    )) {
    if (file.exists(file.path(root, f))) sys.source(file.path(root, f), envir = envir)
  }
}

# Start the real app in a separate R process, read its first page and stop it again.
dashboard_start_once <- function(
    root,
    log,
    wait = 60,
    command = function(port) c("--vanilla", file.path(root, "scripts/run_app.R"), port),
    wd = NULL,
    env = NULL) {
  port <- httpuv::randomPort()
  began <- Sys.time()
  app <- processx::process$new(
    file.path(R.home("bin"), "Rscript"),
    command(port),
    wd = wd,
    env = env,
    stdout = log,
    stderr = "2>&1"
  )
  on.exit(app$kill_tree())
  page <- NULL
  address <- sprintf("http://127.0.0.1:%d/", port)
  while (is.null(page) && app$is_alive() &&
      as.numeric(difftime(Sys.time(), began, units = "secs")) < wait) {
    Sys.sleep(.5)
    page <- tryCatch(
      suppressWarnings(paste(readLines(address, warn = FALSE, encoding = "UTF-8"), collapse = "\n")),
      error = function(e) NULL
    )
  }
  seconds <- as.numeric(difftime(Sys.time(), began, units = "secs"))
  size <- function(part) {
    tryCatch({
      f <- tempfile()
      suppressWarnings(utils::download.file(paste0(address, part), f, quiet = TRUE, mode = "wb"))
      file.size(f)
    }, error = function(e) 0)
  }
  figure <- size("fig-pca/scree.png")
  style <- size("app.css")
  # The data file is read by the app only; a visitor must not be able to download it.
  data_status <- tryCatch(
    attr(curlGetHeaders(paste0(address, "dashboard/data/app_bundle.rds")), "status"),
    error = function(e) 0L
  )
  Sys.sleep(1)
  list(
    status = if (is.null(page)) 0L else 200L,
    alive = app$is_alive(),
    seconds = seconds,
    page = if (is.null(page)) "" else page,
    figure = figure,
    style = style,
    data_status = data_status,
    log = paste(readLines(log, warn = FALSE), collapse = "\n")
  )
}

run_phase11 <- function(root, mode = "smoke") {
  started <- Sys.time()
  load_dashboard_modules(root, envir = environment(run_phase11))
  for (p in c("shiny", "bslib", "ggplot2", "commonmark", "processx", "httpuv", "testthat")) {
    require_project_package(p)
  }
  out <- file.path(root, "outputs/dashboard")
  tests <- file.path(out, "tests")
  dir.create(tests, recursive = TRUE, showWarnings = FALSE)
  invisible(verify_preservation(root))
  cat("Phase 11: exporting saved results for the dashboard; nothing is fitted\n")
  bundle <- export_bundle(root)
  source(file.path(root, "tests/cases/dashboard_cases.R"), local = TRUE)
  test_file <- file.path(root, "tests/cases/run_cases.R")
  fixtures <- inf_run_cases(app_fixture_cases(root, bundle), test_file, tests, "fixtures")
  if (any(fixtures$status != "PASS")) {
    stop("Dashboard tests failed; the app data file was not replaced", call. = FALSE)
  }
  export_save(root, bundle)
  cat("Phase 11: starting the app once in its own process\n")
  start <- dashboard_start_once(root, file.path(tests, "startup.log"))
  write_table(
    data.frame(
      status = start$status,
      still_running = start$alive,
      seconds = round(start$seconds, 1),
      page_characters = nchar(start$page),
      figure_bytes = start$figure
    ),
    file.path(out, "startup.csv")
  )
  checks <- inf_run_cases(app_result_cases(root, start), test_file, tests, "results")
  all_tests <- rbind(
    data.frame(suite = "dashboard_fixtures", fixtures),
    data.frame(suite = "dashboard_results", checks)
  )
  write_table(all_tests, file.path(out, "all_tests.csv"))
  writeLines(capture.output(sessionInfo()), file.path(out, "session_info.txt"))
  count <- function(x) sum(all_tests$status == x)
  write_table(
    data.frame(
      phase = 11,
      mode = mode,
      sources = nrow(bundle$sources),
      bundle_bytes = file.size(file.path(root, "dashboard/data/app_bundle.rds")),
      models_fitted = 0,
      tests = nrow(all_tests),
      passed = count("PASS"),
      failed = count("FAIL"),
      skipped = count("SKIP"),
      elapsed_seconds = as.numeric(difftime(Sys.time(), started, units = "secs")),
      finished_utc = format(Sys.time(), tz = "UTC", usetz = TRUE),
      synthetic = TRUE
    ),
    file.path(out, "run_manifest.csv")
  )
  if (any(all_tests$status != "PASS")) {
    stop("Phase 11 incomplete; see outputs/dashboard/all_tests.csv", call. = FALSE)
  }
  cat(
    sprintf(
      "Phase 11 %s complete: %d tests passed, 0 failed, 0 skipped. The app started in %.0f seconds.\n",
      mode,
      nrow(all_tests),
      start$seconds
    )
  )
  invisible(bundle)
}
