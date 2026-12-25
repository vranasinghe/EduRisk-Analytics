# Run a named list of checks through testthat and save one row per check.
inf_run_cases <- function(cases, file, out, prefix) {
  dir.create(out, recursive = TRUE, showWarnings = FALSE)
  env <- new.env(parent = environment())
  env$.cases <- cases
  require_project_package("testthat")
  native <- testthat::test_file(file, env = env, reporter = "summary", stop_on_failure = FALSE)
  saveRDS(native, file.path(out, paste0(prefix, "_testthat_results.rds")))
  z <- as.data.frame(native)
  writeLines(capture.output(print(z)), file.path(out, paste0(prefix, "_testthat_results.txt")))
  result <- data.frame(
    test = z$test,
    status = ifelse(z$failed > 0 | z$error, "FAIL", ifelse(z$skipped, "SKIP", "PASS")),
    engine = "testthat"
  )
  write_table(result, file.path(out, paste0(prefix, "_tests.csv")))
  result
}

run_phase3 <- function(root, full, undergraduate, mode = "smoke") {
  out <- file.path(root, "outputs/inference")
  dir.create(out, recursive = TRUE, showWarnings = FALSE)
  invisible(verify_preservation(root))
  for (f in c("inference_registry.R", "04_statistical_inference.R", "inference_reporting.R")) {
    sys.source(file.path(root, "R", f), envir = environment())
  }
  # EDA utilities are sourced read-only; existing EDA exports are never regenerated here.
  source(file.path(root, "R/eda_descriptive.R"), local = TRUE)
  source(file.path(root, "R/eda_outliers.R"), local = TRUE)
  registry <- utils::read.csv(
    file.path(root, "config/inference_hypotheses.csv"),
    stringsAsFactors = FALSE
  )
  stopifnot(identical(registry, inference_registry()))
  freeze <- utils::read.csv(file.path(out, "registry_freeze.csv"), stringsAsFactors = FALSE)
  stopifnot(identical(unname(tools::md5sum(file.path(root, freeze$path))), freeze$md5))
  write_table(registry, file.path(out, "hypothesis_registry.csv"))
  saved <- readRDS(file.path(root, "outputs/data_quality/undergraduate_non_imputed.rds"))
  stopifnot(identical(saved, undergraduate))
  warnings <- character()
  cat(
    "Phase 3: frozen exploratory registry; computing available-case inference and prespecified sensitivity scenarios\n"
  )
  start <- Sys.time()
  a <- withCallingHandlers(run_inference_analysis(registry, full, saved), warning = function(w) {
    warnings <<- c(warnings, conditionMessage(w))
    invokeRestart("muffleWarning")
  })
  write_table(data.frame(warning = warnings), file.path(out, "statistical_warnings.csv"))
  for (n in names(a)) {
    z <- a[[n]]
    z$synthetic <- TRUE
    write_table(
      z,
      file.path(out, paste0(if (n == "results") "statistical_inference_results" else n, ".csv"))
    )
  }
  # A bounded-outcome missing-data sensitivity; no MAR/MCAR assumption or confidence claim.
  bounds <- do.call(rbind, lapply(c("High", "Low"), function(g) {
    v <- saved$attendance_percentage[saved$family_income == g]
    data.frame(
      group = g,
      n = length(v),
      missing = sum(is.na(v)),
      lower_mean = (sum(v, na.rm = TRUE) + 40 * sum(is.na(v))) / length(v),
      upper_mean = (sum(v, na.rm = TRUE) + 100 * sum(is.na(v))) / length(v)
    )
  }))
  write_table(transform(bounds, synthetic = TRUE), file.path(out, "attendance_missing_bounds.csv"))
  a$bounds <- bounds
  source(file.path(root, "tests/cases/inference_cases.R"), local = TRUE)
  tests <- inf_run_cases(
    inference_test_cases(root, full, saved, registry, a),
    file.path(root, "tests/cases/run_cases.R"),
    out,
    "inference"
  )
  combined <- data.frame(suite = "inference", tests)
  write_table(combined, file.path(out, "all_tests.csv"))
  writeLines(capture.output(sessionInfo()), file.path(out, "session_info.txt"))
  write_table(
    environment_diagnostics(root, c("renv", "testthat", "ggplot2")),
    file.path(out, "dependencies.csv")
  )
  manifest <- data.frame(
    phase = 3,
    mode = mode,
    undergraduates = nrow(saved),
    registry_hypotheses = nrow(registry),
    result_rows = nrow(a$results),
    tests = nrow(combined),
    passed = sum(combined$status == "PASS"),
    failed = sum(combined$status == "FAIL"),
    skipped = sum(combined$status == "SKIP"),
    statistical_warnings = length(warnings),
    elapsed_seconds = as.numeric(difftime(Sys.time(), start, units = "secs")),
    synthetic = TRUE,
    predictive_fits = "none",
    input_md5 = unname(tools::md5sum(data_file(root)))
  )
  write_table(manifest, file.path(out, "run_manifest.csv"))
  inf_write_report(registry, a, manifest, root)
  if (any(combined$status != "PASS")) stop("Phase 3 validation not complete; see all_tests.csv")
  cat(
    sprintf(
      "Phase 3 complete: %d tests passed, %d failed, %d skipped.\n",
      manifest$passed,
      manifest$failed,
      manifest$skipped
    )
  )
  invisible(a)
}
