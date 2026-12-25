# Phase 7 orchestration: load frozen inputs, compare PCA with original features, export, test.
load_pca_modules <- function(root, envir = parent.frame()) {
  source(file.path(root, "R/predictive_pipeline.R"), local = envir)
  load_predictive_modules(root, envir = envir)
  for (f in c("09_pca.R", "pca_reporting.R")) sys.source(file.path(root, "R", f), envir = envir)
}

# Tables that describe the components of each full-training PCA.
pca_describe <- function(result, training, config) {
  s <- config$settings
  variance <- list()
  loadings <- list()
  stability <- list()
  for (set in names(result$final_pca)) {
    p <- result$final_pca[[set]]
    parallel <- pca_parallel_analysis(
      pca_impute(p, training), s$parallel_B, s$parallel_quantile, s$parallel_seed
    )
    labels <- pca_component_labels(p$rotation, s$loading_label_minimum)
    variance[[set]] <- data.frame(
      feature_set = set,
      component = seq_along(p$eigenvalues),
      eigenvalue = p$eigenvalues,
      percent = 100 * p$explained,
      cumulative_percent = 100 * p$cumulative,
      shuffled_threshold = parallel$shuffled_threshold,
      above_threshold = parallel$component <= parallel$retained,
      strong_loadings = unname(labels)
    )
    loadings[[set]] <- data.frame(
      feature_set = set,
      variable = rep(p$features, ncol(p$rotation)),
      component = rep(seq_len(ncol(p$rotation)), each = nrow(p$rotation)),
      loading = as.vector(p$rotation)
    )
    folds <- lapply(1:5, function(f) result$fold_pca[[paste(set, f)]]$rotation)
    stability[[set]] <- cbind(feature_set = set, pca_stability(p$rotation, folds))
  }
  bind <- function(z) {
    z <- do.call(rbind, z)
    rownames(z) <- NULL
    z
  }
  list(variance = bind(variance), loadings = bind(loadings), stability = bind(stability))
}

# Phase 4 results on the same folds and validation rows, quoted from its saved table.
pca_phase4_context <- function(root) {
  z <- utils::read.csv(file.path(root, "outputs/models/selection.csv"), stringsAsFactors = FALSE)
  z[
    z$configuration %in% c("previous", "full"),
    c("kind", "configuration", "metric", "cv_mean", "cv_sd", "validation")
  ]
}

run_phase7 <- function(root, mode = "smoke") {
  started <- Sys.time()
  load_pca_modules(root, envir = environment(run_phase7))
  require_project_package("ggplot2")
  require_project_package("testthat")
  out <- file.path(root, "outputs/pca")
  tests <- file.path(out, "tests")
  dir.create(tests, recursive = TRUE, showWarnings = FALSE)
  config <- pca_config(root)
  invisible(verify_preservation(root))

  cohort <- filter_undergraduates(
    load_dataset(data_file(root), expected_rows = 100000L),
    expected_n = 40248L
  )
  split <- utils::read.csv(
    file.path(root, "outputs/models/split_manifest.csv"),
    stringsAsFactors = FALSE
  )
  folds <- utils::read.csv(
    file.path(root, "outputs/models/fold_manifest.csv"),
    stringsAsFactors = FALSE
  )
  data <- pca_development_data(cohort, split)
  rm(cohort) # Test rows are gone before any Phase 7 fit.

  source(file.path(root, "tests/cases/pca_cases.R"), local = TRUE)
  test_file <- file.path(root, "tests/cases/run_cases.R")
  fixtures <- inf_run_cases(
    pca_fixture_cases(root, data$training, config),
    test_file,
    tests,
    "fixtures"
  )
  if (any(fixtures$status != "PASS")) {
    stop("PCA fixture tests failed; comparison not run", call. = FALSE)
  }

  cat(
    "Phase 7: comparing PCA variants with original features (training folds and validation only)\n"
  )
  result <- pca_compare(data$training, data$validation, folds, config$features, config$settings)
  result$context <- pca_phase4_context(root)
  described <- pca_describe(result, data$training, config)
  described$scaling <- pca_scaling_check(pca_impute(result$final_pca$primary_11, data$training))

  export <- function(z, name) {
    z$synthetic <- TRUE
    write_table(z, file.path(out, paste0(name, ".csv")))
  }
  export(result$summary, "comparison_summary")
  export(result$cv_long, "cv_metrics")
  export(result$validation_metrics, "validation_metrics")
  export(result$differences, "validation_differences")
  export(result$context, "context_phase4")
  export(described$variance, "variance_explained")
  export(described$loadings, "loadings")
  export(described$stability, "stability")
  export(described$scaling, "scaling_check")
  saveRDS(result[c("oof", "validation_predictions")], file.path(out, "predictions.rds"))
  saveRDS(
    list(final_pca = result$final_pca, fold_pca = result$fold_pca),
    file.path(out, "pca_objects.rds")
  )
  pca_write_figures(result, described, data$training, config, out)
  pca_write_report(result, described, config, root)

  checks <- inf_run_cases(
    pca_result_cases(root, result, data$training, data$validation, folds, config),
    test_file,
    tests,
    "results"
  )
  all_tests <- rbind(
    data.frame(suite = "pca_fixtures", fixtures),
    data.frame(suite = "pca_results", checks)
  )
  write_table(all_tests, file.path(out, "all_tests.csv"))
  writeLines(capture.output(sessionInfo()), file.path(out, "session_info.txt"))
  write_table(
    data.frame(
      phase = 7,
      mode = mode,
      training = nrow(data$training),
      validation = nrow(data$validation),
      test_rows_used = 0,
      tests = nrow(all_tests),
      passed = sum(all_tests$status == "PASS"),
      failed = sum(all_tests$status == "FAIL"),
      skipped = sum(all_tests$status == "SKIP"),
      elapsed_seconds = as.numeric(difftime(Sys.time(), started, units = "secs")),
      finished_utc = format(Sys.time(), tz = "UTC", usetz = TRUE),
      synthetic = TRUE
    ),
    file.path(out, "run_manifest.csv")
  )
  if (any(all_tests$status != "PASS")) {
    stop("Phase 7 incomplete; see outputs/pca/all_tests.csv", call. = FALSE)
  }
  cat(
    sprintf(
      "Phase 7 complete: %d PCA tests passed, 0 failed, 0 skipped. No test-partition record was used.\n",
      nrow(all_tests)
    )
  )
  invisible(result)
}
