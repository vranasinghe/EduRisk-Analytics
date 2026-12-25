load_predictive_modules <- function(root, envir = parent.frame()) {
  for (f in c(
      "inference_registry.R", "04_statistical_inference.R", "inference_reporting.R",
      "inference_pipeline.R", "eda_descriptive.R", "eda_outliers.R", "predictive_contract.R",
      "predictive_preprocessing.R", "predictive_metrics.R", "predictive_models.R",
      "predictive_diagnostics.R", "predictive_reporting.R", "rebuild_models.R"
    )) {
    sys.source(file.path(root, "R", f), envir = envir)
  }
}

# The hashes recorded when the models were fitted. They are returned only if the code is still the
# same program; config/model_code.csv links each recorded hash to a fingerprint that ignores
# comments and layout.
p4_model_source_hash <- function(root) {
  saved <- utils::read.csv(file.path(root, "config/model_code.csv"), stringsAsFactors = FALSE)
  files <- file.path(root, saved$path)
  same <- vapply(files, code_fingerprint, "") == saved$fingerprint
  data.frame(path = saved$path, md5 = unname(ifelse(same, saved$md5, tools::md5sum(files))))
}

p4_freeze_models <- function(root, settings) {
  paths <- c(
    "linear_model.rds", "logistic_model.rds", "regression_recipe.rds", "classification_recipe.rds",
    "split_manifest.csv", "fold_manifest.csv", "selection.csv", "calibration_comparison.csv",
    "model_source.csv", "development.rds", "test_vault.rds"
  )
  absolute <- file.path(root, "outputs/models", paths)
  metadata <- data.frame(
    path = paste0("outputs/models/", paths),
    md5 = unname(tools::md5sum(absolute))
  )
  path <- file.path(root, "outputs/models/evaluation_freeze.csv")
  if (file.exists(path)) {
    freeze <- utils::read.csv(path, stringsAsFactors = FALSE)
    stopifnot(identical(metadata$path, freeze$path), matches_freeze(root, freeze))
  } else {
    write_table(metadata, path)
  }
  metadata
}

p4_release_test <- function(root) {
  out <- file.path(root, "outputs/models")
  freeze <- utils::read.csv(file.path(out, "evaluation_freeze.csv"), stringsAsFactors = FALSE)
  stopifnot(matches_freeze(root, freeze))
  receipt_path <- file.path(out, "evaluation_receipt.rds")
  result_path <- file.path(out, "test_evaluation.rds")
  if (file.exists(receipt_path)) {
    receipt <- readRDS(receipt_path)
    if (!identical(receipt$status, "completed") || !file.exists(result_path)) {
      stop(
        "Final test was already released but not completed; no automatic second release permitted"
      )
    }
    if (!identical(receipt$result_md5, unname(tools::md5sum(result_path)))) {
      stop("Saved final evaluation hash mismatch")
    }
    cat("Reusing the completed frozen test evaluation; no second release.\n")
    return(readRDS(result_path))
  }
  receipt <- list(
    status = "started",
    started_utc = format(Sys.time(), tz = "UTC", usetz = TRUE),
    freeze = freeze,
    release_count = 1L
  )
  saveRDS(receipt, receipt_path) # Record consumption BEFORE reading held-out records.
  test <- readRDS(file.path(out, "test_vault.rds"))
  dev <- readRDS(file.path(out, "development.rds"))
  settings <- readRDS(file.path(root, "config/phase4_settings.rds"))
  reg <- readRDS(file.path(out, "linear_model.rds"))
  cl <- readRDS(file.path(out, "logistic_model.rds"))
  pi <- predict_exam_score(reg, test[, reg$recipe$predictors, drop = FALSE])
  prob <- predict_failure_probability(cl, test[, cl$recipe$predictors, drop = FALSE])
  predictions <- data.frame(
    student_id = test$student_id,
    exam_score = test$exam_score,
    pass_status = test$pass_status,
    predicted_score = pi$estimate,
    pi_lower = pi$lower,
    pi_upper = pi$upper,
    failure_probability = prob,
    predicted_status = ifelse(prob >= settings$threshold, "Fail", "Pass"),
    synthetic = TRUE
  )
  reg_models <- c(list(selected = reg), dev$models$regression[c("mean", "previous")])
  class_models <- c(list(selected = cl), dev$models$classification[c("majority", "previous")])
  rm <- list()
  cm <- list()
  uncertainty <- list()
  for (n in names(reg_models)) {
    m <- reg_models[[n]]
    p <- predict_exam_score(m, test[, m$recipe$predictors, drop = FALSE])
    metrics <- p4_regression_metrics(
      test$exam_score, p$estimate, as.matrix(p[, c("lower", "upper")])
    )
    rm[[n]] <- data.frame(configuration = n, as.list(metrics), synthetic = TRUE)
    uncertainty[[paste0("regression_", n)]] <- cbind(
      kind = "regression",
      configuration = n,
      p4_bootstrap(
        test$exam_score,
        p$estimate,
        "regression",
        as.matrix(p[, c("lower", "upper")]),
        B = settings$bootstrap_B,
        seed = settings$bootstrap_seed
      )
    )
  }
  for (n in names(class_models)) {
    m <- class_models[[n]]
    p <- predict_failure_probability(m, test[, m$recipe$predictors, drop = FALSE])
    metrics <- p4_classification_metrics(test$pass_status, p)
    cal <- p4_calibration(test$pass_status, p)
    cm[[n]] <- data.frame(configuration = n, as.list(metrics), as.list(cal), synthetic = TRUE)
    uncertainty[[paste0("classification_", n)]] <- cbind(
      kind = "classification",
      configuration = n,
      p4_bootstrap(
        test$pass_status,
        p,
        "classification",
        B = settings$bootstrap_B,
        seed = settings$bootstrap_seed
      )
    )
  }
  raw <- p4_predict(cl, test[, cl$recipe$predictors, drop = FALSE])
  cal_compare <- rbind(
    data.frame(method = "uncalibrated", as.list(p4_classification_metrics(test$pass_status, raw))),
    data.frame(
      method = "frozen selected calibration",
      as.list(p4_classification_metrics(test$pass_status, prob))
    )
  )
  result <- list(
    predictions = predictions,
    regression = do.call(rbind, rm),
    classification = do.call(rbind, cm),
    uncertainty = do.call(rbind, uncertainty),
    reliability = p4_reliability(test$pass_status, prob),
    curves = p4_curves(test$pass_status, prob),
    calibration_comparison = cal_compare,
    population = data.frame(
      n = nrow(test),
      fail = sum(test$pass_status == "Fail"),
      pass = sum(test$pass_status == "Pass"),
      fail_prevalence = mean(test$pass_status == "Fail"),
      fail_prevalence_low = inf_wilson(sum(test$pass_status == "Fail"), nrow(test))[1],
      fail_prevalence_high = inf_wilson(sum(test$pass_status == "Fail"), nrow(test))[2],
      synthetic = TRUE
    )
  )
  saveRDS(result, result_path)
  receipt$status <- "completed"
  receipt$completed_utc <- format(Sys.time(), tz = "UTC", usetz = TRUE)
  receipt$result_md5 <- unname(tools::md5sum(result_path))
  saveRDS(receipt, receipt_path)
  cat("One frozen final test evaluation completed. This test is now consumed.\n")
  result
}

run_phase4 <- function(root, mode = "smoke") {
  run_started <- Sys.time()
  load_predictive_modules(root, envir = environment(run_phase4))
  out <- file.path(root, "outputs/models")
  dir.create(out, recursive = TRUE, showWarnings = FALSE)
  testdir <- file.path(out, "tests")
  dir.create(testdir, showWarnings = FALSE)
  require_project_package("ggplot2")
  require_project_package("testthat")
  require_project_package("MASS")
  protocol <- utils::read.csv(file.path(out, "protocol_freeze.csv"))
  stopifnot(identical(unname(tools::md5sum(file.path(root, protocol$path))), protocol$md5))
  settings <- readRDS(file.path(root, "config/phase4_settings.rds"))
  stopifnot(identical(settings, predictive_settings()))
  full <- load_dataset(data_file(root), expected_rows = 100000L)
  u <- filter_undergraduates(full, expected_n = 40248L)
  stopifnot(
    identical(u, readRDS(file.path(root, "outputs/data_quality/undergraduate_non_imputed.rds")))
  )
  source(file.path(root, "tests/cases/predictive_cases.R"), local = TRUE)
  fixture_cases <- predictive_fixture_cases(root, u)
  preflight <- inf_run_cases(
    fixture_cases,
    file.path(root, "tests/cases/run_cases.R"),
    testdir,
    "preflight"
  )
  if (any(preflight$status != "PASS")) {
    stop("Predictive preflight failed; no cohort fit/test release")
  }
  generated <- p4_split(u, settings$split_seed)
  splitfile <- file.path(out, "split_manifest.csv")
  if (file.exists(splitfile)) {
    split <- utils::read.csv(splitfile, stringsAsFactors = FALSE)
    stopifnot(identical(split, generated))
  } else {
    split <- generated
    write_table(split, splitfile)
  }
  training <- u[split$partition == "train", ]
  validation <- u[split$partition == "validation", ]
  foldfile <- file.path(out, "fold_manifest.csv")
  generated <- p4_folds(training, settings$folds, settings$fold_seed)
  if (file.exists(foldfile)) {
    folds <- utils::read.csv(foldfile)
    stopifnot(identical(folds, generated))
  } else {
    folds <- generated
    write_table(folds, foldfile)
  }
  vault <- file.path(out, "test_vault.rds")
  if (!file.exists(vault)) saveRDS(u[split$partition == "test", ], vault)
  predictors <- predictive_contract()$variable[predictive_contract()$retrospective_eligible]
  cache <- file.path(out, "development.rds")
  sourcehash <- p4_model_source_hash(root)
  development_reused <- file.exists(cache)
  if (file.exists(cache)) {
    stopifnot(
      identical(
        utils::read.csv(file.path(out, "model_source.csv"), stringsAsFactors = FALSE),
        sourcehash
      )
    )
    developed <- readRDS(cache)
    cat("Reusing frozen training/CV development artifacts.\n")
  } else {
    if (file.exists(file.path(out, "evaluation_receipt.rds"))) {
      stop("Consumed test prevents new development on this evaluation")
    }
    developed <- p4_develop(training, validation, predictors, folds, settings)
    saveRDS(developed, cache)
    write_table(sourcehash, file.path(out, "model_source.csv"))
  }
  for (n in c("regression", "classification")) {
    write_table(developed$cv[[n]], file.path(out, paste0("cv_", n, ".csv")))
    write_table(developed$performance[[n]], file.path(out, paste0(n, "_training_validation.csv")))
  }
  for (n in c("oof", "audit", "stepwise_trace")) {
    write_table(developed$cv[[n]], file.path(out, paste0("cv_", n, ".csv")))
  }
  saveRDS(developed$cv$recipes, file.path(out, "cv_recipes.rds"))
  write_table(developed$selection, file.path(out, "selection.csv"))
  write_table(developed$calibration_comparison, file.path(out, "calibration_comparison.csv"))
  objects <- list(
    linear_model = developed$final_regression,
    logistic_model = developed$final_classification,
    regression_recipe = developed$final_regression$recipe,
    classification_recipe = developed$final_classification$recipe
  )
  for (n in names(objects)) {
    path <- file.path(out, paste0(n, ".rds"))
    if (!file.exists(path)) saveRDS(objects[[n]], path)
  }
  diagnostic <- list(
    regression = p4_diagnostics(developed$final_regression),
    classification = p4_diagnostics(developed$final_classification)
  )
  for (kind in names(diagnostic)) {
    for (n in names(diagnostic[[kind]])) {
      write_table(diagnostic[[kind]][[n]], file.path(out, paste0(kind, "_", n, ".csv")))
    }
    p4_diagnostic_plots(diagnostic[[kind]], kind, root)
  }
  pretest <- inf_run_cases(
    predictive_integration_cases(root, u, split, training, validation, developed, folds),
    file.path(root, "tests/cases/run_cases.R"),
    testdir,
    "integration"
  )
  if (any(pretest$status != "PASS")) stop("Integration invariants failed; test release prohibited")
  freeze <- p4_freeze_models(root, settings)
  evaluation <- p4_release_test(root)
  for (n in names(evaluation)) {
    z <- evaluation[[n]]
    z$synthetic <- TRUE
    write_table(z, file.path(out, paste0("test_", n, ".csv")))
  }
  p4_evaluation_plots(evaluation$predictions, root)
  postcases <- predictive_final_cases(root, evaluation, developed, validation)
  post <- inf_run_cases(
    postcases,
    file.path(root, "tests/cases/run_cases.R"),
    testdir,
    "final_artifacts"
  )
  combined <- rbind(
    data.frame(suite = "predictive_fixtures", preflight),
    data.frame(suite = "predictive_integration", pretest),
    data.frame(suite = "predictive_final", post)
  )
  write_table(combined, file.path(out, "all_tests.csv"))
  writeLines(capture.output(sessionInfo()), file.path(out, "session_info.txt"))
  write_table(
    environment_diagnostics(root, c("renv", "testthat", "ggplot2", "MASS")),
    file.path(out, "dependencies.csv")
  )
  manifest <- data.frame(
    phase = 4,
    mode = mode,
    scenario = settings$scenario,
    train = nrow(training),
    validation = nrow(validation),
    test = nrow(evaluation$predictions),
    new_tests = nrow(preflight) + nrow(pretest) + nrow(post),
    passed = sum(combined$status == "PASS"),
    failed = sum(combined$status == "FAIL"),
    skipped = sum(combined$status == "SKIP"),
    final_test_releases = readRDS(file.path(out, "evaluation_receipt.rds"))$release_count,
    development_reused = development_reused,
    elapsed_seconds = as.numeric(difftime(Sys.time(), run_started, units = "secs")),
    finished_utc = format(Sys.time(), tz = "UTC", usetz = TRUE),
    synthetic = TRUE,
    next_phase_started = FALSE
  )
  write_table(manifest, file.path(out, "run_manifest.csv"))
  p4_write_reports(root, developed, evaluation, diagnostic, split, manifest)
  if (any(combined$status != "PASS")) {
    stop("Phase 4 incomplete; see saved test evidence; test evaluation already consumed")
  }
  cat(
    sprintf(
      "Phase 4 complete: %d PASS, %d FAIL, %d SKIP; final test releases=%d. Stop after Phase 4.\n",
      manifest$passed,
      manifest$failed,
      manifest$skipped,
      manifest$final_test_releases
    )
  )
  invisible(evaluation)
}
