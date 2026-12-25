# Load the data and saved results that one part of the tests needs, and return its named checks.
# Nothing here writes a result, fits a Bayesian model or scores the test set again.
CASE_FILES <- c(
  foundation = "", exploration = "", inference = "", reporting = "",
  models = paste(
    "outputs/models/development.rds", "outputs/models/linear_model.rds",
    "outputs/models/logistic_model.rds", "outputs/models/test_vault.rds", sep = "|"
  ),
  pca = "outputs/pca/predictions.rds",
  bayesian_checks = "outputs/bayesian/fits/full_36_weak.rds",
  bayesian_results = "outputs/bayesian/fits/full_36_weak.rds|outputs/bayesian/predictions.rds",
  policy = "outputs/bayesian/predictions.rds|outputs/models/logistic_model.rds",
  trial = "outputs/bayesian/predictions.rds", weekly = "",
  dashboard = paste(
    "outputs/models/linear_model.rds", "outputs/models/logistic_model.rds",
    "outputs/bayesian/predictions.rds", "outputs/bayesian/fits/full_36_weak.rds", sep = "|"
  )
)

# Files that are kept on one computer only. Without them the part is skipped, and says why.
missing_for <- function(root, part) {
  needed <- c(
    "data/raw/student_exam_performance.csv", "outputs/data_quality/undergraduate_non_imputed.rds",
    strsplit(CASE_FILES[[part]], "|", fixed = TRUE)[[1]]
  )
  needed[!file.exists(file.path(root, needed))]
}

# The saved tables of the hypothesis tests.
saved_inference <- function(read) {
  tables <- c(
    results = "statistical_inference_results", diagnostics = "diagnostics", cells = "cells",
    groups = "groups", legacy = "legacy", coefficients = "coefficients", bins = "bins",
    posthoc = "posthoc", accounting = "accounting", bounds = "attendance_missing_bounds"
  )
  lapply(tables, function(n) read(sprintf("outputs/inference/%s.csv", n)))
}

# Load the code that one part tests.
load_part_modules <- function(root, part, envir) {
  bring <- function(file) sys.source(file.path(root, file), envir = envir)
  load_phase1_modules(root, envir = envir)
  pipeline <- c(
    foundation = "inference", exploration = "inference", inference = "predictive",
    reporting = "predictive", models = "predictive", pca = "pca", bayesian_checks = "bayesian",
    bayesian_results = "bayesian", policy = "decision", trial = "experiment",
    weekly = "timeseries", dashboard = "dashboard"
  )[[part]]
  bring(sprintf("R/%s_pipeline.R", pipeline))
  loader <- c(
    predictive = "load_predictive_modules", pca = "load_pca_modules",
    bayesian = "load_bayesian_modules", decision = "load_decision_modules",
    experiment = "load_design_modules", timeseries = "load_timeseries_modules",
    dashboard = "load_dashboard_modules"
  )
  if (pipeline %in% names(loader)) {
    get(loader[[pipeline]], envir = envir)(root, envir = envir)
  }
}

load_cases <- function(root, part, envir = globalenv()) {
  bring <- function(file) sys.source(file.path(root, file), envir = envir)
  read <- function(path) utils::read.csv(file.path(root, path), stringsAsFactors = FALSE)
  load_part_modules(root, part, envir)
  if (part == "dashboard") {
    bring("tests/cases/dashboard_cases.R")
    log <- tempfile(fileext = ".log")
    return(c(
      app_fixture_cases(root, export_bundle(root)),
      app_result_cases(root, dashboard_start_once(root, log))
    ))
  }
  full <- load_dataset(data_file(root), expected_rows = 100000L)
  u <- filter_undergraduates(full, expected_n = 40248L)
  if (part == "foundation") {
    bring("tests/cases/foundation_cases.R")
    return(phase1_test_cases(root, full, u))
  }
  if (part == "exploration") {
    bring("R/eda_pipeline.R")
    load_phase2_modules(root, envir = envir)
    a <- eda_analysis(full, u)
    bring("tests/cases/eda_cases.R")
    return(eda_test_cases(root, full, u, a, eda_build_figures(u, full, a, a$sample_data)))
  }
  if (part %in% c("inference", "reporting")) {
    a <- saved_inference(read)
    registry <- read("outputs/inference/hypothesis_registry.csv")
    if (part == "inference") {
      bring("tests/cases/inference_cases.R")
      return(inference_test_cases(root, full, u, registry, a))
    }
    bring("tests/cases/reporting_correction_cases.R")
    before <- read("tests/baseline/inference_before_correction.csv")
    return(reporting_correction_cases(root, full, u, registry, a, before))
  }
  if (part == "weekly") {
    bring("tests/cases/timeseries_cases.R")
    config <- ts_config(root)
    result <- list(
      source = ts_source_check(full, "student_id"),
      detection = read("outputs/timeseries/trend_flags.csv")
    )
    return(c(ts_fixture_cases(root, config), ts_result_cases(root, result, config)))
  }
  if (part == "trial") {
    bring("tests/cases/experiment_cases.R")
    config <- design_config(root)
    data <- design_load_data(root)
    result <- design_compute(data, config$settings)
    return(c(design_fixture_cases(root, config), design_result_cases(root, result, data, config)))
  }
  if (part == "policy") {
    return(load_policy_cases(root, bring))
  }
  split <- read("outputs/models/split_manifest.csv")
  folds <- read("outputs/models/fold_manifest.csv")
  training <- u[split$partition == "train", ]
  validation <- u[split$partition == "validation", ]
  if (part == "models") {
    bring("tests/cases/predictive_cases.R")
    developed <- readRDS(file.path(root, "outputs/models/development.rds"))
    evaluation <- readRDS(file.path(root, "outputs/models/test_evaluation.rds"))
    return(c(
      predictive_fixture_cases(root, u),
      predictive_integration_cases(root, u, split, training, validation, developed, folds),
      predictive_final_cases(root, evaluation, developed, validation)
    ))
  }
  if (part == "pca") {
    bring("tests/cases/pca_cases.R")
    config <- pca_config(root)
    result <- pca_compare(training, validation, folds, config$features, config$settings)
    result$context <- pca_phase4_context(root)
    return(c(
      pca_fixture_cases(root, training, config),
      pca_result_cases(root, result, training, validation, folds, config)
    ))
  }
  bring("tests/cases/bayesian_cases.R")
  config <- bayes_config(root)
  if (part == "bayesian_checks") return(bayes_fixture_cases(root, training, config))
  data <- bayes_load_data(root, config)
  designs <- bayes_designs(data, config)
  fits <- bayes_fit_stage(root, data, designs, config, "smoke")
  bayes_result_cases(root, bayes_analyse(root, data, designs, fits, config), data, config)
}

# The lock and the receipt already exist, so the policies are only compared here, not chosen again.
load_policy_cases <- function(root, bring) {
  bring("tests/cases/decision_cases.R")
  config <- decision_config(root)
  s <- config$settings
  out <- file.path(root, "outputs/decision")
  stopifnot(file.exists(file.path(out, c("policy_lock.csv", "reused_test_receipt.csv"))))
  data <- decision_load_data(root)
  policies <- do.call(rbind, lapply(c("bayes", "classical", "phase4"), function(k) {
    v <- data[[k]]$validation
    decision_policies(decision_select(v$actual, v$probability, s)$chosen, k, s)
  }))
  lock <- decision_lock(policies, out)
  b <- data$bayes$evaluation
  result <- list(
    primary = decision_evaluate(
      list(bayes = b, classical = data$classical$evaluation), policies, s
    ),
    sensitivity = decision_sensitivity(b$actual, b$probability, s),
    repeated = decision_once(out, lock$md5, function() stop("must not score again"))
  )
  c(decision_fixture_cases(root, config), decision_result_cases(root, result, data, config))
}

# The same checks with invented records, for a copy without the private files. Checks of the real
# records or of private result files are not returned or cannot pass here; tests/expected_tests.csv
# marks them as "private".
load_demo_cases <- function(root, part, envir = globalenv()) {
  bring <- function(file) sys.source(file.path(root, file), envir = envir)
  read <- function(path) utils::read.csv(file.path(root, path), stringsAsFactors = FALSE)
  load_part_modules(root, part, envir)
  bring("R/demo.R")
  load_demo_modules(root, envir = envir)
  if (part == "dashboard") {
    bring("tests/cases/dashboard_cases.R")
    started <- dashboard_start_once(root, tempfile(fileext = ".log"))
    return(c(app_fixture_cases(root, app_load(root)), app_result_cases(root, started)))
  }
  if (part == "policy") {
    bring("tests/cases/decision_cases.R")
    return(decision_fixture_cases(root, decision_config(root)))
  }
  if (part == "trial") {
    bring("tests/cases/experiment_cases.R")
    return(design_fixture_cases(root, design_config(root)))
  }
  full <- demo_records()
  u <- filter_undergraduates(full)
  if (part == "foundation") {
    bring("tests/cases/foundation_cases.R")
    return(phase1_test_cases(root, full, u))
  }
  if (part == "exploration") {
    bring("R/eda_pipeline.R")
    load_phase2_modules(root, envir = envir)
    a <- eda_analysis(full, u)
    bring("tests/cases/eda_cases.R")
    return(eda_test_cases(root, full, u, a, eda_build_figures(u, full, a, a$sample_data)))
  }
  if (part %in% c("inference", "reporting")) {
    a <- saved_inference(read)
    registry <- read("outputs/inference/hypothesis_registry.csv")
    if (part == "inference") {
      bring("tests/cases/inference_cases.R")
      return(inference_test_cases(root, full, u, registry, a))
    }
    bring("tests/cases/reporting_correction_cases.R")
    before <- read("tests/baseline/inference_before_correction.csv")
    return(reporting_correction_cases(root, full, u, registry, a, before))
  }
  if (part == "weekly") {
    bring("tests/cases/timeseries_cases.R")
    config <- ts_config(root)
    result <- list(
      source = ts_source_check(full, "student_id"),
      detection = read("outputs/timeseries/trend_flags.csv")
    )
    return(c(ts_fixture_cases(root, config), ts_result_cases(root, result, config)))
  }
  training <- u[p4_split(u)$partition == "train", ]
  if (part == "models") {
    bring("tests/cases/predictive_cases.R")
    return(predictive_fixture_cases(root, u))
  }
  if (part == "pca") {
    bring("tests/cases/pca_cases.R")
    return(pca_fixture_cases(root, training, pca_config(root)))
  }
  bring("tests/cases/bayesian_cases.R")
  bayes_fixture_cases(root, training, bayes_config(root))
}
