# The analysis steps in order. Each step reads saved results of earlier steps, runs its own checks
# and records the hashes of its result files.
ANALYSIS_STEPS <- data.frame(
  step = c(
    "quality", "exploration", "inference", "models", "pca", "bayesian", "policy", "comparison",
    "groups", "trial", "weekly", "review", "dashboard"
  ),
  folder = c(
    "data_quality", "eda", "inference", "models", "pca", "bayesian", "decision", "comparison",
    "groups", "experiment", "timeseries", "review", "dashboard"
  ),
  pipeline = c(
    "", "eda_pipeline.R", "inference_pipeline.R", "predictive_pipeline.R", "pca_pipeline.R",
    "bayesian_pipeline.R", "decision_pipeline.R", "comparison_pipeline.R",
    "groups_pipeline.R", "experiment_pipeline.R", "timeseries_pipeline.R",
    "review_pipeline.R", "dashboard_pipeline.R"
  ),
  reports = c(
    "", "eda_report.md", "inference_report.md", "predictive_modelling_report.md", "pca_report.md",
    "bayesian_report.md", "cost_policy_report.md",
    "model_comparison.md|model_card_marks.md|model_card_failure.md|model_card_bayesian.md",
    "responsible_use.md",
    "experiment_design_report.md|trial_protocol.md",
    "timeseries_proposal.md", "statistical_review.md", ""
  ),
  what = c(
    "Check the raw data and keep the undergraduate records",
    "Describe the data: tables and figures",
    "Hypothesis tests with effect sizes and intervals",
    "Linear and logistic regression, saved test evaluation",
    "Principal components against the original inputs",
    "Bayesian logistic regression (--refit runs the sampler again, about nine minutes)",
    "Alert limits from assumed costs",
    "All models on the same records; whole inputs instead of single categories; model cards",
    "Mistakes by group of students, background information, signs of leaks",
    "Plan for a randomised trial; no trial has been run",
    "Plan for weekly records; simulated data only",
    "Link each published number to its source and measure known problems",
    "Export the saved results for the app and start it once"
  ),
  stringsAsFactors = FALSE
)

# Files that Git leaves out, the step that makes each one and the steps that read it.
STEP_INPUTS <- data.frame(
  path = c(
    "data/raw/student_exam_performance.csv", "outputs/data_quality/undergraduate_non_imputed.rds",
    "outputs/models/development.rds", "outputs/models/linear_model.rds",
    "outputs/models/logistic_model.rds", "outputs/models/test_vault.rds",
    "outputs/pca/predictions.rds", "outputs/bayesian/fits/full_36_weak.rds",
    "outputs/bayesian/fits/full_36_tight.rds", "outputs/bayesian/fits/full_36_wide.rds",
    "outputs/bayesian/predictions.rds"
  ),
  made_by = c("data", "quality", rep("models", 4), "pca", rep("bayesian", 4)),
  used_by = c(
    paste(setdiff(ANALYSIS_STEPS$step, "weekly"), collapse = "|"),
    "exploration|inference|models|pca|bayesian|comparison|groups|review|dashboard",
    "pca|comparison", "pca|groups|review|dashboard", "pca|policy|review|dashboard", "pca",
    "comparison", "bayesian|dashboard", "bayesian", "bayesian",
    "policy|comparison|groups|trial|dashboard"
  ),
  stringsAsFactors = FALSE
)

# Say what is missing before a step starts, so that it cannot stop half-way.
check_step_inputs <- function(root, step, refit = FALSE) {
  used <- vapply(strsplit(STEP_INPUTS$used_by, "|", fixed = TRUE), function(x) step %in% x, NA)
  if (refit) used <- used & STEP_INPUTS$made_by != "bayesian"
  need <- STEP_INPUTS[used & !file.exists(file.path(root, STEP_INPUTS$path)), ]
  if (!nrow(need)) return(invisible(TRUE))
  how <- ifelse(
    need$made_by == "data",
    "see: Rscript --vanilla scripts/get_data.R",
    paste0(
      "run: Rscript --vanilla scripts/run_analysis.R --step=", need$made_by,
      ifelse(need$made_by == "bayesian", " --refit", "")
    )
  )
  stop(
    "The step '", step, "' cannot start. Missing:\n",
    paste0("- ", need$path, "\n  ", how, collapse = "\n"),
    call. = FALSE
  )
}

# Files that change with every run or computer are not part of the recorded results.
results_of <- function(root, folder, reports = "") {
  files <- list.files(file.path(root, "outputs", folder), recursive = TRUE)
  files <- files[!grepl("^(tests|logs)/|testthat_results|session_info|artifact_manifest|rebuilt_files", files)]
  reports <- strsplit(reports, "|", fixed = TRUE)[[1]]
  c(file.path("outputs", folder, files), if (length(reports)) file.path("reports", reports))
}

record_results <- function(root, step) {
  row <- ANALYSIS_STEPS[match(step, ANALYSIS_STEPS$step), ]
  stopifnot(!is.na(row$step))
  files <- results_of(root, row$folder, row$reports)
  paths <- file.path(root, files)
  missing <- files[!file.exists(paths)]
  if (length(missing)) {
    stop("Expected result files are missing: ", paste(missing, collapse = ", "), call. = FALSE)
  }
  record <- data.frame(path = files, bytes = file.size(paths), md5 = unname(tools::md5sum(paths)))
  write_table(record, file.path(root, "outputs", row$folder, "artifact_manifest.csv"))
  invisible(record)
}

run_quality <- function(root, data, undergraduate) {
  out <- file.path(root, "outputs/data_quality")
  dir.create(out, recursive = TRUE, showWarnings = FALSE)
  invisible(verify_preservation(root))
  print(write_quality_outputs(data, undergraduate, root, out), row.names = FALSE)
  source(file.path(root, "tests/cases/run_foundation_tests.R"), local = TRUE)
  results <- run_phase1_tests(root, data, undergraduate)
  count <- function(status) sum(results$status == status)
  write_table(
    data.frame(
      key = c("R_version", "input_md5", "records", "variables", "checks", "failures", "skips"),
      value = c(
        as.character(getRversion()), unname(tools::md5sum(data_file(root))), nrow(data),
        ncol(data), nrow(results), count("FAIL"), count("SKIP")
      )
    ),
    file.path(out, "run_manifest.csv")
  )
  if (count("FAIL")) stop("Data checks failed; see outputs/data_quality/tests.csv", call. = FALSE)
  invisible(results)
}

run_step <- function(root, step, refit = FALSE) {
  row <- ANALYSIS_STEPS[match(step, ANALYSIS_STEPS$step), ]
  if (is.na(row$step)) {
    stop(
      "There is no step '", step, "'. Steps: ", paste(ANALYSIS_STEPS$step, collapse = ", "),
      call. = FALSE
    )
  }
  check_step_inputs(root, step, refit)
  here <- environment()
  load_phase1_modules(root, envir = here)
  if (nzchar(row$pipeline)) source(file.path(root, "R", row$pipeline), local = here)
  if (step %in% c("quality", "exploration", "inference")) {
    data <- load_dataset(data_file(root), expected_rows = 100000L)
    undergraduate <- filter_undergraduates(data, expected_n = 40248L)
  }
  mode <- if (refit) "full" else "smoke"
  switch(
    step,
    quality = run_quality(root, data, undergraduate),
    exploration = run_phase2(root, data, undergraduate, mode),
    inference = run_phase3(root, data, undergraduate, mode),
    models = {
      load_predictive_modules(root, envir = here)
      rebuild_models(root)
      run_phase4(root, mode)
    },
    pca = run_phase7(root, mode),
    bayesian = run_phase8(root, mode),
    policy = run_phase9(root, mode),
    comparison = run_comparison(root),
    groups = run_groups(root),
    trial = run_phase10(root, mode),
    weekly = run_timeseries(root, mode),
    review = {
      source(file.path(root, "R/predictive_pipeline.R"), local = here)
      run_review(root)
    },
    dashboard = run_phase11(root, mode)
  )
  record_results(root, step)
}
