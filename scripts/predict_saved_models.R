# Sourcing this file defines a loader only. It never fits/trains a model.
load_saved_predictive_models <- function(root = getwd()) {
  root <- normalizePath(root, winslash = "/", mustWork = TRUE)
  source(file.path(root, "R/00_config.R"), local = TRUE)
  root <- find_project_root(root)
  use_project_library(root)
  load_phase1_modules(root, envir = environment())
  for (f in c(
      "predictive_contract.R", "predictive_preprocessing.R", "predictive_metrics.R",
      "predictive_models.R"
    )) {
    sys.source(file.path(root, "R", f), envir = .GlobalEnv)
  }
  # Model APIs use existing validation/preprocessor helpers, not source-cohort data.
  load_phase1_modules(root, envir = .GlobalEnv)
  list(
    regression = readRDS(file.path(root, "outputs/models/linear_model.rds")),
    classification = readRDS(file.path(root, "outputs/models/logistic_model.rds"))
  )
}
