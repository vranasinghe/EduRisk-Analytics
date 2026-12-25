# Make the private model files again in a new copy of the project. The fits use training and
# validation records only, with the frozen settings, and must give the published coefficients.
# The test records are put back in their file, but they are not scored here.
REBUILT_LIST <- "outputs/models/rebuilt_files.csv"
REBUILT_FILES <- file.path(
  "outputs/models", c("development.rds", "linear_model.rds", "logistic_model.rds", "test_vault.rds")
)

# TRUE if each frozen file is the original one, or a rebuilt one that passed the checks below. The
# same model saved again has other bytes, so its first hash cannot be used.
matches_freeze <- function(root, freeze) {
  now <- unname(tools::md5sum(file.path(root, freeze$path)))
  same <- !is.na(now) & now == freeze$md5
  list <- file.path(root, REBUILT_LIST)
  if (file.exists(list)) {
    rebuilt <- utils::read.csv(list, stringsAsFactors = FALSE)
    rebuilt <- rebuilt[rebuilt$path %in% REBUILT_FILES, ]
    checked <- rebuilt$md5[match(freeze$path, rebuilt$path)]
    same <- same | (!is.na(now) & !is.na(checked) & now == checked)
  }
  all(same)
}

same_numbers <- function(now, published, what, tolerance = 1e-6) {
  if (length(now) != length(published) || anyNA(now) ||
      any(abs(now - published) > tolerance * pmax(1, abs(published)))) {
    stop("The rebuilt ", what, " differs from the published results; nothing was saved.",
      call. = FALSE)
  }
  invisible(TRUE)
}

same_coefficients <- function(fit, published, what) {
  if (!setequal(names(fit), published$term)) {
    stop("The rebuilt ", what, " has other terms than the published one; nothing was saved.",
      call. = FALSE)
  }
  same_numbers(unname(fit[published$term]), published$estimate, what)
}

rebuild_models <- function(root) {
  missing <- REBUILT_FILES[!file.exists(file.path(root, REBUILT_FILES))]
  if (!length(missing)) return(invisible(character()))
  cat("Making the private model files again; this takes about a minute\n")
  read <- function(name) {
    utils::read.csv(file.path(root, "outputs/models", name), stringsAsFactors = FALSE)
  }
  invisible(verify_preservation(root))
  settings <- predictive_settings()
  cohort <- filter_undergraduates(
    load_dataset(data_file(root), expected_rows = 100000L),
    expected_n = 40248L
  )
  split <- p4_split(cohort, settings$split_seed)
  training <- cohort[split$partition == "train", ]
  folds <- p4_folds(training, settings$folds, settings$fold_seed)
  if (!identical(split, read("split_manifest.csv")) || !identical(folds, read("fold_manifest.csv"))) {
    stop("The records are not divided as published. Use R 4.5.1.", call. = FALSE)
  }
  contract <- predictive_contract()
  utils::capture.output(
    made <- p4_develop(
      training, cohort[split$partition == "validation", ],
      contract$variable[contract$retrospective_eligible], folds, settings
    )
  )
  published <- read("selection.csv")
  if (!identical(made$selection$configuration, published$configuration)) {
    stop("The rebuilt models are not the published candidates; nothing was saved.", call. = FALSE)
  }
  same_numbers(made$selection$criterion, published$criterion, "model choice")
  same_coefficients(
    stats::coef(made$final_regression$fit), read("regression_coefficients.csv"), "mark model"
  )
  same_coefficients(
    stats::coef(made$final_classification$fit), read("classification_coefficients.csv"),
    "failure model"
  )
  objects <- list(
    development.rds = made, linear_model.rds = made$final_regression,
    logistic_model.rds = made$final_classification,
    test_vault.rds = cohort[split$partition == "test", ]
  )
  for (path in missing) saveRDS(objects[[basename(path)]], file.path(root, path))
  list <- file.path(root, REBUILT_LIST)
  earlier <- if (file.exists(list)) utils::read.csv(list, stringsAsFactors = FALSE)
  record <- data.frame(path = missing, md5 = unname(tools::md5sum(file.path(root, missing))))
  write_table(rbind(earlier[!earlier$path %in% missing, ], record), list)
  cat("Rebuilt and equal to the published models:", paste(basename(missing), collapse = ", "), "\n")
  invisible(missing)
}
