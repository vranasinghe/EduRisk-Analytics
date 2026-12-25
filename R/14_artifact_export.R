# Dashboard export: copy closed results of earlier phases into one small file for the app. Nothing
# is fitted here. Every source file must still have the hash recorded when its phase was closed.
EXPORT_TABLES <- c(
  regression = "outputs/models/test_regression.csv",
  classification = "outputs/models/test_classification.csv",
  uncertainty = "outputs/models/test_uncertainty.csv",
  reliability = "outputs/models/test_reliability.csv",
  curves = "outputs/models/test_curves.csv",
  regression_summary = "outputs/models/regression_summary.csv",
  selection = "outputs/models/selection.csv",
  inference = "outputs/inference/statistical_inference_results.csv",
  hypotheses = "outputs/inference/hypothesis_registry.csv",
  missingness = "outputs/eda/tables/missingness.csv",
  group_rates = "outputs/groups/group_rates.csv",
  correlations = "outputs/eda/tables/correlation_predictor_pairs.csv",
  model_comparison = "outputs/comparison/model_comparison.csv",
  test_policies = "outputs/decision/reused_test_policies.csv",
  primary_policies = "outputs/decision/primary_policies.csv",
  policy_comparisons = "outputs/decision/comparisons.csv",
  sample_sizes = "outputs/experiment/sample_sizes.csv",
  trial = "outputs/experiment/recommended_design.csv",
  gain_needed = "outputs/experiment/gain_needed.csv",
  weekly_warning = "outputs/timeseries/early_warning_repeats.csv",
  trend_flags = "outputs/timeseries/trend_flags.csv"
)

EXPORT_PCA <- c(
  pca_comparison = "outputs/pca/comparison_summary.csv",
  pca_variance = "outputs/pca/variance_explained.csv"
)

EXPORT_BAYES <- c(
  bayes_status = "outputs/bayesian/status.csv",
  bayes_convergence = "outputs/bayesian/convergence.csv",
  bayes_comparison = "outputs/bayesian/comparison.csv",
  bayes_metrics = "outputs/bayesian/metrics.csv"
)

# A model without its training rows: coefficients, recipe and, for the score model, what the
# prediction interval needs.
export_recipe <- function(recipe) {
  recipe$training_ids <- NULL
  recipe
}

export_score_model <- function(object, max_leverage) {
  fit <- object$fit
  stopifnot(fit$rank == length(fit$coefficients), !anyNA(fit$coefficients))
  inverse <- chol2inv(qr.R(fit$qr))
  names <- names(fit$coefficients)[fit$qr$pivot]
  dimnames(inverse) <- list(names, names)
  list(
    recipe = export_recipe(object$recipe),
    coefficients = fit$coefficients,
    inverse = inverse[names(fit$coefficients), names(fit$coefficients)],
    variance = sum(fit$residuals^2) / fit$df.residual,
    df = fit$df.residual,
    level = .95,
    max_leverage = max_leverage
  )
}

export_risk_classical <- function(object) {
  list(
    recipe = export_recipe(object$recipe),
    coefficients = object$fit$coefficients,
    calibrator = object$calibrator[c("intercept", "slope")]
  )
}

# Posterior draws, plus the average of each model column in the records the Bayesian model was
# fitted on.
export_risk_bayes <- function(recipe, fit, records) {
  if (!isTRUE(fit$gate$passed)) {
    stop("The Bayesian fit did not pass its convergence gate", call. = FALSE)
  }
  sample <- records[match(recipe$training_ids, records$student_id), ]
  stopifnot(!anyNA(sample$student_id))
  list(
    recipe = export_recipe(recipe),
    draws = bayes_flatten(fit$draws),
    average = colMeans(bayes_matrix(recipe, sample)),
    level = .95
  )
}

# The 36 inputs: label and section from config, limits from the data contract, starting values from
# the training part.
export_fields <- function(root, training, all) {
  f <- utils::read.csv(file.path(root, "config/dashboard_fields.csv"), stringsAsFactors = FALSE)
  contract <- data_contract()
  k <- contract[match(f$name, contract$variable), ]
  if (anyNA(k$variable)) stop("A dashboard field is not in the data contract", call. = FALSE)
  assert_predictor_policy(f$name, TRUE)
  f$kind <- ifelse(
    f$name %in% c("private_tuition", "internet_access"),
    "yes_no",
    ifelse(k$expected_type == "character", "choice", k$expected_type)
  )
  f$minimum <- k$minimum
  f$maximum <- k$maximum
  f$optional <- k$missing_allowed
  choices <- strsplit(f$choices, "|", fixed = TRUE)
  known <- strsplit(k$categories, "|", fixed = TRUE)
  for (i in which(f$kind == "choice")) {
    if (!setequal(choices[[i]], known[[i]])) {
      stop("Choices do not match the data contract: ", f$name[i], call. = FALSE)
    }
  }
  f$typical <- vapply(
    seq_len(nrow(f)),
    function(i) {
      x <- training[[f$name[i]]]
      if (f$kind[i] == "choice") {
        names(which.max(table(x)))
      } else {
        as.character(
          if (f$kind[i] == "yes_no") {
            as.integer(names(which.max(table(x))))
          } else if (f$kind[i] == "integer") {
            floor(stats::median(x, na.rm = TRUE))
          } else {
            round(stats::median(x, na.rm = TRUE), if (f$step[i] < .1) 2 else 1)
          }
        )
      }
    },
    ""
  )
  f$breaks <- vapply(
    seq_len(nrow(f)),
    function(i) {
      if (f$kind[i] %in% c("choice", "yes_no")) {
        ""
      } else {
        paste(
          unique(stats::quantile(all[[f$name[i]]], 0:5 / 5, na.rm = TRUE, names = FALSE, type = 1)),
          collapse = "|"
        )
      }
    },
    ""
  )
  f
}

# Two made-up students that show a high and a low estimate. They are not records from the data.
export_examples <- function(fields) {
  base <- stats::setNames(
    lapply(seq_len(nrow(fields)), function(i) {
      if (fields$kind[i] == "choice") fields$typical[i] else as.numeric(fields$typical[i])
    }),
    fields$name
  )
  list(
    "Higher-risk example" = utils::modifyList(
      base,
      list(
        previous_exam_score = 62,
        study_hours_per_day = 2,
        exam_difficulty = "Hard",
        exam_preparation_days = 10,
        practice_tests_completed = 4,
        attendance_percentage = 80
      )
    ),
    "Lower-risk example" = utils::modifyList(
      base,
      list(
        previous_exam_score = 78,
        study_hours_per_day = 4,
        exam_difficulty = "Medium",
        exam_preparation_days = 20,
        practice_tests_completed = 7,
        attendance_percentage = 90
      )
    )
  )
}

EXPORT_FIGURES <- c(
  "outputs/models/figures/regression_residuals.png" = "Residuals of the exam mark model against fitted marks, training records. The spread is not equal everywhere.",
  "outputs/pca/figures/comparison.png" = "Change in prediction error when principal components replace the original inputs. Models with few components are worse.",
  "outputs/pca/figures/scree.png" = "Share of variance explained by each principal component for both input sets.",
  "outputs/pca/figures/loadings.png" = "Loadings of the first five principal components.",
  "outputs/pca/figures/biplot.png" = "Students and inputs on the first two principal components.",
  "outputs/comparison/figures/models.png" = "Error of every model on the same validation records. Ten whole inputs predict as well as all 36.",
  "outputs/groups/figures/income.png" = "False alerts and missed failures by family income, with 95% intervals. Low-income students get more false alerts.",
  "outputs/groups/figures/gaps.png" = "Difference in mistakes between each group and all other students. Only family income shows confirmed gaps.",
  "outputs/bayesian/figures/posterior.png" = "Posterior distributions of four coefficients with 95% credible intervals, beside the classical estimates.",
  "outputs/bayesian/figures/student_risk.png" = "Range of plausible risks for three synthetic students. The limit of 13% lies inside one of the ranges.",
  "outputs/bayesian/figures/posterior_predictive.png" = "Observed failure rates against rates simulated from the Bayesian model.",
  "outputs/bayesian/figures/small_samples.png" = "Bayesian and classical results when only a few records are available.",
  "outputs/experiment/figures/trial_plan.png" = "Planned trial: students are randomised within blocks and compared at the week 8 exam. No trial has been run.",
  "outputs/experiment/figures/gain_needed.png" = "Average gain in marks that support must give before the alert rule costs less than the alternatives.",
  "outputs/experiment/figures/power_by_design.png" = "Chance of finding a true effect by sample size for three trial designs.",
  "outputs/timeseries/figures/early_warning_by_week.png" = "SIMULATED weekly records: how well failing students are ranked, by week of prediction.",
  "outputs/timeseries/figures/trend_flags.png" = "SIMULATED weekly records: share of students flagged for falling study time, by week.",
  "outputs/timeseries/figures/demand_forecast.png" = "SIMULATED weekly records: forecast and simulated study hours in the last semester."
)

EXPORT_REPORTS <- c(
  "reports/eda_report.md" = "Data exploration",
  "reports/predictive_modelling_report.md" = "Prediction models",
  "reports/model_comparison.md" = "All models compared",
  "reports/pca_report.md" = "Principal components",
  "reports/bayesian_report.md" = "Bayesian analysis",
  "reports/cost_policy_report.md" = "Cost policy",
  "reports/responsible_use.md" = "Responsible use and limits",
  "reports/experiment_design_report.md" = "Trial proposal",
  "reports/trial_protocol.md" = "Trial protocol",
  "reports/timeseries_proposal.md" = "Weekly data proposal"
)

# One plain question per primary test, its interval and whether all four data treatments agree.
export_inference <- function(results, hypotheses, fields) {
  label <- function(x) {
    known <- c(
      exam_score = "Exam mark",
      pass_status = "Pass or fail",
      performance_level = "Performance level",
      education_level = "Education level",
      stats::setNames(fields$label, fields$name)
    )
    ifelse(x %in% names(known), known[x], x)
  }
  key <- paste(results$id, results$term, results$method)
  clear <- results$p_holm_family < .05
  a <- results[results$scenario == "available_case" & results$scope == "primary", ]
  h <- hypotheses[match(a$id, hypotheses$id), ]
  part <- a$term %in% c("a", "b", "a:b") & nzchar(h$group_b)
  yes_no <- function(x) ifelse(x == "1|0", "Yes and No", sub("|", " and ", x, fixed = TRUE))
  factor_a <- label(h$group_a)
  factor_b <- label(h$group_b)
  topic <- ifelse(
    part & a$term == "a:b",
    paste0(factor_a, " combined with ", tolower(factor_b)),
    ifelse(
      part & a$term == "b",
      paste0(factor_b, ", with ", tolower(factor_a), " in the model"),
      ifelse(
        part,
        paste0(factor_a, ", with ", tolower(factor_b), " in the model"),
        ifelse(nzchar(h$levels), paste0(factor_a, ": ", yes_no(h$levels)), factor_a)
      )
    )
  )
  agree <- vapply(
    paste(a$id, a$term, a$method),
    function(k) {
      z <- clear[key == k]
      length(z) == 4L && length(unique(z)) == 1L
    },
    logical(1)
  )
  data.frame(
    id = a$id,
    family = a$family,
    outcome = unname(label(h$outcome)),
    topic = unname(topic),
    method = a$method,
    effect = a$effect,
    low = a$conf_low,
    high = a$conf_high,
    effect_label = a$effect_label,
    p_adjusted = a$p_holm_family,
    clear = a$p_holm_family < .05,
    agree = unname(agree),
    stringsAsFactors = FALSE
  )
}

# Which phases left results behind; a missing one is reported in the app instead of being replaced.
export_status <- function(root) {
  c(
    pca = if (all(file.exists(file.path(root, EXPORT_PCA)))) "available" else "not run",
    bayesian = if (all(file.exists(file.path(root, EXPORT_BAYES))) &&
        identical(
          utils::read.csv(file.path(root, EXPORT_BAYES[["bayes_status"]]))$state,
          "computed"
        )) {
      "available"
    } else {
      "not run"
    }
  )
}

# How often records in each narrow band of estimated risk failed. Only counts leave this function.
export_nearby <- function(risk, failed) {
  edge <- c(0, .02, .05, seq(.1, 1, by = .1))
  band <- factor(findInterval(risk, edge, rightmost.closed = TRUE), seq_len(length(edge) - 1L))
  data.frame(
    from = edge[-length(edge)],
    to = edge[-1],
    students = as.integer(table(band)),
    failed = as.integer(tapply(failed, band, sum, default = 0))
  )
}

export_bundle <- function(root) {
  used <- character()
  phase_of <- function(path) sub("^outputs/([^/]+)/.*$", "\\1", path)
  check <- function(path) {
    used <<- c(used, path)
    if (grepl("^outputs/data_quality/", path)) {
      file.path(root, path)
    } else {
      decision_verified(root, path, sprintf("outputs/%s/artifact_manifest.csv", phase_of(path)))
    }
  }
  table <- function(path) utils::read.csv(check(path), stringsAsFactors = FALSE)
  status <- as.list(export_status(root))
  tables <- lapply(
    c(
      EXPORT_TABLES,
      if (status$pca == "available") EXPORT_PCA,
      if (status$bayesian == "available") EXPORT_BAYES
    ),
    table
  )

  records <- readRDS(check("outputs/data_quality/undergraduate_non_imputed.rds"))
  split <- table("outputs/models/split_manifest.csv")
  stopifnot(identical(as.character(split$student_id), as.character(records$student_id)))
  fields <- export_fields(root, records[split$partition == "train", ], records)
  students <- records[c(fields$name, "exam_score", "pass_status")]
  rownames(students) <- NULL
  for (n in names(students)) {
    if (is.character(students[[n]])) {
      students[[n]] <- factor(
        students[[n]],
        levels = if (n == "pass_status") {
          c("Fail", "Pass")
        } else {
          strsplit(fields$choices[fields$name == n], "|", fixed = TRUE)[[1]]
        }
      )
    }
  }

  leverage <- tables$regression_summary$value[tables$regression_summary$metric == "max_leverage"]
  bundle <- list(
    version = "phase11-v1",
    synthetic = TRUE,
    status = status,
    fields = fields,
    examples = export_examples(fields),
    students = students,
    score = export_score_model(readRDS(check("outputs/models/linear_model.rds")), leverage),
    classical = export_risk_classical(readRDS(check("outputs/models/logistic_model.rds")))
  )
  if (status$bayesian == "available") {
    bundle$risk <- export_risk_bayes(
      readRDS(check("outputs/bayesian/models.rds"))$recipes$full_36,
      readRDS(check("outputs/bayesian/fits/full_36_weak.rds")),
      records
    )
    p <- readRDS(check("outputs/bayesian/predictions.rds"))
    p <- p[p$predictors == "full_36" & p$model == "bayes_weak", ]
    p <- p[order(p$student_id), ] # Ordered by record number, so ties are treated as in Phase 9.
    v <- p[p$evaluation == "validation", ]
    bundle$scenario <- list(risk = v$probability, failed = v$actual)
    u <- p[p$evaluation == "unused_training", ]
    bundle$nearby <- export_nearby(u$probability, u$actual)
  }
  policy <- table("outputs/decision/policies.csv")
  analytic <- policy[policy$source == "bayes" & policy$policy == "analytic", ]
  settings <- decision_config(root)$settings
  bundle$policy <- list(
    cutoff = analytic$cutoff,
    missed = settings$cost_missed_failure,
    false = settings$cost_false_alert
  )
  used <- c(used, "config/phase9_decision_settings.csv", "config/dashboard_fields.csv")
  bundle$tests <- export_inference(tables$inference, tables$hypotheses, fields)
  tables$inference <- NULL
  tables$hypotheses <- NULL
  names_of <- new.env()
  sys.source(file.path(root, "R/comparison_reporting.R"), envir = names_of)
  tables$model_comparison$name <- unname(
    names_of$compare_name(tables$model_comparison$model, tables$model_comparison$kind)
  )
  bundle$tables <- tables
  figures <- EXPORT_FIGURES[
    if (status$pca == "available") TRUE else !grepl("/pca/", names(EXPORT_FIGURES))
  ]
  if (status$bayesian != "available") figures <- figures[!grepl("/bayesian/", names(figures))]
  for (f in names(figures)) check(f)
  bundle$figures <- data.frame(
    path = names(figures),
    alt = unname(figures),
    stringsAsFactors = FALSE
  )
  bundle$reports <- data.frame(
    path = names(EXPORT_REPORTS),
    title = unname(EXPORT_REPORTS),
    stringsAsFactors = FALSE
  )
  used <- unique(used)
  bundle$sources <- data.frame(
    path = used,
    md5 = unname(tools::md5sum(file.path(root, used))),
    stringsAsFactors = FALSE
  )
  stopifnot(!anyNA(bundle$sources$md5))
  bundle
}

# Save the bundle and its hash. The app refuses a file whose hash differs.
export_save <- function(root, bundle) {
  file <- file.path(root, "dashboard/data/app_bundle.rds")
  dir.create(dirname(file), recursive = TRUE, showWarnings = FALSE)
  saveRDS(bundle, file, compress = "xz")
  out <- file.path(root, "outputs/dashboard")
  dir.create(out, recursive = TRUE, showWarnings = FALSE)
  write_table(
    data.frame(
      path = "dashboard/data/app_bundle.rds",
      bytes = file.size(file),
      md5 = unname(tools::md5sum(file)),
      synthetic = TRUE
    ),
    file.path(out, "bundle_manifest.csv")
  )
  write_table(bundle$sources, file.path(out, "bundle_sources.csv"))
  invisible(file)
}
