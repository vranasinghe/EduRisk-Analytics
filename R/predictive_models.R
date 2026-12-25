# Backward AIC on a full-rank encoded design; selection is training-only.
p4_backward_aic <- function(X, y) {
  X <- cbind(`(Intercept)` = 1, as.matrix(X))
  cross <- crossprod(X)
  xy <- crossprod(X, y)
  yy <- sum(y * y)
  active <- seq_len(ncol(X))
  trace <- list()
  step <- 0L
  repeat {
    inv <- chol2inv(chol(cross[active, active, drop = FALSE]))
    b <- as.vector(inv %*% xy[active, , drop = FALSE])
    rss <- max(as.numeric(yy - crossprod(xy[active, , drop = FALSE], b)), .Machine$double.eps)
    aic <- length(y) * log(rss / length(y)) + 2 * length(active)
    trace[[length(trace) + 1L]] <- data.frame(
      step = step,
      terms = length(active) - 1L,
      aic_extract = aic,
      rss = rss
    )
    candidates <- which(active != 1L)
    if (!length(candidates)) break
    delta <- b[candidates]^2 / diag(inv)[candidates]
    scores <- length(y) * log((rss + delta) / length(y)) + 2 * (length(active) - 1L)
    best <- which.min(scores)
    if (scores[best] >= aic - 1e-7) break
    active <- active[-candidates[best]]
    step <- step + 1L
  }
  list(columns = colnames(X)[active[active != 1L]], trace = do.call(rbind, trace))
}

p4_fit_candidate <- function(training, predictors, kind, configuration, normalize = FALSE) {
  vars <- if (configuration == "previous") "previous_exam_score" else predictors
  if (configuration %in% c("mean", "majority")) vars <- "previous_exam_score"
  # schema validation; no covariate used by baseline
  x <- training[, vars, drop = FALSE]
  recipe <- p4_fit_recipe(x, vars, training$student_id, normalize)
  encoded <- p4_bake(recipe, x)
  selection <- NULL
  columns <- if (configuration %in% c("mean", "majority")) character() else names(encoded)
  y <- if (kind == "regression") training$exam_score else p4_event(training$pass_status)
  if (configuration == "step_aic") {
    selection <- p4_backward_aic(encoded, y)
    columns <- selection$columns
  }
  f <- if (length(columns)) {
    stats::reformulate(columns, response = ".outcome")
  } else {
    stats::as.formula(".outcome ~ 1")
  }
  environment(f) <- baseenv() # Saved formulas cannot consult a hidden analysis/global dataset.
  d <- data.frame(.outcome = y, encoded, check.names = FALSE)
  fit <- if (kind == "regression") {
    stats::lm(f, data = d)
  } else {
    stats::glm(f, data = d, family = stats::binomial(), control = stats::glm.control(maxit = 100))
  }
  if (fit$rank != length(stats::coef(fit)) || any(!is.finite(stats::coef(fit)))) {
    stop("Non-estimable model; freeze/evaluation prohibited")
  }
  if (kind == "classification" && !isTRUE(fit$converged)) {
    stop("GLM did not converge; freeze/evaluation prohibited")
  }
  structure(
    list(
      fit = fit,
      recipe = recipe,
      kind = kind,
      configuration = configuration,
      selection = selection,
      training_ids = training$student_id,
      scenario = predictive_settings()$scenario,
      target_units = if (kind == "regression") "marks" else "P(Fail)",
      event = "Fail",
      synthetic = TRUE
    ),
    class = "phase4_model"
  )
}

p4_predict <- function(object, x, interval = FALSE) {
  if (!inherits(object, "phase4_model")) stop("Saved Phase 4 model required")
  b <- p4_bake(object$recipe, x)
  if (object$kind == "regression") {
    if (interval) {
      z <- stats::predict(object$fit, newdata = b, interval = "prediction", level = .95)
      return(
        data.frame(
          estimate = as.numeric(z[, 1]),
          lower = as.numeric(z[, 2]),
          upper = as.numeric(z[, 3])
        )
      )
    }
    return(as.numeric(stats::predict(object$fit, newdata = b)))
  }
  as.numeric(stats::predict(object$fit, newdata = b, type = "response"))
}

predict_exam_score <- function(object, new_records, interval = TRUE) {
  if (object$kind != "regression") stop("Regression model required")
  p4_predict(object, new_records, interval)
}

predict_failure_probability <- function(object, new_records) {
  if (object$kind != "classification") stop("Failure classifier required")
  p <- p4_predict(object, new_records)
  if (!is.null(object$calibrator)) p <- p4_apply_calibrator(object$calibrator, p)
  stopifnot(all(is.finite(p) & p >= 0 & p <= 1))
  p
}

p4_apply_calibrator <- function(calibrator, p) {
  q <- stats::qlogis(pmin(pmax(p, 1e-15), 1 - 1e-15))
  stats::plogis(calibrator$intercept + calibrator$slope * q)
}

p4_cross_validate <- function(training, predictors, folds, settings) {
  stopifnot(identical(training$student_id, folds$student_id))
  metrics <- list()
  oof <- list()
  audit <- list()
  traces <- list()
  recipes <- list()
  for (f in seq_len(settings$folds)) {
    analysis <- training[folds$fold != f, , drop = FALSE]
    assessment <- training[folds$fold == f, , drop = FALSE]
    for (kind in c("regression", "classification")) {
      for (config in settings[[kind]]) {
        cat(sprintf("CV fold %d/%d: %s %s\n", f, settings$folds, kind, config))
        object <- p4_fit_candidate(analysis, predictors, kind, config, settings$normalize)
        recipes[[paste(kind, config, f, sep = "_")]] <- object$recipe
        p <- p4_predict(object, assessment[, object$recipe$predictors, drop = FALSE])
        m <- if (kind == "regression") {
          p4_regression_metrics(assessment$exam_score, p)
        } else {
          p4_classification_metrics(assessment$pass_status, p)
        }
        metrics[[length(metrics) + 1L]] <- data.frame(
          kind = kind,
          configuration = config,
          fold = f,
          as.list(m),
          synthetic = TRUE
        )
        oof[[length(oof) + 1L]] <- data.frame(
          kind = kind,
          configuration = config,
          student_id = assessment$student_id,
          fold = f,
          actual = if (kind == "regression") {
            assessment$exam_score
          } else {
            p4_event(assessment$pass_status)
          },
          prediction = p,
          synthetic = TRUE
        )
        audit[[length(audit) + 1L]] <- data.frame(
          kind = kind,
          configuration = config,
          fold = f,
          analysis_n = nrow(analysis),
          assessment_n = nrow(assessment),
          preprocessing_training_ids_match = identical(
            object$recipe$training_ids, analysis$student_id
          ),
          assessment_overlap = length(intersect(object$recipe$training_ids, assessment$student_id)),
          selected_terms = length(stats::coef(object$fit)) - 1,
          recipe_key = paste(kind, config, f, sep = "_"),
          synthetic = TRUE
        )
        if (!is.null(object$selection)) {
          traces[[length(traces) + 1L]] <- cbind(fold = f, object$selection$trace)
        }
      }
    }
  }
  # Metric columns differ by family, so keep family-specific tables.
  list(
    regression = do.call(
      rbind,
      metrics[vapply(metrics, function(z) z$kind == "regression", logical(1))]
    ),
    classification = do.call(
      rbind,
      metrics[vapply(metrics, function(z) z$kind == "classification", logical(1))]
    ),
    oof = do.call(rbind, oof),
    audit = do.call(rbind, audit),
    stepwise_trace = do.call(rbind, traces),
    recipes = recipes
  )
}

p4_develop <- function(training, validation, predictors, folds, settings) {
  cv <- p4_cross_validate(training, predictors, folds, settings)
  models <- list()
  performance <- list()
  selection <- list()
  for (kind in c("regression", "classification")) {
    family_models <- list()
    family_perf <- list()
    scores <- numeric()
    for (config in settings[[kind]]) {
      object <- p4_fit_candidate(training, predictors, kind, config, settings$normalize)
      family_models[[config]] <- object
      for (part in c("training", "validation")) {
        d <- if (part == "training") training else validation
        p <- p4_predict(object, d[, object$recipe$predictors, drop = FALSE])
        m <- if (kind == "regression") {
          p4_regression_metrics(d$exam_score, p)
        } else {
          p4_classification_metrics(d$pass_status, p)
        }
        family_perf[[length(family_perf) + 1L]] <- data.frame(
          configuration = config,
          partition = part,
          as.list(m),
          synthetic = TRUE
        )
        if (part == "validation") {
          metric <- if (kind == "regression") "rmse" else "log_loss"
          fold_metrics <- cv[[kind]][cv[[kind]]$configuration == config, metric]
          scores[config] <- (mean(fold_metrics) + m[metric]) / 2
          selection[[length(selection) + 1L]] <- data.frame(
            kind = kind,
            configuration = config,
            cv_mean = mean(fold_metrics),
            cv_sd = stats::sd(fold_metrics),
            validation = m[metric],
            criterion = scores[config],
            metric = metric,
            synthetic = TRUE,
            row.names = NULL
          )
        }
      }
    }
    chosen <- names(scores)[which.min(scores)]
    models[[kind]] <- family_models
    models[[paste0(kind, "_chosen")]] <- chosen
    performance[[kind]] <- do.call(rbind, family_perf)
  }
  chosen <- models$classification_chosen
  selected <- models$classification[[chosen]]
  oof <- cv$oof[cv$oof$kind == "classification" & cv$oof$configuration == chosen, ]
  q <- stats::qlogis(pmin(pmax(oof$prediction, 1e-15), 1 - 1e-15))
  fit <- if (stats::sd(q) > 1e-12) stats::glm(oof$actual ~ q, family = stats::binomial()) else NULL
  raw <- p4_predict(selected, validation[, selected$recipe$predictors, drop = FALSE])
  raw_m <- p4_classification_metrics(validation$pass_status, raw)
  calibrator <- if (!is.null(fit) && fit$converged) {
    list(
      intercept = unname(stats::coef(fit)[1]),
      slope = unname(stats::coef(fit)[2]),
      fit_source = "training out-of-fold predictions",
      training_ids = oof$student_id
    )
  } else {
    NULL
  }
  calibrated <- if (is.null(calibrator)) raw else p4_apply_calibrator(calibrator, raw)
  cal_m <- p4_classification_metrics(validation$pass_status, calibrated)
  choose <- !is.null(calibrator) && cal_m["log_loss"] < raw_m["log_loss"] &&
    cal_m["brier"] <= raw_m["brier"]
  selected$calibrator <- if (choose) calibrator else NULL
  list(
    cv = cv,
    models = models,
    performance = performance,
    selection = do.call(rbind, selection),
    final_regression = models$regression[[models$regression_chosen]],
    final_classification = selected,
    calibration_candidate = calibrator,
    calibration_comparison = data.frame(
      method = c("uncalibrated", "OOF Platt"),
      log_loss = c(raw_m["log_loss"], cal_m["log_loss"]),
      brier = c(raw_m["brier"], cal_m["brier"]),
      chosen = c(!choose, choose),
      synthetic = TRUE
    )
  )
}
