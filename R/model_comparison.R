# Compare all models on the same records and choose whole inputs instead of single categories.
# Rules are fixed in docs/MODEL_COMPARISON_PLAN.md. Everything learned from data is learned from
# training records only.

# Read the settings; stop if the plan or the settings have changed since they were locked.
compare_config <- function(root) {
  lock <- utils::read.csv(file.path(root, "outputs/comparison/plan_freeze.csv"))
  if (!identical(unname(tools::md5sum(file.path(root, lock$path))), lock$md5)) {
    stop("The plan or the settings of the model comparison changed after they were locked", call. = FALSE)
  }
  s <- utils::read.csv(
    file.path(root, "config/model_comparison_settings.csv"),
    colClasses = "character"
  )
  s <- s[s$key != "version", ]
  stats::setNames(as.list(as.numeric(s$value)), s$key)
}

# ---- Choosing whole inputs ----------------------------------------------------------------------

# Remove one whole input at a time while the criterion falls. `variable` names the input behind
# each column. The penalty is 2 for AIC and log(n) for BIC.
compare_backward <- function(X, y, variable, kind, penalty) {
  X <- cbind(1, as.matrix(X))
  variable <- c("", variable)
  n <- length(y)
  stopifnot(ncol(X) == length(variable), nrow(X) == n)
  cross <- crossprod(X)
  xy <- crossprod(X, y)
  yy <- sum(y^2)
  fit <- function(active, start = NULL) {
    if (kind == "regression") {
      inverse <- chol2inv(chol(cross[active, active, drop = FALSE]))
      b <- as.vector(inverse %*% xy[active, ])
      rss <- yy - sum(xy[active, ] * b)
      return(list(b = b, inverse = inverse, rss = rss, criterion = n * log(rss / n) + penalty * length(active)))
    }
    Z <- X[, active, drop = FALSE]
    z <- stats::glm.fit(Z, y, start = start, family = stats::binomial())
    if (!z$converged) stop("A failure model did not converge", call. = FALSE)
    list(
      b = unname(z$coefficients),
      inverse = chol2inv(chol(crossprod(Z * sqrt(z$weights)))),
      criterion = z$deviance + penalty * length(active)
    )
  }
  active <- seq_len(ncol(X))
  now <- fit(active)
  trace <- list(data.frame(removed = "", criterion = now$criterion))
  repeat {
    inputs <- setdiff(unique(variable[active]), "")
    if (!length(inputs)) break
    # Wald statistic of each whole input. For the linear model it gives the exact change.
    after <- vapply(inputs, function(v) {
      i <- which(variable[active] == v)
      wald <- sum(now$b[i] * solve(now$inverse[i, i, drop = FALSE], now$b[i]))
      if (kind == "regression") {
        n * log((now$rss + wald) / n) + penalty * (length(active) - length(i))
      } else {
        now$criterion + wald - penalty * length(i)
      }
    }, 0)
    worst <- inputs[which.min(after)]
    keep <- variable[active] != worst
    next_fit <- fit(active[keep], now$b[keep])
    if (next_fit$criterion >= now$criterion - 1e-7) break
    active <- active[keep]
    now <- next_fit
    trace[[length(trace) + 1L]] <- data.frame(removed = worst, criterion = now$criterion)
  }
  list(
    inputs = setdiff(unique(variable[active]), ""),
    columns = active[-1] - 1L,
    trace = do.call(rbind, trace)
  )
}

compare_choose <- function(training, predictors, kind, rule) {
  x <- training[, predictors, drop = FALSE]
  recipe <- p4_fit_recipe(x, predictors, training$student_id)
  X <- p4_bake(recipe, x)
  y <- if (kind == "regression") training$exam_score else p4_event(training$pass_status)
  variable <- recipe$column_map$variable[match(names(X), recipe$column_map$column)]
  compare_backward(X, y, variable, kind, if (rule == "aic") 2 else log(nrow(X)))$inputs
}

# How much AIC rises when one whole input is taken out of the model with all inputs. Exact for the
# marks model, a close approximation (Wald) for the failure model.
compare_input_loss <- function(object) {
  b <- stats::coef(object$fit)[-1]
  V <- stats::vcov(object$fit)[-1, -1]
  map <- object$recipe$column_map
  variable <- map$variable[match(names(b), map$column)]
  rows <- lapply(object$recipe$predictors, function(v) {
    i <- which(variable == v)
    wald <- sum(b[i] * solve(V[i, i, drop = FALSE], b[i]))
    n <- length(object$training_ids)
    rise <- if (object$kind == "regression") n * log1p(wald / object$fit$df.residual) else wald
    data.frame(input = v, columns = length(i), aic_rise = rise - 2 * length(i))
  })
  do.call(rbind, rows)
}

# ---- Curves ---------------------------------------------------------------------------------------
compare_square_rule <- function(x) {
  x <- x[vapply(x, function(v) is.numeric(v) && length(unique(stats::na.omit(v))) > 2L, NA)]
  lapply(x, function(v) {
    middle <- stats::median(v, na.rm = TRUE)
    v[is.na(v)] <- middle
    c(middle = middle, centre = mean(v))
  })
}

compare_squares <- function(rule, x) {
  z <- lapply(names(rule), function(n) {
    v <- x[[n]]
    v[is.na(v)] <- rule[[n]][["middle"]]
    (v - rule[[n]][["centre"]])^2
  })
  as.data.frame(stats::setNames(z, paste0(names(rule), "__square")))
}

compare_fit_curved <- function(training, predictors) {
  x <- training[, predictors, drop = FALSE]
  recipe <- p4_fit_recipe(x, predictors, training$student_id)
  rule <- compare_square_rule(x)
  d <- cbind(.outcome = training$exam_score, p4_bake(recipe, x), compare_squares(rule, x))
  fit <- stats::lm(.outcome ~ ., d)
  if (anyNA(stats::coef(fit))) stop("The curved model cannot be estimated", call. = FALSE)
  list(fit = fit, recipe = recipe, rule = rule)
}

compare_predict_curved <- function(object, new) {
  x <- new[, object$recipe$predictors, drop = FALSE]
  d <- cbind(p4_bake(object$recipe, x), compare_squares(object$rule, x))
  unname(stats::predict(object$fit, d))
}

# Size of each square in the curved model. This table was added after the first results: it only
# describes that model and chooses nothing. `turns_at` is the value where the effect changes direction.
compare_square_effects <- function(object) {
  fit <- object$fit
  b <- stats::coef(fit)
  i <- grep("__square$", names(b))
  error <- sqrt(diag(inf_hc3(fit, seq_along(b))$vcov))[i]
  wald <- (b[i] / sqrt(diag(stats::vcov(fit)))[i])^2
  z <- data.frame(
    input = sub("__square$", "", names(b)[i]),
    turns_at = vapply(sub("__square$", "", names(b)[i]), function(v) {
      object$rule[[v]][["centre"]] - b[[v]] / (2 * b[[paste0(v, "__square")]])
    }, 0),
    estimate = b[i],
    conf_low = b[i] - stats::qt(.975, fit$df.residual) * error,
    conf_high = b[i] + stats::qt(.975, fit$df.residual) * error,
    aic_rise = length(fit$fitted.values) * log1p(wald / fit$df.residual) - 2,
    synthetic = TRUE,
    row.names = NULL
  )
  z[order(-z$aic_rise), ]
}

# ---- A range that follows the spread ---------------------------------------------------------------
compare_range_rule <- function(actual, estimate, level) {
  size <- abs(actual - estimate)
  line <- stats::coef(stats::lm(size ~ estimate))
  rule <- list(line = unname(line), smallest = min(size[size > 0]), multiple = 1)
  rule$multiple <- unname(stats::quantile(size / compare_range_half(rule, estimate), level))
  rule
}

compare_range_half <- function(rule, estimate) {
  rule$multiple * pmax(rule$line[1] + rule$line[2] * estimate, rule$smallest)
}

# ---- Category effects ------------------------------------------------------------------------------

# `column` gives the coefficient number of each category; NA marks the one the model compares with.
compare_category_effects <- function(column, b, V, counts, critical) {
  common <- names(which.max(counts[names(counts) != "..MISSING.."]))
  weight <- function(category) {
    w <- numeric(length(b))
    if (!is.na(column[[category]])) w[column[[category]]] <- 1
    w
  }
  rows <- lapply(setdiff(names(column), common), function(category) {
    w <- weight(category) - weight(common)
    estimate <- sum(w * b)
    error <- sqrt(sum(w * (V %*% w)))
    data.frame(
      category = category,
      compared_with = common,
      estimate = estimate,
      conf_low = estimate - critical * error,
      conf_high = estimate + critical * error
    )
  })
  do.call(rbind, rows)
}

compare_all_categories <- function(object, training) {
  b <- stats::coef(object$fit)
  marks <- object$kind == "regression"
  V <- if (marks) inf_hc3(object$fit, seq_along(b))$vcov else stats::vcov(object$fit)
  critical <- if (marks) stats::qt(.975, object$fit$df.residual) else stats::qnorm(.975)
  rows <- lapply(names(object$recipe$categories), function(v) {
    levels <- object$recipe$categories[[v]]
    column <- stats::setNames(match(paste0(v, "__L", seq_along(levels)), names(b)), levels)
    text <- as.character(training[[v]])
    text[is.na(text)] <- "..MISSING.."
    z <- compare_category_effects(column, b, V, table(text), critical)
    data.frame(kind = object$kind, input = v, z)
  })
  z <- do.call(rbind, rows)
  z$category[z$category == "..MISSING.."] <- "Not recorded"
  z
}

# ---- Scores ------------------------------------------------------------------------------------------
compare_scores <- function(kind, y, p, s) {
  constant <- stats::sd(p) < 1e-12
  if (kind == "regression") {
    m <- p4_regression_metrics(y, p)
    return(data.frame(
      mae = m[["mae"]],
      r2 = m[["r2"]],
      within_10_marks = mean(abs(y - p) <= s$near_marks),
      slope = if (constant) NA else unname(stats::coef(stats::lm(y ~ p))[2])
    ))
  }
  m <- p4_classification_metrics(y, p)
  alert <- p >= s$cost_false_alert / (s$cost_false_alert + s$cost_missed_failure)
  d <- decision_summary(y, alert, s$cost_missed_failure, s$cost_false_alert)
  data.frame(
    brier = m[["brier"]],
    roc_auc = m[["roc_auc"]],
    average_precision = m[["pr_auc_average_precision"]],
    slope = if (constant) NA else p4_calibration(y, p)[["slope"]],
    recall = d$recall,
    alert_share = d$alert_share,
    cost_per_1000 = d$cost_per_1000
  )
}

compare_error <- function(kind, y, p) {
  if (kind == "regression") {
    p4_regression_metrics(y, p)[["rmse"]]
  } else {
    p4_classification_metrics(y, p)[["log_loss"]]
  }
}
