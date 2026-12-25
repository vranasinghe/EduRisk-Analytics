p4_coefficient_table <- function(object) {
  fit <- object$fit
  co <- summary(fit)$coefficients
  critical <- if (object$kind == "regression") {
    stats::qt(.975, fit$df.residual)
  } else {
    stats::qnorm(.975)
  }
  table <- data.frame(
    term = rownames(co),
    estimate = co[, 1],
    standard_error = co[, 2],
    conf_low = co[, 1] - critical * co[, 2],
    conf_high = co[, 1] + critical * co[, 2],
    p_value = co[, 4],
    coverage = "95% marginal nominal; exploratory; post-selection if stepwise",
    synthetic = TRUE,
    row.names = NULL
  )
  if (object$kind == "regression") {
    robust <- inf_hc3(fit, seq_along(stats::coef(fit)))
    se <- sqrt(diag(robust$vcov))
    table$hc3_standard_error <- se
    table$hc3_conf_low <- table$estimate - critical * se
    table$hc3_conf_high <- table$estimate + critical * se
  } else {
    table$odds_ratio <- exp(table$estimate)
    table$or_low <- exp(table$conf_low)
    table$or_high <- exp(table$conf_high)
  }
  table
}

p4_diagnostics <- function(object) {
  fit <- object$fit
  X <- stats::model.matrix(fit)
  p <- ncol(X)
  n <- nrow(X)
  h <- stats::hatvalues(fit)
  cook <- stats::cooks.distance(fit)
  e <- stats::residuals(fit, type = if (object$kind == "regression") "response" else "deviance")
  fitted <- stats::fitted(fit)
  obs <- data.frame(
    student_id = object$training_ids,
    fitted = fitted,
    residual = e,
    leverage = h,
    cooks_distance = cook,
    leverage_flag = h > 2 * p / n,
    cook_flag = cook > 4 / n,
    synthetic = TRUE
  )
  if (object$kind == "classification") {
    obs$pearson_residual <- stats::residuals(fit, type = "pearson")
  }
  # Individual encoded-column VIF, deliberately not a categorical GVIF.
  vif <- if (ncol(X) > 1) {
    Z <- scale(X[, -1, drop = FALSE])
    R <- crossprod(Z) / (n - 1)
    data.frame(
      column = colnames(Z),
      vif = diag(solve(R)),
      definition = "Individual encoded-column VIF; not factor GVIF",
      synthetic = TRUE
    )
  } else {
    data.frame(
      column = "(intercept only)",
      vif = NA,
      definition = "No predictor VIF",
      synthetic = TRUE
    )
  }
  summary <- c(
    n = n,
    parameters = p,
    max_leverage = max(h),
    max_cook = max(cook),
    cook_flags = sum(obs$cook_flag),
    leverage_flags = sum(obs$leverage_flag)
  )
  if (object$kind == "regression") {
    aux <- stats::lm(I(e^2) ~ X[, -1, drop = FALSE])
    lm_stat <- n * summary(aux)$r.squared
    # RESET-style auxiliary: test added squared/cubed fitted values, on training only.
    reset <- stats::lm.fit(cbind(X, fitted^2, fitted^3), fit$model$.outcome)
    df_extra <- reset$rank - fit$rank
    rss0 <- sum(e^2)
    rss1 <- sum(reset$residuals^2)
    F <- if (df_extra > 0) ((rss0 - rss1) / df_extra) / (rss1 / (n - reset$rank)) else NA_real_
    summary <- c(
      summary,
      heteroscedasticity_LM = lm_stat,
      heteroscedasticity_df = max(0, ncol(X) - 1),
      heteroscedasticity_p = stats::pchisq(lm_stat, max(1, ncol(X) - 1), lower.tail = FALSE),
      reset_F = F,
      reset_df1 = df_extra,
      reset_df2 = n - reset$rank,
      reset_p = if (is.finite(F)) stats::pf(F, df_extra, n - reset$rank, lower.tail = FALSE) else NA,
      residual_sd = stats::sigma(fit),
      train_adjusted_r2 = summary(fit)$adj.r.squared
    )
  } else {
    db <- stats::dfbetas(fit)
    summary <- c(
      summary,
      converged = as.integer(fit$converged),
      iterations = fit$iter,
      near_boundary_probabilities = sum(fitted < 1e-8 | fitted > 1 - 1e-8),
      max_abs_coefficient = max(abs(stats::coef(fit))),
      max_abs_dfbetas = max(abs(db), na.rm = TRUE),
      residual_deviance = fit$deviance,
      null_deviance = fit$null.deviance
    )
    obs$max_abs_dfbeta <- apply(abs(db), 1, max)
  }
  list(
    observations = obs,
    vif = vif,
    summary = data.frame(metric = names(summary), value = as.numeric(summary), synthetic = TRUE),
    coefficients = p4_coefficient_table(object)
  )
}

p4_export_plot <- function(plot, name, root, width = 8, height = 5) {
  dir <- file.path(root, "outputs/models/figures")
  dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  if (!is.null(plot$labels$caption)) {
    plot$labels$caption <- paste(strwrap(plot$labels$caption, width = 100), collapse = "\n")
  }
  ggplot2::ggsave(
    file.path(dir, paste0(name, ".png")),
    plot,
    width = width,
    height = height,
    dpi = 300,
    bg = "white"
  )
  ggplot2::ggsave(
    file.path(dir, paste0(name, ".pdf")),
    plot,
    width = width,
    height = height,
    bg = "white"
  )
}

p4_diagnostic_plots <- function(d, kind, root) {
  caption <- "Synthetic retrospective benchmark | training | seeded points <=4000 | all records retained"
  style <- ggplot2::theme_minimal(base_size = 11) +
    ggplot2::theme(plot.caption = ggplot2::element_text(hjust = 0, size = 8))
  sampled <- p4_seed(1204, function() {
    d$observations[sample.int(nrow(d$observations), min(4000, nrow(d$observations))), ]
  })
  a <- ggplot2::ggplot(sampled, ggplot2::aes(fitted, residual)) +
    ggplot2::geom_point(alpha = .2, size = .6, color = "#2166ac") +
    ggplot2::geom_hline(yintercept = 0, linetype = 2) +
    ggplot2::labs(
      title = paste(kind, "residuals versus fitted"),
      x = if (kind == "regression") "Fitted score (marks)" else "Fitted P(Fail)",
      y = if (kind == "regression") "Residual (marks)" else "Deviance residual",
      caption = caption
    ) + style
  p4_export_plot(a, paste0(kind, "_residuals"), root)
  a <- ggplot2::ggplot(sampled, ggplot2::aes(sample = residual)) +
    ggplot2::stat_qq(alpha = .3, size = .6) + ggplot2::stat_qq_line(color = "#2166ac") +
    ggplot2::labs(
      title = paste(kind, "residual Q-Q diagnostic"),
      x = "Theoretical normal quantile",
      y = "Residual quantile",
      caption = paste(caption, "| normal reference is an approximation")
    ) + style
  if (kind == "regression") p4_export_plot(a, "regression_qq", root)
  a <- ggplot2::ggplot(sampled, ggplot2::aes(fitted, sqrt(abs(residual)))) +
    ggplot2::geom_point(alpha = .25, size = .6, color = "#2166ac") +
    ggplot2::labs(
      title = paste(kind, "scale-location diagnostic"),
      x = if (kind == "regression") "Fitted score (marks)" else "Fitted P(Fail)",
      y = "Square root of absolute residual",
      caption = caption
    ) + style
  p4_export_plot(a, paste0(kind, "_scale_location"), root)
  a <- ggplot2::ggplot(sampled, ggplot2::aes(leverage, cooks_distance)) +
    ggplot2::geom_point(alpha = .25, size = .6, color = "#b35806") +
    ggplot2::labs(
      title = paste(kind, "influence diagnostic"),
      x = "Leverage",
      y = "Cook's distance",
      caption = caption
    ) + style
  p4_export_plot(a, paste0(kind, "_influence"), root)
}

p4_evaluation_plots <- function(predictions, root) {
  d <- predictions
  cap <- "Synthetic retrospective internal test | frozen models | decision metrics use threshold 0.50"
  style <- ggplot2::theme_minimal(base_size = 11) +
    ggplot2::theme(plot.caption = ggplot2::element_text(hjust = 0, size = 8))
  sample <- p4_seed(1204, function() d[sample.int(nrow(d), min(4000, nrow(d))), ])
  p <- ggplot2::ggplot(sample, ggplot2::aes(exam_score, predicted_score)) +
    ggplot2::geom_point(alpha = .25, size = .7, color = "#2166ac") +
    ggplot2::geom_abline(slope = 1, intercept = 0, linetype = 2) +
    ggplot2::labs(
      title = "Frozen MLR: observed and predicted marks",
      x = "Observed examination score (marks)",
      y = "Predicted examination score (marks)",
      caption = cap
    ) + style
  p4_export_plot(p, "test_score_predictions", root)
  curves <- p4_curves(d$pass_status, d$failure_probability)
  p <- ggplot2::ggplot(curves, ggplot2::aes(fpr, tpr)) +
    ggplot2::geom_line(color = "#2166ac", linewidth = .9) +
    ggplot2::geom_abline(slope = 1, intercept = 0, linetype = 2) +
    ggplot2::labs(
      title = "Frozen failure classifier: ROC",
      x = "False positive rate (actual Pass)",
      y = "True positive rate (actual Fail)",
      caption = paste(cap, "| curve spans thresholds; dashed=no discrimination")
    ) + style
  p4_export_plot(p, "test_roc", root)
  p <- ggplot2::ggplot(curves, ggplot2::aes(recall, precision)) +
    ggplot2::geom_step(direction = "vh", color = "#2166ac", linewidth = .9) +
    ggplot2::geom_hline(yintercept = mean(d$pass_status == "Fail"), linetype = 2) +
    ggplot2::labs(
      title = "Frozen failure classifier: precision-recall",
      x = "Fail recall",
      y = "Fail precision",
      caption = paste(cap, "| average-precision steps; ties grouped; dashed=Fail prevalence")
    ) + style
  p4_export_plot(p, "test_precision_recall", root)
  reliability <- p4_reliability(d$pass_status, d$failure_probability)
  reliability <- reliability[reliability$n > 0, ]
  p <- ggplot2::ggplot(reliability, ggplot2::aes(mean_failure_probability, observed_failure)) +
    ggplot2::geom_abline(slope = 1, intercept = 0, linetype = 2) +
    ggplot2::geom_errorbar(
      ggplot2::aes(ymin = conf_low, ymax = conf_high),
      width = .01,
      color = "#2166ac"
    ) + ggplot2::geom_point(ggplot2::aes(size = n), color = "#2166ac") +
    ggplot2::labs(
      title = "Frozen failure classifier: reliability",
      x = "Mean predicted P(Fail)",
      y = "Observed Fail proportion",
      size = "Records per bin",
      caption = paste(cap, "| fixed 0.1-wide bins; marginal Wilson 95% intervals")
    ) + style
  p4_export_plot(p, "test_calibration", root)
}
