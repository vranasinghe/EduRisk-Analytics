# Phase 8 figures and report. Every number is read from computed results.
BAYES_SET_NAMES <- c(core_4 = "4 original variables", full_36 = "All 36 variables")

BAYES_PRIOR_NAMES <- c(
  bayes_weak = "Weak prior (2.5)",
  bayes_tight = "Tight prior (0.5)",
  bayes_wide = "Wide prior (10)"
)

BAYES_MODEL_NAMES <- c(
  bayes_weak = "Bayesian, weak prior",
  bayes_tight = "Bayesian, tight prior",
  bayes_wide = "Bayesian, wide prior",
  glm_matched = "Classical, same 10,000 records",
  glm_full = "Classical, all 28,173 training records"
)

BAYES_CHAINS <- c("#257de0", "#f47230", "#00b894", "#f2a600")

bayes_change <- function(x, digits = 2) {
  z <- pca_number(100 * x, digits)
  paste0(ifelse(grepl("^-|^0[.]?0*$", z), "", "+"), z, "%")
}

bayes_words <- function(x) gsub("_", " ", sub("__missing$", " missing (yes/no)", x))

bayes_seconds <- function(x) {
  if (x < .1) "less than 0.1 seconds" else paste(pca_number(x, if (x < 10) 1 else 0), "seconds")
}

bayes_prior_sentence <- function(prior) {
  share <- sprintf("%.0f%%", 100 * range(prior$extreme_share))
  if (min(prior$extreme_share) <= .5) {
    return(
      sprintf(
        "Between %s and %s of students get a near-certain outcome before any data are seen, depending on the prior.",
        share[1],
        share[2]
      )
    )
  }
  paste(
    sprintf(
      "Most students (%s to %s) get a near-certain outcome under every prior, before any data are seen. That is unrealistic.",
      share[1],
      share[2]
    ),
    "Even the tight prior does this, because the original script's intercept prior (10) is very wide. \"Weak\" therefore means easily overruled by a large data set, not harmless. For a small study, choose a narrower intercept prior."
  )
}

# ---- Figures ----------------------------------------------------------------------------------
bayes_coefficient_figure <- function(coefficients, X) {
  z <- coefficients[
    !coefficients$term %in% "(Intercept)" & !grepl("__missing$", coefficients$term),
  ]
  spread <- apply(X, 2, stats::sd)[z$term]
  d <- rbind(
    data.frame(
      term = z$term,
      method = "Bayesian (95% credible interval)",
      x = z$bayes_mean * spread,
      low = z$bayes_low * spread,
      high = z$bayes_high * spread
    ),
    data.frame(
      term = z$term,
      method = "Classical (95% confidence interval)",
      x = z$glm_estimate * spread,
      low = z$glm_low * spread,
      high = z$glm_high * spread
    )
  )
  d$term <- factor(
    bayes_words(d$term),
    levels = bayes_words(z$term[order(-abs(z$bayes_mean * spread))])[nrow(z):1]
  )
  dodge <- ggplot2::position_dodge(width = .5)
  ggplot2::ggplot(d, ggplot2::aes(x, term, colour = method, shape = method)) +
    ggplot2::geom_vline(xintercept = 0, colour = PCA_MUTED, linewidth = .5) +
    ggplot2::geom_linerange(ggplot2::aes(xmin = low, xmax = high), position = dodge, linewidth = .8) +
    ggplot2::geom_point(position = dodge, size = 2.6) +
    ggplot2::scale_colour_manual(values = c(PCA_BLUE, PCA_ORANGE), name = NULL) +
    ggplot2::scale_shape_manual(values = c(16, 17), name = NULL) +
    ggplot2::labs(
      title = "Bayesian and classical estimates for the same 10,000 records",
      x = "Change in log-odds of failing per 1 SD increase",
      y = NULL,
      subtitle = "Left of zero = lower risk of failing.",
      caption = "Synthetic undergraduates, training sample. Associations only. The attendance-missing indicator is in both models but not drawn."
    ) + pca_theme() + ggplot2::theme(panel.grid.major.y = ggplot2::element_blank())
}

bayes_change_figure <- function(comparison, margin) {
  d <- rbind(
    data.frame(
      comparison[c("predictors", "model")],
      where = "Validation (6,036)",
      change = comparison$validation_change
    ),
    data.frame(
      comparison[c("predictors", "model")],
      where = "Unused training (18,173)",
      change = comparison$unused_training_change
    )
  )
  d$set <- factor(BAYES_SET_NAMES[d$predictors], levels = BAYES_SET_NAMES)
  d$prior <- factor(BAYES_PRIOR_NAMES[d$model], levels = rev(BAYES_PRIOR_NAMES))
  d$where <- factor(d$where, levels = unique(d$where))
  reach <- 1.35 * 100 * max(margin, abs(d$change))
  dodge <- ggplot2::position_dodge(width = .5)
  ggplot2::ggplot(d, ggplot2::aes(100 * change, prior, colour = where, shape = where)) +
    ggplot2::annotate(
      "rect",
      xmin = -100 * margin,
      xmax = 100 * margin,
      ymin = -Inf,
      ymax = Inf,
      fill = "#e6e6e6"
    ) + ggplot2::geom_vline(xintercept = 0, colour = PCA_MUTED, linewidth = .5) +
    ggplot2::geom_point(position = dodge, size = 2.8) + ggplot2::facet_wrap(~set) +
    ggplot2::geom_text(
      ggplot2::aes(x = 100 * pmax(change, 0), label = bayes_change(change), group = where),
      position = dodge,
      colour = PCA_INK,
      hjust = -.25,
      size = 2.9,
      show.legend = FALSE
    ) + ggplot2::scale_colour_manual(values = c(PCA_BLUE, PCA_ORANGE), name = NULL) +
    ggplot2::scale_shape_manual(values = c(16, 17), name = NULL) + ggplot2::scale_x_continuous(
    limits = c(-reach, reach),
    labels = function(v) paste0(v, "%")
  ) +
    ggplot2::labs(
      title = "Change in prediction error, Bayesian against classical",
      x = "Change in log-loss",
      y = NULL,
      subtitle = "Right of zero = Bayesian is worse. Grey band = 1% margin set in advance.",
      caption = "Synthetic undergraduates. Same 10,000 training records and variables for both methods. No test record was used."
    ) + pca_theme() + ggplot2::theme(panel.grid.major.y = ggplot2::element_blank())
}

bayes_trace_figure <- function(draws) {
  n <- dim(draws)[1]
  terms <- dimnames(draws)[[3]]
  keep <- seq(1, n, by = 2)
  d <- do.call(rbind, lapply(seq_along(terms), function(k) {
    data.frame(
      term = terms[k],
      iteration = rep(keep, dim(draws)[2]),
      chain = rep(seq_len(dim(draws)[2]), each = length(keep)),
      value = as.vector(draws[keep, , k])
    )
  }))
  d$term <- factor(bayes_words(d$term), levels = bayes_words(terms))
  d$chain <- factor(d$chain)
  ggplot2::ggplot(d, ggplot2::aes(iteration, value, colour = chain)) +
    ggplot2::geom_line(linewidth = .2, alpha = .7) +
    ggplot2::facet_wrap(~term, scales = "free_y", ncol = 2) +
    ggplot2::scale_colour_manual(values = BAYES_CHAINS, name = "Chain") +
    ggplot2::guides(colour = ggplot2::guide_legend(override.aes = list(linewidth = 1.2, alpha = 1))) +
    ggplot2::labs(
      title = "Trace plots: the four chains overlap and show no trend",
      x = "Iteration after warm-up (every second one drawn)",
      y = "Coefficient",
      caption = "4 original variables, weak prior. Synthetic undergraduates, training sample."
    ) + pca_theme()
}

bayes_ppc_figure <- function(ppc) {
  d <- ppc[ppc$variable != "overall", ]
  names_of <- c(
    previous_exam_score_tenth = "Previous exam score, tenths (1 = lowest)",
    exam_difficulty = "Exam difficulty"
  )
  d$set <- factor(BAYES_SET_NAMES[d$predictors], levels = BAYES_SET_NAMES)
  d$panel <- factor(names_of[d$variable], levels = names_of)
  d$level <- factor(
    d$level,
    levels = unique(c(as.character(1:10), "Easy", "Medium", "Hard", d$level))
  )
  ggplot2::ggplot(d, ggplot2::aes(level)) +
    ggplot2::geom_linerange(
      ggplot2::aes(
        ymin = 100 * low,
        ymax = 100 * high,
        colour = "Model, 95% of simulated data sets"
      ),
      linewidth = 3.2,
      alpha = .55
    ) +
    ggplot2::geom_point(
      ggplot2::aes(y = 100 * observed, colour = "Observed"),
      shape = 17,
      size = 2.2
    ) + ggplot2::facet_grid(set ~ panel, scales = "free_x", space = "free_x") +
    ggplot2::scale_colour_manual(
      values = c("Model, 95% of simulated data sets" = PCA_BLUE, Observed = PCA_ORANGE),
      name = NULL,
      guide = ggplot2::guide_legend(override.aes = list(shape = c(NA, 17), linewidth = c(3.2, 0)))
    ) +
    ggplot2::labs(
      title = "Can the model reproduce the observed failure rates?",
      x = NULL,
      y = "Failing (%)",
      subtitle = "An observed point outside its bar shows something the model misses.",
      caption = "Bayesian models with the weak prior; 1,000 simulated outcome sets. Synthetic undergraduates, training sample of 10,000."
    ) + pca_theme() + ggplot2::theme(panel.grid.major.x = ggplot2::element_blank())
}

bayes_small_figure <- function(small, again, margin) {
  label <- function(n) paste(format(n, big.mark = ",", trim = TRUE), "students")
  new <- sprintf("%s,\n%d new samples", label(again$n[1]), length(unique(again$replicate)))
  d <- rbind(data.frame(small, size = label(small$n)), data.frame(again, size = new))
  sizes <- label(sort(unique(small$n)))
  d <- d[d$model != "glm", ]
  d$size <- factor(d$size, levels = rev(append(sizes, new, match(label(again$n[1]), sizes))))
  d$change <- 100 * (d$log_loss / d$glm_log_loss - 1)
  d$prior <- factor(BAYES_PRIOR_NAMES[d$model], levels = BAYES_PRIOR_NAMES[1:2])
  middle <- stats::aggregate(change ~ prior + size, d, stats::median)
  lowest <- min(d$change)
  ggplot2::ggplot(d, ggplot2::aes(change, size)) +
    ggplot2::annotate(
      "rect",
      xmin = -100 * margin,
      xmax = 100 * margin,
      ymin = -Inf,
      ymax = Inf,
      fill = "#e6e6e6"
    ) + ggplot2::geom_vline(xintercept = 0, colour = PCA_MUTED, linewidth = .5) +
    ggplot2::geom_point(colour = PCA_BLUE, alpha = .4, size = 2) +
    ggplot2::geom_point(data = middle, shape = 124, size = 5, colour = PCA_INK) +
    ggplot2::geom_text(
      data = middle,
      ggplot2::aes(label = paste("median", bayes_change(change / 100, 1))),
      vjust = -2.3,
      size = 3,
      colour = PCA_INK
    ) + ggplot2::facet_wrap(~prior) +
    ggplot2::scale_x_continuous(
      labels = function(v) paste0(v, "%"),
      expand = ggplot2::expansion(mult = c(.05, .12))
    ) +
    ggplot2::labs(
      title = "Does a prior help when there are few students?",
      x = "Change in log-loss against classical logistic regression",
      y = NULL,
      subtitle = "Each dot is one random sample, 20 per row unless stated. Left of zero = Bayesian predicts better.",
      caption = "4 original variables, scored on 6,036 synthetic validation records. Grey band = 1% margin. New samples were added after seeing the first results."
    ) + pca_theme() + ggplot2::theme(panel.grid.major.y = ggplot2::element_blank())
}

bayes_write_figures <- function(result, s, out) {
  pca_save_figure(
    bayes_coefficient_figure(result$coefficients, result$X$core_4),
    "coefficients",
    out,
    8.5,
    3.8
  )
  pca_save_figure(
    bayes_posterior_figure(result$fits, result$coefficients, result$X$core_4), "posterior", out, 8.5, 6
  )
  pca_save_figure(
    bayes_risk_figure(result$extra$risks, result$extra$examples, result$extra$spread$limit),
    "student_risk", out, 8.5, 5
  )
  pca_save_figure(
    bayes_change_figure(result$comparison, s$practical_margin_relative),
    "prediction_change",
    out,
    9,
    3.8
  )
  pca_save_figure(bayes_trace_figure(result$fits[["core_4 weak"]]$draws), "trace", out, 8.5, 6.5)
  pca_save_figure(
    bayes_ppc_figure(result$posterior_predictive),
    "posterior_predictive",
    out,
    9,
    5.5
  )
  pca_save_figure(
    bayes_small_figure(result$small, result$small_repeat, s$practical_margin_relative),
    "small_samples",
    out,
    9,
    4.8
  )
}

# ---- Report -----------------------------------------------------------------------------------
bayes_model_table <- function(result, set) {
  m <- result$metrics[result$metrics$predictors == set, ]
  models <- names(BAYES_MODEL_NAMES)
  cell <- function(model, evaluation, column, digits) {
    v <- m[m$model == model & m$evaluation == evaluation, column]
    if (length(v)) pca_number(v, digits) else "-"
  }
  column <- function(evaluation, name, digits) {
    vapply(models, cell, "", evaluation = evaluation, column = name, digits = digits)
  }
  pca_markdown_table(
    data.frame(
      Model = unname(BAYES_MODEL_NAMES),
      `Log-loss, validation` = column("validation", "log_loss", 4),
      `Log-loss, unused training` = column("unused_training", "log_loss", 4),
      `Brier` = column("validation", "brier", 4),
      `ROC-AUC` = column("validation", "roc_auc", 4),
      `PR-AUC` = column("validation", "pr_auc_average_precision", 4),
      `Calibration intercept` = column("validation", "calibration_intercept", 3),
      `Calibration slope` = column("validation", "calibration_slope", 3),
      check.names = FALSE
    )
  )
}

bayes_time_sentence <- function(t) {
  each <- function(set, column) bayes_seconds(t[[column]][t$predictors == set])
  sprintf(
    "On 10,000 records with 4 variables, the Bayesian fit took %s and the classical fit %s. With 36 variables: %s against %s.",
    each("core_4", "bayes_seconds"),
    each("core_4", "glm_seconds"),
    each("full_36", "bayes_seconds"),
    each("full_36", "glm_seconds")
  )
}

bayes_small_sentence <- function(summary) {
  z <- summary[summary$helps, ]
  if (!nrow(z)) {
    return(
      "In the planned 20 samples per size, the prior did not meet the rule set in advance at any size."
    )
  }
  paste0(
    "In the planned 20 samples per size, the prior met the rule set in advance (at least 1% lower median error and 15 of 20 wins) here: ",
    paste(
      sprintf(
        "%s at %s students, median change %s", tolower(BAYES_PRIOR_NAMES[z$model]),
        format(z$n, big.mark = ",", trim = TRUE), bayes_change(z$median_change)
      ),
      collapse = "; "
    ),
    ". It did not in the other cases tested."
  )
}

bayes_repeat_sentence <- function(z) {
  name <- tolower(BAYES_PRIOR_NAMES[z$model])
  met <- z$helps
  verdict <- if (all(met)) {
    "Both priors meet the same rule again, so the benefit holds."
  } else if (!any(met)) {
    "Neither prior meets the same rule there, so a clear benefit in a typical small sample is not established."
  } else {
    sprintf(
      "There, only the %s meets the same rule, so the benefit in a typical small sample depends on the prior.",
      name[met]
    )
  }
  extreme <- if (z$near_zero_risk[1] > 0) {
    sprintf(
      " The prior matters most when the classical fit breaks down: %d of the %d samples gave near-zero classical risks, and in those the median change was %s.",
      z$near_zero_risk[1],
      z$samples[1],
      paste(sprintf("%s (%s)", bayes_change(z$near_zero_change, 1), name), collapse = " and ")
    )
  } else {
    ""
  }
  paste0(
    sprintf(
      "The %d-student case was then repeated with %d new samples, because an independent check gave a weaker gain. This was decided after seeing the results. Median change: %s. ",
      z$n[1],
      z$samples[1],
      paste(
        sprintf("%s %s, better in %d of %d", name, bayes_change(z$median_change), z$wins, z$samples),
        collapse = "; "
      )
    ),
    verdict,
    extreme
  )
}

bayes_ppc_sentence <- function(ppc, set) {
  z <- ppc[ppc$predictors == set, ]
  miss <- z[!z$inside, ]
  if (!nrow(miss)) {
    return(
      sprintf(
        "%s: all %d observed failure rates fall inside the range the model simulates.",
        BAYES_SET_NAMES[[set]],
        nrow(z)
      )
    )
  }
  sprintf(
    "%s: %d of %d observed failure rates fall outside the simulated range (%s).",
    BAYES_SET_NAMES[[set]],
    nrow(miss),
    nrow(z),
    paste(
      sprintf(
        "%s %s: observed %.1f%%, simulated %.1f%% to %.1f%%",
        bayes_words(miss$variable),
        miss$level,
        100 * miss$observed,
        100 * miss$low,
        100 * miss$high
      ),
      collapse = "; "
    )
  )
}

bayes_misses_difficulty <- function(ppc) {
  z <- ppc[ppc$variable == "exam_difficulty" & ppc$level %in% c("Easy", "Hard"), ]
  small <- z$predictors == "core_4"
  gap <- (z$observed - z$replicated_mean) * ifelse(z$level == "Hard", 1, -1)
  all(!z$inside[small] & gap[small] > 0) && all(z$inside[!small])
}

bayes_write_report <- function(result, config, root) {
  s <- config$settings
  v <- result$comparison
  main <- v[v$model == "bayes_weak", ]
  z <- result$convergence
  k <- result$coefficients
  k <- k[k$term != "(Intercept)", ]
  weak <- result$fits[["core_4 weak"]]
  t <- result$timing
  verdicts <- paste(
    sprintf("%s: %s", BAYES_SET_NAMES[main$predictors], main$verdict),
    collapse = "; "
  )
  same <- all(main$verdict == "practically similar")
  prior_rows <- result$prior_predictive
  lines <- c(
    "# Bayesian logistic regression report",
    "",
    "All records are synthetic. Results describe this generated dataset, not real students, and show association only. Generated by `R/bayesian_reporting.R` from the tables in `outputs/bayesian`.",
    "",
    "## Result",
    "",
    if (same) {
      "With the same students and variables, Bayesian and classical logistic regression predicted failure practically equally well."
    } else {
      sprintf(
        "With the same students and variables, the Bayesian model compared with the classical one as follows. %s.",
        verdicts
      )
    },
    "",
    sprintf(
      "The change in log-loss was %s on validation and %s on unused training records with the 4 original variables, and %s and %s with all 36. The rule set in advance needed at least 1%% on both.",
      bayes_change(main$validation_change[1]),
      bayes_change(main$unused_training_change[1]),
      bayes_change(main$validation_change[2]),
      bayes_change(main$unused_training_change[2])
    ),
    "",
    sprintf(
      "For a single student, the two methods' failure probabilities differed by %.2f percentage points on average with 4 variables (largest %.2f) and %.2f with 36 (largest %.2f).",
      100 * main$mean_probability_gap[1],
      100 * main$largest_probability_gap[1],
      100 * main$mean_probability_gap[2],
      100 * main$largest_probability_gap[2]
    ),
    "",
    "What the Bayesian model adds is a full distribution for each coefficient and each student's risk, not better predictions here.",
    "",
    "## How the comparison was made",
    "",
    sprintf(
      "- Sample: 10,000 of the 28,173 training records, drawn with the training share of failures (%s failing).",
      format(sum(result$sample_fail), big.mark = ",")
    ),
    "- Scored on 6,036 validation records and on the 18,173 training records that neither model saw. The Phase 4 test partition was already used, so its rows were removed first and no test result is reported here.",
    "- Both methods use the identical 10,000 records, variables and preprocessing. Medians and category levels come from those records only.",
    "- The outcome is failing, so a negative coefficient means lower risk. The original script modelled passing, so its signs are reversed.",
    "- Priors: normal, centred on zero, scaled to each variable's spread. The weak prior (2.5) is the one in the original script.",
    "- Protocol: `docs/PHASE8_ANALYSIS_PROTOCOL.md`, hashed before fitting. This is an exploratory study: earlier results were known, and validation had been used in Phases 4 and 7.",
    "",
    bayes_prior_section(s),
    "## Prediction: 4 original variables",
    "",
    bayes_model_table(result, "core_4"),
    "",
    "## Prediction: all 36 variables",
    "",
    bayes_model_table(result, "full_36"),
    "",
    "Lower log-loss and Brier are better. The classical model on all 28,173 records is context only: it saw more data, so it is not a fair comparison, and it is not scored on records it was trained on.",
    "",
    "![Change in log-loss for each prior](../outputs/bayesian/figures/prediction_change.png)",
    "",
    "## Does the prior matter?",
    "",
    pca_markdown_table(
      data.frame(
        Variables = BAYES_SET_NAMES[v$predictors],
        Prior = BAYES_PRIOR_NAMES[v$model],
        `Change, validation` = bayes_change(v$validation_change),
        `Change, unused training` = bayes_change(v$unused_training_change),
        `Validation difference (95% interval)` = sprintf(
          "%s [%s, %s]", pca_number(v$validation_difference, 5), pca_number(v$conf_low, 5),
          pca_number(v$conf_high, 5)
        ),
        Verdict = v$verdict,
        check.names = FALSE
      )
    ),
    "",
    if (all(v$verdict == "practically similar")) {
      "With 10,000 records the data outweigh all three priors: each gives practically the same predictions."
    } else {
      "The three priors do not all give the same verdict; see the table."
    },
    "",
    "Intervals are paired bootstrap intervals for fixed models. They leave out the choice of the 10,000 records and are not adjusted for multiple comparisons.",
    "",
    bayes_shift_section(result$extra$summary),
    "",
    "## Coefficients: 4 original variables, weak prior",
    "",
    pca_markdown_table(
      data.frame(
        Variable = bayes_words(k$term),
        `Bayesian mean` = pca_number(k$bayes_mean, 4),
        `95% credible interval` = sprintf(
          "[%s, %s]", pca_number(k$bayes_low, 4), pca_number(k$bayes_high, 4)
        ),
        `Classical estimate` = pca_number(k$glm_estimate, 4),
        `95% confidence interval` = sprintf(
          "[%s, %s]", pca_number(k$glm_low, 4), pca_number(k$glm_high, 4)
        ),
        check.names = FALSE
      )
    ),
    "",
    sprintf(
      "Units are log-odds of failing per unit of the variable. The largest difference between methods is %s classical standard errors.",
      pca_number(max(abs(result$coefficients$difference_in_se)), 2)
    ),
    "",
    sprintf(
      "Example: each extra study hour per day goes with %s times the odds of failing (95%% credible interval %s to %s), holding the other three variables fixed. This is an association, not an effect of studying more.",
      pca_number(exp(k$bayes_mean[k$term == "study_hours_per_day"]), 3),
      pca_number(exp(k$bayes_low[k$term == "study_hours_per_day"]), 3),
      pca_number(exp(k$bayes_high[k$term == "study_hours_per_day"]), 3)
    ),
    "",
    "![Bayesian and classical coefficients](../outputs/bayesian/figures/coefficients.png)",
    "",
    bayes_interval_section(k),
    bayes_risk_section(result$extra),
    "## Did the sampling work?",
    "",
    pca_markdown_table(
      data.frame(
        Variables = BAYES_SET_NAMES[z$predictors],
        Prior = BAYES_PRIOR_NAMES[paste0("bayes_", z$prior)],
        `Largest R-hat` = pca_number(z$max_rhat, 4),
        `Smallest bulk ESS` = round(z$min_ess_bulk),
        `Smallest tail ESS` = round(z$min_ess_tail),
        Divergences = z$divergent,
        `Lowest E-BFMI` = pca_number(z$min_ebfmi, 2),
        Attempts = z$attempts,
        Passed = ifelse(z$passed, "yes", "no"),
        check.names = FALSE
      )
    ),
    "",
    "The limits set in advance were R-hat at most 1.01, effective sample size (ESS) at least 400, no divergences and E-BFMI at least 0.3. Each fit uses 4 chains of 2,000 iterations, half of them warm-up.",
    "",
    "![Trace plots](../outputs/bayesian/figures/trace.png)",
    "",
    "## Is the model itself reasonable?",
    "",
    "Before seeing outcomes (prior predictive check):",
    "",
    pca_markdown_table(
      data.frame(
        Variables = BAYES_SET_NAMES[prior_rows$predictors],
        Prior = BAYES_PRIOR_NAMES[paste0("bayes_", prior_rows$prior)],
        `Implied failing share, 95% range` = sprintf(
          "%.0f%% to %.0f%%", 100 * prior_rows$fail_share_low, 100 * prior_rows$fail_share_high
        ),
        `Students given a risk below 1% or above 99%` = sprintf(
          "%.0f%%", 100 * prior_rows$extreme_share
        ),
        check.names = FALSE
      )
    ),
    "",
    bayes_prior_sentence(prior_rows),
    "",
    "After fitting (posterior predictive check on the 10,000 records):",
    "",
    paste(
      "-",
      vapply(
        names(config$predictors),
        function(set) bayes_ppc_sentence(result$posterior_predictive, set),
        ""
      )
    ),
    "",
    "About 1 in 20 rates can fall outside by chance alone.",
    if (bayes_misses_difficulty(result$posterior_predictive)) {
      "The 4-variable model leaves out exam difficulty, so it overstates risk for easy exams and understates it for hard ones. The 36-variable model does not have this problem. This is a limit of the chosen variables, not of the Bayesian method: the classical 4-variable model gives practically the same predictions."
    },
    "",
    "![Observed and simulated failure rates](../outputs/bayesian/figures/posterior_predictive.png)",
    "",
    "## Small samples",
    "",
    bayes_small_sentence(result$small_summary),
    "",
    bayes_repeat_sentence(result$repeat_summary),
    "",
    "Planned samples:",
    "",
    pca_markdown_table(
      with(
        result$small_summary,
        data.frame(
          Students = format(n, big.mark = ",", trim = TRUE),
          Prior = BAYES_PRIOR_NAMES[model],
          `Median change in log-loss` = bayes_change(median_change),
          Range = paste(bayes_change(smallest_change), "to", bayes_change(largest_change)),
          `Samples where Bayesian was better` = paste(wins, "of", samples),
          `Separation, frozen limit` = separated,
          `Samples with near-zero classical risks` = near_zero_risk,
          `Sampler warnings` = sampler_warnings,
          `Helps by the rule` = ifelse(helps, "yes", "no"),
          check.names = FALSE
        )
      )
    ),
    "",
    "Separation means a variable predicts the outcome perfectly in that small sample, so the classical estimate runs off towards infinity.",
    if (any(result$small_summary$near_zero_risk > result$small_summary$separated)) {
      "The frozen limit for it was too loose and missed real cases. The near-zero column was added after seeing the results: it counts samples where the classical model gave some validation students a failing risk below one in a million, because no student with missing attendance had failed in that sample. Those samples produce the largest gains for the Bayesian model. No verdict uses this column."
    },
    "",
    "![Small-sample results](../outputs/bayesian/figures/small_samples.png)",
    "",
    "## Computing time",
    "",
    paste0(
      bayes_time_sentence(t),
      " The Bayesian times include starting four R processes. Two Bayesian fits ran side by side, so a single fit alone may be somewhat faster."
    ),
    "",
    "## Limits",
    "",
    "- Naive Bayes was not fitted.",
    "- No alert cut-off or cost result is produced here. That is the next phase, which can now use these posterior probabilities.",
    "- When each variable was measured is unknown, so no early-warning claim follows.",
    "- The credible interval for a student's risk covers uncertainty in the coefficients only. It is not a range for the actual outcome.",
    "- The frozen Phase 4 models are unchanged."
  )
  writeLines(enc2utf8(lines), file.path(root, "reports/bayesian_report.md"), useBytes = TRUE)
}
