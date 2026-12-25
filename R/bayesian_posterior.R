# Posterior distributions, prior sensitivity of the coefficients and risk ranges of single students.
# Added in portfolio Phase 06. Everything is read from the saved draws; no model is fitted here.

# A normal prior with this scale (per standard deviation of an input) puts 95% of its odds ratios
# between 1 / reach and reach.
bayes_prior_reach <- function(scale) exp(stats::qnorm(.975) * scale)

# Mean, spread and interval of every coefficient in every fit, and how far the mean moves away from
# the weak prior, counted in posterior standard deviations of the weak fit.
bayes_posterior_summary <- function(fits, level) {
  tail <- (1 - level) / 2
  one <- function(label) {
    b <- bayes_flatten(fits[[label]]$draws)
    q <- apply(b, 2, stats::quantile, probs = c(tail, 1 - tail), names = FALSE)
    key <- strsplit(label, " ", fixed = TRUE)[[1]]
    data.frame(
      predictors = key[1],
      prior = key[2],
      term = colnames(b),
      mean = colMeans(b),
      sd = apply(b, 2, stats::sd),
      low = q[1, ],
      high = q[2, ],
      row.names = NULL
    )
  }
  z <- do.call(rbind, lapply(names(fits), one))
  weak <- z[z$prior == "weak", ]
  i <- match(paste(z$predictors, z$term), paste(weak$predictors, weak$term))
  z$shift_from_weak <- (z$mean - weak$mean[i]) / weak$sd[i]
  z
}

# Draws of the risk of the students whose average risk is nearest to the wanted values.
bayes_example_risks <- function(draws, X, wanted) {
  bayes_match_columns(X, dimnames(draws)[[3]])
  average <- bayes_predict(draws, X, .95)$mean
  rows <- vapply(wanted, function(w) which.min(abs(average - w)), 1L)
  b <- bayes_flatten(draws)
  p <- stats::plogis(tcrossprod(b, cbind(1, X[rows, , drop = FALSE])))
  name <- paste("Student", LETTERS[seq_along(rows)])
  data.frame(student = factor(rep(name, each = nrow(b)), levels = name), risk = as.vector(p))
}

bayes_undecided_share <- function(p, limit) mean(p$low < limit & p$high >= limit)

bayes_alert_limit <- function(root) {
  s <- utils::read.csv(file.path(root, "config/phase9_decision_settings.csv"), colClasses = "character")
  cost <- function(key) as.numeric(s$value[s$key == key])
  cost("cost_false_alert") / (cost("cost_false_alert") + cost("cost_missed_failure"))
}

# Everything this file adds to the results of the Bayesian step.
bayes_posterior_results <- function(result, validation, level, limit) {
  recipe <- result$recipes$full_36
  risks <- bayes_example_risks(
    result$fits[["full_36 weak"]]$draws, bayes_matrix(recipe, validation), c(.05, limit, .5)
  )
  tail <- (1 - level) / 2
  each <- split(risks$risk, risks$student)
  p <- bayes_pick(result$predictions, "full_36", "bayes_weak", "validation")
  list(
    summary = bayes_posterior_summary(result$fits, level),
    risks = risks,
    examples = data.frame(
      student = names(each),
      mean = vapply(each, mean, 0),
      low = vapply(each, stats::quantile, 0, probs = tail),
      high = vapply(each, stats::quantile, 0, probs = 1 - tail),
      share_above_limit = vapply(each, function(r) mean(r >= limit), 0),
      row.names = NULL
    ),
    spread = data.frame(
      records = nrow(p),
      limit = limit,
      median_width = stats::median(p$high - p$low),
      largest_width = max(p$high - p$low),
      undecided_share = bayes_undecided_share(p, limit)
    )
  )
}

# ---- Figures ----------------------------------------------------------------------------------
bayes_posterior_figure <- function(fits, coefficients, X) {
  terms <- setdiff(coefficients$term, c("(Intercept)", grep("__missing$", coefficients$term, value = TRUE)))
  terms <- terms[order(coefficients$bayes_mean[match(terms, coefficients$term)] * apply(X, 2, stats::sd)[terms])]
  spread <- apply(X, 2, stats::sd)[terms]
  b <- bayes_flatten(fits[["core_4 weak"]]$draws)
  curve <- do.call(rbind, lapply(terms, function(v) {
    d <- stats::density(b[, v] * spread[[v]], n = 400)
    q <- stats::quantile(b[, v] * spread[[v]], c(.025, .975))
    data.frame(term = v, x = d$x, y = d$y / max(d$y), inside = d$x >= q[1] & d$x <= q[2])
  }))
  k <- coefficients[match(terms, coefficients$term), ]
  classical <- data.frame(
    term = terms,
    x = k$glm_estimate * spread,
    low = k$glm_low * spread,
    high = k$glm_high * spread
  )
  name <- function(v) factor(bayes_words(v), levels = bayes_words(terms))
  curve$term <- name(curve$term)
  classical$term <- name(classical$term)
  shade <- "Bayesian: posterior distribution, 95% credible interval filled"
  line <- "Classical: estimate and 95% confidence interval"
  ggplot2::ggplot(curve, ggplot2::aes(x, y)) +
    ggplot2::geom_vline(xintercept = 0, colour = PCA_MUTED, linewidth = .5) +
    ggplot2::geom_area(
      data = curve[curve$inside, ], ggplot2::aes(fill = shade), alpha = .35, position = "identity"
    ) +
    ggplot2::geom_line(colour = PCA_BLUE, linewidth = .6) +
    ggplot2::geom_linerange(
      data = classical, ggplot2::aes(y = -.14, xmin = low, xmax = high, colour = line), linewidth = .8
    ) +
    ggplot2::geom_point(data = classical, ggplot2::aes(x, -.14, colour = line), size = 2) +
    ggplot2::facet_wrap(~term, ncol = 1) +
    ggplot2::scale_fill_manual(values = PCA_BLUE, name = NULL) +
    ggplot2::scale_colour_manual(values = PCA_ORANGE, name = NULL) +
    ggplot2::scale_y_continuous(breaks = NULL, limits = c(-.25, 1.05)) +
    # Without a fixed order the two legends can change places from run to run.
    ggplot2::guides(
      fill = ggplot2::guide_legend(order = 1), colour = ggplot2::guide_legend(order = 2)
    ) +
    ggplot2::labs(
      title = "Higher values of all four inputs go with a lower risk of failing",
      subtitle = "Further left = stronger link. The two methods give nearly the same intervals.",
      x = "Change in log-odds of failing per 1 SD more of the input",
      y = NULL,
      caption = paste(
        "Synthetic undergraduates, 10,000 training records, weak prior. Links, not effects.",
        "\nThe attendance-missing indicator is in the model but not drawn. Curves are scaled to the same height."
      )
    ) + pca_theme() + ggplot2::theme(legend.direction = "vertical")
}

bayes_risk_figure <- function(risks, examples, limit) {
  label <- sprintf(
    "%s: %s%% (95%% credible interval %s%% to %s%%)", examples$student, pca_number(100 * examples$mean, 1),
    pca_number(100 * examples$low, 1), pca_number(100 * examples$high, 1)
  )
  curve <- do.call(rbind, lapply(seq_len(nrow(examples)), function(i) {
    d <- stats::density(risks$risk[risks$student == examples$student[i]], n = 400, from = 0)
    data.frame(
      student = label[i], x = 100 * d$x, y = d$y / max(d$y),
      inside = d$x >= examples$low[i] & d$x <= examples$high[i]
    )
  }))
  curve$student <- factor(curve$student, levels = label)
  ggplot2::ggplot(curve, ggplot2::aes(x, y)) +
    ggplot2::geom_area(data = curve[curve$inside, ], fill = PCA_BLUE, alpha = .35) +
    ggplot2::geom_line(colour = PCA_BLUE, linewidth = .6) +
    ggplot2::geom_vline(xintercept = 100 * limit, colour = PCA_ORANGE, linetype = 2, linewidth = .7) +
    ggplot2::facet_wrap(~student, ncol = 1) +
    ggplot2::scale_y_continuous(breaks = NULL) +
    ggplot2::scale_x_continuous(labels = function(v) paste0(v, "%"), limits = c(0, NA)) +
    ggplot2::labs(
      title = "How sure is the model about one student's risk?",
      subtitle = sprintf(
        "Filled: 95%% credible interval. Dashed: alert limit of %s%%, based on assumed costs.",
        pca_number(100 * limit, 1)
      ),
      x = "Estimated risk of failing",
      y = NULL,
      caption = paste(
        "Three synthetic validation records with an estimated risk near 5%, 13% and 50%. Model with 36 inputs, weak prior.",
        "\nThe curves show doubt about the risk itself. They do not show whether the student will pass."
      )
    ) + pca_theme()
}

# ---- Report sections --------------------------------------------------------------------------
bayes_prior_section <- function(s) {
  scale <- c(s$prior_scale_weak, s$prior_scale_tight, s$prior_scale_wide)
  reach <- bayes_prior_reach(scale)
  allowed <- ifelse(
    reach > 1e6, "practically anything", sprintf("divided or multiplied by up to %s", pca_number(reach, ifelse(reach < 10, 1, 0)))
  )
  c(
    "## Why these priors",
    "",
    "A prior says which values are plausible before the data are seen.",
    "",
    "- **Centred on zero:** no input is assumed to raise or lower the risk.",
    "- **Scaled to the spread of each input:** hours and percentages are treated alike.",
    "- **Weak prior (2.5):** taken from the original script, which gives no reason for it. It allows very large differences, so the data decide.",
    "- **Tight and wide priors:** added to see whether the choice matters.",
    "",
    "What each prior allows for a difference of one standard deviation in an input, with 95% probability:",
    "",
    pca_markdown_table(data.frame(
      Prior = unname(BAYES_PRIOR_NAMES[c("bayes_weak", "bayes_tight", "bayes_wide")]),
      "Odds of failing" = allowed,
      check.names = FALSE
    )),
    ""
  )
}

bayes_shift_section <- function(z) {
  z <- z[z$prior != "weak" & z$term != "(Intercept)", ]
  key <- unique(z[c("predictors", "prior")])
  rows <- lapply(seq_len(nrow(key)), function(i) {
    d <- z[z$predictors == key$predictors[i] & z$prior == key$prior[i], ]
    k <- which.max(abs(d$shift_from_weak))
    data.frame(
      Variables = unname(BAYES_SET_NAMES[key$predictors[i]]),
      Prior = unname(BAYES_PRIOR_NAMES[paste0("bayes_", key$prior[i])]),
      "Typical shift (median)" = pca_number(stats::median(abs(d$shift_from_weak)), 2),
      "Largest shift" = pca_number(abs(d$shift_from_weak[k]), 2),
      check.names = FALSE
    )
  })
  c(
    "The coefficients were compared as well. The table shows how far they move away from the weak prior, counted in posterior standard deviations. A shift of 1 is as large as the usual doubt about a coefficient.",
    "",
    pca_markdown_table(do.call(rbind, rows)),
    "",
    bayes_shift_sentence(z)
  )
}

bayes_shift_sentence <- function(z) {
  k <- which.max(abs(z$shift_from_weak))
  largest <- pca_number(abs(z$shift_from_weak[k]), 2)
  where <- sprintf(
    "%s, %s, %s", bayes_words(z$term[k]), sub("^All", "all", BAYES_SET_NAMES[z$predictors[k]]),
    tolower(BAYES_PRIOR_NAMES[paste0("bayes_", z$prior[k])])
  )
  if (abs(z$shift_from_weak[k]) < 1) {
    sprintf("No coefficient moves by a full posterior standard deviation. The largest shift is %s (%s).", largest, where)
  } else {
    sprintf(
      "At least one coefficient moves by more than one posterior standard deviation: %s (%s). Predictions stay the same, but single coefficients depend on the prior.",
      largest, where
    )
  }
}

bayes_interval_section <- function(k) {
  one <- k[k$term == "study_hours_per_day", ]
  odds <- function(x) pca_number(exp(x), 3)
  c(
    "## Credible and confidence intervals",
    "",
    "The two intervals look alike here, but they answer different questions. Example: the odds ratio for one more study hour per day.",
    "",
    pca_markdown_table(data.frame(
      Interval = c("95% credible interval (Bayesian)", "95% confidence interval (classical)"),
      Value = c(
        paste(odds(one$bayes_low), "to", odds(one$bayes_high)), paste(odds(one$glm_low), "to", odds(one$glm_high))
      ),
      Meaning = c(
        "Given the model, the prior and these records, the value lies in this range with a probability of 95%",
        "If the study were repeated many times, about 95% of such intervals would contain the true value"
      ),
      check.names = FALSE
    )),
    "",
    "- A confidence interval does **not** give the probability that the true value lies inside this one interval.",
    "- A credible interval is only as good as its model and prior.",
    "- The numbers agree because there are many records and the prior is weak. With few records they can differ.",
    "- Neither interval says how one student will do.",
    "",
    "![Posterior distributions of four coefficients](../outputs/bayesian/figures/posterior.png)",
    ""
  )
}

bayes_risk_section <- function(extra) {
  e <- extra$examples
  w <- extra$spread
  percent <- function(x) paste0(pca_number(100 * x, 1), "%")
  c(
    "## How sure is the model about one student?",
    "",
    pca_markdown_table(data.frame(
      Example = e$student,
      "Estimated risk" = percent(e$mean),
      "95% credible interval" = paste(percent(e$low), "to", percent(e$high)),
      "Probability that the risk is above the alert limit" = ifelse(
        e$share_above_limit < .001, "below 0.1%",
        ifelse(e$share_above_limit > .999, "above 99.9%", percent(e$share_above_limit))
      ),
      check.names = FALSE
    )),
    "",
    sprintf(
      "Over all %s validation records, the middle width of the interval is %s percentage points and the largest is %s. For %s of the students the alert limit of %s lies inside the interval, so the model alone cannot settle on which side they belong. The limit rests on assumed costs; see the [cost policy report](cost_policy_report.md).",
      format(w$records, big.mark = ","), pca_number(100 * w$median_width, 1), pca_number(100 * w$largest_width, 1),
      percent(w$undecided_share), percent(w$limit)
    ),
    "",
    "The interval covers only the doubt about the coefficients. It assumes that the form of the model is right. A student with a risk of 50% can still pass or fail.",
    "",
    "![Risk distributions of three synthetic students](../outputs/bayesian/figures/student_risk.png)",
    ""
  )
}
