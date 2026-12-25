# Figures and report for Phase 9. All numbers come from the computed tables.
DECISION_NAMES <- c(
  default_050 = "Usual cut-off (0.50)",
  youden = "Youden",
  min_cost = "Lowest cost on validation",
  analytic = "Cost formula",
  alert_all = "Alert everyone",
  alert_none = "Alert no one"
)

DECISION_CAPTION <- "SIMULATED ASSUMPTIONS: a missed failure costs 100 units, an unnecessary alert 15. Synthetic undergraduates."

decision_name <- function(policy) {
  ifelse(
    grepl("^capacity_", policy),
    sprintf("At most %d%% of students", as.integer(sub("capacity_", "", policy))),
    DECISION_NAMES[policy]
  )
}

decision_count <- function(x) format(round(x), big.mark = ",", trim = TRUE, scientific = FALSE)
decision_percent <- function(x, digits = 1) paste0(pca_number(100 * x, digits), "%")

decision_signed <- function(x, digits = 1) {
  z <- pca_number(100 * x, digits)
  paste0(ifelse(grepl("^-|^0[.]?0*$", z), "", "+"), z, "%")
}

decision_units <- function(x) format(round(x) + 0, big.mark = ",", trim = TRUE, scientific = FALSE)

decision_pick <- function(table, source, policy) {
  table[table$source == source & table$policy == policy, ]
}

# ---- Figures ----------------------------------------------------------------------------------
decision_curve_figure <- function(result, s) {
  z <- result$primary$policies
  z <- z[z$source == "bayes" & z$policy %in% c("default_050", "youden", "min_cost", "analytic"), ]
  z <- z[order(z$cutoff), ]
  shown <- stats::aggregate(policy ~ cutoff + cost_per_1000, z, function(x) {
    paste(DECISION_NAMES[x], collapse = " and ")
  })
  shown <- shown[order(shown$cutoff), ]
  shown$text <- sprintf(
    "%s: %s",
    ifelse(
      grepl("(0.50)", shown$policy, fixed = TRUE),
      shown$policy,
      sprintf("%s (%.3f)", shown$policy, shown$cutoff)
    ),
    decision_count(shown$cost_per_1000)
  )
  top <- max(result$curve$cost_per_1000)
  step <- top * .065
  shown$at <- if (nrow(shown) > 1) {
    c(
      top * .05 + step * (seq_len(nrow(shown) - 1L) - 1L),
      shown$cost_per_1000[nrow(shown)] - top * .06
    )
  } else {
    top * .2
  }
  shown$x <- c(rep(.26, nrow(shown) - 1L), .52)
  # Labels sit below the curve, rightmost point on top, so the lines do not cross.
  ggplot2::ggplot(result$curve, ggplot2::aes(cutoff, cost_per_1000)) +
    ggplot2::geom_line(colour = PCA_BLUE, linewidth = .9) +
    ggplot2::geom_segment(
      data = shown[-nrow(shown), ],
      ggplot2::aes(xend = x - .008, yend = at),
      colour = PCA_MUTED,
      linewidth = .3
    ) + ggplot2::geom_point(data = shown, size = 2.8, colour = PCA_INK) +
    ggplot2::geom_text(
      data = shown,
      ggplot2::aes(x = x, y = at, label = text),
      hjust = 0,
      size = 3.2,
      colour = PCA_INK
    ) + ggplot2::scale_x_continuous(breaks = seq(0, 1, .2), limits = c(0, 1)) +
    ggplot2::scale_y_continuous(
      labels = decision_count,
      limits = c(0, NA),
      expand = ggplot2::expansion(mult = c(0, .05))
    ) +
    ggplot2::labs(
      title = "Cost of each alert cut-off",
      subtitle = sprintf(
        "Bayesian model, %s students not used for fitting or choosing the cut-off.",
        decision_count(z$students[1])
      ),
      x = "Alert when the risk of failing is at least",
      y = "Cost units per 1,000 students",
      caption = DECISION_CAPTION
    ) + pca_theme()
}

decision_policy_figure <- function(result, s) {
  z <- result$primary$policies
  z <- z[z$source == "bayes" & z$policy %in% names(DECISION_NAMES), ]
  z <- z[order(z$cost_per_1000), ]
  labels <- decision_name(z$policy)
  d <- rbind(
    data.frame(
      name = labels,
      part = "Missed failures",
      cost = 1000 * s$cost_missed_failure * z$missed_failures / z$students
    ),
    data.frame(
      name = labels,
      part = "Unnecessary alerts",
      cost = 1000 * s$cost_false_alert * z$false_alerts / z$students
    )
  )
  d$name <- factor(d$name, levels = rev(labels))
  d$part <- factor(d$part, levels = c("Unnecessary alerts", "Missed failures"))
  total <- data.frame(name = factor(labels, levels = rev(labels)), cost = z$cost_per_1000)
  ggplot2::ggplot(d, ggplot2::aes(cost, name)) +
    ggplot2::geom_col(ggplot2::aes(fill = part), width = .6, colour = "white", linewidth = .5) +
    ggplot2::geom_text(
      data = total,
      ggplot2::aes(label = decision_count(cost)),
      hjust = -.2,
      size = 3.2,
      colour = PCA_INK
    ) +
    ggplot2::scale_fill_manual(
      values = c("Missed failures" = PCA_BLUE, "Unnecessary alerts" = PCA_ORANGE),
      breaks = c("Missed failures", "Unnecessary alerts"),
      name = NULL
    ) +
    ggplot2::scale_x_continuous(
      labels = decision_count,
      expand = ggplot2::expansion(mult = c(0, .1))
    ) +
    ggplot2::labs(
      title = "What each policy costs, and why",
      x = "Cost units per 1,000 students",
      y = NULL,
      caption = DECISION_CAPTION
    ) + pca_theme() + ggplot2::theme(panel.grid.major.y = ggplot2::element_blank())
}

decision_capacity_figure <- function(result, s) {
  p <- result$scores$probability
  y <- result$scores$actual
  o <- order(-p)
  d <- data.frame(alerted = seq_along(o) / length(o), caught = cumsum(y[o]) / sum(y))
  d <- d[unique(round(seq(1, nrow(d), length.out = 400))), ]
  z <- result$primary$policies
  z <- z[z$source == "bayes" & (z$capacity < 1 | z$policy %in% c("default_050", "analytic")), ]
  limited <- z$capacity < 1 & z$alerts >= floor(z$capacity * z$students)
  z <- z[limited | z$capacity == 1, ]
  z$label <- ifelse(
    z$capacity < 1,
    decision_percent(z$recall, 0),
    sprintf(
      "%s: %s",
      ifelse(z$policy == "analytic", "Cost formula", "0.50 cut-off"),
      decision_percent(z$recall, 0)
    )
  )
  z$side <- ifelse(z$capacity < 1, -.3, 1.08)
  z$drop <- ifelse(z$capacity < 1, 1.4, -.5)
  z$kind <- ifelse(z$capacity < 1, "Limited number of alerts", "Cut-off, no limit")
  ggplot2::ggplot(d, ggplot2::aes(100 * alerted, 100 * caught)) +
    ggplot2::annotate(
      "segment",
      x = 0,
      y = 0,
      xend = 100,
      yend = 100,
      linetype = 2,
      colour = PCA_MUTED,
      linewidth = .4
    ) + ggplot2::geom_line(colour = PCA_BLUE, linewidth = .9) +
    ggplot2::geom_point(
      data = z,
      ggplot2::aes(100 * alert_share, 100 * recall, shape = kind),
      size = 2.8,
      colour = PCA_INK
    ) +
    ggplot2::geom_text(
      data = z,
      ggplot2::aes(100 * alert_share, 100 * recall, label = label, hjust = side, vjust = drop),
      size = 3.1,
      colour = PCA_INK
    ) +
    ggplot2::scale_shape_manual(
      values = c("Limited number of alerts" = 16, "Cut-off, no limit" = 17),
      name = NULL
    ) + ggplot2::scale_x_continuous(labels = function(v) paste0(v, "%")) + ggplot2::scale_y_continuous(
    labels = function(v) paste0(v, "%")
  ) +
    ggplot2::labs(
      title = "How many failing students a limited service can reach",
      subtitle = "Students are alerted from highest to lowest risk. Dashed line = choosing at random.",
      x = "Students alerted",
      y = "Failing students caught",
      caption = "Bayesian model, unused training records. Synthetic undergraduates."
    ) + pca_theme()
}

decision_band_figure <- function(bands, s) {
  bands <- bands[bands$students > 0, ]
  bands$label <- factor(
    sprintf("%.2f to %.2f", bands$from, bands$to),
    levels = sprintf("%.2f to %.2f", bands$from, bands$to)
  )
  ggplot2::ggplot(bands, ggplot2::aes(label, 100 * observed)) +
    ggplot2::geom_hline(yintercept = 100 * s$cutoff, linetype = 2, colour = PCA_MUTED) +
    ggplot2::geom_linerange(
      ggplot2::aes(ymin = 100 * low, ymax = 100 * high),
      colour = PCA_BLUE,
      linewidth = 1
    ) +
    ggplot2::geom_point(
      ggplot2::aes(colour = "Observed, with 95% interval", shape = "Observed, with 95% interval"),
      size = 2.8
    ) +
    ggplot2::geom_point(
      ggplot2::aes(y = 100 * mean_risk, colour = "Predicted", shape = "Predicted"),
      size = 2.8,
      position = ggplot2::position_nudge(x = .18)
    ) +
    ggplot2::scale_colour_manual(
      values = c("Observed, with 95% interval" = PCA_BLUE, Predicted = PCA_ORANGE),
      name = NULL
    ) +
    ggplot2::scale_shape_manual(
      values = c("Observed, with 95% interval" = 16, Predicted = 17),
      name = NULL
    ) + ggplot2::scale_y_continuous(labels = function(v) paste0(v, "%"), limits = c(0, 100)) +
    ggplot2::labs(
      title = "Are the predicted risks right near the cut-off?",
      subtitle = "Dashed line = cost-formula cut-off (13.0%).",
      x = "Predicted risk of failing",
      y = "Students who failed",
      caption = "Bayesian model, unused training records. Synthetic undergraduates."
    ) + pca_theme() + ggplot2::theme(panel.grid.major.x = ggplot2::element_blank())
}

decision_sensitivity_figure <- function(sensitivity) {
  z <- sensitivity[sensitivity$kind == "missed_cost", ]
  names <- c(
    cost_kept = "Keep 0.130",
    cost_default = "Usual 0.50",
    cost_alert_all = "Alert everyone"
  )
  d <- do.call(rbind, lapply(names(names), function(k) {
    data.frame(value = z$value, policy = names[[k]], extra = 100 * (z[[k]] / z$cost_matching - 1))
  }))
  d$policy <- factor(d$policy, levels = names)
  d$value <- factor(d$value)
  ggplot2::ggplot(d, ggplot2::aes(value, extra, colour = policy, shape = policy, group = policy)) +
    ggplot2::geom_hline(yintercept = 0, colour = PCA_MUTED, linewidth = .5) +
    ggplot2::geom_line(linewidth = .8) + ggplot2::geom_point(size = 2.8) +
    ggplot2::scale_colour_manual(values = c(PCA_BLUE, PCA_ORANGE, "#00b894"), name = NULL) +
    ggplot2::scale_shape_manual(values = c(16, 17, 15), name = NULL) + ggplot2::scale_y_continuous(
    labels = function(v) paste0(v, "%")
  ) +
    ggplot2::labs(
      title = "What if the assumed cost of a missed failure is wrong?",
      subtitle = "Extra cost compared with the cut-off that matches the true cost. Zero = nothing lost.",
      x = "True cost of a missed failure (an unnecessary alert costs 15)",
      y = "Extra cost",
      caption = "SIMULATED ASSUMPTIONS. Bayesian model, unused training records. Synthetic undergraduates."
    ) + pca_theme() + ggplot2::theme(panel.grid.major.x = ggplot2::element_blank())
}

decision_write_figures <- function(result, s, out) {
  pca_save_figure(decision_curve_figure(result, s), "cost_curve", out, 8.5, 4.5)
  pca_save_figure(decision_policy_figure(result, s), "policy_costs", out, 8.5, 4)
  pca_save_figure(decision_capacity_figure(result, s), "capacity", out, 8, 5)
  pca_save_figure(decision_band_figure(result$bands, s), "risk_bands", out, 8.5, 4.3)
  pca_save_figure(
    decision_sensitivity_figure(result$sensitivity),
    "cost_sensitivity",
    out,
    8.5,
    4.3
  )
}

# ---- Sentences --------------------------------------------------------------------------------
decision_verdict <- function(comparisons, policy, reference) {
  comparisons[comparisons$policy == policy & comparisons$reference == reference, ]
}

decision_verdict_text <- function(v) {
  sprintf(
    "%s (%s, 95%% interval %s to %s units per 1,000)",
    v$verdict,
    decision_signed(v$relative),
    decision_units(v$low),
    decision_units(v$high)
  )
}

decision_alert_sentence <- function(z) {
  sprintf(
    "Of every 10 alerts, about %.0f go to students who would pass anyway.",
    10 * (1 - z$precision)
  )
}

# Where the 0.130 cut-off stops being the better choice.
decision_reversal_sentence <- function(z) {
  when <- function(i) {
    paste(
      ifelse(
        z$kind[i] == "missed_cost",
        sprintf("if a missed failure costs %s", z$value[i]),
        sprintf("if help prevents only %.0f%% of the missed-failure cost", 100 * z$value[i])
      ),
      collapse = " or "
    )
  }
  z <- z[z$kind != "every_alert_costs", ]
  lost <- which(z$cost_kept > z$cost_default)
  all <- which(z$cost_kept > z$cost_alert_all)
  first <- if (length(lost)) {
    sprintf("The 0.130 cut-off is not always better than 0.50: it cost more %s.", when(lost))
  } else {
    "The 0.130 cut-off cost less than 0.50 under every assumption tested."
  }
  if (length(all)) {
    paste(first, sprintf("Also, alerting everyone cost less than 0.130 %s.", when(all)))
  } else {
    first
  }
}

decision_band_sentence <- function(bands, cutoff) {
  below <- bands[abs(bands$to - cutoff) < 1e-9, ]
  above <- bands[abs(bands$from - cutoff) < 1e-9, ]
  ok <- below$observed < cutoff && above$observed > cutoff
  paste(
    sprintf(
      "Of the students just below the cut-off (risk %.2f to %.2f), %s failed; just above it (%.2f to %.2f), %s failed.",
      below$from,
      below$to,
      decision_percent(below$observed),
      above$from,
      above$to,
      decision_percent(above$observed)
    ),
    if (ok) {
      "The cut-off of 13.0% lies between them, so the formula cut-off fits these probabilities."
    } else {
      "The cut-off of 13.0% does not lie between them, so the probabilities are not accurate enough there for the formula cut-off to be exactly right."
    }
  )
}

# ---- Report -----------------------------------------------------------------------------------
decision_policy_table <- function(z, s) {
  pca_markdown_table(
    data.frame(
      Policy = decision_name(z$policy),
      `Alert at risk of` = ifelse(is.finite(z$cutoff), pca_number(z$cutoff, 3), "never"),
      `Students alerted` = decision_percent(z$alert_share),
      `Failing students caught` = sprintf(
        "%s (%s to %s)", decision_percent(z$recall), decision_percent(z$recall_low),
        decision_percent(z$recall_high)
      ),
      `Missed failures` = decision_count(z$missed_failures),
      `Unnecessary alerts` = decision_count(z$false_alerts),
      `Total cost` = decision_count(z$total_cost),
      `Cost per 1,000 students` = sprintf(
        "%s (%s to %s)", decision_count(z$cost_per_1000), decision_count(z$cost_low),
        decision_count(z$cost_high)
      ),
      check.names = FALSE
    )
  )
}

decision_write_report <- function(result, config, root) {
  s <- config$settings
  t <- result$primary$policies
  k <- result$primary$comparisons
  pick <- function(policy, source = "bayes") decision_pick(t, source, policy)
  a <- pick("analytic")
  d <- pick("default_050")
  c1 <- decision_verdict(k, "bayes analytic", "bayes default_050")
  main <- t[t$source == "bayes" & t$policy %in% DECISION_POLICIES, ]
  limits <- t[t$source == "bayes" & t$capacity < 1, ]
  r <- result$repeated
  rm <- r[r$policy %in% DECISION_POLICIES, ]
  ra <- decision_pick(r, "phase4", "analytic")
  rd <- decision_pick(r, "phase4", "default_050")
  label <- function(x) {
    p <- strsplit(x, " ", fixed = TRUE)[[1]]
    sprintf("%s, %s", DECISION_NAMES[[p[2]]], if (p[1] == "bayes") "Bayesian" else "classical")
  }
  m <- result$sensitivity[result$sensitivity$kind == "missed_cost", ]
  e <- result$sensitivity[result$sensitivity$kind != "missed_cost", ]
  st <- result$stability
  source_name <- c(
    bayes = "Bayesian",
    classical = "Classical, same 10,000 records",
    phase4 = "Phase 4 model"
  )
  lines <- c(
    "# Cost-based alert policy report",
    "",
    "**SIMULATED ASSUMPTIONS.** All records are synthetic and the costs are illustrative units, not money. No student in these data was ever alerted or helped, so nothing here measures a saving or a benefit. Generated by `R/decision_reporting.R` from the tables in `outputs/decision`.",
    "",
    "## Result",
    "",
    sprintf(
      "Alerting at a failure risk of %.3f, the cut-off from the cost formula, cost %s units per 1,000 students. The usual 0.50 cut-off cost %s. Verdict by the rule set in advance: %s.",
      a$cutoff,
      decision_count(a$cost_per_1000),
      decision_count(d$cost_per_1000),
      decision_verdict_text(c1)
    ),
    "",
    sprintf(
      "It caught %s of failing students instead of %s. The price is more alerts: %s of all students instead of %s. %s",
      decision_percent(a$recall),
      decision_percent(d$recall),
      decision_percent(a$alert_share),
      decision_percent(d$alert_share),
      decision_alert_sentence(a)
    ),
    "",
    sprintf(
      "Choosing the cut-off from data instead of the formula made this difference: lowest cost on validation, %s; Youden, %s.",
      decision_verdict_text(decision_verdict(k, "bayes min_cost", "bayes analytic")),
      decision_verdict_text(decision_verdict(k, "bayes youden", "bayes analytic"))
    ),
    "",
    sprintf(
      "Bayesian against classical probabilities at the same cut-off: %s. The two gave different alerts for %s of %s students.",
      decision_verdict_text(decision_verdict(k, "bayes analytic", "classical analytic")),
      decision_count(result$checks$different_alerts_bayes_classical),
      decision_count(result$checks$students)
    ),
    "",
    decision_reversal_sentence(result$sensitivity),
    "",
    decision_support_sentence(result$views$support, s),
    "",
    decision_ideas_section(),
    "## Assumed costs",
    "",
    pca_markdown_table(
      data.frame(
        Situation = c(
          "Fails, no alert (missed failure)", "Passes, alert (unnecessary alert)", "Fails, alert",
          "Passes, no alert"
        ),
        Cost = c(s$cost_missed_failure, s$cost_false_alert, 0, 0)
      )
    ),
    "",
    sprintf(
      "With risk p, no alert costs 100p on average and an alert costs 15(1 - p). An alert is cheaper once p reaches 15 / 115 = %.4f. That is the same as a pass probability of %.4f or less.",
      s$cutoff,
      1 - s$cutoff
    ),
    "",
    "## How it was tested",
    "",
    sprintf(
      "- Cut-offs were chosen on %s validation records and written to a locked file. Only then were they scored.",
      decision_count(result$validation_n)
    ),
    sprintf(
      "- Main scoring: %s training records that neither 10,000-record model had seen and no cut-off was chosen on.",
      decision_count(a$students)
    ),
    "- Bayesian probabilities are the posterior means of the Phase 8 model with all 36 variables. No model was fitted in this phase.",
    "- Protocol: `docs/PHASE9_ANALYSIS_PROTOCOL.md`, hashed before scoring. This is an exploratory study: earlier results were known.",
    "",
    decision_records_section(result$views$matrices),
    "## Policies compared (Bayesian probabilities)",
    "",
    decision_policy_table(main[order(main$cost_per_1000), ], s),
    "",
    "Brackets show 95% intervals from resampling students. They hold the model and the cut-off fixed.",
    "",
    "![Cost by cut-off](../outputs/decision/figures/cost_curve.png)",
    "",
    "![Cost by policy](../outputs/decision/figures/policy_costs.png)",
    "",
    pca_markdown_table(
      data.frame(
        Policy = vapply(k$policy, label, ""),
        `Compared with` = vapply(k$reference, label, ""),
        `Change in cost` = decision_signed(k$relative),
        `Units per 1,000 (95% interval)` = sprintf(
          "%s (%s to %s)",
          vapply(k$difference_per_1000, decision_units, ""),
          vapply(k$low, decision_units, ""),
          vapply(k$high, decision_units, "")
        ),
        Verdict = k$verdict,
        check.names = FALSE
      )
    ),
    "",
    "A verdict needs a change of at least 2% and an interval that excludes zero. Intervals are not adjusted for multiple comparisons.",
    "",
    decision_matrices_section(result$views$matrices),
    decision_limits_section(result$views, s),
    "## How stable are the chosen cut-offs?",
    "",
    pca_markdown_table(
      data.frame(
        Probabilities = source_name[st$source],
        `Chosen by` = DECISION_NAMES[st$policy],
        `Cut-off` = pca_number(st$chosen, 2),
        `Range over resamples (95%)` = sprintf("%.2f to %.2f", st$low, st$high),
        check.names = FALSE
      )
    ),
    "",
    "The formula cut-off needs no data to choose, so it has no such range.",
    "",
    "## Are the probabilities good enough for the formula?",
    "",
    decision_band_sentence(result$bands, s$cutoff),
    "",
    sprintf(
      "From its own probabilities the model expected %s units per 1,000 at this cut-off. The observed cost was %s (%s), so the probabilities are close but not perfect.",
      decision_count(result$checks$expected_cost_per_1000),
      decision_count(result$checks$observed_cost_per_1000),
      decision_signed(
        result$checks$observed_cost_per_1000 / result$checks$expected_cost_per_1000 - 1
      )
    ),
    "",
    sprintf(
      "For %s of students the 95%% credible interval of the risk contains the cut-off. Their alert decision is uncertain because of model uncertainty alone.",
      decision_percent(result$checks$uncertain_share)
    ),
    "",
    "![Observed and predicted risk](../outputs/decision/figures/risk_bands.png)",
    "",
    "The Bayesian decision minimises the posterior expected cost. Because the cost is linear in the risk, this is the same as comparing the average posterior risk with the cut-off. This was checked draw by draw.",
    "",
    "## If only some students can be helped",
    "",
    decision_policy_table(limits, s),
    "",
    "Alerts go to the highest risks first, never below the cost-formula cut-off.",
    "",
    "![Reach of a limited service](../outputs/decision/figures/capacity.png)",
    "",
    "## If the assumptions are wrong",
    "",
    "True cost of a missed failure, with an unnecessary alert at 15:",
    "",
    pca_markdown_table(
      data.frame(
        `Missed failure` = m$value,
        `Matching cut-off` = pca_number(m$cutoff, 3),
        `Students alerted` = decision_percent(m$alert_share),
        `Cost, matching` = decision_count(m$cost_matching),
        `Cost, keep 0.130` = decision_count(m$cost_kept),
        `Cost, 0.50` = decision_count(m$cost_default),
        `Cost, alert everyone` = decision_count(m$cost_alert_all),
        check.names = FALSE
      )
    ),
    "",
    "![Cost sensitivity](../outputs/decision/figures/cost_sensitivity.png)",
    "",
    "If help is only partly effective, or every alert costs 15:",
    "",
    pca_markdown_table(
      data.frame(
        Assumption = ifelse(
          e$kind == "effectiveness",
          sprintf("Help prevents %.0f%% of the missed-failure cost", 100 * e$value),
          "Every alert costs 15, also for failing students"
        ),
        `Matching cut-off` = pca_number(e$cutoff, 3),
        `Students alerted` = decision_percent(e$alert_share),
        `Cost, matching` = decision_count(e$cost_matching),
        `Cost, keep 0.130` = decision_count(e$cost_kept),
        `Cost, 0.50` = decision_count(e$cost_default),
        `Cost, alert no one` = decision_count(e$cost_alert_none),
        check.names = FALSE
      )
    ),
    "",
    if (any(result$sensitivity$cost_kept < result$sensitivity$cost_matching)) {
      sprintf(
        "In some rows 0.130 cost slightly less than the matching cut-off (at most %s less). Differences this small do not matter.",
        decision_percent(max(1 - result$sensitivity$cost_kept / result$sensitivity$cost_matching))
      )
    },
    if (any(result$sensitivity$cost_kept < result$sensitivity$cost_matching)) "",
    "Costs are units per 1,000 students. These tables are descriptive. How well help works is unknown and cannot be learned from these data.",
    "",
    decision_support_section(result$views, s),
    "## Repeat on the re-used test set",
    "",
    sprintf(
      "The Phase 4 test set (%s students) was already used once, so this is not a fresh test. The locked Phase 4 policies were applied to its saved predictions one time.",
      decision_count(r$students[1])
    ),
    "",
    decision_policy_table(rm[order(rm$cost_per_1000), ], s),
    "",
    sprintf(
      "The cost formula gave %s units per 1,000 against %s at 0.50 (%s), and caught %s of failing students instead of %s.",
      decision_count(ra$cost_per_1000),
      decision_count(rd$cost_per_1000),
      decision_signed(ra$cost_per_1000 / rd$cost_per_1000 - 1),
      decision_percent(ra$recall),
      decision_percent(rd$recall)
    ),
    "",
    "## Limits",
    "",
    "- The costs are invented for illustration. Other costs give another cut-off.",
    "- Alerting a failing student is counted as free and fully effective in the main result. Real help is neither.",
    "- Whether alerts fall evenly across groups of students was not tested.",
    "- When each variable was measured is unknown, so no early-warning claim follows.",
    "- All evaluation is inside one synthetic data set. A real university would need its own data, costs and trial."
  )
  writeLines(enc2utf8(lines), file.path(root, "reports/cost_policy_report.md"), useBytes = TRUE)
}
