# Every possible alert limit, confusion matrices and the cost of support itself. Added in portfolio
# Phase 07. It uses saved probabilities, fits nothing and chooses no limit.

# Invented values, fixed before the results were seen: cost of support per alert, and share of the
# missed-failure cost that support prevents.
DECISION_HELP_COSTS <- c(0, 5, 10, 20, 40)
DECISION_HELP_WORKS <- c(1, .75, .5, .25)

DECISION_RECORDS <- c(
  validation = "Validation",
  unused_training = "Unused training (headline)",
  test_used_again = "Test, used a second time"
)

decision_sweep <- function(actual, p, s) {
  limits <- sort(unique(c(0, decision_grid(s), 1, s$cutoff)))
  do.call(rbind, lapply(limits, function(k) {
    z <- decision_summary(actual, decision_alert(p, k), s$cost_missed_failure, s$cost_false_alert)
    data.frame(cutoff = k, z[c("alert_share", "recall", "precision", "cost_per_1000")])
  }))
}

# One row per matrix. `z` is a policy table or the result of decision_summary().
decision_matrix_row <- function(z, records, model, limit) {
  data.frame(
    records = records,
    model = model,
    limit = limit,
    students = z$students,
    found = z$caught,
    missed = z$missed_failures,
    false_alerts = z$false_alerts,
    cleared = z$students - z$failing - z$false_alerts,
    alert_share = z$alert_share,
    recall = z$recall,
    precision = z$precision,
    cost_per_1000 = z$cost_per_1000
  )
}

decision_support <- function(actual, p, s) {
  one <- function(help, works) {
    cost <- function(limit) {
      1000 * mean(decision_loss(
        actual, p >= limit, s$cost_missed_failure, s$cost_false_alert, works, help = help
      ))
    }
    limit <- decision_cutoff(s$cost_missed_failure, s$cost_false_alert, works, help = help)
    data.frame(
      help = help,
      effectiveness = works,
      cutoff = limit,
      alert_share = mean(p >= limit),
      cost_matching = cost(limit),
      cost_kept = cost(s$cutoff),
      cost_default = cost(s$default_cutoff),
      cost_alert_none = cost(Inf)
    )
  }
  z <- expand.grid(help = DECISION_HELP_COSTS, works = DECISION_HELP_WORKS)
  do.call(rbind, Map(one, z$help, z$works))
}

decision_views <- function(data, primary, repeated, s) {
  v <- data$bayes$validation
  limits <- c(s$default_cutoff, s$cutoff)
  on_validation <- lapply(limits, function(k) {
    z <- decision_summary(
      v$actual, decision_alert(v$probability, k), s$cost_missed_failure, s$cost_false_alert
    )
    decision_matrix_row(z, "validation", "Bayesian, 36 inputs", k)
  })
  from_table <- function(table, source, records, model) {
    lapply(c("default_050", "analytic"), function(k) {
      z <- decision_pick(table, source, k)
      decision_matrix_row(z, records, model, z$cutoff)
    })
  }
  list(
    sweep = decision_sweep(v$actual, v$probability, s),
    matrices = do.call(rbind, c(
      on_validation,
      from_table(primary, "bayes", "unused_training", "Bayesian, 36 inputs"),
      from_table(repeated, "phase4", "test_used_again", "Classical")
    )),
    support = decision_support(v$actual, v$probability, s),
    failing_share = mean(v$actual),
    students = nrow(v)
  )
}

# ---- Figures ----------------------------------------------------------------------------------
decision_view_caption <- function(views, costs = FALSE) {
  paste0(
    if (costs) "SIMULATED ASSUMPTIONS: a missed failure costs 100 units, a false alert 15. ",
    sprintf(
      "Bayesian model, %s synthetic validation records. Not a test result.",
      decision_count(views$students)
    )
  )
}

decision_axis <- function(x) paste0(round(100 * x), "%")

# One line over all limits, with the 50% limit and the formula limit marked.
decision_limit_figure <- function(views, s, column, title, y, share = TRUE, side = c(-.12, -.12)) {
  d <- views$sweep
  d$value <- d[[column]]
  marked <- d[match(c(s$cutoff, s$default_cutoff), d$cutoff), ]
  marked$text <- sprintf(
    "Limit %s: %s",
    c(decision_percent(s$cutoff), "50%"),
    if (share) decision_percent(marked$value) else decision_count(marked$value)
  )
  marked$drop <- side
  ggplot2::ggplot(d, ggplot2::aes(cutoff, value)) +
    ggplot2::geom_line(colour = PCA_BLUE, linewidth = .9) +
    ggplot2::geom_point(data = marked, colour = PCA_ORANGE, size = 3) +
    ggplot2::geom_text(
      data = marked,
      ggplot2::aes(label = text, vjust = drop),
      hjust = -.08,
      size = 3.5,
      colour = PCA_INK
    ) +
    ggplot2::scale_x_continuous(labels = decision_axis, breaks = seq(0, 1, .2)) +
    ggplot2::scale_y_continuous(
      labels = if (share) decision_axis else decision_count,
      limits = c(0, if (share) 1 else NA)
    ) +
    ggplot2::labs(
      title = title,
      x = "Alert when the estimated risk of failing is at least",
      y = y,
      caption = decision_view_caption(views, !share)
    ) + pca_theme()
}

decision_pr_figure <- function(views, s) {
  d <- views$sweep[!is.na(views$sweep$precision), ]
  marked <- d[match(c(s$cutoff, s$default_cutoff), d$cutoff), ]
  marked$text <- sprintf("Limit %s", c(decision_percent(s$cutoff), "50%"))
  ggplot2::ggplot(d, ggplot2::aes(recall, precision)) +
    ggplot2::geom_hline(yintercept = views$failing_share, linetype = 2, colour = PCA_MUTED) +
    ggplot2::annotate(
      "text", x = 0, y = views$failing_share, label = "Alerts given at random", hjust = 0,
      vjust = 1.6, size = 3.2, colour = PCA_MUTED
    ) +
    ggplot2::geom_path(colour = PCA_BLUE, linewidth = .9) +
    ggplot2::geom_point(data = marked, colour = PCA_ORANGE, size = 3) +
    ggplot2::geom_text(
      data = marked, ggplot2::aes(label = text), hjust = 1.12, vjust = 1.3, size = 3.5,
      colour = PCA_INK
    ) +
    ggplot2::scale_x_continuous(labels = decision_axis, limits = c(0, 1)) +
    ggplot2::scale_y_continuous(labels = decision_axis, limits = c(0, 1)) +
    ggplot2::labs(
      title = "Finding more failing students means more alerts that are wrong",
      x = "Failing students found (recall)",
      y = "Alerts that are right (precision)",
      caption = decision_view_caption(views)
    ) + pca_theme()
}

decision_matrix_figure <- function(views, s) {
  z <- views$matrices[views$matrices$records == "unused_training", ]
  cells <- do.call(rbind, lapply(seq_len(nrow(z)), function(i) {
    n <- c(z$found[i], z$missed[i], z$false_alerts[i], z$cleared[i])
    data.frame(
      limit = sprintf("Limit %s", if (z$limit[i] == .5) "50%" else decision_percent(z$limit[i])),
      truth = rep(c("Fails", "Passes"), each = 2),
      action = rep(c("Alert", "No alert"), 2),
      right = c(TRUE, FALSE, FALSE, TRUE),
      text = sprintf(
        "%s\n%s\n(%s of the row)", c("Found", "Missed", "False alert", "Correctly not alerted"),
        decision_count(n), decision_percent(n / rep(c(n[1] + n[2], n[3] + n[4]), each = 2))
      )
    )
  }))
  cells$limit <- factor(cells$limit, levels = unique(cells$limit))
  cells$truth <- factor(cells$truth, levels = c("Passes", "Fails"))
  cells$kind <- ifelse(cells$right, "Right decision", "Wrong decision")
  ggplot2::ggplot(cells, ggplot2::aes(action, truth)) +
    ggplot2::geom_tile(ggplot2::aes(fill = kind), colour = "white", linewidth = 1.5) +
    ggplot2::geom_text(ggplot2::aes(label = text), size = 3.5, colour = PCA_INK, lineheight = 1.05) +
    ggplot2::facet_wrap(~limit) +
    ggplot2::scale_fill_manual(
      values = c("Right decision" = "#cfe3fa", "Wrong decision" = "#fcd9c6"), name = NULL
    ) +
    ggplot2::labs(
      title = sprintf(
        "The lower limit misses %s students, not %s, but gives %s false alerts, not %s",
        decision_count(z$missed[z$limit < .5]), decision_count(z$missed[z$limit == .5]),
        decision_count(z$false_alerts[z$limit < .5]), decision_count(z$false_alerts[z$limit == .5])
      ),
      x = NULL,
      y = NULL,
      caption = sprintf(
        "Bayesian model, %s synthetic training records that it did not use.",
        decision_count(z$students[1])
      )
    ) + pca_theme() + ggplot2::theme(panel.grid.major = ggplot2::element_blank())
}

decision_support_figure <- function(views, s) {
  z <- views$support
  z$change <- z$cost_kept / z$cost_default - 1
  z$row <- factor(decision_axis(z$effectiveness), levels = decision_axis(sort(unique(z$effectiveness))))
  worse <- sum(z$change > 0)
  ggplot2::ggplot(z, ggplot2::aes(factor(help), row)) +
    ggplot2::geom_tile(ggplot2::aes(fill = change), colour = "white", linewidth = 1.5) +
    ggplot2::geom_text(ggplot2::aes(label = decision_signed(change, 0)), size = 3.8, colour = PCA_INK) +
    ggplot2::scale_fill_gradient2(
      low = "#8dbdf0", mid = "#f2f2f2", high = "#f7a983", midpoint = 0, guide = "none"
    ) +
    ggplot2::labs(
      title = sprintf(
        "If support is dear or weak, the %s limit costs more than the 50%% limit (%d of %d cases)",
        decision_percent(s$cutoff), worse, nrow(z)
      ),
      subtitle = "Change in cost against the 50% limit. Blue = cheaper, orange = more expensive.",
      x = "Cost of support for every alerted student (units)",
      y = "Missed-failure cost that\nsupport prevents",
      caption = decision_view_caption(views, TRUE)
    ) + pca_theme() + ggplot2::theme(panel.grid.major = ggplot2::element_blank())
}

decision_write_views <- function(views, s, out) {
  at <- function(column, k) views$sweep[[column]][match(k, views$sweep$cutoff)]
  pair <- function(column) {
    decision_percent(c(at(column, s$cutoff), at(column, s$default_cutoff)), 0)
  }
  found <- pair("recall")
  alerted <- pair("alert_share")
  save <- function(plot, name, height = 4) pca_save_figure(plot, name, out, 8, height)
  save(decision_limit_figure(
    views, s, "recall",
    sprintf("A lower limit finds more failing students: %s instead of %s", found[1], found[2]),
    "Failing students found"
  ), "recall_by_limit")
  save(decision_limit_figure(
    views, s, "alert_share",
    sprintf("The price is more alerts: %s of all students instead of %s", alerted[1], alerted[2]),
    "Students alerted"
  ), "alerts_by_limit")
  save(decision_limit_figure(
    views, s, "cost_per_1000",
    "Under the assumed costs, the cheapest limits are near the formula limit",
    "Cost units per 1,000 students",
    share = FALSE, side = c(2, 1.4)
  ), "cost_by_limit")
  save(decision_pr_figure(views, s), "precision_recall", 4.6)
  save(decision_matrix_figure(views, s), "confusion_matrices", 4.4)
  save(decision_support_figure(views, s), "support_costs")
}

# ---- Report sections --------------------------------------------------------------------------
decision_support_sentence <- function(z, s) {
  sprintf(
    "The main result counts support as free. When support has a cost of its own or works only in part, the %s limit can cost more than the 50%% limit: it did in %d of %d invented cases.",
    decision_percent(s$cutoff), sum(z$cost_kept > z$cost_default), nrow(z)
  )
}

decision_ideas_section <- function() {
  c(
    "## Four different things",
    "",
    pca_markdown_table(data.frame(
      Idea = c("Estimated risk", "Alert limit", "Support policy", "Real effect"),
      "What it is" = c(
        "What the model says about one student, for example 20%",
        "The risk from which the model raises an alert",
        "Who is contacted, by whom, with what help and at what cost",
        "How many students pass because of the help"
      ),
      "What is known here" = c(
        "Checked against outcomes in synthetic records",
        "Follows from the assumed costs, not from the model",
        "Only simple rules are compared. A person should review every alert",
        "**Nothing.** It would need a trial with real students"
      ),
      check.names = FALSE
    )),
    "",
    "A lower simulated cost is therefore not proven savings. It only says which rule fits the assumed costs best.",
    ""
  )
}

decision_records_section <- function(m) {
  pairs <- split(m, factor(m$records, levels = names(DECISION_RECORDS)))
  both <- function(z, column, f) {
    paste(f(z[[column]][z$limit == .5]), "to", f(z[[column]][z$limit < .5]))
  }
  c(
    "## Which records and which model",
    "",
    "Each cell shows the change from the 50% limit to the 13.0% limit.",
    "",
    pca_markdown_table(do.call(rbind, lapply(names(pairs), function(k) {
      z <- pairs[[k]]
      data.frame(
        Records = DECISION_RECORDS[[k]],
        Students = decision_count(z$students[1]),
        Model = z$model[1],
        "Failing students found" = both(z, "recall", decision_percent),
        "Students alerted" = both(z, "alert_share", decision_percent),
        "Cost per 1,000 (units)" = both(z, "cost_per_1000", decision_count),
        check.names = FALSE
      )
    }))),
    "",
    "The 13.0% limit was not tuned on any of these records; it comes from the cost formula. The two limits chosen from data used validation records only. The test records chose nothing.",
    ""
  )
}

decision_limits_section <- function(views, s) {
  z <- views$sweep
  best <- range(z$cutoff[z$cost_per_1000 <= 1.02 * min(z$cost_per_1000)])
  figure <- function(alt, name) c(sprintf("![%s](../outputs/decision/figures/%s.png)", alt, name), "")
  c(
    "## Every possible limit, on validation records",
    "",
    figure("Failing students found at every limit", "recall_by_limit"),
    figure("Students alerted at every limit", "alerts_by_limit"),
    figure("Cost at every limit", "cost_by_limit"),
    sprintf(
      "All limits from %s to %s cost at most 2%% more than the cheapest one. The exact limit matters less than the assumed costs.",
      decision_percent(best[1], 0), decision_percent(best[2], 0)
    ),
    "",
    figure("Precision and recall at every limit", "precision_recall")
  )
}

decision_matrices_section <- function(m) {
  c(
    "## Confusion matrices",
    "",
    pca_markdown_table(data.frame(
      Records = unname(DECISION_RECORDS[m$records]),
      Limit = ifelse(m$limit == .5, "50%", decision_percent(m$limit)),
      "Fails, alert (found)" = decision_count(m$found),
      "Fails, no alert (missed)" = decision_count(m$missed),
      "Passes, alert (false alert)" = decision_count(m$false_alerts),
      "Passes, no alert" = decision_count(m$cleared),
      "Alerts that are right" = decision_percent(m$precision),
      check.names = FALSE
    )),
    "",
    "![Confusion matrices at two limits](../outputs/decision/figures/confusion_matrices.png)",
    ""
  )
}

decision_support_section <- function(views, s) {
  z <- views$support
  limit <- ifelse(is.finite(z$cutoff), decision_percent(z$cutoff), "never alert")
  grid <- matrix(limit, nrow = length(DECISION_HELP_COSTS))
  table <- data.frame(decision_axis(DECISION_HELP_WORKS), t(grid))
  names(table) <- c("Support prevents", paste("Support costs", DECISION_HELP_COSTS))
  gain <- z$cost_kept < z$cost_alert_none
  c(
    "## If support itself costs something",
    "",
    "The main result counts support as free. Here every alert also costs something, whether it is right or wrong. All values are invented.",
    "",
    "With risk p, alerting is cheaper once p reaches (false alert + support) / (false alert + prevented part of the missed failure). Matching limits:",
    "",
    pca_markdown_table(table),
    "",
    "![Change in cost when support is not free](../outputs/decision/figures/support_costs.png)",
    "",
    sprintf(
      "The %s limit costs less than the 50%% limit in %d of the %d cases, and less than no alerts at all in %d. The dearer or weaker the support, the higher the limit should be.",
      decision_percent(s$cutoff), sum(z$cost_kept < z$cost_default), nrow(z), sum(gain)
    ),
    ""
  )
}
