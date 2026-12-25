# Figures, report and trial protocol for Phase 10. All numbers come from the computed tables.
DESIGN_NAMES <- c(
  crd = "Completely randomised (CRD)",
  rcbd = "Blocked (RCBD)",
  ancova = "Blocked + previous score (ANCOVA)",
  ancova_difficulty = "ANCOVA + exam difficulty"
)

DESIGN_CAPTION <- "Planning numbers from synthetic undergraduate records. No trial has been run."
DESIGN_GREEN <- "#00b894"
design_number <- function(x, digits = 1) pca_number(x, digits)

# ---- Figures ----------------------------------------------------------------------------------
design_power_figure <- function(result, s) {
  m <- result$planning$designs
  m <- m[m$design %in% c("crd", "rcbd", "ancova"), ]
  n <- seq(100, 1400, by = 10)
  need <- result$main[match(m$design, result$main$design), ]
  d <- do.call(rbind, lapply(seq_len(nrow(m)), function(i) {
    data.frame(
      design = m$design[i],
      students = n,
      power = design_power(
        n / 2, s$planning_effect_marks, m$residual_sd[i], m$parameters[i], s$alpha
      )
    )
  }))
  names3 <- DESIGN_NAMES[c("ancova", "rcbd", "crd")]
  colours <- stats::setNames(c(PCA_BLUE, PCA_ORANGE, DESIGN_GREEN), names3)
  d$name <- factor(DESIGN_NAMES[d$design], names3)
  need$name <- factor(DESIGN_NAMES[need$design], names3)
  need$text <- sprintf(
    "%s: %s",
    c(crd = "CRD", rcbd = "RCBD", ancova = "ANCOVA")[need$design],
    decision_count(need$analysed)
  )
  need$x <- 1010
  need$y <- c(crd = .42, rcbd = .32, ancova = .22)[need$design]
  ggplot2::ggplot(d, ggplot2::aes(students, 100 * power, colour = name)) +
    ggplot2::geom_hline(
      yintercept = 100 * s$power_main,
      linetype = 2,
      colour = PCA_MUTED,
      linewidth = .4
    ) + ggplot2::geom_line(linewidth = .9) +
    ggplot2::geom_point(
      data = need,
      ggplot2::aes(analysed, 100 * s$power_main, shape = name),
      size = 3
    ) +
    ggplot2::annotate(
      "text",
      x = 1010,
      y = 53,
      label = "Students needed for 80%",
      hjust = 0,
      size = 3.2,
      colour = PCA_INK,
      fontface = "bold"
    ) +
    ggplot2::geom_text(
      data = need,
      ggplot2::aes(x = x, y = 100 * y, label = text),
      hjust = 0,
      size = 3.2,
      colour = PCA_INK,
      show.legend = FALSE
    ) + ggplot2::scale_colour_manual(values = colours, name = NULL) +
    ggplot2::scale_shape_manual(values = stats::setNames(c(16, 17, 15), names3), name = NULL) +
    ggplot2::scale_x_continuous(labels = decision_count, breaks = seq(200, 1400, 200)) +
    ggplot2::scale_y_continuous(
      labels = function(v) paste0(v, "%"),
      limits = c(0, 100),
      breaks = seq(0, 100, 20)
    ) +
    ggplot2::labs(
      title = sprintf("Chance of detecting a real %.0f-mark gain", s$planning_effect_marks),
      subtitle = "Blocking and using the previous score reach the 80% target with fewer students.",
      x = "Students with an exam mark (both groups together)",
      y = "Power",
      caption = DESIGN_CAPTION
    ) + pca_theme()
}

design_adjustment_figure <- function(result, s) {
  z <- result$adjustments
  z$name <- ifelse(
    z$kind == "sharing",
    ifelse(
      z$value == 0,
      "Plan: students randomised, no sharing",
      sprintf("%.0f%% of the later group use the material", 100 * z$value)
    ),
    sprintf("Tutorial groups randomised, similarity %.2f", z$value)
  )
  z$type <- ifelse(
    z$kind == "tutorial_groups", "Whole tutorial groups randomised", "Students randomised"
  )
  z$name <- factor(z$name, levels = rev(z$name))
  ggplot2::ggplot(z, ggplot2::aes(randomised, name, fill = type)) + ggplot2::geom_col(width = .62) +
    ggplot2::geom_text(
      ggplot2::aes(label = decision_count(randomised)),
      hjust = -.2,
      size = 3.2,
      colour = PCA_INK
    ) +
    ggplot2::scale_fill_manual(
      values = c("Students randomised" = PCA_BLUE, "Whole tutorial groups randomised" = PCA_ORANGE),
      name = NULL
    ) +
    ggplot2::scale_x_continuous(
      labels = decision_count,
      expand = ggplot2::expansion(mult = c(0, .12))
    ) +
    ggplot2::labs(
      title = "Sharing or group randomisation raises the number of students",
      subtitle = sprintf(
        "Students to randomise for a %.0f-mark gain, %.0f%% power and %.0f%% dropout.",
        s$planning_effect_marks,
        100 * s$power_main,
        100 * s$dropout_share
      ),
      x = "Students to randomise",
      y = NULL,
      caption = paste(DESIGN_CAPTION, "Similarity = intraclass correlation.")
    ) + pca_theme() + ggplot2::theme(panel.grid.major.y = ggplot2::element_blank())
}

design_link_figure <- function(result, s) {
  z <- result$grid[result$grid$effect <= 12, ]
  names3 <- c(formula = "Alert at 13% risk", usual = "Alert at 50% risk", none = "No alerts")
  z$name <- factor(names3[z$policy], names3)
  b <- result$break_even
  at <- data.frame(
    effect = b$gain_needed,
    cost = vapply(
      b$gain_needed,
      function(e) z$cost_per_1000[z$policy == "formula" & abs(z$effect - e) < 1e-9],
      0
    )
  )
  at$text <- sprintf(
    c("Beats the 50%% cut-off\nfrom %s marks", "Beats no alerts\nfrom %s marks"),
    design_number(at$effect)
  )
  ggplot2::ggplot(z, ggplot2::aes(effect, cost_per_1000, colour = name)) +
    ggplot2::geom_line(ggplot2::aes(linetype = name), linewidth = .9) +
    ggplot2::geom_point(
      data = at,
      ggplot2::aes(effect, cost),
      inherit.aes = FALSE,
      size = 2.8,
      colour = PCA_INK
    ) +
    ggplot2::geom_text(
      data = at,
      ggplot2::aes(effect, cost, label = text),
      inherit.aes = FALSE,
      hjust = c(1, 0),
      vjust = c(1, 0),
      nudge_x = c(-.12, .1),
      nudge_y = c(-900, 1500),
      size = 3.2,
      lineheight = .95,
      colour = PCA_INK
    ) +
    ggplot2::scale_colour_manual(
      values = stats::setNames(c(PCA_BLUE, PCA_ORANGE, PCA_MUTED), names3),
      name = NULL
    ) + ggplot2::scale_linetype_manual(values = stats::setNames(c(1, 1, 2), names3), name = NULL) +
    ggplot2::scale_x_continuous(breaks = seq(0, 12, 2)) +
    ggplot2::scale_y_continuous(
      labels = decision_count,
      limits = c(0, NA),
      expand = ggplot2::expansion(mult = c(0, .08))
    ) +
    ggplot2::labs(
      title = "How much must support raise marks before alerts are worth it?",
      subtitle = "Every alerted student gains the same number of marks.",
      x = "Marks gained by each alerted student",
      y = "Cost units per 1,000 students",
      caption = "SIMULATED ASSUMPTIONS: 100 units per student who fails, 15 per unnecessary alert. Synthetic undergraduates."
    ) + pca_theme()
}

design_plan_figure <- function(result, s) {
  k <- result$chosen
  half <- decision_count(k$randomised / 2)
  box <- function(x0, x1, y0, y1, text, fill = "white") {
    data.frame(x0 = x0, x1 = x1, y0 = y0, y1 = y1, text = text, fill = fill)
  }
  b <- rbind(
    box(
      2,
      8,
      9.1,
      10,
      sprintf(
        "Invite about %s eligible students. Expect %s to consent.",
        decision_count(k$invited),
        decision_count(k$randomised)
      )
    ),
    box(2, 8, 7.6, 8.5, "Block by previous exam score: low, middle, high"),
    box(
      0,
      4.7,
      5.2,
      6.5,
      sprintf(
        "Support first (%s)\nWeeks 1-7: usual support\n+ weekly practice test with feedback",
        half
      ),
      "#e3effc"
    ),
    box(5.3, 10, 5.2, 6.5, sprintf("Support later (%s)\nWeeks 1-7: usual support", half), "#fdeadf"),
    box(
      1.2,
      8.8,
      3.1,
      4.2,
      sprintf(
        "Week 8: same exam, marked without knowing the group\nMAIN COMPARISON, at least %s marks expected",
        decision_count(k$analysed)
      ),
      "#eeeeee"
    ),
    box(1.2, 8.8, 1.2, 2.1, "Weeks 9-14: every student gets the practice tests")
  )
  arrow <- data.frame(
    x = c(5, 5, 5, 2.35, 7.65, 5),
    xend = c(5, 2.35, 7.65, 2.35, 7.65, 5),
    y = c(9.1, 7.6, 7.6, 5.2, 5.2, 3.1),
    yend = c(8.5, 6.5, 6.5, 4.2, 4.2, 2.1)
  )
  ggplot2::ggplot() +
    ggplot2::geom_segment(
      data = arrow,
      ggplot2::aes(x, y, xend = xend, yend = yend),
      colour = PCA_MUTED,
      linewidth = .4,
      arrow = ggplot2::arrow(length = ggplot2::unit(.09, "inches"), type = "closed")
    ) +
    ggplot2::geom_rect(
      data = b,
      ggplot2::aes(xmin = x0, xmax = x1, ymin = y0, ymax = y1, fill = fill),
      colour = PCA_MUTED,
      linewidth = .4
    ) + ggplot2::scale_fill_identity() +
    ggplot2::geom_text(
      data = b,
      ggplot2::aes((x0 + x1) / 2, (y0 + y1) / 2, label = text),
      size = 3.3,
      lineheight = 1,
      colour = PCA_INK
    ) +
    ggplot2::annotate(
      "label",
      x = 5,
      y = 7.05,
      label = "Randomise 1:1 inside each block",
      size = 3.1,
      colour = PCA_INK,
      fill = "white",
      linewidth = 0
    ) + ggplot2::coord_cartesian(xlim = c(0, 10), ylim = c(1, 10.2)) +
    ggplot2::labs(
      title = "Proposed trial of weekly practice tests",
      caption = paste("PROPOSAL.", DESIGN_CAPTION)
    ) + ggplot2::theme_void(base_size = 11) +
    ggplot2::theme(
      plot.title = ggplot2::element_text(colour = PCA_INK, margin = ggplot2::margin(b = 8)),
      plot.caption = ggplot2::element_text(colour = PCA_MUTED, hjust = 0, size = 8),
      plot.margin = ggplot2::margin(8, 8, 8, 8)
    )
}

design_write_figures <- function(result, s, out) {
  pca_save_figure(design_plan_figure(result, s), "trial_plan", out, 7.5, 5.4)
  pca_save_figure(design_power_figure(result, s), "power_by_design", out, 8, 4.6)
  pca_save_figure(design_adjustment_figure(result, s), "sharing_and_groups", out, 8, 3.8)
  pca_save_figure(design_link_figure(result, s), "gain_needed", out, 8, 4.4)
}

# ---- Text -------------------------------------------------------------------------------------
design_facts <- function(result, s) {
  m <- result$main
  k <- result$chosen
  n <- function(d, column = "analysed") m[m$design == d, column]
  b <- result$break_even
  a <- result$adjustments
  list(
    n = n,
    crd_extra = decision_percent(n("crd") / k$analysed - 1, 0),
    rcbd_less = decision_percent(1 - n("rcbd") / n("crd"), 0),
    chosen_less = decision_percent(1 - k$analysed / n("crd"), 0),
    width = design_number(
      stats::qt(1 - s$alpha / 2, k$analysed - k$parameters) * k$residual_sd * sqrt(4 / k$analysed)
    ),
    usual = b[b$compared_with == "usual", ],
    none = b[b$compared_with == "none", ],
    shared20 = a[a$kind == "sharing" & a$value == .2, ],
    groups05 = a[a$kind == "tutorial_groups" & a$value == .05, ],
    sd_effect = design_number(k$effect / result$planning$sd, 2),
    link_cost = function(policy) {
      result$link$cost_per_1000[result$link$policy == policy & result$link$effect == k$effect]
    },
    phase9_saving = result$phase9_saving
  )
}

design_link_sentence <- function(f) {
  sprintf(
    "If each alerted student gained the same number of marks, the 13%% alert rule from Phase 9 would cost less than no alerts from a gain of %s marks, and less than the 50%% cut-off from %s marks. With a gain below %s marks, the 13%% rule costs more than alerting no one.",
    design_number(f$none$gain_needed),
    design_number(f$usual$gain_needed),
    design_number(f$none$gain_needed)
  )
}

design_simulation_rows <- function(z) {
  label <- c(
    no_effect = "No real effect",
    planned_effect = "Real gain of 3 marks",
    sharing = "3 marks, 20% of controls use the material",
    uneven_dropout = "3 marks, uneven dropout"
  )
  data.frame(
    Scenario = label[z$scenario],
    Design = c(crd = "CRD", rcbd = "RCBD", ancova = "ANCOVA")[z$design],
    `Average estimate` = design_number(z$mean_estimate, 2),
    `Significant results` = decision_percent(z$rejected),
    `Expected by formula` = ifelse(
      z$scenario == "uneven_dropout", "-", decision_percent(z$formula_power)
    ),
    check.names = FALSE
  )
}

design_write_report <- function(result, config, root) {
  s <- config$settings
  k <- result$chosen
  f <- design_facts(result, s)
  p <- result$planning
  z <- result$sizes
  sim <- result$simulation
  e <- result$example
  fail <- result$failures
  pick <- function(scenario, column, d = k$design) {
    sim[sim$scenario == scenario & sim$design == d, column]
  }
  size <- function(power) {
    x <- z[z$power == power, ]
    w <- stats::reshape(
      x[c("design", "effect", "analysed")],
      idvar = "effect",
      timevar = "design",
      direction = "wide"
    )
    q <- as.data.frame(lapply(w[-1], decision_count))
    names(q) <- unname(DESIGN_NAMES[sub("analysed[.]", "", names(w)[-1])])
    cbind(data.frame(`Real gain (marks)` = w$effect, check.names = FALSE), q)
  }
  adj <- result$adjustments
  figure <- function(name, alt) sprintf("![%s](../outputs/experiment/figures/%s.png)", alt, name)
  lines <- c(
    "# Experimental design report",
    "",
    "**No trial has been run.** This report plans one. The planning numbers come from synthetic records, so a university must replace them with its own exam data. Generated by `R/experiment_reporting.R` from the tables in `outputs/experiment`. The plan itself is in [trial_protocol.md](trial_protocol.md).",
    "",
    "## Result",
    "",
    sprintf(
      "**Recommended design:** block students by previous exam score, randomise inside each block, and use the previous score again in the analysis (ANCOVA). To detect a gain of %.0f marks with %.0f%% power it needs %s students with an exam mark. Allowing for %.0f%% dropout, that means randomising %s.",
      k$effect,
      100 * k$power,
      decision_count(k$analysed),
      100 * s$dropout_share,
      decision_count(k$randomised)
    ),
    "",
    sprintf(
      "The completely randomised design (CRD) needs %s with a mark, %s more. Blocking alone (RCBD) needs %s, which is %s fewer than the CRD.",
      decision_count(f$n("crd")),
      f$crd_extra,
      decision_count(f$n("rcbd")),
      f$rcbd_less
    ),
    "",
    design_link_sentence(f),
    "",
    sprintf(
      "This matters for Phase 9: its %s lower cost assumed that support always prevents the cost of a failure. If support raises marks by only %.0f, the 13%% rule costs %s units per 1,000 students and the 50%% rule %s.",
      decision_percent(f$phase9_saving, 0),
      k$effect,
      decision_count(f$link_cost("formula")),
      decision_count(f$link_cost("usual"))
    ),
    "",
    "A phased rollout is fair, but its comparison is valid only until the second group starts. The main exam must therefore be in week 8, before that group gets support.",
    "",
    figure("trial_plan", "Trial plan"),
    "",
    "## Planning inputs",
    "",
    sprintf(
      "From %s training records: exam mark SD %s, correlation with the previous score %s, %s failing. Blocks split at previous scores of %s and %s.",
      decision_count(p$n),
      design_number(p$sd),
      design_number(p$correlation, 2),
      decision_percent(p$failing),
      design_number(p$cuts[1]),
      design_number(p$cuts[2])
    ),
    "",
    pca_markdown_table(
      data.frame(
        Block = p$blocks$block,
        Students = decision_count(p$blocks$students),
        `Mean mark` = design_number(p$blocks$mean),
        Failing = decision_percent(p$blocks$failing),
        check.names = FALSE
      )
    ),
    "",
    pca_markdown_table(
      data.frame(
        Design = DESIGN_NAMES[p$designs$design],
        `Mark variation explained` = decision_percent(p$designs$explained),
        `SD left over` = design_number(p$designs$residual_sd, 2),
        check.names = FALSE
      )
    ),
    "",
    sprintf(
      "The planned gain of %.0f marks (%s SD) was chosen before any sample size was computed. Kraft (2020) puts typical education field trials between 0.05 and 0.20 SD. Yang et al. (2021) found about 0.50 SD for classroom quizzing, but here the comparison group also gets normal support.",
      k$effect,
      f$sd_effect
    ),
    "",
    "## Students needed",
    "",
    sprintf("Students with an exam mark, both groups together, %.0f%% power:", 100 * s$power_main),
    "",
    pca_markdown_table(size(s$power_main)),
    "",
    sprintf("The same for %.0f%% power:", 100 * s$power_high),
    "",
    pca_markdown_table(size(s$power_high)),
    "",
    "Adjusting for exam difficulty helps only if the trial covers courses with different exams.",
    "",
    figure("power_by_design", "Power by design"),
    "",
    sprintf(
      "With the recommended size, the 95%% interval would be about %s marks either side of the estimate.",
      f$width
    ),
    "",
    "## Two outcomes this trial cannot settle",
    "",
    sprintf(
      "- **Failing the exam:** a %.0f-mark gain would lower the failure rate from %s to %s. The trial would detect that only %s of the time. %s students with a mark would be needed.",
      fail$effect,
      decision_percent(fail$failing_control),
      decision_percent(fail$failing_support),
      decision_percent(fail$power_at_planned_size, 0),
      decision_count(fail$analysed)
    ),
    sprintf(
      "- **One block alone:** inside a single block, only gains of about %s marks or more would be detected reliably.",
      design_number(fail$detectable_in_one_block)
    ),
    "",
    "## Sharing and tutorial groups",
    "",
    pca_markdown_table(
      data.frame(
        Situation = ifelse(
          adj$kind == "sharing",
          sprintf(
            "Students randomised, %.0f%% of the later group use the material",
            100 * adj$value
          ),
          sprintf("Tutorial groups of %.0f randomised, similarity %.2f", s$cluster_size, adj$value)
        ),
        `Students with a mark` = decision_count(adj$analysed),
        `To randomise` = decision_count(adj$randomised),
        `Power if the plan is not changed` = decision_percent(adj$power_if_ignored, 0),
        check.names = FALSE
      )
    ),
    "",
    sprintf(
      "Randomising whole tutorial groups reduces sharing, but students in one group have similar results, so each adds less information. At a similarity (intraclass correlation) of 0.05 it needs %s students, against %s when a fifth of the later group use the material. Randomise students unless sharing is expected to be widespread.",
      decision_count(f$groups05$randomised),
      decision_count(f$shared20$randomised)
    ),
    "",
    figure("sharing_and_groups", "Effect of sharing and group randomisation"),
    "",
    "## Simulated check (every outcome is SIMULATED)",
    "",
    sprintf(
      "%s simulated trials per row, each with %s students. Marks were drawn from the synthetic records and the gain was added by the program.",
      decision_count(s$simulation_trials),
      decision_count(k$analysed)
    ),
    "",
    pca_markdown_table(design_simulation_rows(sim)),
    "",
    sprintf(
      "- With no real effect, false alarms stayed at or below %s, within the limit set in advance.",
      decision_percent(max(sim$rejected[sim$scenario == "no_effect"]))
    ),
    sprintf(
      "- With a real gain, simulated and calculated power differed by at most %s points, so the formulas hold for these marks.",
      design_number(
        100 * max(abs(sim$rejected - sim$formula_power)[sim$scenario == "planned_effect"])
      )
    ),
    sprintf(
      "- Uneven dropout is the most serious threat. When failing students left the later group more often, the average ANCOVA estimate fell from %s to %s marks, although total dropout was the same.",
      design_number(pick("planned_effect", "mean_estimate", "ancova")),
      design_number(pick("uneven_dropout", "mean_estimate", "ancova"))
    ),
    "",
    "## Example analysis (SIMULATED, not a finding)",
    "",
    sprintf(
      "One simulated trial with a built-in gain of %.0f marks: %s of %s students had a mark. ANCOVA estimate %s marks (95%% interval %s to %s). With robust standard errors the interval is %s to %s. The failure-rate difference is %s points (%s to %s). This only shows that the planned analysis runs.",
      k$effect,
      decision_count(e$analysed),
      decision_count(k$randomised),
      design_number(e$chosen$estimate),
      design_number(e$chosen$low),
      design_number(e$chosen$high),
      design_number(e$robust[["low"]]),
      design_number(e$robust[["high"]]),
      design_number(100 * e$failing[[1]]),
      design_number(100 * e$failing[[2]]),
      design_number(100 * e$failing[[3]])
    ),
    "",
    "## What gain would make the alerts worth it?",
    "",
    design_link_sentence(f),
    "",
    sprintf(
      "At %s marks, %s of the alerted failing students would pass.",
      design_number(f$usual$gain_needed),
      decision_percent(f$usual$share_now_passing, 0)
    ),
    "",
    figure("gain_needed", "Gain needed for the alert policy"),
    "",
    "This uses the invented Phase 9 costs and the same gain for everyone. It does not change any Phase 9 result.",
    "",
    "## Limits",
    "",
    "- Synthetic records may not match any real course. Real SD and correlation can change every number here.",
    "- The data have one exam mark per student. It is a stand-in for the week 8 exam.",
    "- The planned effect, dropout, consent and sharing rates are assumptions.",
    "- The trial would cover one kind of support at one university.",
    "- Nothing here shows that practice tests help. That is what the trial would find out.",
    "",
    "## References",
    "",
    "- Borm, G. F., Fransen, J., & Lemmens, W. A. J. G. (2007). A simple sample size formula for analysis of covariance in randomized clinical trials. *Journal of Clinical Epidemiology, 60*(12), 1234-1238.",
    "- Hopewell, S., et al. (2025). CONSORT 2025 statement: updated guideline for reporting randomised trials. *BMJ, 389*, e081123.",
    "- Kraft, M. A. (2020). Interpreting effect sizes of education interventions. *Educational Researcher, 49*(4), 241-253.",
    "- Yang, C., Luo, L., Vadillo, M. A., Yu, R., & Shanks, D. R. (2021). Testing (quizzing) boosts classroom learning: A systematic and meta-analytic review. *Psychological Bulletin, 147*(4), 399-435. https://doi.org/10.1037/bul0000309"
  )
  writeLines(
    enc2utf8(lines),
    file.path(root, "reports/experiment_design_report.md"),
    useBytes = TRUE
  )
}

design_write_trial <- function(result, config, root) {
  s <- config$settings
  k <- result$chosen
  f <- design_facts(result, s)
  fail <- result$failures
  lines <- c(
    "# Trial protocol: weekly practice tests with feedback",
    "",
    "**PROPOSAL. No trial has been run**, no ethics approval has been requested and no student has taken part. Sample sizes come from synthetic records and must be recalculated with real exam data.",
    "",
    "## Question",
    "",
    "Do weekly practice tests with feedback, added to usual support, raise undergraduate exam marks compared with usual support alone?",
    "",
    "## Design",
    "",
    "Two equal groups, students randomised inside blocks of previous exam score, phased rollout. Everyone gets the practice tests by the end of the semester.",
    "",
    "![Trial plan](../outputs/experiment/figures/trial_plan.png)",
    "",
    pca_markdown_table(
      data.frame(
        When = c("Week 0", "Weeks 1-7", "Week 8", "Weeks 9-14", "Final exam"),
        `Support first` = c(
          "Consent, previous score, randomise", "Usual support + weekly practice test", "Main exam",
          "Practice tests continue", "Recorded"
        ),
        `Support later` = c(
          "Consent, previous score, randomise", "Usual support", "Main exam",
          "Practice tests start", "Recorded"
        ),
        check.names = FALSE
      )
    ),
    "",
    "The main comparison is in week 8 because after that both groups have support. The final exam can only compare early with late support.",
    "",
    "## Eligibility",
    "",
    "- Included: undergraduates on the chosen course, aged 18 or over, with a previous exam score, who give written consent.",
    "- Not included: students who will not sit the week 8 exam.",
    "- Students with approved exam adjustments are included, and the adjustments stay the same in both groups.",
    "",
    "## Support and comparison",
    "",
    "- Support: one short practice test each week for seven weeks, with correct answers and feedback within two days.",
    "- Comparison: the tutoring, materials and office hours the course normally offers. Nothing is taken away.",
    "- Use is recorded: tests started and finished, in both groups.",
    "",
    "## Randomisation",
    "",
    sprintf(
      "- Three blocks by previous score: low, middle and high thirds of the enrolled students (%s and %s in the planning records).",
      design_number(result$planning$cuts[1]),
      design_number(result$planning$cuts[2])
    ),
    "- 1:1 inside each block, in small sets of random size 4 or 6, using `design_randomise()` in `R/12_experimental_design.R`.",
    "- A person outside the teaching team creates the list with a new secret seed. Staff see a student's group only after consent and the previous score are recorded.",
    "- Students and tutors will know the group. Exam markers must not.",
    "- `outputs/experiment/example_allocation_SIMULATED.csv` shows the format. It must not be used for a real trial.",
    "",
    "## Outcomes",
    "",
    "- **Primary outcome:** mark (0 to 100) in the week 8 exam. Same exam and time for both groups.",
    "- Secondary outcomes: failing that exam (below 50), practice tests finished, attendance, and self-rated stress.",
    "- Final exam mark: descriptive only.",
    "",
    "## Number of students",
    "",
    sprintf(
      "Randomise %s students (%s per group), so invite about %s if %.0f%% consent. After %.0f%% dropout at least %s marks are expected. This gives %.0f%% power for a gain of %.0f marks at the 5%% level, with an SD of %s after adjusting for block and previous score.",
      decision_count(k$randomised),
      decision_count(k$randomised / 2),
      decision_count(k$invited),
      100 * s$consent_share,
      100 * s$dropout_share,
      decision_count(k$analysed),
      100 * k$power,
      k$effect,
      design_number(k$residual_sd)
    ),
    "",
    sprintf(
      "If about a fifth of the later group are expected to use the material early, randomise %s instead. The study is too small to settle failure rates, which would need %s marks.",
      decision_count(f$shared20$randomised),
      decision_count(fail$analysed)
    ),
    "",
    "## Analysis",
    "",
    "1. Main analysis: ANCOVA with mark = group + block + previous score. Report the difference in marks with its 95% interval. Every student counts in the group they were randomised to, whether or not they used the support.",
    "2. Checks: the same model with robust (HC3) standard errors, the blocked ANOVA without the previous score, and the group x block interaction. The interaction is exploratory.",
    "3. Failing: difference in failure rates, tested with a Mantel-Haenszel test across blocks. Secondary p-values use the Holm correction.",
    "4. No interim look at the main outcome.",
    "",
    "What the result will mean, fixed now:",
    "",
    pca_markdown_table(
      data.frame(
        `95% interval for the gain` = c(
          "Entirely above 0",
          sprintf("Includes 0, and stays below %.0f marks", k$effect),
          sprintf("Includes 0 and %.0f marks", k$effect),
          "Entirely below 0"
        ),
        Conclusion = c(
          "Support raises marks", "A gain worth having is unlikely", "Not settled",
          "Support lowers marks; stop the rollout"
        ),
        check.names = FALSE
      )
    ),
    "",
    sprintf(
      "Before linking support to the Phase 9 alert rule, compare the gain with %s marks (needed to beat no alerts) and %s marks (needed to beat the 50%% cut-off). Both use invented costs.",
      design_number(f$none$gain_needed),
      design_number(f$usual$gain_needed)
    ),
    "",
    "## Dropout and missing marks",
    "",
    "- Record who leaves, when, and why, by group and block. Offer a second exam date to everyone who misses the first.",
    "- The main analysis uses all students with a mark. It is repeated with multiple imputation from the previous score, group and block.",
    "- Then lower the missing marks in one group step by step and report how large the shift must be to change the conclusion.",
    "- Simulation shows that uneven dropout is the most serious threat, even at 15% in total.",
    "",
    "## Sharing between groups",
    "",
    "- Give access through personal logins, change questions between weeks, and ask students not to share before week 8.",
    "- Measure sharing with system logs and a short question in week 8.",
    "- Randomise whole tutorial groups only if sharing cannot be controlled. That needs more students and a mixed model.",
    "",
    "## Ethics and safety",
    "",
    "- Ethics approval, informed consent and the right to leave without any effect on grades.",
    "- The week 8 exam must not decide grades or progression, because only one group has had the practice tests by then.",
    "- Group allocation is never used in grading. Usual help is never refused, and a member of staff contacts any student in serious difficulty, in either group.",
    "- Store only the data needed, with codes instead of names. The previous score and stress answers are confidential.",
    "- Everyone gets the practice tests from week 9.",
    "",
    "## Reporting",
    "",
    "Register the plan before the first student is invited. Report with the CONSORT 2025 checklist and flow diagram, whatever the result.",
    "",
    "## The university must decide",
    "",
    "- Course, dates, exam and person responsible.",
    "- SD, correlation and dropout from its own past exams, then a new sample size.",
    "- Smallest gain worth paying for, and real costs.",
    "- Ethics committee, data protection and consent forms."
  )
  writeLines(enc2utf8(lines), file.path(root, "reports/trial_protocol.md"), useBytes = TRUE)
}
