# Figures and proposal report for the time-series half of Phase 10. All numbers come from the
# computed tables.
TS_CAPTION <- "SIMULATED weekly panel with invented settings. These are not real students or project records."
ts_number <- function(x, digits = 2) pca_number(x, digits)
ts_percent <- function(x) decision_percent(x, 0)

# ---- Figures ----------------------------------------------------------------------------------
ts_demand_figure <- function(result, s) {
  z <- result$demand$weeks
  mark <- z[z$event != "none", ]
  names3 <- c("Forecast from earlier semesters", "Flat average")
  top <- max(z$actual, z$forecast)
  d <- rbind(
    data.frame(week = z$week, hours = z$forecast, name = names3[1]),
    data.frame(week = z$week, hours = z$flat, name = names3[2])
  )
  d$name <- factor(d$name, names3)
  ggplot2::ggplot(d, ggplot2::aes(week, hours)) +
    ggplot2::geom_line(ggplot2::aes(colour = name, linetype = name), linewidth = .9) +
    ggplot2::geom_point(
      data = z,
      ggplot2::aes(week, actual, shape = sprintf("Semester %d, simulated", s$semesters)),
      size = 2.6,
      colour = PCA_INK
    ) +
    ggplot2::geom_text(
      data = mark,
      ggplot2::aes(week, top + .9, label = event),
      size = 2.9,
      colour = PCA_MUTED
    ) +
    ggplot2::scale_colour_manual(
      values = stats::setNames(c(PCA_BLUE, PCA_MUTED), names3),
      name = NULL
    ) + ggplot2::scale_linetype_manual(values = stats::setNames(c(1, 2), names3), name = NULL) +
    ggplot2::scale_shape_manual(values = 16, name = NULL) +
    # Without a fixed order the two legends can change places from run to run.
    ggplot2::guides(
      colour = ggplot2::guide_legend(order = 1), linetype = ggplot2::guide_legend(order = 1),
      shape = ggplot2::guide_legend(order = 2)
    ) +
    ggplot2::scale_x_continuous(breaks = seq_len(s$weeks)) +
    ggplot2::scale_y_continuous(limits = c(0, NA), expand = ggplot2::expansion(mult = c(0, .06))) +
    ggplot2::labs(
      title = "Calendar weeks explain the peaks and dips",
      subtitle = "Average weekly study hours. The forecast never uses the last semester.",
      x = "Week of semester",
      y = "Hours per student",
      caption = TS_CAPTION
    ) + pca_theme()
}

ts_warning_figure <- function(result, s) {
  z <- result$repeats
  names2 <- c(
    weekly = "Previous score + weekly records so far",
    previous_only = "Previous score only"
  )
  lines <- z[z$version %in% names(names2), ]
  lines$name <- factor(names2[lines$version], names2)
  wrong <- z[z$version == "wrong_future", ]
  ggplot2::ggplot(lines, ggplot2::aes(week, auc, colour = name)) +
    ggplot2::geom_line(linewidth = .9) + ggplot2::geom_point(ggplot2::aes(shape = name), size = 2.4) +
    ggplot2::geom_point(
      data = wrong,
      ggplot2::aes(week, auc),
      inherit.aes = FALSE,
      shape = 4,
      size = 3,
      stroke = 1.1,
      colour = PCA_RED
    ) +
    ggplot2::geom_text(
      data = wrong,
      ggplot2::aes(week, auc, label = "Wrong: week 4 model that\nalso uses later weeks"),
      inherit.aes = FALSE,
      hjust = 0,
      vjust = 0,
      nudge_x = -.1,
      nudge_y = .008,
      size = 3.1,
      lineheight = .95,
      colour = PCA_INK
    ) +
    ggplot2::scale_colour_manual(
      values = stats::setNames(c(PCA_BLUE, PCA_ORANGE), names2),
      name = NULL
    ) + ggplot2::scale_shape_manual(values = stats::setNames(c(16, 17), names2), name = NULL) +
    ggplot2::scale_x_continuous(breaks = s$landmark_weeks) +
    ggplot2::scale_y_continuous(limits = c(.6, .8), breaks = seq(.6, .8, .05)) +
    ggplot2::labs(
      title = "Weekly records add a little to the previous score",
      subtitle = sprintf(
        "Average AUC in later semesters over %d simulated panels. 0.5 is guessing; the axis starts at 0.6.",
        z$panels[1]
      ),
      x = "Week of the prediction",
      y = "AUC",
      caption = TS_CAPTION
    ) + pca_theme()
}

ts_flag_figure <- function(result, s) {
  z <- result$detection[result$detection$rule == "strict", ]
  at <- c(0, s$detection_declines)
  labels <- c(
    "No fall (false alarms)",
    sprintf(
      "Falls %s h every week",
      format(s$detection_declines, drop0trailing = TRUE, trim = TRUE)
    )
  )
  z$name <- factor(labels[match(z$decline, at)], labels)
  z$panel <- factor(
    sprintf("Weekly ups and downs: SD %g h", z$noise_sd),
    sprintf("Weekly ups and downs: SD %g h", s$detection_noise_sd)
  )
  ggplot2::ggplot(z, ggplot2::aes(week, 100 * flagged, colour = name, linetype = name)) +
    ggplot2::geom_vline(
      xintercept = s$midterm_week,
      colour = PCA_MUTED,
      linewidth = .4,
      linetype = 3
    ) + ggplot2::geom_line(linewidth = .9) + ggplot2::facet_wrap(~panel) +
    ggplot2::geom_text(
      data = data.frame(panel = factor(levels(z$panel)[3], levels(z$panel))),
      ggplot2::aes(s$midterm_week - .25, 95, label = "mid-term"),
      inherit.aes = FALSE,
      hjust = 1,
      size = 2.9,
      colour = PCA_MUTED
    ) +
    ggplot2::scale_colour_manual(
      values = stats::setNames(c(PCA_MUTED, "#7db3f2", PCA_BLUE, "#0d3c78"), labels),
      name = NULL
    ) + ggplot2::scale_linetype_manual(values = stats::setNames(c(2, 1, 1, 1), labels), name = NULL) +
    ggplot2::scale_x_continuous(breaks = seq(4, 14, 2)) +
    ggplot2::scale_y_continuous(labels = function(v) paste0(v, "%"), limits = c(0, 100)) +
    ggplot2::labs(
      title = "Before the mid-term, only large falls in study time are easy to see",
      subtitle = "Students flagged by the end of each week, best case. False alarms are limited to 10% over the semester.",
      x = "Week of semester",
      y = "Students flagged",
      caption = TS_CAPTION
    ) + pca_theme()
}

ts_write_figures <- function(result, s, out) {
  pca_save_figure(ts_demand_figure(result, s), "demand_forecast", out, 8, 4.4)
  pca_save_figure(ts_warning_figure(result, s), "early_warning_by_week", out, 8, 4.4)
  pca_save_figure(ts_flag_figure(result, s), "trend_flags", out, 9, 4.2)
}

# ---- Text -------------------------------------------------------------------------------------
ts_flag_share <- function(result, rule, decline, noise_sd, week) {
  d <- result$detection
  d$flagged[d$rule == rule & d$decline == decline & d$noise_sd == noise_sd & d$week == week]
}

ts_flag_sentence <- function(result) {
  sprintf(
    "In the best case, with weekly ups and downs of 2 hours (SD), a careful rule flags %s of students who lose 0.5 hours every week, and %s of those who lose 1 hour every week, by the end of week 7.",
    ts_percent(ts_flag_share(result, "strict", .5, 2, 7)),
    ts_percent(ts_flag_share(result, "strict", 1, 2, 7))
  )
}

ts_false_alarm_sentence <- function(result) {
  sprintf(
    "A 5%% test repeated every week wrongly flags %s of students with no fall by week 14.",
    ts_percent(ts_flag_share(result, "single", 0, 2, 14))
  )
}

ts_schema_rows <- function(schema) {
  data.frame(
    Table = schema$table,
    Field = schema$field,
    Known = schema$known_when,
    `Empty allowed` = ifelse(schema$required == "yes", "no", "yes"),
    Meaning = schema$meaning,
    check.names = FALSE
  )
}

ts_write_report <- function(result, config, root) {
  s <- config$settings
  r <- result$recovery
  mixed <- r[r$model == "mixed", ]
  plain <- r[r$model == "ordinary", ]
  e <- result$demand$errors
  w <- result$warning
  a <- result$repeats
  k <- result$components
  l <- result$leaving
  n <- result$needed
  src <- result$source
  auc <- function(d, version, week, column = "auc") {
    d[[column]][d$version == version & d$week == week]
  }
  figure <- function(name, alt) sprintf("![%s](../outputs/timeseries/figures/%s.png)", alt, name)
  shown <- c(2, 4, 7, 10, 13)
  f <- function(rule, decline, sd, week) {
    ts_percent(vapply(sd, function(v) ts_flag_share(result, rule, decline, v, week), 0))
  }
  gains <- a$gain[a$version == "weekly"]
  interval <- function(low, high, digits) {
    ifelse(is.na(low), "-", sprintf("%s to %s", ts_number(low, digits), ts_number(high, digits)))
  }
  lines <- c(
    "# Time-series proposal (Task 9)",
    "",
    "**No time series can be computed from the project data.** This report plans the weekly data that would be needed and shows the methods on a **SIMULATED** panel with invented settings. No simulated number describes real students or the project records.",
    "",
    "## Result",
    "",
    sprintf(
      "- The project data have %s rows for %s different students: one record each. No column holds a date, week or semester.",
      decision_count(src$rows),
      decision_count(src$students)
    ),
    "- `exam_preparation_days` is a length of time, not a point in time. Sorting by it compares different students; it does not follow anyone over time.",
    "- The plan below needs four small tables: students, calendar, weekly and outcomes.",
    paste0(
      "- A warning before the mid-term works only for large, steady falls. ",
      ts_flag_sentence(result)
    ),
    sprintf(
      "- In the simulation, weekly records raise the AUC by about %s to %s over the previous score alone. This size comes from the invented settings.",
      ts_number(min(gains)),
      ts_number(max(gains))
    ),
    "",
    "## Data to collect",
    "",
    pca_markdown_table(ts_schema_rows(config$schema)),
    "",
    "Rules:",
    "",
    "- Record each week when it ends. Never fill in past weeks from memory at the end of the semester.",
    "- Leave a missing report empty. Never turn it into 0: a student who forgot to report is not a student who did not study.",
    "- Record the date of each entry, so that a model for week 4 can only see what was known in week 4.",
    "- Keep the calendar with deadlines, revision weeks and holidays. Without it, a holiday looks like a falling trend.",
    "- Store codes, not names, and only for students who gave consent. Students can leave the study without giving a reason. Ethics approval is needed first.",
    "- `ts_validate()` in `R/13_timeseries_proposal.R` checks all of these tables: types, ranges, one record per student and week, links, time order, and no records after withdrawal.",
    "",
    "## Which method answers which question",
    "",
    pca_markdown_table(
      data.frame(
        Question = c(
          "Do study hours climb or decay?", "Do later semesters differ?", "Which weeks peak?",
          "Who may not pass, week by week?", "Who may leave?", "Is this one student falling?"
        ),
        Method = c(
          "Mixed model: own level and trend per student, linked weekly errors",
          "Change per semester in the same model",
          "Regression on calendar weeks, forecast for the next semester",
          "One logistic model per week, using only earlier weeks",
          "Weekly logistic model with last week's hours",
          "Slope test with a limit for the whole semester"
        ),
        `Compare with` = c(
          "Ordinary regression", "No change", "Flat average", "Previous score alone",
          "Same risk for everyone", "5% test every week"
        ),
        check.names = FALSE
      )
    ),
    "",
    "Classical seasonal models (for example ARIMA) need one long series. Here there are many short series of 14 weeks, so mixed models fit better. \"Seasonal\" means the academic calendar here.",
    "",
    "## SIMULATED demonstration",
    "",
    sprintf(
      "%d semesters of %d weeks with %d new students each: %s weekly records. The settings were fixed before anything was run.",
      s$semesters,
      s$weeks,
      s$students_per_semester,
      decision_count(result$weekly_rows)
    ),
    "",
    "### 1. Trend",
    "",
    "The mixed model gets back the values that were put in:",
    "",
    pca_markdown_table(
      data.frame(
        Quantity = k$quantity,
        `Put in` = ts_number(k$truth),
        Estimate = ts_number(k$estimate),
        `95% interval` = interval(k$low, k$high, 2),
        check.names = FALSE
      )
    ),
    "",
    sprintf(
      "On %d fresh panels of %d students, its 95%% intervals contained the true weekly trend %s of the time. The accepted range was %s to %s, so it %s. %s",
      mixed$repeats,
      mixed$students,
      decision_percent(mixed$coverage),
      ts_percent(s$coverage_limits[1]),
      ts_percent(s$coverage_limits[2]),
      if (mixed$accepted) "passes" else "**fails**",
      if (mixed$failed_fits) {
        sprintf(
          "%d of the %d fits did not converge and %s left out.",
          mixed$failed_fits,
          mixed$repeats,
          if (mixed$failed_fits == 1) "is" else "are"
        )
      } else {
        "All fits converged."
      }
    ),
    sprintf(
      "Ordinary regression reached only %s. Its average estimate was %s instead of %s, mainly because students with few hours leave, which lifts the average of those who stay.",
      decision_percent(plain$coverage),
      ts_number(plain$mean_estimate, 3),
      ts_number(plain$truth, 3)
    ),
    "",
    "### 2. Calendar pattern and demand",
    "",
    figure("demand_forecast", "Forecast and simulated weekly study hours in the last semester"),
    "",
    sprintf(
      "The calendar model missed the last semester by %s hours per week on average; a flat average missed it by %s. The flat average is an easy opponent, and the simulated calendar effects are the same every semester. Real ones change.",
      ts_number(e$mean_absolute_error[1]),
      ts_number(e$mean_absolute_error[2])
    ),
    "",
    "### 3. Early warning by week",
    "",
    figure("early_warning_by_week", "AUC by week of prediction"),
    "",
    "The event is failing the exam or leaving later. Models are fitted on semesters 1 to 4 and tested on semesters 5 and 6.",
    "",
    pca_markdown_table(
      data.frame(
        Week = shown,
        Students = vapply(shown, function(i) auc(w, "weekly", i, "test_students"), 0),
        `Previous score only` = ts_number(
          vapply(shown, function(i) auc(w, "previous_only", i), 0),
          3
        ),
        `With weekly records` = ts_number(vapply(shown, function(i) auc(w, "weekly", i), 0), 3),
        `Average gain, 200 panels` = ts_number(
          vapply(shown, function(i) auc(a, "weekly", i, "gain"), 0),
          3
        ),
        `SD of the gain` = ts_number(
          vapply(shown, function(i) auc(a, "weekly", i, "gain_sd"), 0),
          3
        ),
        check.names = FALSE
      )
    ),
    "",
    "- The gain changes a lot from panel to panel, so the difference between two weeks in one panel means little. The check with 200 panels was added after the first results were seen; it is not in the frozen protocol.",
    "- Both lines rise partly because the group changes: students who leave drop out of it.",
    sprintf(
      "- Using weeks that have not happened yet gives a better-looking result for week 4: %s instead of %s on average (%s instead of %s in the main panel). This is the mistake to avoid.",
      ts_number(auc(a, "wrong_future", 4), 3),
      ts_number(auc(a, "weekly", 4), 3),
      ts_number(auc(w, "wrong_future", 4), 3),
      ts_number(auc(w, "weekly", 4), 3)
    ),
    "- How early real failures can be seen depends on real data. The link between hours and marks was invented here.",
    "",
    "### 4. Leaving",
    "",
    sprintf(
      "%s student-weeks, %d students who left. The model gets back the values that were put in.",
      decision_count(l$student_weeks[1]),
      l$left[1]
    ),
    "",
    pca_markdown_table(
      data.frame(
        Quantity = l$term,
        `Put in` = ts_number(l$truth),
        Estimate = ts_number(l$estimate),
        `95% interval` = interval(l$low, l$high, 2),
        check.names = FALSE
      )
    ),
    "",
    "### 5. One student's falling trend",
    "",
    figure("trend_flags", "Share of students flagged by week"),
    "",
    "Students flagged by the end of week 7, with false alarms limited to 10% over the semester:",
    "",
    pca_markdown_table(
      data.frame(
        `Weekly ups and downs (SD)` = paste(s$detection_noise_sd, "h"),
        `Loses 0.25 h a week` = f("strict", .25, s$detection_noise_sd, 7),
        `Loses 0.5 h a week` = f("strict", .5, s$detection_noise_sd, 7),
        `Loses 1 h a week` = f("strict", 1, s$detection_noise_sd, 7),
        check.names = FALSE
      )
    ),
    "",
    paste0("- ", ts_false_alarm_sentence(result), " A limit for the whole semester is needed."),
    "- This is a best case: the noise is known, calendar effects are removed and the fall starts in week 1. Real flags would come later. Week 7 is one week before the mid-term.",
    "- Use a flag to start a talk with the student, never as a decision.",
    "",
    "### 6. Students needed for the average trend",
    "",
    pca_markdown_table(
      data.frame(
        `Margin (hours per week, 95%)` = paste("within", ts_number(n$margin)),
        Students = decision_count(n$students),
        check.names = FALSE
      )
    ),
    "",
    "These are students with complete records and assume the invented spread. An early-warning model needs more: it depends on how many students fail or leave.",
    "",
    "## How to start",
    "",
    "1. Get ethics approval and consent, and agree on the calendar.",
    "2. Pilot one course for one semester. Check how many reports are missing and how large the weekly ups and downs are.",
    "3. Replace the invented settings with the pilot values and recalculate sections 5 and 6.",
    "4. Collect at least two more semesters: fit on earlier ones, test on the latest.",
    "5. Compare every weekly model with the previous score alone. Use it only if it is clearly better.",
    "",
    "A public dataset could be used for practice: the Open University Learning Analytics dataset has 32,593 students in 22 course runs, with records of clicks in the online learning system (CC-BY 4.0). Check its time resolution first; the full paper could not be opened here.",
    "",
    "## Limits",
    "",
    "- All demonstrations use the same invented process that the models assume. They show that the methods run and what goes wrong, not that they would work on real students.",
    "- Missing reports are random in the simulation. Real students who struggle may report less, which would bias the results.",
    "- A falling trend that comes before a fail does not show that the fall caused it.",
    "- The simulation has no chance differences between semesters. Real semesters differ, so six may be too few to show a slow drift.",
    "",
    "## Files and references",
    "",
    "- Protocol, frozen first: `docs/PHASE10_TIMESERIES_PROTOCOL.md`. Settings and schema: `config/timeseries_settings.csv`, `config/timeseries_weekly_schema.csv`.",
    "- Simulated panel (file names start with SIMULATED), tables and figures: `outputs/timeseries`.",
    "- Kuzilek, J., Hlosta, M., & Zdrahal, Z. (2017). Open University Learning Analytics dataset. Scientific Data, 4, 170171. https://doi.org/10.1038/sdata.2017.171",
    "- Laird, N. M., & Ware, J. H. (1982). Random-effects models for longitudinal data. Biometrics, 38(4), 963-974. https://doi.org/10.2307/2529876",
    "- van Houwelingen, H. C. (2007). Dynamic prediction by landmarking in event history analysis. Scandinavian Journal of Statistics, 34(1), 70-85. https://doi.org/10.1111/j.1467-9469.2006.00529.x"
  )
  writeLines(enc2utf8(lines), file.path(root, "reports/timeseries_proposal.md"), useBytes = TRUE)
}
