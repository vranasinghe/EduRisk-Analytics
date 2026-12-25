# Charts drawn by the app. Same colours as the report figures.
APP_INK <- "#191919"
APP_MUTED <- "#5c5c5c"
APP_BLUE <- "#257de0"
APP_ORANGE <- "#f47230"
APP_GREY <- "#8a8a8a"

APP_NARROW <- 15 # Letters in a line of a chart label on a phone.

APP_MEASURES <- c(
  "Mean difference (outcome units)" = "Difference in averages",
  "Failure risk difference (probability)" = "Difference in share failing",
  "Cramer V (uncorrected)" = "Cram\u00e9r's V (0 to 1)",
  "Partial eta squared" = "Partial eta squared (0 to 1)"
)

app_theme <- function() {
  ggplot2::theme_minimal(base_size = 13) +
    ggplot2::theme(
      text = ggplot2::element_text(colour = APP_INK),
      axis.text = ggplot2::element_text(colour = APP_MUTED),
      axis.title = ggplot2::element_text(colour = APP_MUTED, size = 12),
      panel.grid.minor = ggplot2::element_blank(),
      panel.grid.major = ggplot2::element_line(colour = "#e6e6e6", linewidth = .3),
      plot.margin = ggplot2::margin(8, 14, 6, 6),
      legend.location = "plot",
      legend.box = "vertical",
      legend.box.just = "left",
      legend.position = "top",
      legend.justification = "left",
      legend.title = ggplot2::element_blank()
    )
}

app_percent_axis <- function(x) paste0(round(100 * x), "%")

# Marks by pass and fail. `data` needs exam_score and pass_status.
app_plot_marks <- function(data) {
  breaks <- seq(0, 100, 2.5)
  z <- do.call(rbind, lapply(c("Fail", "Pass"), function(k) {
    data.frame(
      result = k,
      mid = breaks[-1] - 1.25,
      n = as.integer(
        table(
          cut(data$exam_score[data$pass_status == k], breaks, right = FALSE, include.lowest = TRUE)
        )
      )
    )
  }))
  ggplot2::ggplot(z, ggplot2::aes(mid, n, fill = result)) + ggplot2::geom_col(width = 2.1) +
    ggplot2::scale_fill_manual(values = c(Fail = APP_ORANGE, Pass = APP_BLUE)) +
    ggplot2::scale_x_continuous(breaks = seq(0, 100, 20)) + ggplot2::scale_y_continuous(
    expand = ggplot2::expansion(c(0, .05)),
    labels = function(v) format(v, big.mark = ",")
  ) + ggplot2::labs(x = "Exam mark", y = "Students") + app_theme() +
    ggplot2::theme(panel.grid.major.x = ggplot2::element_blank())
}

# Share failing or average mark in each group with its interval. The dashed line is the value in all
# records.
app_plot_groups <- function(groups, overall, measure = "failed") {
  groups$group <- factor(groups$group, rev(groups$group))
  marks <- measure == "mark"
  if (marks) {
    groups$low <- groups$mark_low
    groups$high <- ifelse(is.na(groups$mark_high), groups$mean_mark, groups$mark_high)
  }
  groups$share <- if (marks) groups$mean_mark else groups$failed / groups$n
  groups$shown <- sprintf(if (marks) "%.1f" else "%.1f%%", if (marks) groups$share else 100 * groups$share)
  ggplot2::ggplot(groups, ggplot2::aes(share, group)) +
    ggplot2::geom_vline(xintercept = overall, linetype = "dashed", colour = APP_GREY) +
    ggplot2::geom_linerange(
      ggplot2::aes(xmin = low, xmax = high), colour = APP_BLUE, linewidth = 1, na.rm = TRUE
    ) +
    ggplot2::geom_point(colour = APP_BLUE, size = 3.4) +
    ggplot2::geom_label(
      ggplot2::aes(x = high, label = shown),
      hjust = -.08,
      size = 4,
      colour = APP_INK,
      fill = "white",
      linewidth = 0
    ) +
    ggplot2::scale_x_continuous(
      labels = if (marks) ggplot2::waiver() else app_percent_axis,
      limits = c(0, NA),
      expand = ggplot2::expansion(c(0, .3))
    ) + ggplot2::labs(x = if (marks) "Average exam mark" else "Share failing", y = NULL) + app_theme() +
    ggplot2::theme(panel.grid.major.y = ggplot2::element_blank())
}

# Correlation of each numeric input with the exam mark.
app_plot_links <- function(links) {
  links$label <- factor(links$label, rev(links$label))
  ggplot2::ggplot(links, ggplot2::aes(r, label)) +
    ggplot2::geom_col(fill = APP_BLUE, width = .6) +
    ggplot2::geom_vline(xintercept = 0, colour = APP_MUTED, linewidth = .4) +
    ggplot2::geom_text(
      ggplot2::aes(x = pmax(r, 0), label = app_num(r, 2)),
      hjust = -.2, size = 3.8, colour = APP_INK
    ) +
    ggplot2::scale_x_continuous(expand = ggplot2::expansion(c(.05, .55))) +
    ggplot2::labs(x = "Correlation", y = NULL) + app_theme() +
    ggplot2::theme(panel.grid.major.y = ggplot2::element_blank())
}

# Height in pixels: a fixed part, a row for each test and a title for each measure.
app_effects_height <- function(tests, narrow = FALSE) {
  110 + (if (narrow) 104 else 58) * nrow(tests) + 45 * length(unique(tests$effect_label))
}

# Size of each tested difference with its 95% interval, one panel for each measure. A narrow chart
# breaks its labels into more lines.
app_plot_effects <- function(tests, narrow = FALSE) {
  z <- tests[rev(seq_len(nrow(tests))), ]
  text <- paste0(z$outcome, ". ", z$topic)
  z$row <- factor(seq_len(nrow(z)))
  z$measure <- APP_MEASURES[z$effect_label]
  z$result <- ifelse(z$clear, "Clear difference", "No clear difference")
  ggplot2::ggplot(z, ggplot2::aes(effect, row, colour = result)) +
    ggplot2::geom_vline(xintercept = 0, colour = APP_GREY, linewidth = .5) +
    ggplot2::geom_linerange(ggplot2::aes(xmin = low, xmax = high), linewidth = 1, na.rm = TRUE) +
    ggplot2::geom_point(ggplot2::aes(shape = result), size = 3) +
    ggplot2::facet_wrap(
      ~measure, ncol = 1, scales = "free", space = "free_y",
      labeller = ggplot2::label_wrap_gen(if (narrow) APP_NARROW else 40)
    ) +
    ggplot2::scale_y_discrete(labels = stats::setNames(
      vapply(strwrap(text, if (narrow) APP_NARROW else 34, simplify = FALSE), paste, "", collapse = "\n"), levels(z$row)
    )) +
    ggplot2::scale_colour_manual(
      values = c("Clear difference" = APP_BLUE, "No clear difference" = APP_MUTED)
    ) +
    ggplot2::scale_x_continuous(n.breaks = if (narrow) 3 else 5) +
    ggplot2::scale_shape_manual(values = c("Clear difference" = 16, "No clear difference" = 1)) +
    ggplot2::labs(x = "Size with 95% interval", y = NULL) + app_theme() +
    ggplot2::theme(
      strip.text = ggplot2::element_text(hjust = 0, face = "bold")
    )
}

app_plot_roc <- function(curves) {
  ggplot2::ggplot(curves, ggplot2::aes(fpr, tpr)) +
    ggplot2::geom_abline(linetype = "dashed", colour = APP_GREY) +
    ggplot2::geom_step(colour = APP_BLUE, linewidth = .9) +
    ggplot2::scale_x_continuous(labels = app_percent_axis) +
    ggplot2::scale_y_continuous(labels = app_percent_axis) + ggplot2::coord_equal() +
    ggplot2::labs(x = "Passing students alerted", y = "Failing students found") +
    app_theme()
}

app_plot_pr <- function(curves, prevalence) {
  ggplot2::ggplot(curves[curves$recall > .01, ], ggplot2::aes(recall, precision)) +
    ggplot2::geom_hline(yintercept = prevalence, linetype = "dashed", colour = APP_GREY) +
    ggplot2::geom_line(colour = APP_BLUE, linewidth = .9) +
    ggplot2::scale_x_continuous(labels = app_percent_axis) +
    ggplot2::scale_y_continuous(labels = app_percent_axis, limits = c(0, 1)) +
    ggplot2::coord_equal() +
    ggplot2::labs(x = "Failing students found", y = "Alerts that are right") + app_theme()
}

app_plot_calibration <- function(bins) {
  ggplot2::ggplot(bins, ggplot2::aes(mean_failure_probability, observed_failure)) +
    ggplot2::geom_abline(linetype = "dashed", colour = APP_GREY) +
    ggplot2::geom_linerange(
      ggplot2::aes(ymin = conf_low, ymax = conf_high),
      colour = APP_BLUE,
      linewidth = .9
    ) + ggplot2::geom_point(colour = APP_BLUE, size = 2.8) +
    ggplot2::scale_x_continuous(labels = app_percent_axis, limits = c(0, 1)) +
    ggplot2::scale_y_continuous(labels = app_percent_axis, limits = c(0, 1)) +
    ggplot2::coord_equal() + ggplot2::labs(x = "Estimated risk", y = "Students who failed") +
    app_theme()
}

# Cost for every cut-off, with the chosen rule and the 50% rule marked and the two simple rules as
# dashed lines.
app_plot_costs <- function(curve, costs) {
  pick <- function(k) costs[costs$rule == k, ]
  points <- rbind(pick("chosen"), pick("half"))
  points$name <- c("Your rule", "50% limit")
  points <- points[is.finite(points$cutoff), ]
  lines <- rbind(pick("all"), pick("none"))
  lines$name <- c("Alert everyone", "Alert no one")
  top <- max(curve$cost_per_1000, lines$cost_per_1000)
  ggplot2::ggplot(curve, ggplot2::aes(cutoff, cost_per_1000)) +
    ggplot2::geom_hline(
      data = lines,
      ggplot2::aes(yintercept = cost_per_1000),
      linetype = "dashed",
      colour = APP_GREY
    ) +
    ggplot2::geom_text(
      data = lines,
      ggplot2::aes(x = 0, label = name),
      hjust = 0,
      vjust = -.6,
      size = 4,
      colour = APP_MUTED
    ) + ggplot2::geom_line(colour = APP_BLUE, linewidth = 1) +
    ggplot2::geom_point(data = points, ggplot2::aes(colour = name), size = 4) +
    ggplot2::scale_colour_manual(values = c("Your rule" = APP_ORANGE, "50% limit" = APP_INK)) +
    ggplot2::scale_x_continuous(labels = app_percent_axis, breaks = seq(0, 1, .2), limits = c(0, 1)) +
    ggplot2::scale_y_continuous(
      labels = function(v) format(v, big.mark = ",", scientific = FALSE, trim = TRUE),
      limits = c(0, top * 1.08),
      expand = ggplot2::expansion(c(0, .02))
    ) +
    ggplot2::labs(x = "Alert from this risk", y = "Units per 1,000 students") +
    app_theme()
}

# Failing students found and students alerted at every limit, with the chosen rule and the 50% rule.
app_plot_reach <- function(curve, costs) {
  names <- c(recall = "Failing students found", alert_share = "All students alerted")
  long <- function(z) {
    do.call(rbind, lapply(names(names), function(k) {
      data.frame(cutoff = z$cutoff, share = z[[k]], line = names[[k]])
    }))
  }
  points <- costs[costs$rule %in% c("chosen", "half") & is.finite(costs$cutoff), ]
  marks <- long(points)
  marks$rule <- rep(ifelse(points$rule == "chosen", "Your rule", "50% limit"), 2)
  ggplot2::ggplot(long(curve), ggplot2::aes(cutoff, share, group = line)) +
    ggplot2::geom_line(ggplot2::aes(linetype = line), colour = APP_BLUE, linewidth = 1) +
    ggplot2::geom_point(data = marks, ggplot2::aes(colour = rule), size = 4) +
    ggplot2::scale_colour_manual(values = c("Your rule" = APP_ORANGE, "50% limit" = APP_INK)) +
    ggplot2::scale_linetype_manual(values = stats::setNames(c("solid", "dashed"), names)) +
    ggplot2::scale_x_continuous(labels = app_percent_axis, breaks = seq(0, 1, .2), limits = c(0, 1)) +
    ggplot2::scale_y_continuous(labels = app_percent_axis, limits = c(0, 1)) +
    ggplot2::guides(linetype = ggplot2::guide_legend(ncol = 1, order = 1)) +
    ggplot2::labs(x = "Alert from this risk", y = "Share of students") +
    app_theme()
}
