# Phase 7 figures and report. Every number is read from computed results.
PCA_INK <- "#191919"
PCA_MUTED <- "#666666"
PCA_BLUE <- "#257de0"
PCA_ORANGE <- "#f47230"
PCA_RED <- "#ec4647"

PCA_SET_NAMES <- c(
  primary_11 = "11 original PCA variables",
  wide_17 = "All 17 continuous variables"
)

PCA_KIND_NAMES <- c(regression = "Exam score (RMSE)", classification = "P(Fail) (log-loss)")

PCA_VARIANT_NAMES <- c(
  original = "Original variables",
  pca_2 = "2 components",
  pca_5 = "5 components",
  pca_80 = "80% of variance",
  pca_95 = "95% of variance",
  pca_all = "All components"
)

pca_theme <- function() {
  ggplot2::theme_minimal(base_size = 11) +
    ggplot2::theme(
      text = ggplot2::element_text(colour = PCA_INK),
      axis.text = ggplot2::element_text(colour = PCA_MUTED),
      plot.title.position = "plot",
      plot.caption.position = "plot",
      plot.subtitle = ggplot2::element_text(colour = PCA_MUTED),
      plot.caption = ggplot2::element_text(colour = PCA_MUTED, hjust = 0, size = 8),
      panel.grid.minor = ggplot2::element_blank(),
      panel.grid.major = ggplot2::element_line(colour = "#e6e6e6", linewidth = .3),
      strip.text = ggplot2::element_text(hjust = 0, face = "bold", colour = PCA_INK),
      legend.position = "top",
      legend.justification = "left"
    )
}

pca_save_figure <- function(plot, name, out, width, height) {
  dir <- file.path(out, "figures")
  dir.create(dir, recursive = TRUE, showWarnings = FALSE)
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

# Move label positions apart to a minimum gap, keeping order and staying close to the originals.
pca_spread <- function(y, gap) {
  rank <- order(y)
  steps <- gap * seq_along(y)
  y[rank] <- stats::isoreg(y[rank] - steps)$yf + steps
  y
}

pca_scree_figure <- function(variance, n) {
  d <- variance
  d$set <- factor(PCA_SET_NAMES[d$feature_set], levels = PCA_SET_NAMES)
  p <- stats::ave(d$component, d$feature_set, FUN = max)
  d$threshold_percent <- 100 * d$shuffled_threshold / p
  d$label <- ifelse(d$component <= 2 | d$component == p, sprintf("%.1f%%", d$percent), "")
  ggplot2::ggplot(d, ggplot2::aes(component, percent)) +
    ggplot2::geom_col(width = .6, fill = PCA_BLUE) +
    ggplot2::geom_line(
      ggplot2::aes(y = threshold_percent),
      colour = PCA_MUTED,
      linewidth = .6,
      linetype = "42"
    ) + ggplot2::geom_text(ggplot2::aes(label = label), vjust = -.5, size = 3, colour = PCA_INK) +
    ggplot2::facet_wrap(~set, scales = "free_x") +
    ggplot2::scale_x_continuous(
      breaks = function(l) seq_len(floor(l[2])),
      expand = ggplot2::expansion(add = .3)
    ) + ggplot2::scale_y_continuous(limits = c(0, 18), expand = ggplot2::expansion(c(0, .02))) +
    ggplot2::labs(
      title = "Variance is spread across many components",
      x = "Component",
      y = "Variance explained (%)",
      subtitle = "Bars: share of variance. Dashed line: 95th percentile when columns are shuffled (no real structure).",
      caption = sprintf(
        "Synthetic undergraduates, training partition only (n = %s). Standardized variables.",
        format(n, big.mark = ",")
      )
    ) + pca_theme() + ggplot2::theme(panel.grid.major.x = ggplot2::element_blank())
}

pca_loadings_figure <- function(loadings) {
  d <- loadings[loadings$feature_set == "primary_11" & loadings$component <= 5, ]
  d$variable <- factor(gsub("_", " ", d$variable), levels = rev(gsub("_", " ", unique(d$variable))))
  d$component <- factor(paste0("PC", d$component))
  ggplot2::ggplot(d, ggplot2::aes(component, variable, fill = loading)) +
    ggplot2::geom_tile(colour = "white", linewidth = .8) +
    ggplot2::geom_text(ggplot2::aes(label = pca_number(loading, 2)), size = 3, colour = PCA_INK) +
    ggplot2::scale_fill_gradient2(
      low = PCA_RED,
      mid = "#efefef",
      high = PCA_BLUE,
      midpoint = 0,
      limits = c(-1, 1),
      name = "Loading"
    ) + ggplot2::scale_x_discrete(position = "top") +
    ggplot2::labs(
      title = "Which variables make up each component",
      x = NULL,
      y = NULL,
      caption = "Synthetic undergraduates, training partition only. The overall sign of a component is arbitrary."
    ) + pca_theme() +
    ggplot2::theme(panel.grid = ggplot2::element_blank(), legend.position = "right")
}

pca_biplot_figure <- function(object, training, settings) {
  rows <- p4_seed(settings$plot_sample_seed, function() {
    sample.int(nrow(training), min(settings$plot_sample_n, nrow(training)))
  })
  s <- pca_transform(object, training[rows, ])
  points <- data.frame(
    x = s[, 1],
    y = s[, 2],
    outcome = factor(training$pass_status[rows], levels = c("Pass", "Fail"))
  )
  arrows <- data.frame(
    variable = gsub("_", " ", object$features),
    x = object$rotation[, 1],
    y = object$rotation[, 2]
  )
  shown <- arrows[sqrt(arrows$x^2 + arrows$y^2) >= .20, ]
  stretch <- 5.2
  shown$side <- ifelse(shown$x < 0, -1, 1)
  shown$label_x <- stretch * shown$x + .25 * shown$side
  shown$label_y <- stats::ave(stretch * shown$y, shown$side, FUN = function(y) pca_spread(y, .42))
  ggplot2::ggplot(points, ggplot2::aes(x, y)) +
    ggplot2::geom_point(ggplot2::aes(colour = outcome, shape = outcome), alpha = .35, size = 1) +
    ggplot2::geom_segment(
      data = shown,
      ggplot2::aes(x = 0, y = 0, xend = stretch * x, yend = stretch * y),
      colour = PCA_INK,
      linewidth = .6,
      arrow = ggplot2::arrow(length = ggplot2::unit(.18, "cm"))
    ) +
    ggplot2::geom_label(
      data = shown,
      ggplot2::aes(label_x, label_y, label = variable, hjust = ifelse(side < 0, 1, 0)),
      size = 3,
      colour = PCA_INK,
      fill = "white",
      linewidth = 0,
      label.padding = ggplot2::unit(.12, "lines")
    ) + ggplot2::scale_x_continuous(expand = ggplot2::expansion(add = c(.3, 2.3))) +
    ggplot2::scale_colour_manual(values = c(Pass = PCA_BLUE, Fail = PCA_ORANGE), name = NULL) +
    ggplot2::scale_shape_manual(values = c(Pass = 16, Fail = 17), name = NULL) +
    ggplot2::guides(colour = ggplot2::guide_legend(override.aes = list(alpha = 1, size = 2.5))) +
    ggplot2::coord_equal() +
    ggplot2::labs(
      title = "First two components: pass and fail overlap heavily",
      x = sprintf("PC1 (%.1f%% of variance)", 100 * object$explained[1]),
      y = sprintf("PC2 (%.1f%% of variance)", 100 * object$explained[2]),
      caption = sprintf(
        "Synthetic training records, seeded sample of %s. Arrows: loadings, scaled for display;\n%d variables with short arrows (length < 0.20) are not drawn.",
        format(nrow(points), big.mark = ","),
        nrow(arrows) - nrow(shown)
      )
    ) + pca_theme()
}

pca_comparison_figure <- function(summary, margin) {
  d <- summary[!summary$variant %in% c("original", "pca_all"), ]
  long <- rbind(
    data.frame(d, sample = "Five-fold CV mean", change = 100 * d$cv_change),
    data.frame(d, sample = "Validation", change = 100 * d$validation_change)
  )
  long$set <- factor(PCA_SET_NAMES[long$feature_set], levels = PCA_SET_NAMES)
  long$outcome <- factor(PCA_KIND_NAMES[long$kind], levels = PCA_KIND_NAMES)
  long$label <- factor(PCA_VARIANT_NAMES[long$variant], levels = rev(PCA_VARIANT_NAMES))
  text <- stats::aggregate(change ~ set + outcome + label, long, max)
  text$cv <- long$change[long$sample == "Five-fold CV mean"][
    match(paste(text$set, text$outcome, text$label), with(long[long$sample == "Five-fold CV mean", ], paste(set, outcome, label)))
  ]
  ggplot2::ggplot(long, ggplot2::aes(change, label)) +
    ggplot2::annotate(
      "rect",
      xmin = -100 * margin,
      xmax = 100 * margin,
      ymin = -Inf,
      ymax = Inf,
      fill = "#e6e6e6"
    ) + ggplot2::geom_vline(xintercept = 0, colour = PCA_MUTED, linewidth = .5) +
    ggplot2::geom_point(
      ggplot2::aes(colour = sample, shape = sample),
      size = 2.8,
      position = ggplot2::position_dodge(width = .5)
    ) +
    ggplot2::geom_text(
      data = text,
      ggplot2::aes(label = sprintf("%+.1f%%", cv)),
      hjust = 0,
      nudge_x = 1.6,
      size = 3,
      colour = PCA_INK
    ) + ggplot2::facet_grid(set ~ outcome) +
    ggplot2::scale_colour_manual(
      values = c("Five-fold CV mean" = PCA_BLUE, Validation = PCA_ORANGE),
      name = NULL
    ) +
    ggplot2::scale_shape_manual(values = c("Five-fold CV mean" = 16, Validation = 17), name = NULL) +
    ggplot2::scale_x_continuous(
      labels = function(x) paste0(x, "%"),
      expand = ggplot2::expansion(c(.04, .16))
    ) +
    ggplot2::labs(
      title = "Change in prediction error after replacing the original variables with components",
      subtitle = "Right of zero = worse than the original variables. Grey band = 1% margin set in advance. Labels show the CV mean.",
      x = "Change in error",
      y = NULL,
      caption = "Synthetic undergraduates. Same folds, rows and variables for every model. No test record was used."
    ) + pca_theme() + ggplot2::theme(panel.grid.major.y = ggplot2::element_blank())
}

pca_write_figures <- function(result, described, training, config, out) {
  pca_save_figure(pca_scree_figure(described$variance, nrow(training)), "scree", out, 9, 4.2)
  pca_save_figure(pca_loadings_figure(described$loadings), "loadings", out, 7.2, 4.8)
  pca_save_figure(
    pca_biplot_figure(result$final_pca$primary_11, training, config$settings),
    "biplot",
    out,
    7,
    6.2
  )
  pca_save_figure(
    pca_comparison_figure(result$summary, config$settings$practical_margin_relative),
    "comparison",
    out,
    9,
    5.6
  )
}

# ---- Text -------------------------------------------------------------------------------------

# Fixed decimals without "-0.0000".
pca_number <- function(x, digits) sub("^-(0[.]?0*)$", "\\1", sprintf("%.*f", digits, x))

pca_markdown_table <- function(d) {
  if (any(grepl("|", c(names(d), unlist(d)), fixed = TRUE))) {
    stop("A table cell contains '|', which would break the Markdown table", call. = FALSE)
  }
  c(
    paste0("| ", paste(names(d), collapse = " | "), " |"),
    paste0("|", strrep("---|", ncol(d))),
    apply(d, 1, function(r) paste0("| ", paste(r, collapse = " | "), " |"))
  )
}

pca_percent_change <- function(x) {
  x <- ifelse(abs(x) < 5e-6, 0, x)
  sprintf("%+.2f%%", 100 * x)
}

pca_comparison_rows <- function(result, set, kind) {
  s <- result$summary[result$summary$feature_set == set & result$summary$kind == kind, ]
  d <- result$differences[result$differences$feature_set == set & result$differences$kind == kind, ]
  d <- d[match(s$variant, d$variant), ]
  base <- s$variant == "original"
  data.frame(
    Model = PCA_VARIANT_NAMES[s$variant],
    Components = ifelse(base, "-", s$components),
    `CV mean` = sprintf("%.4f", s$cv_mean),
    `CV fold SD` = sprintf("%.4f", s$cv_sd),
    Validation = sprintf("%.4f", s$validation),
    `Change, CV` = ifelse(base, "-", pca_percent_change(s$cv_change)),
    `Change, validation` = ifelse(base, "-", pca_percent_change(s$validation_change)),
    `Validation difference (95% interval)` = ifelse(
      base,
      "-",
      sprintf(
        "%s [%s, %s]", pca_number(d$difference, 4), pca_number(d$conf_low, 4),
        pca_number(d$conf_high, 4)
      )
    ),
    Verdict = s$verdict,
    check.names = FALSE
  )
}

pca_scaling_section <- function(z) {
  words <- function(x) gsub("_", " ", x)
  c(
    "## Why the inputs are scaled",
    "",
    "PCA looks for the direction with the most variance. Without scaling, the input with the largest numbers wins, whatever it means.",
    "",
    pca_markdown_table(data.frame(
      Inputs = ifelse(z$scaled, "Scaled (used here)", "Not scaled"),
      "Variance in the first component" = sprintf("%.1f%%", z$pc1_percent),
      "Strongest input" = words(z$strongest_input),
      "Its share of the first component" = sprintf("%.1f%%", 100 * z$share_of_strongest),
      check.names = FALSE
    )),
    "",
    sprintf(
      "Without scaling, the first component would be little more than the %s alone. The means and spreads used for scaling come from training records. Validation records are only transformed with them. A new record would be treated in the same way, one at a time; a test checks this. The test records were never transformed.",
      words(z$strongest_input[!z$scaled])
    ),
    ""
  )
}

# One sentence that follows from the verdicts instead of being typed in.
pca_headline <- function(summary) {
  s <- summary[
    summary$feature_set == "primary_11" & !summary$variant %in% c("original", "pca_all"),
  ]
  name <- function(v) paste(unique(PCA_VARIANT_NAMES[s$variant[s$verdict == v]]), collapse = ", ")
  parts <- c(
    if (any(s$verdict == "better")) {
      paste0("Better than the original variables in at least one outcome: ", name("better"), ".")
    } else {
      "No PCA model predicted better than the original variables, for either outcome."
    },
    if (any(s$verdict == "worse")) paste0("Worse by the 1% rule: ", name("worse"), "."),
    if (any(s$verdict == "practically similar")) {
      paste0("Practically similar: ", name("practically similar"), ".")
    },
    if (any(s$verdict == "mixed")) paste0("Mixed evidence: ", name("mixed"), ".")
  )
  paste(parts, collapse = " ")
}

pca_write_report <- function(result, described, config, root) {
  v <- described$variance
  p <- v[v$feature_set == "primary_11", ]
  w <- v[v$feature_set == "wide_17", ]
  st <- described$stability
  lowest <- function(set, k) min(st$same_position[st$feature_set == set & st$component %in% k])
  s <- result$summary
  k95 <- s$components[s$feature_set == "primary_11" & s$variant == "pca_95"][1]
  variance_table <- function(z) {
    pca_markdown_table(
      data.frame(
        Component = paste0("PC", z$component),
        Eigenvalue = sprintf("%.3f", z$eigenvalue),
        `Variance` = sprintf("%.2f%%", z$percent),
        Cumulative = sprintf("%.2f%%", z$cumulative_percent),
        `Above shuffled threshold` = ifelse(z$above_threshold, "yes", "no"),
        `Variables with a loading of 0.40 or more (either sign)` = z$strong_loadings,
        check.names = FALSE
      )
    )
  }
  context <- result$context
  figure <- function(name, alt) sprintf("![%s](../outputs/pca/figures/%s.png)", alt, name)
  lines <- c(
    "# PCA comparison report",
    "",
    "All records are synthetic. Results describe this generated dataset, not real students, and show association only. Generated by `R/pca_reporting.R` from the tables in `outputs/pca`.",
    "",
    "## Result",
    "",
    pca_headline(s),
    "",
    sprintf(
      "With the 11 variables from the original analysis, the first two components hold %.1f%% of the variance and the first five hold %.1f%%. Reaching 95%% of the variance takes %d of 11 components, so almost no simplification is gained.",
      p$cumulative_percent[2],
      p$cumulative_percent[5],
      k95
    ),
    "",
    "## How the comparison was made",
    "",
    sprintf(
      "- Data: %s training records with the frozen Phase 4 folds, and %s validation records. The Phase 4 test partition was already used, so its rows were removed first and no test result is reported here.",
      format(length(result$final_pca$primary_11$training_ids), big.mark = ","),
      format(length(unique(result$validation_predictions$student_id)), big.mark = ",")
    ),
    "- Medians for missing values, centring, scaling, loadings and the number of components were learned inside each training fold.",
    "- Every model used the same rows and the same input variables. Linear regression predicts exam score in marks; logistic regression predicts P(Fail).",
    "- Decision rule fixed in advance: a model is better or worse only if its error changes by at least 1% in both the CV mean and validation.",
    "- Protocol: `docs/PHASE7_ANALYSIS_PROTOCOL.md`, hashed before fitting. This is still an exploratory study: earlier PCA percentages and Phase 4 results were already known, and validation had been used once for Phase 4 selection.",
    "",
    pca_scaling_section(described$scaling),
    "## Prediction: 11 original PCA variables",
    "",
    "### Exam score, RMSE in marks (lower is better)",
    "",
    pca_markdown_table(pca_comparison_rows(result, "primary_11", "regression")),
    "",
    "### P(Fail), log-loss (lower is better)",
    "",
    pca_markdown_table(pca_comparison_rows(result, "primary_11", "classification")),
    "",
    figure(
      "comparison",
      "Change in prediction error for each PCA model relative to the original variables"
    ),
    "",
    "\"All components\" is a correctness check. It contains the same information as the original variables, so it must give the same predictions, and it does.",
    "",
    "Intervals are paired bootstrap intervals for fixed models. They leave out training variability and are not adjusted for multiple comparisons.",
    "",
    "## Sensitivity: all 17 continuous variables",
    "",
    "This set adds near-duplicates (daily study and self-study hours; previous score and GPA), the situation where PCA has the best chance to help.",
    "",
    "### Exam score, RMSE in marks",
    "",
    pca_markdown_table(pca_comparison_rows(result, "wide_17", "regression")),
    "",
    "### P(Fail), log-loss",
    "",
    pca_markdown_table(pca_comparison_rows(result, "wide_17", "classification")),
    "",
    "## Components: 11 original PCA variables",
    "",
    variance_table(p),
    "",
    figure("scree", "Share of variance explained by each component"),
    "",
    figure("loadings", "Loadings of the first five components"),
    "",
    figure("biplot", "First two components with pass and fail records"),
    "",
    sprintf(
      "- %d of 11 components exceed the shuffled-data threshold. PC5 is a borderline case: its eigenvalue is %.4f against a threshold of %.4f.",
      sum(p$above_threshold),
      p$eigenvalue[5],
      p$shuffled_threshold[5]
    ),
    sprintf(
      "- PC1 and PC2 explain nearly equal shares (%.2f%% and %.2f%%), so their order and exact direction are not firmly fixed. Across the five folds the lowest similarity to the full-training loadings was %.3f for PC1 and PC2, on a scale where 1 is identical.",
      p$percent[1],
      p$percent[2],
      lowest("primary_11", 1:2)
    ),
    "- Labels list the variables with loadings of at least 0.40. They describe how the variables combine and do not prove an underlying trait such as effort or stress.",
    "- Components are uncorrelated by construction. That is not statistical independence, and it is not evidence that study effort and stress act as separate forces.",
    "",
    "## Components: all 17 continuous variables",
    "",
    variance_table(w),
    "",
    sprintf(
      "%d of 17 components exceed the shuffled-data threshold. PC7 to PC10 have nearly equal eigenvalues and are not stable across folds (lowest similarity %.3f), so they should not be interpreted.",
      sum(w$above_threshold),
      lowest("wide_17", 7:10)
    ),
    "",
    "## Context from Phase 4",
    "",
    "These rows are copied from `outputs/models/selection.csv`. They use the same folds and validation records but different predictors: \"previous\" is the previous exam score alone, and \"full\" is all 36 eligible predictors, including categories such as exam difficulty.",
    "",
    pca_markdown_table(
      data.frame(
        Outcome = PCA_KIND_NAMES[context$kind],
        Model = context$configuration,
        `CV mean` = sprintf("%.4f", context$cv_mean),
        Validation = sprintf("%.4f", context$validation),
        check.names = FALSE
      )
    ),
    "",
    "## Limits",
    "",
    "- Components are chosen for variance, not for prediction, so a low-variance component can still matter for the outcome.",
    "- The 1% margin is a judgement. Exact changes are shown so a reader can apply another margin.",
    "- When each variable was measured is unknown, so no early-warning claim follows.",
    "- The frozen Phase 4 models are unchanged. Nothing here supports replacing them."
  )
  writeLines(enc2utf8(lines), file.path(root, "reports/pca_report.md"), useBytes = TRUE)
}
