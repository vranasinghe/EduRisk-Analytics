eda_label <- function(variable) {
  labels <- c(
    age = "Age (years)",
    previous_exam_score = "Previous exam score (marks)",
    previous_gpa = "Previous GPA (1-4)",
    attendance_percentage = "Attendance (%)",
    assignment_completion_rate = "Assignments completed (%)",
    study_hours_per_day = "Study hours per day",
    self_study_hours = "Self-study hours",
    private_tuition = "Private tuition (0/1)",
    online_learning_hours = "Online learning (hours)",
    practice_tests_completed = "Practice tests (count)",
    sleep_hours = "Sleep (hours)",
    daily_screen_time = "Screen time (hours)",
    physical_activity_hours = "Physical activity (hours)",
    stress_level = "Stress index (1-10)",
    internet_access = "Internet access (0/1)",
    online_course_hours = "Online course (hours)",
    exam_preparation_days = "Preparation (days)",
    questions_attempted = "Attempted (post-exam)",
    questions_correct = "Correct (post-exam)",
    time_management_score = "Time management (10-100)",
    exam_anxiety_level = "Exam anxiety (1-10)",
    exam_score = "Exam score (marks; target)",
    gender = "Gender",
    school_type = "School type",
    family_income = "Family income",
    parent_education = "Parent education",
    education_level = "Education level",
    urban_rural = "Location",
    study_consistency = "Study consistency",
    study_environment = "Study environment",
    study_method = "Study method",
    revision_frequency = "Revision frequency",
    notes_quality = "Notes quality",
    sleep_quality = "Sleep quality",
    break_frequency = "Break frequency",
    motivation_level = "Motivation",
    device_availability = "Device availability",
    educational_app_usage = "Educational app usage",
    exam_difficulty = "Exam difficulty",
    performance_grade = "Grade (derived)",
    performance_level = "Performance band (derived)",
    pass_status = "Pass status (derived)"
  )
  x <- unname(labels[variable])
  x[is.na(x)] <- variable[is.na(x)]
  x
}

eda_wrap <- function(x, width = 24) {
  vapply(x, function(s) paste(strwrap(s, width = width), collapse = "\n"), character(1))
}

eda_relation_text <- function(ranking, variables) {
  paste(
    vapply(
      variables,
      function(n) {
        z <- ranking[ranking$variable == n, ]
        r <- z$pearson
        if (!length(r) || is.na(r)) return(paste(eda_label(n), "has an undefined coefficient"))
        strength <- if (abs(r) < .10) {
          "very weak"
        } else if (abs(r) < .30) {
          "weak"
        } else if (abs(r) < .50) {
          "moderate"
        } else {
          "strong"
        }
        direction <- if (r > 0) "positive" else if (r < 0) "negative" else "zero"
        sprintf(
          "%s: %s %s linear association (r=%.3f, n=%d)",
          eda_label(n),
          strength,
          direction,
          r,
          z$n_pairs
        )
      },
      character(1)
    ),
    collapse = "; "
  )
}

eda_theme <- function() {
  ggplot2::theme_minimal(base_size = 11, base_family = "sans") +
    ggplot2::theme(
      plot.title = ggplot2::element_text(face = "bold", size = 16, margin = ggplot2::margin(b = 9)),
      plot.subtitle = ggplot2::element_text(size = 11, margin = ggplot2::margin(b = 10)),
      plot.caption = ggplot2::element_text(
        hjust = 0,
        size = 9,
        lineheight = 1.15,
        margin = ggplot2::margin(t = 12)
      ),
      panel.grid.minor = ggplot2::element_blank(),
      legend.position = "bottom",
      strip.text = ggplot2::element_text(face = "bold"),
      plot.margin = ggplot2::margin(16, 20, 16, 16),
      axis.title = ggplot2::element_text(face = "bold")
    )
}

eda_long <- function(data, variables, sample = FALSE) {
  do.call(rbind, lapply(variables, function(n) {
    data.frame(
      variable = n,
      label = eda_label(n),
      value = data[[n]],
      score = data$exam_score,
      pass_status = data$pass_status,
      stringsAsFactors = FALSE
    )
  }))
}

eda_heatmap <- function(object, title, subtitle) {
  d <- eda_cor_long(object)
  vars <- rownames(object$correlation)
  d$variable_x <- factor(d$variable_x, levels = vars)
  d$variable_y <- factor(d$variable_y, levels = rev(vars))
  ggplot2::ggplot(d, ggplot2::aes(variable_x, variable_y, fill = correlation)) +
    ggplot2::geom_tile(color = "white", linewidth = .15) +
    ggplot2::geom_text(
      ggplot2::aes(label = ifelse(is.na(correlation), "NA", sprintf("%.2f", correlation))),
      size = 2.2
    ) +
    ggplot2::scale_fill_gradient2(
      low = "#0072B2",
      mid = "white",
      high = "#D55E00",
      midpoint = 0,
      limits = c(-1, 1),
      na.value = "#D9D9D9",
      name = "Pearson r"
    ) + ggplot2::scale_x_discrete(labels = function(x) eda_wrap(eda_label(x), 19)) + ggplot2::scale_y_discrete(
    labels = function(x) eda_wrap(eda_label(x), 19)
  ) +
    ggplot2::labs(
      title = title,
      subtitle = subtitle,
      x = "Numerical variable",
      y = "Numerical variable"
    ) +
    ggplot2::theme(
      axis.text.x = ggplot2::element_text(angle = 60, hjust = 1, size = 7),
      axis.text.y = ggplot2::element_text(size = 7)
    )
}

eda_scatter_panel <- function(sample_data, data, variables, bins) {
  points <- eda_long(sample_data, variables)
  points <- points[!is.na(points$value) & !is.na(points$score), ]
  means <- bins[
    bins$variable %in% variables & bins$group == "All" & bins$n >= eda_config()$min_bin_n,
  ]
  means$label <- eda_label(means$variable)
  labels <- setNames(
    vapply(
      variables,
      function(n) {
        sprintf(
          "%s\nObserved pairs: %s",
          eda_wrap(eda_label(n), 27),
          format(sum(!is.na(data[[n]]) & !is.na(data$exam_score)), big.mark = ",", trim = TRUE)
        )
      },
      character(1)
    ),
    eda_label(variables)
  )
  ggplot2::ggplot(points, ggplot2::aes(value, score)) +
    ggplot2::geom_point(alpha = .13, size = .35, color = "#0072B2") +
    ggplot2::geom_line(
      data = means,
      ggplot2::aes(x_mean, score_mean),
      inherit.aes = FALSE,
      color = "#D55E00",
      linewidth = .8
    ) +
    ggplot2::geom_point(
      data = means,
      ggplot2::aes(x_mean, score_mean),
      inherit.aes = FALSE,
      color = "#D55E00",
      size = 1
    ) +
    ggplot2::facet_wrap(
      ~label,
      scales = "free_x",
      ncol = 2,
      labeller = ggplot2::as_labeller(labels)
    ) + ggplot2::scale_y_continuous(limits = c(0, 100), breaks = seq(0, 100, 25)) +
    ggplot2::labs(x = "Observed value (units in panel titles)", y = "Exam score (marks)")
}

eda_category_boxes <- function(data, variables) {
  d <- do.call(rbind, lapply(variables, function(n) {
    data.frame(
      variable = eda_label(n),
      category = ifelse(is.na(data[[n]]), "[MISSING]", as.character(data[[n]])),
      score = data$exam_score
    )
  }))
  orderings <- list(
    exam_difficulty = c("Easy", "Medium", "Hard"),
    revision_frequency = c("Rarely", "Weekly", "Daily"),
    study_consistency = c("Low", "Medium", "High"),
    sleep_quality = c("Poor", "Fair", "Good", "Excellent", "[MISSING]"),
    motivation_level = c("Low", "Medium", "High"),
    study_environment = c("Noisy", "Moderate", "Quiet")
  )
  levels <- unique(c(unlist(orderings[variables], use.names = FALSE), d$category))
  d$category <- factor(d$category, levels = levels)
  ggplot2::ggplot(d, ggplot2::aes(category, score)) +
    ggplot2::geom_boxplot(
      fill = "#B9D9E8",
      color = "#24485A",
      outlier.alpha = .12,
      outlier.size = .3
    ) + ggplot2::facet_wrap(~variable, scales = "free_x", ncol = length(variables)) +
    ggplot2::scale_y_continuous(limits = c(0, 100)) +
    ggplot2::labs(x = "Documented category (missing shown separately)", y = "Exam score (marks)")
}

eda_build_figures <- function(data, full, analysis, sample_data) {
  require_project_package("ggplot2")
  g <- asNamespace("ggplot2")
  plots <- list()
  metadata <- list()
  # Every graphic has generated evidence and an explicit descriptive limitation.
  add <- function(
    id,
    p,
    title,
    question,
    evidence,
    support,
    interpretation,
    limitation,
    width = 11,
    height = 7,
    caption = NULL
  ) {
    if (is.null(caption)) {
      caption <- sprintf(
        "Synthetic undergraduate data; N=%s. Available observations only; no imputation or causal inference.",
        format(nrow(data), big.mark = ",")
      )
    }
    chart_theme <- p$theme
    p <- p + eda_theme() + chart_theme +
      ggplot2::labs(title = title, caption = eda_wrap(caption, 115))
    # Chart-specific theme overrides (e.g. heatmap label sizes) follow the common theme.
    plots[[id]] <<- p
    metadata[[id]] <<- data.frame(
      id = id,
      title = title,
      question = question,
      evidence = evidence,
      support = support,
      interpretation = interpretation,
      limitation = limitation,
      width = width,
      height = height,
      x_label = if (is.null(p$labels$x)) "" else as.character(p$labels$x),
      y_label = if (is.null(p$labels$y)) "" else as.character(p$labels$y),
      caption = paste(p$labels$caption, collapse = " "),
      stringsAsFactors = FALSE
    )
  }
  fmt <- function(x, d = 2) formatC(x, digits = d, format = "f", big.mark = ",")
  outcome <- analysis$outcomes
  score <- analysis$numeric[
    analysis$numeric$cohort == "undergraduate" & analysis$numeric$variable == "exam_score",
  ]
  missing <- analysis$missing
  subs <- analysis$subgroups
  rank <- analysis$ranking
  edu <- analysis$categories[
    analysis$categories$cohort == "full" & analysis$categories$variable == "education_level" & analysis$categories$frequency > 0,

  ]
  p <- ggplot2::ggplot(edu, ggplot2::aes(category, frequency)) +
    ggplot2::geom_col(fill = "#0072B2", width = .55) +
    ggplot2::geom_text(
      ggplot2::aes(
        label = paste0(format(frequency, big.mark = ","), "\n", sprintf("%.2f%%", percentage))
      ),
      vjust = -.2,
      size = 3.6
    ) + ggplot2::scale_y_continuous(
    expand = ggplot2::expansion(mult = c(0, .18)),
    labels = function(x) format(x, big.mark = ",", scientific = FALSE)
  ) + ggplot2::labs(x = "Education level", y = "Synthetic records (count)")
  add(
    "01_cohort_composition",
    p,
    "Cohort composition",
    "Which education populations are represented?",
    "categorical_frequencies.csv",
    paste(paste(edu$category, edu$frequency, sep = ": "), collapse = "; "),
    "The undergraduate analysis is a defined subset of the original source.",
    "Synthetic cohort sizes do not estimate real university enrolment.",
    caption = sprintf(
      "Synthetic full source; N=%s. Counts and percentages include all records.",
      format(nrow(full), big.mark = ",")
    )
  )
  m <- missing$summary[missing$summary$missing > 0, ]
  m$label <- eda_label(m$variable)
  p <- ggplot2::ggplot(m, ggplot2::aes(missing_pct, label, fill = cohort)) +
    ggplot2::geom_col(position = "dodge", width = .7) +
    ggplot2::scale_fill_manual(values = c(full = "#0072B2", undergraduate = "#E69F00")) +
    ggplot2::labs(x = "Missing observations (% of cohort)", y = "Variable", fill = "Population")
  add(
    "02_missing_percentages",
    p,
    "Missingness by population",
    "Which variables have incomplete observations?",
    "missingness.csv",
    paste("Full missing cells:", sum(is.na(full)), "; undergraduate:", sum(is.na(data))),
    "Both categorical and numerical missingness are material in affected variables.",
    "A percentage does not identify the missingness mechanism.",
    caption = "Synthetic full and undergraduate cohorts; denominator is each cohort's row count. Categorical blanks are NA, not Unknown or zero."
  )
  patterns <- missing$patterns[missing$patterns$cohort == "undergraduate", ]
  patterns <- patterns[order(-patterns$n, patterns$missing_variables), ]
  displayed <- head(patterns, 12)
  active <- unique(m$variable)
  patterns_long <- do.call(rbind, lapply(seq_len(nrow(displayed)), function(i) {
    vars <- strsplit(displayed$missing_variables[i], "|", fixed = TRUE)[[1]]
    data.frame(
      variable = eda_label(active),
      pattern = sprintf(
        "%02d  n=%s (%.2f%%)", i, format(displayed$n[i], big.mark = ","), displayed$percent[i]
      ),
      state = ifelse(active %in% vars, "Missing", "Observed")
    )
  }))
  patterns_long$pattern <- factor(
    patterns_long$pattern,
    levels = rev(unique(patterns_long$pattern))
  )
  p <- ggplot2::ggplot(patterns_long, ggplot2::aes(variable, pattern, fill = state)) +
    ggplot2::geom_tile(color = "white", linewidth = 1) +
    ggplot2::scale_fill_manual(values = c(Missing = "#D55E00", Observed = "#D6E7EF")) +
    ggplot2::labs(
      x = "Variable",
      y = "Missingness pattern: count and cohort percentage",
      fill = "Cell state"
    ) + ggplot2::theme(axis.text.x = ggplot2::element_text(angle = 30, hjust = 1))
  add(
    "03_missing_patterns",
    p,
    "Most frequent missingness patterns",
    "Which combinations of variables are incomplete?",
    "missing_patterns.csv",
    sprintf(
      "Top %d of %d patterns cover %.2f%%", nrow(displayed), nrow(patterns), sum(displayed$percent)
    ),
    "Complete records and singly missing patterns account for much of the cohort; all combinations remain in the exported table.",
    "Only the most frequent patterns are plotted; no mechanism is inferred.",
    height = 8,
    caption = sprintf(
      "Synthetic undergraduates. Top %d of %d patterns shown, covering %.2f%%; all patterns exported. No observations excluded.",
      nrow(displayed),
      nrow(patterns),
      sum(displayed$percent)
    )
  )
  cc <- missing$complete
  cc_long <- rbind(
    data.frame(cohort = cc$cohort, state = "Complete", percentage = cc$complete_pct),
    data.frame(
      cohort = cc$cohort,
      state = "At least one missing",
      percentage = 100 - cc$complete_pct
    )
  )
  p <- ggplot2::ggplot(cc_long, ggplot2::aes(cohort, percentage, fill = state)) +
    ggplot2::geom_col(width = .55) +
    ggplot2::scale_fill_manual(values = c(Complete = "#0072B2", "At least one missing" = "#E69F00")) + ggplot2::scale_y_continuous(
    limits = c(0, 100),
    labels = function(x) paste0(x, "%")
  ) +
    ggplot2::labs(
      x = "Population",
      y = "Records (% of population)",
      fill = "Completeness across all 44 fields"
    )
  add(
    "04_complete_cases",
    p,
    "Complete-case proportions",
    "How much data would complete-case filtering retain?",
    "complete_cases.csv",
    paste(paste(cc$cohort, paste0(cc$complete_n, " / ", cc$group_n)), collapse = "; "),
    "Automatic complete-case deletion would discard a substantial fraction of observations.",
    "Complete-case bias cannot be diagnosed from these proportions alone.",
    caption = "Synthetic source and undergraduate cohorts. Completeness is across all 44 source fields; no records were deleted for missingness."
  )
  box_vars <- c(
    "exam_score", "previous_exam_score", "study_hours_per_day", "practice_tests_completed",
    "attendance_percentage", "assignment_completion_rate", "time_management_score", "stress_level",
    "exam_anxiety_level", "sleep_hours", "exam_preparation_days", "online_learning_hours"
  )
  boxes <- eda_long(data, box_vars)
  boxes <- boxes[!is.na(boxes$value), ]
  p <- ggplot2::ggplot(boxes, ggplot2::aes(x = "", y = value)) +
    ggplot2::geom_boxplot(fill = "#B9D9E8", outlier.alpha = .15, outlier.size = .3) +
    ggplot2::facet_wrap(~label, scales = "free_y", ncol = 3) +
    ggplot2::labs(
      x = "All observed undergraduate values",
      y = "Observed value (units in panel titles)"
    )
  o <- analysis$outliers[
    analysis$outliers$cohort == "undergraduate" & analysis$outliers$variable == "exam_score",
  ]
  add(
    "05_iqr_boxplots",
    p,
    "Observed ranges and IQR outlier flags",
    "Where do values lie beyond conventional fences?",
    "outliers.csv",
    sprintf("Exam score: %d of %d observed values outside 1.5 IQR fences", o$outliers, o$n_observed),
    "Extremes are retained. Stress/anxiety clipping makes the direction of flags important.",
    "IQR flags are not invalid-record diagnoses; numerical ranges differ by panel.",
    height = 11
  )
  p <- ggplot2::ggplot(data, ggplot2::aes(exam_score, fill = pass_status)) +
    ggplot2::geom_histogram(
      breaks = seq(0, 100, 5),
      closed = "left",
      color = "white",
      linewidth = .2
    ) +
    ggplot2::geom_vline(xintercept = eda_config()$pass_mark, linetype = "dashed", color = "#333333") +
    ggplot2::scale_fill_manual(values = c(Fail = "#D55E00", Pass = "#0072B2")) +
    ggplot2::labs(
      x = "Exam score (marks)",
      y = "Undergraduate records (count)",
      fill = "Score-derived status"
    )
  add(
    "06_exam_score_histogram",
    p,
    "Undergraduate examination scores",
    "How are marks distributed around the pass threshold?",
    "numerical_descriptives.csv;outcome_distribution.csv",
    sprintf(
      "Mean %s, median %s, SD %s; pass threshold %s",
      fmt(score$mean),
      fmt(score$median),
      fmt(score$sd),
      eda_config()$pass_mark
    ),
    "The synthetic score distribution is centered above the documented pass threshold.",
    "Pass status is derived from score; distribution shape is not proof of normality."
  )
  p <- ggplot2::ggplot(analysis$density, ggplot2::aes(score, density, color = cohort)) +
    ggplot2::geom_line(linewidth = .8) +
    ggplot2::scale_color_manual(values = c(full = "#0072B2", undergraduate = "#D55E00")) +
    ggplot2::labs(x = "Exam score (marks)", y = "Kernel density (per mark)", color = "Population")
  add(
    "07_exam_score_density",
    p,
    "Full-source and undergraduate score densities",
    "How do descriptive score shapes compare?",
    "score_density.csv;numerical_descriptives.csv",
    sprintf(
      "Undergraduate g1 skewness %.5f, excess kurtosis %.5f",
      score$skewness_g1,
      score$kurtosis_excess_g2
    ),
    "Density curves summarize calibrated synthetic score shapes; they do not establish distributional equivalence.",
    "Kernel density uses nrd0 bandwidth and no boundary correction at 0/100.",
    caption = "Synthetic cohorts; each kernel density uses all observed scores with nrd0 bandwidth. Estimates are shown over 0-100 marks; boundary bias is possible."
  )
  p <- ggplot2::ggplot(outcome, ggplot2::aes(cohort, percentage, fill = pass_status)) +
    ggplot2::geom_col(width = .55) +
    ggplot2::geom_text(
      ggplot2::aes(
        label = sprintf("%s\n%.2f%%\nn=%s", pass_status, percentage, format(n, big.mark = ","))
      ),
      position = ggplot2::position_stack(vjust = .5),
      color = "white",
      size = 3.7
    ) + ggplot2::scale_fill_manual(values = c(Fail = "#D55E00", Pass = "#0072B2")) + ggplot2::scale_y_continuous(
    limits = c(0, 100),
    labels = function(x) paste0(x, "%")
  ) +
    ggplot2::labs(
      x = "Population",
      y = "Recorded outcomes (% of population)",
      fill = "Score-derived status"
    )
  add(
    "08_pass_fail_distribution",
    p,
    "Recorded pass and fail proportions",
    "What is the outcome composition?",
    "outcome_distribution.csv",
    paste(
      paste(outcome$cohort, outcome$pass_status, outcome$n, sprintf("%.5f%%", outcome$percentage)),
      collapse = "; "
    ),
    "Both populations contain failures, but these proportions are synthetic rather than prevalence estimates for a real university.",
    "The pass label is deterministic at the recorded threshold.",
    caption = "Synthetic full and undergraduate cohorts; percentages use each population's outcome count, and labels show actual counts."
  )
  p <- eda_category_boxes(data, "exam_difficulty")
  dsub <- subs[subs$variable == "exam_difficulty" & subs$group_n > 0, ]
  add(
    "09_score_by_difficulty",
    p,
    "Score distributions by examination difficulty",
    "How do observed marks vary by difficulty tier?",
    "subgroups.csv",
    paste(paste(dsub$category, paste0("mean=", fmt(dsub$mean))), collapse = "; "),
    "Observed synthetic group means differ across the documented Easy/Medium/Hard categories.",
    "Exam difficulty timing is unverified and group differences are not causal effects."
  )
  prev <- sample_data
  means <- analysis$bins_by_difficulty
  means <- means[means$n >= eda_config()$min_bin_n, ]
  p <- ggplot2::ggplot(prev, ggplot2::aes(previous_exam_score, exam_score, color = exam_difficulty)) +
    ggplot2::geom_point(alpha = .15, size = .45) +
    ggplot2::geom_line(
      data = means,
      ggplot2::aes(x_mean, score_mean, color = group),
      inherit.aes = FALSE,
      linewidth = .9
    ) +
    ggplot2::scale_color_manual(
      values = c(Easy = "#009E73", Medium = "#0072B2", Hard = "#D55E00"),
      limits = c("Easy", "Medium", "Hard")
    ) +
    ggplot2::labs(
      x = "Previous exam score (marks)",
      y = "Exam score (marks)",
      color = "Exam difficulty"
    )
  rprev <- rank[rank$variable == "previous_exam_score", ]
  add(
    "10_prior_score_difficulty",
    p,
    "Prior scores and examination context",
    "How are prior and target marks associated within difficulty tiers?",
    "correlation_ranking.csv;bin_means_by_difficulty.csv;scatter_sample_ids.csv",
    sprintf("Prior-score Pearson r=%.5f; observed pairs=%d", rprev$pearson, rprev$n_pairs),
    "A positive descriptive association appears alongside differences in difficulty groups.",
    "No test of parallel slopes or causal effect is performed; prior chronology still needs verification.",
    caption = sprintf(
      "Synthetic undergraduates; %d seeded uniform rows for points. Lines: full-data bin means within difficulty (at least %d pairs/bin), not fitted models.",
      nrow(sample_data),
      eda_config()$min_bin_n
    )
  )
  academic <- c(
    "previous_exam_score", "study_hours_per_day", "practice_tests_completed",
    "attendance_percentage", "assignment_completion_rate", "exam_preparation_days",
    "time_management_score"
  )
  p <- eda_scatter_panel(sample_data, data, academic, analysis$bins)
  add(
    "11_academic_relationships",
    p,
    "Academic behaviour and observed marks",
    "Which academic measures show descriptive score patterns?",
    "bin_means.csv;correlation_ranking.csv;scatter_sample_ids.csv",
    paste(
      vapply(
        academic,
        function(n) {
          rr <- rank[rank$variable == n, ]
          sprintf("%s r=%.3f (n=%d)", n, rr$pearson, rr$n_pairs)
        },
        character(1)
      ),
      collapse = "; "
    ),
    paste(
      eda_relation_text(rank, academic),
      ". Bin means display possible curvature without a shape test or prediction model."
    ),
    "Sparse extreme bins may not be shown as lines; associations do not quantify intervention gains.",
    height = 15,
    caption = sprintf(
      "Synthetic undergraduates; same %d seeded uniform rows for all scatter panels. Orange points/lines: full observed bin means, n >= %d. No smoothing model, intervals or tests.",
      nrow(sample_data),
      eda_config()$min_bin_n
    )
  )
  p <- eda_category_boxes(data, c("revision_frequency", "study_consistency"))
  habits <- subs[
    subs$variable %in% c("revision_frequency", "study_consistency") & subs$group_n > 0,
  ]
  add(
    "12_study_habit_categories",
    p,
    "Revision frequency and study consistency",
    "How do observed score distributions vary by study-habit categories?",
    "subgroups.csv",
    paste(
      sprintf(
        "%s / %s: mean %.3f, n=%d", habits$variable, habits$category, habits$mean, habits$group_n
      ),
      collapse = "; "
    ),
    "Group distributions are descriptive and can overlap substantially.",
    "No equivalence or hypothesis test is implied by overlapping boxes."
  )
  wellbeing <- c("stress_level", "exam_anxiety_level", "sleep_hours")
  p <- eda_scatter_panel(sample_data, data, wellbeing, analysis$bins)
  add(
    "13_wellbeing_relationships",
    p,
    "Wellbeing indicators and observed marks",
    "What score patterns accompany stress, anxiety and sleep?",
    "bin_means.csv;correlation_ranking.csv",
    paste(
      vapply(
        wellbeing,
        function(n) {
          rr <- rank[rank$variable == n, ]
          sprintf("%s r=%.3f (n=%d)", n, rr$pearson, rr$n_pairs)
        },
        character(1)
      ),
      collapse = "; "
    ),
    paste(
      eda_relation_text(rank, wellbeing),
      ". Synthetic stress/anxiety scales are clipped; these are not clinical effects."
    ),
    "No clinical diagnosis, independent mechanism or causal wellbeing benefit is established.",
    height = 10,
    caption = sprintf(
      "Synthetic undergraduates; %d seeded sample rows for points; orange full-data bin means require n >= %d. Stress/anxiety are synthetic indices; no fitted model.",
      nrow(sample_data),
      eda_config()$min_bin_n
    )
  )
  p <- eda_category_boxes(data, c("sleep_quality", "motivation_level", "study_environment"))
  categories <- subs[
    subs$variable %in% c("sleep_quality", "motivation_level", "study_environment") & subs$group_n > 0,

  ]
  add(
    "14_wellbeing_categories",
    p,
    "Wellbeing and environment categories",
    "How do category-specific mark distributions compare?",
    "subgroups.csv",
    paste(
      sprintf(
        "%s / %s: mean %.3f, n=%d", categories$variable, categories$category, categories$mean,
        categories$group_n
      ),
      collapse = "; "
    ),
    "Category distributions provide context for later prespecified inference.",
    "Similar averages do not establish equivalence; missing categories are retained.",
    width = 13
  )
  selected <- c(
    "gender", "school_type", "family_income", "study_environment", "device_availability",
    "internet_access", "exam_difficulty"
  )
  d <- subs[subs$variable %in% selected & subs$group_n > 0, ]
  d$label <- eda_label(d$variable)
  p <- ggplot2::ggplot(d, ggplot2::aes(pass_pct, category)) +
    ggplot2::geom_col(fill = "#0072B2", width = .65) +
    ggplot2::geom_text(
      ggplot2::aes(label = sprintf("%.2f%%  n=%s", pass_pct, format(group_n, big.mark = ","))),
      hjust = 1.08,
      color = "white",
      size = 3
    ) + ggplot2::facet_wrap(~label, scales = "free_y", ncol = 2) + ggplot2::scale_x_continuous(
    limits = c(0, 100),
    breaks = seq(0, 100, 25),
    labels = function(x) paste0(x, "%")
  ) + ggplot2::labs(x = "Observed pass rate (% of subgroup outcomes)", y = "Documented subgroup")
  add(
    "15_subgroup_pass_rates",
    p,
    "Observed pass rates by subgroup",
    "How do pass proportions vary across unequal subgroup sizes?",
    "subgroups.csv",
    paste(
      vapply(
        selected,
        function(n) {
          z <- d[d$variable == n, ]
          sprintf("%s range %.2f-%.2f%%", n, min(z$pass_pct), max(z$pass_pct))
        },
        character(1)
      ),
      collapse = "; "
    ),
    "Proportions permit descriptive comparison when subgroup sizes differ; every plotted group has its own denominator.",
    "No significance, equivalence, fairness or deployment decision follows from these bars.",
    height = 12
  )
  p <- eda_heatmap(
    analysis$pearson,
    "All numerical variables: descriptive correlations",
    "Pairwise complete Pearson correlations; target and post-exam variables labelled"
  )
  add(
    "16_full_correlation",
    p,
    "All numerical variables: Pearson correlations",
    "Which numerical variables co-vary, including retrospective outcomes?",
    "correlation_pearson.csv;correlation_pairs.csv",
    sprintf(
      "%d variables; pairwise n range %d-%d", nrow(analysis$pearson$n), min(analysis$pearson$n),
      max(analysis$pearson$n)
    ),
    "Strong post-exam score proxies are visible for audit purposes and are not eligible early-warning predictors.",
    "Pairwise deletion can produce a matrix that is not positive semidefinite; no feature selection is performed.",
    width = 14,
    height = 13,
    caption = "Synthetic undergraduates; pairwise available observations. Constant variables/insufficient pairs are NA. Binary codes are included explicitly; derived/post-exam context is retrospective only."
  )
  p <- eda_heatmap(
    analysis$predictor_pearson,
    "Candidate numerical features: descriptive correlations",
    "Outcomes, post-exam responses and identifiers excluded; timing approval remains pending"
  )
  add(
    "17_candidate_correlation",
    p,
    "Candidate-only Pearson correlations",
    "Which candidate features may contain redundant descriptive information?",
    "correlation_predictor_only.csv;correlation_predictor_pairs.csv",
    sprintf(
      "%d numerical candidate features; none approved yet for strict early warning",
      nrow(analysis$predictor_pearson$n)
    ),
    "Candidate redundancy can motivate later training-fold checks, without dropping features here.",
    "Candidate-only is not a validated prediction-time feature set.",
    width = 13,
    height = 12,
    caption = "Synthetic undergraduates; candidate numerical features only, selected by the existing leakage policy, not target correlations. Availability at the future cutoff is unverified."
  )
  ranklong <- rbind(
    data.frame(variable = rank$variable, r = rank$pearson, method = "Pearson"),
    data.frame(variable = rank$variable, r = rank$spearman, method = "Spearman")
  )
  ranklong$variable <- factor(ranklong$variable, levels = rev(rank$variable))
  p <- ggplot2::ggplot(ranklong, ggplot2::aes(r, variable, color = method)) +
    ggplot2::geom_vline(xintercept = 0, color = "#BBBBBB") +
    ggplot2::geom_point(position = ggplot2::position_dodge(width = .4), size = 2) +
    ggplot2::scale_color_manual(values = c(Pearson = "#0072B2", Spearman = "#D55E00")) +
    ggplot2::scale_x_continuous(limits = c(-1, 1)) + ggplot2::scale_y_discrete(
    labels = function(x) eda_label(x)
  ) +
    ggplot2::labs(
      x = "Descriptive correlation with exam score",
      y = "Numerical variable (roles labelled)",
      color = "Method"
    )
  add(
    "18_score_correlation_ranking",
    p,
    "Score association: Pearson and Spearman",
    "Are descriptive associations similar using ranks?",
    "correlation_ranking.csv",
    paste(
      vapply(
        head(rank, 5)$variable,
        function(n) {
          z <- rank[rank$variable == n, ]
          sprintf("%s: Pearson %.4f, Spearman %.4f, n=%d", n, z$pearson, z$spearman, z$n_pairs)
        },
        character(1)
      ),
      collapse = "; "
    ),
    "Pearson measures linear association and Spearman compares ranks; post-exam proxies are labelled.",
    "This full-cohort ranking is exploratory display only, not a feature-selection procedure.",
    height = 10
  )
  p <- eda_heatmap(
    analysis$filtered,
    "Exploratory correlation display filter",
    sprintf(
      "Absolute score correlation >= %.2f; display only, never final feature selection",
      eda_config()$display_abs_r
    )
  )
  add(
    "19_filtered_correlation",
    p,
    "Exploratory display-filtered correlations",
    "Which visibly associated variables merit descriptive inspection?",
    "correlation_filtered_display.csv;correlation_ranking.csv",
    sprintf(
      "%d variables displayed using the documented %.2f threshold",
      nrow(analysis$filtered$n),
      eda_config()$display_abs_r
    ),
    "The display is reduced for legibility only; post-exam variables remain explicitly labelled.",
    "Marginal correlation neither establishes usefulness nor rules out conditional/nonlinear relationships.",
    width = 12,
    height = 11,
    caption = "Synthetic undergraduates. DISPLAY FILTER ONLY: absolute target Pearson r >= 0.10. All pairwise coefficients and n exported; no predictor policy changed."
  )
  d <- missing$relationships
  d$label <- eda_label(d$variable)
  p <- ggplot2::ggplot(d, ggplot2::aes(indicator, score_mean, color = indicator)) +
    ggplot2::geom_point(size = 2.5) +
    ggplot2::geom_text(
      ggplot2::aes(label = paste0("n=", format(n_score, big.mark = ","))),
      vjust = -1.1,
      size = 3,
      show.legend = FALSE
    ) + ggplot2::facet_wrap(~label, ncol = 3) +
    ggplot2::scale_color_manual(values = c(Missing = "#D55E00", Observed = "#0072B2")) +
    ggplot2::scale_y_continuous(limits = c(0, 100)) +
    ggplot2::labs(
      x = "Predictor observation status",
      y = "Mean exam score (marks)",
      color = "Status"
    )
  add(
    "20_missing_indicator_context",
    p,
    "Missingness indicators and observed scores",
    "How do marks compare descriptively when a field is missing?",
    "missing_indicator_relationships.csv",
    paste(
      sprintf("%s %s: mean %.3f, n=%d", d$variable, d$indicator, d$score_mean, d$n_score),
      collapse = "; "
    ),
    "Observed versus missing groups can be summarized without imputing predictors or inferring missingness mechanisms.",
    "Similar means cannot prove MCAR/MAR; no significance or causal inference is performed.",
    height = 8
  )
  list(plots = plots, metadata = do.call(rbind, metadata))
}

eda_export_figures <- function(bundle, outdir) {
  dir.create(outdir, recursive = TRUE, showWarnings = FALSE)
  warnings <- list()
  for (id in names(bundle$plots)) {
    m <- bundle$metadata[bundle$metadata$id == id, ]
    for (extension in c("png", "pdf")) {
      withCallingHandlers(
        ggplot2::ggsave(
          file.path(outdir, paste0(id, ".", extension)),
          bundle$plots[[id]],
          width = m$width,
          height = m$height,
          units = "in",
          dpi = 300,
          bg = "white",
          device = if (extension == "pdf") grDevices::pdf else "png"
        ),
        warning = function(w) {
          warnings[[length(warnings) + 1L]] <<- data.frame(
            id = id,
            format = extension,
            message = conditionMessage(w)
          )
          invokeRestart("muffleWarning")
        }
      )
    }
  }
  if (length(warnings)) {
    do.call(rbind, warnings)
  } else {
    data.frame(id = character(), format = character(), message = character())
  }
}
