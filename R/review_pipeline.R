# Statistical review: how large are the known problems, and where does each published number come
# from? Nothing here chooses or changes a model. Only training and validation records are read.

REVIEW_BANDS <- c(-Inf, 30, 40, 50, 60, 70, 80, 90, Inf)
REVIEW_BAND_NAMES <- c(
  "below 30", "30 to 40", "40 to 50", "50 to 60", "60 to 70", "70 to 80", "80 to 90", "above 90"
)

# Errors by band of the estimated mark. A positive error means that the mark was higher.
review_bands <- function(actual, prediction, part = "") {
  band <- cut(prediction$estimate, REVIEW_BANDS, REVIEW_BAND_NAMES)
  error <- actual - prediction$estimate
  inside <- actual >= prediction$lower & actual <= prediction$upper
  by_band <- function(x, f) as.vector(tapply(x, band, f))
  data.frame(
    part = part,
    band = REVIEW_BAND_NAMES,
    records = as.vector(table(band)),
    average_error = by_band(error, mean),
    spread = by_band(error, stats::sd),
    inside_range = by_band(inside, mean),
    synthetic = TRUE
  )
}

# How much more variation (R2) the model would explain with the square and cube of its own estimate.
review_curve_gain <- function(fit) {
  X <- stats::model.matrix(fit)
  y <- stats::model.response(stats::model.frame(fit))
  z <- as.vector(scale(stats::fitted(fit)))
  rss <- sum(stats::lm.fit(cbind(X, z^2, z^3), y)$residuals^2)
  (sum(stats::residuals(fit)^2) - rss) / sum((y - mean(y))^2)
}

# Generalised variance inflation (Fox and Monette) of whole variables. `per_column` can be compared
# with the usual variance inflation factor.
review_overlap <- function(X, variable) {
  stopifnot(length(variable) == ncol(X))
  R <- stats::cor(X)
  size <- function(k) as.numeric(determinant(R[k, k, drop = FALSE])$modulus)
  names <- unique(variable)
  rows <- lapply(names, function(v) {
    k <- variable == v
    gvif <- exp(size(k) + if (all(k)) 0 else size(!k) - size(rep(TRUE, length(k))))
    data.frame(variable = v, columns = sum(k), gvif = gvif, per_column = gvif^(1 / sum(k)))
  })
  do.call(rbind, rows)
}

# One row per main test result: is it clear after correction, and do the other checks agree?
review_tests <- function(results) {
  key <- paste(results$id, results$term)
  clear <- results$p_holm_family < .05
  main <- results$scenario == "available_case" & results$scope == "primary"
  rows <- lapply(which(main), function(i) {
    others <- clear[key == key[i] & !main]
    data.frame(
      id = results$id[i],
      term = results$term[i],
      effect_label = results$effect_label[i],
      effect = results$effect[i],
      conf_low = results$conf_low[i],
      conf_high = results$conf_high[i],
      p_value = results$p_value[i],
      p_holm_family = results$p_holm_family[i],
      clear = clear[i],
      other_checks = length(others),
      other_checks_agree = sum(others == clear[i]),
      synthetic = TRUE
    )
  })
  do.call(rbind, rows)
}

review_test_counts <- function(summary) {
  share <- summary$clear & summary$effect_label == "Partial eta squared"
  data.frame(
    hypotheses = length(unique(summary$id)),
    results = nrow(summary),
    clear = sum(summary$clear),
    lost_by_correction = sum(summary$p_value < .05 & !summary$clear),
    changed_by_other_checks = sum(summary$other_checks_agree < summary$other_checks),
    clear_but_below_one_percent = sum(share & summary$effect < .01),
    synthetic = TRUE
  )
}

# config/claims.csv names the file, row and column behind every published number.
review_claims <- function(root) {
  claims <- utils::read.csv(
    file.path(root, "config/claims.csv"),
    colClasses = c(shown = "character", filter = "character"),
    encoding = "UTF-8"
  )
  tables <- lapply(stats::setNames(nm = unique(claims$file)), function(f) {
    utils::read.csv(file.path(root, f))
  })
  claims$found <- vapply(seq_len(nrow(claims)), function(i) {
    x <- claims[i, ]
    d <- tables[[x$file]]
    for (rule in strsplit(x$filter, ";", fixed = TRUE)[[1]]) {
      part <- strsplit(rule, "=", fixed = TRUE)[[1]]
      if (!part[1] %in% names(d)) stop("Claim ", x$id, ": no column ", part[1], call. = FALSE)
      d <- d[as.character(d[[part[1]]]) == part[2], , drop = FALSE]
    }
    columns <- strsplit(x$column, "|", fixed = TRUE)[[1]]
    if (nrow(d) != 1L || !all(columns %in% names(d))) {
      stop("Claim ", x$id, " does not lead to exactly one saved value.", call. = FALSE)
    }
    value <- x$scale * as.numeric(unlist(d[columns]))
    paste(formatC(value, format = "f", digits = x$digits, big.mark = ","), collapse = "|")
  }, "")
  claims$text <- vapply(seq_len(nrow(claims)), function(i) {
    text <- claims$claim[i]
    value <- strsplit(claims$found[i], "|", fixed = TRUE)[[1]]
    for (j in seq_along(value)) text <- gsub(paste0("{", j, "}"), value[j], text, fixed = TRUE)
    text
  }, "")
  claims
}

review_table <- function(d) {
  row <- function(x) paste0("| ", paste(x, collapse = " | "), " |")
  c(row(names(d)), row(rep("---", ncol(d))), apply(d, 1, row))
}

review_report <- function(claims, bands, size, overlap, counts, check, curved) {
  n <- function(x, digits = 0) {
    text <- formatC(x, format = "f", digits = digits, big.mark = ",")
    sub("^-(0[.]?0*)$", "\\1", text)
  }
  value <- function(name) size$value[size$measure == name]
  large <- bands[bands$part == "training", ]
  small <- bands[bands$part == "validation", ]
  worst <- overlap[order(-overlap$per_column), ][1:4, ]
  areas <- unique(check$area)
  lines <- c(
    "# Statistical review",
    "",
    "All records are synthetic. Written by `R/review_pipeline.R` from saved results. Nothing here changes a model, and no test record was read for this page.",
    "",
    "## Result",
    "",
    sprintf(
      "- **The calculations hold.** A second program, written in Python without the R code, calculated %s values again from the raw data and the saved split. All agree.",
      n(nrow(check))
    ),
    sprintf(
      "- **The marks model breaks two assumptions.** It treats the effect of preparation days as a straight line, but it is curved. With squared inputs, the error on validation records would be %s marks instead of %s marks. For estimates below 50 marks, the 95%% range holds %s%% of the marks.",
      n(curved[["full_curved"]], 2), n(curved[["step_aic"]], 2), n(100 * value("inside_below_50_validation"), 1)
    ),
    sprintf(
      "- **%d of %d test results are clear after correction for many tests.** %d more was clear only before the correction. No verdict changes with other ways to treat missing values, outliers or uneven spread.",
      counts$clear, counts$results, counts$lost_by_correction
    ),
    "- **The test records are used up.** They give a fair picture of the saved models, but not of any new one. See [the history](../docs/test_set_history.md).",
    "",
    "## Claims and evidence",
    "",
    "Each number below is read from the named file when this page is written. A test fails if a file, a row or a number changes. The list is in `config/claims.csv`.",
    ""
  )
  for (topic in unique(claims$topic)) {
    d <- claims[claims$topic == topic, ]
    name <- basename(d$file)
    lines <- c(
      lines, paste("###", topic), "",
      review_table(
        data.frame(
          Claim = d$text,
          "Based on" = d$basis,
          Limit = d$limit,
          Evidence = sprintf("[%s](../%s)", name, d$file),
          check.names = FALSE
        )
      ),
      ""
    )
  }
  c(
    lines,
    "## The marks model: broken assumptions",
    "",
    sprintf(
      "Two checks on the training records fail clearly: the spread of the errors is uneven (p = %s), and the model misses a curve (p = %s). With %s records, even tiny problems give very small p-values, so their size matters more.",
      format(value("uneven_spread_p"), digits = 2), format(value("missed_curve_p"), digits = 2),
      n(value("training_records"))
    ),
    "",
    sprintf(
      "The curve test looks only at the final estimate. There, a curve would explain just %s percentage points more of the variation. The [model comparison](model_comparison.md) looked at each input and found more, mainly for preparation days: squared inputs lower the error from %s marks to %s marks.",
      n(100 * value("curve_gain"), 2), n(curved[["step_aic"]], 2), n(curved[["full_curved"]], 2)
    ),
    "",
    "Errors by estimated mark. The training part is larger, so its small groups are more reliable; the validation part was not used to fit the model.",
    "",
    review_table(
      data.frame(
        "Estimated mark" = large$band,
        "Records, training" = n(large$records),
        "Average error" = n(large$average_error, 1),
        "Spread" = n(large$spread, 1),
        "Inside 95% range" = paste0(n(100 * large$inside_range, 1), "%"),
        "Records, validation" = n(small$records),
        "Average error, validation" = n(small$average_error, 1),
        "Inside 95% range, validation" = paste0(n(100 * small$inside_range, 1), "%"),
        check.names = FALSE
      )
    ),
    "",
    "Errors and spread are in marks. A negative average error means that the estimates are too high. They are most off at both ends, where few students are. At the top, marks stop at 100 but a straight line does not. The reason at the bottom was not examined.",
    "",
    "What this means:",
    "",
    "- For most estimates, between 40 and 90 marks, the average error is below half a mark.",
    sprintf(
      "- For estimates below 50 marks the 95%% range is slightly too narrow: it holds %s%% of the marks on training records and %s%% on validation records.",
      n(100 * value("inside_below_50_training"), 1), n(100 * value("inside_below_50_validation"), 1)
    ),
    sprintf(
      "- Single extreme records do not drive the model. The largest Cook's distance is %s; values near 1 would be a concern.",
      n(value("largest_cook"), 4)
    ),
    "- The report gives robust intervals for the coefficients. The p-values are still too optimistic, because the inputs were chosen with the same records.",
    "",
    "## Overlapping inputs",
    "",
    "Some inputs carry the same information, so their single coefficients in the failure model are unstable. This matters for explaining the model, much less for predicting. Values above 5 are usually seen as high.",
    "",
    review_table(
      data.frame(
        Input = gsub("_", " ", worst$variable),
        "Variance inflation" = n(worst$per_column, 1),
        check.names = FALSE
      )
    ),
    "",
    "## Hypothesis tests",
    "",
    sprintf(
      "%d hypotheses gave %d results. All were written down before the tests, but after a first look at the data, so they are exploratory. Each has a stated null and alternative hypothesis, a 5%% level, an effect size and, where one exists, a 95%% interval.",
      counts$hypotheses, counts$results
    ),
    "",
    sprintf("- Clear after Holm's correction inside each family of tests: %d.", counts$clear),
    sprintf(
      "- Clear, but explaining less than 1%% of the variation: %d. These differences are real in this file and of little practical use.",
      counts$clear_but_below_one_percent
    ),
    sprintf(
      "- Clear only without the correction: %d (internet access and failing). It is not reported as a finding.",
      counts$lost_by_correction
    ),
    sprintf(
      "- Verdicts that change when missing values, outliers or uneven spread are treated in another way: %d.",
      counts$changed_by_other_checks
    ),
    "- \"Not clear\" does not mean that groups are equal. No test of equality was done.",
    "",
    "All results: [test_summary.csv](../outputs/review/test_summary.csv) and the [inference report](inference_report.md).",
    "",
    "## The second calculation",
    "",
    review_table(
      data.frame(
        Area = areas,
        "Values compared" = vapply(areas, function(a) n(sum(check$area == a)), ""),
        Agree = vapply(areas, function(a) n(sum(as.logical(check$agrees[check$area == a]))), ""),
        check.names = FALSE
      )
    ),
    "",
    "It covers the data checks, all main test results, both final models, their choice of inputs, cross-validation of the failure model, diagnostics, test scores, the new models in the model comparison, the principal components, the Bayesian model, the alert decisions and the check of student groups. It does not cover the trial plan or the weekly simulation.",
    "",
    "For the Bayesian model, a second sampler was written from scratch. Two samplers never give exactly the same numbers, so small differences are allowed: at most 0.1 posterior standard deviations for a mean and 0.25 for the ends of an interval. Shares and costs of alert decisions may differ by 1%, because a few students lie very close to a limit. For the same reason, counts in a group may differ by 3 students or 1%.",
    "",
    "Run it with `python tests/independent/recalculate.py`. Both programs follow the same plan, so a mistake in the plan itself would not show up.",
    "",
    "## What the results do not show",
    "",
    "- The models are not free of overfitting or of the risk of failing on new data. Scores on other kinds of students are unknown.",
    "- No estimate is guaranteed. A single mark is uncertain by about 19 marks either way.",
    "- No input is shown to cause better marks. All links are associations inside a computer-made file.",
    "- No saving was observed. The costs are assumptions, and nobody was helped.",
    "- This is not a working early-warning system. Nobody has checked when each input would be known.",
    "- A clear test result or a narrow interval does not describe real students."
  )
}

run_review <- function(root) {
  read <- function(path) utils::read.csv(file.path(root, "outputs", path))
  out <- file.path(root, "outputs/review")
  dir.create(out, showWarnings = FALSE)
  check <- read("review/independent_check.csv")
  if (!all(as.logical(check$agrees))) {
    stop("The second calculation does not agree; see independent_check.csv", call. = FALSE)
  }
  load_predictive_modules(root, envir = globalenv())
  records <- readRDS(file.path(root, "outputs/data_quality/undergraduate_non_imputed.rds"))
  split <- read("models/split_manifest.csv")
  stopifnot(identical(split$student_id, records$student_id))
  parts <- list(
    training = records[split$partition == "train", ],
    validation = records[split$partition == "validation", ]
  )
  rm(records)
  marks <- readRDS(file.path(root, "outputs/models/linear_model.rds"))
  risk <- readRDS(file.path(root, "outputs/models/logistic_model.rds"))
  bands <- do.call(rbind, lapply(names(parts), function(p) {
    d <- parts[[p]]
    estimate <- predict_exam_score(marks, d[, marks$recipe$predictors, drop = FALSE])
    review_bands(d$exam_score, estimate, p)
  }))
  inside_below_50 <- function(p) {
    z <- bands[bands$part == p & bands$band %in% REVIEW_BAND_NAMES[1:3], ]
    sum(z$records * z$inside_range) / sum(z$records)
  }
  X <- stats::model.matrix(risk$fit)[, -1]
  map <- risk$recipe$column_map
  overlap <- review_overlap(X, map$variable[match(colnames(X), map$column)])
  saved <- read("models/regression_summary.csv")
  pick <- function(name) saved$value[saved$metric == name]
  size <- data.frame(
    measure = c(
      "training_records", "curve_gain", "missed_curve_p", "uneven_spread_p", "largest_cook",
      "adjusted_r2", "inside_below_50_training", "inside_below_50_validation"
    ),
    value = c(
      pick("n"), review_curve_gain(marks$fit), pick("reset_p"), pick("heteroscedasticity_p"),
      pick("max_cook"), pick("train_adjusted_r2"),
      inside_below_50("training"), inside_below_50("validation")
    ),
    synthetic = TRUE
  )
  tests <- review_tests(read("inference/statistical_inference_results.csv"))
  counts <- review_test_counts(tests)
  write_table(bands, file.path(out, "mark_bands.csv"))
  write_table(size, file.path(out, "assumption_size.csv"))
  write_table(overlap, file.path(out, "input_overlap.csv"))
  write_table(tests, file.path(out, "test_summary.csv"))
  write_table(counts, file.path(out, "test_counts.csv"))
  claims <- review_claims(root)
  old <- claims$id[claims$found != claims$shown]
  if (length(old)) {
    stop("Claims no longer match the saved results: ", paste(old, collapse = ", "), call. = FALSE)
  }
  compared <- read("comparison/model_comparison.csv")
  compared <- compared[compared$kind == "regression", ]
  curved <- stats::setNames(compared$validation, compared$model)
  text <- review_report(claims, bands, size, overlap, counts, check, curved)
  con <- file(file.path(root, "reports/statistical_review.md"), "wb")
  on.exit(close(con))
  writeLines(enc2utf8(text), con, useBytes = TRUE)
  cat("Statistical review:", nrow(claims), "claims match their saved values.\n")
  invisible(claims)
}
