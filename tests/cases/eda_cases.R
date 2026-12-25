eda_test_cases <- function(root, full, undergraduate, a, bundle) {
  close <- function(x, y, tolerance = 1e-10) {
    stopifnot(isTRUE(all.equal(unname(x), unname(y), tolerance = tolerance)))
  }
  error <- function(expr) {
    caught <- tryCatch({
      force(expr)
      FALSE
    }, error = function(e) TRUE)
    stopifnot(caught)
  }
  walk_calls <- function(x) {
    if (is.call(x)) {
      return(
        c(
          paste(deparse(x[[1]]), collapse = ""),
          unlist(lapply(as.list(x)[-1], walk_calls), use.names = FALSE)
        )
      )
    }
    if (is.expression(x) || is.pairlist(x)) {
      return(unlist(lapply(as.list(x), walk_calls), use.names = FALSE))
    }
    character()
  }
  list(
    "Numerical summaries match independent reference calculations" = function() {
      s <- eda_numeric(c(1, 2, 3, 4, NA))
      close(
        s[
          c("n_total", "n_observed", "n_missing", "mean", "median", "variance", "sd", "minimum", "maximum", "range", "q1", "q3", "iqr", "p05", "p95")
        ],
        c(5, 4, 1, 2.5, 2.5, 5 / 3, sqrt(5 / 3), 1, 4, 3, 1.75, 3.25, 1.5, 1.15, 3.85)
      )
    },
    "Skewness and excess kurtosis definitions match reference moments" = function() {
      s <- eda_numeric(1:4)
      close(s["skewness_g1"], 0)
      close(s["kurtosis_excess_g2"], -1.36)
    },
    "Singleton and empty numeric groups are handled" = function() {
      s <- eda_numeric(7)
      stopifnot(is.na(s["sd"]), is.na(s["variance"]), s["mean"] == 7)
      z <- eda_numeric(numeric())
      stopifnot(z["n_total"] == 0, z["n_missing"] == 0, all(is.na(z[4:length(z)])))
    },
    "All-missing summary retains denominator without infinities" = function() {
      s <- eda_numeric(c(NA_real_, NA_real_))
      stopifnot(s["n_missing"] == 2, s["n_observed"] == 0, all(is.na(s[4:length(s)])))
    },
    "Constant columns have zero variance and undefined shape" = function() {
      s <- eda_numeric(rep(3, 5))
      stopifnot(
        s["sd"] == 0, s["variance"] == 0, s["iqr"] == 0, is.na(s["skewness_g1"]),
        is.na(s["kurtosis_excess_g2"])
      )
    },
    "Unsupported types and nonfinite values fail explicitly" = function() {
      error(eda_numeric(c("1", "2")))
      error(eda_numeric(c(1, Inf)))
    },
    "Small-n moment estimators are deliberately undefined" = function() {
      s <- eda_numeric(c(1, 2))
      stopifnot(is.na(s["skewness_g1"]), is.na(s["kurtosis_excess_g2"]))
      close(s["sd"], sqrt(.5))
    },
    "All four cohort descriptive tables have correct effective n" = function() {
      z <- a$numeric[a$numeric$variable == "exam_score", ]
      stopifnot(
        nrow(z) == 4L,
        identical(as.integer(z$n_total), c(100000L, 40248L, 31195L, 9053L)),
        all(z$n_missing == 0)
      )
      p <- a$numeric[
        a$numeric$cohort == "undergraduate" & a$numeric$variable == "attendance_percentage",
      ]
      stopifnot(
        p$n_observed == sum(!is.na(undergraduate$attendance_percentage)),
        p$n_missing == 3911L
      )
    },
    "Categorical percentages include missing in the denominator" = function() {
      d <- undergraduate[1:4, , drop = FALSE]
      d$gender <- c("Female", "Male", "Other", NA)
      z <- eda_category_table(d, "fixture")
      g <- z[z$variable == "gender", ]
      close(g$percentage, rep(25, 4))
      stopifnot(all(g$group_n == 4), all(g$n_distinct_observed == 3))
    },
    "Categorical totals partition each cohort without binary assumptions" = function() {
      z <- a$categories
      keys <- interaction(z$cohort, z$variable, drop = TRUE)
      for (g in split(z, keys)) {
        stopifnot(sum(g$frequency) == g$group_n[1])
        close(sum(g$percentage), 100)
      }
      stopifnot(all(c("Rural", "Suburban", "Urban") %in% z$category))
    },
    "Unexpected categories fail categorical and subgroup summaries" = function() {
      d <- undergraduate[1:4, , drop = FALSE]
      d$gender[1] <- "Invalid"
      error(eda_category_table(d, "fixture"))
      error(eda_subgroups(d, "gender"))
    },
    "Empty subgroup rates stay undefined" = function() {
      d <- undergraduate[FALSE, , drop = FALSE]
      z <- eda_subgroups(d, "gender")
      stopifnot(all(z$group_n == 0), all(is.na(z$pass_pct)), all(is.na(z$mean)))
    },
    "Subgroup pass rates use subgroup outcome denominators" = function() {
      z <- a$subgroups[a$subgroups$group_n > 0, ]
      close(z$pass_pct, 100 * z$pass / z$pass_outcome_n)
      stopifnot(all(z$pass + z$fail == z$group_n))
      for (n in unique(z$variable)) stopifnot(sum(z$group_n[z$variable == n]) == 40248L)
    },
    "Recorded outcomes agree with score threshold and computed percentages" = function() {
      stopifnot(
        all(
          undergraduate$pass_status ==
            ifelse(undergraduate$exam_score >= eda_config()$pass_mark, "Pass", "Fail")
        )
      )
      z <- a$outcomes[a$outcomes$cohort == "undergraduate", ]
      close(z$percentage, 100 * c(9053, 31195) / 40248)
      stopifnot(sum(z$n) == 40248L)
    },
    "IQR fences and outlier directions match reference example" = function() {
      z <- eda_outlier_vector(c(1, 2, 3, 4, 100, NA))
      close(
        z[
          c("q1", "q3", "iqr", "lower_fence", "upper_fence", "lower_outliers", "upper_outliers", "outliers", "outlier_pct")
        ],
        c(2, 4, 2, -1, 7, 0, 1, 1, 20)
      )
    },
    "Constant and all-missing outlier groups are safe" = function() {
      z <- eda_outlier_vector(rep(3, 4))
      stopifnot(z["outliers"] == 0, z["lower_fence"] == 3)
      s <- eda_outlier_vector(c(NA_real_, NA_real_))
      stopifnot(s["n_observed"] == 0, s["n_missing"] == 2, is.na(s["outlier_pct"]))
    },
    "Actual score flags preserve original methodology without deletion" = function() {
      z <- a$outliers[a$outliers$cohort == "undergraduate" & a$outliers$variable == "exam_score", ]
      stopifnot(
        z$outliers == 161L,
        z$lower_outliers + z$upper_outliers == 161L,
        nrow(undergraduate) == 40248L,
        all(a$outliers$invalid_range_n == 0)
      )
    },
    "Correlation matrices are symmetric with valid eligible diagonals" = function() {
      for (x in list(a$pearson, a$spearman, a$predictor_pearson)) {
        close(x$correlation, t(x$correlation))
        close(diag(x$correlation), rep(1, nrow(x$correlation)))
        close(x$n, t(x$n))
      }
    },
    "Constant and all-missing correlations are NA including diagonals" = function() {
      d <- data.frame(x = 1:4, y = 2 * (1:4), constant = rep(1, 4), absent = rep(NA_real_, 4))
      x <- eda_correlations(d)
      close(x$correlation["x", "y"], 1)
      stopifnot(
        all(is.na(x$correlation["constant", ])), all(is.na(x$correlation["absent", ])),
        x$n["x", "absent"] == 0
      )
    },
    "Insufficient complete pairs are undefined rather than perfect" = function() {
      d <- data.frame(x = c(1, 2, NA), y = c(2, 3, 4))
      s <- eda_correlations(d)
      stopifnot(s$n["x", "y"] == 2, is.na(s$correlation["x", "y"]))
    },
    "Pairwise n and correlations match direct available-case calculations" = function() {
      x <- undergraduate$previous_gpa
      y <- undergraduate$exam_score
      ok <- !is.na(x) & !is.na(y)
      stopifnot(a$pearson$n["previous_gpa", "exam_score"] == sum(ok))
      close(a$pearson$correlation["previous_gpa", "exam_score"], stats::cor(x[ok], y[ok]))
    },
    "Spearman describes rank association independently of Pearson" = function() {
      d <- data.frame(x = 1:5, y = (1:5)^2)
      r <- eda_correlations(d, method = "spearman")
      close(r$correlation["x", "y"], 1)
      stopifnot(eda_correlations(d)$correlation["x", "y"] < 1)
    },
    "Candidate-only views exclude every forbidden role" = function() {
      vars <- rownames(a$predictor_pearson$correlation)
      p <- leakage_policy()
      stopifnot(
        all(p$role[match(vars, p$variable)] == "candidate_predictor"),
        !any(
          c(
            "student_id", "education_level", "exam_score", "pass_status", "performance_grade",
            "performance_level", "questions_correct", "questions_attempted"
          ) %in% vars
        )
      )
    },
    "Exploratory correlation display does not approve or discard features" = function() {
      p <- leakage_policy()
      stopifnot(!any(p$early_warning_eligible))
      r <- a$ranking
      stopifnot(
        nrow(r) == length(names(undergraduate)[vapply(undergraduate, is.numeric, logical(1))]) - 1L,
        all(r$display_filter_only)
      )
    },
    "Sampling is deterministic without replacement and restores RNG" = function() {
      set.seed(123)
      before <- get(".Random.seed", .GlobalEnv)
      x <- eda_sample(undergraduate)
      stopifnot(identical(before, get(".Random.seed", .GlobalEnv)))
      y <- eda_sample(undergraduate)
      stopifnot(
        identical(x$student_id, y$student_id),
        !anyDuplicated(x$student_id),
        nrow(x) == 5000L,
        identical(x$student_id, a$sample_ids$student_id)
      )
    },
    "Missingness patterns and complete cases reconcile to Phase 1" = function() {
      for (n in c("full", "undergraduate")) {
        z <- a$missing$patterns[a$missing$patterns$cohort == n, ]
        m <- a$missing$complete[a$missing$complete$cohort == n, ]
        stopifnot(sum(z$n) == m$group_n, m$complete_n + m$incomplete_n == m$group_n)
      }
      stopifnot(
        sum(a$missing$summary$missing[a$missing$summary$cohort == "undergraduate"]) == 19608L
      )
    },
    "Missing-indicator relationship denominators partition each field" = function() {
      d <- a$missing$relationships
      for (n in unique(d$variable)) stopifnot(sum(d$group_n[d$variable == n]) == 40248L)
    },
    "Display bins use all observed pairs without model fitting" = function() {
      for (n in unique(a$bins$variable)) {
        d <- a$bins[a$bins$variable == n, ]
        stopifnot(sum(d$n) == sum(!is.na(undergraduate[[n]]) & !is.na(undergraduate$exam_score)))
      }
    },
    "Exactly twenty figures exist in both publication formats" = function() {
      ids <- bundle$metadata$id
      stopifnot(length(ids) == 20L)
      for (id in ids) {
        for (ext in c("png", "pdf")) {
          p <- file.path(root, "outputs/eda/figures", paste0(id, ".", ext))
          stopifnot(file.exists(p), file.info(p)$size > 1000)
        }
      }
    },
    "Figure files have PNG and PDF signatures" = function() {
      for (id in bundle$metadata$id) {
        p <- file.path(root, "outputs/eda/figures", paste0(id, ".png"))
        stopifnot(identical(readBin(p, "raw", 8), as.raw(c(137, 80, 78, 71, 13, 10, 26, 10))))
        pdf <- file.path(root, "outputs/eda/figures", paste0(id, ".pdf"))
        stopifnot(rawToChar(readBin(pdf, "raw", 4)) == "%PDF")
      }
    },
    "Plot metadata contains units questions supporting values and limits" = function() {
      m <- bundle$metadata
      for (n in c(
          "question", "evidence", "support", "interpretation", "limitation", "x_label", "y_label",
          "caption"
        )) {
        stopifnot(all(nzchar(m[[n]])))
      }
      stopifnot(
        all(grepl("Synthetic", m$caption)),
        grepl("10-100", eda_label("time_management_score"))
      )
    },
    "Figure rendering produced no silently discarded-observation warnings" = function() {
      z <- utils::read.csv(file.path(root, "outputs/eda/figure_warnings.csv"))
      stopifnot(nrow(z) == 0L)
    },
    "Exported tables reproduce computed data" = function() {
      z <- utils::read.csv(file.path(root, "outputs/eda/tables/numerical_descriptives.csv"))
      stopifnot(nrow(z) == nrow(a$numeric))
      close(z$mean, a$numeric$mean)
      s <- utils::read.csv(file.path(root, "outputs/eda/tables/subgroups.csv"))
      close(s$pass_pct, a$subgroups$pass_pct)
    },
    "Report includes all figures and measured outcome evidence" = function() {
      lines <- readLines(file.path(root, "reports/eda_report.md"))
      text <- paste(lines, collapse = "\n")
      stopifnot(
        length(grep("^## [0-9]+[.]", lines)) == 16L,
        all(
          vapply(
            bundle$metadata$id,
            function(id) grepl(paste0(id, ".png"), text, fixed = TRUE),
            logical(1)
          )
        ),
        grepl(sprintf("%.5f", 100 * 9053 / 40248), text, fixed = TRUE),
        grepl("run_analysis.R --step=exploration", text, fixed = TRUE)
      )
      for (e in bundle$metadata$evidence) {
        stopifnot(all(file.exists(file.path(root, eda_evidence_paths(e)))))
      }
    },
    "No unauthorized model hypothesis or imputation-fitting calls in EDA modules" = function() {
      files <- list.files(file.path(root, "R"), pattern = "^eda_.*[.]R$", full.names = TRUE)
      calls <- unlist(lapply(files, function(f) walk_calls(parse(f))), use.names = FALSE)
      banned <- c(
        "lm", "glm", "aov", "t.test", "prop.test", "chisq.test", "cor.test", "prcomp", "stan_glm",
        "stepAIC", "train", "fit_preprocessor", "setwd"
      )
      simple <- sub("^.*::", "", calls)
      stopifnot(!any(simple %in% banned), !any(grepl("geom_smooth", calls)))
    },
    "Existing Phase 1 suite remains exactly thirty-eight passing cases" = function() {
      z <- utils::read.csv(file.path(root, "outputs/data_quality/tests.csv"))
      stopifnot(nrow(z) == 38L, all(z$status == "PASS"))
    },
    "Non-imputed undergraduate artifact is unchanged by EDA" = function() {
      saved <- readRDS(file.path(root, "outputs/data_quality/undergraduate_non_imputed.rds"))
      stopifnot(
        identical(saved, undergraduate),
        identical(colSums(is.na(saved)), colSums(is.na(undergraduate)))
      )
    }
  )
}
