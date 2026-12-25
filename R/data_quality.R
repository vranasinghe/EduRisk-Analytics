write_table <- function(x, path) utils::write.csv(x, path, row.names = FALSE, na = "")

verify_preservation <- function(root) {
  manifest <- utils::read.csv(
    file.path(root, "config", "input_hashes.csv"),
    stringsAsFactors = FALSE
  )
  actual <- unname(tools::md5sum(file.path(root, manifest$path)))
  manifest$unchanged <- !is.na(actual) & actual == manifest$md5
  if (!all(manifest$unchanged)) {
    stop(
      paste(
        "Input files are missing or were changed:",
        paste(manifest$path[!manifest$unchanged], collapse = ", ")
      ),
      call. = FALSE
    )
  }
  manifest
}

missingness_summary <- function(data, cohort) {
  data.frame(
    cohort = cohort,
    variable = names(data),
    n = nrow(data),
    missing = vapply(data, function(x) sum(is.na(x)), integer(1)),
    missing_pct = 100 * vapply(data, function(x) mean(is.na(x)), numeric(1)),
    stringsAsFactors = FALSE
  )
}

missing_patterns <- function(data, cohort) {
  active <- names(data)[vapply(data, anyNA, logical(1))]
  key <- if (length(active)) {
    apply(is.na(data[active]), 1, function(x) paste(active[x], collapse = "|"))
  } else {
    rep("", nrow(data))
  }
  counts <- table(ifelse(key == "", "[complete]", key))
  data.frame(
    cohort = cohort,
    missing_variables = names(counts),
    n = as.integer(counts),
    percent = 100 * as.integer(counts) / nrow(data),
    stringsAsFactors = FALSE
  )
}

summarize_numeric <- function(data, cohort) {
  vars <- names(data)[vapply(data, is.numeric, logical(1))]
  do.call(rbind, lapply(vars, function(n) {
    x <- data[[n]]
    valid <- x[!is.na(x)]
    if (!length(valid)) {
      return(
        data.frame(
          cohort = cohort,
          variable = n,
          n_observed = 0,
          mean = NA,
          sd = NA,
          min = NA,
          q1 = NA,
          median = NA,
          q3 = NA,
          max = NA,
          zero_count = 0
        )
      )
    }
    data.frame(
      cohort = cohort,
      variable = n,
      n_observed = length(valid),
      mean = mean(valid),
      sd = stats::sd(valid),
      min = min(valid),
      q1 = unname(stats::quantile(valid, .25)),
      median = stats::median(valid),
      q3 = unname(stats::quantile(valid, .75)),
      max = max(valid),
      zero_count = sum(valid == 0)
    )
  }))
}

category_distributions <- function(data, cohort) {
  vars <- names(data)[vapply(data, is.character, logical(1)) & names(data) != "student_id"]
  do.call(rbind, lapply(vars, function(n) {
    x <- data[[n]]
    counts <- table(ifelse(is.na(x), "[MISSING]", x))
    data.frame(
      cohort = cohort,
      variable = n,
      category = names(counts),
      n = as.integer(counts),
      percent = 100 * as.integer(counts) / nrow(data),
      stringsAsFactors = FALSE
    )
  }))
}

write_data_dictionary <- function(contract, path) {
  lines <- c(
    "# Data dictionary — synthetic student examination dataset",
    "",
    "Generated from the Phase 1 contract and observed normalized, non-imputed source data.",
    "Observed type describes R storage after strict token parsing; CSV itself stores text. Bounds/categories describe the documented synthetic generator, not real university eligibility.",
    "No feature is approved for strict early warning until a cutoff and measurement availability are documented. Missing values remain NA in source cohorts.",
    ""
  )
  for (i in seq_len(nrow(contract))) {
    s <- contract[i, ]
    constraint <- if (nzchar(s$categories)) {
      paste("Categories:", s$categories)
    } else if (is.na(s$minimum)) {
      s$constraint_basis
    } else {
      paste("Range:", s$minimum, "to", s$maximum)
    }
    lines <- c(
      lines,
      paste("##", s$variable),
      "",
      s$interpretation,
      "",
      paste0(
        "- Expected type: ", s$expected_type, "; observed normalized type: ", s$observed_type, "."
      ),
      paste0("- ", constraint, ". Basis: ", s$constraint_basis, "."),
      paste0("- Missing-value policy: ", s$missing_policy, "."),
      paste0("- Role: ", s$role, "."),
      paste0("- Before examination: ", s$before_exam, "."),
      paste0("- Leakage risk: ", s$leakage_risk, "."),
      paste0("- Early-warning eligibility: ", s$early_warning_eligible, "; ", s$decision, "."),
      ""
    )
  }
  writeLines(lines, path, useBytes = TRUE)
}

write_quality_outputs <- function(data, undergraduate, root, outdir) {
  dir.create(outdir, recursive = TRUE, showWarnings = FALSE)
  schema <- data_contract()
  schema$observed_type <- vapply(data[schema$variable], typeof, character(1))
  write_table(schema, file.path(root, "config", "data_schema.csv"))
  saveRDS(schema, file.path(root, "config", "data_schema.rds"))
  write_data_dictionary(schema, file.path(root, "docs", "DATA_DICTIONARY.md"))
  write_table(leakage_policy(), file.path(root, "config", "leakage_policy.csv"))
  write_table(attr(data, "ingestion_log"), file.path(outdir, "ingestion_log.csv"))
  issues <- validate_data(data, expected_rows = 100000L)
  write_table(issues, file.path(outdir, "validation_issues.csv"))
  stop_for_issues(issues)
  cohorts <- list(full = data, undergraduate = undergraduate)
  miss <- do.call(rbind, lapply(names(cohorts), function(n) missingness_summary(cohorts[[n]], n)))
  write_table(miss, file.path(outdir, "missingness.csv"))
  patterns <- do.call(rbind, lapply(names(cohorts), function(n) missing_patterns(cohorts[[n]], n)))
  write_table(patterns, file.path(outdir, "missing_patterns.csv"))
  numeric <- do.call(rbind, lapply(names(cohorts), function(n) summarize_numeric(cohorts[[n]], n)))
  write_table(numeric, file.path(outdir, "numeric_summary.csv"))
  categories <- do.call(rbind, lapply(names(cohorts), function(n) {
    category_distributions(cohorts[[n]], n)
  }))
  write_table(categories, file.path(outdir, "category_distributions.csv"))
  summary <- do.call(rbind, lapply(names(cohorts), function(n) {
    d <- cohorts[[n]]
    data.frame(
      cohort = n,
      rows = nrow(d),
      columns = ncol(d),
      duplicate_rows = sum(duplicated(d)),
      duplicate_ids = sum(duplicated(d$student_id)),
      pass = sum(d$pass_status == "Pass"),
      fail = sum(d$pass_status == "Fail"),
      fail_pct = 100 * mean(d$pass_status == "Fail"),
      complete_records = sum(stats::complete.cases(d)),
      missing_cells = sum(is.na(d)),
      synthetic = TRUE
    )
  }))
  write_table(summary, file.path(outdir, "cohort_summary.csv"))
  write_table(attr(undergraduate, "cohort_log"), file.path(outdir, "cohort_filter_log.csv"))
  bins <- seq(0, 100, by = 10)
  histogram <- do.call(rbind, lapply(names(cohorts), function(n) {
    h <- graphics::hist(
      cohorts[[n]]$exam_score,
      breaks = bins,
      plot = FALSE,
      right = FALSE,
      include.lowest = TRUE
    )
    data.frame(
      cohort = n,
      lower = head(h$breaks, -1),
      upper = tail(h$breaks, -1),
      count = h$counts,
      interval = "[lower, upper); final bin includes 100"
    )
  }))
  write_table(histogram, file.path(outdir, "score_distribution.csv"))
  suspicious <- data.frame(
    cohort = "undergraduate",
    rule = c(
      "Age below 18 (synthetic realism concern, not invalid)",
      "Stress at ceiling 10 (generator clipping)",
      "Score equals zero (MAPE would be undefined)"
    ),
    n = c(
      sum(undergraduate$age < 18), sum(undergraduate$stress_level == 10),
      sum(undergraduate$exam_score == 0)
    )
  )
  write_table(suspicious, file.path(outdir, "suspicious_values.csv"))
  saveRDS(undergraduate, file.path(outdir, "undergraduate_non_imputed.rds"), compress = TRUE)
  env <- environment_diagnostics(root)
  write_table(env, file.path(outdir, "dependency_diagnostics.csv"))
  invisible(verify_preservation(root))
  lines <- c(
    "# Data quality report",
    "",
    "Source: original synthetic student_exam_performance.csv. No causal or external-generalization claim is made.",
    "",
    "No observations were imputed or removed for missing predictors; categorical whitespace/blanks were normalized only in memory.",
    "",
    "## Cohort verification",
    ""
  )
  for (i in seq_len(nrow(summary))) {
    s <- summary[i, ]
    lines <- c(
      lines,
      sprintf(
        "- %s: %d rows, %d variables; Pass=%d, Fail=%d (%.5f%% Fail); duplicate rows=%d, duplicate IDs=%d; complete records=%d; missing cells=%d.",
        s$cohort,
        s$rows,
        s$columns,
        s$pass,
        s$fail,
        s$fail_pct,
        s$duplicate_rows,
        s$duplicate_ids,
        s$complete_records,
        s$missing_cells
      )
    )
  }
  lines <- c(lines, "", "## Missingness", "")
  for (i in which(miss$missing > 0)) {
    lines <- c(
      lines,
      sprintf(
        "- %s / %s: %d missing (%.5f%%).", miss$cohort[i], miss$variable[i], miss$missing[i],
        miss$missing_pct[i]
      )
    )
  }
  lines <- c(
    lines,
    "",
    "Joint patterns (including complete rows) are in missing_patterns.csv. Literal NA/Unknown tokens and normalized whitespace counts are in ingestion_log.csv. Device None remains a meaningful category.",
    "",
    "## Validation, distributions and suspicious values",
    "",
    paste(
      "Schema/range/category/outcome/duplicate errors:",
      nrow(issues),
      ". No invalid record was silently removed."
    ),
    "Full education-level and pass/fail distributions are in category_distributions.csv; cohort_filter_log.csv records every exclusion reason. All identifiers are preserved in the non-imputed undergraduate RDS.",
    "All numerical variables, including score quantiles/ranges/zero counts, are summarized in numeric_summary.csv. Score bins/counts are in score_distribution.csv. These are quality summaries, not Phase 2 inferential analysis.",
    ""
  )
  for (i in seq_len(nrow(suspicious))) {
    lines <- c(
      lines,
      paste0("- ", suspicious$rule[i], ": ", suspicious$n[i], ". Records retained.")
    )
  }
  lines <- c(
    lines,
    "",
    "## Target-derived features and limitations",
    "",
    "Never use student_id, targets exam_score/pass_status, score-derived performance_grade/performance_level or post-exam questions_correct/questions_attempted as early-warning predictors. education_level is a cohort selector. Every candidate remains conditional on verified cutoff availability; see config/leakage_policy.csv.",
    "Pass/grade/performance rules and questions_correct <= questions_attempted are checked. Synthetic generator ranges are enforced, not interpreted as real student population bounds.",
    "No timestamps/repeated measures exist. Single synthetic snapshot cannot establish intervention effectiveness or deployment validity. Exact generator commit/download chain is unknown. Previous Phase 0 explored the full dataset; no future internal holdout can be described as an externally unseen cohort.",
    "No training/validation/test partition, learned source-cohort imputation, PCA, predictive fitting, Bayesian analysis or Shiny work was performed. Missingness mechanism in a real university is unknown.",
    "",
    "See docs/data_provenance.md. Checks/test results are separate from these quality statistics."
  )
  writeLines(lines, file.path(outdir, "DATA_QUALITY_REPORT.md"), useBytes = TRUE)
  invisible(summary)
}
