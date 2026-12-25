eda_missingness <- function(full, undergraduate) {
  cohorts <- list(full = full, undergraduate = undergraduate)
  summary <- do.call(
    rbind,
    lapply(names(cohorts), function(n) missingness_summary(cohorts[[n]], n))
  )
  patterns <- do.call(rbind, lapply(names(cohorts), function(n) missing_patterns(cohorts[[n]], n)))
  complete <- do.call(rbind, lapply(names(cohorts), function(n) {
    d <- cohorts[[n]]
    count <- sum(stats::complete.cases(d))
    data.frame(
      cohort = n,
      group_n = nrow(d),
      complete_n = count,
      incomplete_n = nrow(d) - count,
      complete_pct = 100 * count / nrow(d)
    )
  }))
  active <- names(undergraduate)[vapply(undergraduate, anyNA, logical(1))]
  relationships <- do.call(rbind, lapply(active, function(n) {
    do.call(rbind, lapply(c(FALSE, TRUE), function(missing) {
      d <- undergraduate[is.na(undergraduate[[n]]) == missing, , drop = FALSE]
      data.frame(
        variable = n,
        indicator = if (missing) "Missing" else "Observed",
        group_n = nrow(d),
        n_score = sum(!is.na(d$exam_score)),
        score_mean = if (nrow(d)) mean(d$exam_score, na.rm = TRUE) else NA_real_,
        pass_outcome_n = sum(!is.na(d$pass_status)),
        pass_pct = if (nrow(d)) 100 * mean(d$pass_status == "Pass", na.rm = TRUE) else NA_real_
      )
    }))
  }))
  list(
    summary = summary,
    patterns = patterns,
    complete = complete,
    relationships = relationships,
    ingestion = attr(full, "ingestion_log")
  )
}
