filter_undergraduates <- function(data, expected_n = NULL) {
  if (!all(c("student_id", "education_level", "pass_status") %in% names(data))) {
    stop("Cohort filtering requires student_id, education_level and pass_status.", call. = FALSE)
  }
  if (anyNA(data$education_level) ||
      any(!data$education_level %in% c("High School", "Undergraduate"))) {
    stop("Invalid or missing education_level: no records were silently excluded.", call. = FALSE)
  }
  if (anyNA(data$student_id) || anyDuplicated(data$student_id)) {
    stop("Cohort source requires unique, nonmissing identifiers.", call. = FALSE)
  }
  keep <- data$education_level == "Undergraduate"
  out <- data[keep, , drop = FALSE]
  rownames(out) <- NULL
  attr(out, "ingestion_log") <- NULL
  attr(out, "cohort_log") <- data.frame(
    reason = c("Retained Undergraduate", "Excluded High School", "Excluded invalid records"),
    n = c(sum(keep), sum(!keep), 0L)
  )
  if (!is.null(expected_n) && nrow(out) != expected_n) {
    stop("Unexpected undergraduate population size.", call. = FALSE)
  }
  out
}
