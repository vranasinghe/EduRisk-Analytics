eda_subgroups <- function(data, variables, cohort = "undergraduate") {
  contract <- data_contract()
  if (any(!variables %in% contract$variable)) {
    stop("Subgroup variable is outside the data contract.", call. = FALSE)
  }
  rows <- list()
  for (n in variables) {
    s <- contract[contract$variable == n, ]
    x <- data[[n]]
    allowed <- if (nzchar(s$categories)) {
      strsplit(s$categories, "|", fixed = TRUE)[[1]]
    } else if (n %in% c("internet_access", "private_tuition")) {
      c("0", "1")
    } else {
      stop("Subgroups must use documented categorical variables.", call. = FALSE)
    }
    if (any(!is.na(x) & !as.character(x) %in% allowed)) {
      stop(paste("Unexpected categorical value in", n), call. = FALSE)
    }
    group <- ifelse(is.na(x), "[MISSING]", as.character(x))
    for (g in c(allowed, "[MISSING]")) {
      d <- data[group == g, , drop = FALSE]
      observed <- sum(!is.na(d$pass_status))
      if (any(!is.na(d$pass_status) & !d$pass_status %in% c("Fail", "Pass"))) {
        stop("Unexpected pass status.", call. = FALSE)
      }
      rows[[length(rows) + 1L]] <- data.frame(
        cohort = cohort,
        variable = n,
        category = g,
        group_n = nrow(d),
        pass_outcome_n = observed,
        pass = sum(d$pass_status == "Pass", na.rm = TRUE),
        fail = sum(d$pass_status == "Fail", na.rm = TRUE),
        pass_pct = if (observed) {
          100 * mean(d$pass_status[!is.na(d$pass_status)] == "Pass")
        } else {
          NA_real_
        },
        as.list(eda_numeric(d$exam_score)),
        stringsAsFactors = FALSE,
        row.names = NULL
      )
    }
  }
  do.call(rbind, rows)
}
