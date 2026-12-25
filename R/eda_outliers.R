eda_outlier_vector <- function(x) {
  s <- eda_numeric(x)
  valid <- x[!is.na(x)]
  if (!length(valid)) {
    return(
      c(
        n_observed = 0,
        n_missing = length(x),
        q1 = NA,
        q3 = NA,
        iqr = NA,
        lower_fence = NA,
        upper_fence = NA,
        lower_outliers = 0,
        upper_outliers = 0,
        outliers = 0,
        outlier_pct = NA
      )
    )
  }
  lower <- s["q1"] - 1.5 * s["iqr"]
  upper <- s["q3"] + 1.5 * s["iqr"]
  low <- sum(valid < lower)
  high <- sum(valid > upper)
  c(
    n_observed = length(valid),
    n_missing = sum(is.na(x)),
    q1 = unname(s["q1"]),
    q3 = unname(s["q3"]),
    iqr = unname(s["iqr"]),
    lower_fence = unname(lower),
    upper_fence = unname(upper),
    lower_outliers = low,
    upper_outliers = high,
    outliers = low + high,
    outlier_pct = 100 * (low + high) / length(valid)
  )
}

eda_outliers <- function(data, cohort) {
  vars <- names(data)[vapply(data, is.numeric, logical(1))]
  contract <- data_contract()
  do.call(rbind, lapply(vars, function(n) {
    x <- data[[n]]
    s <- contract[contract$variable == n, ]
    data.frame(
      cohort = cohort,
      variable = n,
      as.list(eda_outlier_vector(x)),
      invalid_range_n = sum(!is.na(x) & (!is.finite(x) | x < s$minimum | x > s$maximum)),
      interpretation = if (n %in% c("internet_access", "private_tuition")) {
        "Binary code: fences are not an anomaly diagnosis"
      } else {
        "Statistical flag only; retain all observations"
      },
      row.names = NULL
    )
  }))
}
