eda_correlations <- function(
  data,
  variables = names(data)[vapply(data, is.numeric, logical(1))],
  method = "pearson",
  min_pairs = 3L
) {
  if (!method %in% c("pearson", "spearman")) {
    stop("Use Pearson or Spearman descriptively.", call. = FALSE)
  }
  if (!all(variables %in% names(data)) || any(!vapply(data[variables], is.numeric, logical(1)))) {
    stop("Correlation variables must be numerical columns.", call. = FALSE)
  }
  if (any(vapply(data[variables], function(x) any(!is.na(x) & !is.finite(x)), logical(1)))) {
    stop("Validate nonfinite values before correlation.", call. = FALSE)
  }
  r <- matrix(NA_real_, length(variables), length(variables), dimnames = list(variables, variables))
  counts <- r
  for (i in seq_along(variables)) {
    for (j in seq_len(i)) {
      x <- data[[variables[i]]]
      y <- data[[variables[j]]]
      ok <- !is.na(x) & !is.na(y)
      n <- sum(ok)
      counts[i, j] <- counts[j, i] <- n
      if (n >= min_pairs && stats::sd(x[ok]) > 0 && stats::sd(y[ok]) > 0) {
        r[i, j] <- r[j, i] <- stats::cor(x[ok], y[ok], method = method)
      }
    }
  }
  list(
    correlation = r,
    n = counts,
    method = method,
    min_pairs = min_pairs,
    missingness = "Pairwise complete; constant/insufficient pairs -> NA"
  )
}

eda_cor_long <- function(object) {
  grid <- expand.grid(
    variable_x = rownames(object$correlation),
    variable_y = colnames(object$correlation),
    stringsAsFactors = FALSE
  )
  grid$correlation <- as.vector(object$correlation)
  grid$n_pairs <- as.integer(as.vector(object$n))
  grid$method <- object$method
  grid
}

eda_predictor_numeric <- function(data) {
  p <- leakage_policy()
  p$variable[
    p$role == "candidate_predictor" & p$variable %in% names(data)[vapply(data, is.numeric, logical(1))]
  ]
}

eda_score_ranking <- function(pearson, spearman) {
  vars <- setdiff(rownames(pearson$correlation), "exam_score")
  p <- leakage_policy()
  out <- data.frame(
    variable = vars,
    pearson = pearson$correlation[vars, "exam_score"],
    spearman = spearman$correlation[vars, "exam_score"],
    n_pairs = as.integer(pearson$n[vars, "exam_score"]),
    role = p$role[match(vars, p$variable)],
    display_filter_only = TRUE,
    row.names = NULL
  )
  out[order(-abs(out$pearson), na.last = TRUE), , drop = FALSE]
}
