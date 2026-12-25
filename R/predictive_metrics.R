p4_regression_metrics <- function(y, p, interval = NULL) {
  stopifnot(length(y) == length(p), length(y) > 0, all(is.finite(y)), all(is.finite(p)))
  sse <- sum((y - p)^2)
  sst <- sum((y - mean(y))^2)
  c(
    rmse = sqrt(mean((y - p)^2)),
    mae = mean(abs(y - p)),
    r2 = if (sst > 0) 1 - sse / sst else NA_real_,
    pi_coverage = if (is.null(interval)) NA_real_ else mean(y >= interval[, 1] & y <= interval[, 2]),
    pi_mean_width = if (is.null(interval)) NA_real_ else mean(interval[, 2] - interval[, 1]),
    out_of_range = sum(p < 0 | p > 100)
  )
}

p4_event <- function(y) {
  if (is.numeric(y) && all(y %in% c(0, 1))) return(as.integer(y))
  if (anyNA(y) || !all(as.character(y) %in% c("Fail", "Pass"))) {
    stop("Only Fail/Pass outcomes or explicit 0/1 accepted")
  }
  as.integer(as.character(y) == "Fail")
}

p4_curves <- function(y, p) {
  y <- p4_event(y)
  stopifnot(length(p) == length(y), all(is.finite(p) & p >= 0 & p <= 1))
  ord <- order(p, decreasing = TRUE)
  p <- p[ord]
  y <- y[ord]
  ends <- which(!duplicated(p, fromLast = TRUE))
  positives <- sum(y)
  negatives <- length(y) - positives
  tp <- cumsum(y)[ends]
  fp <- ends - tp
  data.frame(
    threshold = c(Inf, p[ends]),
    tpr = c(0, if (positives) tp / positives else rep(NA, length(tp))),
    fpr = c(0, if (negatives) fp / negatives else rep(NA, length(fp))),
    recall = c(0, if (positives) tp / positives else rep(NA, length(tp))),
    precision = c(1, tp / ends)
  )
}

p4_classification_metrics <- function(y, p, threshold = .5) {
  y <- p4_event(y)
  stopifnot(length(p) == length(y), length(y) > 0, all(is.finite(p) & p >= 0 & p <= 1))
  pred <- as.integer(p >= threshold)
  tp <- sum(pred == 1 & y == 1)
  fp <- sum(pred == 1 & y == 0)
  tn <- sum(pred == 0 & y == 0)
  fn <- sum(pred == 0 & y == 1)
  ratio <- function(a, b) if (b > 0) a / b else NA_real_
  recall <- ratio(tp, tp + fn)
  specificity <- ratio(tn, tn + fp)
  curves <- p4_curves(y, p)
  auc <- if (sum(y) > 0 && sum(1 - y) > 0) {
    (sum(rank(p, ties.method = "average")[y == 1]) - sum(y) * (sum(y) + 1) / 2) /
      (sum(y) * sum(1 - y))
  } else {
    NA_real_
  }
  ap <- if (sum(y) > 0) sum(diff(curves$recall) * curves$precision[-1]) else NA_real_
  clipped <- pmin(pmax(p, 1e-15), 1 - 1e-15)
  c(
    accuracy = mean(pred == y),
    fail_recall = recall,
    fail_precision = ratio(tp, tp + fp),
    specificity = specificity,
    fail_f1 = ratio(2 * tp, 2 * tp + fp + fn),
    balanced_accuracy = mean(c(recall, specificity)),
    roc_auc = auc,
    pr_auc_average_precision = ap,
    log_loss = -mean(y * log(clipped) + (1 - y) * log1p(-clipped)),
    brier = mean((p - y)^2),
    tp = tp,
    fp = fp,
    tn = tn,
    fn = fn,
    prevalence = mean(y)
  )
}

p4_calibration <- function(y, p) {
  y <- p4_event(y)
  q <- stats::qlogis(pmin(pmax(p, 1e-15), 1 - 1e-15))
  if (length(unique(y)) < 2) return(c(citl = NA, joint_intercept = NA, slope = NA))
  intercept <- stats::glm(y ~ 1 + offset(q), family = stats::binomial())
  if (stats::sd(q) < 1e-12) {
    return(c(citl = unname(stats::coef(intercept)[1]), joint_intercept = NA, slope = NA))
  }
  fit <- stats::glm(y ~ q, family = stats::binomial())
  c(
    citl = unname(stats::coef(intercept)[1]),
    joint_intercept = unname(stats::coef(fit)[1]),
    slope = unname(stats::coef(fit)[2])
  )
}

p4_reliability <- function(y, p) {
  y <- p4_event(y)
  bin <- cut(p, seq(0, 1, by = .1), include.lowest = TRUE)
  do.call(rbind, lapply(levels(bin), function(g) {
    ok <- bin == g
    n <- sum(ok)
    ci <- if (n) inf_wilson(sum(y[ok]), n) else c(NA, NA)
    data.frame(
      bin = g,
      n = n,
      mean_failure_probability = if (n) mean(p[ok]) else NA,
      observed_failure = if (n) mean(y[ok]) else NA,
      conf_low = ci[1],
      conf_high = ci[2],
      synthetic = TRUE
    )
  }))
}

p4_bootstrap <- function(y, p, kind, interval = NULL, B = 200L, seed = 9104L) {
  fun <- if (kind == "regression") {
    function(idx) {
      p4_regression_metrics(
        y[idx],
        p[idx],
        if (is.null(interval)) NULL else interval[idx, , drop = FALSE]
      )
    }
  } else {
    function(idx) p4_classification_metrics(y[idx], p[idx])
  }
  point <- fun(seq_along(y))
  boot <- p4_seed(seed, function() replicate(B, fun(sample.int(length(y), replace = TRUE))))
  limits <- t(apply(boot, 1, function(x) {
    if (all(is.na(x))) c(NA, NA) else stats::quantile(x, c(.025, .975), na.rm = TRUE)
  }))
  data.frame(
    metric = names(point),
    estimate = point,
    conf_low = limits[, 1],
    conf_high = limits[, 2],
    valid_resamples = rowSums(!is.na(boot)),
    B = B,
    seed = seed,
    interval = "95% marginal paired-record bootstrap percentile; fixed fitted models; no selection uncertainty",
    synthetic = TRUE,
    row.names = NULL
  )
}
