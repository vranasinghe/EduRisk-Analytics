# Cost-based alert policies. The event is Fail and P(Fail) is used throughout. Costs are
# illustrative units, not money. This file only turns probabilities into alerts and counts their
# cost; it fits nothing.
DECISION_POLICIES <- c("default_050", "youden", "min_cost", "analytic", "alert_all", "alert_none")

# Read the frozen settings; stop if the protocol or settings changed after freezing.
decision_config <- function(root) {
  freeze <- utils::read.csv(
    file.path(root, "outputs/decision/protocol_freeze.csv"),
    stringsAsFactors = FALSE
  )
  if (!identical(unname(tools::md5sum(file.path(root, freeze$path))), freeze$md5)) {
    stop("Phase 9 protocol or settings changed after it was frozen", call. = FALSE)
  }
  z <- utils::read.csv(
    file.path(root, "config/phase9_decision_settings.csv"),
    stringsAsFactors = FALSE,
    colClasses = "character"
  )
  value <- stats::setNames(strsplit(z$value, "|", fixed = TRUE), z$key)
  s <- lapply(value[names(value) != "version"], as.numeric)
  s$cutoff <- decision_cutoff(s$cost_missed_failure, s$cost_false_alert)
  list(settings = s, frozen = freeze$md5)
}

# ---- Costs and alerts -------------------------------------------------------------------------

# Risk at which an alert and no alert have the same expected cost. effectiveness: share of the
# missed-failure cost that an alert prevents. every_alert: charge the alert cost for failing
# students too. help: cost of support, added to every alert. Inf: an alert never pays.
decision_cutoff <- function(missed, false, effectiveness = 1, every_alert = FALSE, help = 0) {
  if (!all(is.finite(c(missed, false))) || any(c(missed, false) <= 0)) {
    stop("Costs must be positive numbers", call. = FALSE)
  }
  if (!all(is.finite(effectiveness)) || any(effectiveness <= 0 | effectiveness > 1)) {
    stop("Effectiveness must be above 0 and at most 1", call. = FALSE)
  }
  if (!all(is.finite(help)) || any(help < 0) || (every_alert && any(help > 0))) {
    stop("Cost of support must be zero or more", call. = FALSE)
  }
  if (every_alert) {
    pmin(1, false / (missed * effectiveness))
  } else {
    k <- (false + help) / (false + missed * effectiveness)
    ifelse(k > 1, Inf, k)
  }
}

# Alert at or above the cut-off, for at most `capacity` (a share) of students, highest risk first.
# Ties are ordered by id.
decision_alert <- function(p, cutoff, capacity = 1, id = seq_along(p)) {
  if (!length(p) || any(!is.finite(p)) || any(p < 0 | p > 1)) {
    stop("Probabilities must be between 0 and 1", call. = FALSE)
  }
  stopifnot(
    length(cutoff) == 1L, !is.na(cutoff), capacity > 0, capacity <= 1, length(id) == length(p)
  )
  alert <- p >= cutoff
  if (capacity < 1) {
    allowed <- logical(length(p))
    allowed[order(-p, id)[seq_len(floor(capacity * length(p) + 1e-9))]] <- TRUE
    alert <- alert & allowed
  }
  alert
}

decision_loss <- function(
  actual,
  alert,
  missed,
  false,
  effectiveness = 1,
  every_alert = FALSE,
  help = 0
) {
  y <- p4_event(actual)
  stopifnot(length(alert) == length(y), !anyNA(alert))
  ifelse(
    y == 1,
    ifelse(alert, (1 - effectiveness) * missed + if (every_alert) false else 0, missed),
    ifelse(alert, false, 0)
  ) + ifelse(alert, help, 0)
}

decision_summary <- function(actual, alert, missed, false) {
  y <- p4_event(actual)
  n <- length(y)
  caught <- sum(y == 1 & alert)
  wrong <- sum(y == 0 & alert)
  total <- sum(decision_loss(y, alert, missed, false))
  data.frame(
    students = n,
    failing = sum(y),
    alerts = sum(alert),
    alert_share = mean(alert),
    caught = caught,
    missed_failures = sum(y) - caught,
    false_alerts = wrong,
    recall = caught / sum(y),
    precision = if (any(alert)) caught / sum(alert) else NA_real_,
    total_cost = total,
    cost_per_1000 = 1000 * total / n
  )
}

# Posterior expected loss worked out draw by draw (rows = draws, columns = students). The loss is
# linear in the risk, so this must agree with comparing the posterior mean with the formula
# cut-off.
decision_posterior_action <- function(draws, missed, false) {
  colMeans((1 - draws) * false) <= colMeans(draws * missed)
}

# ---- Choosing cut-offs (validation only) ------------------------------------------------------
decision_grid <- function(s) round(seq(s$grid_from, s$grid_to, by = s$grid_step), 10)

# Missed failures and false alerts at every grid cut-off, from counts of failing and passing
# records per interval.
decision_grid_counts <- function(y, p, grid, weight = rep(1, length(y))) {
  bin <- findInterval(p, grid) + 1L
  size <- length(grid) + 1L # bin b: at or above exactly b - 1 grid cut-offs.
  count <- function(w) {
    z <- numeric(size)
    t <- rowsum(w, bin)
    z[as.integer(rownames(t))] <- t
    z
  }
  fail <- count(weight * y)
  pass <- count(weight * (1 - y))
  list(
    missed = cumsum(fail)[seq_along(grid)],
    false = sum(pass) - cumsum(pass)[seq_along(grid)],
    failing = sum(fail),
    passing = sum(pass)
  )
}

decision_choose <- function(k, grid, s) {
  cost <- s$cost_missed_failure * k$missed + s$cost_false_alert * k$false
  youden <- (k$failing - k$missed) / k$failing - k$false / k$passing
  list(
    cost = cost,
    youden = youden,
    chosen = c(
      youden = grid[which(youden >= max(youden) - 1e-12)[1]],
      min_cost = grid[which(cost <= min(cost) + 1e-9)[1]]
    )
  )
}

decision_select <- function(actual, p, s) {
  y <- p4_event(actual)
  grid <- decision_grid(s)
  k <- decision_grid_counts(y, p, grid)
  z <- decision_choose(k, grid, s)
  list(
    grid = data.frame(
      cutoff = grid,
      missed_failures = k$missed,
      false_alerts = k$false,
      total_cost = z$cost,
      cost_per_1000 = 1000 * z$cost / length(y),
      youden = z$youden
    ),
    chosen = z$chosen
  )
}

# How much the chosen cut-offs move when validation is resampled.
decision_stability <- function(actual, p, s) {
  y <- p4_event(actual)
  grid <- decision_grid(s)
  n <- length(y)
  draws <- p4_seed(s$selection_seed, function() {
    vapply(
      seq_len(s$bootstrap_B),
      function(b) {
        decision_choose(
          decision_grid_counts(y, p, grid, tabulate(sample.int(n, replace = TRUE), n)),
          grid,
          s
        )$chosen
      },
      c(youden = 0, min_cost = 0)
    )
  })
  tail <- (1 - s$confidence_level) / 2
  data.frame(
    policy = rownames(draws),
    chosen = unname(decision_select(y, p, s)$chosen[rownames(draws)]),
    low = apply(draws, 1, stats::quantile, tail, type = 1),
    high = apply(draws, 1, stats::quantile, 1 - tail, type = 1),
    row.names = NULL
  )
}

decision_policies <- function(chosen, source, s) {
  cutoffs <- c(
    default_050 = s$default_cutoff,
    youden = chosen[["youden"]],
    min_cost = chosen[["min_cost"]],
    analytic = s$cutoff,
    alert_all = 0,
    alert_none = Inf
  )[DECISION_POLICIES]
  rbind(
    data.frame(source = source, policy = names(cutoffs), cutoff = unname(cutoffs), capacity = 1),
    data.frame(
      source = source,
      policy = sprintf("capacity_%02.0f", 100 * s$capacity_shares),
      cutoff = s$cutoff,
      capacity = s$capacity_shares
    )
  )
}

# ---- Locks ------------------------------------------------------------------------------------

# Write the policies once. Later runs must produce exactly the same file.
decision_lock <- function(policies, out) {
  file <- file.path(out, "policies.csv")
  lock <- file.path(out, "policy_lock.csv")
  if (file.exists(lock)) {
    fresh <- tempfile()
    on.exit(unlink(fresh))
    write_table(policies, fresh)
    saved <- utils::read.csv(lock, stringsAsFactors = FALSE)
    if (!identical(unname(tools::md5sum(fresh)), saved$md5) ||
        !identical(unname(tools::md5sum(file)), saved$md5)) {
      stop(
        "Cut-offs differ from the locked policies; they may not change after scoring",
        call. = FALSE
      )
    }
    return(saved)
  }
  write_table(policies, file)
  z <- data.frame(
    md5 = unname(tools::md5sum(file)),
    locked_utc = format(Sys.time(), "%Y-%m-%d %H:%M:%S", tz = "UTC")
  )
  write_table(z, lock)
  z
}

# Score the re-used test partition one time; afterwards read the saved table back.
decision_once <- function(out, policy_md5, score) {
  receipt <- file.path(out, "reused_test_receipt.csv")
  file <- file.path(out, "reused_test_policies.csv")
  if (file.exists(receipt)) {
    r <- utils::read.csv(receipt, stringsAsFactors = FALSE)
    if (!identical(r$policy_md5, policy_md5)) {
      stop("The re-used test set was already scored with other cut-offs", call. = FALSE)
    }
    if (!identical(unname(tools::md5sum(file)), r$result_md5)) {
      stop("Saved re-used test results changed", call. = FALSE)
    }
    return(utils::read.csv(file, stringsAsFactors = FALSE))
  }
  write_table(score(), file)
  write_table(
    data.frame(
      policy_md5 = policy_md5,
      result_md5 = unname(tools::md5sum(file)),
      scored_utc = format(Sys.time(), "%Y-%m-%d %H:%M:%S", tz = "UTC"),
      note = "Phase 4 test partition, already used once in Phase 4; not a fresh test"
    ),
    receipt
  )
  utils::read.csv(file, stringsAsFactors = FALSE)
}

# ---- Evaluation -------------------------------------------------------------------------------
decision_resamples <- function(n, B, seed) {
  p4_seed(seed, function() {
    vapply(seq_len(B), function(b) tabulate(sample.int(n, replace = TRUE), n), integer(n))
  })
}

# Percentile intervals for cost per 1,000 and recall of fixed policies. Columns of loss and alert
# are policies.
decision_bootstrap <- function(
  loss,
  actual,
  alert,
  s,
  weights = decision_resamples(length(actual), s$bootstrap_B, s$evaluation_seed)
) {
  y <- p4_event(actual)
  tail <- (1 - s$confidence_level) / 2
  cost <- 1000 * crossprod(loss, weights) / length(y)
  recall <- sweep(crossprod(alert * y, weights), 2, drop(crossprod(y, weights)), "/")
  q <- function(z, at) apply(z, 1, stats::quantile, at, names = FALSE, na.rm = TRUE)
  data.frame(
    cost_low = q(cost, tail),
    cost_high = q(cost, 1 - tail),
    recall_low = q(recall, tail),
    recall_high = q(recall, 1 - tail),
    row.names = NULL
  )
}

decision_compare <- function(
  loss,
  reference,
  s,
  weights = decision_resamples(length(loss), s$bootstrap_B, s$evaluation_seed)
) {
  d <- loss - reference
  tail <- (1 - s$confidence_level) / 2
  difference <- 1000 * mean(d)
  limits <- stats::quantile(
    1000 * drop(crossprod(d, weights)) / length(d),
    c(tail, 1 - tail),
    names = FALSE
  )
  relative <- mean(loss) / mean(reference) - 1
  data.frame(
    difference_per_1000 = difference,
    low = limits[1],
    high = limits[2],
    relative = relative,
    verdict = if (relative <= -s$margin_relative && limits[2] < 0) {
      "lower cost"
    } else if (relative >= s$margin_relative && limits[1] > 0) {
      "higher cost"
    } else {
      "no clear difference"
    }
  )
}

# Score fixed policies. `sources` is a named list of data frames with student_id, actual and
# probability, all for the same students.
decision_evaluate <- function(sources, policies, s) {
  policies <- policies[policies$source %in% names(sources), ]
  first <- sources[[1]]
  y <- first$actual
  stopifnot(
    all(
      vapply(
        sources,
        function(z) identical(z$student_id, first$student_id) && identical(z$actual, y),
        logical(1)
      )
    )
  )
  alert <- vapply(
    seq_len(nrow(policies)),
    function(i) {
      z <- sources[[policies$source[i]]]
      decision_alert(z$probability, policies$cutoff[i], policies$capacity[i], z$student_id)
    },
    logical(length(y))
  )
  key <- paste(policies$source, policies$policy)
  colnames(alert) <- key
  loss <- apply(
    alert,
    2,
    function(a) decision_loss(y, a, s$cost_missed_failure, s$cost_false_alert)
  )
  weights <- decision_resamples(length(y), s$bootstrap_B, s$evaluation_seed)
  table <- cbind(
    policies,
    do.call(rbind, lapply(seq_along(key), function(i) {
      decision_summary(y, alert[, i], s$cost_missed_failure, s$cost_false_alert)
    })),
    decision_bootstrap(loss, y, alert, s, weights)
  )
  rownames(table) <- NULL
  main <- names(sources)[1]
  pairs <- list(
    c("analytic", "default_050"), c("min_cost", "analytic"), c("youden", "analytic"),
    c("analytic", "alert_all")
  )
  compare <- function(a, b) {
    data.frame(policy = a, reference = b, decision_compare(loss[, a], loss[, b], s, weights))
  }
  comparisons <- do.call(rbind, lapply(pairs, function(z) {
    compare(paste(main, z[1]), paste(main, z[2]))
  }))
  if (all(c("bayes", "classical") %in% names(sources))) {
    comparisons <- rbind(comparisons, compare("bayes analytic", "classical analytic"))
  }
  list(policies = table, comparisons = comparisons, alert = alert)
}

# ---- Checks and sensitivity -------------------------------------------------------------------
decision_wilson <- function(x, n, level) {
  z <- stats::qnorm(1 - (1 - level) / 2)
  p <- x / n
  m <- (p + z^2 / (2 * n)) / (1 + z^2 / n)
  h <- z * sqrt(p * (1 - p) / n + z^2 / (4 * n^2)) / (1 + z^2 / n)
  c(m - h, m + h)
}

# Observed failing share in risk bands, with one band edge exactly at the cut-off.
decision_bands <- function(actual, p, s) {
  y <- p4_event(actual)
  edges <- sort(c(s$risk_band_edges, s$cutoff))
  band <- findInterval(p, edges, rightmost.closed = TRUE)
  do.call(rbind, lapply(seq_len(length(edges) - 1L), function(b) {
    i <- band == b
    n <- sum(i)
    w <- if (n) decision_wilson(sum(y[i]), n, s$confidence_level) else c(NA_real_, NA_real_)
    data.frame(
      from = edges[b],
      to = edges[b + 1L],
      students = n,
      failing = sum(y[i]),
      mean_risk = if (n) mean(p[i]) else NA_real_,
      observed = if (n) mean(y[i]) else NA_real_,
      low = w[1],
      high = w[2]
    )
  }))
}

decision_sensitivity <- function(actual, p, s) {
  false <- s$cost_false_alert
  row <- function(kind, value, missed, effectiveness = 1, every_alert = FALSE) {
    cost <- function(cutoff) {
      1000 * mean(decision_loss(actual, p >= cutoff, missed, false, effectiveness, every_alert))
    }
    cutoff <- decision_cutoff(missed, false, effectiveness, every_alert)
    data.frame(
      kind = kind,
      value = value,
      cutoff = cutoff,
      alert_share = mean(p >= cutoff),
      recall = mean(p[p4_event(actual) == 1] >= cutoff),
      cost_matching = cost(cutoff),
      cost_kept = cost(s$cutoff),
      cost_default = cost(s$default_cutoff),
      cost_alert_all = cost(0),
      cost_alert_none = cost(Inf)
    )
  }
  do.call(
    rbind,
    c(
      lapply(s$sensitivity_missed_costs, function(m) row("missed_cost", m, m)),
      lapply(s$sensitivity_effectiveness, function(e) {
        row("effectiveness", e, s$cost_missed_failure, e)
      }),
      list(row("every_alert_costs", 1, s$cost_missed_failure, 1, TRUE))
    )
  )
}

decision_checks <- function(z, s) {
  data.frame(
    cutoff = s$cutoff,
    expected_cost_per_1000 = 1000 *
      mean(
        ifelse(
          z$probability >= s$cutoff, (1 - z$probability) * s$cost_false_alert,
          z$probability * s$cost_missed_failure
        )
      ),
    observed_cost_per_1000 = 1000 *
      mean(
        decision_loss(
          z$actual, z$probability >= s$cutoff, s$cost_missed_failure, s$cost_false_alert
        )
      ),
    uncertain_share = mean(z$low < s$cutoff & z$high >= s$cutoff),
    students = nrow(z)
  )
}
