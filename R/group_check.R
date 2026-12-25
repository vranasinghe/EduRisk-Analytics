# Compare the mistakes of a failure model between groups of students. The rules are fixed in
# docs/GROUP_CHECK_PLAN.md. Nothing here changes a model or an alert limit.

GROUP_INPUTS <- c(
  gender = "Gender", age = "Age", school_type = "School type", family_income = "Family income",
  parent_education = "Education of the parents", urban_rural = "Place of living",
  internet_access = "Internet access", device_availability = "Own device",
  private_tuition = "Private tuition"
)

GROUP_DOUBTFUL <- c(
  "attendance_percentage", "assignment_completion_rate", "practice_tests_completed",
  "exam_preparation_days", "exam_difficulty"
)

# Read the settings; stop if the plan or the settings have changed since they were locked.
group_config <- function(root) {
  lock <- utils::read.csv(file.path(root, "outputs/groups/plan_freeze.csv"))
  if (!identical(unname(tools::md5sum(file.path(root, lock$path))), lock$md5)) {
    stop("The plan or the settings of the group check changed after they were locked", call. = FALSE)
  }
  s <- utils::read.csv(file.path(root, "config/group_check_settings.csv"), colClasses = "character")
  s <- s[s$key != "version", ]
  s <- stats::setNames(as.list(as.numeric(s$value)), s$key)
  s$cutoff <- decision_cutoff(s$cost_missed_failure, s$cost_false_alert)
  s
}

group_labels <- function(d) {
  if (anyNA(d$age) || any(d$age < 14 | d$age > 20)) stop("An age is outside 14 to 20", call. = FALSE)
  z <- d[names(GROUP_INPUTS)]
  z$age <- ifelse(d$age <= 17, "14 to 17", "18 to 20")
  for (v in c("internet_access", "private_tuition")) z[[v]] <- ifelse(d[[v]] == 1, "Yes", "No")
  z[] <- lapply(z, function(x) ifelse(is.na(x), "Not recorded", as.character(x)))
  z
}

group_enough <- function(actual, s) {
  sum(actual) >= s$min_failing && sum(1 - actual) >= s$min_passing
}

# Rates of each group. For small groups only the number of students is given.
group_rates <- function(actual, p, group, s) {
  one <- function(name) {
    i <- group == name
    y <- actual[i]
    q <- p[i]
    alert <- q >= s$cutoff
    ok <- group_enough(y, s)
    missed <- sum(y == 1 & !alert)
    false <- sum(y == 0 & alert)
    missed_ci <- if (ok) inf_wilson(missed, sum(y)) else c(NA, NA)
    false_ci <- if (ok) inf_wilson(false, sum(1 - y)) else c(NA, NA)
    z <- data.frame(
      failing = sum(y),
      failing_share = mean(y),
      estimated_share = mean(q),
      level = mean(y - q),
      alert_share = mean(alert),
      missed = missed / sum(y),
      missed_low = missed_ci[1],
      missed_high = missed_ci[2],
      expected_missed = sum(q[!alert]) / sum(q),
      false_alerts = false / sum(1 - y),
      false_low = false_ci[1],
      false_high = false_ci[2],
      expected_false_alerts = sum((1 - q)[alert]) / sum(1 - q),
      precision = sum(y == 1 & alert) / sum(alert),
      roc_auc = p4_classification_metrics(y, q)[["roc_auc"]]
    )
    if (!ok) z[] <- NA_real_
    data.frame(group = name, students = sum(i), enough = ok, z, row.names = NULL)
  }
  do.call(rbind, lapply(sort(unique(group)), one))
}

# Each group against all other students. Two groups give one comparison.
group_gaps <- function(actual, p, group, s) {
  names <- sort(unique(group))
  if (length(names) == 2L) names <- names[1]
  alert <- p >= s$cutoff
  share <- function(event, inside, base) {
    x <- c(sum(event & inside & base), sum(event & !inside & base))
    n <- c(sum(inside & base), sum(!inside & base))
    z <- inf_risk_difference(x, n)
    all <- sum(x) / sum(n)
    error <- sqrt(all * (1 - all) * sum(1 / n))
    c(z, if (error > 0) 2 * stats::pnorm(-abs(z[[1]]) / error) else 1)
  }
  rows <- lapply(names, function(name) {
    i <- group == name
    if (!group_enough(actual[i], s) || !group_enough(actual[!i], s)) return(NULL)
    miss <- actual - p
    d <- mean(miss[i]) - mean(miss[!i])
    error <- sqrt(stats::var(miss[i]) / sum(i) + stats::var(miss[!i]) / sum(!i))
    level <- c(d, d + c(-1, 1) * stats::qnorm(.975) * error, 2 * stats::pnorm(-abs(d) / error))
    z <- rbind(share(!alert, i, actual == 1), share(alert, i, actual == 0), level)
    data.frame(
      group = name, measure = c("missed", "false_alerts", "level"), difference = z[, 1],
      conf_low = z[, 2], conf_high = z[, 3], p_value = z[, 4], row.names = NULL
    )
  })
  empty <- data.frame(
    group = character(), measure = character(), difference = numeric(), conf_low = numeric(),
    conf_high = numeric(), p_value = numeric()
  )
  do.call(rbind, c(list(empty), rows))
}

group_words <- function(difference, low, high, p, margin, alpha) {
  inside <- low > -margin && high < margin
  if (p < alpha) {
    if (abs(difference) >= margin) return("Clear gap")
    return(if (inside) "Small gap" else "Gap of unclear size")
  }
  if (inside) "No large gap" else "Unclear"
}

# Correct the p-values over all comparisons given, and put each result into words.
group_judge <- function(gaps, s) {
  gaps$p_holm <- stats::p.adjust(gaps$p_value, "holm")
  margin <- ifelse(gaps$measure == "level", s$margin_level, s$margin_error)
  gaps$verdict <- vapply(seq_len(nrow(gaps)), function(i) {
    group_words(
      gaps$difference[i], gaps$conf_low[i], gaps$conf_high[i], gaps$p_holm[i], margin[i], s$alpha
    )
  }, "")
  gaps
}

# A gap is confirmed if the other records show it too: same direction, interval without zero.
group_confirm <- function(first, second) {
  k <- match(paste(first$input, first$group, first$measure), paste(second$input, second$group, second$measure))
  again <- second[k, ]
  same <- !is.na(again$difference) & sign(again$difference) == sign(first$difference) &
    (again$conf_low > 0 | again$conf_high < 0)
  ifelse(first$p_holm < .05, same, NA)
}

group_marks <- function(actual, prediction, group, s) {
  do.call(rbind, lapply(sort(unique(group)), function(name) {
    i <- group == name
    n <- sum(i)
    error <- (actual - prediction$estimate)[i]
    inside <- (actual >= prediction$lower & actual <= prediction$upper)[i]
    half <- stats::qt(.975, n - 1) * stats::sd(error) / sqrt(n)
    ci <- inf_wilson(sum(inside), n)
    z <- data.frame(
      average_error = mean(error), error_low = mean(error) - half, error_high = mean(error) + half,
      average_size = mean(abs(error)), inside_range = mean(inside), inside_low = ci[1], inside_high = ci[2]
    )
    if (n < s$min_students_marks) z[] <- NA_real_
    data.frame(group = name, students = n, z, row.names = NULL)
  }))
}
