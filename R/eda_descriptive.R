eda_config <- function() {
  list(
    pass_mark = 50,
    seed = 42L,
    scatter_n = 5000L,
    display_abs_r = .10,
    min_bin_n = 30L,
    bins = 20L
  )
}

eda_numeric <- function(x) {
  if (!is.numeric(x)) stop("Descriptive statistics require a numerical vector.", call. = FALSE)
  if (any(!is.na(x) & !is.finite(x))) {
    stop("Nonfinite numerical values require validation before EDA.", call. = FALSE)
  }
  n_total <- length(x)
  x <- x[!is.na(x)]
  n <- length(x)
  result <- c(
    n_total = n_total,
    n_observed = n,
    n_missing = n_total - n,
    mean = NA,
    median = NA,
    sd = NA,
    variance = NA,
    minimum = NA,
    maximum = NA,
    range = NA,
    q1 = NA,
    q3 = NA,
    iqr = NA,
    skewness_g1 = NA,
    kurtosis_excess_g2 = NA,
    skewness_type3_legacy = NA,
    p05 = NA,
    p95 = NA
  )
  if (!n) return(result)
  q <- stats::quantile(x, c(.05, .25, .75, .95), type = 7, names = FALSE)
  result[c("mean", "median", "minimum", "maximum", "range", "q1", "q3", "iqr", "p05", "p95")] <- c(
    mean(x), stats::median(x), min(x), max(x), diff(range(x)), q[2], q[3], q[3] - q[2], q[1], q[4]
  )
  if (n >= 2) result[c("sd", "variance")] <- c(stats::sd(x), stats::var(x))
  m2 <- mean((x - mean(x))^2)
  if (m2 > 0 && n >= 3) {
    result["skewness_g1"] <- mean((x - mean(x))^3) / m2^1.5
    result["skewness_type3_legacy"] <- mean(((x - mean(x)) / stats::sd(x))^3)
  }
  if (m2 > 0 && n >= 4) result["kurtosis_excess_g2"] <- mean((x - mean(x))^4) / m2^2 - 3
  result
}

eda_numeric_table <- function(data, cohort) {
  vars <- names(data)[vapply(data, is.numeric, logical(1))]
  do.call(rbind, lapply(vars, function(n) {
    data.frame(
      cohort = cohort,
      variable = n,
      as.list(eda_numeric(data[[n]])),
      binary = n %in% c("internet_access", "private_tuition"),
      row.names = NULL
    )
  }))
}

eda_category_table <- function(data, cohort, contract = data_contract()) {
  vars <- contract$variable[
    contract$expected_type == "character" & contract$variable != "student_id"
  ]
  vars <- c(vars, intersect(c("private_tuition", "internet_access"), names(data)))
  do.call(rbind, lapply(vars, function(n) {
    x <- data[[n]]
    s <- contract[contract$variable == n, ]
    allowed <- if (nzchar(s$categories)) {
      strsplit(s$categories, "|", fixed = TRUE)[[1]]
    } else {
      c("0", "1")
    }
    if (any(!is.na(x) & !as.character(x) %in% allowed)) {
      stop(paste("Unexpected categorical value in", n), call. = FALSE)
    }
    counts <- table(
      factor(ifelse(is.na(x), "[MISSING]", as.character(x)), levels = c(allowed, "[MISSING]"))
    )
    data.frame(
      cohort = cohort,
      variable = n,
      category = names(counts),
      frequency = as.integer(counts),
      percentage = if (nrow(data)) 100 * as.integer(counts) / nrow(data) else NA_real_,
      group_n = nrow(data),
      n_observed = sum(!is.na(x)),
      n_missing = sum(is.na(x)),
      n_distinct_observed = length(unique(x[!is.na(x)])),
      percentage_denominator = "All group rows, including missing",
      stringsAsFactors = FALSE
    )
  }))
}

eda_sample <- function(data, n = eda_config()$scatter_n, seed = eda_config()$seed) {
  if (length(n) != 1 || is.na(n) || n < 0 || n != as.integer(n)) {
    stop("Sample size must be a nonnegative integer.", call. = FALSE)
  }
  had_seed <- exists(".Random.seed", .GlobalEnv, inherits = FALSE)
  if (had_seed) old_seed <- get(".Random.seed", .GlobalEnv)
  on.exit(
    if (had_seed) {
      assign(".Random.seed", old_seed, .GlobalEnv)
    } else if (exists(".Random.seed", .GlobalEnv, inherits = FALSE)) {
      rm(".Random.seed", envir = .GlobalEnv)
    },
    add = TRUE
  )
  set.seed(seed)
  data[sort(sample.int(nrow(data), min(n, nrow(data)), replace = FALSE)), , drop = FALSE]
}

# Display-only means of observed pairs. No regression/smoother or predictive fit.
eda_bin_means <- function(data, variable, by = NULL, bins = eda_config()$bins) {
  group <- if (is.null(by)) rep("All", nrow(data)) else as.character(data[[by]])
  rows <- list()
  for (g in sort(unique(group[!is.na(group)]))) {
    use <- !is.na(group) & group == g & !is.na(data[[variable]]) & !is.na(data$exam_score)
    x <- data[[variable]][use]
    y <- data$exam_score[use]
    if (!length(x)) next
    breaks <- if (diff(range(x)) == 0) {
      c(min(x) - .5, max(x) + .5)
    } else {
      seq(min(x), max(x), length.out = bins + 1L)
    }
    index <- cut(x, breaks = breaks, include.lowest = TRUE, labels = FALSE)
    for (b in sort(unique(index))) {
      rows[[length(rows) + 1L]] <- data.frame(
        variable = variable,
        group = g,
        bin = b,
        lower = breaks[b],
        upper = breaks[b + 1],
        n = sum(index == b),
        x_mean = mean(x[index == b]),
        score_mean = mean(y[index == b])
      )
    }
  }
  if (!length(rows)) {
    return(
      data.frame(
        variable = character(),
        group = character(),
        bin = integer(),
        lower = numeric(),
        upper = numeric(),
        n = integer(),
        x_mean = numeric(),
        score_mean = numeric()
      )
    )
  }
  do.call(rbind, rows)
}
