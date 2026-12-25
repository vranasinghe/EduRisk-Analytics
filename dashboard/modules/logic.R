# What the app calculates. No Shiny code and no fitting here: saved coefficients, posterior draws
# and the Phase 9 policy functions are only applied.

# Project functions the app needs. Files that can train models are left out on purpose.
app_modules <- function() {
  file.path(
    "R",
    c(
      "data_contract.R", "leakage_policy.R", "missing_data.R", "predictive_preprocessing.R",
      "predictive_metrics.R", "04_statistical_inference.R", "10_bayesian.R", "11_decision_theory.R"
    )
  )
}

# ---- Loading ----------------------------------------------------------------------------------
app_load <- function(root) {
  path <- "dashboard/data/app_bundle.rds"
  file <- file.path(root, path)
  manifest <- file.path(root, "outputs/dashboard/bundle_manifest.csv")
  if (!file.exists(file) || !file.exists(manifest)) {
    stop(
      "The app data file is missing. From the project folder run: Rscript --vanilla scripts/run_analysis.R --step=dashboard",
      call. = FALSE
    )
  }
  saved <- utils::read.csv(manifest, stringsAsFactors = FALSE)
  if (!identical(unname(tools::md5sum(file)), saved$md5[match(path, saved$path)])) {
    stop(
      "The app data file was changed after it was exported. Run the dashboard step again.",
      call. = FALSE
    )
  }
  readRDS(file)
}

# Source files that no longer match the exported copy.
app_stale <- function(root, bundle) {
  now <- unname(tools::md5sum(file.path(root, bundle$sources$path)))
  bundle$sources$path[!is.na(now) & now != bundle$sources$md5]
}

# ---- Inputs -----------------------------------------------------------------------------------
app_field <- function(fields, name) fields[match(name, fields$name), ]
app_choices <- function(field) strsplit(field$choices, "|", fixed = TRUE)[[1]]

app_typical <- function(bundle) {
  f <- bundle$fields
  stats::setNames(
    lapply(seq_len(nrow(f)), function(i) {
      if (f$kind[i] == "choice") f$typical[i] else as.numeric(f$typical[i])
    }),
    f$name
  )
}

app_range <- function(field) {
  if (is.finite(field$maximum)) {
    sprintf("between %s and %s", format(field$minimum), format(field$maximum))
  } else {
    sprintf("%s or more", format(field$minimum))
  }
}

# Problems by field name, in plain words. An empty result means the values can be scored.
app_check <- function(values, fields) {
  problem <- function(i) {
    f <- fields[i, ]
    x <- values[[f$name]]
    say <- function(...) paste0(f$label, " ", ...)
    if (length(x) == 1L && is.na(x)) {
      return(
        if (f$optional) {
          ""
        } else {
          say(if (f$kind == "choice") "must be chosen." else "must be a number.")
        }
      )
    }
    if (length(x) != 1L) return(say("needs one value."))
    if (f$kind == "choice") {
      return(
        if (as.character(x) %in% app_choices(f)) {
          ""
        } else {
          say("must be one of: ", paste(app_choices(f), collapse = ", "), ".")
        }
      )
    }
    if (!is.numeric(x)) return(say("must be a number."))
    if (!is.finite(x) || x < f$minimum || x > f$maximum) return(say("must be ", app_range(f), "."))
    if (f$kind != "double" && x != floor(x)) return(say("must be a whole number."))
    ""
  }
  z <- vapply(seq_len(nrow(fields)), problem, "")
  names(z) <- fields$name
  z[nzchar(z)]
}

# One row for the saved models. Stops if any value is not valid.
app_record <- function(values, fields) {
  problems <- app_check(values, fields)
  if (length(problems)) stop(paste(problems, collapse = " "), call. = FALSE)
  as.data.frame(
    stats::setNames(
      lapply(seq_len(nrow(fields)), function(i) {
        x <- values[[fields$name[i]]]
        if (fields$kind[i] == "choice") as.character(x) else as.numeric(x)
      }),
      fields$name
    ),
    stringsAsFactors = FALSE
  )
}

# ---- Scoring ----------------------------------------------------------------------------------
app_design <- function(recipe, data, terms) {
  X <- cbind(`(Intercept)` = 1, as.matrix(p4_bake(recipe, data)))
  rownames(X) <- NULL
  X[, terms, drop = FALSE]
}

# Exam mark with its 95% prediction interval. `unusual`: further from the training records than any
# of them was.
app_score_mark <- function(data, bundle) {
  m <- bundle$score
  X <- app_design(m$recipe, data, names(m$coefficients))
  estimate <- as.numeric(X %*% m$coefficients)
  leverage <- rowSums((X %*% m$inverse) * X)
  half <- stats::qt((1 + m$level) / 2, m$df) * sqrt(m$variance * (1 + leverage))
  data.frame(
    estimate = estimate,
    low = estimate - half,
    high = estimate + half,
    unusual = leverage > m$max_leverage
  )
}

app_score_classical <- function(data, bundle) {
  m <- bundle$classical
  p <- stats::plogis(
    as.numeric(app_design(m$recipe, data, names(m$coefficients)) %*% m$coefficients)
  )
  stats::plogis(
    m$calibrator$intercept + m$calibrator$slope * stats::qlogis(pmin(pmax(p, 1e-15), 1 - 1e-15))
  )
}

# Posterior mean risk of failing and its credible interval; NULL if the Bayesian results are not
# available.
app_score_risk <- function(data, bundle) {
  m <- bundle$risk
  if (is.null(m)) return(NULL)
  z <- bayes_predict(
    array(m$draws, c(nrow(m$draws), 1L, ncol(m$draws)), list(NULL, NULL, colnames(m$draws))),
    bayes_matrix(m$recipe, data),
    m$level
  )
  names(z)[1] <- "risk"
  z
}

# How each input moves the log-odds of failing away from the average student. An association in the
# model, not a cause.
app_reasons <- function(data, bundle) {
  m <- bundle$risk
  if (is.null(m)) return(NULL)
  b <- colMeans(m$draws)
  x <- bayes_matrix(m$recipe, data)[1, ]
  part <- b[-1] * (x - m$average)
  variable <- m$recipe$column_map$variable[match(names(x), m$recipe$column_map$column)]
  total <- tapply(part, factor(variable, levels = bundle$fields$name), sum, default = 0)
  z <- data.frame(
    name = names(total),
    label = bundle$fields$label,
    contribution = as.numeric(total),
    stringsAsFactors = FALSE
  )
  z <- z[order(-abs(z$contribution)), ]
  rownames(z) <- NULL
  attr(z, "average") <- b[[1]] + sum(b[-1] * m$average)
  z
}

# How often similar students failed: records the Bayesian model did not use, in the same narrow
# band of estimated risk.
app_nearby <- function(risk, bundle) {
  z <- bundle$nearby
  z <- z[findInterval(risk, c(z$from, 1), rightmost.closed = TRUE), ]
  data.frame(from = z$from, to = z$to, students = z$students, observed = z$failed / z$students)
}

# The locked Phase 9 rule. `unclear`: the credible interval contains the alert limit.
app_decide <- function(risk, bundle) {
  k <- bundle$policy$cutoff
  alert <- decision_alert(risk$risk, k)
  unclear <- risk$low < k & risk$high >= k
  list(
    alert = alert,
    unclear = unclear,
    title = if (alert) "Alert: offer a review" else "No alert",
    text = paste(
      if (alert) {
        "A person should look at this case before anything happens."
      } else {
        "A person can still offer support; no alert does not mean no risk."
      },
      if (unclear) {
        "The interval includes the alert limit, so the decision could go either way."
      } else {
        ""
      }
    )
  )
}

# ---- Costs (SIMULATED ASSUMPTIONS) ------------------------------------------------------------
app_check_costs <- function(missed, false, works, capacity, help = 0) {
  bad <- function(x, low, high) {
    length(x) != 1L || !is.numeric(x) || !is.finite(x) || x < low || x > high
  }
  c(
    if (bad(missed, .01, 1e6)) "Cost of a missed failure must be between 0.01 and 1,000,000.",
    if (bad(false, .01, 1e6)) "Cost of a false alert must be between 0.01 and 1,000,000.",
    if (bad(help, 0, 1e6)) "Cost of support must be between 0 and 1,000,000.",
    if (bad(works, 1, 100)) "Share helped by support must be between 1 and 100.",
    if (bad(capacity, 1, 100)) "Most students you can alert must be between 1 and 100."
  )
}

# Compare four rules on the validation records. `works`: share of alerted failing students who then
# pass. `help`: cost of support for every alert.
app_costs <- function(bundle, missed, false, works = 1, capacity = 1, own = NULL, help = 0) {
  s <- bundle$scenario
  cut <- c(
    chosen = if (is.null(own)) decision_cutoff(missed, false, works, help = help) else own,
    half = .5,
    all = 0,
    none = Inf
  )
  limit <- c(chosen = capacity, half = capacity, all = 1, none = 1)
  z <- do.call(rbind, lapply(names(cut), function(k) {
    alert <- decision_alert(s$risk, cut[[k]], limit[[k]])
    r <- decision_summary(s$failed, alert, missed, false)
    r$total_cost <- sum(decision_loss(s$failed, alert, missed, false, works, help = help))
    r$cost_per_1000 <- 1000 * r$total_cost / r$students
    data.frame(rule = k, cutoff = cut[[k]], r, stringsAsFactors = FALSE)
  }))
  rownames(z) <- NULL
  z
}

# The rule that costs least, if it is not the chosen one. Alerting everyone does not count when
# alerts are limited. NA: none is cheaper.
app_cheaper <- function(costs, capacity) {
  z <- if (capacity < 1) costs[costs$rule != "all", ] else costs
  best <- z$rule[which.min(z$cost_per_1000)]
  if (z$cost_per_1000[z$rule == best] < z$cost_per_1000[z$rule == "chosen"] - 1e-9) {
    best
  } else {
    NA_character_
  }
}

app_cost_curve <- function(bundle, missed, false, works = 1, capacity = 1, help = 0) {
  s <- bundle$scenario
  n <- length(s$risk)
  caught <- c(0, cumsum(s$failed[order(-s$risk, seq_len(n))]))
  grid <- round(seq(.01, .99, by = .01), 10)
  k <- pmin(n - findInterval(grid, sort(s$risk), left.open = TRUE), floor(capacity * n + 1e-9))
  hit <- caught[k + 1]
  data.frame(
    cutoff = grid,
    cost_per_1000 = 1000 *
      (missed * (sum(s$failed) - works * hit) + false * (k - hit) + help * k) / n,
    alert_share = k / n,
    recall = hit / sum(s$failed)
  )
}

# ---- Explore ----------------------------------------------------------------------------------
app_filter <- function(students, filters) {
  keep <- rep(TRUE, nrow(students))
  for (n in names(filters)) {
    keep <- keep & !is.na(students[[n]]) & as.character(students[[n]]) == filters[[n]]
  }
  students[keep, , drop = FALSE]
}

# Put one input into display groups. Number ranges come from all records, so a filter never moves
# them.
app_group_labels <- function(x, field) {
  if (field$kind == "yes_no") {
    g <- factor(x, c(0, 1), c("No", "Yes"))
  } else if (field$kind == "choice") {
    g <- factor(x, app_choices(field))
  } else {
    b <- as.numeric(strsplit(field$breaks, "|", fixed = TRUE)[[1]])
    k <- length(b) - 1L
    low <- b[seq_len(k)]
    high <- b[-1]
    show <- function(v) format(v, trim = TRUE, drop0trailing = TRUE, scientific = FALSE)
    label <- if (field$kind == "integer") {
      top <- c(high[-k] - 1, high[k])
      ifelse(
        low == top,
        vapply(low, show, ""),
        paste(vapply(low, show, ""), "to", vapply(top, show, ""))
      )
    } else {
      paste(vapply(low, show, ""), c(rep("to under", k - 1L), "to"), vapply(high, show, ""))
    }
    g <- cut(x, b, labels = label, right = FALSE, include.lowest = TRUE)
  }
  if (anyNA(x)) {
    levels(g) <- c(levels(g), "Not known")
    g[is.na(x)] <- "Not known"
  }
  g
}

# Students, average mark and share failing per group, with a 95% Wilson interval. NULL when no
# record is left.
app_groups <- function(data, by, fields) {
  if (!nrow(data)) return(NULL)
  g <- droplevels(app_group_labels(data[[by]], app_field(fields, by)))
  failed <- data$pass_status == "Fail"
  z <- data.frame(
    group = levels(g),
    n = as.integer(table(g)),
    failed = as.integer(tapply(failed, g, sum)),
    mean_mark = as.numeric(tapply(data$exam_score, g, mean)),
    stringsAsFactors = FALSE
  )
  ci <- t(mapply(inf_wilson, z$failed, z$n))
  z$low <- ci[, 1]
  z$high <- ci[, 2]
  spread <- as.numeric(tapply(data$exam_score, g, stats::sd))
  half <- ifelse(z$n > 1L, stats::qt(.975, pmax(z$n - 1, 1)) * spread / sqrt(z$n), NA)
  z$mark_low <- z$mean_mark - half
  z$mark_high <- z$mean_mark + half
  z
}

# Correlation of every numeric input with the exam mark, strongest first. NULL when too few records
# are left.
app_links <- function(data, fields) {
  f <- fields[fields$kind %in% c("integer", "double"), ]
  z <- data.frame(
    name = f$name,
    label = f$label,
    n = vapply(f$name, function(k) sum(!is.na(data[[k]])), 1L),
    stringsAsFactors = FALSE
  )
  varies <- vapply(f$name, function(k) length(unique(stats::na.omit(data[[k]]))) > 1L, logical(1))
  z <- z[z$n >= 3L & varies, ]
  if (!nrow(z)) return(NULL)
  z$r <- vapply(z$name, function(k) {
    stats::cor(data[[k]], data$exam_score, use = "complete.obs")
  }, 1)
  z <- z[order(-abs(z$r)), ]
  rownames(z) <- NULL
  z
}

# Pairs of inputs with a correlation of at least `least`, from the saved table.
app_input_links <- function(bundle, least = .1) {
  k <- bundle$tables$correlations
  place <- function(x) match(x, bundle$fields$name)
  k <- k[!is.na(place(k$variable_x)) & !is.na(place(k$variable_y)), ]
  k <- k[place(k$variable_x) < place(k$variable_y) & abs(k$correlation) >= least, ]
  k <- k[order(-abs(k$correlation)), ]
  data.frame(a = k$variable_x, b = k$variable_y, r = k$correlation, stringsAsFactors = FALSE)
}

# ---- Reports ----------------------------------------------------------------------------------

# A saved report as HTML. Figures are read from the app's own folders of saved figures.
app_report_html <- function(root, path) {
  text <- paste(readLines(file.path(root, path), warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  html <- commonmark::markdown_html(text, extensions = TRUE)
  for (k in 5:1) html <- gsub(sprintf("<(/?)h%d>", k), sprintf("<\\1h%d>", k + 1L), html)
  # the page already has the main heading
  gsub("src=\"[.][.]/outputs/([^/\"]+)/figures/", "src=\"fig-\\1/", html)
}

# Folders with saved charts that the app must serve: those of its pages and of every report it shows.
app_figure_folders <- function(root, bundle) {
  linked <- unlist(lapply(bundle$reports$path, function(path) {
    text <- readLines(file.path(root, path), warn = FALSE, encoding = "UTF-8")
    unlist(regmatches(text, gregexpr("outputs/[^/\"]+/figures", text)))
  }))
  folders <- unique(c(dirname(bundle$figures$path), linked))
  stats::setNames(folders, paste0("fig-", basename(dirname(folders))))
}

app_figure_url <- function(path) sub("^outputs/([^/]+)/figures/", "fig-\\1/", path)
