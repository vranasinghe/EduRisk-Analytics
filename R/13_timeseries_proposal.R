# Weekly-data plan and SIMULATED demonstration. The project data hold one record per student, so no
# time series can be computed from them. This file never reads them: every panel here is made up.
TS_TIME_WORDS <- c("date", "datetime", "timestamp", "week", "month", "semester", "term", "year")

# Read the frozen settings and schema; stop if the protocol, settings or schema changed after
# freezing.
ts_config <- function(root) {
  freeze <- utils::read.csv(
    file.path(root, "outputs/timeseries/protocol_freeze.csv"),
    stringsAsFactors = FALSE
  )
  if (!identical(unname(tools::md5sum(file.path(root, freeze$path))), freeze$md5)) {
    stop("Time-series protocol, settings or schema changed after they were frozen", call. = FALSE)
  }
  z <- utils::read.csv(
    file.path(root, "config/timeseries_settings.csv"),
    stringsAsFactors = FALSE,
    colClasses = "character"
  )
  value <- stats::setNames(strsplit(z$value, "|", fixed = TRUE), z$key)
  list(
    settings = lapply(value[names(value) != "version"], as.numeric),
    frozen = freeze$md5,
    schema = utils::read.csv(
      file.path(root, "config/timeseries_weekly_schema.csv"),
      stringsAsFactors = FALSE,
      colClasses = "character"
    )
  )
}

# ---- Is this a time series at all? ------------------------------------------------------------

# A column counts as time only if it says when a record was made. "exam_preparation_days" is a
# length of time, so it does not count.
ts_source_check <- function(d, id) {
  is_time <- vapply(
    names(d),
    function(n) {
      inherits(d[[n]], c("Date", "POSIXt")) ||
        any(strsplit(tolower(n), "[_. ]")[[1]] %in% TS_TIME_WORDS)
    },
    TRUE
  )
  most <- max(table(as.character(d[[id]])))
  data.frame(
    rows = nrow(d),
    students = length(unique(d[[id]])),
    most_records_per_student = as.integer(most),
    time_columns = sum(is_time),
    time_series_possible = most > 1 && any(is_time)
  )
}

ts_require_weekly <- function(d, id, time) {
  if (!anyDuplicated(d[[id]])) {
    stop("Not a time series: there is only one record per student", call. = FALSE)
  }
  if (!time %in% names(d)) stop("Not a time series: there is no time column", call. = FALSE)
  if (anyDuplicated(d[c(id, time)])) {
    stop("A student has more than one record for the same week", call. = FALSE)
  }
  TRUE
}

# ---- Simulated panel --------------------------------------------------------------------------

# Made-up dates: semesters start on a Monday, 26 weeks apart.
ts_calendar <- function(s) {
  d <- expand.grid(week = seq_len(s$weeks), semester = seq_len(s$semesters))
  holiday <- s$holiday_weeks_odd_even[ifelse(d$semester %% 2 == 1, 1, 2)]
  d$week_start <- as.Date("2001-01-01") + 182 * (d$semester - 1) + 7 * (d$week - 1)
  d$event <- ifelse(
    d$week == holiday,
    "holiday",
    ifelse(
      d$week %in% s$deadline_weeks,
      "deadline",
      ifelse(d$week %in% s$revision_weeks, "revision", "none")
    )
  )
  d[c("semester", "week", "week_start", "event")]
}

# Weekly noise in which each week resembles the week before; its SD is the same in every week.
ts_noise <- function(n, weeks, sd, phi) {
  e <- matrix(stats::rnorm(n * weeks, 0, sd), n)
  for (t in seq_len(weeks)[-1]) e[, t] <- phi * e[, t - 1] + sqrt(1 - phi^2) * e[, t]
  e
}

# Attendance and leaving depend on hours above or below the starting average (base_hours); marks
# depend on the student's own level and trend.
ts_simulate <- function(s, seed) {
  inf_seed(seed, function() {
    n <- s$students_per_semester * s$semesters
    semester <- rep(seq_len(s$semesters), each = s$students_per_semester)
    week <- seq_len(s$weeks)
    code <- sprintf("SIM_%d_%03d", semester, rep(seq_len(s$students_per_semester), s$semesters))
    clip <- function(x) pmin(100, pmax(0, x))
    previous <- clip(stats::rnorm(n, s$previous_mean, s$previous_sd))
    level <- stats::rnorm(n, 0, s$sd_level)
    trend <- stats::rnorm(n, 0, s$sd_trend)
    calendar <- ts_calendar(s)
    effect <- c(
      none = 0,
      revision = s$revision_effect,
      deadline = s$deadline_effect,
      holiday = s$holiday_effect
    )
    events <- matrix(effect[calendar$event], s$semesters, s$weeks, byrow = TRUE)
    hours <- pmax(
      s$base_hours + s$semester_drift * (semester - 1) + level + outer(s$trend + trend, week - 1) +
        events[semester, , drop = FALSE] + ts_noise(n, s$weeks, s$noise_sd, s$noise_phi),
      0
    )
    last <- rep(NA_integer_, n)
    for (t in week[week >= s$withdraw_from_week]) {
      leaves <- is.na(last) &
        stats::runif(n) <
          stats::plogis(s$withdraw_logit + s$withdraw_per_hour * (hours[, t - 1] - s$base_hours))
      last[leaves] <- as.integer(t - 1)
    }
    attended <- matrix(
      stats::rbinom(
        length(hours),
        s$sessions_per_week,
        stats::plogis(s$attendance_logit + s$attendance_per_hour * (hours - s$base_hours))
      ),
      n
    )
    reported <- hours
    reported[stats::runif(length(hours)) < s$missing_share] <- NA
    mark <- clip(
      s$mark_mean + s$mark_previous * (previous - s$previous_mean) + s$mark_level * level +
        s$mark_trend_total * trend * (s$weeks - 1) + stats::rnorm(n, 0, s$mark_noise_sd)
    )
    mark[!is.na(last)] <- NA
    i <- rep(seq_len(n), each = s$weeks)
    t <- rep(week, n)
    cell <- cbind(i, t)
    weekly <- data.frame(
      student_code = code[i],
      semester = semester[i],
      week = t,
      recorded_on = calendar$week_start[
        match(paste(semester[i], t), paste(calendar$semester, calendar$week))
      ] + 6,
      study_hours = reported[cell],
      sessions_held = as.integer(s$sessions_per_week),
      sessions_attended = attended[cell],
      stringsAsFactors = FALSE
    )
    weekly <- weekly[is.na(last[i]) | t <= last[i], ]
    row.names(weekly) <- NULL
    list(
      students = data.frame(
        student_code = code,
        semester = semester,
        previous_score = previous,
        consent = 1L,
        stringsAsFactors = FALSE
      ),
      calendar = calendar,
      weekly = weekly,
      outcomes = data.frame(
        student_code = code,
        semester = semester,
        withdrawn_week = last,
        final_mark = mark,
        stringsAsFactors = FALSE
      )
    )
  })
}

# ---- Validator --------------------------------------------------------------------------------

# Returns one sentence per problem, or nothing if the four tables follow the plan.
ts_validate <- function(p, schema) {
  problems <- character()
  add <- function(bad, text) if (isTRUE(any(bad, na.rm = TRUE))) problems <<- c(problems, text)
  for (i in seq_len(nrow(schema))) {
    r <- schema[i, ]
    name <- sprintf("%s: %s", r$table, r$field)
    x <- p[[r$table]][[r$field]]
    if (is.null(x)) {
      problems <- c(problems, paste(name, "column is missing"))
      next
    }
    right <- switch(
      r$type,
      text = is.character(x),
      date = inherits(x, "Date"),
      number = is.numeric(x),
      integer = is.numeric(x) && all(x == round(x), na.rm = TRUE)
    )
    if (!right) {
      problems <- c(problems, sprintf("%s is not of type %s", name, r$type))
      next
    }
    if (r$required == "yes") add(is.na(x), paste(name, "has missing values"))
    if (nzchar(r$minimum)) {
      add(x < as.numeric(r$minimum), sprintf("%s is below %s", name, r$minimum))
    }
    if (nzchar(r$maximum)) {
      add(x > as.numeric(r$maximum), sprintf("%s is above %s", name, r$maximum))
    }
    if (nzchar(r$allowed)) {
      add(
        !is.na(x) & !as.character(x) %in% strsplit(r$allowed, "|", fixed = TRUE)[[1]],
        paste(name, "has a value that is not allowed")
      )
    }
  }
  # The links between tables can only be checked when every column is there with the right type.
  if (any(grepl("column is missing|not of type", problems))) return(problems)
  w <- p$weekly
  k <- p$calendar
  o <- p$outcomes
  key <- function(d, ...) do.call(paste, c(d[c(...)], sep = "\r"))
  add(duplicated(p$students$student_code), "students: a student is listed twice")
  add(duplicated(key(k, "semester", "week")), "calendar: a week is listed twice")
  add(
    duplicated(key(w, "student_code", "semester", "week")),
    "weekly: a student has the same week twice"
  )
  add(duplicated(key(o, "student_code", "semester")), "outcomes: a student is listed twice")
  known <- key(p$students, "student_code", "semester")
  add(
    !key(w, "student_code", "semester") %in% known,
    "weekly: a record is not in the students table"
  )
  add(
    !key(o, "student_code", "semester") %in% known,
    "outcomes: a record is not in the students table"
  )
  add(!known %in% key(o, "student_code", "semester"), "outcomes: a student has no outcome record")
  at <- match(key(w, "semester", "week"), key(k, "semester", "week"))
  add(is.na(at), "weekly: a week is not in the calendar")
  add(w$recorded_on < k$week_start[at], "weekly: a record was closed before the week started")
  k <- k[order(k$semester, k$week), ]
  add(diff(as.numeric(k$week_start)) <= 0, "calendar: weeks are not in time order")
  add(w$sessions_attended > w$sessions_held, "weekly: more classes attended than held")
  add(
    w$week >
      o$withdrawn_week[
        match(key(w, "student_code", "semester"), key(o, "student_code", "semester"))
      ],
    "weekly: a record exists after withdrawal"
  )
  add(
    !is.na(o$withdrawn_week) & !is.na(o$final_mark),
    "outcomes: a student withdrew but has a final mark"
  )
  problems
}

# ---- 1. Trend ---------------------------------------------------------------------------------

# Weights that turn weekly values into a slope per week. With events, the slope is adjusted for
# calendar effects.
ts_slope_weights <- function(weeks, events = NULL) {
  x <- if (is.null(events) || length(unique(events)) < 2) {
    weeks - mean(weeks)
  } else {
    unname(stats::residuals(stats::lm(weeks ~ factor(events))))
  }
  x / sum(x^2)
}

# SD of one student's estimated slope caused by weekly noise alone.
ts_trend_sd <- function(weeks, sd, phi, events = NULL) {
  v <- ts_slope_weights(weeks, events)
  sd * sqrt(drop(v %*% phi^abs(outer(weeks, weeks, "-")) %*% v))
}

ts_model_rows <- function(p, semesters) {
  d <- p$weekly[p$weekly$semester %in% semesters & !is.na(p$weekly$study_hours), ]
  event <- p$calendar$event[
    match(paste(d$semester, d$week), paste(p$calendar$semester, p$calendar$week))
  ]
  data.frame(
    hours = d$study_hours,
    week0 = d$week - 1,
    semester0 = d$semester - 1,
    student = factor(d$student_code),
    event = stats::relevel(factor(event), "none")
  )
}

# Laird & Ware (1982): own level and own trend per student, weekly errors that resemble the week
# before. rescale = TRUE is the same model with the week centred and divided by 4 in the random
# part, which sometimes helps the optimiser.
ts_mixed <- function(rows, rescale = FALSE) {
  fixed <- if (length(unique(rows$semester0)) > 1) {
    hours ~ week0 + semester0 + event
  } else {
    hours ~ week0 + event
  }
  rows$week_scaled <- (rows$week0 - mean(range(rows$week0))) / 4
  do.call(
    nlme::lme,
    list(
      fixed = fixed,
      data = rows,
      random = if (rescale) ~week_scaled | student else ~week0 | student,
      correlation = nlme::corAR1(if (rescale) .3 else 0, form = ~week0 | student),
      control = nlme::lmeControl(maxIter = 200, msMaxIter = 500, msMaxEval = 2000)
    )
  )
}

ts_trend_fit <- function(rows, alpha = .05) {
  m <- summary(tryCatch(ts_mixed(rows), error = function(e) ts_mixed(rows, TRUE)))$tTable["week0", ]
  o <- stats::lm(hours ~ week0 + event, rows)
  b <- summary(o)$coefficients["week0", ]
  estimate <- c(m[["Value"]], b[["Estimate"]])
  half <- c(
    stats::qt(1 - alpha / 2, m[["DF"]]) * m[["Std.Error"]],
    stats::qt(1 - alpha / 2, o$df.residual) * b[["Std. Error"]]
  )
  data.frame(
    model = c("mixed", "ordinary"),
    estimate = estimate,
    low = estimate - half,
    high = estimate + half,
    stringsAsFactors = FALSE
  )
}

# Every value of the simulation next to its estimate from the whole panel.
ts_components <- function(p, s) {
  f <- ts_mixed(ts_model_rows(p, seq_len(s$semesters)))
  b <- summary(f)$tTable
  sd <- suppressWarnings(as.numeric(nlme::VarCorr(f)[, "StdDev"]))
  half <- stats::qt(.975, b[, "DF"]) * b[, "Std.Error"]
  names <- c(
    week0 = "Change per week",
    semester0 = "Change per semester",
    eventrevision = "Revision weeks",
    eventdeadline = "Deadline weeks",
    eventholiday = "Holiday week"
  )
  at <- names(names)
  fixed <- data.frame(
    quantity = unname(names),
    truth = c(s$trend, s$semester_drift, s$revision_effect, s$deadline_effect, s$holiday_effect),
    estimate = unname(b[at, "Value"]),
    low = unname((b[, "Value"] - half)[at]),
    high = unname((b[, "Value"] + half)[at])
  )
  spread <- data.frame(
    quantity = c(
      "SD of students' levels", "SD of students' trends", "SD of weekly noise",
      "Correlation with the week before"
    ),
    truth = c(s$sd_level, s$sd_trend, s$noise_sd, s$noise_phi),
    estimate = c(sd, unname(stats::coef(f$modelStruct$corStruct, unconstrained = FALSE))),
    low = NA_real_,
    high = NA_real_
  )
  rbind(fixed, spread)
}

# Fresh panels of one semester: how often does a 95% interval contain the true weekly trend?
ts_recovery <- function(s, map = lapply) {
  one <- s
  one$semesters <- 1
  one$students_per_semester <- s$recovery_students
  seeds <- inf_seed(s$recovery_seed, function() sample.int(1e6, s$recovery_repeats))
  runs <- map(seeds, function(seed) {
    tryCatch(ts_trend_fit(ts_model_rows(ts_simulate(one, seed), 1)), error = function(e) NULL)
  })
  done <- do.call(rbind, runs)
  events <- ts_calendar(one)$event
  expected <- sqrt(
    (s$sd_trend^2 + ts_trend_sd(seq_len(s$weeks), s$noise_sd, s$noise_phi, events)^2) /
      s$recovery_students
  )
  do.call(rbind, lapply(c("mixed", "ordinary"), function(m) {
    z <- done[done$model == m, ]
    coverage <- mean(z$low <= s$trend & s$trend <= z$high)
    data.frame(
      model = m,
      repeats = s$recovery_repeats,
      failed_fits = sum(vapply(runs, is.null, TRUE)),
      students = s$recovery_students,
      truth = s$trend,
      mean_estimate = mean(z$estimate),
      spread_of_estimates = stats::sd(z$estimate),
      spread_expected = expected,
      average_half_width = mean(z$high - z$low) / 2,
      coverage = coverage,
      accepted = coverage >= s$coverage_limits[1] & coverage <= s$coverage_limits[2],
      stringsAsFactors = FALSE
    )
  }))
}

# ---- 2. Calendar pattern and demand -----------------------------------------------------------

# Weekly averages of all earlier semesters, used to forecast the last one.
ts_demand <- function(p, s) {
  d <- stats::aggregate(study_hours ~ week + semester, p$weekly, mean)
  d$event <- p$calendar$event[
    match(paste(d$semester, d$week), paste(p$calendar$semester, p$calendar$week))
  ]
  past <- d[d$semester < s$semesters, ]
  new <- d[d$semester == s$semesters, ]
  fit <- stats::lm(study_hours ~ week + semester + event, past)
  weeks <- data.frame(
    semester = new$semester,
    week = new$week,
    event = new$event,
    actual = new$study_hours,
    forecast = unname(stats::predict(fit, new)),
    flat = mean(past$study_hours)
  )
  list(
    history = d,
    weeks = weeks,
    errors = data.frame(
      method = c("calendar_model", "flat"),
      mean_absolute_error = c(
        mean(abs(weeks$actual - weeks$forecast)), mean(abs(weeks$actual - weeks$flat))
      )
    )
  )
}

# ---- 3. Early warning by week -----------------------------------------------------------------

# What is known about a student at the end of week w. Hours are compared with the class average of
# the same week, so calendar effects drop out. Missing reports are skipped, never counted as 0.
# With fewer than two reports there is no trend to measure, so it is 0.
ts_features <- function(weekly, w) {
  z <- weekly[weekly$week <= w, ]
  d <- z$study_hours - stats::ave(z$study_hours, z$semester, z$week, FUN = function(h) {
    mean(h, na.rm = TRUE)
  })
  first <- !duplicated(z$student_code)
  g <- match(z$student_code, z$student_code[first])
  total <- function(x) {
    x[is.na(x)] <- 0
    as.numeric(rowsum(x, g))
  }
  seen <- as.numeric(!is.na(d))
  n <- total(seen)
  t <- z$week * seen
  level <- ifelse(n > 0, total(d) / pmax(n, 1), 0)
  spread <- total(z$week * t) - total(t)^2 / pmax(n, 1)
  known <- !is.na(z$sessions_attended)
  held <- total(z$sessions_held * known)
  share <- ifelse(held > 0, total(z$sessions_attended) / pmax(held, 1), NA)
  share[is.na(share)] <- mean(share, na.rm = TRUE)
  data.frame(
    student_code = z$student_code[first],
    semester = z$semester[first],
    level = level,
    trend = ifelse(n > 1, (total(z$week * d) - total(t) * level) / pmax(spread, 1e-12), 0),
    attendance = share,
    stringsAsFactors = FALSE
  )
}

# Students still enrolled at the end of week w. The event is failing the exam or leaving later.
ts_at_risk <- function(outcomes, w, pass_mark) {
  z <- outcomes[is.na(outcomes$withdrawn_week) | outcomes$withdrawn_week >= w, ]
  data.frame(
    student_code = z$student_code,
    semester = z$semester,
    event = as.integer(!is.na(z$withdrawn_week) | (!is.na(z$final_mark) & z$final_mark < pass_mark)),
    stringsAsFactors = FALSE
  )
}

# One model per week, fitted on earlier semesters and scored on later ones. "wrong_future" also
# uses the weeks that have not happened yet.
ts_early_warning <- function(p, s) {
  one <- function(w, version) {
    d <- ts_at_risk(p$outcomes, w, s$pass_mark)
    f <- ts_features(p$weekly, if (version == "wrong_future") s$weeks else w)
    at <- match(d$student_code, f$student_code)
    d <- cbind(
      d,
      f[at, c("level", "trend", "attendance")],
      previous = p$students$previous_score[match(d$student_code, p$students$student_code)]
    )
    test <- d[d$semester %in% s$test_semesters, ]
    fit <- stats::glm(
      if (version == "previous_only") {
        event ~ previous
      } else {
        event ~ previous + level + trend + attendance
      },
      stats::binomial(),
      d[d$semester %in% s$train_semesters, ]
    )
    data.frame(
      version = version,
      week = w,
      student_code = test$student_code,
      event = test$event,
      probability = unname(stats::predict(fit, test, type = "response")),
      stringsAsFactors = FALSE
    )
  }
  runs <- c(
    lapply(s$landmark_weeks, one, "weekly"),
    lapply(s$landmark_weeks, one, "previous_only"),
    list(one(4, "wrong_future"))
  )
  table <- do.call(rbind, lapply(runs, function(z) {
    m <- p4_classification_metrics(z$event, z$probability)
    data.frame(
      version = z$version[1],
      week = z$week[1],
      test_students = nrow(z),
      events = sum(z$event),
      auc = m[["roc_auc"]],
      log_loss = m[["log_loss"]],
      stringsAsFactors = FALSE
    )
  }))
  list(table = table, predictions = do.call(rbind, runs))
}

# Extra check, not in the frozen protocol: it was added after the first results showed that one
# panel is too noisy to judge small differences.
TS_EXTRA_PANELS <- 200
TS_EXTRA_SEED <- 10204

ts_warning_repeats <- function(s, map = lapply, panels = TS_EXTRA_PANELS) {
  one <- s
  seeds <- inf_seed(TS_EXTRA_SEED, function() sample.int(1e6, panels))
  runs <- do.call(rbind, map(seeds, function(seed) {
    z <- ts_early_warning(ts_simulate(one, seed), one)$table
    base <- z[z$version == "previous_only", ]
    z$gain <- z$auc - base$auc[match(z$week, base$week)]
    z
  }))
  groups <- split(runs, list(runs$week, runs$version), drop = TRUE)
  do.call(rbind, lapply(unname(groups), function(z) {
    data.frame(
      version = z$version[1],
      week = z$week[1],
      panels = nrow(z),
      auc = mean(z$auc),
      auc_sd = stats::sd(z$auc),
      gain = mean(z$gain),
      gain_sd = stats::sd(z$gain),
      stringsAsFactors = FALSE
    )
  }))
}

# ---- 4. Leaving -------------------------------------------------------------------------------

# One row per student and week in which the student could leave, with the hours of the week before.
ts_leaving_rows <- function(weekly, outcomes, from, weeks) {
  z <- weekly[weekly$week >= from - 1 & weekly$week < weeks, ]
  last <- outcomes$withdrawn_week[
    match(paste(z$student_code, z$semester), paste(outcomes$student_code, outcomes$semester))
  ]
  data.frame(
    student_code = z$student_code,
    semester = z$semester,
    week = z$week + 1,
    last_hours = z$study_hours,
    left = as.integer(!is.na(last) & last == z$week),
    stringsAsFactors = FALSE
  )
}

ts_leaving_model <- function(p, s) {
  d <- ts_leaving_rows(p$weekly, p$outcomes, s$withdraw_from_week, s$weeks)
  d$x <- d$last_hours - s$base_hours
  fit <- stats::glm(left ~ x, stats::binomial(), d)
  b <- summary(fit)$coefficients
  data.frame(
    term = c("Log-odds of leaving at average hours", "Change per extra hour last week"),
    truth = c(s$withdraw_logit, s$withdraw_per_hour),
    estimate = b[, "Estimate"],
    low = b[, "Estimate"] - stats::qnorm(.975) * b[, "Std. Error"],
    high = b[, "Estimate"] + stats::qnorm(.975) * b[, "Std. Error"],
    student_weeks = stats::nobs(fit),
    left = sum(d$left[!is.na(d$x)]),
    row.names = NULL
  )
}

# ---- 5. Flagging one student's falling trend --------------------------------------------------

# Best case: noise is known and calendar effects are removed. The strict limit is set on one set of
# simulated students and checked on another.
ts_detection <- function(s) {
  weeks <- seq_len(s$weeks)
  looks <- weeks[weeks >= s$detection_first_week]
  one_sd <- vapply(looks, function(k) ts_trend_sd(seq_len(k), 1, s$noise_phi), 0)
  scores <- function() {
    e <- ts_noise(s$detection_paths, s$weeks, 1, s$noise_phi)
    vapply(
      seq_along(looks),
      function(j) drop(e[, seq_len(looks[j])] %*% -ts_slope_weights(seq_len(looks[j]))) / one_sd[j],
      numeric(s$detection_paths)
    )
  }
  z <- inf_seed(s$detection_seed, function() list(set = scores(), check = scores()))
  limits <- c(
    single = stats::qnorm(1 - s$single_look_alpha),
    strict = unname(stats::quantile(apply(z$set, 1, max), 1 - s$semester_false_alarm))
  )
  cases <- expand.grid(
    rule = names(limits),
    noise_sd = s$detection_noise_sd,
    decline = c(0, s$detection_declines),
    stringsAsFactors = FALSE
  )
  by_week <- do.call(rbind, lapply(seq_len(nrow(cases)), function(i) {
    k <- cases[i, ]
    hit <- sweep(z$check, 2, k$decline / (k$noise_sd * one_sd), "+") > limits[[k$rule]]
    first <- max.col(cbind(hit, TRUE), "first")
    data.frame(
      k,
      week = looks,
      flagged = vapply(seq_along(looks), function(j) mean(first <= j), 0),
      row.names = NULL
    )
  }))
  list(by_week = by_week, limits = data.frame(rule = names(limits), limit = unname(limits)))
}

# ---- 6. How many students ---------------------------------------------------------------------
ts_students_needed <- function(s) {
  v <- s$sd_trend^2 +
    ts_trend_sd(seq_len(s$weeks), s$noise_sd, s$noise_phi, ts_calendar(s)$event[seq_len(s$weeks)])^2
  data.frame(
    margin = s$trend_margins,
    trend_variance = v,
    students = ceiling((stats::qnorm(.975) / s$trend_margins)^2 * v)
  )
}
