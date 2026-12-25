# Test cases for the time-series proposal. Fixtures use hand-worked numbers; result cases check
# saved outputs.
ts_close <- function(a, b, tolerance = 1e-9) {
  stopifnot(length(a) == length(b), all(abs(unname(a) - unname(b)) <= tolerance))
}

ts_fails <- function(expr, pattern) {
  m <- tryCatch({
    force(expr)
    ""
  }, error = conditionMessage)
  stopifnot(grepl(pattern, m))
}

ts_fixture_cases <- function(root, config) {
  s <- config$settings
  schema <- config$schema
  small <- s
  small$semesters <- 2
  small$students_per_semester <- 40
  exact <- small
  for (k in c("sd_level", "sd_trend", "noise_sd", "missing_share")) exact[[k]] <- 0
  exact$withdraw_logit <- -50
  list(
    "Data with one record per student are refused as a time series" = function() {
      d <- data.frame(student_id = 1:5, exam_preparation_days = 1:5, study_hours_per_day = 1:5)
      z <- ts_source_check(d, "student_id")
      stopifnot(
        z$rows == 5, z$students == 5, z$most_records_per_student == 1, z$time_columns == 0,
        !z$time_series_possible
      )
      ts_fails(ts_require_weekly(d, "student_id", "week"), "one record")
      w <- data.frame(student_id = c(1, 1, 2, 2), week = c(1, 2, 1, 2))
      stopifnot(
        ts_source_check(w, "student_id")$time_series_possible,
        isTRUE(ts_require_weekly(w, "student_id", "week"))
      )
      ts_fails(ts_require_weekly(w[c(1, 1, 3), ], "student_id", "week"), "same week")
    },
    "Without noise, weekly hours equal the hand calculation" = function() {
      p <- ts_simulate(exact, 1)$weekly
      h <- function(a, w) unique(round(p$study_hours[p$semester == a & p$week == w], 9))
      ts_close(
        c(h(1, 1), h(1, 4), h(1, 6), h(1, 8), h(2, 6), h(2, 10)),
        c(8, 8 - .3 + 1.5, 8 - .5 - 3, 8 - .7 + 2.5, 8 - .1 - .5, 8 - .1 - .9 - 3)
      )
    },
    "The simulated panel passes its own validator, is repeatable and uses made-up codes" = function() {
      p <- ts_simulate(small, 3)
      stopifnot(
        length(ts_validate(p, schema)) == 0,
        nrow(p$students) == 80,
        all(grepl("^SIM_", p$students$student_code)),
        identical(p, ts_simulate(small, 3)),
        !identical(p$weekly, ts_simulate(small, 4)$weekly),
        anyNA(p$weekly$study_hours)
      )
      set.seed(9)
      a <- stats::runif(1)
      set.seed(9)
      invisible(ts_simulate(small, 3))
      stopifnot(identical(a, stats::runif(1)))
    },
    "The validator finds every planted error" = function() {
      p <- ts_simulate(small, 3)
      found <- function(change, pattern) {
        q <- change(p)
        m <- ts_validate(q, schema)
        stopifnot(any(grepl(pattern, m)))
      }
      i <- which(!is.na(p$weekly$sessions_attended))[1]
      found(
        function(q) {
          q$weekly <- rbind(q$weekly, q$weekly[1, ])
          q
        },
        "twice"
      )
      found(
        function(q) {
          q$weekly$week[1] <- 15
          q
        },
        "week.*above"
      )
      found(
        function(q) {
          q$weekly$study_hours[2] <- -1
          q
        },
        "study_hours.*below"
      )
      found(
        function(q) {
          q$weekly$sessions_attended[i] <- q$weekly$sessions_held[i] + 1
          q
        },
        "more classes attended"
      )
      found(
        function(q) {
          q$weekly$student_code[1] <- "SIM_X"
          q
        },
        "not in the students table"
      )
      found(
        function(q) {
          q$weekly$recorded_on[1] <- as.Date("2000-01-01")
          q
        },
        "before the week"
      )
      found(
        function(q) {
          q$students$previous_score[1] <- NA
          q
        },
        "previous_score.*missing"
      )
      found(
        function(q) {
          q$weekly$semester <- NULL
          q
        },
        "semester.*column"
      )
      found(
        function(q) {
          q$calendar$event[1] <- "party"
          q
        },
        "event.*allowed"
      )
      found(
        function(q) {
          q$students$consent[1] <- 0
          q
        },
        "consent"
      )
      found(
        function(q) {
          j <- match(q$weekly$student_code[1], q$outcomes$student_code)
          q$outcomes$withdrawn_week[j] <- 1
          q
        },
        "after withdrawal"
      )
      found(
        function(q) {
          q$calendar$week_start[2] <- q$calendar$week_start[1]
          q
        },
        "time order"
      )
    },
    "Features at week w use nothing recorded later" = function() {
      p <- ts_simulate(small, 3)
      a <- ts_features(p$weekly, 5)
      q <- p$weekly
      later <- q$week > 5
      q$study_hours[later] <- 40
      q$sessions_attended[later] <- 0L
      stopifnot(
        identical(a, ts_features(q, 5)),
        !identical(a$level, ts_features(p$weekly, 6)$level)
      )
    },
    "Features match a hand-worked class of two" = function() {
      w <- data.frame(
        student_code = rep(c("A", "B"), each = 3),
        semester = 1,
        week = rep(1:3, 2),
        study_hours = c(5, 7, 12, 7, 7, NA),
        sessions_held = 2,
        sessions_attended = c(2, 1, 0, 2, 2, NA)
      )
      f <- ts_features(w, 3)
      # Class averages: 6, 7, 12. A differs by -1, 0, 0 (mean -1/3, slope 0.5). B differs by 1, 0
      # (mean 0.5, slope -1). The missing week is not counted as 0.
      ts_close(f$level, c(-1 / 3, .5))
      ts_close(f$trend, c(.5, -1))
      ts_close(f$attendance, c(.5, 1))
    },
    "Early-warning rows drop students who already left and count later leavers as events" = function() {
      o <- data.frame(
        student_code = c("A", "B", "C", "D"),
        semester = 1,
        withdrawn_week = c(NA, 3, 6, NA),
        final_mark = c(70, NA, NA, 40)
      )
      z <- ts_at_risk(o, 4, 50)
      stopifnot(identical(z$student_code, c("A", "C", "D")), identical(z$event, c(0L, 1L, 1L)))
    },
    "A student whose last record is this week is still enrolled when the prediction is made" = function() {
      o <- data.frame(
        student_code = c("A", "B"),
        semester = 1,
        withdrawn_week = c(4, 4),
        final_mark = NA_real_
      )
      stopifnot(nrow(ts_at_risk(o, 4, 50)) == 2L, nrow(ts_at_risk(o, 5, 50)) == 0L)
    },
    "Leaving rows use last week's hours and stop when the student leaves" = function() {
      w <- data.frame(
        student_code = c(rep("A", 4), rep("B", 3)),
        semester = 1,
        week = c(1:4, 1:3),
        study_hours = c(5, 6, 7, 8, 9, 4, 1)
      )
      o <- data.frame(
        student_code = c("A", "B"),
        semester = 1,
        withdrawn_week = c(NA, 3),
        final_mark = c(60, NA)
      )
      z <- ts_leaving_rows(w, o, 3, 4)
      z <- z[order(z$student_code, z$week), ]
      stopifnot(
        identical(z$student_code, c("A", "A", "B", "B")),
        all(z$week == c(3, 4, 3, 4)),
        all(z$last_hours == c(6, 7, 4, 1)),
        all(z$left == c(0, 0, 0, 1))
      )
    },
    "Outcomes of the test semesters cannot change the predictions" = function() {
      s4 <- small
      s4$semesters <- 3
      s4$students_per_semester <- 120
      s4$train_semesters <- 1:2
      s4$test_semesters <- 3
      s4$landmark_weeks <- c(4, 8)
      p <- ts_simulate(s4, 5)
      q <- p
      i <- q$outcomes$semester == 3 & !is.na(q$outcomes$final_mark)
      q$outcomes$final_mark[i] <- 100 - q$outcomes$final_mark[i]
      a <- ts_early_warning(p, s4)
      b <- ts_early_warning(q, s4)
      stopifnot(
        identical(a$predictions$probability, b$predictions$probability),
        !identical(a$table$auc, b$table$auc),
        setequal(a$table$version, c("weekly", "previous_only", "wrong_future"))
      )
    },
    "SD of a student's trend matches the formula and a simulation" = function() {
      ts_close(ts_trend_sd(1:7, 2, 0), 2 / sqrt(28))
      e <- inf_seed(2, function() ts_noise(20000, 7, 2, .4))
      b <- drop(e %*% (1:7 - 4)) / 28
      stopifnot(
        abs(stats::sd(b) / ts_trend_sd(1:7, 2, .4) - 1) < .02,
        abs(stats::cor(e[, 3], e[, 4]) - .4) < .02,
        abs(stats::sd(e[, 7]) - 2) < .04
      )
    },
    "Flag chances agree with the normal formula for one look" = function() {
      d <- s
      d$detection_paths <- 20000
      z <- ts_detection(d)
      one <- z$by_week[
        z$by_week$rule == "single" & z$by_week$week == s$detection_first_week & z$by_week$noise_sd == 2,

      ]
      expected <- stats::pnorm(
        one$decline / ts_trend_sd(seq_len(s$detection_first_week), 2, s$noise_phi) -
          stats::qnorm(.95)
      )
      stopifnot(nrow(one) == 4L, all(abs(one$flagged - expected) < .015))
      full <- z$by_week[
        z$by_week$rule == "strict" & z$by_week$decline == 0 & z$by_week$week == s$weeks,
      ]
      stopifnot(all(abs(full$flagged - .1) < .012))
    },
    "The forecast uses earlier semesters only" = function() {
      p <- ts_simulate(small, 3)
      three <- small
      three$semesters <- 3
      p <- ts_simulate(three, 3)
      a <- ts_demand(p, three)
      q <- p
      last <- q$weekly$semester == 3
      q$weekly$study_hours[last] <- 1
      b <- ts_demand(q, three)
      stopifnot(
        identical(a$weeks$forecast, b$weeks$forecast),
        nrow(a$weeks) == 14,
        !identical(a$errors, b$errors)
      )
    },
    "Students needed follows the variance formula" = function() {
      z <- ts_students_needed(s)
      v <- z$trend_variance[1]
      stopifnot(
        all(z$students == ceiling((stats::qnorm(.975) / z$margin)^2 * v)),
        v > s$sd_trend^2,
        diff(z$students) > 0
      )
    },
    "Mixed and ordinary trend models return the weekly trend with an interval" = function() {
      p <- ts_simulate(small, 8)
      z <- ts_trend_fit(ts_model_rows(p, 1))
      stopifnot(
        identical(z$model, c("mixed", "ordinary")),
        all(z$low < z$estimate & z$estimate < z$high),
        all(abs(z$estimate + .1) < .25)
      )
    },
    "A panel on which the first fitting attempt fails is fitted with a rescaled week" = function() {
      hard <- s
      hard$semesters <- 1
      hard$students_per_semester <- 150
      rows <- ts_model_rows(ts_simulate(hard, 798196), 1)
      ts_fails(ts_mixed(rows), "invertible|convergence")
      z <- ts_trend_fit(rows)
      stopifnot(z$low[1] < -.1, z$high[1] > -.1)
      easy <- ts_model_rows(ts_simulate(small, 8), 1)
      ts_close(
        as.numeric(stats::logLik(ts_mixed(easy))),
        as.numeric(stats::logLik(ts_mixed(easy, TRUE))),
        1e-3
      )
    },
    "Repeated panels average the gain over the previous score within each panel" = function() {
      s4 <- small
      s4$semesters <- 3
      s4$students_per_semester <- 120
      s4$train_semesters <- 1:2
      s4$test_semesters <- 3
      s4$landmark_weeks <- c(4, 8)
      z <- ts_warning_repeats(s4, panels = 3)
      stopifnot(all(z$panels == 3), nrow(z) == 5L)
      a <- z[z$week == 4, ]
      ts_close(
        a$gain[a$version == "weekly"],
        a$auc[a$version == "weekly"] - a$auc[a$version == "previous_only"]
      )
      ts_close(a$gain[a$version == "previous_only"], 0)
    },
    "The simulation never reads the project data" = function() {
      code <- readLines(file.path(root, "R/13_timeseries_proposal.R"), warn = FALSE)
      all <- unlist(
        lapply(
          c("13_timeseries_proposal.R", "timeseries_reporting.R", "timeseries_pipeline.R"),
          function(f) readLines(file.path(root, "R", f), warn = FALSE)
        )
      )
      stopifnot(
        !any(grepl("student_exam_performance|load_dataset|filter_undergraduates", code)),
        !any(grepl("install[.]packages|setwd\\(", all))
      )
    }
  )
}

ts_result_cases <- function(root, result, config) {
  s <- config$settings
  read <- function(f) {
    utils::read.csv(file.path(root, "outputs/timeseries", f), stringsAsFactors = FALSE)
  }
  text <- function(f) {
    paste(readLines(file.path(root, f), encoding = "UTF-8", warn = FALSE), collapse = "\n")
  }
  list(
    "Project data: one record per student and no time column" = function() {
      z <- result$source
      stopifnot(
        z$rows == 100000L, z$students == 100000L, z$most_records_per_student == 1L,
        z$time_columns == 0L, !z$time_series_possible
      )
    },
    "Saved panel is valid, complete and marked as simulated" = function() {
      f <- c(
        students = "SIMULATED_students.csv",
        calendar = "SIMULATED_calendar.csv",
        weekly = "SIMULATED_weekly.csv",
        outcomes = "SIMULATED_outcomes.csv"
      )
      p <- lapply(f, read)
      stopifnot(
        all(vapply(p, function(z) all(z$simulated), TRUE)),
        nrow(p$students) == s$semesters * s$students_per_semester,
        all(grepl("^SIM_", p$weekly$student_code))
      )
      p <- lapply(p, function(z) {
        for (k in intersect(c("week_start", "recorded_on"), names(z))) z[[k]] <- as.Date(z[[k]])
        z
      })
      stopifnot(length(ts_validate(p, config$schema)) == 0)
    },
    "Trend recovery is judged by the limits fixed in advance" = function() {
      z <- read("trend_recovery.csv")
      m <- z[z$model == "mixed", ]
      stopifnot(
        all(z$repeats == s$recovery_repeats),
        m$accepted == (m$coverage >= s$coverage_limits[1] & m$coverage <= s$coverage_limits[2]),
        abs(
          z$spread_of_estimates[z$model == "ordinary"] / z$spread_expected[z$model == "ordinary"] -
            1
        ) < .2
      )
    },
    "Early warning is fitted on earlier and tested on later semesters" = function() {
      z <- read("early_warning.csv")
      stopifnot(
        max(s$train_semesters) < min(s$test_semesters),
        setequal(z$week[z$version == "weekly"], s$landmark_weeks),
        all(z$test_students <= length(s$test_semesters) * s$students_per_semester),
        all(diff(z$test_students[z$version == "weekly"]) <= 0),
        sum(z$version == "wrong_future") == 1L
      )
    },
    "Repeated panels use 200 fresh panels and the same weeks" = function() {
      z <- read("early_warning_repeats.csv")
      stopifnot(
        all(z$panels == TS_EXTRA_PANELS),
        setequal(z$week, s$landmark_weeks),
        z$auc[z$version == "wrong_future"] > z$auc[z$version == "weekly" & z$week == 4]
      )
    },
    "Strict rule keeps false alarms near 10% over the semester" = function() {
      z <- read("trend_flags.csv")
      z <- z[z$rule == "strict" & z$decline == 0 & z$week == s$weeks, ]
      stopifnot(
        nrow(z) == length(s$detection_noise_sd),
        all(abs(z$flagged - s$semester_false_alarm) < .012)
      )
    },
    "Report separates the plan from the simulated demonstration" = function() {
      r <- text("reports/timeseries_proposal.md")
      for (x in list(r)) {
        stopifnot(
          grepl("SIMULATED", x),
          grepl("No time series can be computed", x),
          !grepl("\\bNA\\b|NaN|\\bInf\\b|-0[.]0+\\b", x),
          grepl(ts_flag_sentence(result), x, fixed = TRUE)
        )
      }
      for (table in unique(config$schema$table)) stopifnot(grepl(table, r))
      stopifnot(grepl("100,000", r), grepl("consent", r), grepl("added after the first results", r))
    },
    "Protocol, settings and schema still match their frozen hashes" = function() {
      stopifnot(identical(ts_config(root)$settings, s))
    }
  )
}
