# Test cases for the dashboard. Fixture cases use the saved artifacts of earlier phases; result
# cases check the exported bundle and a real start.
app_close <- function(a, b, tolerance = 1e-9) {
  stopifnot(length(a) == length(b), !anyNA(a), all(abs(unname(a) - unname(b)) <= tolerance))
}

app_fails <- function(expr, pattern) {
  m <- tryCatch({
    force(expr)
    ""
  }, error = conditionMessage)
  stopifnot(grepl(pattern, m))
}

app_fixture_cases <- function(root, bundle) {
  v <- function() {
    split <- utils::read.csv(
      file.path(root, "outputs/models/split_manifest.csv"),
      stringsAsFactors = FALSE
    )
    u <- readRDS(file.path(root, "outputs/data_quality/undergraduate_non_imputed.rds"))
    u[split$partition == "validation", ]
  }
  records <- function(d) d[, bundle$fields$name, drop = FALSE]
  typical <- function() app_typical(bundle)
  list(
    "The small score model gives exactly the saved model's marks and intervals" = function() {
      d <- records(v())
      saved <- predict_exam_score(readRDS(file.path(root, "outputs/models/linear_model.rds")), d)
      mine <- app_score_mark(d, bundle)
      app_close(mine$estimate, saved$estimate, 1e-7)
      app_close(mine$low, saved$lower, 1e-7)
      app_close(mine$high, saved$upper, 1e-7)
    },
    "The small risk model gives exactly the saved model's calibrated risk" = function() {
      d <- records(v())
      app_close(
        app_score_classical(d, bundle),
        predict_failure_probability(
          readRDS(file.path(root, "outputs/models/logistic_model.rds")),
          d
        ),
        1e-10
      )
    },
    "Bayesian risk and interval equal the saved Phase 8 predictions" = function() {
      d <- v()[1:400, ]
      p <- readRDS(file.path(root, "outputs/bayesian/predictions.rds"))
      p <- p[p$predictors == "full_36" & p$model == "bayes_weak" & p$evaluation == "validation", ]
      p <- p[match(d$student_id, p$student_id), ]
      z <- app_score_risk(records(d), bundle)
      app_close(z$risk, p$probability)
      app_close(z$low, p$low)
      app_close(z$high, p$high)
    },
    "The form asks for exactly the 36 approved inputs and nothing about the outcome" = function() {
      policy <- leakage_policy()
      allowed <- policy$variable[policy$role == "candidate_predictor"]
      stopifnot(
        nrow(bundle$fields) == 36L,
        setequal(bundle$fields$name, allowed),
        !any(
          c(
            "exam_score", "pass_status", "performance_grade", "performance_level",
            "questions_correct", "questions_attempted", "student_id", "education_level"
          ) %in% bundle$fields$name
        ),
        all(nzchar(bundle$fields$label)),
        !anyDuplicated(bundle$fields$label)
      )
    },
    "Typical values and both examples are valid and can be scored" = function() {
      for (values in c(list(typical()), bundle$examples)) {
        stopifnot(!length(app_check(values, bundle$fields)))
        d <- app_record(values, bundle$fields)
        stopifnot(
          nrow(d) == 1L,
          is.finite(app_score_mark(d, bundle)$estimate),
          app_score_risk(d, bundle)$risk > 0
        )
      }
      risk <- function(k) {
        app_score_risk(app_record(bundle$examples[[k]], bundle$fields), bundle)$risk
      }
      stopifnot(risk("Higher-risk example") > .5, risk("Lower-risk example") < .13)
    },
    "Each invalid input is refused with a message that names the field" = function() {
      refuse <- function(name, value) {
        x <- typical()
        x[name] <- list(value)
        m <- app_check(x, bundle$fields)
        stopifnot(
          identical(names(m), name),
          grepl(bundle$fields$label[bundle$fields$name == name], m, fixed = TRUE)
        )
      }
      refuse("previous_exam_score", 101)
      refuse("previous_exam_score", 29.9)
      refuse("age", 17.5)
      refuse("study_hours_per_day", NA)
      refuse("study_hours_per_day", "abc")
      refuse("practice_tests_completed", -1)
      refuse("practice_tests_completed", Inf)
      refuse("gender", "Unknown")
      refuse("gender", "")
      refuse("exam_difficulty", "..NOVEL..")
      refuse("sleep_hours", NULL)
      refuse("stress_level", c(3, 4))
      x <- typical()
      x$age <- 40
      x$gender <- "?"
      stopifnot(length(app_check(x, bundle$fields)) == 2L)
      app_fails(app_record(x, bundle$fields), "Age")
    },
    "Not known is accepted only where the source data allow missing values" = function() {
      optional <- bundle$fields$name[bundle$fields$optional]
      stopifnot(
        setequal(
          optional,
          c(
            "parent_education", "previous_gpa", "attendance_percentage", "notes_quality",
            "sleep_quality", "time_management_score"
          )
        )
      )
      x <- typical()
      for (n in optional) x[n] <- list(NA)
      stopifnot(!length(app_check(x, bundle$fields)))
      d <- app_record(x, bundle$fields)
      stopifnot(all(is.na(d[optional])), is.finite(app_score_risk(d, bundle)$risk))
      y <- typical()
      y$age <- NA
      stopifnot(identical(names(app_check(y, bundle$fields)), "age"))
    },
    "An unusual combination of inputs is marked as extrapolation" = function() {
      stopifnot(!app_score_mark(app_record(typical(), bundle$fields), bundle)$unusual)
      x <- typical()
      x$practice_tests_completed <- 400
      stopifnot(app_score_mark(app_record(x, bundle$fields), bundle)$unusual)
    },
    "Reasons add up to the model's log-odds" = function() {
      for (values in bundle$examples) {
        d <- app_record(values, bundle$fields)
        r <- app_reasons(d, bundle)
        b <- colMeans(bundle$risk$draws)
        x <- c(1, unlist(p4_bake(bundle$risk$recipe, d)))
        stopifnot(nrow(r) == 36L, all(diff(abs(r$contribution)) <= 1e-12))
        app_close(attr(r, "average") + sum(r$contribution), sum(b * x))
      }
    },
    "The alert follows the locked cut-off, also exactly at it" = function() {
      k <- bundle$policy$cutoff
      app_close(k, 15 / 115)
      d <- function(risk, low, high) {
        app_decide(data.frame(risk = risk, low = low, high = high), bundle)
      }
      stopifnot(
        d(k, .1, .2)$alert, !d(k - 1e-9, .1, .2)$alert, d(.3, .1, .5)$unclear,
        !d(.6, .5, .7)$unclear, grepl("person", d(.6, .5, .7)$text)
      )
    },
    "The reliability line uses records with a similar risk, not a wide band" = function() {
      p <- readRDS(file.path(root, "outputs/bayesian/predictions.rds"))
      p <- p[
        p$predictors == "full_36" & p$model == "bayes_weak" & p$evaluation == "unused_training",
      ]
      for (r in c(0, .007, .1, .1397, .877, .9999, 1)) {
        z <- app_nearby(r, bundle)
        inside <- p$probability >= z$from & (p$probability < z$to | z$to == 1)
        stopifnot(
          r >= z$from, r <= z$to, z$to - z$from <= .1 + 1e-9, z$students == sum(inside),
          z$students >= 100
        )
        app_close(z$observed, mean(p$actual[inside]))
      }
    },
    "Small negative numbers are not shown as minus zero" = function() {
      stopifnot(
        app_pct(-1e-5, 1) == "0.0%", app_num(-1e-5, 1) == "0.0", app_change(-1e-5) == "0.0%",
        app_change(.0112) == "+1.1%", app_change(-.0112) == "-1.1%", app_pct(-.05) == "-5%"
      )
    },
    "With costs 100 and 15 the cost page repeats the Phase 9 table" = function() {
      saved <- utils::read.csv(file.path(root, "outputs/decision/confusion_matrices.csv"))
      saved <- saved[saved$records == "validation", ]
      z <- app_costs(bundle, 100, 15)
      for (k in c("chosen", "half")) {
        a <- z[z$rule == k, ]
        b <- saved[abs(saved$limit - a$cutoff) < 1e-9, ]
        stopifnot(
          nrow(b) == 1L, a$caught == b$found, a$missed_failures == b$missed,
          a$false_alerts == b$false_alerts
        )
        app_close(a$cost_per_1000, b$cost_per_1000, 1e-6)
      }
      every <- utils::read.csv(file.path(root, "outputs/decision/every_limit_validation.csv"))
      app_close(z$cost_per_1000[z$rule == "all"], every$cost_per_1000[every$cutoff == 0], 1e-6)
      app_close(z$cost_per_1000[z$rule == "none"], 1000 * 100 * mean(bundle$scenario$failed), 1e-6)
    },
    "Capacity, own cut-off and weaker support change the result as expected" = function() {
      a <- app_costs(bundle, 100, 15, capacity = .1)
      n <- length(bundle$scenario$risk)
      stopifnot(a$alerts[a$rule == "chosen"] == floor(.1 * n))
      b <- app_costs(bundle, 100, 15, works = .5)
      app_close(b$cutoff[b$rule == "chosen"], 15 / 65)
      own <- app_costs(bundle, 100, 15, own = .3)
      app_close(own$cutoff[own$rule == "chosen"], .3)
      full <- app_costs(bundle, 100, 15)
      stopifnot(
        b$cost_per_1000[b$rule == "all"] > full$cost_per_1000[full$rule == "all"],
        b$cost_per_1000[b$rule == "none"] == full$cost_per_1000[full$rule == "none"]
      )
      curve <- app_cost_curve(bundle, 100, 15, 1)
      app_close(
        curve$cost_per_1000[abs(curve$cutoff - .5) < 1e-9],
        full$cost_per_1000[full$rule == "half"],
        1e-6
      )
      weak <- app_cost_curve(bundle, 80, 20, .6)
      w <- app_costs(bundle, 80, 20, works = .6, own = .4)
      app_close(
        weak$cost_per_1000[abs(weak$cutoff - .4) < 1e-9],
        w$cost_per_1000[w$rule == "chosen"],
        1e-6
      )
    },
    "A cheaper rule is suggested only if it respects the alert limit" = function() {
      stopifnot(
        is.na(app_cheaper(app_costs(bundle, 100, 15), 1)),
        is.na(app_cheaper(app_costs(bundle, 100, 15, capacity = .1), .1)),
        identical(app_cheaper(app_costs(bundle, 100, 15, own = .9), 1), "half"),
        identical(app_cheaper(app_costs(bundle, 1000, 1, own = .9), 1), "all"),
        identical(app_cheaper(app_costs(bundle, 1, 1000, own = .01), .5), "none")
      )
    },
    "Invalid costs are refused in plain words" = function() {
      ok <- app_check_costs(100, 15, 100, 100)
      stopifnot(!length(ok))
      for (bad in list(
          c(0, 15, 100, 100), c(100, -1, 100, 100), c(NA, 15, 100, 100), c(100, 15, 0, 100),
          c(100, 15, 100, 101), c(100, 15, 100, 0), c(1e9, 15, 100, 100)
        )) {
        stopifnot(length(app_check_costs(bad[1], bad[2], bad[3], bad[4])) == 1L)
      }
    },
    "Unfiltered groups match the Phase 2 table and an empty filter is handled" = function() {
      saved <- utils::read.csv(
        file.path(root, "outputs/eda/tables/subgroups.csv"),
        stringsAsFactors = FALSE
      )
      saved <- saved[
        saved$cohort == "undergraduate" & saved$variable == "exam_difficulty" & saved$group_n > 0,
      ]
      stopifnot(nrow(saved) == 3L)
      z <- app_groups(app_filter(bundle$students, list()), "exam_difficulty", bundle$fields)
      z <- z[match(saved$category, z$group), ]
      stopifnot(all(z$n == saved$group_n), all(z$failed == saved$fail))
      app_close(z$mean_mark, saved$mean, 1e-8)
      stopifnot(all(z$low < z$failed / z$n & z$failed / z$n < z$high))
      none <- app_filter(bundle$students, list(gender = "nobody"))
      stopifnot(nrow(none) == 0L, is.null(app_groups(none, "exam_difficulty", bundle$fields)))
    },
    "Numeric groups use every record once and show unknown values as a group" = function() {
      for (n in c(
          "previous_exam_score", "practice_tests_completed", "private_tuition",
          "attendance_percentage"
        )) {
        z <- app_groups(bundle$students, n, bundle$fields)
        stopifnot(sum(z$n) == 40248L, any(z$group == "Not known") == anyNA(bundle$students[[n]]))
      }
    },
    "Missing PCA or Bayesian results give a notice and the rest still works" = function() {
      less <- bundle
      less$risk <- NULL
      less$status$bayesian <- "not run"
      less$status$pca <- "not run"
      page <- as.character(htmltools::renderTags(app_ui(less))$html)
      stopifnot(lengths(regmatches(page, gregexpr("has not been run", page))) >= 2L)
      d <- app_record(typical(), bundle$fields)
      stopifnot(is.null(app_score_risk(d, less)), is.finite(app_score_mark(d, less)$estimate))
      shiny::testServer(app_server(less), {
        do.call(session$setInputs, c(app_inputs(app_typical(less), less$fields), score = 1))
        stopifnot(grepl("has not been run", output$risk_card$html))
      })
    },
    "The server scores valid inputs and shows no result for invalid ones" = function() {
      shiny::testServer(app_server(bundle), {
        x <- app_inputs(app_typical(bundle), bundle$fields)
        do.call(session$setInputs, c(x, score = 1))
        stopifnot(
          grepl("marks", output$mark_card$html),
          grepl("%", output$risk_card$html, fixed = TRUE),
          !length(scored()$errors)
        )
        x$in_previous_exam_score <- 250
        do.call(session$setInputs, c(x, score = 2))
        stopifnot(
          length(scored()$errors) == 1L,
          grepl("between 30 and 100", output$form_errors$html),
          !grepl("marks", output$mark_card$html)
        )
        x$in_previous_exam_score <- 70
        do.call(session$setInputs, x)
        stopifnot(grepl("changed", output$stale$html))
      })
    },
    "No model is fitted while the app runs" = function() {
      count <- 0
      trap <- function() count <<- count + 1
      for (f in c("lm", "glm", "lm.fit", "glm.fit", "prcomp")) {
        suppressMessages(trace(f, tracer = trap, where = asNamespace("stats"), print = FALSE))
      }
      on.exit(
        for (f in c("lm", "glm", "lm.fit", "glm.fit", "prcomp")) {
          suppressMessages(untrace(f, where = asNamespace("stats")))
        }
      )
      shiny::testServer(app_server(bundle), {
        do.call(
          session$setInputs,
          c(
            app_inputs(app_typical(bundle), bundle$fields),
            score = 1,
            cost_missed = 100,
            cost_false = 15,
            cost_help = 0,
            works = 100,
            capacity = 100,
            rule = "formula",
            own = 13,
            explore_by = "previous_exam_score",
            test_family = "all"
          )
        )
        output$risk_card
        output$cost_table
        output$explore_table
        output$tests_table
      })
      stopifnot(count == 0)
    },
    "The app code holds no training call, no internet address and no outdated numbers" = function() {
      files <- c(
        file.path(root, "app.R"),
        list.files(file.path(root, "dashboard/modules"), full.names = TRUE)
      )
      code <- unlist(lapply(files, readLines, warn = FALSE))
      stopifnot(
        length(files) >= 3L,
        !any(grepl("\\b(lm|glm|prcomp|stan_glm|train|nls|gam)\\(", code)),
        !any(grepl("https?://|font_google|install[.]packages|setwd\\(", code)),
        !any(grepl("93[.]82|41,?435|85,?000|0[.]89\\b", code))
      )
      loaded <- app_modules()
      stopifnot(
        !any(grepl("pipeline|predictive_models|predictive_reporting|inference_|eda_", loaded))
      )
    },
    "Every page carries the synthetic label and every input has a label" = function() {
      page <- as.character(htmltools::renderTags(app_ui(bundle))$html)
      stopifnot(grepl("Synthetic data", page, fixed = TRUE))
      ids <- regmatches(page, gregexpr("<(input|select)[^>]* id=\"[^\"]+\"", page))[[1]]
      ids <- sub(".* id=\"([^\"]+)\"", "\\1", ids)
      ids <- ids[!grepl("selectized$", ids)]
      stopifnot(length(ids) >= 36L)
      for (i in ids) {
        stopifnot(
          grepl(sprintf("for=\"%s\"", i), page, fixed = TRUE) ||
            grepl(sprintf("id=\"%s-label\"", i), page, fixed = TRUE)
        )
      }
      stopifnot(!grepl("<img(?![^>]*alt=\"[^\"]{10})", page, perl = TRUE))
    },
    "A bundle that is missing or was changed is refused" = function() {
      d <- tempfile()
      dir.create(file.path(d, "dashboard/data"), recursive = TRUE)
      dir.create(file.path(d, "outputs/dashboard"), recursive = TRUE)
      on.exit(unlink(d, recursive = TRUE))
      app_fails(app_load(d), "step=dashboard")
      file <- file.path(d, "dashboard/data/app_bundle.rds")
      saveRDS(list(version = 1), file)
      utils::write.csv(
        data.frame(path = "dashboard/data/app_bundle.rds", md5 = unname(tools::md5sum(file))),
        file.path(d, "outputs/dashboard/bundle_manifest.csv"),
        row.names = FALSE
      )
      stopifnot(app_load(d)$version == 1)
      saveRDS(list(version = 2), file)
      app_fails(app_load(d), "changed")
    }
  )
}

app_result_cases <- function(root, started) {
  list(
    "The app starts in its own process, answers and stays up" = function() {
      stopifnot(
        started$status == 200L,
        started$alive,
        started$seconds < 60,
        grepl("Synthetic data", started$page, fixed = TRUE),
        !grepl("Error in", started$log)
      )
    },
    "The exported bundle lists its sources and they are unchanged" = function() {
      b <- app_load(root)
      stopifnot(
        nrow(b$sources) >= 20L,
        !length(app_stale(root, b)),
        !"training_ids" %in% names(b$risk$recipe),
        !"student_id" %in% names(b$students)
      )
    },
    "Every figure and report shown in the app exists" = function() {
      b <- app_load(root)
      stopifnot(
        all(file.exists(file.path(root, b$figures$path))),
        all(file.exists(file.path(root, b$reports$path))),
        nrow(b$reports) >= 8L
      )
      for (p in b$reports$path) {
        h <- app_report_html(root, p)
        stopifnot(grepl("<h2", h), !grepl("<h1", h), !grepl("src=\"[.][.]/", h))
      }
    }
  )
}
