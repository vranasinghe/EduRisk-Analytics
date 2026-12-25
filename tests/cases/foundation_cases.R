# Shared deterministic checks; native testthat when available, base runner otherwise.
phase1_test_cases <- function(root, data, undergraduate) {
  expect_failure <- function(expr, pattern) {
    e <- tryCatch({
      force(expr)
      NULL
    }, error = identity)
    if (is.null(e) || !grepl(pattern, conditionMessage(e), ignore.case = TRUE)) {
      stop(paste("Expected clear error matching:", pattern), call. = FALSE)
    }
    invisible(TRUE)
  }
  issues_contain <- function(d, rule) {
    x <- validate_data(d)
    stopifnot(any(grepl(rule, x$rule, ignore.case = TRUE)))
    expect_failure(stop_for_issues(x), "validation failed")
  }
  fixture <- data[1:4, , drop = FALSE]
  attr(fixture, "ingestion_log") <- NULL
  csv_check <- function(d, fn) {
    path <- tempfile(fileext = ".csv")
    on.exit(unlink(path), add = TRUE)
    utils::write.csv(d, path, row.names = FALSE, na = "")
    fn(path)
  }
  synthetic_training <- data.frame(
    previous_exam_score = c(40, NA, 60),
    family_income = c("Low", NA, "High")
  )
  fit_fixture <- function() {
    fit_preprocessor(
      synthetic_training,
      c("previous_exam_score", "family_income"),
      role = "training",
      scenario_approved = TRUE
    )
  }
  list(
    "Original CSV loads from portable root" = function() {
      stopifnot(is.data.frame(data), nrow(data) == 100000L, ncol(data) == 44L)
    },
    "All 44 columns and normalized types validate" = function() {
      stopifnot(
        identical(names(data), data_contract()$variable),
        nrow(validate_data(data, expected_rows = 100000L)) == 0L
      )
    },
    "Undergraduate population is independently verified" = function() {
      stopifnot(
        nrow(undergraduate) == 40248L,
        all(undergraduate$education_level == "Undergraduate")
      )
    },
    "Undergraduate outcomes independently verified" = function() {
      stopifnot(
        sum(undergraduate$pass_status == "Pass") == 31195L,
        sum(undergraduate$pass_status == "Fail") == 9053L
      )
    },
    "All original cohort identifiers preserved in order" = function() {
      stopifnot(
        identical(
          undergraduate$student_id,
          data$student_id[data$education_level == "Undergraduate"]
        ),
        !anyDuplicated(undergraduate$student_id)
      )
    },
    "Full missingness matches independent Phase 0 blank counts" = function() {
      ref <- utils::read.csv(file.path(root, "tests/baseline/blank_counts.csv"))
      stopifnot(
        identical(as.integer(colSums(is.na(data))), as.integer(ref$blank)),
        sum(is.na(data)) == 49196L
      )
    },
    "Undergraduate categorical blanks now represented as NA" = function() {
      stopifnot(
        sum(is.na(undergraduate$parent_education)) == 2587L,
        sum(is.na(undergraduate$notes_quality)) == 3356L,
        sum(is.na(undergraduate$sleep_quality)) == 2735L
      )
    },
    "No missing predictor rows silently removed or imputed" = function() {
      stopifnot(
        nrow(undergraduate) == sum(data$education_level == "Undergraduate"),
        anyNA(undergraduate),
        sum(is.na(undergraduate$attendance_percentage)) > 0
      )
    },
    "Whitespace categorical blanks normalized; meaningful None retained" = function() {
      d <- fixture
      d$notes_quality[1] <- "   "
      d$device_availability[1] <- " None "
      d$gender[1] <- " Male "
      csv_check(d, function(p) {
        x <- load_dataset(p)
        stopifnot(
          is.na(x$notes_quality[1]), x$device_availability[1] == "None", x$gender[1] == "Male",
          identical(x$student_id, d$student_id)
        )
      })
    },
    "Unexpected categories rejected" = function() {
      d <- fixture
      d$gender[1] <- "invalid category"
      issues_contain(d, "Unexpected category")
      csv_check(d, function(p) expect_failure(load_dataset(p), "Unexpected category"))
    },
    "Literal Unknown and NA are not silently treated as blanks" = function() {
      d <- fixture
      d$notes_quality[1] <- "Unknown"
      d$sleep_quality[1] <- "NA"
      csv_check(d, function(p) {
        x <- load_dataset(p, validate = FALSE)
        stopifnot(x$notes_quality[1] == "Unknown", x$sleep_quality[1] == "NA")
        expect_failure(stop_for_issues(validate_data(x)), "Unexpected category")
      })
    },
    "Range violations reported without dropping records" = function() {
      d <- fixture
      d$exam_score[1] <- 101
      issues_contain(d, "range violation")
      stopifnot(nrow(d) == nrow(fixture))
    },
    "Duplicate identifiers detected" = function() {
      d <- fixture
      d$student_id[2] <- d$student_id[1]
      issues_contain(d, "Duplicate identifiers")
      expect_failure(filter_undergraduates(d), "unique")
    },
    "Duplicate rows detected" = function() {
      issues_contain(rbind(fixture, fixture[1, , drop = FALSE]), "Duplicate rows")
    },
    "Outcome score rules checked" = function() {
      d <- fixture
      d$pass_status[1] <- ifelse(d$exam_score[1] >= 50, "Fail", "Pass")
      issues_contain(d, "Outcome inconsistent")
    },
    "Post-exam question consistency checked" = function() {
      d <- fixture
      d$questions_correct[1] <- 100L
      d$questions_attempted[1] <- 85L
      issues_contain(d, "Exceeds attempted")
    },
    "Wrong R storage types flagged" = function() {
      d <- fixture
      d$age <- as.character(d$age)
      issues_contain(d, "Expected integer")
    },
    "Missing required input fails clearly" = function() {
      expect_failure(load_dataset(file.path(root, "not_a_real_source.csv")), "unavailable")
    },
    "Missing columns rejected" = function() {
      csv_check(fixture[-1], function(p) expect_failure(load_dataset(p), "44 fields"))
    },
    "Invalid numerical tokens rejected without coercing to NA" = function() {
      d <- fixture
      d$previous_gpa <- as.character(d$previous_gpa)
      d$previous_gpa[1] <- "not-a-number"
      csv_check(d, function(p) expect_failure(load_dataset(p), "invalid numeric tokens"))
    },
    "Fractional counts rejected" = function() {
      d <- fixture
      d$questions_attempted[1] <- 90.5
      csv_check(d, function(p) expect_failure(load_dataset(p), "whole numbers"))
    },
    "Malformed or empty CSV rejected" = function() {
      p <- tempfile()
      on.exit(unlink(p), add = TRUE)
      writeLines("a,b\n1", p)
      expect_failure(load_dataset(p), "malformed")
      writeLines(character(), p)
      expect_failure(load_dataset(p), "empty")
    },
    "Identifier bytes are not silently trimmed" = function() {
      d <- fixture
      d$student_id[1] <- paste0(" ", d$student_id[1])
      csv_check(d, function(p) expect_failure(load_dataset(p), "identifier format"))
    },
    "Invalid cohort values cannot disappear" = function() {
      d <- fixture
      d$education_level[1] <- NA_character_
      expect_failure(filter_undergraduates(d), "no records were silently excluded")
    },
    "Raw data file still has its recorded hash" = function() {
      stopifnot(all(verify_preservation(root)$unchanged))
    },
    "Leakage policy covers all 44 variables and approves none yet" = function() {
      p <- leakage_policy()
      stopifnot(setequal(p$variable, names(data)), !any(p$early_warning_eligible))
      for (n in c(
          "student_id", "education_level", "exam_score", "pass_status", "performance_grade",
          "performance_level", "questions_correct", "questions_attempted"
        )) {
        expect_failure(assert_predictor_policy(n, TRUE), "Forbidden")
      }
    },
    "Predictor timing scenario is mandatory" = function() {
      expect_failure(
        fit_preprocessor(synthetic_training, "previous_exam_score", role = "training"),
        "cutoff/availability"
      )
    },
    "Preprocessing fit rejects evaluation role" = function() {
      expect_failure(
        fit_preprocessor(
          synthetic_training,
          "previous_exam_score",
          role = "evaluation",
          scenario_approved = TRUE
        ),
        "only with role='training'"
      )
    },
    "Training median learned only from supplied training fixture" = function() {
      fit <- fit_fixture()
      stopifnot(fit$parameters$previous_exam_score$median == 50, fit$training_n == 3L)
    },
    "Evaluation mutation cannot alter fitted preprocessing" = function() {
      fit <- fit_fixture()
      before <- serialize(fit, NULL)
      evaluation <- data.frame(previous_exam_score = c(NA, 99), family_income = c("Middle", NA))
      a <- apply_preprocessor(fit, evaluation)
      evaluation$previous_exam_score[2] <- 30
      b <- apply_preprocessor(fit, evaluation)
      stopifnot(
        identical(before, serialize(fit, NULL)),
        a$previous_exam_score[1] == 50,
        b$previous_exam_score[1] == 50,
        identical(levels(a$family_income), levels(b$family_income)),
        as.character(a$family_income[1]) == "..NOVEL.."
      )
    },
    "Missing indicators and categorical missing values are explicit" = function() {
      fit <- fit_fixture()
      x <- apply_preprocessor(fit, synthetic_training)
      stopifnot(
        !anyNA(x),
        x$previous_exam_score__missing[2] == 1L,
        as.character(x$family_income[2]) == "..MISSING..",
        identical(
          names(x),
          c(
            "previous_exam_score", "previous_exam_score__missing", "family_income",
            "family_income__missing", "family_income__novel"
          )
        )
      )
    },
    "Entirely missing training median fails clearly" = function() {
      d <- data.frame(previous_exam_score = c(NA_real_, NA_real_))
      expect_failure(
        fit_preprocessor(d, "previous_exam_score", role = "training", scenario_approved = TRUE),
        "entirely missing"
      )
    },
    "Root discovery works from nested directory" = function() {
      stopifnot(
        identical(find_project_root(file.path(root, "tests")), normalizePath(root, winslash = "/")),
        !any(grepl("Users/", readLines(file.path(root, "scripts/run_analysis.R")), fixed = TRUE))
      )
    },
    "Dependency diagnostics and errors identify missing package" = function() {
      x <- environment_diagnostics(root, c("renv", "phase1_nonexistent_package"))
      stopifnot(!x$available[2], grepl("setup_environment", x$action[2]))
      expect_failure(
        require_project_package("phase1_nonexistent_package"),
        "unavailable.*setup_environment"
      )
    },
    "Schema and leakage exports are complete" = function() {
      s <- utils::read.csv(file.path(root, "config/data_schema.csv"))
      p <- utils::read.csv(file.path(root, "config/leakage_policy.csv"))
      stopifnot(
        nrow(s) == 44L,
        nrow(p) == 44L,
        all(
          c(
            "expected_type", "observed_type", "interpretation", "missing_policy", "role",
            "before_exam", "leakage_risk", "early_warning_eligible"
          ) %in% names(s)
        )
      )
    },
    "Saved cohort remains non-imputed and source IDs identical" = function() {
      x <- readRDS(file.path(root, "outputs/data_quality/undergraduate_non_imputed.rds"))
      stopifnot(identical(x, undergraduate))
    },
    "Missing pattern counts partition both populations" = function() {
      p <- utils::read.csv(file.path(root, "outputs/data_quality/missing_patterns.csv"))
      stopifnot(
        sum(p$n[p$cohort == "full"]) == nrow(data),
        sum(p$n[p$cohort == "undergraduate"]) == nrow(undergraduate)
      )
    },
    "Quality report contains measured score distribution" = function() {
      p <- utils::read.csv(file.path(root, "outputs/data_quality/score_distribution.csv"))
      stopifnot(
        sum(p$count[p$cohort == "full"]) == nrow(data),
        sum(p$count[p$cohort == "undergraduate"]) == nrow(undergraduate)
      )
    }
  )
}
