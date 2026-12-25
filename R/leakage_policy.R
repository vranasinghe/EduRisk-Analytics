leakage_policy <- function() {
  vars <- c(
    "student_id", "age", "gender", "education_level", "school_type", "family_income",
    "parent_education", "urban_rural", "previous_exam_score", "previous_gpa",
    "attendance_percentage", "assignment_completion_rate", "class_participation",
    "study_hours_per_day", "self_study_hours", "private_tuition", "online_learning_hours",
    "study_consistency", "study_environment", "study_method", "revision_frequency",
    "practice_tests_completed", "notes_quality", "sleep_hours", "sleep_quality",
    "daily_screen_time", "physical_activity_hours", "break_frequency", "stress_level",
    "motivation_level", "internet_access", "device_availability", "educational_app_usage",
    "online_course_hours", "exam_difficulty", "exam_preparation_days", "questions_attempted",
    "questions_correct", "time_management_score", "exam_anxiety_level", "exam_score",
    "performance_grade", "pass_status", "performance_level"
  )
  p <- data.frame(
    variable = vars,
    role = "candidate_predictor",
    before_exam = "Plausible; measurement date unverified",
    leakage_risk = "Time of measurement unknown; no timestamps",
    early_warning_eligible = FALSE,
    decision = "Requires documented prediction-time scenario",
    stringsAsFactors = FALSE
  )
  id <- p$variable == "student_id"
  p$role[id] <- "identifier"
  p$decision[id] <- "Never a predictor"
  cohort <- p$variable == "education_level"
  p$role[cohort] <- "cohort_selector"
  p$decision[cohort] <- "Filter only; constant in undergraduate cohort"
  target <- p$variable %in% c("exam_score", "pass_status")
  p$role[target] <- "target"
  p$before_exam[target] <- "No; target exam outcome"
  p$decision[target] <- "Never a predictor of either target"
  derived <- p$variable %in% c("performance_grade", "performance_level")
  p$role[derived] <- "outcome_derived"
  p$before_exam[derived] <- "No; derived from target score"
  p$decision[derived] <- "Never a predictor"
  proxy <- p$variable %in% c("questions_attempted", "questions_correct")
  p$role[proxy] <- "post_exam"
  p$before_exam[proxy] <- "No; target examination responses"
  p$decision[proxy] <- "Never an early-warning predictor"
  p$leakage_risk[target | derived | proxy] <- "Direct target or post-outcome leakage"
  prior <- p$variable %in% c("previous_exam_score", "previous_gpa")
  p$before_exam[prior] <- "Prior by name; chronology must be confirmed"
  p$leakage_risk[prior] <- "Verify prior exam/GPA predates target and chosen cutoff; correlated baseline pair"
  difficulty <- p$variable == "exam_difficulty"
  p$before_exam[difficulty] <- "Unverified; exclude if assigned or judged after the exam"
  final <- p$variable %in%
    c(
      "exam_preparation_days", "attendance_percentage", "assignment_completion_rate",
      "practice_tests_completed"
    )
  p$leakage_risk[final] <- "Possible final-semester/exam total; cannot relabel as cutoff snapshot"
  p$leakage_risk[id] <- "Identifier memorization; no substantive predictive meaning"
  p$leakage_risk[cohort] <- "Cohort membership used for filtering, not modelling"
  p
}

assert_predictor_policy <- function(predictors, scenario_approved = FALSE) {
  p <- leakage_policy()
  if (!length(predictors) || anyDuplicated(predictors) || any(!predictors %in% p$variable)) {
    stop("Predictors must be a nonempty, unique subset of the documented schema.", call. = FALSE)
  }
  selected <- p[match(predictors, p$variable), ]
  if (any(selected$role != "candidate_predictor")) {
    stop(
      "Forbidden identifier, cohort selector, target or post-exam predictor requested.",
      call. = FALSE
    )
  }
  if (!isTRUE(scenario_approved)) {
    stop(
      "No predictors are currently approved for strict early warning; a documented cutoff/availability scenario is required.",
      call. = FALSE
    )
  }
  invisible(TRUE)
}
