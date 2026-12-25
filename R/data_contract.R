# Expected categories/ranges below follow the generator inspected during Phase 0.
# Bounds describe this synthetic generator, not population inclusion criteria.
data_contract <- function() {
  names <- c(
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
  interpretation <- c(
    "Synthetic record identifier", "Age in years", "Reported gender category", "Education cohort",
    "School governance type", "Household income band", "Parent education category",
    "Residential location category", "Prior examination score in marks", "Prior GPA on 1-4 scale",
    "Attendance percentage", "Assignments completed as a percentage", "Class participation band",
    "Daily study hours", "Daily self-study hours", "Private tuition indicator",
    "Online learning hours", "Study consistency band", "Study environment category", "Study method",
    "Revision frequency", "Practice test count", "Notes quality band", "Sleep hours",
    "Sleep quality category", "Daily screen time hours", "Physical activity hours",
    "Break frequency", "Stress index", "Motivation band", "Internet access indicator",
    "Device access category", "Educational app usage band", "Online course hours",
    "Target examination difficulty tier", "Final preparation days",
    "Questions attempted in target exam", "Questions correct in target exam",
    "Time management index", "Exam anxiety index", "Target examination score in marks",
    "Score-derived grade", "Score-derived pass/fail status", "Score-derived performance band"
  )
  cat_levels <- list(
    gender = c("Female", "Male", "Other"),
    education_level = c("High School", "Undergraduate"),
    school_type = c("Charter", "Private", "Public"),
    family_income = c("High", "Low", "Lower-Middle", "Middle", "Upper-Middle"),
    parent_education = c("Associate", "Bachelor", "Doctorate", "High School", "Master"),
    urban_rural = c("Rural", "Suburban", "Urban"),
    class_participation = c("High", "Low", "Medium"),
    study_consistency = c("High", "Low", "Medium"),
    study_environment = c("Moderate", "Noisy", "Quiet"),
    study_method = c("Flashcards", "Group Study", "Practice Tests", "Self-Reading", "Summarizing"),
    revision_frequency = c("Daily", "Rarely", "Weekly"),
    notes_quality = c("Average", "Excellent", "Poor"),
    sleep_quality = c("Excellent", "Fair", "Good", "Poor"),
    break_frequency = c("Frequently", "Occasionally", "Rarely"),
    motivation_level = c("High", "Low", "Medium"),
    device_availability = c("Dedicated", "None", "Shared"),
    educational_app_usage = c("High", "Low", "Moderate"),
    exam_difficulty = c("Easy", "Hard", "Medium"),
    performance_grade = c("A", "B", "C", "D", "F"),
    pass_status = c("Fail", "Pass"),
    performance_level = c("High", "Low", "Medium")
  )
  integer_vars <- c(
    "age", "private_tuition", "practice_tests_completed", "stress_level", "internet_access",
    "exam_preparation_days", "questions_attempted", "questions_correct"
  )
  numeric_bounds <- list(
    age = c(14, 20),
    previous_exam_score = c(30, 100),
    previous_gpa = c(1, 4),
    attendance_percentage = c(40, 100),
    assignment_completion_rate = c(20, 100),
    study_hours_per_day = c(.5, 12),
    self_study_hours = c(.2, 10),
    private_tuition = c(0, 1),
    online_learning_hours = c(0, 15),
    practice_tests_completed = c(0, Inf),
    sleep_hours = c(3, 11),
    daily_screen_time = c(1, 14),
    physical_activity_hours = c(0, 12),
    stress_level = c(1, 10),
    internet_access = c(0, 1),
    online_course_hours = c(0, 20),
    exam_preparation_days = c(1, 30),
    questions_attempted = c(85, 100),
    questions_correct = c(0, 100),
    time_management_score = c(10, 100),
    exam_anxiety_level = c(1, 10),
    exam_score = c(0, 100)
  )
  missing <- c(
    "parent_education", "previous_gpa", "attendance_percentage", "notes_quality", "sleep_quality",
    "time_management_score"
  )
  contract <- data.frame(
    variable = names,
    expected_type = ifelse(
      names %in% integer_vars,
      "integer",
      ifelse(names %in% names(numeric_bounds), "double", "character")
    ),
    interpretation = interpretation,
    categories = vapply(names, function(n) paste(cat_levels[[n]], collapse = "|"), character(1)),
    minimum = vapply(
      names,
      function(n) if (is.null(numeric_bounds[[n]])) NA_real_ else numeric_bounds[[n]][1],
      numeric(1)
    ),
    maximum = vapply(
      names,
      function(n) if (is.null(numeric_bounds[[n]])) NA_real_ else numeric_bounds[[n]][2],
      numeric(1)
    ),
    missing_allowed = names %in% missing,
    stringsAsFactors = FALSE
  )
  contract$constraint_basis <- ifelse(
    contract$variable == "student_id",
    "Generator identifier format STU_######",
    ifelse(
      contract$categories != "",
      "Generator enumerated categories",
      "Generator clipping/distribution bounds; practice count has no fixed upper bound"
    )
  )
  contract$missing_policy <- ifelse(
    !contract$missing_allowed,
    "Required; missing values fail this source contract",
    ifelse(
      contract$expected_type == "character",
      "Blank -> NA; retain un-imputed; future training-fit explicit missing category",
      "Blank -> NA; retain un-imputed; future training-fit median with indicator"
    )
  )
  merge_policy <- leakage_policy()
  contract <- cbind(
    contract,
    merge_policy[
      match(contract$variable, merge_policy$variable), setdiff(names(merge_policy), "variable"),
      drop = FALSE
    ]
  )
  rownames(contract) <- NULL
  contract
}
