empty_issues <- function() {
  data.frame(
    variable = character(),
    rule = character(),
    n = integer(),
    examples = character(),
    severity = character()
  )
}

validate_data <- function(data, contract = data_contract(), expected_rows = NULL) {
  issues <- empty_issues()
  add <- function(v, rule, idx = integer(), examples = "", severity = "error", n = length(idx)) {
    issues <<- rbind(
      issues,
      data.frame(
        variable = v,
        rule = rule,
        n = as.integer(n),
        examples = paste(head(examples, 5), collapse = " | "),
        severity = severity
      )
    )
  }
  if (!is.data.frame(data)) {
    add("*", "Input is not a data frame", n = 1)
    return(issues)
  }
  if (anyDuplicated(names(data))) {
    add("*", "Duplicate column names", n = sum(duplicated(names(data))))
  }
  missing <- setdiff(contract$variable, names(data))
  extra <- setdiff(names(data), contract$variable)
  if (length(missing)) add("*", "Missing required columns", examples = missing, n = length(missing))
  if (length(extra)) add("*", "Unexpected columns", examples = extra, n = length(extra))
  if (!is.null(expected_rows) && nrow(data) != expected_rows) {
    add("*", "Unexpected row count", examples = nrow(data), n = 1)
  }
  for (i in seq_len(nrow(contract))) {
    s <- contract[i, ]
    if (!s$variable %in% names(data)) next
    x <- data[[s$variable]]
    type_ok <- switch(
      s$expected_type,
      character = is.character(x),
      integer = is.integer(x),
      double = is.double(x),
      FALSE
    )
    if (!type_ok) {
      add(s$variable, paste("Expected", s$expected_type, "but got", class(x)[1]), n = length(x))
      next
    }
    if (!s$missing_allowed && anyNA(x)) {
      add(s$variable, "Missing values prohibited", which(is.na(x)))
    }
    if (is.numeric(x)) {
      bad <- !is.na(x) & (!is.finite(x) | x < s$minimum | x > s$maximum)
      if (any(bad)) add(s$variable, "Numerical range violation", which(bad), x[bad])
    } else {
      if (any(!is.na(x) & trimws(x) == "")) {
        add(s$variable, "Unnormalized blank", which(!is.na(x) & trimws(x) == ""))
      }
      if (nzchar(s$categories)) {
        allowed <- strsplit(s$categories, "|", fixed = TRUE)[[1]]
        bad <- !is.na(x) & !x %in% allowed
        if (any(bad)) add(s$variable, "Unexpected category", which(bad), unique(x[bad]))
      }
    }
  }
  if ("student_id" %in% names(data)) {
    ids <- data$student_id
    bad <- !is.na(ids) & !grepl("^STU_[0-9]{6}$", ids)
    if (any(bad)) add("student_id", "Invalid identifier format", which(bad), ids[bad])
    dup <- duplicated(ids)
    if (any(dup)) add("student_id", "Duplicate identifiers", which(dup), ids[dup])
  }
  dup <- duplicated(data)
  if (any(dup)) add("*", "Duplicate rows", which(dup))
  # Evaluate outcome relationships only when all needed values are present and typed.
  if (all(c("exam_score", "pass_status", "performance_grade", "performance_level") %in% names(data)) &&
      is.numeric(data$exam_score)) {
    score <- data$exam_score
    rules <- list(
      pass_status = ifelse(score >= 50, "Pass", "Fail"),
      performance_grade = ifelse(
        score >= 85,
        "A",
        ifelse(score >= 75, "B", ifelse(score >= 65, "C", ifelse(score >= 50, "D", "F")))
      ),
      performance_level = ifelse(score >= 80, "High", ifelse(score >= 60, "Medium", "Low"))
    )
    for (n in names(rules)) {
      bad <- !is.na(data[[n]]) & !is.na(rules[[n]]) & data[[n]] != rules[[n]]
      if (any(bad)) add(n, "Outcome inconsistent with score rule", which(bad))
    }
  }
  if (all(c("questions_correct", "questions_attempted") %in% names(data)) &&
      is.numeric(data$questions_correct) && is.numeric(data$questions_attempted)) {
    bad <- which(data$questions_correct > data$questions_attempted)
    if (length(bad)) add("questions_correct", "Exceeds attempted questions", bad)
  }
  issues
}

stop_for_issues <- function(issues) {
  errors <- issues[issues$severity == "error", , drop = FALSE]
  if (nrow(errors)) {
    msg <- paste(
      "Dataset validation failed:",
      paste(paste(errors$variable, errors$rule, sep = ": "), collapse = "; ")
    )
    stop(
      structure(
        list(message = msg, call = NULL, issues = issues),
        class = c("data_validation_error", "error", "condition")
      )
    )
  }
  invisible(TRUE)
}
