load_dataset <- function(path, contract = data_contract(), validate = TRUE, expected_rows = NULL) {
  if (!file.exists(path) || dir.exists(path)) {
    stop(paste("CSV file is unavailable:", path), call. = FALSE)
  }
  if (file.info(path)$size == 0) stop("CSV file is empty.", call. = FALSE)
  fields <- tryCatch(
    utils::count.fields(path, sep = ",", quote = "\"", comment.char = "", blank.lines.skip = FALSE),
    error = function(e) {
      stop(paste("CSV structure could not be read:", conditionMessage(e)), call. = FALSE)
    }
  )
  if (!length(fields) || anyNA(fields) || any(fields != nrow(contract))) {
    stop(
      "CSV is malformed: every record must have exactly 44 fields with balanced quotes.",
      call. = FALSE
    )
  }
  raw <- tryCatch(
    utils::read.csv(
      path,
      colClasses = "character",
      na.strings = NULL,
      check.names = FALSE,
      stringsAsFactors = FALSE,
      comment.char = "",
      fill = FALSE,
      blank.lines.skip = FALSE
    ),
    error = function(e) stop(paste("CSV read failed:", conditionMessage(e)), call. = FALSE)
  )
  if (anyDuplicated(names(raw)) || !setequal(names(raw), contract$variable)) {
    stop(
      "CSV columns do not match the required schema (missing, extra or duplicate names).",
      call. = FALSE
    )
  }
  raw <- raw[contract$variable]
  token_log <- data.frame(
    variable = contract$variable,
    blank_or_whitespace = integer(nrow(contract)),
    literal_NA = integer(nrow(contract)),
    literal_Unknown = integer(nrow(contract)),
    whitespace_normalized = integer(nrow(contract))
  )
  clean <- raw
  for (i in seq_len(nrow(contract))) {
    s <- contract[i, ]
    x <- raw[[s$variable]]
    trimmed <- trimws(x)
    blank <- trimmed == ""
    token_log$blank_or_whitespace[i] <- sum(blank)
    token_log$literal_NA[i] <- sum(trimmed == "NA")
    token_log$literal_Unknown[i] <- sum(trimmed == "Unknown")
    # Preserve identifier bytes; surrounding whitespace there is a validation failure.
    if (s$variable == "student_id") trimmed <- x
    token_log$whitespace_normalized[i] <- sum(x != trimmed)
    trimmed[blank] <- NA_character_
    if (s$expected_type != "character") {
      numeric <- suppressWarnings(as.numeric(trimmed))
      bad <- !is.na(trimmed) & (is.na(numeric) | !is.finite(numeric))
      if (any(bad)) {
        stop(
          sprintf(
            "Column %s contains invalid numeric tokens: %s",
            s$variable,
            paste(head(unique(trimmed[bad]), 5), collapse = ", ")
          ),
          call. = FALSE
        )
      }
      if (s$expected_type == "integer") {
        if (any(numeric != trunc(numeric) | abs(numeric) > .Machine$integer.max, na.rm = TRUE)) {
          stop(
            paste("Column", s$variable, "requires whole numbers in R integer range."),
            call. = FALSE
          )
        }
        clean[[s$variable]] <- as.integer(numeric)
      } else {
        clean[[s$variable]] <- numeric
      }
    } else {
      clean[[s$variable]] <- trimmed
    }
  }
  attr(clean, "ingestion_log") <- token_log
  if (validate) stop_for_issues(validate_data(clean, contract, expected_rows))
  clean
}
