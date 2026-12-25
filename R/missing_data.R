# Fit/bake functions for future fold integration; pipeline NEVER fits on source cohorts.
fit_preprocessor <- function(training_data, predictors, role, scenario_approved = FALSE) {
  if (missing(role) || !identical(role, "training")) {
    stop("Preprocessing can be fitted only with role='training'.", call. = FALSE)
  }
  assert_predictor_policy(predictors, scenario_approved)
  if (!is.data.frame(training_data) || !nrow(training_data) ||
      !all(predictors %in% names(training_data))) {
    stop("Nonempty training data with all requested predictors required.", call. = FALSE)
  }
  spec <- data_contract()
  parameters <- list()
  for (n in predictors) {
    x <- training_data[[n]]
    s <- spec[spec$variable == n, ]
    if (s$expected_type != "character") {
      if (!is.numeric(x) || any(!is.na(x) & (!is.finite(x) | x < s$minimum | x > s$maximum))) {
        stop(paste("Invalid numerical training predictor:", n), call. = FALSE)
      }
      if (all(is.na(x))) {
        stop(
          paste("Cannot learn median from entirely missing training predictor:", n),
          call. = FALSE
        )
      }
      parameters[[n]] <- list(
        kind = "numeric",
        median = stats::median(x, na.rm = TRUE),
        minimum = s$minimum,
        maximum = s$maximum
      )
    } else {
      if (!is.character(x) && !is.factor(x)) {
        stop(paste("Expected categorical training predictor:", n), call. = FALSE)
      }
      x <- trimws(as.character(x))
      x[x == ""] <- NA_character_
      if (any(x %in% c("..MISSING..", "..NOVEL.."))) {
        stop("Reserved preprocessing category collision.", call. = FALSE)
      }
      if (any(!is.na(x) & !x %in% strsplit(s$categories, "|", fixed = TRUE)[[1]])) {
        stop(paste("Unexpected training category:", n), call. = FALSE)
      }
      parameters[[n]] <- list(kind = "categorical", levels = sort(unique(x[!is.na(x)])))
    }
  }
  structure(
    list(
      predictors = predictors,
      parameters = parameters,
      training_n = nrow(training_data),
      role = "training",
      scenario_approved = TRUE
    ),
    class = "phase1_preprocessor"
  )
}

apply_preprocessor <- function(object, new_data) {
  if (!inherits(object, "phase1_preprocessor") || !all(object$predictors %in% names(new_data))) {
    stop("Fitted preprocessor and all required predictor columns are required.", call. = FALSE)
  }
  out <- data.frame(row.names = seq_len(nrow(new_data)))
  for (n in object$predictors) {
    par <- object$parameters[[n]]
    x <- new_data[[n]]
    if (par$kind == "numeric") {
      if (!is.numeric(x) || any(!is.na(x) & (!is.finite(x) | x < par$minimum | x > par$maximum))) {
        stop(paste("Invalid numeric evaluation input:", n), call. = FALSE)
      }
      missing <- is.na(x)
      x[missing] <- par$median
      out[[n]] <- x
      out[[paste0(n, "__missing")]] <- as.integer(missing)
    } else {
      if (!is.character(x) && !is.factor(x)) {
        stop(paste("Invalid categorical evaluation input:", n), call. = FALSE)
      }
      x <- trimws(as.character(x))
      missing <- is.na(x) | x == ""
      x[missing] <- "..MISSING.."
      novel <- !missing & !x %in% par$levels
      x[novel] <- "..NOVEL.."
      out[[n]] <- factor(x, levels = c(par$levels, "..MISSING..", "..NOVEL.."))
      out[[paste0(n, "__missing")]] <- as.integer(missing)
      out[[paste0(n, "__novel")]] <- as.integer(novel)
    }
  }
  out
}
