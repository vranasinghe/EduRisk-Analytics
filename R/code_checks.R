# Checks that read the code without running it, and the summary of a test run.

# Every name that is given a value anywhere in an expression.
assigned_names <- function(x) {
  if (is.pairlist(x) || is.expression(x)) return(unlist(lapply(as.list(x), assigned_names)))
  if (!is.call(x)) return(character())
  own <- if (length(x) == 3L && as.character(x[[1]])[1] %in% c("<-", "=") && is.name(x[[2]])) {
    as.character(x[[2]])
  }
  c(own, unlist(lapply(as.list(x), function(part) if (!missing(part)) assigned_names(part))))
}

# Names used as package::name, as "package::name".
package_calls <- function(x) {
  if (is.pairlist(x) || is.expression(x)) return(unlist(lapply(as.list(x), package_calls)))
  if (!is.call(x)) return(character())
  if (identical(x[[1]], as.name("::"))) return(paste(as.character(x[2:3]), collapse = "::"))
  unlist(lapply(as.list(x), function(part) if (!missing(part)) package_calls(part)))
}

# Returns one line for each problem: files that cannot be read, functions that do not exist, wrong
# arguments, and packages that are not in renv.lock. Variables are not checked, because the column
# names inside chart code look like missing variables.
check_code <- function(root) {
  files <- list.files(root, "[.]R$", recursive = TRUE)
  files <- files[grepl("^(app[.]R$|(R|dashboard|scripts|tests)/)", files)]
  problems <- character()
  code <- list()
  for (file in files) {
    code[[file]] <- tryCatch(parse(file.path(root, file), encoding = "UTF-8"), error = function(e) {
      problems <<- c(problems, paste0(file, ": cannot be read: ", strsplit(conditionMessage(e), "\n")[[1]][1]))
      NULL
    })
  }
  everywhere <- new.env(parent = globalenv())
  functions <- list()
  for (file in names(code)) {
    for (line in as.list(code[[file]])) {
      if (!is.call(line) || !identical(line[[1]], as.name("<-")) || !is.name(line[[2]])) next
      if (!is.call(line[[3]]) || !identical(line[[3]][[1]], as.name("function"))) next
      made <- eval(line[[3]], everywhere)
      assign(as.character(line[[2]]), made, everywhere)
      functions[[length(functions) + 1L]] <- list(file = file, name = as.character(line[[2]]), code = made)
    }
  }
  known <- unique(unlist(lapply(code, assigned_names)))
  if (requireNamespace("testthat", quietly = TRUE)) known <- c(known, getNamespaceExports("testthat"))
  for (f in functions) {
    codetools::checkUsage(f$code, f$name, report = function(message) {
      message <- gsub("\\s+", " ", message)
      name <- sub(".*function definition for .([A-Za-z0-9._]+).*", "\\1", message)
      missing <- grepl("no visible global function definition", message) && !name %in% known
      if (missing || grepl("possible error", message)) {
        problems <<- c(problems, paste0(f$file, ": ", trimws(message)))
      }
    }, all = FALSE, suppressLocalUnused = TRUE)
  }
  lock <- readLines(file.path(root, "renv.lock"), warn = FALSE)
  recorded <- sub(".*\"Package\": \"([^\"]+)\".*", "\\1", grep("\"Package\": ", lock, value = TRUE))
  recorded <- c(recorded, rownames(utils::installed.packages(.Library, priority = "high")))
  for (file in names(code)) {
    # A package is optional if the same file asks first whether it is installed.
    text <- paste(deparse(code[[file]]), collapse = " ")
    optional <- regmatches(text, gregexpr("requireNamespace\\(\"[A-Za-z0-9.]+\"", text))[[1]]
    allowed <- c(recorded, gsub("requireNamespace\\(|\"", "", optional))
    for (use in unique(package_calls(code[[file]]))) {
      part <- strsplit(use, "::", fixed = TRUE)[[1]]
      if (!part[1] %in% allowed) {
        problems <- c(problems, paste0(file, ": the package ", part[1], " is not in renv.lock"))
      } else if (requireNamespace(part[1], quietly = TRUE) &&
          inherits(try(getExportedValue(part[1], part[2]), silent = TRUE), "try-error")) {
        problems <- c(problems, paste0(file, ": ", use, " does not exist"))
      }
    }
  }
  unique(problems)
}

# Write what one run of the tests did. `lines` holds "3 PASS 0 FAIL 1 SKIP" for each part.
write_test_summary <- function(path, parts, lines) {
  finished <- grepl("^[0-9]+ PASS [0-9]+ FAIL [0-9]+ SKIP$", lines)
  counts <- matrix(0L, length(parts), 3L)
  counts[finished, ] <- do.call(rbind, lapply(regmatches(lines, gregexpr("[0-9]+", lines))[finished], as.integer))
  row <- function(name, n, mark = "") {
    paste0("| ", paste0(mark, c(name, sum(n), n), mark, collapse = " | "), " |")
  }
  body <- vapply(seq_along(parts), function(i) {
    if (finished[i]) row(parts[i], counts[i, ]) else paste0("| ", parts[i], " | did not finish | | | |")
  }, "")
  failed <- !all(finished) || sum(counts[, 2L]) > 0L
  text <- c(
    "# Test summary", "",
    sprintf("Run on %s with %s on %s.", format(Sys.Date()), R.version.string, utils::osVersion), "",
    if (failed) c("**Not passed.** At least one part failed or did not finish.", ""),
    "| Part | Tests | Passed | Failed | Skipped |", "|---|---|---|---|---|",
    body, row("All", colSums(counts), "**"), "",
    "Skipped tests need the raw data or other files that are kept on one computer."
  )
  con <- file(path, "wb")
  on.exit(close(con))
  writeLines(enc2utf8(text), con, useBytes = TRUE)
  invisible(!failed)
}
