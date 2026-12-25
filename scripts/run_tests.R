# Run all tests, or only some parts. Parts run at the same time, each in its own R process.
# Usage: Rscript --vanilla scripts/run_tests.R [part ...] [--jobs=4] [--summary=<file>]
file <- sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[1])
root <- dirname(dirname(normalizePath(file, winslash = "/")))
source(file.path(root, "R/00_config.R"))
use_project_library(root)
args <- commandArgs(TRUE)
known <- sub("^test-(.*)[.]R$", "\\1", list.files(file.path(root, "tests"), "^test-.*[.]R$"))
if (length(args) == 2L && args[1] == "--one") {
  shown <- file.path(root, "tests", paste0("test-", args[2], ".R"))
  result <- as.data.frame(testthat::test_file(shown, reporter = "summary", stop_on_failure = FALSE))
  state <- ifelse(result$failed > 0 | result$error, "FAIL", ifelse(result$skipped, "SKIP", "PASS"))
  cat(sprintf("RESULT %d PASS %d FAIL %d SKIP\n", sum(state == "PASS"), sum(state == "FAIL"),
    sum(state == "SKIP")))
  quit(status = if (any(state == "FAIL") || !length(state)) 1 else 0)
}
jobs <- as.integer(sub("^--jobs=", "", grep("^--jobs=", args, value = TRUE)))
jobs <- if (length(jobs)) max(1L, jobs) else 4L
parts <- args[!grepl("^--", args)]
if (!length(parts)) parts <- known
if (length(setdiff(parts, known))) {
  stop("Unknown part. Parts: ", paste(known, collapse = ", "), call. = FALSE)
}
rscript <- file.path(R.home("bin"), "Rscript")
logs <- file.path(tempdir(), paste0(parts, ".log"))
running <- list()
waiting <- seq_along(parts)
lines <- character(length(parts))
codes <- integer(length(parts))
while (length(waiting) || length(running)) {
  while (length(waiting) && length(running) < jobs) {
    i <- waiting[1]
    waiting <- waiting[-1]
    running[[as.character(i)]] <- processx::process$new(
      rscript, c("--vanilla", file.path(root, "scripts/run_tests.R"), "--one", parts[i]),
      stdout = logs[i], stderr = "2>&1", cleanup_tree = TRUE
    )
  }
  Sys.sleep(0.3)
  for (name in names(running)) {
    if (running[[name]]$is_alive()) next
    i <- as.integer(name)
    codes[i] <- running[[name]]$get_exit_status()
    running[[name]] <- NULL
    log <- readLines(logs[i], warn = FALSE)
    lines[i] <- c(sub("^RESULT ", "", grep("^RESULT ", log, value = TRUE)), "did not finish")[1]
    cat(sprintf("%-13s %s\n", parts[i], lines[i]))
    if (codes[i] != 0L) cat(utils::tail(log, 40), sep = "\n")
  }
}
number <- function(word) {
  sum(as.integer(sub(paste0(".*?([0-9]+) ", word, ".*"), "\\1", grep(word, lines, value = TRUE))))
}
cat(sprintf("Total: %d PASS, %d FAIL, %d SKIP\n", number("PASS"), number("FAIL"), number("SKIP")))
summary <- sub("^--summary=", "", grep("^--summary=", args, value = TRUE))
if (length(summary)) {
  source(file.path(root, "R/code_checks.R"))
  write_test_summary(summary, parts, lines)
}
if (any(codes != 0L)) quit(status = 1)
