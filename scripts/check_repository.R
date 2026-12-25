# Search every saved version of every file, all authors and all messages of the Git history.
# Usage: Rscript --vanilla scripts/check_repository.R
file <- sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[1])
root <- dirname(dirname(normalizePath(file, winslash = "/")))
source(file.path(root, "R/00_config.R"))
use_project_library(root)
source(file.path(root, "R/repository_check.R"))
problems <- repository_problems(root)
if (length(problems)) {
  cat("Do not push this history. Problems found:\n", paste0("- ", problems, "\n"), sep = "")
  quit(status = 1)
}
if (!requireNamespace("pdftools", quietly = TRUE)) cat("Note: PDF text was not searched (no pdftools).\n")
cat(sprintf(
  "No problem found in %d commits with %d files. The text inside pictures is not searched.\n",
  length(run_git(root, "rev-list", "--all")), length(run_git(root, "ls-files"))
))
