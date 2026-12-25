# Stops with an error while a question about publishing is open.
# Usage: Rscript --vanilla scripts/check_release.R
file <- sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[1])
root <- dirname(dirname(normalizePath(file, winslash = "/")))
source(file.path(root, "R/release_check.R"))
open <- release_blockers(root)
if (nrow(open)) {
  cat("Do not publish yet. Open questions:\n")
  cat(sprintf("- %s: %s (%s)\n", open$id, open$question, open$who), sep = "")
  quit(status = 1)
}
cat("All questions about publishing are closed.\n")
