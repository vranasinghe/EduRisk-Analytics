# Read all R code without running it: functions that do not exist, wrong arguments, packages that
# are not recorded. Usage: Rscript --vanilla scripts/check_code.R
file <- sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[1])
root <- dirname(dirname(normalizePath(file, winslash = "/")))
source(file.path(root, "R/00_config.R"))
use_project_library(root)
source(file.path(root, "R/code_checks.R"))
problems <- check_code(root)
if (length(problems)) {
  cat(problems, sep = "\n")
  stop(length(problems), " problems in the code", call. = FALSE)
}
cat("The code check found no problem.\n")
