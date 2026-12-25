# Run one analysis step, or all of them in order.
# Usage: Rscript --vanilla scripts/run_analysis.R --step=<name>|all [--refit]
#        Rscript --vanilla scripts/run_analysis.R --list
file <- sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[1])
root <- dirname(dirname(normalizePath(file, winslash = "/")))
source(file.path(root, "R/00_config.R"))
source(file.path(root, "R/run_steps.R"))
args <- commandArgs(TRUE)
if ("--list" %in% args || !length(args)) {
  cat(sprintf("%-12s %s\n", ANALYSIS_STEPS$step, ANALYSIS_STEPS$what), sep = "")
  quit(status = 0)
}
unknown <- args[!grepl("^--step=[a-z]+$|^--refit$", args)]
step <- sub("^--step=", "", grep("^--step=", args, value = TRUE))
if (length(unknown) || length(step) != 1L) {
  stop("Usage: scripts/run_analysis.R --step=<name>|all [--refit], or --list", call. = FALSE)
}
if ("--refit" %in% args && !step %in% c("bayesian", "all")) {
  stop("--refit is only used with --step=bayesian or --step=all", call. = FALSE)
}
use_project_library(root)
load_phase1_modules(root)
for (name in if (step == "all") ANALYSIS_STEPS$step else step) {
  cat("Step:", name, "\n")
  run_step(root, name, name == "bayesian" && "--refit" %in% args)
}
