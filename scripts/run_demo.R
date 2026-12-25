# Run the main steps with invented records. Needs neither the raw data nor any package.
# Usage: Rscript --vanilla scripts/run_demo.R
file <- sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[1])
root <- dirname(dirname(normalizePath(file, winslash = "/")))
source(file.path(root, "R/00_config.R"))
invisible(Sys.setlocale("LC_COLLATE", "C"))
source(file.path(root, "R/demo.R"))
load_demo_modules(root)
result <- run_demo(root)
cat(DEMO_LABEL, "- invented records, not the results of this project\n\n")
print(result$results[-1], row.names = FALSE, digits = 3)
cat("\n")
print(result$alerts[-1], row.names = FALSE)
cat("\nFiles are in", DEMO_FOLDER, "- the real results are in reports/ and in the app.\n")
