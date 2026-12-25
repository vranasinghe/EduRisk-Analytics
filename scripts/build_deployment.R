# Write the folder that a web host needs to run the app. Nothing is uploaded.
# Usage: Rscript --vanilla scripts/build_deployment.R [new folder]     (default: build/app)
file <- sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[1])
root <- dirname(dirname(normalizePath(file, winslash = "/")))
source(file.path(root, "R/00_config.R"))
use_project_library(root)
source(file.path(root, "R/deployment.R"))
to <- if (length(commandArgs(TRUE))) commandArgs(TRUE)[1] else file.path(root, "build/app")
files <- build_deployment(root, to)
cat(sprintf(
  "%d files, %.1f MB, %d packages in the list: %s\nNothing was uploaded. See docs/deployment.md.\n",
  nrow(files) + 1L, sum(files$bytes) / 1024^2, length(deployment_lock(root)$Packages), to
))
