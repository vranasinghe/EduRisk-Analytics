# Install the package versions of renv.lock into renv/library of this folder. This downloads about 130
# packages. Nothing else in the project installs packages.
# Usage: Rscript --vanilla scripts/setup_environment.R
file <- sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[1])
root <- dirname(dirname(normalizePath(file, winslash = "/")))
lockfile <- file.path(root, "renv.lock")
if (getRversion() < "4.5.1") {
  stop("R 4.5.1 or later is needed; this is R ", getRversion(), ".", call. = FALSE)
}

# Everything stays inside this folder, also renv's own downloads.
Sys.setenv(
  RENV_PATHS_ROOT = file.path(root, "renv/cache"),
  RENV_PATHS_LIBRARY = file.path(root, "renv/library"),
  RENV_CONFIG_AUTOLOADER_ENABLED = "FALSE",
  RENV_CONFIG_CACHE_ENABLED = "FALSE"
)

# Servers can set this to the newest packages; only the addresses in renv.lock may count.
Sys.unsetenv("RENV_CONFIG_REPOS_OVERRIDE")

# The first address in renv.lock is enough to start renv; renv reads the others from the file.
first <- grep("\"URL\": \"https://", readLines(lockfile, n = 40L, warn = FALSE), value = TRUE)[1]
options(repos = c(CRAN = sub(".*\"(https://[^\"]+)\".*", "\\1", first)), timeout = 900)
bootstrap <- file.path(root, "renv/bootstrap-library")
dir.create(bootstrap, recursive = TRUE, showWarnings = FALSE)
.libPaths(bootstrap, include.site = FALSE)
if (!requireNamespace("renv", quietly = TRUE)) install.packages("renv", lib = bootstrap)
if (!requireNamespace("renv", quietly = TRUE)) {
  stop("The package renv could not be installed. Check the internet connection.", call. = FALSE)
}

library <- renv::paths$library(project = root)
dir.create(library, recursive = TRUE, showWarnings = FALSE)
renv::restore(project = root, library = library, lockfile = lockfile, prompt = FALSE)

# Compare what is installed with what was recorded.
wanted <- vapply(renv::lockfile_read(lockfile)$Packages, `[[`, "", "Version")
installed <- utils::installed.packages(lib.loc = c(library, .Library))
found <- installed[match(names(wanted), installed[, "Package"]), "Version"]
wrong <- is.na(found) | found != wanted
if (any(wrong)) {
  stop(
    "These packages are missing or have another version: ",
    paste(names(wanted)[wrong], collapse = ", "), ". Run the script again.",
    call. = FALSE
  )
}
cat(length(wanted), "packages are ready in", library, "\n")
