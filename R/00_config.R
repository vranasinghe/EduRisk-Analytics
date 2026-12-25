# Portable paths. No setwd(), package installation or model fitting here.
find_project_root <- function(start = getwd()) {
  path <- normalizePath(start, winslash = "/", mustWork = TRUE)
  if (!dir.exists(path)) path <- dirname(path)
  repeat {
    if (all(
        file.exists(file.path(path, c("DESCRIPTION", "config/data_schema.csv", "R/00_config.R")))
      )) {
      return(path)
    }
    parent <- dirname(path)
    if (identical(path, parent)) {
      stop("Project root not found. Start inside the project or pass its path.", call. = FALSE)
    }
    path <- parent
  }
}

project_file <- function(root, ...) file.path(root, ...)

use_project_library <- function(root) {
  # Sort text the same way on every computer; otherwise the order of categories changes.
  Sys.setlocale("LC_COLLATE", "C")
  settings <- file.path(root, ".Renviron")
  if (file.exists(settings)) readRenviron(settings)
  shared <- Sys.getenv("EDURISK_LIBRARY")
  if (nzchar(shared) && dir.exists(shared)) {
    # A package folder outside the project, used read-only. Personal package folders are left out,
    # so that a newer version there cannot replace the recorded one.
    .libPaths(shared, include.site = FALSE)
    return(invisible(.libPaths()))
  }
  Sys.setenv(
    RENV_PATHS_LIBRARY = file.path(root, "renv", "library"),
    RENV_PATHS_CACHE = file.path(root, "renv", "cache"),
    RENV_CONFIG_CACHE_ENABLED = "FALSE",
    RENV_CONFIG_AUTO_SNAPSHOT = "FALSE"
  )
  bootstrap <- file.path(root, "renv", "bootstrap-library")
  .libPaths(c(bootstrap, .libPaths()))
  if (requireNamespace("renv", quietly = TRUE)) {
    # Ask renv for the OS/R-version subdirectory; do not activate/restore/download.
    own <- renv::paths$library(project = root)
    # Without it, for example on a web host, the packages are somewhere else: keep those folders.
    if (dir.exists(own)) .libPaths(c(own, bootstrap), include.site = FALSE)
  }
  invisible(.libPaths())
}

environment_diagnostics <- function(root, required = c("renv", "testthat")) {
  versions <- vapply(
    required,
    function(p) {
      if (requireNamespace(p, quietly = TRUE)) {
        as.character(utils::packageVersion(p))
      } else {
        NA_character_
      }
    },
    character(1)
  )
  data.frame(
    package = required,
    available = !is.na(versions),
    version = versions,
    action = ifelse(
      is.na(versions),
      "Run scripts/setup_environment.R with network access; base-R pipeline remains available",
      "available"
    ),
    stringsAsFactors = FALSE
  )
}

require_project_package <- function(package) {
  if (!requireNamespace(package, quietly = TRUE)) {
    stop(
      sprintf(
        "Package '%s' is unavailable. Run Rscript --vanilla scripts/setup_environment.R from this project; do not install system-wide.",
        package
      ),
      call. = FALSE
    )
  }
  invisible(TRUE)
}

load_phase1_modules <- function(root, envir = parent.frame()) {
  for (f in c(
      "data_contract.R", "data_validation.R", "data_loader.R", "cohort_filter.R",
      "leakage_policy.R", "missing_data.R", "data_quality.R"
    )) {
    sys.source(file.path(root, "R", f), envir = envir)
  }
  invisible(root)
}

# The raw data are not part of this folder. data/README.md says where to get them.
data_file <- function(root) {
  path <- file.path(root, "data/raw/student_exam_performance.csv")
  if (!file.exists(path)) {
    stop("The raw data file is missing: ", path, ". See data/README.md.", call. = FALSE)
  }
  path
}

# A hash of the program itself: comments, spaces, line breaks, semicolons and braces do not change
# it.
code_fingerprint <- function(path) {
  parts <- utils::getParseData(
    parse(path, keep.source = TRUE, encoding = "UTF-8"),
    includeText = NA
  )
  parts <- parts[parts$terminal & !parts$token %in% c("COMMENT", "';'", "'{'", "'}'"), ]
  parts <- parts[order(parts$line1, parts$col1), ]
  long <- grepl("^\\[[0-9]+ chars", parts$text)
  parts$text[long] <- utils::getParseText(parts, parts$id[long])
  unname(tools::md5sum(bytes = charToRaw(enc2utf8(paste(parts$text, collapse = "\n")))))
}
