# Helpers for the tests. testthat loads this file first.
workspace_root <- function() {
  path <- normalizePath(".", winslash = "/")
  while (!file.exists(file.path(path, "R/00_config.R"))) {
    if (dirname(path) == path) stop("Run the tests from inside the project folder.")
    path <- dirname(path)
  }
  path
}

local({
  root <- workspace_root()
  for (file in c("R/00_config.R", "R/run_steps.R", "R/release_check.R", "R/repository_check.R")) {
    source(file.path(root, file))
  }
  use_project_library(root)
  load_phase1_modules(root, envir = globalenv())
  source(file.path(root, "R/dashboard_pipeline.R"))
  source(file.path(root, "tests/cases/load_cases.R"))
})

# Register every check of one part as a test. The expected names make sure that none is lost. Without
# the private files the checks run with invented records, and those marked "private" are skipped.
run_part <- function(part) {
  root <- workspace_root()
  listed <- utils::read.csv(file.path(root, "tests/expected_tests.csv"))
  listed <- listed[listed$part == part, ]
  missing <- missing_for(root, part)
  if (length(missing)) {
    open <- listed$test[listed$data == "any"]
    cases <- if (length(open)) load_demo_cases(root, part) else list()
    if (length(open)) {
      testthat::test_that(paste(part, "has all checks that need no private file"), {
        testthat::expect_identical(setdiff(open, names(cases)), character())
      })
    }
    for (name in listed$test[listed$data == "private"]) {
      testthat::test_that(name, testthat::skip("needs private files, see data/README.md"))
    }
    cases <- cases[intersect(open, names(cases))]
  } else {
    cases <- load_cases(root, part)
    testthat::test_that(paste(part, "has all its checks"), {
      testthat::expect_identical(names(cases), listed$test)
    })
  }
  for (name in names(cases)) {
    local({
      case <- cases[[name]]
      testthat::test_that(name, {
        case()
        testthat::succeed()
      })
    })
  }
}
