# Portfolio Phase 11: the checks themselves, the code check and the workflow for GitHub Actions.
root <- workspace_root()
source(file.path(root, "R/code_checks.R"))
page <- function(path) readLines(file.path(root, path), warn = FALSE, encoding = "UTF-8")

test_that("the code check finds planted mistakes", {
  folder <- tempfile("code")
  dir.create(file.path(folder, "R"), recursive = TRUE)
  on.exit(unlink(folder, recursive = TRUE))
  writeLines("{ \"Packages\": { } }", file.path(folder, "renv.lock"))
  writeLines("f <- function(x) no_such_function(x)", file.path(folder, "R/a.R"))
  writeLines(c("g <- function(x) x", "h <- function() g(1, wrong = 2)"), file.path(folder, "R/b.R"))
  writeLines("k <- function( {", file.path(folder, "R/c.R"))
  writeLines("m <- function() unlisted::thing()", file.path(folder, "R/d.R"))
  found <- check_code(folder)
  expect_match(found, "a.R.*no_such_function", all = FALSE)
  expect_match(found, "b.R.*wrong", all = FALSE)
  expect_match(found, "c.R.*cannot be read", all = FALSE)
  expect_match(found, "d.R.*unlisted", all = FALSE)
  unlink(file.path(folder, "R", c("a.R", "b.R", "c.R", "d.R")))
  writeLines("f <- function(x) stats::median(sum(x))", file.path(folder, "R/a.R"))
  expect_identical(check_code(folder), character())
})

test_that("the project code passes the code check", {
  expect_identical(check_code(root), character())
})

test_that("each listed check says whether it needs private data", {
  listed <- utils::read.csv(file.path(root, "tests/expected_tests.csv"))
  expect_true(all(listed$data %in% c("any", "private")))
  expect_false(anyDuplicated(listed[c("part", "test")]) > 0)
  # Without the raw data the important calculations are still tested.
  open <- table(listed$part[listed$data == "any"])
  expect_true(all(c("foundation", "models", "pca", "bayesian_checks", "policy", "dashboard") %in%
    names(open)))
})

test_that("every topic of the test guide names real tests, one of them without private data", {
  text <- page("docs/testing.md")
  rows <- grep("^\\| [A-Z].*\\| `", text, value = TRUE)
  topics <- trimws(sub("^\\| ([^|]*)\\|.*", "\\1", rows))
  expect_length(topics, 13L)
  listed <- utils::read.csv(file.path(root, "tests/expected_tests.csv"))
  own <- list.files(file.path(root, "tests"), "^test-.*[.]R$", full.names = TRUE)
  own <- unlist(lapply(own, readLines, warn = FALSE))
  own <- sub("^test_that\\(\"(.*)\", \\{$", "\\1", grep("^test_that\\(\"", own, value = TRUE))
  for (row in rows) {
    named <- regmatches(row, gregexpr("`[^`]+`", row))[[1]]
    named <- gsub("`", "", named)
    expect_true(all(named %in% c(listed$test, own)), info = row)
    expect_true(any(named %in% c(listed$test[listed$data == "any"], own)), info = row)
  }
})

test_that("the summary shows what ran, passed, failed and was skipped", {
  path <- tempfile(fileext = ".md")
  parts <- c("one", "two", "three")
  write_test_summary(path, parts, c("3 PASS 0 FAIL 1 SKIP", "2 PASS 1 FAIL 0 SKIP", "did not finish"))
  text <- readLines(path)
  expect_true("| one | 4 | 3 | 0 | 1 |" %in% text)
  expect_true("| two | 3 | 2 | 1 | 0 |" %in% text)
  expect_true("| three | did not finish | | | |" %in% text)
  expect_true("| **All** | **7** | **5** | **1** | **1** |" %in% text)
  expect_match(text, "Not passed", all = FALSE)
  write_test_summary(path, "one", "3 PASS 0 FAIL 0 SKIP")
  expect_false(any(grepl("Not passed", readLines(path))))
})

test_that("the workflow uses fixed actions, few rights and real commands", {
  path <- ".github/workflows/checks.yml"
  text <- page(path)
  used <- sub(".*uses: *([^ ]+).*", "\\1", grep("uses:", text, value = TRUE))
  expect_gt(length(used), 2L)
  expect_true(all(grepl("^[a-z-]+/[a-z/-]+@[0-9a-f]{40}$", used)))
  expect_false(any(grepl("secrets|write|pull_request_target|continue-on-error", text)))
  expect_true(any(grepl("contents: read", text)))
  commands <- grep("Rscript", text, value = TRUE)
  scripts <- regmatches(commands, regexpr("scripts/[a-z_]+[.]R", commands))
  expect_length(scripts, length(commands))
  expect_true(all(file.exists(file.path(root, scripts))))
  needed <- file.path("scripts", c("setup_environment.R", "check_code.R", "run_demo.R", "run_tests.R"))
  expect_true(all(needed %in% scripts))
  lock <- page("renv.lock")
  recorded <- sub(".*\"Version\": \"([^\"]+)\".*", "\\1", grep("\"Version\"", lock, value = TRUE)[1])
  expect_match(text, paste0("r-version: \"", recorded, "\""), all = FALSE, fixed = TRUE)
  skip_if_not_installed("yaml")
  expect_named(yaml::read_yaml(file.path(root, path))$jobs, "checks")
})

test_that("nothing on a server can replace the dated package addresses", {
  # The action that sets up R does so by default.
  expect_match(page("scripts/setup_environment.R"), "unsetenv.*RENV_CONFIG_REPOS_OVERRIDE", all = FALSE)
  expect_match(page(".github/workflows/checks.yml"), "use-public-rspm: false", all = FALSE)
})

test_that("Git never changes line ends, because file hashes are recorded", {
  rules <- grep("^#|^$", page(".gitattributes"), invert = TRUE, value = TRUE)
  expect_identical(rules[1], "* -text")
  expect_false(any(grepl("eol=| text", rules)))
})

test_that("no page claims passing checks on GitHub before a real run", {
  pages <- grep("[.]md$", public_files(root), value = TRUE)
  for (file in pages) {
    text <- paste(page(file), collapse = "\n")
    expect_false(grepl("badge[.]svg|img[.]shields[.]io|codecov", text), info = file)
  }
})
