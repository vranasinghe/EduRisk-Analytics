# The commands that a new copy of the project needs: packages, raw data, rebuilt models, demo.
root <- workspace_root()

test_that("every recorded package version has a dated place to download it from", {
  lock <- jsonlite::read_json(file.path(root, "renv.lock"))
  repos <- vapply(lock$R$Repositories, `[[`, "", "URL")
  names(repos) <- vapply(lock$R$Repositories, `[[`, "", "Name")
  expect_true(all(grepl("^https://.*/[0-9]{4}-[0-9]{2}-[0-9]{2}$", repos)))
  used <- vapply(lock$Packages, function(p) p$Repository, "")
  expect_setequal(unique(used), names(repos))
  expect_gt(length(used), 100L)
})

test_that("every package that a recorded package needs is recorded too", {
  packages <- jsonlite::read_json(file.path(root, "renv.lock"))$Packages
  needs <- unlist(lapply(packages, function(p) unlist(p[c("Depends", "Imports", "LinkingTo")])))
  needs <- unique(sub("[ (].*", "", trimws(needs)))
  base <- rownames(utils::installed.packages(lib.loc = .Library, priority = "base"))
  expect_identical(setdiff(needs, c("R", base, names(packages))), character())
})

# ---- Raw data ---------------------------------------------------------------------------------
source(file.path(root, "R/data_source.R"))

planted_project <- function() {
  folder <- tempfile("project")
  dir.create(file.path(folder, "config"), recursive = TRUE)
  good <- file.path(folder, "download", "student_exam_performance.csv")
  dir.create(dirname(good))
  writeLines(c("a,b", "1,2"), good)
  write.csv(
    data.frame(path = "data/raw/student_exam_performance.csv", md5 = unname(tools::md5sum(good))),
    file.path(folder, "config/input_hashes.csv"), row.names = FALSE
  )
  list(root = folder, good = good, target = file.path(folder, "data/raw/student_exam_performance.csv"))
}

test_that("the right raw file is put in its place, also from a zip file", {
  p <- planted_project()
  expect_identical(take_raw_data(p$root, p$good), p$target)
  expect_identical(readLines(p$target), c("a,b", "1,2"))
  unlink(p$target)
  zip <- file.path(p$root, "archive.zip")
  windows <- file.path(Sys.getenv("SystemRoot"), "System32/tar.exe")
  if (file.exists(windows)) {
    system2(windows, c("-a", "-cf", shQuote(zip), "-C", shQuote(dirname(p$good)), basename(p$good)))
  } else if (nzchar(Sys.which("zip"))) {
    utils::zip(zip, p$good, flags = "-qj")
  }
  skip_if_not(file.exists(zip), "no zip program")
  expect_identical(take_raw_data(p$root, zip), p$target)
})

test_that("a raw file with other contents is refused and never replaces the right one", {
  p <- planted_project()
  take_raw_data(p$root, p$good)
  bad <- file.path(p$root, "download", "other.csv")
  writeLines(c("a,b", "1,3"), bad)
  expect_error(take_raw_data(p$root, bad), "another version")
  expect_identical(readLines(p$target), c("a,b", "1,2"))
  expect_error(take_raw_data(p$root, file.path(p$root, "nothing.csv")), "no file")
})

# ---- Steps in a new copy ----------------------------------------------------------------------
test_that("a step names the missing file and the step that makes it", {
  empty <- tempfile("empty")
  dir.create(empty)
  expect_error(check_step_inputs(empty, "quality"), "get_data.R", fixed = TRUE)
  dir.create(file.path(empty, "data/raw"), recursive = TRUE)
  file.create(file.path(empty, "data/raw/student_exam_performance.csv"))
  expect_silent(check_step_inputs(empty, "quality"))
  expect_error(check_step_inputs(empty, "exploration"), "--step=quality", fixed = TRUE)
  expect_error(check_step_inputs(empty, "bayesian"), "--step=bayesian --refit", fixed = TRUE)
  expect_error(check_step_inputs(empty, "policy"), "--step=models", fixed = TRUE)
  expect_error(check_step_inputs(empty, "bayesian", refit = TRUE), "--step=quality", fixed = TRUE)
})

test_that("each file a step needs is made by an earlier step", {
  made <- STEP_INPUTS$made_by
  expect_true(all(made %in% c("data", ANALYSIS_STEPS$step)))
  place <- function(x) match(x, ANALYSIS_STEPS$step)
  for (i in which(made != "data")) {
    users <- strsplit(STEP_INPUTS$used_by[i], "|", fixed = TRUE)[[1]]
    expect_true(all(users %in% ANALYSIS_STEPS$step))
    expect_true(all(place(users) >= place(made[i])))
  }
  private <- readLines(file.path(root, ".gitignore"))
  expect_true(all(STEP_INPUTS$path[-1] %in% private))
})

# ---- Rebuilt models ---------------------------------------------------------------------------
source(file.path(root, "R/rebuild_models.R"))

test_that("a rebuilt model must give the published coefficients", {
  published <- data.frame(term = c("(Intercept)", "x"), estimate = c(1, 2))
  fit <- c("(Intercept)" = 1, x = 2 + 1e-10)
  expect_silent(same_coefficients(fit, published, "mark model"))
  expect_error(same_coefficients(c("(Intercept)" = 1, x = 2.001), published, "mark model"), "mark model")
  expect_error(same_coefficients(c("(Intercept)" = 1, z = 2), published, "mark model"), "mark model")
})

test_that("only the frozen file or a checked rebuilt file is accepted", {
  p <- tempfile("frozen")
  dir.create(file.path(p, "outputs/models"), recursive = TRUE)
  paths <- file.path("outputs/models", c("linear_model.rds", "selection.csv"))
  for (f in paths) writeLines("first", file.path(p, f))
  md5 <- function() unname(tools::md5sum(file.path(p, paths)))
  freeze <- data.frame(path = paths, md5 = md5())
  expect_true(matches_freeze(p, freeze))
  writeLines("rebuilt", file.path(p, paths[1]))
  expect_false(matches_freeze(p, freeze))
  write.csv(
    data.frame(path = paths[1], md5 = md5()[1]), file.path(p, REBUILT_LIST),
    row.names = FALSE
  )
  expect_true(matches_freeze(p, freeze))
  writeLines("changed later", file.path(p, paths[1]))
  expect_false(matches_freeze(p, freeze))
  writeLines("rebuilt", file.path(p, paths[1]))
  writeLines("changed", file.path(p, paths[2]))
  expect_false(matches_freeze(p, freeze))
})

test_that("only files that are kept private can be rebuilt", {
  p <- tempfile("listed")
  dir.create(file.path(p, "outputs/models"), recursive = TRUE)
  file <- "outputs/models/selection.csv"
  writeLines("changed", file.path(p, file))
  md5 <- unname(tools::md5sum(file.path(p, file)))
  write.csv(data.frame(path = file, md5 = md5), file.path(p, REBUILT_LIST), row.names = FALSE)
  expect_false(matches_freeze(p, data.frame(path = file, md5 = "old")))
})

# ---- Demo -------------------------------------------------------------------------------------
source(file.path(root, "R/demo.R"))
load_demo_modules(root, globalenv())

test_that("demo records follow the data rules and are the same every time", {
  a <- demo_records()
  expect_identical(a, demo_records())
  expect_false(identical(a, demo_records(seed = 2L)))
  expect_equal(nrow(validate_data(a)), 0L)
  expect_true(all(startsWith(a$student_id, "STU_9")))
  expect_true(anyNA(a$previous_gpa))
  expect_gt(sum(a$pass_status == "Fail"), 100L)
})

test_that("the demo runs without the raw data, is labelled and changes no research result", {
  copy <- tempfile("demo")
  dir.create(copy)
  for (d in c("R", "config")) file.copy(file.path(root, d), copy, recursive = TRUE)
  file.copy(file.path(root, "DESCRIPTION"), copy)
  before <- list.files(copy, recursive = TRUE)
  first <- run_demo(copy)
  new <- setdiff(list.files(copy, recursive = TRUE), before)
  expect_true(all(startsWith(new, "outputs/demo/")))
  page <- paste(readLines(file.path(copy, "outputs/demo/README.md")), collapse = "\n")
  expect_match(page, "DEMONSTRATION DATA", fixed = TRUE)
  expect_match(page, "not the results of this project", fixed = TRUE)
  for (f in new[grepl("[.]csv$", new)]) {
    expect_true(all(utils::read.csv(file.path(copy, f))$data == "DEMONSTRATION DATA"), info = f)
  }
  z <- first$results
  expect_identical(z, run_demo(copy)$results)
  expect_lt(z$rmse[z$model == "all inputs"], z$rmse[z$model == "average only"])
  expect_true(any(grepl("^outputs/demo/", readLines(file.path(root, ".gitignore")))))
})

test_that("the start script refuses a port that is not a number", {
  skip_if_not_installed("processx")
  for (port in c("notaport", "80.5", "99999999")) {
    run <- processx::run(
      file.path(R.home("bin"), "Rscript"),
      c("--vanilla", file.path(root, "scripts/run_app.R"), port),
      error_on_status = FALSE, timeout = 15
    )
    expect_false(run$timeout, info = port)
    expect_match(run$stderr, "port", info = port)
  }
})

test_that("the forecast chart draws its two legends in a fixed order", {
  source(file.path(root, "R/timeseries_pipeline.R"), local = TRUE)
  load_timeseries_modules(root, envir = environment())
  weeks <- data.frame(week = 1:3, event = "none", actual = 5, forecast = 5, flat = 5)
  chart <- ts_demand_figure(list(demand = list(weeks = weeks)), list(semesters = 6, weeks = 3))
  legends <- chart$guides$guides
  expect_equal(legends$colour$params$order, 1)
  expect_equal(legends$linetype$params$order, 1)
  expect_equal(legends$shape$params$order, 2)
})

# ---- Instructions -----------------------------------------------------------------------------
test_that("the guide names real commands and every seed", {
  guide <- paste(readLines(file.path(root, "docs/reproducibility.md"), warn = FALSE), collapse = "\n")
  scripts <- unique(regmatches(guide, gregexpr("scripts/[a-z_]+[.]R", guide))[[1]])
  expect_true(all(file.exists(file.path(root, scripts))))
  expect_true(all(c("scripts/setup_environment.R", "scripts/get_data.R", "scripts/run_analysis.R",
    "scripts/run_tests.R", "scripts/run_app.R", "scripts/run_demo.R") %in% scripts))
  files <- list.files(file.path(root, "config"), "settings[.]csv$", full.names = TRUE)
  seeds <- unlist(lapply(files, function(f) {
    z <- utils::read.csv(f, stringsAsFactors = FALSE)
    z[[2]][grepl("seed", z[[1]])]
  }))
  source(file.path(root, "R/predictive_contract.R"), local = TRUE)
  s <- predictive_settings()
  seeds <- c(seeds, s$split_seed, s$fold_seed, s$bootstrap_seed)
  expect_gt(length(seeds), 5L)
  for (seed in seeds) expect_match(guide, paste0("\\b", seed, "\\b"))
})
