# The folder for a web host: everything the app needs and nothing else. It is built in a temporary
# folder here; the tests never contact a host.
root <- workspace_root()
source(file.path(root, "R/deployment.R"))
package <- file.path(tempfile("host"), "app")
build_deployment(root, package)
inside <- list.files(package, recursive = TRUE, all.files = TRUE)

test_that("the package holds exactly the listed files, unchanged", {
  listed <- utils::read.csv(file.path(package, "package_files.csv"))
  expect_setequal(inside, c(listed$path, "package_files.csv"))
  expect_identical(unname(tools::md5sum(file.path(package, listed$path))), listed$md5)
  copied <- setdiff(listed$path, "renv.lock")
  expect_identical(unname(tools::md5sum(file.path(root, copied))), listed$md5[match(copied, listed$path)])
})

test_that("no private file, raw data, test record or model file is in the package", {
  expect_identical(private_details(package, inside, file.path(root, "private/private_terms.txt")), character())
  allowed <- "^(app[.]R|DESCRIPTION|renv[.]lock|package_files[.]csv|[.]gitattributes|data/LICENSE-DATA[.]md)$"
  folders <- "^(R/|dashboard/|www/|reports/[a-z_]+[.]md$|outputs/[a-z]+/figures/[a-z0-9_]+[.]png$)"
  other <- inside[!grepl(allowed, inside) & !grepl(folders, inside)]
  expect_identical(other, "outputs/dashboard/bundle_manifest.csv")
  expect_identical(grep("[.]rds$", inside, value = TRUE), "dashboard/data/app_bundle.rds")
  students <- readRDS(file.path(package, "dashboard/data/app_bundle.rds"))$students
  expect_false(any(c("student_id", "education_level") %in% names(students)))
})

test_that("every picture and report that the app shows is in the package", {
  bundle <- readRDS(file.path(package, "dashboard/data/app_bundle.rds"))
  expect_true(all(c(bundle$figures$path, bundle$reports$path) %in% inside))
  for (path in bundle$reports$path) {
    text <- readLines(file.path(package, path), warn = FALSE, encoding = "UTF-8")
    linked <- unlist(regmatches(text, gregexpr("outputs/[^/\"]+/figures/[^\"]+[.]png", text)))
    expect_true(all(linked %in% inside), info = path)
  }
})

test_that("the package list has the recorded versions of what the app needs, and no more", {
  all <- jsonlite::read_json(file.path(root, "renv.lock"))
  own <- jsonlite::read_json(file.path(package, "renv.lock"))
  expect_true(all(c("shiny", "bslib", "ggplot2", "commonmark", "htmltools") %in% names(own$Packages)))
  expect_false(any(c("rstan", "rstanarm", "testthat", "processx") %in% names(own$Packages)))
  expect_identical(own$Packages, all$Packages[names(own$Packages)])
  expect_identical(own$R$Version, all$R$Version)
  base <- rownames(utils::installed.packages(.Library, priority = "base"))
  needs <- unlist(lapply(own$Packages, function(p) unlist(p[c("Depends", "Imports", "LinkingTo")])))
  needs <- setdiff(sub("[ (].*", "", trimws(needs)), c("R", base))
  expect_identical(setdiff(needs, names(own$Packages)), character())
})

test_that("the package is small enough for the free plan and refuses to replace a folder", {
  expect_lt(sum(file.size(file.path(package, inside))) / 1024^2, 20)
  expect_error(build_deployment(root, package), "already exists")
})

test_that("the app keeps the package folder of a host", {
  skip_if_not_installed("processx")
  # A host installs packages in its own folder, not in the project.
  host <- tempfile("library")
  dir.create(host)
  script <- tempfile(fileext = ".R")
  writeLines(c(
    sprintf(".libPaths(c(%s, .libPaths()))", dQuote(normalizePath(host, "/"), FALSE)),
    "source('R/00_config.R'); use_project_library(getwd())",
    "cat(basename(.libPaths()), sep = '\\n')"
  ), script)
  # renv must be found for this test, as on a host that installs from renv.lock.
  file.copy(find.package("renv"), host, recursive = TRUE)
  run <- processx::run(
    file.path(R.home("bin"), "Rscript"), c("--vanilla", script),
    wd = package, env = c("current", EDURISK_LIBRARY = "")
  )
  seen <- strsplit(run$stdout, "[\r\n]+")[[1]]
  expect_true(basename(host) %in% seen)
})

test_that("the package starts by itself with only the listed packages", {
  skip_if_not_installed("processx")
  own <- jsonlite::read_json(file.path(package, "renv.lock"))
  start <- deployment_start(package, names(own$Packages), tempfile(fileext = ".log"))
  expect_identical(start$status, 200L)
  expect_true(start$alive)
  expect_match(start$page, "Synthetic data")
  expect_gt(start$figure, 10000)
  # Files that the app reads itself cannot be downloaded.
  expect_identical(start$data_status, 404L)
})

test_that("a package without its data file shows a clear page instead of an error", {
  broken <- file.path(tempfile("broken"), "app")
  build_deployment(root, broken)
  unlink(file.path(broken, "dashboard/data/app_bundle.rds"))
  start <- deployment_start(broken, NULL, tempfile(fileext = ".log"))
  expect_identical(start$status, 200L)
  expect_match(start$page, "The dashboard cannot start")
})

test_that("visitors can type no text and upload no file, and are told to use made-up values", {
  pages <- paste(readLines(file.path(root, "dashboard/modules/ui.R"), encoding = "UTF-8"), collapse = "\n")
  expect_false(grepl("textInput|textAreaInput|passwordInput|fileInput|contenteditable", pages))
  expect_match(pages, "never a real one. The app does not save the values.", fixed = TRUE)
  code <- unlist(lapply(
    file.path(root, "dashboard/modules", c("logic.R", "plots.R", "ui.R", "server.R")),
    readLines, warn = FALSE, encoding = "UTF-8"
  ))
  writes <- "saveRDS|write[.]|writeLines|sink\\(|\\bfile\\([^)]*open|dbConnect|enableBookmarking|download[.]file|\\burl\\("
  expect_identical(grep(writes, code, value = TRUE), character())
})

test_that("a visitor is told when the connection to the host ends", {
  script <- paste(readLines(file.path(root, "www/app.js"), encoding = "UTF-8"), collapse = "\n")
  expect_match(script, "shiny:disconnected", fixed = TRUE)
})
