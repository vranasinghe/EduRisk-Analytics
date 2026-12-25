# The public folder itself: what is in it, what must never be in it, and whether it can be started.
root <- workspace_root()
public <- public_files(root)
text_type <- "[.](R|py|md|csv|txt|yml|yaml|css|js|json|lock|qmd|html|svg)$|^(DESCRIPTION|LICENSE.*|[.]gitignore|[.]gitattributes|[.]Rprofile)$"
is_text <- grepl(text_type, basename(public))
read_text <- function(path) readLines(file.path(root, path), warn = FALSE, encoding = "UTF-8")

test_that("every public file is listed in the migration manifest", {
  manifest <- utils::read.csv(file.path(root, "docs/migration_manifest.csv"))
  expect_equal(anyDuplicated(manifest$file), 0L)
  expect_setequal(manifest$file, setdiff(public, "docs/migration_manifest.csv"))
  expect_true(all(manifest$action %in% c("copied", "relaid", "changed", "rebuilt", "new")))
  expect_true(all(nzchar(manifest$note[manifest$action %in% c("changed", "rebuilt")])))
  copied <- manifest[manifest$action == "copied", ]
  expect_gt(nrow(copied), 50L)
  now <- unname(tools::md5sum(file.path(root, copied$file)))
  # A result file may also be the one that its own step wrote and recorded in this copy.
  lists <- Sys.glob(file.path(root, "outputs/*/artifact_manifest.csv"))
  made <- do.call(rbind, lapply(lists, function(f) utils::read.csv(f)[c("path", "md5")]))
  recorded <- paste(copied$file, now) %in% paste(made$path, made$md5)
  expect_identical(copied$file[now != copied$md5 & !recorded], character())
})

test_that("no private detail is in any public file, also inside binary files", {
  expect_identical(private_details(root, public), character())
})

test_that("the private-detail search finds planted details in text and compressed files", {
  folder <- tempfile("planted")
  dir.create(folder)
  number <- paste0("IT", "24", "123456")
  writeLines(paste("by", number), file.path(folder, "a.md"))
  saveRDS(list(x = paste("by", number)), file.path(folder, "b.rds"))
  writeLines(paste0("C:/Use", "rs/someone/project"), file.path(folder, "c.csv"))
  writeLines("Nothing to see. Median 24.", file.path(folder, "d.md"))
  found <- private_details(folder, c("a.md", "b.rds", "c.csv", "d.md"))
  expect_match(found, "^(a[.]md|b[.]rds|c[.]csv)")
  expect_length(found, 3L)
})

test_that("raw data, slides, logs, backups and large files stay out", {
  expect_false(any(grepl("[.](pptx|docx|log|zip|bak|tmp)$", public)))
  expect_false(any(grepl("^data/raw/.*[.]csv$|checkpoints|prior_tests|session_info|testthat_results", public)))
  expect_false(any(grepl("^private/|^[.]Renviron$", public)))
  expect_lt(max(file.size(file.path(root, public))), 5e6)
  expect_lt(sum(file.size(file.path(root, public))), 40e6)
})

test_that("code lines are short unless they hold one long text", {
  code <- public[grepl("[.]R$", public) & public != "renv/activate.R"]
  expect_gt(length(code), 40L)
  long <- unlist(lapply(code, function(f) {
    lines <- read_text(f)
    plain <- gsub("\"([^\"\\\\]|\\\\.)*\"|'[^']*'", "\"\"", lines)
    bad <- nchar(plain) > 120L
    if (any(bad)) paste0(f, ":", which(bad))
  }))
  expect_identical(as.character(long), character())
})

test_that("the model code is the same program that produced the saved results", {
  saved <- utils::read.csv(file.path(root, "config/model_code.csv"))
  expect_setequal(basename(saved$path), c("predictive_contract.R", "predictive_preprocessing.R", "predictive_metrics.R", "predictive_models.R"))
  expect_identical(vapply(file.path(root, saved$path), code_fingerprint, "", USE.NAMES = FALSE), saved$fingerprint)
  changed <- tempfile(fileext = ".R")
  writeLines(sub("1e-7", "1e-6", read_text("R/predictive_models.R")), changed)
  expect_false(code_fingerprint(changed) %in% saved$fingerprint)
})

test_that("links between documents lead to real files", {
  pages <- public[grepl("[.]md$", public)]
  broken <- unlist(lapply(pages, function(page) {
    links <- unlist(regmatches(read_text(page), gregexpr("(?<=\\]\\()[^)#]+", read_text(page), perl = TRUE)))
    links <- links[!grepl("^(https?|mailto):", links)]
    gone <- links[!file.exists(file.path(root, dirname(page), utils::URLdecode(links)))]
    if (length(gone)) paste(page, "->", gone)
  }))
  expect_identical(as.character(broken), character())
})

test_that("no code sets a working directory, installs packages by itself or names a personal folder", {
  code <- public[grepl("[.]R$", public) & !grepl("^renv/|^tests/", public)]
  hits <- unlist(lapply(code, function(f) if (any(grepl("setwd\\(", sub("#.*", "", read_text(f))))) f))
  expect_identical(as.character(hits), character())
  installs <- unlist(lapply(code, function(f) if (any(grepl("install[.]packages\\(|renv::(install|restore)", read_text(f)))) f))
  expect_identical(as.character(installs), "scripts/setup_environment.R")
})

test_that("a new folder without the raw data explains what is missing", {
  folder <- tempfile("empty")
  dir.create(file.path(folder, "data/raw"), recursive = TRUE)
  expect_error(data_file(folder), "data/README.md", fixed = TRUE)
})

test_that("a raw data file with other contents is refused", {
  folder <- tempfile("other")
  dir.create(file.path(folder, "data/raw"), recursive = TRUE)
  dir.create(file.path(folder, "config"))
  file.copy(file.path(root, "config/input_hashes.csv"), file.path(folder, "config"))
  writeLines("student_id,age", file.path(folder, "data/raw/student_exam_performance.csv"))
  expect_error(verify_preservation(folder), "student_exam_performance.csv", fixed = TRUE)
})

test_that("the analysis script lists its steps and rejects an unknown one", {
  rscript <- file.path(R.home("bin"), "Rscript")
  script <- shQuote(file.path(root, "scripts/run_analysis.R"))
  run <- function(...) {
    suppressWarnings(system2(rscript, c("--vanilla", script, ...), stdout = TRUE, stderr = TRUE))
  }
  expect_match(paste(run("--list"), collapse = " "), "quality.*exploration.*inference.*models.*pca.*bayesian.*policy.*comparison.*trial.*weekly.*review.*dashboard")
  bad <- run("--step=unknown")
  expect_false(is.null(attr(bad, "status")))
  expect_match(paste(bad, collapse = " "), "unknown")
})

test_that("the app starts from the project folder and shows its first page", {
  skip_if_not_installed("processx")
  start <- dashboard_start_once(root, tempfile(fileext = ".log"))
  expect_identical(start$status, 200L)
  expect_true(start$alive)
  expect_match(start$page, "Synthetic data")
  expect_gt(start$figure, 10000)
  expect_gt(start$style, 1000)
})

test_that("sorting and package versions do not depend on this computer", {
  expect_identical(sort(c("b", "[MISSING]", "B")), c("B", "[MISSING]", "b"))
  personal <- normalizePath(Sys.getenv("R_LIBS_USER"), winslash = "/", mustWork = FALSE)
  expect_false(personal %in% normalizePath(.libPaths(), winslash = "/", mustWork = FALSE))
})
