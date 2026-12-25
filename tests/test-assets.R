# The case study and the pictures: numbers, honesty, sizes and sources.
root <- workspace_root()
source(file.path(root, "R/review_pipeline.R"), local = TRUE)
source(file.path(root, "R/report_builder.R"), local = TRUE)
page <- function(path) readLines(file.path(root, path), warn = FALSE, encoding = "UTF-8")
claims <- review_claims(root)
md5 <- function(path) unname(tools::md5sum(file.path(root, path)))
test_that("the texts are the current ones with the current numbers", {
  for (name in names(asset_titles)) {
    expect_identical(page(report_path(name, "md")), build_report(root, name, claims), info = name)
  }
})

test_that("no result is typed by hand in the texts and pictures", {
  # Settings, not results: limits, costs, share of the split, inputs, folds, the date.
  settings <- c("100", "95", "50", "13.0", "15", "115", "70", "36", "0", "1", "2", "3", "4", "2026")
  files <- c(vapply(names(asset_titles), report_path, "", kind = "source"), file.path("portfolio/source", picture_files))
  for (path in files) {
    text <- paste(page(path), collapse = "\n")
    text <- gsub("(?s)<style.*?</style>|<[^>]*>", " ", text, perl = TRUE)
    text <- gsub("\\{\\{[^}]*\\}\\}|\\]\\([^)]*\\)|`[^`]*`", " ", text)
    typed <- unlist(regmatches(text, gregexpr("[0-9]+([.,][0-9]+)*", text)))
    expect_identical(setdiff(typed, settings), character(), info = path)
  }
})

test_that("the case study and every picture say that the data are synthetic", {
  expect_match(paste(utils::head(page(report_path("case_study", "md")), 8), collapse = " "), "synthetic")
  for (file in picture_files) {
    expect_match(paste(page(file.path("portfolio/source", file)), collapse = " "), "[Ss]ynthetic", info = file)
  }
})

test_that("the case study names the group work and the help from AI, and claims no result in practice", {
  all <- paste(page(report_path("case_study", "md")), collapse = " ")
  expect_match(all, "group")
  expect_match(all, "AI assistants")
  expect_false(grepl("expert|lecturer|state-of-the-art|deployed|in production|industry-grade", all, ignore.case = TRUE))
  expect_identical(grepl("Not cleared for publication", all, fixed = TRUE), nrow(release_blockers(root)) > 0)
  expect_match(all, "assumed cost", ignore.case = TRUE)
})

test_that("the pictures were drawn from the current numbers and app pictures", {
  drawn <- utils::read.csv(file.path(root, "portfolio/images/images.csv"))
  expect_setequal(drawn$name, sub("[.][a-z]+$", "", picture_files))
  folder <- tempfile("fill")
  sources <- fill_pictures(root, claims, folder)
  for (i in seq_len(nrow(drawn))) {
    name <- drawn$name[i]
    now <- unname(tools::md5sum(sources[grepl(paste0("/", name, "[.]"), sources)]))
    expect_identical(drawn$source_md5[i], now, info = "Run scripts/build_assets.R --pictures again")
    file <- paste0("portfolio/images/", name, ".png")
    expect_identical(drawn$png_md5[i], md5(file), info = name)
    if (nzchar(drawn$screenshot[i])) {
      expect_identical(drawn$screenshot_md5[i], md5(file.path("portfolio/screenshots", drawn$screenshot[i])))
    }
  }
})

test_that("the pictures have the sizes their places need", {
  size <- function(name) {
    raw <- readBin(file.path(root, "portfolio/images", paste0(name, ".png")), "raw", 24)
    c(sum(as.integer(raw[17:20]) * 256^(3:0)), sum(as.integer(raw[21:24]) * 256^(3:0)))
  }
  expect_equal(size("thumbnail"), c(1600, 900))
  expect_equal(size("social"), c(1200, 630))
  expect_equal(size("methodology")[1], 1600)
})
