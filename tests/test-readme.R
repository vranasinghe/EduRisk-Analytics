# The README: its numbers, pictures and diagram must match the project.
root <- workspace_root()
source(file.path(root, "R/review_pipeline.R"), local = TRUE)
read_page <- function(path) readLines(file.path(root, path), warn = FALSE, encoding = "UTF-8")
readme <- read_page("README.md")
claims <- review_claims(root)
numbers_in <- function(text) {
  text <- sub("^[0-9][.] ", "", text)
  text <- gsub("`[^`]*`|\\]\\([^)]*\\)|https?://[^ )]*", " ", text)
  unlist(regmatches(text, gregexpr("-?[0-9]+([.,][0-9]+)*", text)))
}
part <- function(title) {
  from <- which(readme == paste("##", title))
  if (length(from) != 1L) return(character())
  to <- grep("^## ", readme)
  readme[seq(from, min(c(to[to > from], length(readme) + 1L)) - 1L)]
}

test_that("the README has every part of the brief, in order", {
  parts <- c(
    "Overview", "Research problem", "Key results", "How it works", "Methods", "Decision simulator",
    "Technology", "Run it yourself", "More screenshots", "Tests", "Data", "Limits", "Who did what", "References"
  )
  expect_identical(sub("^## ", "", grep("^## ", readme, value = TRUE)), parts)
})

test_that("every row of the results table has its numbers from the files it names", {
  rows <- grep("^\\|.*[.]csv\\)", part("Key results"), value = TRUE)
  expect_gte(length(rows), 6L)
  for (row in rows) {
    files <- regmatches(row, gregexpr("outputs/[^)]+[.]csv", row))[[1]]
    expect_true(all(files %in% claims$file), info = row)
    known <- numbers_in(paste(claims$text, claims$basis)[claims$file %in% files])
    expect_identical(setdiff(numbers_in(row), known), character(), info = row)
  }
})

test_that("every other number of the README has a source", {
  body <- readme[seq_len(which(readme == "## References") - 1L)]
  body <- setdiff(body, part("Tests"))
  settings <- c("4.5.1", "70", "15", "100", "31", "4.0")
  known <- c(numbers_in(paste(claims$text, claims$basis)), settings)
  expect_identical(setdiff(numbers_in(body), known), character())
  plans <- utils::read.csv(file.path(root, "config/inference_hypotheses.csv"))
  expect_equal(nrow(plans), 31L)
})

test_that("the test numbers are those of the test summary", {
  rows <- grep("^\\|.*[0-9]", part("Tests"), value = TRUE)
  expect_length(rows, 2L)
  found <- lapply(strsplit(rows, "|", fixed = TRUE), function(x) as.integer(trimws(x[3:5])))
  page <- read_page("docs/test_summary.md")
  starts <- grep("^## ", page)
  totals <- lapply(starts[1:2], function(from) {
    to <- min(c(starts[starts > from], length(page) + 1L)) - 1L
    x <- utils::read.table(
      text = grep("^\\| [a-z_]+ \\| [0-9]", page[from:to], value = TRUE),
      sep = "|", strip.white = TRUE
    )
    as.integer(colSums(x[4:6]))
  })
  expect_identical(found, totals)
})

test_that("the pictures come from the app as it is now", {
  shown <- unlist(regmatches(readme, gregexpr("portfolio/screenshots/[a-z]+[.]png", readme)))
  expect_setequal(basename(shown), list.files(file.path(root, "portfolio/screenshots"), "[.]png$"))
  taken <- utils::read.csv(file.path(root, "portfolio/screenshots/app_files.csv"))
  now <- c("app.R", list.files(root, recursive = TRUE, all.files = TRUE))
  now <- unique(grep("^(app[.]R$|dashboard/|www/)", now, value = TRUE))
  expect_setequal(taken$file, now)
  changed <- taken$file[taken$md5 != unname(tools::md5sum(file.path(root, taken$file)))]
  expect_identical(changed, character(), info = "Run scripts/take_screenshots.py again")
})

test_that("every picture is described in words", {
  pictures <- unlist(regmatches(readme, gregexpr("!\\[[^]]*\\]", readme)))
  expect_gte(length(pictures), 5L)
  expect_true(all(nchar(pictures) > 40L))
})

test_that("the diagram shows the eight stages in order and only known numbers", {
  picture <- paste(read_page("docs/images/architecture.svg"), collapse = "\n")
  stages <- c(
    "Dataset", "Data validation", "Preprocessing", "Statistical analysis", "Predictive models",
    "Model evaluation", "Decision policy", "Shiny dashboard"
  )
  text <- unlist(regmatches(picture, gregexpr("(?<=>)[^<>\n]+(?=</text>)", picture, perl = TRUE)))
  expect_identical(text[text %in% stages], stages)
  expect_match(picture, "<title", fixed = TRUE)
  known <- c(numbers_in(paste(claims$text, claims$basis)), "31", "70", "15", "115", 1:8)
  expect_identical(setdiff(numbers_in(text), known), character())
  page <- paste(read_page("docs/architecture.md"), collapse = "\n")
  for (stage in stages) expect_match(page, stage, fixed = TRUE)
})
