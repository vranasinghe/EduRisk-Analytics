# The research report and the one-page summary: numbers, parts, status of the work and printed pages.
root <- workspace_root()
source(file.path(root, "R/review_pipeline.R"), local = TRUE)
source(file.path(root, "R/report_builder.R"), local = TRUE)
page <- function(path) readLines(file.path(root, path), warn = FALSE, encoding = "UTF-8")
claims <- review_claims(root)

test_that("named values are filled in and unknown names stop the run", {
  few <- data.frame(
    id = c("a", "b"), found = c("1.5|2,000", "7"), text = c("x", "y"), basis = "z", file = "outputs/f.csv"
  )
  expect_identical(fill_report("A {{a}} and {{a.2}}, B {{b}}.", few), "A 1.5 and 2,000, B 7.")
  expect_error(fill_report("{{c}}", few), "c")
  expect_error(fill_report("{{b.2}}", few), "b.2")
  expect_error(fill_report("{{a.b.c}}", few), "a.b.c")
  table <- fill_report(c("{{b}}", "{{evidence}}"), few)
  expect_match(paste(table, collapse = " "), "y .*outputs/f.csv")
  expect_false(any(grepl("| x |", table, fixed = TRUE)))
})

test_that("both pages are the current texts with the current numbers", {
  for (name in names(report_titles)) {
    expect_identical(page(report_path(name, "md")), build_report(root, name, claims), info = name)
  }
})

test_that("no result is typed by hand in the texts", {
  # Settings, not results: ends of scales, 95% intervals, limits, costs, numbers of inputs, the date.
  settings <- c("0", "0.5", "1", "100", "95", "50", "13.0", "15", "115", "11", "36", "1.01", "3", "25", "2026", "10,000")
  for (name in names(report_titles)) {
    text <- page(report_path(name, "source"))
    end <- grep("^## .*References", text)
    if (length(end)) text <- text[seq_len(end - 1L)]
    text <- gsub("\\{\\{[^}]*\\}\\}|\\]\\([^)]*\\)|, [0-9]{4}\\)|^#+ [0-9]+[.]|^[0-9][.] ", " ", text)
    typed <- unlist(regmatches(text, gregexpr("[0-9]+([.,][0-9]+)*", text)))
    expect_identical(setdiff(typed, settings), character(), info = name)
  }
})

test_that("the report has every part of the brief", {
  heads <- sub("^## ([0-9]+[.] )?", "", grep("^## ", page(report_path("research_report", "md")), value = TRUE))
  parts <- c(
    "Executive summary", "Research objectives", "Dataset", "Methodology", "Statistical inference",
    "Predictive modelling", "PCA analysis", "Bayesian analysis", "Cost-sensitive decisions", "Evaluation",
    "Responsible use", "Limitations", "Future work", "References"
  )
  expect_identical(heads[heads %in% parts], parts)
})

test_that("finished work and plans are kept apart", {
  text <- page(report_path("research_report", "md"))
  rows <- grep("^\\| .* \\| (Done|Plan only) \\|", text, value = TRUE)
  plans <- grep("Plan only", rows, value = TRUE)
  expect_gte(length(rows), 8L)
  expect_match(paste(plans, collapse = " "), "[Tt]rial.*[Ww]eekly")
  future <- paste(text[seq(grep("^## .*Future work", text), length(text))], collapse = " ")
  expect_match(future, "No trial has been run", fixed = TRUE)
  expect_match(future, "simulated", fixed = TRUE)
})

test_that("both pages say that the data are synthetic, and name no person of the group or expert", {
  for (name in names(report_titles)) {
    top <- paste(utils::head(page(report_path(name, "md")), 8), collapse = " ")
    expect_match(top, "synthetic", info = name)
    marked <- grepl("Not cleared for publication", top, fixed = TRUE)
    expect_identical(marked, nrow(release_blockers(root)) > 0, info = name)
    expect_false(any(grepl("expert|lecturer|interview", page(report_path(name, "md")), ignore.case = TRUE)))
  }
})

test_that("the PDF files were printed from the current pages, and the summary has one page", {
  printed <- utils::read.csv(file.path(root, "reports/printed.csv"))
  expect_setequal(printed$name, names(report_titles))
  md5 <- function(path) unname(tools::md5sum(file.path(root, path)))
  for (i in seq_len(nrow(printed))) {
    name <- printed$name[i]
    expect_identical(printed$page_md5[i], md5(report_path(name, "md")), info = "Print the reports again")
    expect_identical(printed$pdf_md5[i], md5(report_path(name, "pdf")), info = name)
  }
  for (name in printed$name) {
    raw <- readBin(file.path(root, report_path(name, "pdf")), "raw", 1e7)
    raw <- rawToChar(raw[raw != 0])
    expect_false(grepl("Mozilla|file://|Users/", raw, useBytes = TRUE), info = name)
  }
  expect_identical(printed$pages[printed$name == "executive_summary"], 1L)
})
