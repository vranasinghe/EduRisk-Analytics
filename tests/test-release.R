# Rules for publishing: credit for the data, no missing permissions, no private or invented claims.
root <- workspace_root()
public <- public_files(root)
text_of <- function(path) paste(readLines(file.path(root, path), warn = FALSE, encoding = "UTF-8"), collapse = "\n")

# TRUE if a saved object holds student numbers or most of the undergraduate records.
holds_records <- function(x, depth = 0) {
  if (is.data.frame(x)) return("student_id" %in% names(x) || nrow(x) >= 40000L)
  if (is.character(x)) return(length(x) > 0 && any(grepl("^STU_[0-9]{6}$", x)))
  is.list(x) && depth < 6 && any(vapply(x, holds_records, NA, depth = depth + 1))
}

test_that("every public file with student records is listed, and nothing else is", {
  tables <- public[grepl("[.]csv$", public)]
  tables <- tables[vapply(tables, function(f) {
    "student_id" %in% names(utils::read.csv(file.path(root, f), nrows = 1))
  }, NA)]
  objects <- public[grepl("[.]rds$", public)]
  objects <- objects[vapply(file.path(root, objects), function(f) holds_records(readRDS(f)), NA)]
  listed <- utils::read.csv(file.path(root, "data/files_with_records.csv"))
  expect_setequal(listed$file, c(tables, objects))
  expect_true(all(nzchar(listed$content)))
})

test_that("the data notice gives what the data licence asks for", {
  notice <- text_of("data/LICENSE-DATA.md")
  for (part in c(
    "Mobeen Fatima", "kaggle.com/datasets/mobeenfatimah/", "creativecommons.org/licenses/by-nc-sa/4.0",
    "What was changed", "not for commercial", "files_with_records.csv"
  )) expect_match(notice, part, fixed = TRUE)
})

test_that("the app credits the author of the data", {
  page <- paste(readLines(file.path(root, "dashboard/modules/ui.R"), warn = FALSE), collapse = " ")
  expect_match(page, "Mobeen Fatima", fixed = TRUE)
  expect_match(page, "CC BY-NC-SA 4.0", fixed = TRUE)
})

test_that("the licence and the note in the README follow the permissions", {
  open <- release_blockers(root)
  if ("code_licence" %in% open$id || "group_permission" %in% open$id) {
    expect_false(any(grepl("^LICEN[CS]E", basename(public)) & dirname(public) == "."))
    expect_match(read.dcf(file.path(root, "DESCRIPTION"))[1, "License"], "none chosen")
  } else {
    expect_match(text_of("LICENSE"), "^MIT License")
    expect_match(read.dcf(file.path(root, "DESCRIPTION"))[1, "License"], "MIT.*CC BY-NC-SA 4.0")
    expect_match(text_of("README.md"), "(LICENSE)", fixed = TRUE)
  }
  expect_identical(grepl("Not cleared for publication", text_of("README.md"), fixed = TRUE), nrow(open) > 0)
})

test_that("the release check stops while a permission is open", {
  copy <- tempfile("release")
  dir.create(file.path(copy, "config"), recursive = TRUE)
  write <- function(status, decided_on, evidence) {
    utils::write.csv(
      data.frame(
        id = c("a", "b"), question = "May it be published?", who = "Owner",
        status = c("closed", status), decided_on = c("2026-12-26", decided_on),
        evidence = c("Message from the owner", evidence)
      ),
      file.path(copy, "config/publication_blockers.csv"),
      row.names = FALSE
    )
    release_blockers(copy)$id
  }
  expect_identical(write("open", "", ""), "b")
  expect_identical(write("closed", "", "Message"), "b")
  expect_identical(write("closed", "2026-12-26", ""), "b")
  expect_identical(write("Closed ", "2026-12-26", "Message"), "b")
  expect_identical(write("closed", "2026-12-26", "Message"), character())
  unlink(file.path(copy, "config/publication_blockers.csv"))
  expect_error(release_blockers(copy), "publication_blockers.csv")
})

test_that("the release command fails exactly while a question is open, and names it", {
  open <- release_blockers(root)
  script <- shQuote(file.path(root, "scripts/check_release.R"))
  out <- suppressWarnings(
    system2(file.path(R.home("bin"), "Rscript"), c("--vanilla", script), stdout = TRUE, stderr = TRUE)
  )
  expect_identical(attr(out, "status"), if (nrow(open)) 1L)
  for (id in open$id) expect_match(paste(out, collapse = " "), id, fixed = TRUE)
})

test_that("keys and passwords are found as well", {
  folder <- tempfile("keys")
  dir.create(folder)
  writeLines(paste0("key = AK", "IA", strrep("A1", 8)), file.path(folder, "a.R"))
  writeLines(paste0("pass", "word = \"hunter22\""), file.path(folder, "b.yml"))
  writeLines(paste0("-----BEGIN RSA PRIV", "ATE KEY-----"), file.path(folder, "c.txt"))
  writeLines("The password field is empty. A token is a word.", file.path(folder, "d.md"))
  expect_length(private_details(folder, c("a.R", "b.yml", "c.txt", "d.md")), 3L)
})

test_that("no public page claims that an expert checked the work", {
  pages <- public[grepl("[.](md|R|csv)$", public) & !startsWith(public, "tests/")]
  claim <- "expert (validat|confirm|approv|feedback|agreed|review)|(validated|approved|endorsed) by"
  hit <- pages[vapply(pages, function(f) grepl(claim, text_of(f), ignore.case = TRUE), NA)]
  expect_identical(hit, character())
})

test_that("the pages of this phase exist and leave open answers open", {
  for (page in c("data_card", "privacy_audit", "data_provenance", "contributions")) {
    expect_true(paste0("docs/", page, ".md") %in% public, label = page)
  }
  if ("own_part" %in% release_blockers(root)$id) {
    expect_match(text_of("docs/contributions.md"), "Not confirmed yet", fixed = TRUE)
  }
})
