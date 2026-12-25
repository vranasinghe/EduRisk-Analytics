# The Git repository: the right files, nothing private in files or history, and no push while a
# permission is open. Every test uses its own temporary repository.
root <- workspace_root()

new_repository <- function(files = character(), email = "owner@example.invalid", message = "First") {
  folder <- tempfile("repository")
  dir.create(folder)
  run_git(folder, "init", "--quiet", "--initial-branch=main")
  run_git(folder, "config", "user.name", "Project owner")
  run_git(folder, "config", "user.email", email)
  run_git(folder, "config", "commit.gpgsign", "false")
  for (path in names(files)) {
    dir.create(dirname(file.path(folder, path)), recursive = TRUE, showWarnings = FALSE)
    writeLines(files[[path]], file.path(folder, path))
  }
  run_git(folder, "add", "--force", ".")
  run_git(folder, "commit", "--quiet", "-m", message)
  folder
}

test_that("Git would add exactly the public files", {
  skip_if_not(nzchar(Sys.which("git")), "Git is not installed")
  empty <- tempfile("git")
  run_git(tempdir(), "init", "--quiet", empty)
  seen <- run_git(
    root, paste0("--git-dir=", empty, "/.git"), paste0("--work-tree=", root),
    "-c", "core.quotepath=off", "ls-files", "--others", "--exclude-standard"
  )
  expect_identical(sort(seen, method = "radix"), public_files(root))
})

test_that("the repository check accepts a clean history and finds what must not be in one", {
  skip_if_not(nzchar(Sys.which("git")), "Git is not installed")
  ignore <- "private/"
  expect_identical(repository_problems(new_repository(list(".gitignore" = ignore, "a.R" = "x <- 1"))), character())
  found <- function(...) paste(repository_problems(new_repository(...)), collapse = " | ")
  expect_match(found(list(".gitignore" = ignore, "private/notes.txt" = "x")), "private/notes.txt")
  expect_match(found(list("a.md" = paste0("write to someone", "@", "mail.com"))), "a.md: e-mail address")
  expect_match(found(list("a.R" = "1"), email = paste0("someone", "@", "mail.com")), "author")
  expect_match(found(list("a.R" = "1"), message = paste0("Fix for IT", "12345678")), "message")
  expect_match(found(list("slides.pptx" = "x")), "slides.pptx")
  # A detail that was added and later removed is still in the history.
  folder <- new_repository(list("a.md" = paste0("student IT", "12345678")))
  writeLines("clean", file.path(folder, "a.md"))
  run_git(folder, "commit", "--quiet", "-am", "Clean")
  expect_match(paste(repository_problems(folder), collapse = " | "), "history/.*a.md: student number")
  # The address that marks the help of the AI assistant is public.
  help <- paste0("First\n\nCo-Authored-By: Claude Opus 5.6 <noreply", "@", "anthropic.com>")
  expect_identical(repository_problems(new_repository(list("a.R" = "1"), message = help)), character())
})

test_that("a push is stopped while a permission is open", {
  skip_if_not(nzchar(Sys.which("git")), "Git is not installed")
  needed <- c(
    "scripts/hooks/pre-push", "scripts/check_release.R", "scripts/check_repository.R", "R/release_check.R",
    "R/repository_check.R", "R/00_config.R", ".gitignore"
  )
  files <- lapply(stats::setNames(needed, needed), function(f) readLines(file.path(root, f)))
  blockers <- function(status) {
    sprintf(
      "id,question,who,status,decided_on,evidence\na,May it be published?,Owner,%s", status
    )
  }
  files[["config/publication_blockers.csv"]] <- blockers("open,,")
  folder <- new_repository(files)
  remote <- tempfile("remote")
  run_git(tempdir(), "init", "--quiet", "--bare", remote)
  Sys.chmod(file.path(folder, needed[1]), "755")
  run_git(folder, "config", "core.hooksPath", "scripts/hooks")
  run_git(folder, "remote", "add", "origin", remote)
  push <- function() {
    suppressWarnings(system2(
      "git", c("-C", shQuote(folder), "push", "origin", "main"),
      stdout = TRUE, stderr = TRUE
    ))
  }
  old <- Sys.getenv("RSCRIPT", NA)
  Sys.setenv(RSCRIPT = file.path(R.home("bin"), "Rscript"))
  on.exit(if (is.na(old)) Sys.unsetenv("RSCRIPT") else Sys.setenv(RSCRIPT = old))
  out <- push()
  expect_false(is.null(attr(out, "status")))
  expect_match(paste(out, collapse = " "), "Do not publish yet")
  expect_length(run_git(remote, "for-each-ref"), 0L)
  # Without R the push is stopped as well.
  Sys.setenv(RSCRIPT = "no-such-program")
  expect_false(is.null(attr(push(), "status")))
  expect_length(run_git(remote, "for-each-ref"), 0L)
  Sys.setenv(RSCRIPT = file.path(R.home("bin"), "Rscript"))
  writeLines(blockers("closed,2026-12-26,Message"), file.path(folder, "config/publication_blockers.csv"))
  run_git(folder, "commit", "--quiet", "-am", "All questions are closed")
  out <- push()
  expect_null(attr(out, "status"), info = paste(out, collapse = "\n"))
  expect_length(run_git(remote, "for-each-ref"), 1L)
  # Later a private detail is saved: the next push is stopped, although all questions are closed.
  sent <- run_git(remote, "rev-parse", "main")
  writeLines(paste0("by someone", "@", "my.college.lk"), file.path(folder, "notes.md"))
  run_git(folder, "add", "notes.md")
  run_git(folder, "commit", "--quiet", "-m", "Notes")
  expect_match(paste(push(), collapse = " "), "notes.md: e-mail address")
  expect_identical(run_git(remote, "rev-parse", "main"), sent)
})
