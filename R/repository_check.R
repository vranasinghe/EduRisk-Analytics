# What may be in the public folder and in its Git history: which files belong there, a search for
# private details, and a check of every saved version, author and message.

# The names that .gitignore keeps out, as patterns for whole paths. Only the forms used in this
# project are supported: `name`, `*.type`, `folder/` and `folder/*/name`.
ignored_patterns <- function(root) {
  rules <- trimws(readLines(file.path(root, ".gitignore"), warn = FALSE))
  rules <- rules[nzchar(rules) & !startsWith(rules, "#")]
  stopifnot(!any(grepl("!|[*][*]", rules)))
  folder <- grepl("/$", rules)
  body <- gsub("*", "[^/]*", gsub(".", "[.]", sub("/$", "", rules), fixed = TRUE), fixed = TRUE)
  start <- ifelse(grepl("/", sub("/$", "", rules)), "^", "(^|/)")
  paste0(start, sub("^/", "", body), ifelse(folder, "/", "(/|$)"))
}

public_files <- function(root) {
  files <- list.files(root, recursive = TRUE, all.files = TRUE)
  files <- files[!grepl("^[.]git(/|$)", files)]
  for (pattern in ignored_patterns(root)) files <- files[!grepl(pattern, files)]
  sort(files, method = "radix")
}

# Search text, compressed R files and PDF files. Names of people are not written here; if the
# ignored file private/private_terms.txt exists, each of its lines is searched for as well.
private_details <- function(root, files, list = file.path(root, "private/private_terms.txt")) {
  terms <- c(
    "student number" = "\\b(IT|it)[0-9]{8}\\b",
    "computer user" = "[Uu]sers[/\\\\]+[A-Za-z0-9]",
    "e-mail address" = "[A-Za-z0-9._%+-]{1,64}@([A-Za-z0-9-]{1,40}[.]){1,4}(com|lk|net|edu|org)\\b",
    "key or password" = paste0(
      "AKIA[0-9A-Z]{16}|ghp_[A-Za-z0-9]{30}|sk-[A-Za-z0-9_-]{20}|BEGIN [A-Z ]*PRIVATE KEY",
      "|(?i:password|passwd|secret|api_?key|token)\\s*(=|:|<-)\\s*[\"'][^\"' ]{6,}"
    )
  )
  if (file.exists(list)) {
    own <- readLines(list, warn = FALSE)
    terms <- c(terms, stats::setNames(own[nzchar(own)], rep("private term", sum(nzchar(own)))))
  }
  found <- lapply(files, function(file) {
    path <- file.path(root, file)
    text <- if (grepl("[.]pdf$", file) && requireNamespace("pdftools", quietly = TRUE)) {
      paste(pdftools::pdf_text(path), collapse = "\n")
    } else {
      # gzfile() also reads bzip2, xz and plain files. Bytes become plain characters.
      con <- gzfile(path, "rb")
      on.exit(close(con))
      parts <- list()
      repeat {
        block <- readBin(con, "raw", 1e7)
        if (!length(block)) break
        parts[[length(parts) + 1L]] <- block
      }
      bytes <- unlist(parts)
      keep <- bytes >= as.raw(32) & bytes < as.raw(127)
      bytes[!keep] <- as.raw(10)
      rawToChar(if (length(bytes)) bytes else as.raw(10))
    }
    # renv.lock lists the public addresses of package authors.
    search <- if (basename(file) == "renv.lock") terms[names(terms) != "e-mail address"] else terms
    hit <- vapply(search, grepl, NA, x = text, perl = TRUE)
    if (any(hit)) paste0(file, ": ", paste(unique(names(search)[hit]), collapse = ", "))
  })
  as.character(unlist(found))
}

# Run Git in one folder and return its output as lines.
run_git <- function(folder, ...) {
  out <- suppressWarnings(
    system2("git", c("-C", shQuote(folder), shQuote(c(...))), stdout = TRUE, stderr = TRUE)
  )
  if (!is.null(attr(out, "status"))) stop("git ", ..1, ": ", paste(out, collapse = " "), call. = FALSE)
  out
}

# Write saved file versions to a folder. All are read with one call of Git, because there are hundreds.
write_versions <- function(root, id, path, folder) {
  packed <- tempfile("versions")
  on.exit(unlink(packed))
  system2("git", c("-C", shQuote(root), "cat-file", "--batch"), input = id, stdout = packed)
  bytes <- readBin(packed, "raw", file.size(packed))
  at <- 1
  for (i in seq_along(id)) {
    end <- at
    while (bytes[end] != as.raw(10)) end <- end + 1
    size <- as.numeric(sub(".* ", "", rawToChar(bytes[at:(end - 1)])))
    target <- file.path(folder, path[i])
    dir.create(dirname(target), recursive = TRUE, showWarnings = FALSE)
    writeBin(bytes[end + seq_len(size)], target)
    at <- end + size + 2
  }
}

# Everything that must be corrected before the history of this folder may leave the computer.
repository_problems <- function(root, list = file.path(root, "private/private_terms.txt")) {
  folder <- tempfile("history")
  dir.create(folder)
  on.exit(unlink(folder, recursive = TRUE))

  # The files of the last commit keep their names; other versions go to history/<number>/.
  now <- strsplit(sub("^\\S+ \\S+ ", "", run_git(root, "-c", "core.quotepath=off", "ls-tree", "-r", "HEAD")), "\t")
  now <- data.frame(id = vapply(now, `[`, "", 1), path = vapply(now, `[`, "", 2))
  all <- run_git(root, "-c", "core.quotepath=off", "rev-list", "--all", "--objects", "--filter=object:type=blob")
  all <- all[grepl(" ", all, fixed = TRUE)]
  old <- data.frame(id = sub(" .*", "", all), path = sub("^\\S+ ", "", all))
  old <- old[!old$id %in% now$id, ]
  saved <- c(now$path, sprintf("history/%s/%s", substr(old$id, 1, 10), old$path))
  write_versions(root, c(now$id, old$id), saved, folder)

  path <- c(now$path, old$path)
  rules <- if (file.exists(file.path(root, ".gitignore"))) ignored_patterns(root)
  ignored <- Reduce(`|`, lapply(rules, grepl, x = path), logical(length(path)))
  type <- grepl("[.](pptx|docx|log|zip|bak|tmp)$", path)
  large <- file.size(file.path(folder, saved)) > 5e6
  problems <- c(
    sprintf("%s: must not be in the repository", saved[ignored | type]),
    sprintf("%s: larger than 5 MB", saved[large]),
    private_details(folder, saved, list)
  )

  # The address of the AI assistant in a message is public. No other address may be there.
  assistant <- paste0("noreply", "@", "anthropic.com")
  for (id in run_git(root, "rev-list", "--all")) {
    who <- run_git(root, "show", "--no-patch", "--format=%an%n%ae%n%cn%n%ce", id)
    if (!all(grepl("[.]invalid$|@users[.]noreply[.]github[.]com$", who[c(2, 4)]))) {
      problems <- c(problems, sprintf("%s: private address of the author", substr(id, 1, 10)))
    }
    text <- c(who[c(1, 3)], run_git(root, "show", "--no-patch", "--format=%B", id))
    name <- paste("message of", substr(id, 1, 10))
    writeLines(gsub(assistant, "", text, fixed = TRUE), file.path(folder, name))
    problems <- c(problems, private_details(folder, name, list))
  }
  as.character(problems)
}
