# Builds the reports and the portfolio texts. The texts in the source folders hold names such
# as {{marks_rmse}} or {{marks_rmse_range.2}}; the numbers come from the checked list of claims.
report_titles <- c(
  research_report = "EduRisk Analytics: research report",
  executive_summary = "EduRisk Analytics: one-page summary"
)

# The case study and its pictures live in portfolio.
asset_titles <- c(case_study = "EduRisk Analytics: case study")
picture_files <- c("thumbnail.html", "social.html", "methodology.svg")

report_path <- function(name, kind = c("source", "md", "pdf")) {
  kind <- match.arg(kind)
  folder <- if (name %in% names(asset_titles)) "portfolio" else "reports"
  if (kind == "source") return(file.path(folder, "source", paste0(name, ".txt")))
  file.path(folder, paste0(name, ".", kind))
}

# {{id}} is the first number of a claim, {{id.2}} the second one. {{evidence}} lists every claim used.
fill_report <- function(lines, claims) {
  values <- stats::setNames(strsplit(claims$found, "|", fixed = TRUE), claims$id)
  used <- character()
  for (name in unique(unlist(regmatches(lines, gregexpr("(?<=\\{\\{)[^}]+(?=\\}\\})", lines, perl = TRUE))))) {
    if (name == "evidence") next
    part <- regmatches(name, regexec("^([a-z0-9_]+)(?:[.]([0-9]+))?$", name, perl = TRUE))[[1]]
    k <- if (length(part) && nzchar(part[3])) as.integer(part[3]) else 1L
    if (!length(part) || !part[2] %in% names(values) || k > length(values[[part[2]]]) || k < 1L) {
      stop("The report asks for an unknown value: ", name, call. = FALSE)
    }
    value <- values[[part[2]]][k]
    lines <- gsub(paste0("{{", name, "}}"), value, lines, fixed = TRUE)
    used <- union(used, part[2])
  }
  at <- which(lines == "{{evidence}}")
  if (length(at) == 1L) {
    d <- claims[claims$id %in% used, ]
    table <- c(
      "| Result | Based on | File |", "|---|---|---|",
      sprintf("| %s | %s | [%s](../%s) |", d$text, d$basis, sub("^outputs/", "", d$file), d$file)
    )
    lines <- append(lines[-at], table, after = at - 1L)
  }
  lines
}

build_report <- function(root, name, claims) {
  text <- readLines(file.path(root, report_path(name, "source")), warn = FALSE, encoding = "UTF-8")
  fill_report(text, claims)
}

write_report <- function(root, name, claims) {
  text <- build_report(root, name, claims)
  con <- file(file.path(root, report_path(name, "md")), "wb")
  on.exit(close(con))
  writeLines(enc2utf8(text), con, sep = "\n", useBytes = TRUE)
}

# Fills the numbers into the drafts of the pictures and writes them to a folder, ready to be drawn.
fill_pictures <- function(root, claims, folder) {
  dir.create(folder, showWarnings = FALSE)
  vapply(picture_files, function(file) {
    text <- readLines(file.path(root, "portfolio/source", file), warn = FALSE, encoding = "UTF-8")
    con <- file(file.path(folder, file), "wb")
    on.exit(close(con))
    writeLines(enc2utf8(fill_report(text, claims)), con, sep = "\n", useBytes = TRUE)
    file.path(folder, file)
  }, "", USE.NAMES = FALSE)
}

# A page for printing. Links to files of the project become plain text: in a PDF they would lead to a
# folder of this computer.
report_html <- function(root, name) {
  text <- readLines(file.path(root, report_path(name, "md")), warn = FALSE, encoding = "UTF-8")
  body <- commonmark::markdown_html(text, extensions = TRUE)
  body <- gsub("<a href=\"(?!https?://)[^\"]*\">(.*?)</a>", "\\1", body, perl = TRUE)
  folder <- paste0("file:///", utils::URLencode(normalizePath(file.path(root, "reports"), "/")), "/")
  body <- gsub("<img src=\"", paste0("<img src=\"", folder), body, fixed = TRUE)
  css <- paste(readLines(file.path(root, "reports/source/print.css"), warn = FALSE), collapse = "\n")
  c(
    "<!doctype html><html lang=\"en\"><head><meta charset=\"utf-8\">",
    paste0("<title>", report_titles[[name]], "</title>"),
    paste0("<style>", css, "</style></head><body class=\"", name, "\">"),
    body, "</body></html>"
  )
}
