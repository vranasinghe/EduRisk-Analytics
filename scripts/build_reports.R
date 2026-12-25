# Write the research report and the one-page summary from reports/source and the saved results.
# Usage: Rscript --vanilla scripts/build_reports.R [--pdf]
# --pdf also prints them. That needs Python with Playwright and PyMuPDF, and Microsoft Edge.
arg <- sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[1])
root <- dirname(dirname(normalizePath(arg, winslash = "/")))
source(file.path(root, "R/00_config.R"))
use_project_library(root)
source(file.path(root, "R/review_pipeline.R"))
source(file.path(root, "R/report_builder.R"))
claims <- review_claims(root)
wrong <- claims$id[claims$found != claims$shown]
if (length(wrong)) stop("These claims do not match the saved results: ", paste(wrong, collapse = ", "))
for (name in names(report_titles)) {
  write_report(root, name, claims)
  cat("Written:", report_path(name, "md"), "\n")
}
if ("--pdf" %in% commandArgs(TRUE)) {
  folder <- tempfile("print")
  dir.create(folder)
  for (name in names(report_titles)) {
    writeLines(report_html(root, name), file.path(folder, paste0(name, ".html")), useBytes = TRUE)
  }
  script <- file.path(root, "scripts/print_reports.py")
  status <- system2("python", c("-X", "utf8", shQuote(script), shQuote(folder)))
  if (status != 0L) stop("Printing failed.")
}
