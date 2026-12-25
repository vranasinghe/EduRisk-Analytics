# Write the portfolio texts and pictures from portfolio/source and the saved results.
# Usage: Rscript --vanilla scripts/build_assets.R [--pictures]
# --pictures also draws the pictures. That needs Python with Playwright, and Microsoft Edge.
arg <- sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[1])
root <- dirname(dirname(normalizePath(arg, winslash = "/")))
source(file.path(root, "R/00_config.R"))
use_project_library(root)
source(file.path(root, "R/review_pipeline.R"))
source(file.path(root, "R/report_builder.R"))
claims <- review_claims(root)
wrong <- claims$id[claims$found != claims$shown]
if (length(wrong)) stop("These claims do not match the saved results: ", paste(wrong, collapse = ", "))
for (name in names(asset_titles)) {
  write_report(root, name, claims)
  cat("Written:", report_path(name, "md"), "\n")
}
if ("--pictures" %in% commandArgs(TRUE)) {
  folder <- tempfile("pictures")
  fill_pictures(root, claims, folder)
  script <- file.path(root, "scripts/draw_assets.py")
  status <- system2("python", c("-X", "utf8", shQuote(script), shQuote(folder)))
  if (status != 0L) stop("Drawing failed.")
}
