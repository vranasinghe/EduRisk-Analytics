# Check a downloaded raw data file and put it in its place.
# Usage: Rscript --vanilla scripts/get_data.R --from=<csv or zip file>
file <- sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[1])
root <- dirname(dirname(normalizePath(file, winslash = "/")))
source(file.path(root, "R/data_source.R"))
args <- commandArgs(TRUE)
from <- sub("^--from=", "", grep("^--from=", args, value = TRUE))
if (length(args) != 1L || length(from) != 1L) {
  cat(
    "1. Open ", RAW_DATA_PAGE, "\n",
    "2. Read the licence (CC BY-NC-SA 4.0) and download the file. Kaggle may ask you to sign in.\n",
    "3. Run: Rscript --vanilla scripts/get_data.R --from=<the downloaded csv or zip file>\n",
    "Without the data you can still run: Rscript --vanilla scripts/run_demo.R\n",
    sep = ""
  )
  quit(status = if (length(args)) 1 else 0)
}
cat("The raw data are ready:", take_raw_data(root, path.expand(from)), "\n")
