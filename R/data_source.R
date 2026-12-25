# Put a raw data file that the user has downloaded in its place. Nothing is downloaded here: the
# user gets the file from its owner and accepts the licence there.
RAW_DATA_PAGE <- "https://www.kaggle.com/datasets/mobeenfatimah/student-exam-performance-and-success-dataset"

take_raw_data <- function(root, from) {
  target <- file.path(root, "data/raw/student_exam_performance.csv")
  known <- utils::read.csv(file.path(root, "config/input_hashes.csv"), stringsAsFactors = FALSE)
  wanted <- known$md5[basename(known$path) == basename(target)]
  if (!file.exists(from) || dir.exists(from)) stop("There is no file at ", from, call. = FALSE)
  if (grepl("[.]zip$", from, ignore.case = TRUE)) {
    inside <- utils::unzip(from, list = TRUE)$Name
    inside <- inside[basename(inside) == basename(target)]
    if (length(inside) != 1L) {
      stop("The zip file does not hold one file named ", basename(target), ".", call. = FALSE)
    }
    folder <- tempfile("raw")
    on.exit(unlink(folder, recursive = TRUE))
    from <- utils::unzip(from, files = inside, exdir = folder, junkpaths = TRUE)
  }
  if (!identical(unname(tools::md5sum(from)), wanted)) {
    stop(
      "This file is another version of the data. The saved results belong to the file with MD5 ",
      wanted, ". Nothing was changed.",
      call. = FALSE
    )
  }
  dir.create(dirname(target), recursive = TRUE, showWarnings = FALSE)
  if (!file.copy(from, target, overwrite = TRUE)) {
    stop("The file could not be written to ", target, call. = FALSE)
  }
  target
}
