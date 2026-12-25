# Questions that people must answer before anything is published. A question counts as closed only
# with the word "closed", a date and a short note of the evidence.
release_blockers <- function(root) {
  file <- file.path(root, "config/publication_blockers.csv")
  if (!file.exists(file)) stop("config/publication_blockers.csv is missing.", call. = FALSE)
  all <- utils::read.csv(file, colClasses = "character", na.strings = character())
  stopifnot(c("id", "question", "who", "status", "decided_on", "evidence") %in% names(all))
  closed <- all$status == "closed" & grepl("^\\d{4}-\\d{2}-\\d{2}$", all$decided_on) &
    nzchar(trimws(all$evidence))
  all[!closed, , drop = FALSE]
}
