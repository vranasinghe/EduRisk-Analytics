# Start the dashboard on this computer only. Usage: Rscript --vanilla scripts/run_app.R [port]
arg <- sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[1])
root <- dirname(dirname(normalizePath(arg, winslash = "/")))
port <- if (length(commandArgs(TRUE))) commandArgs(TRUE)[1] else "4173"
if (!grepl("^[0-9]{4,5}$", port) || as.integer(port) < 1024L || as.integer(port) > 65535L) {
  stop("The port must be a whole number from 1024 to 65535, for example 4173.", call. = FALSE)
}
source(file.path(root, "R/00_config.R"))
use_project_library(root)
shiny::runApp(root, port = as.integer(port), host = "127.0.0.1", launch.browser = interactive())
