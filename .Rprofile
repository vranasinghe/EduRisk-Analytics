# Use packages that are already installed for this project. Nothing is downloaded here.
if (file.exists("R/00_config.R")) {
  local({
    source("R/00_config.R", local = TRUE)
    use_project_library(normalizePath(".", winslash = "/"))
  })
}
