# EduRisk Analytics dashboard. Loads saved results only: nothing is fitted, installed or downloaded at
# start. Start from the project folder: Rscript --vanilla scripts/run_app.R
root <- normalizePath(".", winslash = "/")
source(file.path(root, "R/00_config.R"))
use_project_library(root)

for (f in file.path(root, "dashboard/modules", c("logic.R", "plots.R", "ui.R", "server.R"))) {
  source(f)
}

for (f in file.path(root, app_modules())) source(f)
options(shiny.sanitize.errors = TRUE)
bundle <- tryCatch(app_load(root), error = function(e) e)

if (inherits(bundle, "error")) {
  message(conditionMessage(bundle))
  shiny::shinyApp(app_problem(conditionMessage(bundle)), function(input, output, session) NULL)
} else {
  folders <- app_figure_folders(root, bundle)
  for (name in names(folders)) shiny::addResourcePath(name, file.path(root, folders[[name]]))
  shiny::shinyApp(app_ui(bundle), app_server(bundle, root))
}
