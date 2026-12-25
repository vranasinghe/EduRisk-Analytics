# The folder that a web host needs to run the app: code, saved results, charts, reports and a short
# package list. Files are copied unchanged. Nothing is uploaded here.

# Packages the app calls directly, and renv, which reads the package list.
DEPLOYMENT_PACKAGES <- c("shiny", "bslib", "ggplot2", "commonmark", "htmltools", "renv")

deployment_files <- function(root) {
  logic <- new.env()
  sys.source(file.path(root, "dashboard/modules/logic.R"), envir = logic)
  bundle <- logic$app_load(root)
  linked <- unlist(lapply(bundle$reports$path, function(path) {
    text <- readLines(file.path(root, path), warn = FALSE, encoding = "UTF-8")
    unlist(regmatches(text, gregexpr("outputs/[^/\"]+/figures/[^\"]+[.]png", text)))
  }))
  files <- unique(c(
    "app.R", "DESCRIPTION", ".gitattributes", "R/00_config.R", logic$app_modules(),
    file.path("dashboard/modules", c("logic.R", "plots.R", "ui.R", "server.R")),
    "www/app.css", "www/app.js", "www/icon.svg",
    "dashboard/data/app_bundle.rds", "outputs/dashboard/bundle_manifest.csv", "data/LICENSE-DATA.md",
    bundle$reports$path, bundle$figures$path, linked
  ))
  missing <- files[!file.exists(file.path(root, files))]
  if (length(missing)) stop("Missing: ", paste(missing, collapse = ", "), call. = FALSE)
  sort(files, method = "radix")
}

# The recorded versions of some packages and of everything they need.
deployment_lock <- function(root, packages = DEPLOYMENT_PACKAGES) {
  lock <- jsonlite::read_json(file.path(root, "renv.lock"))
  found <- character()
  while (length(packages)) {
    found <- c(found, packages)
    needs <- unlist(lapply(lock$Packages[packages], function(p) {
      unlist(p[c("Depends", "Imports", "LinkingTo")])
    }))
    # Packages that come with R are not in the list.
    needs <- intersect(sub("[ (].*", "", trimws(needs)), names(lock$Packages))
    packages <- setdiff(needs, found)
  }
  stopifnot(found %in% names(lock$Packages))
  lock$Packages <- lock$Packages[sort(found, method = "radix")]
  lock
}

build_deployment <- function(root, to) {
  if (file.exists(to)) {
    stop("The folder ", to, " already exists. Delete it or name another one.", call. = FALSE)
  }
  files <- deployment_files(root)
  lock <- deployment_lock(root)
  for (folder in unique(dirname(file.path(to, files)))) {
    dir.create(folder, recursive = TRUE, showWarnings = FALSE)
  }
  stopifnot(file.copy(file.path(root, files), file.path(to, files)))
  jsonlite::write_json(lock, file.path(to, "renv.lock"), auto_unbox = TRUE, pretty = 2, null = "null")
  files <- c(files, "renv.lock")
  listed <- data.frame(
    path = files,
    bytes = file.size(file.path(to, files)),
    md5 = unname(tools::md5sum(file.path(to, files)))
  )
  utils::write.csv(listed, file.path(to, "package_files.csv"), row.names = FALSE, quote = FALSE)
  invisible(listed)
}

# Start the package as a host does: only its own files and, if `packages` is given, a library that
# holds nothing but these packages. They are copied, so that cleaning up cannot touch the originals.
deployment_start <- function(package, packages, log) {
  library <- .libPaths()
  if (!is.null(packages)) {
    library <- tempfile("library")
    dir.create(library)
    on.exit(unlink(library, recursive = TRUE))
    stopifnot(file.copy(find.package(packages), library, recursive = TRUE))
  }
  dashboard_start_once(
    package,
    log,
    command = function(port) {
      c("--vanilla", "-e", sprintf("shiny::runApp('.', port = %dL, launch.browser = FALSE)", port))
    },
    wd = package,
    env = c(
      "current",
      EDURISK_LIBRARY = "",
      R_LIBS = paste(library, collapse = .Platform$path.sep),
      R_LIBS_USER = tempfile("none")
    )
  )
}
