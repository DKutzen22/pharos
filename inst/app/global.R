# Pharos Global App Initialization
# Ensures all package modules, helpers, and dependencies are loaded in any execution context
# (e.g., when launched via shiny::runApp("inst/app"), Positron Run App button, or run_pharos_app())

if (!"package:pharos" %in% search()) {
  pkg_dir <- tryCatch(here::here(), error = function(e) ".")
  desc_path <- file.path(pkg_dir, "DESCRIPTION")
  if (!file.exists(desc_path)) {
    # Check parent directory if app was launched from within inst/app
    if (file.exists(file.path("..", "..", "DESCRIPTION"))) {
      pkg_dir <- file.path("..", "..")
    }
  }

  if (requireNamespace("pkgload", quietly = TRUE) && file.exists(file.path(pkg_dir, "DESCRIPTION"))) {
    pkgload::load_all(pkg_dir, quiet = TRUE)
  } else {
    tryCatch(library(pharos), error = function(e) NULL)
  }
}
