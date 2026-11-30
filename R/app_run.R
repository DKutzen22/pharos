#' Launch Pharos R Shiny Application
#'
#' @description
#' Launches the interactive Pharos phage browser and visualization hub dashboard.
#'
#' @param db_path Path to the SQLite database. If NULL, resolves via PHAROS_DB_PATH
#'   or defaults to `inst/extdata/pharos.sqlite`.
#' @param host Network IP to bind (default: '127.0.0.1').
#' @param port Network port (default: 3838).
#' @param launch.browser Whether to open browser automatically (default: interactive()).
#' @export
run_pharos_app <- function(db_path = NULL,
                           host = "127.0.0.1",
                           port = 3838,
                           launch.browser = interactive()) {
  # Check if running from a local package development directory
  pkg_root <- tryCatch(here::here(), error = function(e) ".")
  if (file.exists(file.path(pkg_root, "DESCRIPTION")) &&
      file.exists(file.path(pkg_root, "inst", "app", "ui.R"))) {
    if (requireNamespace("pkgload", quietly = TRUE)) {
      pkgload::load_all(pkg_root, quiet = TRUE)
    }
    app_dir <- file.path(pkg_root, "inst", "app")
  } else {
    app_dir <- system.file("app", package = "pharos")
    if (app_dir == "" || !dir.exists(app_dir)) {
      app_dir <- file.path(pkg_root, "inst", "app")
    }
  }

  if (!is.null(db_path) && nzchar(db_path)) {
    Sys.setenv(PHAROS_DB_PATH = normalizePath(db_path, mustWork = FALSE))
  }

  shiny::runApp(
    appDir = app_dir,
    host = host,
    port = port,
    launch.browser = launch.browser
  )
}
