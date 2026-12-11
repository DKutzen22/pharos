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
#' @param auto_shutdown Logical; if \code{TRUE}, shuts down the Shiny server
#'   automatically if no browser connects within 30 seconds of startup, or 5 seconds
#'   after the last browser tab closes (default: \code{FALSE}).
#' @importFrom later later
#' @export
run_pharos_app <- function(db_path = NULL,
                           host = "127.0.0.1",
                           port = 3838,
                           launch.browser = interactive(),
                           auto_shutdown = FALSE) {
  port <- suppressWarnings(as.integer(port)[1])
  if (is.na(port) || port <= 0L) {
    port <- 3838L
  }
  auto_shutdown <- isTRUE(auto_shutdown) &&
    !identical(Sys.getenv("PHAROS_NO_AUTO_STOP", unset = ""), "1")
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

  # If Pharos (or another HTTP server) is already listening on host:port,
  # open the browser to the existing instance instead of crashing.
  url <- sprintf("http://%s:%d", host, as.integer(port))
  already_up <- tryCatch({
    httr::GET(url, httr::timeout(1))
    TRUE
  }, error = function(e) FALSE)

  if (already_up) {
    if (isTRUE(launch.browser)) {
      utils::browseURL(url)
    }
    return(invisible(NULL))
  }

  # Ensure a writable working directory for packages like shiny.gosling that create ".gosling" in cwd
  old_wd <- getwd()
  if (is.null(old_wd) || identical(old_wd, "/") || file.access(old_wd, 2) != 0) {
    run_wd <- tools::R_user_dir("pharos", which = "cache")
    if (!dir.exists(run_wd)) dir.create(run_wd, recursive = TRUE)
    setwd(run_wd)
    on.exit(tryCatch(setwd(old_wd), error = function(e) NULL), add = TRUE)
  }

  old_auto_opt <- shiny::getShinyOption("pharos_auto_shutdown")
  shiny::shinyOptions(pharos_auto_shutdown = auto_shutdown)
  on.exit(shiny::shinyOptions(pharos_auto_shutdown = old_auto_opt), add = TRUE)

  tryCatch(
    shiny::runApp(
      appDir = app_dir,
      host = host,
      port = port,
      launch.browser = launch.browser
    ),
    error = function(e) {
      msg <- conditionMessage(e)
      if (grepl("address already in use", msg, ignore.case = TRUE) &&
          requireNamespace("httpuv", quietly = TRUE)) {
        fallback_port <- httpuv::randomPort()
        shiny::runApp(
          appDir = app_dir,
          host = host,
          port = fallback_port,
          launch.browser = launch.browser
        )
      } else {
        stop(e)
      }
    }
  )
}

#' Check GitHub Releases for a Newer Version of Pharos
#'
#' @param repo GitHub repository slug (default: \code{"DKutzen22/pharos"}).
#' @param current_version Optional current version string override.
#' @return A list with \code{update_available}, \code{current_version},
#'   \code{latest_version}, \code{release_url}, \code{release_notes}, and \code{error}.
#' @export
check_pharos_update <- function(repo = "DKutzen22/pharos", current_version = NULL) {
  cur_ver <- if (!is.null(current_version) && nzchar(trimws(current_version))) {
    trimws(as.character(current_version[1]))
  } else {
    tryCatch(as.character(utils::packageVersion("pharos")), error = function(e) "0.1.0")
  }

  out <- list(
    update_available = FALSE,
    current_version = cur_ver,
    latest_version = cur_ver,
    release_url = paste0("https://github.com/", repo, "/releases"),
    release_notes = "",
    error = NULL
  )

  rel_url <- sprintf("https://api.github.com/repos/%s/releases/latest", repo)
  res <- tryCatch(
    httr::GET(rel_url, httr::user_agent("pharos-updater"), httr::timeout(8)),
    error = function(e) NULL
  )

  latest_tag <- NULL
  if (!is.null(res) && httr::status_code(res) == 200) {
    body <- tryCatch(jsonlite::fromJSON(httr::content(res, as = "text", encoding = "UTF-8")), error = function(e) NULL)
    if (!is.null(body) && !is.null(body$tag_name)) {
      latest_tag <- as.character(body$tag_name[1])
      if (!is.null(body$html_url)) out$release_url <- as.character(body$html_url[1])
      if (!is.null(body$body)) out$release_notes <- as.character(body$body[1])
    }
  } else {
    # Fallback to latest tag if no GitHub Release exists yet
    tags_url <- sprintf("https://api.github.com/repos/%s/tags?per_page=1", repo)
    t_res <- tryCatch(
      httr::GET(tags_url, httr::user_agent("pharos-updater"), httr::timeout(8)),
      error = function(e) NULL
    )
    if (is.null(t_res)) {
      out$error <- "Unable to reach GitHub API (network offline or timeout)."
      return(out)
    }
    if (httr::status_code(t_res) == 200) {
      t_body <- tryCatch(jsonlite::fromJSON(httr::content(t_res, as = "text", encoding = "UTF-8")), error = function(e) NULL)
      if (!is.null(t_body) && is.data.frame(t_body) && nrow(t_body) > 0 && !is.null(t_body$name)) {
        latest_tag <- as.character(t_body$name[1])
      }
    } else if (!is.null(res) && httr::status_code(res) == 404) {
      out$error <- "No GitHub releases or tags published yet."
      return(out)
    } else {
      out$error <- sprintf("GitHub API returned HTTP %s.", httr::status_code(t_res))
      return(out)
    }
  }

  if (is.null(latest_tag) || !nzchar(latest_tag)) {
    out$error <- "No release tags found on GitHub."
    return(out)
  }

  clean_latest <- sub("^v", "", trimws(latest_tag), ignore.case = TRUE)
  clean_cur <- sub("^v", "", trimws(cur_ver), ignore.case = TRUE)
  out$latest_version <- clean_latest
  out$update_available <- isTRUE(tryCatch(utils::compareVersion(clean_latest, clean_cur) > 0L, error = function(e) FALSE))
  out
}

#' Update Pharos to the Latest GitHub Release
#'
#' @param repo GitHub repository slug (default: \code{"DKutzen22/pharos"}).
#' @param ref Target git ref or pak release selector (default: \code{"*release"}).
#' @param detached_on_windows Logical; on Windows, spawn a detached updater process
#'   so loaded DLLs can be replaced after Shiny exits (default: \code{TRUE}).
#' @return A list with \code{status} (\code{"updated"} or \code{"scheduled"}).
#' @export
update_pharos <- function(repo = "DKutzen22/pharos",
                          ref = "*release",
                          detached_on_windows = TRUE) {
  target <- if (!is.null(ref) && nzchar(trimws(ref))) paste0(repo, "@", trimws(ref)) else repo

  if (.Platform$OS.type == "windows" && isTRUE(detached_on_windows)) {
    rscript_bin <- file.path(R.home("bin"), "Rscript.exe")
    if (!file.exists(rscript_bin)) rscript_bin <- "Rscript"
    expr <- sprintf(
      'Sys.sleep(2); tryCatch(pak::pak("%s", upgrade = FALSE, ask = FALSE), error = function(e) pak::pak("%s", upgrade = FALSE, ask = FALSE)); pharos::run_pharos_app(launch.browser = TRUE)',
      target, repo
    )
    if (requireNamespace("processx", quietly = TRUE)) {
      processx::process$new(rscript_bin, args = c("-e", expr), cleanup = FALSE, cleanup_tree = FALSE)
    } else {
      system2(rscript_bin, args = c("-e", shQuote(expr)), wait = FALSE)
    }
    return(list(status = "scheduled", target = target))
  }

  if (requireNamespace("pak", quietly = TRUE)) {
    tryCatch(
      pak::pak(target, upgrade = FALSE, ask = FALSE),
      error = function(e) pak::pak(repo, upgrade = FALSE, ask = FALSE)
    )
  } else if (requireNamespace("remotes", quietly = TRUE)) {
    remotes::install_github(repo, ref = if (identical(ref, "*release")) "HEAD" else ref, upgrade = "never")
  } else {
    utils::install.packages("pak", repos = "https://cloud.r-project.org")
    tryCatch(
      pak::pak(target, upgrade = FALSE, ask = FALSE),
      error = function(e) pak::pak(repo, upgrade = FALSE, ask = FALSE)
    )
  }

  list(status = "updated", target = target)
}

schedule_pharos_restart <- function(delay_sec = 2, launch.browser = TRUE) {
  rscript_bin <- file.path(R.home("bin"), if (.Platform$OS.type == "windows") "Rscript.exe" else "Rscript")
  if (!file.exists(rscript_bin)) rscript_bin <- "Rscript"
  expr <- sprintf(
    "Sys.sleep(%s); pharos::run_pharos_app(launch.browser = %s)",
    as.numeric(delay_sec),
    if (isTRUE(launch.browser)) "TRUE" else "FALSE"
  )
  if (requireNamespace("processx", quietly = TRUE)) {
    processx::process$new(rscript_bin, args = c("-e", expr), cleanup = FALSE, cleanup_tree = FALSE)
  } else {
    system2(rscript_bin, args = c("-e", shQuote(expr)), wait = FALSE)
  }
  invisible(TRUE)
}
