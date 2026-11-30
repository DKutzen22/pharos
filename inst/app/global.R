# Pharos Global App Initialization
# Ensures latest package namespace, helpers, and dependencies are loaded in any execution context
# (e.g., when launched via shiny::runApp("pharos/inst/app"), shiny::runApp("inst/app"),
# Positron / RStudio Run App button, or pharos::run_pharos_app())

# Discover package root directory containing DESCRIPTION for pharos
find_pharos_root <- function() {
  candidates <- c(
    ".",
    file.path("..", ".."),
    file.path(".."),
    file.path("pharos")
  )
  try({
    h <- here::here()
    candidates <- c(candidates, h, file.path(h, "pharos"))
  }, silent = TRUE)

  for (cand in unique(candidates)) {
    desc <- file.path(cand, "DESCRIPTION")
    if (file.exists(desc)) {
      lines <- readLines(desc, n = 5, warn = FALSE)
      if (any(grepl("^Package:[[:space:]]*pharos", lines))) {
        return(normalizePath(cand, mustWork = FALSE))
      }
    }
  }
  NULL
}

pharos_root <- find_pharos_root()

if (!is.null(pharos_root) && requireNamespace("pkgload", quietly = TRUE)) {
  # In interactive / development setups, ensure the current development source
  # is loaded so in-memory namespaces are never stale
  pkgload::load_all(pharos_root, quiet = TRUE)
} else {
  if (!"package:pharos" %in% search()) {
    tryCatch(library(pharos), error = function(e) NULL)
  }
}
