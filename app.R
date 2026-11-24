# Pharos Root Shiny Application Launcher
if (requireNamespace("pkgload", quietly = TRUE)) {
  pkgload::load_all(here::here(), quiet = TRUE)
}

source(here::here("inst", "app", "global.R"))
source(here::here("inst", "app", "ui.R"))
source(here::here("inst", "app", "server.R"))

shiny::shinyApp(ui = ui, server = server)
