# Pharos Master Server Definition
# Coordinates module servers and database connection lifecycle

server <- function(input, output, session) {
  # Initialize pooled SQLite connection with WAL mode
  pool <- get_db_pool()

  # Clean up database pool on session termination
  shiny::onStop(function() {
    if (!is.null(pool)) {
      pool::poolClose(pool)
    }
  })

  # 1. Ingestion module (returns invalidation trigger)
  refresh_trigger <- mod_ingest_server("ingest_ui", pool = pool)

  # 2. Browser module (returns selected phage and features reactive)
  browser_state <- mod_browser_server("browser_ui", pool = pool, refresh_trigger = refresh_trigger)

  # 3. Genome Visualizer (reacts to selected phage with 300ms debounced zoom)
  mod_genome_viz_server(
    id = "genome_viz_ui",
    pool = pool,
    selected_phage_id = browser_state$selected_phage_id
  )

  # 4. Comparative Genomics Hub
  mod_comparative_server("comparative_ui", pool = pool)

  # 5. Non-blocking Batch Export Module
  mod_export_server(
    id = "export_ui",
    pool = pool,
    selected_phage_id = browser_state$selected_phage_id
  )
}
