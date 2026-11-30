# Pharos Master Server Definition
# Coordinates module servers, database connection lifecycle, and two-way URL bookmarking

server <- function(input, output, session) {
  # Share root session so child modules can invoke bslib::nav_select on the root navbar
  session$userData$root_session <- session

  # Initialize pooled SQLite connection with WAL mode
  pool <- get_db_pool()

  # Clean up database pool on session termination
  shiny::onStop(function() {
    if (!is.null(pool)) {
      pool::poolClose(pool)
    }
  })

  # --- URL State Bookmarking: Read initial parameters on session startup ---
  init_query <- shiny::isolate(shiny::getQueryString(session))
  initial_tab <- init_query$tab
  initial_phage <- init_query$phage
  initial_locus <- init_query$locus

  # Valid tab mapping for navbar_id (supporting both new standardized and legacy bookmark tabs)
  valid_tabs <- c(
    "Phage Catalog",
    "Genome Map",
    "Comparative Genomics",
    "Import & Pipelines",
    "Export",
    # Legacy tab aliases for backward compatibility with saved bookmarks
    "Genome Browser",
    "Genome Visualizer",
    "Comparative Hub",
    "Pipeline & Ingestion",
    "Data Ingestion",
    "Batch Export"
  )

  # Map any legacy tab aliases to standard active navbar panel titles
  resolve_tab_name <- function(tab) {
    if (is.null(tab) || !nzchar(tab)) return(NULL)
    switch(
      tab,
      "Genome Browser" = "Phage Catalog",
      "Genome Visualizer" = "Genome Map",
      "Comparative Hub" = "Comparative Genomics",
      "Pipeline & Ingestion" = "Import & Pipelines",
      "Data Ingestion" = "Import & Pipelines",
      "Batch Export" = "Export",
      tab
    )
  }

  # Restore active navbar tab if specified in query string
  if (!is.null(initial_tab) && nzchar(initial_tab) && initial_tab %in% valid_tabs) {
    target_tab <- resolve_tab_name(initial_tab)
    bslib::nav_select("navbar_id", selected = target_tab, session = session)
  }

  # Reactive container for locus focus
  url_locus_reactive <- shiny::reactiveVal(if (!is.null(initial_locus) && nzchar(initial_locus)) initial_locus else NULL)

  # 1. Ingestion module (returns invalidation trigger)
  refresh_trigger <- mod_ingest_server("ingest_ui", pool = pool)

  # 2. Browser module (returns selected phage, features reactive, selected locus, nav trigger, and navigate_to)
  browser_state <- mod_browser_server(
    id = "browser_ui",
    pool = pool,
    refresh_trigger = refresh_trigger,
    selected_phage_id_init = initial_phage,
    selected_locus_tag_init = initial_locus
  )

  # 3. Genome Visualizer (reacts to selected phage and synchronizes locus tag)
  viz_selected_locus <- mod_genome_viz_server(
    id = "genome_viz_ui",
    pool = pool,
    selected_phage_id = browser_state$selected_phage_id,
    selected_locus_tag = url_locus_reactive
  )

  # Handle navigation events triggered by browser module
  if (!is.null(browser_state$nav_trigger)) {
    shiny::observeEvent(browser_state$nav_trigger(), {
      nav_req <- browser_state$nav_trigger()
      if (!is.null(nav_req$tab)) {
        target_tab <- resolve_tab_name(nav_req$tab)
        bslib::nav_select("navbar_id", selected = target_tab, session = session)
        if (!is.null(nav_req$locus)) {
          url_locus_reactive(nav_req$locus)
        }
      }
    })
  }

  # Handle navigation from Genome Visualizer "Open in Protein Inspector"
  # When locus is clicked or selected in viz, if user wants to inspect, switch to Genome Browser -> protein_inspector_view
  shiny::observeEvent(viz_selected_locus(), {
    v_locus <- viz_selected_locus()
    if (!is.null(v_locus) && nzchar(v_locus)) {
      url_locus_reactive(v_locus)
    }
  })

  # When user clicks a feature in browser module, update locus reactive
  shiny::observe({
    b_locus <- browser_state$selected_locus_tag()
    if (!is.null(b_locus) && nzchar(b_locus)) {
      url_locus_reactive(b_locus)
    }
  })

  # 4. Comparative Genomics Hub
  mod_comparative_server("comparative_ui", pool = pool)

  # 5. Non-blocking Batch Export Module
  mod_export_server(
    id = "export_ui",
    pool = pool,
    selected_phage_id = browser_state$selected_phage_id
  )

  # --- URL State Bookmarking: Two-way reactive URL synchronization ---
  # Debounce query updates to prevent rapid re-writes and avoid infinite reactive loops
  last_query_str <- shiny::reactiveVal("")

  shiny::observe({
    active_tab <- input$navbar_id
    active_phage <- browser_state$selected_phage_id()
    active_locus <- url_locus_reactive()

    params <- list()

    if (!is.null(active_tab) && nzchar(active_tab)) {
      params$tab <- active_tab
    }

    if (!is.null(active_phage) && nzchar(as.character(active_phage))) {
      params$phage <- as.character(active_phage)
    }

    if (!is.null(active_locus) && nzchar(as.character(active_locus))) {
      params$locus <- as.character(active_locus)
    }

    if (length(params) > 0) {
      query_str <- paste0(
        "?",
        paste(
          mapply(function(k, v) paste0(utils::URLencode(k, reserved = TRUE), "=", utils::URLencode(v, reserved = TRUE)),
                 names(params), params, USE.NAMES = FALSE),
          collapse = "&"
        )
      )
      if (!identical(query_str, last_query_str())) {
        last_query_str(query_str)
        shiny::updateQueryString(query_str, mode = "replace", session = session)
      }
    }
  })
}
