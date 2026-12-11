# Pharos Master Server Definition
# Coordinates module servers, database connection lifecycle, and two-way URL bookmarking

.pharos_session_state <- new.env(parent = emptyenv())
.pharos_session_state$active_sessions <- 0L
.pharos_session_state$ever_connected <- FALSE

.pharos_auto_shutdown_enabled <- function() {
  isTRUE(shiny::getShinyOption("pharos_auto_shutdown", default = FALSE)) &&
    !identical(Sys.getenv("PHAROS_NO_AUTO_STOP", unset = ""), "1")
}

# Startup failsafe: if auto_shutdown is enabled and no browser connects within 30s, stop the server
if (.pharos_auto_shutdown_enabled()) {
  later::later(function() {
    if (!isTRUE(.pharos_session_state$ever_connected)) {
      tryCatch(shiny::stopApp(), error = function(e) NULL)
    }
  }, delay = 30)
}

server <- function(input, output, session) {
  .pharos_session_state$active_sessions <- .pharos_session_state$active_sessions + 1L
  .pharos_session_state$ever_connected <- TRUE

  # Share root session so child modules can invoke bslib::nav_select on the root navbar
  session$userData$root_session <- session

  # Initialize pooled SQLite connection with WAL mode
  pool <- get_db_pool()

  # Clean up database pool and background workers on server stop
  shiny::onStop(function() {
    if (!is.null(pool)) {
      tryCatch(pool::poolClose(pool), error = function(e) NULL)
    }
    if (requireNamespace("mirai", quietly = TRUE)) {
      tryCatch(mirai::daemons(0), error = function(e) NULL)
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

  # Reactive container for pre-populating PHANTOM Pipeline Runner from Phage Catalog
  pipeline_prep <- shiny::reactiveVal(NULL)

  # 1. Ingestion module (returns invalidation trigger)
  refresh_trigger <- mod_ingest_server("ingest_ui", pool = pool, pipeline_prep = pipeline_prep)

  # 2. Browser module (returns selected phage, features reactive, selected locus, nav trigger, and navigate_to)
  browser_state <- mod_browser_server(
    id = "browser_ui",
    pool = pool,
    refresh_trigger = refresh_trigger,
    selected_phage_id_init = initial_phage,
    selected_locus_tag_init = initial_locus,
    pipeline_prep = pipeline_prep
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

  # --- In-App GitHub Release Update Checker ---
  shiny::observeEvent(input$btn_check_update, {
    info <- shiny::withProgress(message = "Checking GitHub for updates...", value = 0.5, {
      check_pharos_update()
    })

    body_ui <- if (!is.null(info$error)) {
      shiny::div(
        shiny::p(class = "mb-1", sprintf("Installed version: v%s", info$current_version)),
        shiny::div(class = "alert alert-warning mb-0 fs-7", info$error)
      )
    } else if (isTRUE(info$update_available)) {
      shiny::div(
        shiny::div(
          class = "alert alert-info fs-7",
          shiny::tags$strong(sprintf("Update available: v%s", info$latest_version)),
          sprintf(" (currently v%s)", info$current_version)
        ),
        if (nzchar(info$release_notes)) {
          shiny::tags$pre(class = "p-2 bg-light border rounded fs-8", style = "max-height: 180px; overflow-y: auto; white-space: pre-wrap;", info$release_notes)
        }
      )
    } else {
      shiny::div(
        class = "alert alert-success mb-0 fs-7",
        shiny::icon("check-circle"),
        sprintf(" Pharos is up to date (v%s).", info$current_version)
      )
    }

    shiny::showModal(shiny::modalDialog(
      title = "Pharos Updates",
      body_ui,
      footer = shiny::tagList(
        shiny::tags$a(href = info$release_url, target = "_blank", class = "btn btn-outline-secondary", "View on GitHub"),
        if (isTRUE(info$update_available)) {
          shiny::actionButton("btn_install_update", "Install Update", class = "btn-primary", icon = shiny::icon("download"))
        },
        shiny::modalButton("Close")
      ),
      easyClose = TRUE
    ))
  })

  shiny::observeEvent(input$btn_install_update, {
    shiny::withProgress(message = "Installing latest Pharos release from GitHub...", value = 0.3, {
      res <- tryCatch({
        update_pharos()
      }, error = function(e) {
        shiny::showNotification(paste("Update failed:", e$message), type = "error", session = session)
        NULL
      })
      if (!is.null(res)) {
        shiny::removeModal()
        if (identical(res$status, "scheduled")) {
          shiny::showNotification("Update scheduled! Restarting Pharos...", type = "message", duration = 4, session = session)
          session$sendCustomMessage("pharos-close-tab", list(message = "Pharos is updating and will reopen in a new tab shortly."))
        } else {
          shiny::showNotification("Pharos updated! Restarting...", type = "message", duration = 4, session = session)
          if (exists("schedule_pharos_restart", mode = "function")) {
            schedule_pharos_restart(delay_sec = 2, launch.browser = TRUE)
          }
          session$sendCustomMessage("pharos-close-tab", list(message = "Pharos updated and is restarting in a new tab."))
        }
        if (requireNamespace("later", quietly = TRUE)) {
          later::later(function() tryCatch(shiny::stopApp(), error = function(e) NULL), delay = 0.3)
        } else {
          Sys.sleep(0.3)
          shiny::stopApp()
        }
      }
    })
  })

  # --- Explicit Quit Button & Auto-Stop on Last Session Close ---
  shiny::observeEvent(input$btn_quit_app, {
    shiny::showNotification("Shutting down Pharos server...", type = "message", duration = 2, session = session)
    session$sendCustomMessage("pharos-close-tab", list(message = "Pharos server stopped. You may close this tab."))
    if (requireNamespace("later", quietly = TRUE)) {
      later::later(function() tryCatch(shiny::stopApp(), error = function(e) NULL), delay = 0.25)
    } else {
      Sys.sleep(0.25)
      shiny::stopApp()
    }
  })

  session$onSessionEnded(function() {
    .pharos_session_state$active_sessions <- max(0L, .pharos_session_state$active_sessions - 1L)
    if (.pharos_auto_shutdown_enabled() && .pharos_session_state$active_sessions == 0L) {
      later::later(function() {
        if (.pharos_session_state$active_sessions <= 0L) {
          tryCatch(shiny::stopApp(), error = function(e) NULL)
        }
      }, delay = 5)
    }
  })
}
