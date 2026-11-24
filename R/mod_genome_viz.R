#' Interactive Genome Track Visualizer Module UI
#'
#' @description
#' Provides dedicated, high-performance genomic visualization via Gosling.js GPU tracks
#' alongside CRAN-native linear ggplot tracks, supporting circular wrap-around normalization,
#' multi-track stacking (GC content, GC skew), zoom/pan controls, and clean drill-down
#' links into the dedicated Protein Inspector.
#'
#' @param id Module namespace id.
#' @export
mod_genome_viz_ui <- function(id) {
  ns <- shiny::NS(id)

  shiny::tags$div(
    class = "genome-viz-workbench",
    if (requireNamespace("shiny.gosling", quietly = TRUE)) shiny.gosling::use_gosling(),

    # Fresnel Optics Docked View Toolbar (36px)
    shiny::div(
      class = "workbench-toolbar-dock",
      shiny::div(
        class = "d-flex align-items-center gap-3",
        shiny::tags$span(class = "fw-bold text-main fs-7 text-uppercase tracking-wider", "Genome Visualizer"),
        shiny::tags$span(class = "badge badge-soft-primary", "Gosling GPU Engine")
      ),
      shiny::div(
        class = "d-flex align-items-center gap-2",
        shiny::tags$small(class = "text-muted fs-8 fw-semibold", "STATUS: SYNCHRONIZED")
      )
    ),

    # Split-Pane Workbench Layout
    shiny::div(
      class = "workbench-panes-split",

      # 1. Collapsible Left Rail (Track Controls & Options)
      shiny::div(
        class = "workbench-rail-left",
        shiny::tags$div(class = "rail-section-header", shiny::icon("sliders-h"), "Engine & View"),
        shiny::div(
          class = "mb-3",
          shiny::radioButtons(
            ns("engine_choice"),
            "Rendering Engine",
            choices = c(
              "Gosling Interactive (GPU)" = "gosling",
              "Static Gene Track (ggplot2)" = "ggplot"
            ),
            selected = "gosling"
          )
        ),
        shiny::tags$div(class = "rail-section-header", shiny::icon("palette"), "Display Tracks"),
        shiny::div(
          class = "mb-3",
          shiny::selectInput(
            ns("color_mode"),
            "Color CDS Arrows By",
            choices = c(
              "PHROG Functional Category" = "phrog_category",
              "Strand (+ / -)" = "strand",
              "Feature Type" = "feature_type"
            )
          )
        ),
        shiny::div(
          class = "mb-3",
          shiny::selectInput(
            ns("circular_mode"),
            "Circular Normalization",
            choices = c(
              "Split Linked Segments (is_partial = 1)" = "split",
              "Virtual Linear Coordinates" = "virtual_linear"
            ),
            selected = "split"
          )
        ),
        shiny::conditionalPanel(
          condition = "input.engine_choice == 'ggplot'",
          ns = ns,
          shiny::div(
            class = "mb-3",
            shiny::sliderInput(
              ns("coord_range"),
              "Genomic Window (bp)",
              min = 0,
              max = 50000,
              value = c(0, 50000),
              step = 500
            )
          )
        ),
        shiny::tags$hr(class = "my-3 text-muted"),
        shiny::tags$div(class = "rail-section-header", shiny::icon("chart-line"), "Accessory Tracks"),
        shiny::checkboxInput(ns("show_gc_pct"), "Show GC Content Track", value = TRUE),
        shiny::checkboxInput(ns("show_gc_skew"), "Show GC Skew Track", value = TRUE)
      ),

      # 2. Center Genome Canvas & Compact Feature Overview
      shiny::div(
        class = "workbench-canvas-center",

        # Primary Genome Visualizer Card
        bslib::card(
          class = "mb-4 border shadow-none",
          bslib::card_header(
            shiny::div(
              class = "d-flex justify-content-between align-items-center w-100",
              shiny::div(
                class = "card-header-title",
                shiny::tags$span("Phage Genome Tracks"),
                shiny::tags$small(class = "text-muted ms-2 fw-normal", "(Synchronized pan, zoom, & tooltips)")
              ),
              shiny::tags$span(class = "badge badge-soft-info", "Hover over features for annotations; click for overview")
            )
          ),
          bslib::card_body(
            shiny::conditionalPanel(
              condition = "input.engine_choice == 'gosling'",
              ns = ns,
              shinycssloaders::withSpinner(
                shiny.gosling::goslingOutput(ns("gosling_viz")),
                type = 4,
                color = "#0284c7"
              )
            ),
            shiny::conditionalPanel(
              condition = "input.engine_choice == 'ggplot'",
              ns = ns,
              shinycssloaders::withSpinner(
                shiny::plotOutput(ns("genome_plot"), height = "360px", click = ns("plot_click")),
                type = 4,
                color = "#0284c7"
              )
            )
          )
        ),

        # Compact Feature Overview Card (with clean button to Protein Inspector)
        shinycssloaders::withSpinner(
          shiny::uiOutput(ns("gene_overview_card")),
          type = 4,
          color = "#0284c7"
        ),

        # Static Accessory Tracks for ggplot mode
        shiny::conditionalPanel(
          condition = "input.engine_choice == 'ggplot' && input.show_gc_pct == true",
          ns = ns,
          bslib::card(
            class = "mb-4 border shadow-none",
            bslib::card_header(
              shiny::div(
                class = "card-header-title",
                shiny::tags$span("Sliding-Window GC Content Track (%)")
              )
            ),
            bslib::card_body(
              shinycssloaders::withSpinner(
                shiny::plotOutput(ns("gc_pct_plot"), height = "180px"),
                type = 4,
                color = "#0284c7"
              )
            )
          )
        ),

        shiny::conditionalPanel(
          condition = "input.engine_choice == 'ggplot' && input.show_gc_skew == true",
          ns = ns,
          bslib::card(
            class = "mb-4 border shadow-none",
            bslib::card_header(
              shiny::div(
                class = "card-header-title",
                shiny::tags$span("Sliding-Window GC Skew Track (G-C)/(G+C)")
              )
            ),
            bslib::card_body(
              shinycssloaders::withSpinner(
                shiny::plotOutput(ns("gc_skew_plot"), height = "180px"),
                type = 4,
                color = "#0284c7"
              )
            )
          )
        )
      )
    )
  )
}

#' Interactive Genome Track Visualizer Module Server
#'
#' @param id Module namespace id.
#' @param pool SQLite database pool.
#' @param selected_phage_id Reactive returning active phage ID.
#' @param selected_locus_tag Optional reactive returning locus tag to focus on.
#' @return Reactive returning the currently clicked or selected feature locus tag.
#' @export
mod_genome_viz_server <- function(id, pool, selected_phage_id, selected_locus_tag = NULL) {
  shiny::moduleServer(id, function(input, output, session) {
    # UI Throttling: Debounce slider inputs by 300ms
    debounced_coords <- shiny::debounce(shiny::reactive(input$coord_range), 300)

    # Active phage length reactive
    phage_len <- shiny::reactive({
      p_id <- selected_phage_id()
      if (is.null(p_id)) return(50000L)
      phage_info <- DBI::dbGetQuery(pool, "SELECT length_bp FROM phages WHERE phage_id = ?", params = list(p_id))
      if (nrow(phage_info) > 0 && !is.na(phage_info$length_bp[1])) {
        as.integer(phage_info$length_bp[1])
      } else {
        50000L
      }
    })

    # Dynamically adjust coordinate slider to match selected phage length
    shiny::observe({
      max_bp <- phage_len()
      shiny::updateSliderInput(session, "coord_range", max = max_bp, value = c(0, max_bp))
    })

    phage_features <- shiny::reactive({
      p_id <- selected_phage_id()
      if (is.null(p_id)) return(data.frame())
      query_features_drilldown(pool, p_id)
    })

    gc_track_data <- shiny::reactive({
      p_id <- selected_phage_id()
      if (is.null(p_id)) return(data.frame())
      query_gc_tracks(pool, p_id)
    })

    # 1. Gosling.js Multi-Track Interactive Visualization
    output$gosling_viz <- shiny.gosling::renderGosling({
      df <- phage_features()
      gc_df <- gc_track_data()
      p_len <- phage_len()

      build_gosling_phage_view(
        features_df = df,
        gc_tracks_df = gc_df,
        genome_length = p_len,
        color_by = if (input$color_mode == "strand") "strand" else "phrog_category",
        show_gc = isTRUE(input$show_gc_pct),
        show_skew = isTRUE(input$show_gc_skew),
        circular_mode = input$circular_mode,
        component_id = session$ns("phage_gosling_canvas")
      )
    })

    # 2. Static ggplot Fallbacks
    output$genome_plot <- shiny::renderPlot({
      df <- phage_features()
      coords <- debounced_coords()
      plot_linear_genome(
        features_df = df,
        color_by = input$color_mode,
        start_pos = coords[1],
        end_pos = coords[2]
      )
    })

    output$gc_pct_plot <- shiny::renderPlot({
      df <- gc_track_data()
      coords <- debounced_coords()
      plot_gc_track(df, metric = "gc_pct", start_pos = coords[1], end_pos = coords[2])
    })

    output$gc_skew_plot <- shiny::renderPlot({
      df <- gc_track_data()
      coords <- debounced_coords()
      plot_gc_track(df, metric = "gc_skew", start_pos = coords[1], end_pos = coords[2])
    })

    # 3. Interactive Gene Click Inspector / Overview
    clicked_feature <- shiny::reactiveVal(NULL)

    # Sync locus tag from external reactive
    if (!is.null(selected_locus_tag)) {
      shiny::observe({
        tag <- selected_locus_tag()
        if (!is.null(tag) && nzchar(tag)) {
          df <- phage_features()
          if (nrow(df) > 0) {
            hit <- df[df$locus_tag == tag, ]
            if (nrow(hit) > 0) {
              clicked_feature(hit[1, ])
            }
          }
        }
      })
    }

    shiny::observeEvent(input$plot_click, {
      click <- input$plot_click
      if (is.null(click$x)) return()
      df <- phage_features()
      if (nrow(df) == 0) return()

      hit <- df[df$start_pos <= click$x & df$end_pos >= click$x, ]
      if (nrow(hit) > 0) {
        clicked_feature(hit[1, ])
      } else {
        dists <- pmin(abs(df$start_pos - click$x), abs(df$end_pos - click$x))
        min_idx <- which.min(dists)
        if (length(min_idx) > 0 && dists[min_idx] <= 500) {
          clicked_feature(df[min_idx, ])
        }
      }
    })

    # Compact Feature Overview Card with Clean Button: "Open in Protein Inspector"
    output$gene_overview_card <- shiny::renderUI({
      f <- clicked_feature()
      if (is.null(f)) {
        return(bslib::card(
          class = "mb-4 border shadow-none",
          bslib::card_body(
            class = "py-3",
            shiny::div(
              class = "d-flex align-items-center justify-content-between flex-wrap gap-2 text-muted fs-7",
              shiny::div(
                class = "d-flex align-items-center gap-2",
                shiny::icon("mouse-pointer"),
                shiny::tags$span("Hover over tracks for tooltips, or click any feature arrow above to view details.")
              ),
              shiny::tags$span(class = "badge badge-soft-neutral", "No Feature Selected")
            )
          )
        ))
      }

      current_locus <- f$locus_tag
      current_phage <- if (!is.null(f$phage_id)) f$phage_id else selected_phage_id()

      badge_class <- paste0("badge-", gsub("[^a-z0-9]", "-", tolower(f$phrog_category)))

      # Check for safety flags
      safety_df <- tryCatch(
        query_safety_flags_by_locus(pool, current_phage, current_locus),
        error = function(e) data.frame()
      )

      bslib::card(
        class = "mb-4 border shadow-none",
        bslib::card_header(
          class = "bg-subtle border-bottom py-2",
          shiny::div(
            class = "d-flex justify-content-between align-items-center w-100 flex-wrap gap-2",
            shiny::div(
              class = "d-flex align-items-center gap-2",
              shiny::tags$span(class = "fs-7 fw-bold text-main text-uppercase tracking-wider", "Selected Feature:"),
              shiny::tags$code(class = "font-monospace fs-7 text-primary px-2 py-0 bg-white rounded border", current_locus),
              if (!is.na(f$gene_symbol) && nzchar(f$gene_symbol)) {
                shiny::tags$span(class = "text-muted fw-semibold fs-7", paste0("(", f$gene_symbol, ")"))
              }
            ),
            shiny::div(
              class = "d-flex align-items-center gap-2",
              shiny::tags$span(class = "badge badge-soft-neutral", f$feature_type),
              shiny::tags$span(class = paste("badge badge-phrog", badge_class), f$phrog_category),
              shiny::actionButton(
                session$ns("btn_open_inspector_from_viz"),
                "Open in Protein Inspector",
                class = "btn btn-sm btn-primary",
                icon = shiny::icon("microscope")
              )
            )
          )
        ),
        bslib::card_body(
          class = "py-3 px-4",
          shiny::div(
            class = "row g-3 align-items-center",
            shiny::div(
              class = "col-12 col-md-5",
              shiny::tags$small(class = "text-secondary d-block fs-8 text-uppercase fw-bold", "Predicted Product"),
              shiny::tags$span(class = "fw-medium text-main fs-7", f$product)
            ),
            shiny::div(
              class = "col-6 col-md-2",
              shiny::tags$small(class = "text-secondary d-block fs-8 text-uppercase fw-bold", "Coordinates"),
              shiny::tags$span(class = "font-monospace fs-7 tabular-nums", sprintf("%s - %s bp", format(f$start_pos, big.mark = ","), format(f$end_pos, big.mark = ",")))
            ),
            shiny::div(
              class = "col-6 col-md-2",
              shiny::tags$small(class = "text-secondary d-block fs-8 text-uppercase fw-bold", "Strand"),
              shiny::tags$span(
                class = paste("badge fs-8", if (f$strand == 1) "badge-soft-primary" else "badge-soft-warning"),
                if (f$strand == 1) "+ (Forward)" else "- (Reverse)"
              )
            ),
            shiny::div(
              class = "col-12 col-md-3",
              shiny::tags$small(class = "text-secondary d-block fs-8 text-uppercase fw-bold", "Safety Screening"),
              if (nrow(safety_df) > 0) {
                shiny::tags$span(class = "badge badge-soft-danger fs-8", paste(nrow(safety_df), "Active Safety Flags"))
              } else {
                shiny::tags$span(class = "badge badge-soft-success fs-8", "Clear (No Safety Flags)")
              }
            )
          )
        )
      )
    })

    # Observer for "Open in Protein Inspector" button click
    shiny::observeEvent(input$btn_open_inspector_from_viz, {
      f <- clicked_feature()
      shiny::req(f)
      root_session <- session$userData$root_session
      target_session <- if (!is.null(root_session)) root_session else session$parent

      if (!is.null(target_session)) {
        tryCatch(
          bslib::nav_select("navbar_id", selected = "Genome Browser", session = target_session),
          error = function(e) NULL
        )
      }
    })

    return(shiny::reactive({
      f <- clicked_feature()
      if (!is.null(f)) f$locus_tag else NULL
    }))
  })
}
