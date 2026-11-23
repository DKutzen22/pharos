#' Interactive Genome Browser & Track Visualizer Module UI
#'
#' @description
#' Provides high-performance Gosling.js genomic visualization via shiny.gosling
#' alongside CRAN-native linear tracks, supporting circular wrap-around normalization,
#' multi-track stacking, and interactive gene inspection.
#'
#' @param id Module namespace id.
#' @export
mod_genome_viz_ui <- function(id) {
  ns <- shiny::NS(id)

  shiny::tags$div(
    class = "genome-viz-wrapper",
    if (requireNamespace("shiny.gosling", quietly = TRUE)) shiny.gosling::use_gosling(),

    # Hero Banner
    shiny::div(
      class = "page-hero-card d-flex justify-content-between align-items-center flex-wrap gap-3",
      shiny::div(
        shiny::h2(class = "hero-title", shiny::icon("dna", class = "me-2 text-primary"), "Interactive Genome Visualizer"),
        shiny::p(class = "hero-subtitle", "Explore linear & circular CDS organization, PHROG functional tracks, safety alerts, and sliding GC statistics via Gosling.js.")
      ),
      shiny::div(
        class = "d-flex align-items-center gap-2",
        shiny::tags$span(class = "badge badge-soft-primary", shiny::icon("bolt"), " Gosling GPU Engine")
      )
    ),

    bslib::layout_sidebar(
      sidebar = bslib::sidebar(
        title = shiny::div(
          class = "d-flex align-items-center gap-2",
          shiny::icon("sliders", class = "text-primary"),
          shiny::tags$span("Track Controls")
        ),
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
            "Circular Wrap-around Handling",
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
        shiny::tags$h6(class = "text-muted text-uppercase fw-semibold mb-2 fs-7", "Accessory Tracks"),
        shiny::checkboxInput(ns("show_gc_pct"), "Show GC Content Track", value = TRUE),
        shiny::checkboxInput(ns("show_gc_skew"), "Show GC Skew Track", value = TRUE)
      ),

      # Primary Genome Visualizer Card
      bslib::card(
        class = "mb-4",
        bslib::card_header(
          shiny::div(
            class = "d-flex justify-content-between align-items-center w-100",
            shiny::div(
              class = "card-header-title",
              shiny::icon("chart-gantt", class = "text-primary"),
              shiny::tags$span("Phage Genome Tracks"),
              shiny::tags$small(class = "text-muted ms-2 fw-normal", "(Synchronized pan, zoom, & tooltips)")
            ),
            shiny::tags$span(class = "badge badge-soft-info", shiny::icon("circle-info"), " Hover over features for annotations")
          )
        ),
        bslib::card_body(
          shiny::conditionalPanel(
            condition = "input.engine_choice == 'gosling'",
            ns = ns,
            shinycssloaders::withSpinner(
              shiny.gosling::goslingOutput(ns("gosling_viz")),
              type = 4,
              color = "#2563eb"
            )
          ),
          shiny::conditionalPanel(
            condition = "input.engine_choice == 'ggplot'",
            ns = ns,
            shinycssloaders::withSpinner(
              shiny::plotOutput(ns("genome_plot"), height = "360px", click = ns("plot_click")),
              type = 4,
              color = "#2563eb"
            )
          )
        )
      ),

      # Interactive Click Inspector Card
      shiny::uiOutput(ns("gene_detail_card")),

      # Static Accessory Tracks for ggplot mode
      shiny::conditionalPanel(
        condition = "input.engine_choice == 'ggplot' && input.show_gc_pct == true",
        ns = ns,
        bslib::card(
          class = "mb-4",
          bslib::card_header(
            shiny::div(
              class = "card-header-title",
              shiny::icon("chart-line", class = "text-primary"),
              shiny::tags$span("Sliding-Window GC Content Track (%)")
            )
          ),
          bslib::card_body(
            shinycssloaders::withSpinner(
              shiny::plotOutput(ns("gc_pct_plot"), height = "180px"),
              type = 4,
              color = "#2563eb"
            )
          )
        )
      ),

      shiny::conditionalPanel(
        condition = "input.engine_choice == 'ggplot' && input.show_gc_skew == true",
        ns = ns,
        bslib::card(
          class = "mb-4",
          bslib::card_header(
            shiny::div(
              class = "card-header-title",
              shiny::icon("wave-square", class = "text-primary"),
              shiny::tags$span("Sliding-Window GC Skew Track (G-C)/(G+C)")
            )
          ),
          bslib::card_body(
            shinycssloaders::withSpinner(
              shiny::plotOutput(ns("gc_skew_plot"), height = "180px"),
              type = 4,
              color = "#2563eb"
            )
          )
        )
      )
    )
  )
}

#' Interactive Genome Browser & Track Visualizer Module Server
#'
#' @param id Module namespace id.
#' @param pool SQLite database pool.
#' @param selected_phage_id Reactive returning active phage ID.
#' @export
mod_genome_viz_server <- function(id, pool, selected_phage_id) {
  shiny::moduleServer(id, function(input, output, session) {
    # UI Throttling: Debounce slider inputs by 300ms to eliminate reactive thrashing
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

    # 3. Interactive Gene Click Inspector (for ggplot clicks or detail card)
    clicked_feature <- shiny::reactiveVal(NULL)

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

    output$gene_detail_card <- shiny::renderUI({
      f <- clicked_feature()
      if (is.null(f)) {
        return(bslib::card(
          class = "mb-4 border-dashed",
          bslib::card_body(
            class = "text-center py-4",
            shiny::div(
              class = "text-muted d-flex align-items-center justify-content-center gap-2",
              shiny::icon("circle-info", class = "text-primary"),
              shiny::tags$span("Hover over Gosling tracks or click any gene arrow on the linear map above to inspect functional annotations, coordinates, and safety flags.")
            )
          )
        ))
      }

      badge_class <- paste0("badge-", gsub("[^a-z0-9]", "-", tolower(f$phrog_category)))

      bslib::card(
        class = "mb-4",
        bslib::card_header(
          shiny::div(
            class = "d-flex justify-content-between align-items-center w-100",
            shiny::div(
              class = "card-header-title",
              shiny::icon("tag", class = "text-primary"),
              shiny::tags$span(
                "Feature Inspector: ",
                shiny::tags$code(class = "text-primary fw-bold", f$locus_tag),
                ifelse(!is.na(f$gene_symbol) && nzchar(f$gene_symbol), paste0(" (", f$gene_symbol, ")"), "")
              )
            ),
            shiny::tags$span(class = paste("badge badge-phrog", badge_class), f$phrog_category)
          )
        ),
        bslib::card_body(
          bslib::layout_columns(
            col_widths = c(6, 6),
            shiny::div(
              shiny::p(class = "mb-2", shiny::tags$strong("Product: "), f$product),
              shiny::p(class = "mb-2", shiny::tags$strong("PHROG ID: "), ifelse(is.na(f$phrog_id) | f$phrog_id == "", "N/A", f$phrog_id)),
              shiny::p(class = "mb-0", shiny::tags$strong("Feature Type: "), shiny::tags$span(class = "badge badge-soft-neutral", f$feature_type))
            ),
            shiny::div(
              shiny::p(class = "mb-2", shiny::tags$strong("Coordinates: "), sprintf("%s - %s bp (%s bp span)", format(f$start_pos, big.mark = ","), format(f$end_pos, big.mark = ","), format(f$end_pos - f$start_pos, big.mark = ","))),
              shiny::p(class = "mb-2", shiny::tags$strong("Strand: "), ifelse(f$strand == 1, "+ (Forward)", "- (Reverse)")),
              shiny::p(
                class = "mb-0",
                shiny::tags$strong("Safety Status: "),
                if (!is.na(f$flag_type) && nzchar(f$flag_type)) {
                  shiny::tags$span(class = "badge badge-soft-danger", paste("ALERT:", toupper(f$flag_type), paste0("(", f$safety_severity, ")")))
                } else {
                  shiny::tags$span(class = "badge badge-soft-success", shiny::icon("check"), " Clear (No Flags)")
                }
              )
            )
          )
        )
      )
    })
  })
}
