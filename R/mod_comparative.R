#' Comparative Genomics Shiny Module UI
#'
#' @param id Module namespace id.
#' @export
mod_comparative_ui <- function(id) {
  ns <- shiny::NS(id)

  shiny::tags$div(
    class = "genome-viz-workbench",

    # Fresnel Optics Docked View Toolbar (36px)
    shiny::div(
      class = "workbench-toolbar-dock",
      shiny::div(
        class = "d-flex align-items-center gap-3",
        shiny::tags$span(class = "fw-bold text-main fs-7 text-uppercase tracking-wider", "Comparative Genomics"),
        shiny::tags$span(class = "badge badge-soft-primary", "Synteny & Homology Clusters")
      ),
      shiny::div(
        class = "d-flex align-items-center gap-2",
        shiny::tags$small(class = "text-muted fs-8 fw-semibold", "STATUS: READY")
      )
    ),

    # Split-Pane Workbench Layout
    shiny::div(
      class = "workbench-panes-split",

      # Collapsible Left Rail (Phage Picker & Comparative Controls)
      shiny::div(
        class = "workbench-rail-left",
        shiny::tags$div(class = "rail-section-header", shiny::icon("dna"), "Select Genomes"),
        shiny::div(
          class = "mb-3",
          shiny::selectizeInput(
            ns("phage_picker"),
            "Choose Genomes to Compare",
            choices = NULL,
            multiple = TRUE,
            options = list(
              plugins = list("remove_button"),
              dropdownParent = "body"
            )
          )
        ),
        shiny::tags$div(class = "rail-section-header", shiny::icon("project-diagram"), "Analysis Mode"),
        shiny::div(
          class = "mb-3",
          shiny::radioButtons(
            ns("comp_view"),
            "Analysis View",
            choices = c(
              "Homology Matrix (PHROGs)" = "heatmap",
              "Synteny Alignment" = "synteny"
            )
          )
        ),
        shiny::actionButton(
          ns("btn_compare"),
          "Generate Comparison",
          class = "btn-primary w-100 mt-2"
        )
      ),

      # Center Genome Canvas (Comparative Synteny & Heatmap Track)
      shiny::div(
        class = "workbench-canvas-center",

        # Output Card
        bslib::card(
          class = "mb-4 border shadow-none",
          bslib::card_header(
            shiny::div(
              class = "card-header-title",
              shiny::tags$span("Comparative Analysis Output")
            )
          ),
          bslib::card_body(
            shiny::tags$div(
              class = "w-100",
              shinycssloaders::withSpinner(
                shiny::plotOutput(ns("comparative_plot"), height = "560px"),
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

#' Comparative Genomics Shiny Module Server
#'
#' @param id Module namespace id.
#' @param pool SQLite database pool.
#' @export
mod_comparative_server <- function(id, pool) {
  shiny::moduleServer(id, function(input, output, session) {
    # Populate available phages
    shiny::observe({
      df <- query_phage_catalog(pool)
      if (nrow(df) > 0) {
        shiny::updateSelectizeInput(session, "phage_picker", choices = df$phage_id, selected = df$phage_id[1:min(3, nrow(df))])
      }
    })

    comp_plot_data <- shiny::eventReactive(input$btn_compare, {
      selected <- input$phage_picker
      if (length(selected) == 0) return(NULL)

      mode <- input$comp_view
      data <- if (mode == "heatmap") {
        build_phrog_cluster_matrix(pool, selected)
      } else {
        query_features_multi(pool, selected)
      }
      list(mode = mode, data = data)
    })

    output$comparative_plot <- shiny::renderPlot({
      res <- comp_plot_data()
      if (is.null(res)) {
        return(ggplot2::ggplot() +
          ggplot2::annotate(
            "text",
            x = 0.5,
            y = 0.5,
            label = "Select 2 or more phage isolates in the sidebar and click 'Generate Comparison'.",
            color = "#64748b",
            size = 4.5
          ) +
          ggplot2::theme_void())
      }

      if (res$mode == "heatmap") {
        plot_cluster_heatmap(res$data)
      } else {
        plot_synteny_alignment(res$data)
      }
    })
  })
}
