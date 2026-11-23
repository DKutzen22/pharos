#' Comparative Genomics Shiny Module UI
#'
#' @param id Module namespace id.
#' @export
mod_comparative_ui <- function(id) {
  ns <- shiny::NS(id)

  shiny::tags$div(
    class = "comparative-page-wrapper",

    # Hero Banner
    shiny::div(
      class = "page-hero-card d-flex justify-content-between align-items-center flex-wrap gap-3",
      shiny::div(
        shiny::h2(class = "hero-title", shiny::icon("project-diagram", class = "me-2 text-primary"), "Comparative Genomics Hub"),
        shiny::p(class = "hero-subtitle", "Compare gene family conservation (Phams) and synteny conservation alignments across phage cohorts.")
      )
    ),

    bslib::layout_sidebar(
      sidebar = bslib::sidebar(
        title = shiny::div(
          class = "d-flex align-items-center gap-2",
          shiny::icon("sliders", class = "text-primary"),
          shiny::tags$span("Comparative Controls")
        ),
        shiny::div(
          class = "mb-3",
          shiny::selectizeInput(
            ns("phage_picker"),
            "Select Phages for Comparison",
            choices = NULL,
            multiple = TRUE,
            options = list(plugins = list("remove_button"))
          )
        ),
        shiny::div(
          class = "mb-3",
          shiny::radioButtons(
            ns("comp_view"),
            "Analysis View",
            choices = c(
              "Gene Cluster (Pham) Matrix" = "heatmap",
              "Synteny Alignment Track" = "synteny"
            )
          )
        ),
        shiny::actionButton(
          ns("btn_compare"),
          "Run Comparison",
          icon = shiny::icon("bolt"),
          class = "btn-primary w-100"
        )
      ),

      # Output Card
      bslib::card(
        class = "mb-4",
        bslib::card_header(
          shiny::div(
            class = "card-header-title",
            shiny::icon("chart-area", class = "text-primary"),
            shiny::tags$span("Comparative Analysis Output")
          )
        ),
        bslib::card_body(
          shinycssloaders::withSpinner(
            shiny::plotOutput(ns("comparative_plot"), height = "560px"),
            type = 4,
            color = "#2563eb"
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

      if (input$comp_view == "heatmap") {
        build_phrog_cluster_matrix(pool, selected)
      } else {
        query_features_multi(pool, selected)
      }
    })

    output$comparative_plot <- shiny::renderPlot({
      data <- comp_plot_data()
      if (is.null(data)) {
        return(ggplot2::ggplot() +
          ggplot2::annotate(
            "text",
            x = 0.5,
            y = 0.5,
            label = "Select 2 or more phage isolates in the sidebar and click 'Run Comparison'.",
            color = "#64748b",
            size = 4.5
          ) +
          ggplot2::theme_void())
      }

      if (input$comp_view == "heatmap") {
        plot_cluster_heatmap(data)
      } else {
        plot_synteny_alignment(data)
      }
    })
  })
}
