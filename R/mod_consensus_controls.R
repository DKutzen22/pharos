#' Consensus Controls UI
#'
#' @param id Module namespace ID.
#' @return A Shiny UI card with preset selector, threshold sliders, and live status filter chips.
#' @export
mod_consensus_controls_ui <- function(id) {
  ns <- shiny::NS(id)
  bslib::card(
    class = "mb-3 border shadow-none",
    fill = FALSE,
    bslib::card_header(
      class = "bg-subtle border-bottom py-2 d-flex justify-content-between align-items-center flex-wrap gap-2",
      shiny::tags$span(class = "fw-bold fs-7 text-main", shiny::icon("sliders-h"), " Dynamic Multi-Tool Consensus"),
      shiny::div(
        class = "d-flex align-items-center gap-2",
        shiny::selectInput(
          ns("preset"),
          label = NULL,
          choices = c("Balanced (Default)" = "balanced", "Strict" = "strict", "Exploratory" = "exploratory"),
          selected = "balanced",
          selectize = FALSE,
          width = "190px"
        )
      )
    ),
    bslib::card_body(
      class = "py-2 px-3",
      bslib::layout_columns(
        col_widths = c(3, 3, 2, 2, 2),
        shiny::sliderInput(ns("pk_eval_exp"), "Pharokka E-value (10^x)", min = -20, max = -5, value = -10, step = 1),
        shiny::sliderInput(ns("pk_min_qcov"), "Pharokka Min qCov (%)", min = 50, max = 95, value = 70, step = 5),
        shiny::selectInput(ns("ph_mode"), "Phold Confidence", choices = c("High + Medium" = "hm", "High Only" = "h"), selected = "hm", selectize = FALSE),
        shiny::sliderInput(ns("py_min_conf"), "Phynteny Min Conf", min = 0.50, max = 0.99, value = 0.80, step = 0.01),
        shiny::div(
          class = "pt-2",
          shiny::checkboxInput(ns("allow_low_fold_synteny"), "Low-fold + synteny rescue", value = TRUE),
          shiny::checkboxInput(ns("enforce_safety_overrides"), "Safety overrides", value = TRUE)
        )
      ),
      shiny::uiOutput(ns("status_chips_ui"))
    )
  )
}

#' Consensus Controls Server
#'
#' @param id Module namespace ID.
#' @param consensus_df Reactive returning the resolved consensus data.frame.
#' @return A list with \code{config} and \code{status_filter} reactives.
#' @export
mod_consensus_controls_server <- function(id, consensus_df = shiny::reactive(data.frame())) {
  shiny::moduleServer(id, function(input, output, session) {
    active_chip <- shiny::reactiveVal("all")

    shiny::observeEvent(input$preset, {
      cfg <- consensus_preset_config(input$preset)
      shiny::updateSliderInput(session, "pk_eval_exp", value = round(log10(cfg$pk_max_evalue)))
      shiny::updateSliderInput(session, "pk_min_qcov", value = cfg$pk_min_qcov)
      shiny::updateSelectInput(session, "ph_mode", selected = if (length(cfg$ph_allowed_tiers) == 1L) "h" else "hm")
      shiny::updateSliderInput(session, "py_min_conf", value = cfg$py_min_conf)
      shiny::updateCheckboxInput(session, "allow_low_fold_synteny", value = isTRUE(cfg$allow_low_fold_synteny))
      shiny::updateCheckboxInput(session, "enforce_safety_overrides", value = isTRUE(cfg$enforce_safety_overrides))
    }, ignoreInit = TRUE)

    config_reactive <- shiny::reactive({
      exp_val <- if (!is.null(input$pk_eval_exp)) as.numeric(input$pk_eval_exp) else -10
      qcov_val <- if (!is.null(input$pk_min_qcov)) as.numeric(input$pk_min_qcov) else 70.0
      ph_tiers <- if (identical(input$ph_mode, "h")) "high" else c("high", "medium")
      py_val <- if (!is.null(input$py_min_conf)) as.numeric(input$py_min_conf) else 0.80
      list(
        pk_max_evalue = 10^exp_val,
        pk_min_qcov = qcov_val,
        pk_high_pident = 35.0,
        ph_allowed_tiers = ph_tiers,
        py_min_conf = py_val,
        allow_low_fold_synteny = isTRUE(input$allow_low_fold_synteny),
        enforce_safety_overrides = isTRUE(input$enforce_safety_overrides)
      )
    })

    chip_keys <- c("all", "concordant", "rescued", "conflicts", "safety", "dark_matter")
    lapply(chip_keys, function(ck) {
      shiny::observeEvent(input[[paste0("chip_", ck)]], {
        active_chip(ck)
      }, ignoreInit = TRUE)
    })

    output$status_chips_ui <- shiny::renderUI({
      df <- consensus_df()
      st <- if (is.data.frame(df) && nrow(df) > 0 && "consensus_status" %in% colnames(df)) df$consensus_status else character(0)
      counts <- list(
        all = length(st),
        concordant = sum(st == "CONCORDANT", na.rm = TRUE),
        rescued = sum(st %in% c("RESCUED_STRUCTURE", "LOW_FOLD_SYNTENY", "RESCUED_SYNTENY"), na.rm = TRUE),
        conflicts = sum(st == "CONFLICT", na.rm = TRUE),
        safety = sum(st == "SAFETY_OVERRIDE", na.rm = TRUE),
        dark_matter = sum(st == "DARK_MATTER", na.rm = TRUE)
      )
      labels <- list(
        all = "All", concordant = "Concordant", rescued = "Rescued",
        conflicts = "Conflicts", safety = "Safety Flags", dark_matter = "Dark Matter"
      )
      cur <- active_chip()
      shiny::div(
        class = "d-flex flex-wrap gap-2 mt-1",
        lapply(chip_keys, function(ck) {
          btn_cls <- if (identical(cur, ck)) "btn btn-xs btn-primary" else "btn btn-xs btn-outline-secondary"
          shiny::actionButton(
            session$ns(paste0("chip_", ck)),
            sprintf("%s (%d)", labels[[ck]], counts[[ck]]),
            class = btn_cls
          )
        })
      )
    })

    list(
      config = config_reactive,
      status_filter = active_chip
    )
  })
}
