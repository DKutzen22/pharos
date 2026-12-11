#' CDS Evidence Inspector UI
#'
#' @param id Module namespace ID.
#' @return A Shiny UI container for the resolved consensus header, 3-tool table, and curation form.
#' @export
mod_cds_inspector_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::uiOutput(ns("inspector_ui"))
}

#' CDS Evidence Inspector Server
#'
#' @param id Module namespace ID.
#' @param pool SQLite database pool.
#' @param genome_id Reactive returning the active genome/phage ID.
#' @param selected_row Reactive returning a single-row resolved consensus data.frame.
#' @param on_curation_change Optional callback invoked after saving or resetting a curation.
#' @export
mod_cds_inspector_server <- function(id,
                                     pool,
                                     genome_id,
                                     selected_row,
                                     on_curation_change = NULL) {
  shiny::moduleServer(id, function(input, output, session) {
    output$inspector_ui <- shiny::renderUI({
      row <- selected_row()
      if (is.null(row) || !is.data.frame(row) || nrow(row) == 0) {
        return(ui_empty_state(
          title = "No CDS Selected",
          description = "Click a CDS feature to inspect Pharokka, Phold, and Phynteny evidence and curate.",
          icon_name = "dna"
        ))
      }

      r <- row[1, , drop = FALSE]
      fmt_num <- function(x, digits = 2) {
        v <- suppressWarnings(as.numeric(x))
        if (is.na(v)) "-" else formatC(v, digits = digits, format = "g")
      }
      fmt_chr <- function(x) {
        if (is.null(x) || is.na(x) || !nzchar(trimws(as.character(x)))) "-" else as.character(x)
      }

      phrog_choices <- if (exists("get_phrog_color_map", mode = "function")) {
        stats::setNames(names(get_phrog_color_map()), names(get_phrog_color_map()))
      } else {
        c("unknown function" = "unknown function")
      }
      cur_cat <- fmt_chr(r$consensus_category)
      if (!(cur_cat %in% phrog_choices)) cur_cat <- "unknown function"

      shiny::div(
        class = "card border rounded-3 p-3 bg-white shadow-xs",
        shiny::div(
          class = "d-flex justify-content-between align-items-center mb-3 pb-2 border-bottom flex-wrap gap-2",
          shiny::div(
            shiny::tags$code(class = "fs-6 fw-bold text-primary me-2", fmt_chr(r$locus_tag)),
            shiny::tags$span(class = "fw-bold text-main", fmt_chr(r$consensus_product))
          ),
          shiny::div(
            class = "d-flex align-items-center gap-2",
            shiny::tags$span(class = "badge badge-soft-primary", fmt_chr(r$consensus_status)),
            shiny::tags$span(class = "badge badge-soft-neutral font-monospace", paste("Mask:", fmt_chr(r$evidence_mask)))
          )
        ),
        shiny::tags$div(
          class = "table-responsive mb-3",
          shiny::tags$table(
            class = "table table-sm table-bordered align-middle mb-0 fs-7",
            shiny::tags$thead(
              class = "table-light",
              shiny::tags$tr(
                shiny::tags$th("Tool"),
                shiny::tags$th("Product / Function"),
                shiny::tags$th("Category"),
                shiny::tags$th("PHROG"),
                shiny::tags$th("Metrics")
              )
            ),
            shiny::tags$tbody(
              shiny::tags$tr(
                shiny::tags$td(shiny::tags$strong("Pharokka")),
                shiny::tags$td(fmt_chr(r$pk_annot)),
                shiny::tags$td(fmt_chr(r$pk_category)),
                shiny::tags$td(shiny::tags$code(fmt_chr(r$pk_phrog))),
                shiny::tags$td(class = "font-monospace fs-8", sprintf("E=%s | pident=%s | qcov=%s", fmt_num(r$pk_evalue), fmt_num(r$pk_pident), fmt_num(r$pk_qcov)))
              ),
              shiny::tags$tr(
                shiny::tags$td(shiny::tags$strong("Phold")),
                shiny::tags$td(fmt_chr(r$ph_product)),
                shiny::tags$td(fmt_chr(r$ph_function)),
                shiny::tags$td(shiny::tags$code(fmt_chr(r$ph_phrog))),
                shiny::tags$td(class = "font-monospace fs-8", sprintf("Tier=%s | E=%s | ProstT5=%s", fmt_chr(r$ph_annotation_confidence), fmt_num(r$ph_evalue), fmt_num(r$ph_prostt5_conf)))
              ),
              shiny::tags$tr(
                shiny::tags$td(shiny::tags$strong("Phynteny")),
                shiny::tags$td("-"),
                shiny::tags$td(fmt_chr(r$py_function)),
                shiny::tags$td("-"),
                shiny::tags$td(class = "font-monospace fs-8", sprintf("Conf=%s | Score=%s", fmt_num(r$py_confidence), fmt_num(r$py_score)))
              )
            )
          )
        ),
        shiny::div(
          class = "border-top pt-3",
          shiny::tags$h6(class = "fw-bold fs-7 mb-2", "Curate Annotation"),
          bslib::layout_columns(
            col_widths = c(5, 4, 3),
            shiny::textInput(session$ns("curated_product"), "Product *", value = fmt_chr(r$consensus_product)),
            shiny::selectInput(session$ns("curated_category"), "PHROG Category", choices = phrog_choices, selected = cur_cat, selectize = FALSE),
            shiny::textInput(session$ns("curator_note"), "Note", value = "", placeholder = "Optional note")
          ),
          shiny::div(
            class = "d-flex justify-content-end gap-2",
            shiny::actionButton(session$ns("btn_reset_curation"), "Reset", class = "btn btn-sm btn-outline-secondary"),
            shiny::actionButton(session$ns("btn_save_curation"), "Save", class = "btn btn-sm btn-primary")
          )
        )
      )
    })

    shiny::observeEvent(input$btn_save_curation, {
      row <- selected_row()
      g_id <- genome_id()
      if (is.null(row) || nrow(row) == 0 || is.null(g_id)) return()
      prod <- trimws(as.character(input$curated_product))
      if (!nzchar(prod)) {
        shiny::showNotification("Curated product cannot be empty.", type = "warning", session = session)
        return()
      }
      save_cds_curation(pool, g_id, row$locus_tag[1], prod, input$curated_category, input$curator_note)
      if (is.function(on_curation_change)) on_curation_change()
      shiny::showNotification(sprintf("Saved curation for %s.", row$locus_tag[1]), type = "message", session = session)
    }, ignoreInit = TRUE)

    shiny::observeEvent(input$btn_reset_curation, {
      row <- selected_row()
      g_id <- genome_id()
      if (is.null(row) || nrow(row) == 0 || is.null(g_id)) return()
      delete_cds_curation(pool, g_id, row$locus_tag[1])
      if (is.function(on_curation_change)) on_curation_change()
      shiny::showNotification(sprintf("Reset manual curation for %s.", row$locus_tag[1]), type = "message", session = session)
    }, ignoreInit = TRUE)
  })
}
