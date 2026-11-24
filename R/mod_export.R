#' Batch Data Export Shiny Module UI
#'
#' @param id Module namespace id.
#' @export
mod_export_ui <- function(id) {
  ns <- shiny::NS(id)

  shiny::tags$div(
    class = "export-page-wrapper",

    # Hero Banner
    shiny::div(
      class = "page-hero-card d-flex justify-content-between align-items-center flex-wrap gap-3",
      shiny::div(
        shiny::h2(class = "hero-title", "Batch Sequence & Data Exporter"),
        shiny::p(class = "hero-subtitle", "Stream genomic FASTA sequences, multi-sheet Excel reports, and normalized tabular features directly from SQLite.")
      )
    ),

    bslib::card(
      class = "mb-4 border shadow-none",
      bslib::card_header(
        shiny::div(
          class = "card-header-title",
          shiny::tags$span("Export Dataset Configuration")
        )
      ),
      bslib::card_body(
        shiny::p(class = "text-muted mb-4", "FASTA sequence files are streamed in memory-safe chunks directly from disk to prevent large allocations on the server."),
        bslib::layout_columns(
          col_widths = c(6, 6),
          shiny::div(
            class = "p-3 border rounded-3 bg-white mb-3",
            shiny::tags$h6(class = "fw-bold text-main mb-3", "Select Export Format"),
            shiny::radioButtons(
              ns("export_format"),
              label = NULL,
              choices = c(
                "Standard GenBank (.gbk) - Hierarchical Annotations" = "gbk",
                "GFF3 Features (.gff) - Hierarchical Features" = "gff",
                "Amino Acid FASTA (.faa) - Translated CDS" = "faa",
                "Nucleotide FASTA (.fna) - Whole Genome / CDS" = "fna",
                "Tabular Excel (.xlsx) - Phages & Features Sheets" = "xlsx",
                "Normalized Features (.csv) - Flat Tabular Data" = "csv"
              )
            )
          ),
          shiny::div(
            class = "p-3 border rounded-3 bg-white mb-3",
            shiny::tags$h6(class = "fw-bold text-main mb-3", "Select Export Scope"),
            shiny::radioButtons(
              ns("export_scope"),
              label = NULL,
              choices = c(
                "Currently Active Selected Phage" = "selected",
                "Entire Phage Catalog Database" = "all"
              )
            )
          )
        ),
        shiny::div(
          class = "mt-3 d-flex align-items-center gap-3",
          shiny::downloadButton(
            ns("btn_download"),
            "Download Export Dataset",
            class = "btn-primary btn-lg"
          ),
          shiny::tags$span(class = "text-muted fs-7", "Direct binary streaming enabled")
        )
      )
    )
  )
}

#' Batch Data Export Shiny Module Server
#'
#' @param id Module namespace id.
#' @param pool SQLite database pool.
#' @param selected_phage_id Reactive returning the active phage ID.
#' @export
mod_export_server <- function(id, pool, selected_phage_id) {
  shiny::moduleServer(id, function(input, output, session) {
    output$btn_download <- shiny::downloadHandler(
      filename = function() {
        ext <- switch(input$export_format,
          "gbk" = "gbk",
          "gff" = "gff",
          "faa" = "faa",
          "fna" = "fna",
          "xlsx" = "xlsx",
          "csv" = "csv"
        )
        paste0("pharos_export_", format(Sys.time(), "%Y%m%d_%H%M%S"), ".", ext)
      },
      content = function(file) {
        phage_ids <- if (input$export_scope == "selected") {
          p_id <- selected_phage_id()
          if (is.null(p_id)) character(0) else p_id
        } else {
          query_phage_catalog(pool)$phage_id
        }

        if (length(phage_ids) == 0) {
          writeLines("No phages selected for export.", file)
          return()
        }

        switch(input$export_format,
          "gbk" = {
            # Multi-record GenBank concatenation if multiple phages
            out_con <- file(file, open = "wt")
            on.exit(close(out_con), add = TRUE)
            for (pid in phage_ids) {
              gbk_txt <- export_phage_to_genbank(pool, pid)
              cat(gbk_txt, file = out_con)
            }
          },
          "gff" = {
            tmp_files <- character(0)
            out_con <- file(file, open = "wt")
            on.exit(close(out_con), add = TRUE)
            for (pid in phage_ids) {
              t_file <- tempfile(fileext = ".gff")
              export_phage_to_gff3(pool, pid, output_file = t_file)
              cat(readLines(t_file, warn = FALSE), file = out_con, sep = "\n")
              cat("\n", file = out_con)
              unlink(t_file)
            }
          },
          "faa" = stream_fasta_export(pool, phage_ids, seq_type = "aa", output_file = file),
          "fna" = stream_fasta_export(pool, phage_ids, seq_type = "nt", output_file = file),
          "xlsx" = {
            phages_df <- query_phage_catalog(pool)
            features_list <- lapply(phage_ids, function(p) query_features_drilldown(pool, p))
            all_features <- do.call(rbind, features_list)
            export_excel_sheets(list(Phages = phages_df, Features = all_features), output_file = file)
          },
          "csv" = {
            features_list <- lapply(phage_ids, function(p) query_features_drilldown(pool, p))
            all_features <- do.call(rbind, features_list)
            utils::write.csv(all_features, file = file, row.names = FALSE)
          }
        )
      }
    )
  })
}
