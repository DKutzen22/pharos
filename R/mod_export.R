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
        shiny::h2(class = "hero-title", "Export Genomes & Annotations"),
        shiny::p(class = "hero-subtitle", "Stream genomic FASTA sequences, multi-sheet Excel reports, and normalized tabular features directly from SQLite.")
      )
    ),

    bslib::card(
      class = "mb-4 border shadow-none",
      bslib::card_header(
        shiny::div(
          class = "card-header-title",
          shiny::tags$span("Export Options")
        )
      ),
      bslib::card_body(
        shiny::p(class = "text-muted mb-4", "FASTA sequence files are streamed in memory-safe chunks directly from disk to prevent large allocations on the server."),
        bslib::layout_columns(
          col_widths = c(6, 6),
          shiny::div(
            class = "p-3 border rounded-3 bg-white mb-3",
            shiny::tags$h6(class = "fw-bold text-main mb-3", "File Format"),
            shiny::radioButtons(
              ns("export_format"),
              label = NULL,
              choices = c(
                "Standard GenBank (.gbk) - Hierarchical Annotations" = "gbk",
                "GFF3 Features (.gff) - Hierarchical Features" = "gff",
                "Amino Acid FASTA (.faa) - Translated CDS" = "faa",
                "Nucleotide FASTA (.fna) - Whole Genome / CDS" = "fna",
                "Tabular Excel (.xlsx) - Phages & Features Sheets" = "xlsx",
                "Normalized Features (.csv) - Flat Tabular Data" = "csv",
                "Consensus Annotations (.tsv) - Resolved Multi-Tool Calls" = "consensus_tsv"
              )
            )
          ),
          shiny::div(
            class = "p-3 border rounded-3 bg-white mb-3",
            shiny::tags$h6(class = "fw-bold text-main mb-3", "Export Scope"),
            shiny::radioButtons(
              ns("export_scope"),
              label = NULL,
              choices = c(
                "Active Isolate Only" = "selected",
                "Selected Isolates" = "custom",
                "All Isolates in Database" = "all"
              )
            ),
            shiny::conditionalPanel(
              condition = sprintf("input['%s'] === 'custom'", ns("export_scope")),
              shiny::selectizeInput(
                ns("selected_phages_picker"),
                "Choose Isolates",
                choices = NULL,
                multiple = TRUE,
                options = list(plugins = list("remove_button"), placeholder = "Select one or more phages...")
              )
            )
          )
        ),
        shiny::div(
          class = "p-3 border rounded-3 bg-white mb-3",
          shiny::tags$h6(class = "fw-bold text-main mb-2", "Protein / Feature Filters (FASTA & Tabular)"),
          shiny::p(class = "text-muted fs-8 mb-3", "Optional filters to export a specific protein group (e.g., all terminases or head/packaging proteins) across the selected phages into a single file."),
          bslib::layout_columns(
            col_widths = c(4, 4, 4),
            shiny::selectizeInput(
              ns("filter_phrog_category"),
              "PHROG Category",
              choices = NULL,
              multiple = TRUE,
              options = list(plugins = list("remove_button"), placeholder = "All categories")
            ),
            shiny::textInput(
              ns("filter_phrog_id"),
              "PHROG ID(s)",
              placeholder = "e.g. phrog_1, phrog_254"
            ),
            shiny::textInput(
              ns("filter_product_query"),
              "Product Keyword",
              placeholder = "e.g. terminase, capsid, holin"
            )
          )
        ),
        shiny::div(
          class = "mt-3 d-flex align-items-center gap-3",
          shiny::downloadButton(
            ns("btn_download"),
            "Download Files",
            class = "btn-primary btn-lg"
          )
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
    shiny::observe({
      phages <- tryCatch(query_phage_catalog(pool)$phage_id, error = function(e) character(0))
      shiny::updateSelectizeInput(session, "selected_phages_picker", choices = phages, server = FALSE)

      cats <- tryCatch(names(get_phrog_color_map()), error = function(e) character(0))
      shiny::updateSelectizeInput(session, "filter_phrog_category", choices = cats, server = FALSE)
    })

    output$btn_download <- shiny::downloadHandler(
      filename = function() {
        ext <- switch(input$export_format,
          "gbk" = "gbk",
          "gff" = "gff",
          "faa" = "faa",
          "fna" = "fna",
          "xlsx" = "xlsx",
          "csv" = "csv",
          "consensus_tsv" = "tsv"
        )
        paste0("pharos_export_", format(Sys.time(), "%Y%m%d_%H%M%S"), ".", ext)
      },
      content = function(file) {
        phage_ids <- if (input$export_scope == "selected") {
          p_id <- selected_phage_id()
          if (is.null(p_id)) character(0) else p_id
        } else if (input$export_scope == "custom") {
          sel <- input$selected_phages_picker
          if (is.null(sel)) character(0) else sel
        } else {
          query_phage_catalog(pool)$phage_id
        }

        if (length(phage_ids) == 0) {
          writeLines("No phages selected for export.", file)
          return()
        }

        cat_filter <- input$filter_phrog_category
        raw_pid <- if (!is.null(input$filter_phrog_id)) trimws(as.character(input$filter_phrog_id)) else ""
        pid_filter <- if (nzchar(raw_pid)) trimws(strsplit(raw_pid, ",")[[1]]) else character(0)
        prod_filter <- if (!is.null(input$filter_product_query)) trimws(as.character(input$filter_product_query)) else ""

        filter_features_df <- function(df) {
          if (is.null(df) || nrow(df) == 0) return(df)
          if (!is.null(cat_filter) && length(cat_filter) > 0) {
            cats_l <- tolower(trimws(cat_filter))
            f_cats <- tolower(trimws(ifelse(is.na(df$phrog_category), "unknown function", df$phrog_category)))
            df <- df[f_cats %in% cats_l, , drop = FALSE]
          }
          if (length(pid_filter) > 0 && nrow(df) > 0) {
            pids_l <- tolower(pid_filter[nzchar(pid_filter)])
            f_pids <- tolower(trimws(ifelse(is.na(df$phrog_id), "", df$phrog_id)))
            df <- df[f_pids %in% pids_l, , drop = FALSE]
          }
          if (nzchar(prod_filter) && nrow(df) > 0) {
            f_prods <- tolower(ifelse(is.na(df$product), "", df$product))
            df <- df[grepl(tolower(prod_filter), f_prods, fixed = TRUE), , drop = FALSE]
          }
          df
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
          "faa" = stream_fasta_export(
            pool, phage_ids, seq_type = "aa", output_file = file,
            phrog_category = cat_filter, phrog_id = pid_filter, product_query = prod_filter
          ),
          "fna" = stream_fasta_export(
            pool, phage_ids, seq_type = "nt", output_file = file,
            phrog_category = cat_filter, phrog_id = pid_filter, product_query = prod_filter
          ),
          "xlsx" = {
            phages_df <- query_phage_catalog(pool)
            phages_df <- phages_df[phages_df$phage_id %in% phage_ids, , drop = FALSE]
            features_list <- lapply(phage_ids, function(p) query_features_drilldown(pool, p))
            all_features <- filter_features_df(do.call(rbind, features_list))
            export_excel_sheets(list(Phages = phages_df, Features = all_features), output_file = file)
          },
          "csv" = {
            features_list <- lapply(phage_ids, function(p) query_features_drilldown(pool, p))
            all_features <- filter_features_df(do.call(rbind, features_list))
            utils::write.csv(all_features, file = file, row.names = FALSE)
          },
          "consensus_tsv" = {
            cons_list <- lapply(phage_ids, function(p) {
              ev <- query_cds_evidence(pool, p)
              if (nrow(ev) == 0) return(data.frame())
              cur <- query_cds_curations(pool, p)
              resolve_cds_consensus(ev, cur)
            })
            cons_df <- do.call(rbind, cons_list)
            if (is.null(cons_df) || nrow(cons_df) == 0) {
              writeLines("No cds_evidence rows found for selected phages.", file)
            } else {
              export_consensus_tsv(cons_df, output_file = file)
            }
          }
        )
      }
    )
  })
}
