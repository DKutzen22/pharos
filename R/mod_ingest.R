#' Data Ingestion Shiny Module UI
#'
#' @param id Module namespace id.
#' @export
mod_ingest_ui <- function(id) {
  ns <- shiny::NS(id)

  shiny::tags$div(
    class = "ingest-page-wrapper",

    # Hero Banner
    shiny::div(
      class = "page-hero-card d-flex justify-content-between align-items-center flex-wrap gap-3",
      shiny::div(
        shiny::h2(class = "hero-title", shiny::icon("cloud-arrow-up", class = "me-2 text-primary"), "Data Ingestion Pipeline"),
        shiny::p(class = "hero-subtitle", "Import raw GenBank files, multi-isolate PHANTOM Snakemake pipelines, or live NCBI Entrez records.")
      )
    ),

    # Pipeline Card Tabs
    bslib::card(
      class = "mb-4",
      bslib::card_header(
        shiny::div(
          class = "card-header-title",
          shiny::icon("layer-group", class = "text-primary"),
          shiny::tags$span("Ingestion Sources & Channels")
        )
      ),
      bslib::card_body(
        bslib::navset_card_tab(
          title = NULL,
          bslib::nav_panel(
            title = "Local GenBank (.gbk)",
            shiny::div(
              class = "p-3",
              shiny::p(class = "text-muted mb-3", "Upload an annotated GenBank or GBFF file from your local workstation. The parser will extract locus tags, coordinates, translations, and sliding GC statistics."),
              shiny::fileInput(
                ns("gbk_file"),
                "Select GenBank / GBFF File",
                accept = c(".gbk", ".gbff", ".gb"),
                width = "100%"
              ),
              shiny::div(
                class = "mt-3",
                shiny::actionButton(
                  ns("btn_upload_gbk"),
                  "Ingest GenBank File",
                  icon = shiny::icon("upload"),
                  class = "btn-primary"
                )
              )
            )
          ),
          bslib::nav_panel(
            title = "PHANTOM Run Directory",
            shiny::div(
              class = "p-3",
              shiny::p(class = "text-muted mb-3", "Import an entire PHANTOM Snakemake execution output directory. Supports single-isolate directories or full batch multi-isolate run outputs."),
              shiny::textInput(
                ns("phantom_dir"),
                "PHANTOM Pipeline Output Directory Path",
                placeholder = "e.g. data/runs/sample_isolate_01 or /path/to/phantom/Output",
                width = "100%"
              ),
              shiny::div(
                class = "mt-3",
                shiny::actionButton(
                  ns("btn_import_phantom"),
                  "Import Pipeline Annotations",
                  icon = shiny::icon("diagram-project"),
                  class = "btn-primary"
                )
              )
            )
          ),
          bslib::nav_panel(
            title = "NCBI Entrez Query",
            shiny::div(
              class = "p-3",
              shiny::p(class = "text-muted mb-3", "Directly fetch and ingest published phage genomes from NCBI GenBank via Entrez with automated exponential backoff retry."),
              bslib::layout_columns(
                col_widths = c(6, 6),
                shiny::textInput(
                  ns("ncbi_acc"),
                  "NCBI Accession / GI",
                  placeholder = "e.g. NC_001416.1 or OL539454",
                  width = "100%"
                ),
                shiny::passwordInput(
                  ns("ncbi_key"),
                  "Optional NCBI API Key",
                  placeholder = "Leave blank to use NCBI_API_KEY env var",
                  width = "100%"
                )
              ),
              shiny::div(
                class = "mt-3",
                shiny::actionButton(
                  ns("btn_fetch_ncbi"),
                  "Fetch & Ingest from NCBI",
                  icon = shiny::icon("cloud-arrow-down"),
                  class = "btn-success"
                )
              )
            )
          )
        ),
        shiny::uiOutput(ns("ingest_status"))
      )
    )
  )
}

#' Data Ingestion Shiny Module Server
#'
#' @param id Module namespace id.
#' @param pool SQLite database pool.
#' @return A reactive value invalidation trigger for sibling modules.
#' @export
mod_ingest_server <- function(id, pool) {
  shiny::moduleServer(id, function(input, output, session) {
    refresh_trigger <- shiny::reactiveVal(0)
    status_msg <- shiny::reactiveVal(NULL)

    shiny::observeEvent(input$btn_upload_gbk, {
      shiny::req(input$gbk_file)
      shiny::withProgress(message = "Parsing GenBank record...", {
        tryCatch({
          parsed <- parse_genbank_record(input$gbk_file$datapath, source_type = "genbank")
          db_insert_phage_transaction(
            pool = pool,
            phage_df = parsed$phage,
            features_df = parsed$features,
            annotations_df = parsed$annotations,
            gc_tracks_df = parsed$gc_tracks
          )
          status_msg(list(
            type = "success",
            text = paste0("Successfully ingested isolate: ", parsed$phage$phage_id[1], " with ", nrow(parsed$features), " annotated features.")
          ))
          refresh_trigger(refresh_trigger() + 1)
        }, error = function(e) {
          status_msg(list(type = "danger", text = paste0("Ingestion failed: ", e$message)))
        })
      })
    })

    shiny::observeEvent(input$btn_import_phantom, {
      shiny::req(input$phantom_dir)
      shiny::withProgress(message = "Importing PHANTOM Snakemake run...", {
        tryCatch({
          parsed <- ingest_phantom_dir(input$phantom_dir)
          db_insert_phage_transaction(
            pool = pool,
            phage_df = parsed$phages,
            features_df = parsed$features,
            annotations_df = parsed$annotations,
            safety_flags_df = parsed$safety_flags,
            gc_tracks_df = parsed$gc_tracks,
            phantom_run_df = parsed$phantom_run
          )
          status_msg(list(
            type = "success",
            text = sprintf("Ingested PHANTOM run '%s': %d features, %d safety flags.",
                           parsed$phantom_run$run_name[1],
                           nrow(parsed$features),
                           nrow(parsed$safety_flags))
          ))
          refresh_trigger(refresh_trigger() + 1)
        }, error = function(e) {
          status_msg(list(type = "danger", text = paste0("PHANTOM import failed: ", e$message)))
        })
      })
    })

    shiny::observeEvent(input$btn_fetch_ncbi, {
      shiny::req(input$ncbi_acc)
      shiny::withProgress(message = "Fetching from NCBI Entrez with retry wrapper...", {
        tryCatch({
          raw_gbk <- fetch_ncbi_genbank(input$ncbi_acc, api_key = input$ncbi_key)
          tmp_file <- tempfile(fileext = ".gbk")
          writeLines(raw_gbk, tmp_file)
          parsed <- parse_genbank_record(tmp_file, source_type = "ncbi_entrez")
          unlink(tmp_file)

          parsed$phage$accession <- trimws(input$ncbi_acc)

          db_insert_phage_transaction(
            pool = pool,
            phage_df = parsed$phage,
            features_df = parsed$features,
            annotations_df = parsed$annotations,
            gc_tracks_df = parsed$gc_tracks
          )
          status_msg(list(
            type = "success",
            text = paste0("Ingested NCBI record: ", input$ncbi_acc, " with ", nrow(parsed$features), " annotated features.")
          ))
          refresh_trigger(refresh_trigger() + 1)
        }, error = function(e) {
          status_msg(list(type = "danger", text = paste0("NCBI fetch error: ", e$message)))
        })
      })
    })

    output$ingest_status <- shiny::renderUI({
      msg <- status_msg()
      if (is.null(msg)) return(NULL)
      icon_name <- if (msg$type == "success") "circle-check" else "circle-exclamation"
      shiny::tags$div(
        class = paste0("alert alert-", msg$type, " mt-3 d-flex align-items-center gap-2"),
        shiny::icon(icon_name),
        shiny::tags$span(msg$text)
      )
    })

    return(refresh_trigger)
  })
}
