#' Phage Catalog, Features Browser & Dedicated Protein Inspector Shiny Module UI
#'
#' @description
#' Implements a 3-stage page workflow:
#' Catalog -> Features View -> Protein Inspector
#'
#' @param id Module namespace id.
#' @export
mod_browser_ui <- function(id) {
  ns <- shiny::NS(id)

  shiny::tags$div(
    class = "pharos-browser-root",
    if (requireNamespace("shiny.gosling", quietly = TRUE)) shiny.gosling::use_gosling(),
    bslib::navset_hidden(
      id = ns("browser_tabs"),

    # =========================================================================
    # PAGE 1: Phage Catalog View (Large & Searchable)
    # =========================================================================
    bslib::nav_panel_hidden(
      value = "catalog_view",
      shiny::tags$div(
        class = "catalog-page-wrapper",

        # Hero Banner
        shiny::div(
          class = "page-hero-card d-flex justify-content-between align-items-center flex-wrap gap-3",
          shiny::div(
            shiny::h2(class = "hero-title", "Phage Catalog"),
            shiny::p(class = "hero-subtitle", "Search, filter, and inspect curated phage isolates, genomic features, and biosafety alerts.")
          ),
          shiny::div(
            class = "d-flex gap-2 flex-wrap",
            shiny::actionButton(
              ns("btn_catalog_jump_to_viz"),
              "View in Genome Map",
              class = "btn btn-outline-primary",
              icon = shiny::icon("project-diagram")
            ),
            shiny::actionButton(
              ns("btn_open_drilldown"),
              "View Features Table",
              class = "btn-primary",
              icon = shiny::icon("table")
            )
          )
        ),

        # Search & Filters Card
        bslib::card(
          class = "mb-4 filter-card",
          fill = FALSE,
          bslib::card_header(
            shiny::div(
              class = "card-header-title",
              shiny::tags$span("Filter Isolates")
            )
          ),
          bslib::card_body(
            fillable = FALSE,
            style = "overflow: visible !important;",
            bslib::layout_columns(
              col_widths = c(4, 3, 3, 2),
              shiny::textInput(
                ns("search_query"),
                "Search Isolates",
                placeholder = "e.g. Lambda, MN013077, Myoviridae..."
              ),
              shiny::selectizeInput(
                ns("source_filter"),
                "Source",
                choices = c(
                  "All Sources" = "all",
                  "PHANTOM Snakemake" = "phantom",
                  "NCBI Entrez" = "ncbi_entrez",
                  "GenBank Upload" = "genbank"
                ),
                selected = "all",
                options = list(
                  dropdownParent = "body"
                )
              ),
              shiny::sliderInput(
                ns("length_range"),
                "Genome Length (bp)",
                min = 0,
                max = 350000,
                value = c(0, 350000),
                step = 5000
              ),
              shiny::div(
                class = "d-flex flex-column justify-content-end h-100 pb-3",
                shiny::actionButton(
                  ns("reset_filters"),
                  "Reset Filters",
                  class = "btn-outline-secondary w-100"
                )
              )
            )
          )
        ),

        bslib::card(
          class = "mb-4 border shadow-none",
          bslib::card_header(
            class = "bg-subtle border-bottom py-2",
            shiny::div(
              class = "d-flex justify-content-between align-items-center w-100",
              shiny::div(
                class = "card-header-title",
                shiny::tags$span("Isolate Repository"),
                shiny::tags$small(class = "text-muted ms-2 fw-normal", "(Select an isolate to view features)")
              ),
              shiny::uiOutput(ns("catalog_row_counter"))
            )
          ),
          bslib::card_body(
            class = "p-0",
            shiny::tags$div(
              class = "w-100",
              shinycssloaders::withSpinner(
                DT::dataTableOutput(ns("phages_table")),
                type = 4,
                color = "#0284c7"
              )
            )
          )
        )
      )
    ),

    # =========================================================================
    # PAGE 2: Dedicated Features & Annotations Drill-Down Page
    # =========================================================================
    bslib::nav_panel_hidden(
      value = "features_view",
      shiny::tags$div(
        class = "features-page-wrapper",

        # Header Navigation Banner
        bslib::card(
          class = "mb-4",
          bslib::card_body(
            shiny::div(
              class = "d-flex justify-content-between align-items-center flex-wrap gap-3",
              shiny::div(
                class = "d-flex align-items-center gap-3 flex-wrap",
                shiny::actionButton(
                  ns("btn_back_to_catalog"),
                  "Back to Catalog",
                  class = "btn-outline-secondary",
                  icon = shiny::icon("arrow-left")
                ),
                shiny::uiOutput(ns("phage_detail_header"))
              ),
              shiny::div(
                class = "d-flex gap-2 flex-wrap",
                shiny::actionButton(
                  ns("btn_jump_to_viz"),
                  "View in Genome Map",
                  class = "btn-outline-primary",
                  icon = shiny::icon("project-diagram")
                ),
                shiny::actionButton(
                  ns("btn_inspect_selected_protein"),
                  "Inspect Feature",
                  class = "btn btn-primary",
                  icon = shiny::icon("microscope")
                )
              )
            )
          )
        ),

        # Features Filters Card
        bslib::card(
          class = "mb-4 filter-card",
          fill = FALSE,
          bslib::card_header(
            shiny::div(
              class = "card-header-title",
              shiny::tags$span("Filter Features")
            )
          ),
          bslib::card_body(
            fillable = FALSE,
            style = "overflow: visible !important;",
            bslib::layout_columns(
              col_widths = c(4, 4, 2, 2),
              shiny::textInput(
                ns("feat_search"),
                "Search Gene or Product",
                placeholder = "e.g. terminase, portal, tail..."
              ),
              shiny::selectizeInput(
                ns("phrog_cat_filter"),
                "Functional Category (PHROG)",
                choices = c(
                  "All Categories" = "all",
                  "connector",
                  "DNA, RNA metabolism" = "DNA, RNA and nucleotide metabolism",
                  "head and packaging",
                  "integration and excision",
                  "lysis",
                  "tail",
                  "transcription regulation",
                  "unknown function"
                ),
                selected = "all",
                multiple = TRUE,
                options = list(dropdownParent = "body")
              ),
              shiny::selectizeInput(
                ns("feat_type_filter"),
                "Feature Type",
                choices = c("All Types" = "all", "CDS" = "CDS", "tRNA" = "tRNA", "CRISPR" = "CRISPR"),
                options = list(dropdownParent = "body")
              ),
              shiny::selectizeInput(
                ns("safety_filter"),
                "Biosafety Flags",
                choices = c("All Features" = "all", "Only Flagged" = "flagged"),
                options = list(dropdownParent = "body")
              )
            )
          )
        ),

        mod_consensus_controls_ui(ns("consensus_ctrl")),

        # Full-Width Features & Annotations Table
        bslib::card(
          class = "mb-4 border shadow-none",
          bslib::card_header(
            class = "bg-subtle border-bottom py-2",
            shiny::div(
              class = "d-flex justify-content-between align-items-center w-100 flex-wrap gap-2",
              shiny::div(
                class = "card-header-title",
                shiny::tags$span("Genomic Features & Annotations"),
                shiny::tags$small(class = "text-muted ms-2 fw-normal", "(Select a row to inspect annotations and sequence)")
              ),
              shiny::div(
                class = "d-flex align-items-center gap-2 flex-wrap",
                shiny::div(
                  class = "d-inline-block",
                  style = "width: auto; min-width: 225px;",
                  shiny::selectInput(
                    ns("triage_filter"),
                    label = NULL,
                    choices = c(
                      "Triage: All Features" = "all",
                      "Triage: Any Flag" = "flagged",
                      "Triage: Uncurated" = "uncurated",
                      "Triage: Curated" = "curated",
                      "Triage: Disagreements" = "disagree",
                      "Triage: Hypothetical" = "hypothetical"
                    ),
                    selected = "all",
                    selectize = FALSE,
                    width = "auto"
                  )
                ),
                shiny::actionButton(
                  ns("btn_add_custom_gene"),
                  "Add Custom Gene",
                  class = "btn btn-sm btn-outline-primary",
                  icon = shiny::icon("plus")
                ),
                shiny::uiOutput(ns("features_row_counter"))
              )
            )
          ),
          bslib::card_body(
            class = "p-0",
            shiny::tags$div(
              class = "w-100",
              shinycssloaders::withSpinner(
                DT::dataTableOutput(ns("features_table")),
                type = 4,
                color = "#0284c7"
              )
            )
          )
        ),

        # Quick Feature Sequence Box
        shinycssloaders::withSpinner(
          shiny::uiOutput(ns("feature_seq_viewer")),
          type = 4,
          color = "#0284c7"
        )
      )
    ),

    # =========================================================================
    # PAGE 3: Dedicated Full-Page Protein Inspector View
    # =========================================================================
    bslib::nav_panel_hidden(
      value = "protein_inspector_view",
      shiny::tags$div(
        class = "protein-inspector-page-wrapper",

        # Top Navigation & Header Card
        bslib::card(
          class = "mb-4",
          bslib::card_body(
            shiny::div(
              class = "d-flex justify-content-between align-items-center flex-wrap gap-3",
              shiny::div(
                class = "d-flex align-items-center gap-2 flex-wrap",
                shiny::actionButton(
                  ns("btn_inspector_back_to_features"),
                  "Back to Features",
                  class = "btn-outline-secondary",
                  icon = shiny::icon("arrow-left")
                ),
                shiny::actionButton(
                  ns("btn_inspector_back_to_catalog"),
                  "Back to Catalog",
                  class = "btn-outline-secondary",
                  icon = shiny::icon("th-list")
                )
              ),
              shiny::div(
                class = "d-flex gap-2 flex-wrap",
                shiny::actionButton(
                  ns("btn_inspector_jump_to_viz"),
                  "View in Genome Map",
                  class = "btn-outline-primary",
                  icon = shiny::icon("project-diagram")
                )
              )
            ),
            shiny::tags$hr(class = "my-3 text-muted"),
            # Dynamic Protein Header Banner
            shiny::uiOutput(ns("protein_inspector_header"))
          )
        ),

        # Inspector Body (Coordinates strip, Safety banner, Navset tabs)
        shinycssloaders::withSpinner(
          shiny::uiOutput(ns("protein_inspector_body")),
          type = 4,
          color = "#0284c7"
        )
      )
    )
    )
  )
}

#' Phage Catalog, Features Browser & Dedicated Protein Inspector Shiny Module Server
#'
#' @param id Module namespace id.
#' @param pool SQLite database pool.
#' @param refresh_trigger Reactive trigger for invalidating catalog data.
#' @param selected_phage_id_init Optional initial phage ID to select.
#' @param selected_locus_tag_init Optional initial locus tag to select.
#' @param pipeline_prep Optional reactiveVal for passing pre-populated FASTA data to Import & Pipelines.
#' @return Reactive list with selected_phage_id, features_data, selected_locus_tag,
#'   nav_trigger (event reactive for tab jumps: list(action, target, phage_id, locus_tag)),
#'   and navigate_to (function to switch internal views or focus locus).
#' @export
mod_browser_server <- function(id, pool, refresh_trigger = NULL,
                               selected_phage_id_init = NULL,
                               selected_locus_tag_init = NULL,
                               pipeline_prep = NULL) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns

    # Navigation trigger to notify root server of navbar changes
    nav_to_navbar <- shiny::reactiveVal(NULL)

    # Helper to jump navbar via root_session if available or reactive trigger
    jump_master_nav <- function(tab_name, locus = NULL) {
      root_session <- session$userData$root_session
      if (!is.null(root_session)) {
        tryCatch(
          bslib::nav_select("navbar_id", selected = tab_name, session = root_session),
          error = function(e) NULL
        )
      } else if (!is.null(session$parent)) {
        tryCatch(
          bslib::nav_select("navbar_id", selected = tab_name, session = session$parent),
          error = function(e) NULL
        )
      }
      # Also set reactiveVal so server.R can react cleanly
      nav_to_navbar(list(tab = tab_name, locus = locus, time = Sys.time()))
    }

    # Selected locus reactive
    current_selected_locus <- shiny::reactiveVal(
      if (!is.null(selected_locus_tag_init) && nzchar(selected_locus_tag_init)) selected_locus_tag_init else NULL
    )

    # Curation trigger for refreshing features & catalog metadata
    curation_trigger <- shiny::reactiveVal(0)
    phage_id_override <- shiny::reactiveVal(NULL)

    # 1. Catalog Data Reactive
    catalog_data <- shiny::reactive({
      if (!is.null(refresh_trigger)) refresh_trigger()
      curation_trigger()

      min_len <- if (is.null(input$length_range)) 0 else input$length_range[1]
      max_len <- if (is.null(input$length_range)) 350000 else input$length_range[2]
      q <- if (is.null(input$search_query)) "" else input$search_query
      src <- if (is.null(input$source_filter)) "all" else input$source_filter

      query_phage_catalog(
        pool = pool,
        min_length = min_len,
        max_length = max_len,
        search_term = q,
        source_type = src
      )
    })

    # Reset Filters
    shiny::observeEvent(input$reset_filters, {
      shiny::updateTextInput(session, "search_query", value = "")
      shiny::updateSelectizeInput(session, "source_filter", selected = "all")
      shiny::updateSliderInput(session, "length_range", value = c(0, 350000))
    })

    output$catalog_row_counter <- shiny::renderUI({
      df <- catalog_data()
      shiny::tags$span(class = "badge badge-soft-primary", sprintf("%d isolates found", nrow(df)))
    })

    # 3. Large Searchable DT Catalog Table
    output$phages_table <- DT::renderDataTable({
      df <- catalog_data()
      if (is.null(df) || nrow(df) == 0) {
        empty_df <- data.frame(
          `Phage ID` = character(0),
          Accession = character(0),
          Organism = character(0),
          Host = character(0),
          `Length (bp)` = character(0),
          `GC Content` = character(0),
          Topology = character(0),
          Source = character(0),
          `Features` = character(0),
          `Flags` = character(0),
          check.names = FALSE,
          stringsAsFactors = FALSE
        )
        return(DT::datatable(
          empty_df,
          rownames = FALSE,
          options = list(
            dom = "t",
            language = list(
              emptyTable = as.character(ui_empty_state(
                title = "No Phages Found",
                description = "No phage isolates match your current search filters or the database is currently unpopulated.",
                icon_name = "database"
              ))
            )
          )
        ))
      }

      host_col <- if ("host" %in% colnames(df)) {
        ifelse(is.na(df$host) | !nzchar(trimws(df$host)), "-", paste0("<span class='text-main fst-italic'>", df$host, "</span>"))
      } else {
        rep("-", nrow(df))
      }

      display_df <- data.frame(
        `Phage ID` = paste0("<code class='text-primary fw-semibold font-monospace'>", df$phage_id, "</code>"),
        Accession = ifelse(is.na(df$accession) | df$accession == "", "-", paste0("<span class='font-monospace text-secondary'>", df$accession, "</span>")),
        Organism = df$organism,
        Host = host_col,
        `Length (bp)` = paste0("<span class='tabular-nums font-monospace'>", format(df$length_bp, big.mark = ","), "</span>"),
        `GC Content` = paste0("<span class='tabular-nums font-monospace'>", sprintf("%.1f%%", df$gc_content * 100), "</span>"),
        Topology = df$topology,
        Source = switch_source_label(df$source_type),
        `Features` = paste0("<span class='tabular-nums font-monospace'>", format(df$total_features, big.mark = ","), "</span>"),
        `Flags` = format_safety_badge(df$total_safety_flags),
        check.names = FALSE,
        stringsAsFactors = FALSE
      )

      DT::datatable(
        display_df,
        selection = list(mode = "single", selected = 1),
        escape = FALSE,
        options = list(
          pageLength = 15,
          lengthMenu = c(10, 15, 25, 50, 100),
          dom = "<'row mb-2'<'col-sm-12'l>>rt<'row mt-3'<'col-sm-6'i><'col-sm-6 text-end'p>>",
          scrollX = TRUE,
          columnDefs = list(
            list(className = "dt-center", targets = c(1, 4, 5, 6, 7, 8, 9))
          )
        ),
        rownames = FALSE
      )
    })

    # Selected Phage Tracking
    shiny::observeEvent(input$phages_table_rows_selected, {
      phage_id_override(NULL)
    }, ignoreInit = TRUE)

    selected_phage_id <- shiny::reactive({
      ov <- phage_id_override()
      s <- input$phages_table_rows_selected
      df <- catalog_data()
      if (!is.null(ov) && nzchar(ov) && nrow(df) > 0 && ov %in% df$phage_id) {
        ov
      } else if (length(s) > 0 && nrow(df) >= s) {
        df$phage_id[s]
      } else if (!is.null(selected_phage_id_init) && is.character(selected_phage_id_init) && nzchar(selected_phage_id_init) && nrow(df) > 0 && selected_phage_id_init %in% df$phage_id) {
        selected_phage_id_init
      } else if (nrow(df) > 0) {
        df$phage_id[1]
      } else {
        NULL
      }
    })

    # =========================================================================
    # Navigation Handlers between Catalog, Features View, & Protein Inspector
    # =========================================================================

    # Clicking row in phages_table or "Open Features Drill-Down" switches to features_view
    shiny::observeEvent(input$btn_open_drilldown, {
      p_id <- selected_phage_id()
      if (is.null(p_id) || !nzchar(p_id)) {
        shiny::showNotification("Please select an isolate from the catalog first.", type = "warning", session = session)
        return()
      }
      bslib::nav_select("browser_tabs", selected = "features_view", session = session)
    })

    # From catalog: explore in visualizer button
    shiny::observeEvent(input$btn_catalog_jump_to_viz, {
      p_id <- selected_phage_id()
      if (is.null(p_id) || !nzchar(p_id)) {
        shiny::showNotification("Please select an isolate from the catalog first.", type = "warning", session = session)
        return()
      }
      jump_master_nav("Genome Map")
    })

    # Back to Catalog from Features
    shiny::observeEvent(input$btn_back_to_catalog, {
      bslib::nav_select("browser_tabs", selected = "catalog_view", session = session)
    })

    # Explore in Genome Visualizer from Features
    shiny::observeEvent(input$btn_jump_to_viz, {
      loc <- current_selected_locus()
      if (is.null(loc) || !nzchar(loc)) {
        s <- input$features_table_rows_selected
        df <- features_filtered()
        if (length(s) > 0 && nrow(df) >= s) {
          loc <- df$locus_tag[s]
          current_selected_locus(loc)
        } else if (nrow(df) > 0) {
          loc <- df$locus_tag[1]
          current_selected_locus(loc)
        }
      }
      jump_master_nav("Genome Map", locus = loc)
    })

    # Inspect Protein / CDS button from Features View
    shiny::observeEvent(input$btn_inspect_selected_protein, {
      s <- input$features_table_rows_selected
      df <- features_filtered()
      if (length(s) > 0 && nrow(df) >= s) {
        current_selected_locus(df$locus_tag[s])
      } else if (is.null(current_selected_locus()) && nrow(df) > 0) {
        current_selected_locus(df$locus_tag[1])
      }

      cur_loc <- current_selected_locus()
      if (is.null(cur_loc) || !nzchar(cur_loc)) {
        shiny::showNotification("Please select a feature or CDS from the table first.", type = "warning", session = session)
        return()
      }
      bslib::nav_select("browser_tabs", selected = "protein_inspector_view", session = session)
    })

    # Quick inspection button in feature sequence viewer box
    shiny::observeEvent(input$btn_inspect_from_seqbox, {
      s <- input$features_table_rows_selected
      df <- features_filtered()
      if (length(s) > 0 && nrow(df) >= s) {
        current_selected_locus(df$locus_tag[s])
      } else if (is.null(current_selected_locus()) && nrow(df) > 0) {
        current_selected_locus(df$locus_tag[1])
      }

      cur_loc <- current_selected_locus()
      if (is.null(cur_loc) || !nzchar(cur_loc)) {
        shiny::showNotification("Please select a feature or CDS from the table first.", type = "warning", session = session)
        return()
      }
      bslib::nav_select("browser_tabs", selected = "protein_inspector_view", session = session)
    })

    # Double-click or cell click on features table can directly inspect protein
    shiny::observeEvent(input$features_table_cell_clicked, {
      cell <- input$features_table_cell_clicked
      if (!is.null(cell) && !is.null(cell$row) && cell$row > 0) {
        df <- features_filtered()
        if (nrow(df) >= cell$row) {
          current_selected_locus(df$locus_tag[cell$row])
        }
      }
    })

    # Protein Inspector: Back to Features
    shiny::observeEvent(input$btn_inspector_back_to_features, {
      bslib::nav_select("browser_tabs", selected = "features_view", session = session)
    })

    # Protein Inspector: Back to Catalog
    shiny::observeEvent(input$btn_inspector_back_to_catalog, {
      bslib::nav_select("browser_tabs", selected = "catalog_view", session = session)
    })

    # Protein Inspector: View in Genome Tracks
    shiny::observeEvent(input$btn_inspector_jump_to_viz, {
      loc <- current_selected_locus()
      jump_master_nav("Genome Map", locus = loc)
    })

    # 5. Phage Detail Banner
    output$phage_detail_header <- shiny::renderUI({
      p_id <- selected_phage_id()
      shiny::req(p_id)
      df <- catalog_data()
      phage_row <- df[df$phage_id == p_id, ]
      if (nrow(phage_row) == 0) return(NULL)

      src_lower <- tolower(if (is.na(phage_row$source_type[1])) "" else as.character(phage_row$source_type[1]))
      can_run_phantom <- src_lower != "phantom"
      can_edit_meta <- !(src_lower %in% c("ncbi", "ncbi_entrez"))

      host_str <- if ("host" %in% colnames(phage_row) && !is.na(phage_row$host[1]) && nzchar(trimws(phage_row$host[1]))) {
        trimws(phage_row$host[1])
      } else NULL

      shiny::tags$div(
        shiny::tags$h4(
          class = "mb-1 text-primary fw-bold d-flex align-items-center gap-2 flex-wrap",
          phage_row$phage_id,
          shiny::tags$span(class = "text-muted fs-6 fw-normal ms-2", phage_row$organism)
        ),
        shiny::tags$div(
          class = "d-flex gap-2 flex-wrap align-items-center mt-1",
          shiny::tags$span(class = "badge badge-soft-neutral", paste("Length:", format(phage_row$length_bp, big.mark = ","), "bp")),
          shiny::tags$span(class = "badge badge-soft-neutral", paste("GC:", sprintf("%.1f%%", phage_row$gc_content * 100))),
          shiny::tags$span(class = "badge badge-soft-neutral", paste("Topology:", phage_row$topology)),
          if (!is.null(host_str)) {
            shiny::tags$span(class = "badge badge-soft-neutral", paste("Host:", host_str))
          },
          shiny::tags$span(class = "badge badge-soft-info", paste("Source:", phage_row$source_type)),
          shiny::tags$span(class = "badge badge-soft-primary", paste(phage_row$total_features, "CDS/Features")),
          if (phage_row$total_safety_flags > 0) {
            shiny::tags$span(class = "badge badge-soft-danger", paste(phage_row$total_safety_flags, "Safety Flags"))
          },
          if (can_run_phantom) {
            shiny::actionButton(
              session$ns("btn_run_phantom"),
              "Run PHANTOM",
              class = "btn btn-xs btn-outline-primary ms-2",
              icon = shiny::icon("play-circle")
            )
          },
          shiny::actionButton(
            session$ns("btn_edit_phage_meta"),
            if (can_edit_meta) "Edit Metadata" else "Edit Host",
            class = "btn btn-xs btn-outline-secondary",
            icon = shiny::icon("edit")
          ),
          shiny::actionButton(
            session$ns("btn_delete_phage"),
            "Delete Phage",
            class = "btn btn-xs btn-outline-danger",
            icon = shiny::icon("trash")
          )
        )
      )
    })

    # Delete Phage confirmation modal & handler
    shiny::observeEvent(input$btn_delete_phage, {
      pid <- selected_phage_id()
      shiny::req(pid)
      shiny::showModal(shiny::modalDialog(
        title = paste("Delete Phage:", pid),
        shiny::p(
          class = "mb-0",
          sprintf("Are you sure you want to permanently delete '%s' and all of its features, annotations, history, and flags? This cannot be undone.", pid)
        ),
        footer = shiny::tagList(
          shiny::modalButton("Cancel"),
          shiny::actionButton(session$ns("btn_confirm_delete_phage"), "Delete Phage", class = "btn-danger", icon = shiny::icon("trash"))
        ),
        easyClose = TRUE
      ))
    })

    shiny::observeEvent(input$btn_confirm_delete_phage, {
      pid <- selected_phage_id()
      shiny::req(pid)
      ok <- tryCatch({
        db_delete_phage(pool, pid)
        TRUE
      }, error = function(e) {
        shiny::showNotification(paste("Delete failed:", e$message), type = "error", session = session)
        FALSE
      })

      if (isTRUE(ok)) {
        shiny::removeModal()
        phage_id_override(NULL)
        current_selected_locus(NULL)
        curation_trigger(curation_trigger() + 1)
        shiny::showNotification(sprintf("Deleted phage '%s'.", pid), type = "message", session = session)
      }
    })

    # Run PHANTOM action from Phage Details Header
    shiny::observeEvent(input$btn_run_phantom, {
      pid <- selected_phage_id()
      shiny::req(pid)

      p_info <- tryCatch(
        DBI::dbGetQuery(pool, "SELECT source_file FROM phages WHERE phage_id = ? LIMIT 1", params = list(pid)),
        error = function(e) data.frame()
      )
      sf <- if (nrow(p_info) > 0 && !is.na(p_info$source_file[1])) trimws(as.character(p_info$source_file[1])) else ""
      tmp_fa <- tempfile(fileext = ".fasta")
      exported <- FALSE

      if (nzchar(sf) && file.exists(sf) && grepl("\\.(fasta|fa|fna)$", sf, ignore.case = TRUE)) {
        exported <- isTRUE(file.copy(sf, tmp_fa, overwrite = TRUE))
      }

      if (!exported) {
        gseq <- tryCatch(load_phage_genome_seq(pool, pid), error = function(e) NULL)
        if (!is.null(gseq) && length(gseq) > 0 && !is.na(gseq[1]) && nzchar(trimws(gseq[1]))) {
          writeLines(c(paste0(">", pid), trimws(gseq[1])), con = tmp_fa)
          exported <- file.exists(tmp_fa)
        }
      }

      if (!exported) {
        feat_seqs <- tryCatch(
          DBI::dbGetQuery(
            pool,
            "SELECT nt_seq FROM features WHERE phage_id = ? AND nt_seq IS NOT NULL AND nt_seq != '' ORDER BY start_pos ASC",
            params = list(pid)
          ),
          error = function(e) data.frame()
        )
        if (nrow(feat_seqs) > 0) {
          concat_nt <- paste(trimws(feat_seqs$nt_seq), collapse = "")
          if (nzchar(concat_nt)) {
            writeLines(c(paste0(">", pid), concat_nt), con = tmp_fa)
            exported <- file.exists(tmp_fa)
          }
        }
      }

      if (!exported) {
        shiny::showNotification(
          sprintf("Could not export nucleotide FASTA for '%s'.", pid),
          type = "warning",
          session = session
        )
        return()
      }

      if (!is.null(pipeline_prep)) {
        pipeline_prep(list(phage_id = pid, fasta_path = tmp_fa, nonce = as.numeric(Sys.time())))
      }
      jump_master_nav("Import & Pipelines")
    })

    # Edit Phage Metadata modal & save
    shiny::observeEvent(input$btn_edit_phage_meta, {
      pid <- selected_phage_id()
      shiny::req(pid)
      p_info <- tryCatch(
        DBI::dbGetQuery(
          pool,
          "SELECT * FROM phages WHERE phage_id = ? LIMIT 1",
          params = list(pid)
        ),
        error = function(e) data.frame()
      )
      if (nrow(p_info) == 0) return()

      src_lower <- tolower(if (is.na(p_info$source_type[1])) "" else as.character(p_info$source_type[1]))
      is_ncbi <- src_lower %in% c("ncbi", "ncbi_entrez")
      cur_acc <- if (!is.na(p_info$accession[1])) p_info$accession[1] else ""
      cur_top <- if (!is.na(p_info$topology[1]) && p_info$topology[1] %in% c("linear", "circular", "unknown")) p_info$topology[1] else "unknown"
      cur_host <- if ("host" %in% colnames(p_info) && !is.na(p_info$host[1])) p_info$host[1] else ""
      cur_org <- if ("organism" %in% colnames(p_info) && !is.na(p_info$organism[1])) p_info$organism[1] else ""

      shiny::showModal(shiny::modalDialog(
        title = paste(if (is_ncbi) "Edit Host & Organism:" else "Edit Phage Metadata:", pid),
        if (!is_ncbi) {
          shiny::tagList(
            shiny::textInput(session$ns("edit_meta_phage_id"), "Phage ID", value = p_info$phage_id[1]),
            shiny::textInput(session$ns("edit_meta_accession"), "Accession", value = cur_acc, placeholder = "Optional INSDC / GenBank accession"),
            shiny::selectInput(
              session$ns("edit_meta_topology"),
              "Topology",
              choices = c("linear", "circular", "unknown"),
              selected = cur_top
            )
          )
        } else {
          shiny::p(class = "text-muted fs-7", "Phage ID, Accession, and Topology are locked for NCBI-imported records.")
        },
        shiny::textInput(session$ns("edit_meta_organism"), "Organism", value = cur_org, placeholder = "e.g. Escherichia phage T4"),
        shiny::textInput(session$ns("edit_meta_host"), "Host", value = cur_host, placeholder = "e.g. Escherichia coli"),
        footer = shiny::tagList(
          shiny::modalButton("Cancel"),
          shiny::actionButton(session$ns("btn_save_phage_meta"), "Save Changes", class = "btn-primary")
        ),
        easyClose = TRUE
      ))
    })

    shiny::observeEvent(input$btn_save_phage_meta, {
      old_pid <- selected_phage_id()
      shiny::req(old_pid)
      new_pid <- if (!is.null(input$edit_meta_phage_id)) trimws(as.character(input$edit_meta_phage_id)) else old_pid
      if (!nzchar(new_pid)) {
        shiny::showNotification("Phage ID cannot be empty.", type = "error", session = session)
        return()
      }

      ok <- tryCatch({
        update_phage_metadata(
          pool = pool,
          old_phage_id = old_pid,
          new_phage_id = if (!is.null(input$edit_meta_phage_id)) new_pid else NULL,
          new_accession = input$edit_meta_accession,
          new_topology = input$edit_meta_topology,
          new_host = input$edit_meta_host,
          new_organism = input$edit_meta_organism
        )
        TRUE
      }, error = function(e) {
        shiny::showNotification(paste("Metadata update failed:", e$message), type = "error", session = session)
        FALSE
      })

      if (isTRUE(ok)) {
        shiny::removeModal()
        phage_id_override(new_pid)
        curation_trigger(curation_trigger() + 1)
        shiny::showNotification(sprintf("Updated metadata for '%s'.", new_pid), type = "message", session = session)
      }
    })

    # Dynamic Multi-Tool Consensus Reactives
    raw_cds_evidence <- shiny::reactive({
      p_id <- selected_phage_id()
      if (is.null(p_id) || !nzchar(p_id)) return(data.frame())
      tryCatch(query_cds_evidence(pool, p_id), error = function(e) data.frame())
    })
    raw_cds_curations <- shiny::reactive({
      curation_trigger()
      p_id <- selected_phage_id()
      if (is.null(p_id) || !nzchar(p_id)) return(data.frame())
      tryCatch(query_cds_curations(pool, p_id), error = function(e) data.frame())
    })
    consensus_config_proxy <- shiny::reactiveVal(default_consensus_config())
    resolved_consensus <- shiny::reactive({
      resolve_cds_consensus(raw_cds_evidence(), raw_cds_curations(), consensus_config_proxy())
    })
    consensus_ctrl <- mod_consensus_controls_server("consensus_ctrl", consensus_df = resolved_consensus)
    shiny::observe({
      consensus_config_proxy(consensus_ctrl$config())
    })

    selected_consensus_row <- shiny::reactive({
      loc <- current_selected_locus()
      cons <- resolved_consensus()
      if (is.null(loc) || !nzchar(loc) || !is.data.frame(cons) || nrow(cons) == 0) return(data.frame())
      cons[cons$locus_tag == loc, , drop = FALSE]
    })
    mod_cds_inspector_server(
      "cds_inspector",
      pool = pool,
      genome_id = selected_phage_id,
      selected_row = selected_consensus_row,
      on_curation_change = function() curation_trigger(curation_trigger() + 1)
    )

    # 6. Features Query & Table for Dedicated Drill-Down Page
    raw_features_data <- shiny::reactive({
      curation_trigger()
      p_id <- selected_phage_id()
      if (is.null(p_id)) return(data.frame())

      query_features_drilldown(
        pool = pool,
        phage_id = p_id,
        phrog_category = input$phrog_cat_filter
      )
    })

    features_filtered <- shiny::reactive({
      df <- raw_features_data()
      if (nrow(df) == 0) return(df)

      if (!is.null(input$feat_search) && nzchar(trimws(input$feat_search))) {
        pat <- tolower(trimws(input$feat_search))
        keep <- grepl(pat, tolower(df$product)) | grepl(pat, tolower(df$locus_tag)) | grepl(pat, tolower(df$gene_symbol))
        df <- df[keep, ]
      }

      if (!is.null(input$feat_type_filter) && input$feat_type_filter != "all") {
        df <- df[df$feature_type == input$feat_type_filter, ]
      }

      if (!is.null(input$safety_filter) && input$safety_filter == "flagged") {
        df <- df[!is.na(df$flag_type) & nzchar(df$flag_type), ]
      }

      triage_val <- if (!is.null(input$triage_filter)) input$triage_filter else "all"
      if (!identical(triage_val, "all") && nrow(df) > 0) {
        f_map <- tryCatch(compute_phage_feature_flags(pool, df$phage_id[1], df), error = function(e) list())
        keep_triage <- vapply(as.character(df$feature_id), function(fid_str) {
          info <- f_map[[fid_str]]
          if (is.null(info)) return(FALSE)
          switch(
            triage_val,
            "flagged" = info$flag_count > 0L,
            "uncurated" = !isTRUE(info$has_manual_decision),
            "curated" = isTRUE(info$has_manual_decision),
            "disagree" = "tool_disagreement" %in% info$flag_keys,
            "hypothetical" = "hypothetical" %in% info$flag_keys,
            TRUE
          )
        }, logical(1))
        df <- df[keep_triage, , drop = FALSE]
      }

      cons_df <- resolved_consensus()
      if (is.data.frame(cons_df) && nrow(cons_df) > 0 && nrow(df) > 0) {
        c_idx <- match(df$locus_tag, cons_df$locus_tag)
        hit <- !is.na(c_idx)
        if (any(hit)) {
          df$product[hit] <- cons_df$consensus_product[c_idx[hit]]
          df$phrog_category[hit] <- cons_df$consensus_category[c_idx[hit]]
        }
        chip_val <- consensus_ctrl$status_filter()
        if (!identical(chip_val, "all")) {
          st_vec <- ifelse(hit, cons_df$consensus_status[c_idx], "")
          keep_chip <- switch(
            chip_val,
            "concordant" = st_vec == "CONCORDANT",
            "rescued" = st_vec %in% c("RESCUED_STRUCTURE", "LOW_FOLD_SYNTENY", "RESCUED_SYNTENY"),
            "conflicts" = st_vec == "CONFLICT",
            "safety" = st_vec == "SAFETY_OVERRIDE",
            "dark_matter" = st_vec == "DARK_MATTER",
            rep(TRUE, nrow(df))
          )
          df <- df[keep_chip, , drop = FALSE]
        }
      }

      df
    })

    output$features_row_counter <- shiny::renderUI({
      df <- features_filtered()
      shiny::tags$span(class = "badge badge-soft-primary", sprintf("%d features shown", nrow(df)))
    })

    output$features_table <- DT::renderDataTable({
      df <- features_filtered()
      if (is.null(df) || nrow(df) == 0) {
        empty_df <- data.frame(
          `Locus Tag` = character(0),
          `Gene Symbol` = character(0),
          `Feature Type` = character(0),
          `Start (bp)` = character(0),
          `End (bp)` = character(0),
          `Strand` = character(0),
          `Product / Description` = character(0),
          `PHROG ID` = character(0),
          `Functional Category` = character(0),
          `Flags` = character(0),
          `Alt Starts` = character(0),
          check.names = FALSE,
          stringsAsFactors = FALSE
        )
        return(DT::datatable(
          empty_df,
          rownames = FALSE,
          options = list(
            dom = "t",
            language = list(
              emptyTable = as.character(ui_empty_state(
                title = "No Features Found",
                description = "No annotated features or CDS match the active category, type, or search filters.",
                icon_name = "dna"
              ))
            )
          )
        ))
      }

      flag_map <- tryCatch(
        compute_phage_feature_flags(pool, df$phage_id[1], df),
        error = function(e) list()
      )
      alt_summary_df <- tryCatch(
        query_phage_alt_start_summary(pool, df$phage_id[1]),
        error = function(e) data.frame(feature_id = integer(0), n_alt = integer(0), has_upstream = integer(0))
      )
      alt_summary_map <- if (nrow(alt_summary_df) > 0) {
        stats::setNames(seq_len(nrow(alt_summary_df)), as.character(alt_summary_df$feature_id))
      } else {
        integer(0)
      }

      alt_starts_col <- character(nrow(df))
      flags_col <- character(nrow(df))

      for (i in seq_len(nrow(df))) {
        ft <- df$feature_type[i]
        n_alt <- 0L
        fid_key <- as.character(df$feature_id[i])

        if (!is.na(ft) && ft == "CDS") {
          if (fid_key %in% names(alt_summary_map)) {
            row_idx <- alt_summary_map[[fid_key]]
            n_alt <- as.integer(alt_summary_df$n_alt[row_idx])
          }
          alt_starts_col[i] <- if (n_alt > 0L) {
            sprintf("<span class='badge badge-soft-info'>Yes (%d)</span>", n_alt)
          } else {
            "<span class='text-muted'>No</span>"
          }
        } else {
          alt_starts_col[i] <- "<span class='text-muted'>-</span>"
        }

        f_info <- flag_map[[fid_key]]
        f_keys <- if (!is.null(f_info)) f_info$flag_keys else character(0)
        badges <- character(0)
        if ("biosafety" %in% f_keys && !is.na(df$flag_type[i]) && nzchar(df$flag_type[i])) {
          badges <- c(badges, format_safety_cell(df$flag_type[i], df$safety_severity[i]))
        }
        if ("longer_alt_start" %in% f_keys) {
          badges <- c(badges, "<span class='badge badge-soft-warning'>Longer Alt Start</span>")
        }
        if ("tool_disagreement" %in% f_keys) {
          badges <- c(badges, "<span class='badge badge-soft-info'>Tool Disagreement</span>")
        }
        if ("seq_qc" %in% f_keys) {
          badges <- c(badges, "<span class='badge badge-soft-danger'>Seq QC</span>")
        }
        if ("hypothetical" %in% f_keys) {
          badges <- c(badges, "<span class='badge badge-soft-secondary'>Hypothetical</span>")
        }
        flags_col[i] <- if (length(badges) > 0) paste(badges, collapse = " ") else "<span class='text-muted'>-</span>"
      }

      display_df <- data.frame(
        `Locus Tag` = paste0("<code class='text-primary fw-semibold font-monospace'>", df$locus_tag, "</code>"),
        `Gene Symbol` = ifelse(is.na(df$gene_symbol) | df$gene_symbol == "", "-", df$gene_symbol),
        `Feature Type` = df$feature_type,
        `Start (bp)` = paste0("<span class='tabular-nums font-monospace'>", format(df$start_pos, big.mark = ","), "</span>"),
        `End (bp)` = paste0("<span class='tabular-nums font-monospace'>", format(df$end_pos, big.mark = ","), "</span>"),
        `Strand` = ifelse(df$strand == 1, "+", "-"),
        `Product / Description` = df$product,
        `PHROG ID` = ifelse(is.na(df$phrog_id) | df$phrog_id == "", "-", paste0("<span class='font-monospace text-primary'>", df$phrog_id, "</span>")),
        `Functional Category` = format_phrog_badge(df$phrog_category, df$color_hex),
        `Flags` = flags_col,
        `Alt Starts` = alt_starts_col,
        check.names = FALSE,
        stringsAsFactors = FALSE
      )

      # Determine initial selected row index if current_selected_locus is set without creating a reactive dependency
      sel_row <- 1
      curr_loc <- shiny::isolate(current_selected_locus())
      if (!is.null(curr_loc) && nrow(df) > 0) {
        match_idx <- which(df$locus_tag == curr_loc)
        if (length(match_idx) > 0) sel_row <- match_idx[1]
      }

      DT::datatable(
        display_df,
        selection = list(mode = "single", selected = sel_row),
        escape = FALSE,
        options = list(
          pageLength = 20,
          lengthMenu = c(10, 20, 50, 100),
          dom = "<'row mb-2'<'col-sm-12'l>>rt<'row mt-3'<'col-sm-6'i><'col-sm-6 text-end'p>>",
          scrollX = TRUE,
          columnDefs = list(
            list(className = "dt-center", targets = c(2, 3, 4, 5, 7, 8, 9, 10))
          )
        ),
        rownames = FALSE
      )
    })

    # Add Custom Gene modal & save
    shiny::observeEvent(input$btn_add_custom_gene, {
      pid <- selected_phage_id()
      if (is.null(pid) || !nzchar(pid)) {
        shiny::showNotification("Please select an isolate first.", type = "warning", session = session)
        return()
      }

      suggested_tag <- tryCatch(suggest_custom_locus_tag(pool, pid, start_pos = 0L), error = function(e) paste0(pid, "_custom_001"))

      shiny::showModal(shiny::modalDialog(
        title = paste("Add Custom Gene / Feature to", pid),
        size = "l",
        bslib::layout_columns(
          col_widths = c(4, 4, 4),
          shiny::textInput(session$ns("cg_locus_tag"), "Locus Tag *", value = suggested_tag, placeholder = "e.g. custom_001"),
          shiny::selectInput(
            session$ns("cg_feature_type"),
            "Feature Type *",
            choices = c("CDS", "tRNA", "tmRNA", "CRISPR", "repeat_region"),
            selected = "CDS"
          ),
          shiny::textInput(session$ns("cg_gene_symbol"), "Gene Symbol", placeholder = "Optional (e.g. terL)")
        ),
        bslib::layout_columns(
          col_widths = c(3, 3, 3, 3),
          shiny::selectInput(
            session$ns("cg_coord_mode"),
            "Coordinates",
            choices = c("1-based (GenBank)" = "1based", "0-based (Half-open)" = "0based"),
            selected = "1based"
          ),
          shiny::numericInput(session$ns("cg_start_pos"), "Start (bp) *", value = 1, min = 0, step = 1),
          shiny::numericInput(session$ns("cg_end_pos"), "End (bp) *", value = 300, min = 1, step = 1),
          shiny::selectInput(session$ns("cg_strand"), "Strand *", choices = c("+1 (Forward)" = "1", "-1 (Reverse)" = "-1"), selected = "1")
        ),
        shiny::textInput(session$ns("cg_product"), "Product / Description", value = "hypothetical protein"),
        shiny::textAreaInput(
          session$ns("cg_nt_seq"),
          "Nucleotide Sequence (Optional Fallback)",
          placeholder = "Leave blank to auto-extract from phage genome; paste raw DNA/FASTA if genome sequence is unavailable.",
          rows = 2
        ),
        shiny::uiOutput(session$ns("cg_preview_ui")),
        shiny::p(
          class = "text-muted fs-8 mb-0",
          "For CDS features, nucleotide (nt_seq) and translated amino acid (aa_seq, transl_table = 11) sequences are automatically extracted and PHROG category is inferred from the product."
        ),
        footer = shiny::tagList(
          shiny::modalButton("Cancel"),
          shiny::actionButton(session$ns("btn_save_custom_gene"), "Create Gene", class = "btn-primary")
        ),
        easyClose = TRUE
      ))
    })

    shiny::observeEvent(input$btn_save_custom_gene, {
      pid <- selected_phage_id()
      shiny::req(pid)
      l_tag <- if (is.null(input$cg_locus_tag)) "" else trimws(as.character(input$cg_locus_tag))
      if (!nzchar(l_tag)) {
        shiny::showNotification("Locus Tag is required.", type = "error", session = session)
        return()
      }

      st_val <- suppressWarnings(as.integer(input$cg_start_pos))
      en_val <- suppressWarnings(as.integer(input$cg_end_pos))
      if (identical(input$cg_coord_mode, "1based") && !is.na(st_val)) {
        st_val <- st_val - 1L
      }
      str_val <- suppressWarnings(as.integer(input$cg_strand))

      ok <- tryCatch({
        insert_custom_gene(
          pool = pool,
          phage_id = pid,
          locus_tag = l_tag,
          start_pos = st_val,
          end_pos = en_val,
          strand = str_val,
          product = input$cg_product,
          nt_seq = input$cg_nt_seq,
          gene_symbol = input$cg_gene_symbol,
          feature_type = input$cg_feature_type
        )
        TRUE
      }, error = function(e) {
        shiny::showNotification(paste("Failed to add custom gene:", e$message), type = "error", session = session)
        FALSE
      })

      if (isTRUE(ok)) {
        shiny::removeModal()
        current_selected_locus(l_tag)
        curation_trigger(curation_trigger() + 1)
        shiny::showNotification(
          sprintf("Added custom gene '%s'. Selected in Feature Inspection.", l_tag),
          type = "message",
          session = session
        )
      }
    })

    # Live preview for Add Custom Gene modal (bounds, overlaps, and ORF QC)
    output$cg_preview_ui <- shiny::renderUI({
      pid <- selected_phage_id()
      st_raw <- suppressWarnings(as.integer(input$cg_start_pos))
      en_raw <- suppressWarnings(as.integer(input$cg_end_pos))
      str_val <- suppressWarnings(as.integer(input$cg_strand))
      ft_val <- if (!is.null(input$cg_feature_type) && nzchar(input$cg_feature_type)) input$cg_feature_type else "CDS"
      if (is.null(pid) || is.na(st_raw) || is.na(en_raw) || is.na(str_val)) return(NULL)

      st0 <- if (identical(input$cg_coord_mode, "1based")) st_raw - 1L else st_raw
      if (st0 < 0L || en_raw <= st0) {
        return(shiny::div(class = "alert alert-warning py-1 px-2 fs-8 mb-2", "Invalid range: End must be greater than Start (0-based >= 0)."))
      }

      phage_meta <- tryCatch(
        DBI::dbGetQuery(pool, "SELECT length_bp, topology FROM phages WHERE phage_id = ? LIMIT 1", params = list(pid)),
        error = function(e) data.frame()
      )
      g_len <- if (nrow(phage_meta) > 0) suppressWarnings(as.integer(phage_meta$length_bp[1])) else NA_integer_
      is_circular <- nrow(phage_meta) > 0 && !is.na(phage_meta$topology[1]) &&
        identical(tolower(trimws(phage_meta$topology[1])), "circular")
      if (!is.na(g_len) && g_len > 0L) {
        if (is_circular) {
          if (st0 >= g_len || (en_raw - st0) > g_len) {
            return(shiny::div(
              class = "alert alert-danger py-1 px-2 fs-8 mb-2",
              sprintf("Out of bounds: circular start (%d) must be < %d and span <= %d bp.", st0, g_len, g_len)
            ))
          }
        } else if (en_raw > g_len) {
          return(shiny::div(
            class = "alert alert-danger py-1 px-2 fs-8 mb-2",
            sprintf("Out of bounds: End (%d bp) exceeds genome length (%d bp).", en_raw, g_len)
          ))
        }
      }

      overlaps <- tryCatch(
        DBI::dbGetQuery(
          pool,
          "SELECT locus_tag FROM features WHERE phage_id = ? AND start_pos < ? AND end_pos > ? LIMIT 5",
          params = list(pid, en_raw, st0)
        ),
        error = function(e) data.frame()
      )

      bp_len <- en_raw - st0
      pasted_raw <- if (!is.null(input$cg_nt_seq)) trimws(as.character(input$cg_nt_seq)) else ""
      sub_nt <- NULL
      if (nzchar(pasted_raw)) {
        lines <- strsplit(pasted_raw, "\r?\n")[[1]]
        lines <- lines[!grepl("^\\s*>", lines)]
        sub_nt <- toupper(gsub("[^A-Za-z]", "", paste(lines, collapse = "")))
      } else {
        gseq <- tryCatch(load_phage_genome_seq(pool, pid), error = function(e) NULL)
        if (!is.null(gseq) && length(gseq) == 1 && !is.na(gseq) && nzchar(gseq)) {
          gseq_len <- nchar(gseq)
          if (en_raw <= gseq_len) {
            sub_nt <- substr(gseq, st0 + 1L, en_raw)
          } else if (is_circular && st0 < gseq_len && (en_raw - st0) <= gseq_len) {
            sub_nt <- paste0(substr(gseq, st0 + 1L, gseq_len), substr(gseq, 1L, en_raw - gseq_len))
          } else {
            sub_nt <- NULL
          }
          if (!is.null(sub_nt) && nzchar(sub_nt)) {
            if (str_val == -1L && exists("reverse_complement_dna", mode = "function")) {
              sub_nt <- reverse_complement_dna(sub_nt)
            }
            sub_nt <- toupper(sub_nt)
          }
        }
      }

      warnings_list <- character(0)
      if (nrow(overlaps) > 0) {
        warnings_list <- c(warnings_list, paste("Overlaps existing feature(s):", paste(overlaps$locus_tag, collapse = ", ")))
      }

      summary_txt <- sprintf("0-based [%d, %d) | %d bp | Type: %s", st0, en_raw, bp_len, ft_val)
      if (!is.null(sub_nt) && nzchar(sub_nt) && identical(ft_val, "CDS")) {
        aa_prev <- tryCatch(translate_dna(sub_nt), error = function(e) "")
        aa_show <- if (nchar(aa_prev) > 40) paste0(substr(aa_prev, 1, 40), "...") else aa_prev
        qc_warns <- evaluate_feature_seq_qc("CDS", sub_nt, aa_prev)
        warnings_list <- c(warnings_list, qc_warns)
        summary_txt <- sprintf("%s | %d aa | Start: %s | AA: %s",
                               summary_txt, nchar(sub("\\*$", "", aa_prev)), substr(sub_nt, 1, 3), aa_show)
      }

      shiny::tagList(
        shiny::div(class = "bg-light border rounded p-2 mb-2 fs-8 font-monospace", summary_txt),
        if (length(warnings_list) > 0) {
          shiny::div(
            class = "alert alert-warning py-1 px-2 fs-8 mb-2",
            shiny::tags$strong("Warnings: "), paste(warnings_list, collapse = " | ")
          )
        }
      )
    })

    # Track row selection in features table
    shiny::observe({
      s <- input$features_table_rows_selected
      df <- features_filtered()
      if (length(s) > 0 && nrow(df) >= s) {
        current_selected_locus(df$locus_tag[s])
      }
    })

    # 7. Sequence Inspection Card on Features page
    output$feature_seq_viewer <- shiny::renderUI({
      loc <- current_selected_locus()
      if (is.null(loc) || !nzchar(loc)) return(NULL)
      df <- features_filtered()
      if (nrow(df) == 0) return(NULL)

      feat_matches <- df[df$locus_tag == loc, ]
      if (nrow(feat_matches) == 0) return(NULL)
      feat <- feat_matches[1, ]

      has_aa <- isTRUE(!is.na(feat$aa_seq) && nzchar(trimws(feat$aa_seq)))
      has_nt <- isTRUE(!is.na(feat$nt_seq) && nzchar(trimws(feat$nt_seq)))

      if (!has_aa && !has_nt) return(NULL)

      bslib::card(
        class = "mt-4",
        bslib::card_header(
          shiny::div(
            class = "d-flex justify-content-between align-items-center w-100",
            shiny::div(
              class = "card-header-title",
              shiny::tags$span("Sequence Preview: ", shiny::tags$strong(feat$locus_tag))
            ),
            shiny::div(
              class = "d-flex align-items-center gap-2",
              shiny::actionButton(
                session$ns("btn_inspect_from_seqbox"),
                "Open Protein Inspector",
                class = "btn btn-sm btn-primary",
                icon = shiny::icon("microscope")
              ),
              shiny::tags$span(class = "badge badge-soft-neutral", paste(feat$product))
            )
          )
        ),
        bslib::card_body(
          bslib::navset_card_tab(
            title = NULL,
            if (has_aa) {
              bslib::nav_panel(
                title = paste("Amino Acid (", nchar(feat$aa_seq), "aa)"),
                shiny::tags$div(
                  class = "seq-inspector-card",
                  shiny::tags$div(
                    class = "seq-header",
                    shiny::tags$span("Protein Sequence (FASTA)"),
                    shiny::tags$span(paste(nchar(trimws(feat$aa_seq)), "residues"))
                  ),
                  shiny::tags$div(class = "seq-body", trimws(feat$aa_seq))
                )
              )
            },
            if (has_nt) {
              bslib::nav_panel(
                title = paste("Nucleotide (", nchar(feat$nt_seq), "bp)"),
                shiny::tags$div(
                  class = "seq-inspector-card",
                  shiny::tags$div(
                    class = "seq-header",
                    shiny::tags$span("Coding DNA Sequence (CDS)"),
                    shiny::tags$span(paste(nchar(trimws(feat$nt_seq)), "bases"))
                  ),
                  shiny::tags$div(class = "seq-body", trimws(feat$nt_seq))
                )
              )
            }
          )
        )
      )
    })

    # =========================================================================
    # DEDICATED PROTEIN INSPECTOR VIEW (Full-Page Workflow)
    # =========================================================================

    # Feature record for the protein inspector
    inspector_feature <- shiny::reactive({
      curation_trigger()
      loc <- current_selected_locus()
      if (is.null(loc) || !nzchar(loc)) return(NULL)

      p_id <- selected_phage_id()
      if (is.null(p_id)) return(NULL)

      df <- query_features_drilldown(pool, p_id)
      if (nrow(df) == 0) return(NULL)

      hit <- df[df$locus_tag == loc, ]
      if (nrow(hit) > 0) hit[1, ] else NULL
    })

    # Top Header Banner
    output$protein_inspector_header <- shiny::renderUI({
      f <- inspector_feature()
      if (is.null(f)) {
        return(shiny::div(
          class = "text-muted py-3",
          "No protein or CDS selected. Return to the Features Table to select a feature to inspect."
        ))
      }

      badge_class <- get_phrog_badge_class(f$phrog_category)
      df_cat <- catalog_data()
      p_row <- df_cat[df_cat$phage_id == f$phage_id, ]
      org_name <- if (nrow(p_row) > 0) p_row$organism[1] else f$phage_id

      shiny::div(
        class = "d-flex justify-content-between align-items-center flex-wrap gap-3",
        shiny::div(
          shiny::div(
            class = "text-uppercase fs-8 text-secondary fw-bold tracking-wider mb-1",
            paste("Phage Organism:", org_name, " | Accession:", if (nrow(p_row) > 0 && !is.na(p_row$accession[1])) p_row$accession[1] else "-")
          ),
          shiny::tags$h3(
            class = "text-primary fw-bold mb-1 d-flex align-items-center gap-2 flex-wrap",
            f$locus_tag,
            if (!is.na(f$gene_symbol) && nzchar(f$gene_symbol)) {
              shiny::tags$span(class = "text-muted fs-5 fw-normal", paste0("(", f$gene_symbol, ")"))
            },
            shiny::tags$span(class = "badge badge-soft-neutral fs-7", f$feature_type),
            shiny::tags$span(class = paste("badge badge-phrog fs-7", badge_class), f$phrog_category)
          ),
          shiny::tags$h5(class = "text-main fw-medium mb-0", f$product)
        ),
        shiny::div(
          class = "d-flex align-items-center gap-2",
          shiny::tags$span(class = "badge badge-soft-primary fs-7", paste("PHROG ID:", if (!is.na(f$phrog_id)) f$phrog_id else "-"))
        )
      )
    })

    # BLAST & Curation state within Protein Inspector
    blast_status <- shiny::reactiveVal("idle") # 'idle', 'running', 'done', 'error'
    blast_hits <- shiny::reactiveVal(data.frame())
    blast_error_msg <- shiny::reactiveVal("")
    blast_progress_msg <- shiny::reactiveVal("Connecting to NCBI QBlast...")
    blast_current_rid <- shiny::reactiveVal(NULL)
    active_blast_seq <- shiny::reactiveVal(NULL)
    active_blast_label <- shiny::reactiveVal("Annotated Start")
    blast_cache <- shiny::reactiveValues()

    # 3D Structure Resolution state
    structure_status <- shiny::reactiveVal("idle") # 'idle', 'loading', 'loaded', 'not_found', 'error'
    structure_model_data <- shiny::reactiveVal(NULL)
    structure_error_msg <- shiny::reactiveVal("")
    structure_esmfold_reason <- shiny::reactiveVal(NULL)
    registered_rewind_ids <- shiny::reactiveVal(character(0))

    # Restore cached BLAST hits (or reset) & reset structure state when locus changes
    shiny::observeEvent(current_selected_locus(), {
      loc <- current_selected_locus()
      cached <- if (!is.null(loc) && nzchar(loc)) blast_cache[[loc]] else NULL
      if (!is.null(cached) && is.data.frame(cached$hits)) {
        blast_hits(cached$hits)
        blast_status("done")
        blast_error_msg("")
        blast_current_rid(NULL)
        active_blast_seq(cached$seq)
        active_blast_label(cached$label)
      } else {
        blast_status("idle")
        blast_hits(data.frame())
        blast_error_msg("")
        blast_progress_msg("Connecting to NCBI QBlast...")
        blast_current_rid(NULL)
        active_blast_seq(NULL)
        active_blast_label("Annotated Start")
      }

      structure_status("idle")
      structure_model_data(NULL)
      structure_error_msg("")
      structure_esmfold_reason(NULL)
    }, ignoreNULL = FALSE)

    # Alternative starts for current inspector feature (persisted in SQLite)
    alt_starts_data <- shiny::reactive({
      f <- inspector_feature()
      if (is.null(f)) return(data.frame())

      res <- tryCatch(
        query_feature_alternative_starts(pool, f$feature_id),
        error = function(e) data.frame()
      )
      if (!is.data.frame(res) || nrow(res) == 0) {
        nt <- if (!is.null(f$nt_seq) && !is.na(f$nt_seq)) f$nt_seq else ""
        gseq <- tryCatch(
          load_phage_genome_seq(pool, f$phage_id),
          error = function(e) NULL
        )
        res <- find_alternative_starts(
          nt_seq = nt,
          current_start = f$start_pos,
          current_end = f$end_pos,
          strand = f$strand,
          genome_seq = gseq,
          window_bp = Inf
        )
      }
      if (is.data.frame(res) && nrow(res) > 0) {
        res <- res[order(-res$protein_len, -res$offset_bp), , drop = FALSE]
      }
      res
    })

    # Focused Micro-Track Gosling view for Protein Inspector
    output$inspector_micro_viz <- shiny.gosling::renderGosling({
      f <- inspector_feature()
      shiny::req(f)

      p_id <- if (!is.null(f$phage_id) && nzchar(f$phage_id[1])) f$phage_id[1] else selected_phage_id()
      phage_info <- tryCatch(
        DBI::dbGetQuery(pool, "SELECT length_bp FROM phages WHERE phage_id = ?", params = list(p_id)),
        error = function(e) data.frame()
      )
      g_len <- if (nrow(phage_info) > 0 && !is.na(phage_info$length_bp[1])) {
        as.integer(phage_info$length_bp[1])
      } else {
        max(50000L, as.integer(f$end_pos[1]) + 500L)
      }

      flank_bp <- 500L
      win_start <- max(0L, as.integer(f$start_pos[1]) - flank_bp)
      win_end <- min(g_len, as.integer(f$end_pos[1]) + flank_bp)

      gms_df <- tryCatch(
        query_overlapping_gene_predictions(pool, p_id, win_start, win_end),
        error = function(e) data.frame()
      )

      micro_w <- session$clientData[[paste0("output_", session$ns("inspector_micro_viz"), "_width")]]
      body_w <- session$clientData[[paste0("output_", session$ns("protein_inspector_body"), "_width")]]
      raw_w <- if (!is.null(micro_w) && is.numeric(micro_w) && !is.na(micro_w) && micro_w > 300) {
        micro_w
      } else if (!is.null(body_w) && is.numeric(body_w) && !is.na(body_w) && body_w > 300) {
        body_w - 64
      } else {
        1200L
      }
      plot_w <- max(700L, as.integer(raw_w) - 16L)

      build_gosling_feature_micro_track(
        feature_row = f,
        gene_predictions_df = gms_df,
        alt_starts_df = alt_starts_data(),
        genome_length = g_len,
        flank_bp = flank_bp,
        component_id = session$ns("inspector_gosling_micro"),
        width = plot_w
      )
    })

    # Render Protein Inspector Body (Coordinates strip, Safety alerts, Navset tabs)
    output$protein_inspector_body <- shiny::renderUI({
      f <- inspector_feature()
      if (is.null(f)) {
        return(bslib::card(
          class = "mb-4",
          bslib::card_body(
            class = "py-4",
            ui_empty_state(
              title = "No Protein Selected",
              description = "Select a feature from the Features Table to inspect coordinates, multi-tool predictions, 3D structures, alternative starts, and BLAST curation.",
              icon_name = "microscope"
            )
          )
        ))
      }

      current_locus <- f$locus_tag
      current_phage <- f$phage_id

      filtered_df_nav <- features_filtered()
      cur_idx <- if (nrow(filtered_df_nav) > 0) which(filtered_df_nav$locus_tag == current_locus)[1] else NA_integer_
      nav_pos_lbl <- if (!is.na(cur_idx)) sprintf("%d of %d", cur_idx, nrow(filtered_df_nav)) else ""
      inspector_nav_bar <- shiny::div(
        class = "d-flex justify-content-between align-items-center mb-3 pb-2 border-bottom flex-wrap gap-2",
        shiny::div(
          class = "d-flex align-items-center gap-2",
          shiny::tags$code(class = "fs-6 fw-bold text-primary", current_locus),
          if (nzchar(nav_pos_lbl)) shiny::tags$span(class = "badge badge-soft-neutral", nav_pos_lbl)
        ),
        shiny::div(
          class = "d-flex align-items-center gap-2",
          shiny::actionButton(session$ns("btn_prev_feature"), "Prev", class = "btn btn-xs btn-outline-secondary", icon = shiny::icon("chevron-left")),
          shiny::actionButton(session$ns("btn_next_feature"), "Next", class = "btn btn-xs btn-outline-secondary", icon = shiny::icon("chevron-right")),
          shiny::actionButton(session$ns("btn_next_flagged_feature"), "Next Flagged", class = "btn btn-xs btn-outline-warning", icon = shiny::icon("flag"))
        )
      )

      # Query multi-tool annotations and co-localized safety flags
      annots_df <- tryCatch(
        query_annotations_by_locus(pool, current_locus),
        error = function(e) data.frame()
      )

      safety_df <- tryCatch(
        query_safety_flags_by_locus(pool, current_phage, current_locus),
        error = function(e) data.frame()
      )

      # 1. Prominent Safety Alert Banner if flags exist
      safety_banner <- if (nrow(safety_df) > 0) {
        shiny::div(
          class = "mb-4",
          lapply(seq_len(nrow(safety_df)), function(i) {
            sf <- safety_df[i, ]
            sev <- tolower(sf$severity)
            alert_class <- if (sev == "critical") "alert-danger" else if (sev == "warning") "alert-warning" else "alert-info"
            badge_soft  <- if (sev == "critical") "badge-soft-danger" else if (sev == "warning") "badge-soft-warning" else "badge-soft-info"

            shiny::div(
              class = paste("alert d-flex align-items-start gap-3 p-3 mb-2 rounded-3 border", alert_class),
              role = "alert",
              shiny::div(
                class = "fs-4 text-danger mt-1",
                shiny::icon(if (sev == "critical") "exclamation-triangle" else "shield-alt")
              ),
              shiny::div(
                class = "flex-grow-1",
                shiny::div(
                  class = "d-flex align-items-center gap-2 mb-1 flex-wrap",
                  shiny::tags$strong(class = "text-uppercase fs-7 tracking-wide", paste("Safety Alert:", sf$flag_type)),
                  shiny::tags$span(class = paste("badge", badge_soft), toupper(sf$severity)),
                  if (!is.na(sf$database_source) && nzchar(sf$database_source)) {
                    shiny::tags$span(class = "badge badge-soft-neutral", sf$database_source)
                  }
                ),
                shiny::div(
                  class = "text-body fs-7",
                  shiny::tags$span(sf$description),
                  if (!is.na(sf$hit_accession) && nzchar(sf$hit_accession)) {
                    shiny::tags$span(class = "ms-2 font-monospace text-muted", paste0("[Hit: ", sf$hit_accession, "]"))
                  },
                  if (!is.na(sf$identity_pct)) {
                    shiny::tags$span(class = "ms-2 badge badge-soft-neutral", sprintf("%.1f%% Identity", sf$identity_pct))
                  },
                  if (!is.na(sf$coverage_pct)) {
                    shiny::tags$span(class = "ms-1 badge badge-soft-neutral", sprintf("%.1f%% Coverage", sf$coverage_pct))
                  },
                  if (!is.na(sf$evalue)) {
                    sf_eval_str <- if (sf$evalue == 0) "0.0" else sprintf("%.2e", sf$evalue)
                    shiny::tags$span(class = "ms-1 font-monospace text-muted", sprintf("(E-value: %s)", sf_eval_str))
                  }
                )
              )
            )
          })
        )
      } else {
        NULL
      }

      # 2. General Coordinates & Metadata Strip
      coords_strip <- shiny::div(
        class = "row g-2 mb-4 p-3 bg-light rounded-2 border text-secondary fs-7",
        shiny::div(
          class = "col-6 col-md-3",
          shiny::tags$span(class = "text-secondary d-block fs-8 text-uppercase fw-bold", "Genomic Coordinates"),
          shiny::tags$span(class = "font-monospace fw-bold text-main tabular-nums fs-6", sprintf("%s - %s bp", format(f$start_pos, big.mark = ","), format(f$end_pos, big.mark = ",")))
        ),
        shiny::div(
          class = "col-6 col-md-3",
          shiny::tags$span(class = "text-secondary d-block fs-8 text-uppercase fw-bold", "Length"),
          shiny::tags$span(class = "font-monospace fw-bold text-main tabular-nums fs-6", sprintf("%s bp (%d aa)", format(f$end_pos - f$start_pos, big.mark = ","), as.integer((f$end_pos - f$start_pos) / 3)))
        ),
        shiny::div(
          class = "col-6 col-md-3",
          shiny::tags$span(class = "text-secondary d-block fs-8 text-uppercase fw-bold", "Strand"),
          shiny::tags$span(
            class = paste("badge fs-7", if (f$strand == 1) "badge-soft-primary" else "badge-soft-warning"),
            if (f$strand == 1) "+ (Forward Strand)" else "- (Reverse Strand)"
          )
        ),
        shiny::div(
          class = "col-6 col-md-3",
          shiny::tags$span(class = "text-secondary d-block fs-8 text-uppercase fw-bold", "Biosafety Screening"),
          if (nrow(safety_df) > 0) {
            shiny::tags$span(class = "badge badge-soft-danger fs-7", paste(nrow(safety_df), "Active Flags"))
          } else {
            shiny::tags$span(class = "badge badge-soft-success fs-7", "Clear (No Safety Flags)")
          }
        )
      )

      # 3. Multi-Tool Comparison Tab
      annot_notes_df <- tryCatch(
        DBI::dbGetQuery(
          pool,
          "SELECT tool_source, notes FROM annotations WHERE feature_id = ?",
          params = list(f$feature_id)
        ),
        error = function(e) data.frame()
      )
      get_tool_notes <- function(tool_name) {
        if (nrow(annot_notes_df) == 0) return(NULL)
        m <- annot_notes_df[tolower(annot_notes_df$tool_source) == tolower(tool_name), , drop = FALSE]
        if (nrow(m) > 0 && !is.na(m$notes[1]) && nzchar(trimws(m$notes[1]))) {
          trimws(as.character(m$notes[1]))
        } else {
          NULL
        }
      }

      pharokka_row <- if (nrow(annots_df) > 0) annots_df[annots_df$tool_source == "pharokka", ] else data.frame()
      phold_row    <- if (nrow(annots_df) > 0) annots_df[annots_df$tool_source == "phold", ] else data.frame()
      phynteny_row <- if (nrow(annots_df) > 0) annots_df[annots_df$tool_source == "phynteny", ] else data.frame()
      genbank_row  <- if (nrow(annots_df) > 0) annots_df[annots_df$tool_source == "genbank", ] else data.frame()

      metric_info_icon <- function(tip_text) {
        bslib::tooltip(
          shiny::tags$span(
            class = "text-muted ms-1",
            style = "cursor: help;",
            shiny::icon("info-circle")
          ),
          tip_text,
          placement = "top"
        )
      }

      render_tool_metrics <- function(row_df, notes_str = NULL, tool_key = "pharokka") {
        has_row <- is.data.frame(row_df) && nrow(row_df) > 0
        bit_val <- if (has_row && "bitscore" %in% names(row_df) && !is.na(row_df$bitscore[1])) row_df$bitscore[1] else NA_real_
        eval_val <- if (has_row && "evalue" %in% names(row_df) && !is.na(row_df$evalue[1])) row_df$evalue[1] else NA_real_
        conf_val <- if (has_row && "confidence_score" %in% names(row_df) && !is.na(row_df$confidence_score[1])) row_df$confidence_score[1] else NA_real_
        metrics_list <- if (has_row && "metrics_json" %in% names(row_df) && !is.na(row_df$metrics_json[1]) && nzchar(trimws(row_df$metrics_json[1]))) {
          tryCatch(jsonlite::fromJSON(row_df$metrics_json[1], simplifyVector = TRUE), error = function(e) list())
        } else {
          list()
        }
        has_metrics <- is.list(metrics_list) && length(metrics_list) > 0
        is_redundant_auto_note <- has_metrics && !is.null(notes_str) &&
          grepl("^\\[(Pharokka|Phold|Phynteny)\\]\\s+", trimws(notes_str))
        has_notes <- !is.null(notes_str) && nzchar(trimws(notes_str)) && !is_redundant_auto_note

        if (is.na(bit_val) && is.na(eval_val) && is.na(conf_val) && !has_metrics && !has_notes) {
          return(NULL)
        }

        bit_tip <- switch(
          tool_key,
          "phold" = "3D structural alignment score (in bits) from Foldseek comparing ProstT5 3Di tokens against the Phold PHROG structure database.",
          "Sequence-alignment quality score (in bits) from MMseqs2 or PyHMMER profile-HMM hits against the PHROG database."
        )
        eval_tip <- switch(
          tool_key,
          "phold" = "Expected number of random 3Di structural alignments with this score or better in the Phold Foldseek database. Closer to 0 means higher significance.",
          "Expected number of random PHROG hits with this score or better in the Pharokka target database (m * n * 2^-S'). Closer to 0 means higher significance."
        )
        conf_tip <- switch(
          tool_key,
          "phold" = "Mean ProstT5 per-residue confidence (prostt5_confidence / 100, 0-100%) for translating amino acid sequence into 3Di structural tokens.",
          "phynteny" = "Softmax probability (0-100%) from Phynteny's Transformer model predicting PHROG functional category from surrounding gene order and strand.",
          "Normalized model confidence score (0-100%)."
        )

        metric_label_map <- c(
          method = "Method",
          pident = "Identity",
          fident = "Identity",
          qcov = "Query Cov",
          tcov = "Target Cov",
          top_hit = "Top Hit",
          tophit_protein = "Structure Hit",
          annotation_source = "Source",
          alntmscore = "TM-score",
          lddt = "lDDT",
          prostt5_confidence = "ProstT5 Conf.",
          phynteny_score = "Phynteny Score"
        )

        shiny::div(
          class = "mt-2 pt-2 border-top",
          if (!is.na(bit_val) || !is.na(eval_val)) {
            shiny::div(
              class = "d-flex gap-3 mb-2",
              if (!is.na(bit_val)) {
                shiny::div(
                  shiny::tags$small(class = "text-secondary fs-8 d-flex align-items-center fw-bold text-uppercase", "Bitscore", metric_info_icon(bit_tip)),
                  shiny::tags$span(class = "font-monospace fw-bold fs-7 text-main", sprintf("%.1f", bit_val))
                )
              },
              if (!is.na(eval_val)) {
                eval_str <- if (eval_val == 0) "0.0" else sprintf("%.2e", eval_val)
                shiny::div(
                  shiny::tags$small(class = "text-secondary fs-8 d-flex align-items-center fw-bold text-uppercase", "E-value", metric_info_icon(eval_tip)),
                  shiny::tags$span(class = "font-monospace fw-bold fs-7 text-main", eval_str)
                )
              }
            )
          },
          if (has_metrics) {
            shiny::div(
              class = "d-flex flex-wrap gap-1 mb-2",
              lapply(names(metrics_list), function(k) {
                lbl <- if (k %in% names(metric_label_map)) metric_label_map[[k]] else k
                shiny::tags$span(
                  class = "badge badge-soft-neutral font-monospace fs-8",
                  sprintf("%s: %s", lbl, as.character(metrics_list[[k]]))
                )
              })
            )
          },
          if (!is.na(conf_val)) {
            conf_pct <- sprintf("%.1f%%", conf_val * 100)
            shiny::div(
              class = "mb-2",
              shiny::div(
                class = "d-flex justify-content-between align-items-center mb-1",
                shiny::tags$small(class = "text-secondary fs-8 d-flex align-items-center fw-bold text-uppercase", "Confidence Score", metric_info_icon(conf_tip)),
                shiny::tags$span(class = "font-monospace fw-bold fs-7 text-main", conf_pct)
              ),
              shiny::div(
                class = "progress", style = "height: 6px;",
                shiny::div(
                  class = "progress-bar bg-primary",
                  role = "progressbar",
                  style = sprintf("width: %d%%;", as.integer(conf_val * 100)),
                  `aria-valuenow` = as.integer(conf_val * 100),
                  `aria-valuemin` = 0,
                  `aria-valuemax` = 100
                )
              )
            )
          },
          if (has_notes) {
            shiny::div(
              class = "mt-1",
              shiny::tags$small(class = "text-secondary fs-8 d-block fw-bold text-uppercase", "Notes"),
              shiny::tags$p(class = "text-muted fs-8 mb-0 text-break", notes_str)
            )
          }
        )
      }

      render_tool_block <- function(annotation_type, tool_badge, source_app, product, phrog_id, phrog_cat, metrics_ui = NULL, is_primary = FALSE, switch_btn_id = NULL) {
        has_data <- !is.null(product) && nzchar(product) && product != "-"
        shiny::div(
          class = "col-12 col-md-4",
          shiny::div(
            class = "card h-100 border rounded-3 p-3 bg-white shadow-xs",
            shiny::div(
              class = "d-flex justify-content-between align-items-center mb-2 pb-2 border-bottom flex-wrap gap-1",
              shiny::tags$span(class = "fw-bold text-main fs-7 text-uppercase tracking-wider", annotation_type),
              shiny::div(
                class = "d-flex align-items-center gap-1",
                if (isTRUE(is_primary)) {
                  shiny::tags$span(class = "badge badge-soft-success", "Primary Call")
                },
                shiny::tags$span(class = paste("badge", tool_badge), if (has_data) "Available" else "Not Annotated")
              )
            ),
            shiny::div(
              class = "mb-2",
              shiny::tags$small(class = "text-secondary text-uppercase fs-8 d-block fw-bold", "Source Application"),
              shiny::tags$span(class = paste("badge", tool_badge), source_app)
            ),
            if (has_data) {
              shiny::tagList(
                shiny::div(
                  class = "mb-2",
                  shiny::tags$small(class = "text-secondary text-uppercase fs-8 d-block fw-bold", "Predicted Product"),
                  shiny::tags$span(class = "fw-medium text-main fs-7", product)
                ),
                shiny::div(
                  class = "mb-2",
                  shiny::tags$small(class = "text-secondary text-uppercase fs-8 d-block fw-bold", "PHROG Family"),
                  shiny::div(
                    class = "d-flex align-items-center gap-2 mt-1",
                    shiny::tags$code(class = "font-monospace fs-7 text-primary", if (!is.null(phrog_id) && nzchar(phrog_id)) phrog_id else "-"),
                    if (!is.null(phrog_cat) && nzchar(phrog_cat) && phrog_cat != "unknown function") {
                      cat_cls <- get_phrog_badge_class(phrog_cat)
                      shiny::tags$span(class = paste("badge badge-phrog", cat_cls), phrog_cat)
                    } else if (!is.null(phrog_id) && nzchar(phrog_id)) {
                      shiny::tags$span(class = "badge badge-soft-neutral", "unknown function")
                    } else {
                      shiny::tags$span(class = "badge badge-soft-neutral", "Unassigned")
                    }
                  )
                ),
                metrics_ui,
                if (!isTRUE(is_primary) && !is.null(switch_btn_id) && nzchar(switch_btn_id)) {
                  shiny::tags$button(
                    id = session$ns(switch_btn_id),
                    class = "btn btn-xs btn-outline-primary action-button mt-3 w-100 d-inline-flex align-items-center justify-content-center gap-1",
                    shiny::icon("check"),
                    "Set as Primary"
                  )
                }
              )
            } else {
              shiny::div(
                class = "text-muted fs-7 py-3 text-center fst-italic",
                paste("No", tolower(annotation_type), "predictions pulled from", source_app, "for this locus.")
              )
            }
          )
        )
      }

      pk_prod <- if (nrow(pharokka_row) > 0) pharokka_row$product[1] else if (nrow(genbank_row) > 0) genbank_row$product[1] else f$product
      pk_id   <- if (nrow(pharokka_row) > 0) pharokka_row$phrog_id[1] else f$phrog_id
      pk_cat  <- if (nrow(pharokka_row) > 0) pharokka_row$phrog_category[1] else f$phrog_category
      pk_source <- if (nrow(pharokka_row) > 0) {
        "Pharokka (HMMER / MMseqs2)"
      } else if (nrow(genbank_row) > 0) {
        "GenBank (.gbk import)"
      } else if (!is.null(pk_prod) && nzchar(pk_prod) && pk_prod != "-") {
        "Primary Feature Record"
      } else {
        "None"
      }
      pk_primary <- (nrow(pharokka_row) > 0 && !is.na(pharokka_row$is_primary[1]) && pharokka_row$is_primary[1] == 1) ||
                    (nrow(pharokka_row) == 0 && nrow(genbank_row) > 0 && !is.na(genbank_row$is_primary[1]) && genbank_row$is_primary[1] == 1)
      pk_metrics <- render_tool_metrics(
        if (nrow(pharokka_row) > 0) pharokka_row else genbank_row,
        if (nrow(pharokka_row) > 0) get_tool_notes("pharokka") else get_tool_notes("genbank"),
        tool_key = if (nrow(pharokka_row) > 0) "pharokka" else "genbank"
      )
      pk_tool_key <- if (nrow(pharokka_row) > 0) "pharokka" else if (nrow(genbank_row) > 0) "genbank" else NULL
      pk_btn_id <- if (!is.null(pk_tool_key)) paste0("btn_set_primary_", pk_tool_key) else NULL
      col_pharokka <- render_tool_block("Sequence", "badge-soft-primary", pk_source, pk_prod, pk_id, pk_cat, pk_metrics, is_primary = pk_primary, switch_btn_id = pk_btn_id)

      phold_prod <- if (nrow(phold_row) > 0) phold_row$product[1] else NULL
      phold_id   <- if (nrow(phold_row) > 0) phold_row$phrog_id[1] else NULL
      phold_cat  <- if (nrow(phold_row) > 0) phold_row$phrog_category[1] else NULL
      phold_source <- if (nrow(phold_row) > 0) "Phold (Foldseek / ProstT5)" else "Phold (No prediction)"
      phold_primary <- nrow(phold_row) > 0 && !is.na(phold_row$is_primary[1]) && phold_row$is_primary[1] == 1
      phold_metrics <- render_tool_metrics(phold_row, get_tool_notes("phold"), tool_key = "phold")
      col_phold <- render_tool_block("Structure", "badge-soft-info", phold_source, phold_prod, phold_id, phold_cat, phold_metrics, is_primary = phold_primary, switch_btn_id = if (nrow(phold_row) > 0) "btn_set_primary_phold" else NULL)

      phyn_prod <- if (nrow(phynteny_row) > 0) phynteny_row$product[1] else NULL
      phyn_id   <- if (nrow(phynteny_row) > 0) phynteny_row$phrog_id[1] else NULL
      phyn_cat  <- if (nrow(phynteny_row) > 0) phynteny_row$phrog_category[1] else NULL
      phyn_source <- if (nrow(phynteny_row) > 0) "Phynteny (Syntenic Transformer)" else "Phynteny (No prediction)"
      phyn_primary <- nrow(phynteny_row) > 0 && !is.na(phynteny_row$is_primary[1]) && phynteny_row$is_primary[1] == 1
      phyn_metrics <- render_tool_metrics(phynteny_row, get_tool_notes("phynteny"), tool_key = "phynteny")
      col_phynteny <- render_tool_block("Synteny", "badge-soft-success", phyn_source, phyn_prod, phyn_id, phyn_cat, phyn_metrics, is_primary = phyn_primary, switch_btn_id = if (nrow(phynteny_row) > 0) "btn_set_primary_phynteny" else NULL)

      phrog_choices <- if (exists("get_phrog_color_map", mode = "function")) {
        c("Auto-infer from product" = "", stats::setNames(names(get_phrog_color_map()), names(get_phrog_color_map())))
      } else {
        c("Auto-infer from product" = "", "unknown function" = "unknown function")
      }
      cur_prod_val <- if (!is.null(f$product) && !is.na(f$product)) as.character(f$product[1]) else ""
      cur_cat_val <- if (!is.null(f$phrog_category) && !is.na(f$phrog_category)) as.character(f$phrog_category[1]) else ""
      if (!(cur_cat_val %in% phrog_choices)) cur_cat_val <- ""

      manual_curation_card <- shiny::div(
        class = "card border rounded-3 p-3 bg-white shadow-xs mb-3",
        shiny::div(
          class = "d-flex justify-content-between align-items-center mb-2 flex-wrap gap-2",
          shiny::tags$h6(class = "mb-0 fw-bold text-main d-flex align-items-center gap-2", shiny::icon("pen"), "Manual Annotation Curation"),
          shiny::tags$span(class = "text-muted fs-8", "Saves as primary 'curated' call and records in Annotation History")
        ),
        bslib::layout_columns(
          col_widths = c(5, 4, 3),
          shiny::textInput(session$ns("manual_curate_product"), "Product Description *", value = cur_prod_val, placeholder = "e.g. terminase large subunit"),
          shiny::selectInput(session$ns("manual_curate_category"), "PHROG Functional Category", choices = phrog_choices, selected = cur_cat_val),
          shiny::textInput(session$ns("manual_curate_notes"), "Notes", value = "", placeholder = "Optional curator note")
        ),
        shiny::div(
          class = "d-flex justify-content-end gap-2 mt-1",
          shiny::actionButton(
            session$ns("btn_save_manual_annot"),
            "Save Manual Annotation",
            class = "btn btn-sm btn-primary",
            icon = shiny::icon("save")
          )
        )
      )

      tab_multi_tool <- bslib::nav_panel(
        title = shiny::div(class = "d-flex align-items-center gap-1", shiny::icon("columns"), "Annotation Consensus"),
        value = "tab_multi_tool",
        shiny::div(
          class = "p-3",
          manual_curation_card,
          shiny::p(
            class = "text-muted fs-7 mb-3",
            "Side-by-side comparison across the three annotation types \u2014 Sequence, Structure, and Synteny \u2014 showing the source application each annotation was pulled from."
          ),
          shiny::div(
            class = "row g-3",
            col_pharokka,
            col_phold,
            col_phynteny
          )
        )
      )

      # 4. 3D Structure & Mol* Viewer Tab
      cur_pref_src <- shiny::isolate(input$structure_preferred_source)
      if (is.null(cur_pref_src) || !nzchar(cur_pref_src)) cur_pref_src <- "auto"

      tab_3d_structure <- bslib::nav_panel(
        title = shiny::div(class = "d-flex align-items-center gap-1", shiny::icon("cube"), "3D Structure"),
        value = "tab_3d_structure",
        shiny::div(
          class = "p-3",
          shiny::div(
            class = "d-flex justify-content-between align-items-center mb-3 flex-wrap gap-2",
            shiny::div(
              shiny::tags$h6(class = "mb-1 fw-bold text-main", "3D Protein Structure Viewer"),
              shiny::p(class = "text-muted fs-7 mb-0", "Interactive 3D visualization from local models, structural homologs (PDB / AlphaFold), or de novo folding.")
            ),
            shiny::div(
              class = "d-flex gap-2 align-items-center flex-wrap",
              shiny::div(
                style = "width: 290px;",
                shiny::selectInput(
                  inputId = session$ns("structure_preferred_source"),
                  label = NULL,
                  choices = c(
                    "Auto (Local -> Homologs -> ESMFold)" = "auto",
                    "Homologs only (PDB / AlphaFold / UniProt)" = "pdb",
                    "De novo folding only (ESMFold, 20-400 aa)" = "esmfold"
                  ),
                  selected = cur_pref_src,
                  width = "290px"
                )
              ),
              shiny::uiOutput(session$ns("structure_external_link_ui"))
            )
          ),
          shiny::uiOutput(session$ns("molstar_viewer_ui"))
        )
      )

      # 5. Alternative Starts & RBS Explorer Tab
      tab_alt_starts <- bslib::nav_panel(
        title = shiny::div(class = "d-flex align-items-center gap-1", shiny::icon("dna"), "Alternative Starts & RBS"),
        value = "tab_alt_starts",
        shiny::div(
          class = "p-3",
          shiny::div(
            class = "d-flex justify-content-between align-items-center mb-3 flex-wrap gap-2",
            shiny::div(
              shiny::tags$h6(class = "mb-1 fw-bold text-main", "Gene Initiation & Alternative Start Codon Explorer"),
              shiny::p(class = "text-muted fs-7 mb-0", "Evaluate coding potential, scan in-frame start codons (ATG/GTG/TTG), inspect Shine-Dalgarno RBS spacing, and test isoforms in BLAST.")
            ),
            shiny::tags$span(class = "badge badge-soft-primary", "Table 11 (Bacterial/Phage)")
          ),
          shiny::uiOutput(session$ns("alt_starts_ui"))
        )
      )

      # 6. NCBI BLAST & Curation Tab
      tab_blast_curation <- bslib::nav_panel(
        title = shiny::div(class = "d-flex align-items-center gap-1", shiny::icon("search"), "BLAST & Curation"),
        value = "tab_blast_curation",
        shiny::div(
          class = "p-3",
          shiny::div(
            class = "d-flex justify-content-between align-items-center mb-3 flex-wrap gap-2",
            shiny::div(
              shiny::tags$h6(class = "mb-1 fw-bold text-main", "Live NCBI BLAST & Annotation Overwrite"),
              shiny::p(class = "text-muted fs-7 mb-0", "Query NCBI remote BLAST (blastp via ClusteredNR or blastn) to discover homologous sequences and commit curated annotations directly to SQLite.")
            ),
            shiny::div(
              class = "d-flex align-items-center gap-2 flex-wrap",
              shiny::selectInput(
                inputId = session$ns("blast_program_select"),
                label = NULL,
                choices = c(
                  "blastp (Protein -> Protein)" = "blastp",
                  "blastn (Nucleotide -> NT)" = "blastn"
                ),
                selected = "blastp",
                width = "220px"
              ),
              shiny::selectInput(
                inputId = session$ns("blast_db_select"),
                label = NULL,
                choices = c(
                  "ClusteredNR (Fast, Non-Redundant)" = "nr_cluster_seq",
                  "SwissProt (Fastest)" = "swissprot",
                  "RefSeq Protein (Balanced)" = "refseq_protein",
                  "Non-Redundant / NR (Deep)" = "nr",
                  "PDB Structures" = "pdb"
                ),
                selected = "nr_cluster_seq",
                width = "310px"
              ),
              shiny::selectInput(
                inputId = session$ns("blast_max_hits"),
                label = NULL,
                choices = c(
                  "5 hits" = "5",
                  "10 hits" = "10",
                  "25 hits" = "25",
                  "50 hits" = "50",
                  "100 hits" = "100"
                ),
                selected = "10",
                width = "110px"
              ),
              shiny::tags$button(
                id = session$ns("btn_run_blast"),
                class = "btn btn-sm btn-outline-primary action-button d-inline-flex align-items-center gap-2",
                shiny::icon("bolt"),
                "Run BLAST"
              )
            )
          ),
          shiny::uiOutput(session$ns("blast_query_banner")),
          shiny::uiOutput(session$ns("blast_results_ui"))
        )
      )

      # 7. Sequence Inspector Tab
      has_aa <- isTRUE(!is.na(f$aa_seq) && nzchar(trimws(f$aa_seq)))
      has_nt <- isTRUE(!is.na(f$nt_seq) && nzchar(trimws(f$nt_seq)))

      tab_sequence_inspector <- bslib::nav_panel(
        title = shiny::div(class = "d-flex align-items-center gap-1", shiny::icon("file-alt"), "Sequences"),
        shiny::div(
          class = "p-3",
          bslib::navset_card_tab(
            title = NULL,
            if (has_aa) {
              bslib::nav_panel(
                title = paste("Amino Acid (", nchar(f$aa_seq), "aa)"),
                shiny::tags$div(
                  class = "seq-inspector-card",
                  shiny::tags$div(
                    class = "seq-header",
                    shiny::tags$span("Protein Sequence (FASTA)"),
                    shiny::tags$span(paste(nchar(trimws(f$aa_seq)), "residues"))
                  ),
                  shiny::tags$div(class = "seq-body", trimws(f$aa_seq))
                )
              )
            },
            if (has_nt) {
              bslib::nav_panel(
                title = paste("Nucleotide CDS (", nchar(f$nt_seq), "bp)"),
                shiny::tags$div(
                  class = "seq-inspector-card",
                  shiny::tags$div(
                    class = "seq-header",
                    shiny::tags$span("Coding DNA Sequence (CDS)"),
                    shiny::tags$span(paste(nchar(trimws(f$nt_seq)), "bases"))
                  ),
                  shiny::tags$div(class = "seq-body", trimws(f$nt_seq))
                )
              )
            }
          )
        )
      )

      # 8. Conditional Flags Tab (only if feature has >= 1 flag)
      has_safety_flag <- nrow(safety_df) > 0

      alt_df_flags <- alt_starts_data()
      longer_alts_df <- data.frame()
      if (is.data.frame(alt_df_flags) && nrow(alt_df_flags) > 0 && any(alt_df_flags$is_current)) {
        curr_aa_len <- alt_df_flags$protein_len[alt_df_flags$is_current][1]
        if (!is.na(curr_aa_len)) {
          longer_alts_df <- alt_df_flags[!alt_df_flags$is_current & !is.na(alt_df_flags$protein_len) & alt_df_flags$protein_len > curr_aa_len, , drop = FALSE]
        }
      }
      has_longer_alt <- nrow(longer_alts_df) > 0

      # Unified Feature Flags (single source of truth via compute_phage_feature_flags)
      f_flag_row <- f
      f_flag_row$flag_type <- if (has_safety_flag) paste(unique(safety_df$flag_type), collapse = ",") else NA_character_
      f_flag_row$safety_severity <- if (has_safety_flag) safety_df$severity[1] else NA_character_
      f_flag_res <- tryCatch(
        compute_phage_feature_flags(pool, f$phage_id, f_flag_row)[[as.character(f$feature_id)]],
        error = function(e) list(flag_keys = character(0), flag_count = 0L, seq_qc_issues = character(0), has_manual_decision = FALSE)
      )
      active_keys <- if (!is.null(f_flag_res$flag_keys)) f_flag_res$flag_keys else character(0)
      show_safety_card <- "biosafety" %in% active_keys && has_safety_flag
      show_alt_card <- "longer_alt_start" %in% active_keys && nrow(longer_alts_df) > 0
      show_disagree_card <- "tool_disagreement" %in% active_keys
      show_qc_card <- "seq_qc" %in% active_keys && length(f_flag_res$seq_qc_issues) > 0
      show_hypo_card <- "hypothetical" %in% active_keys

      tool_annots_only <- if (nrow(annots_df) > 0) {
        annots_df[tolower(annots_df$tool_source) %in% c("pharokka", "phold", "phynteny"), , drop = FALSE]
      } else {
        data.frame()
      }

      flag_count <- length(active_keys)
      tab_flags <- if (flag_count > 0L) {
        bslib::nav_panel(
          title = shiny::div(
            class = "d-flex align-items-center gap-1",
            shiny::icon("flag"),
            "Flags",
            shiny::tags$span(class = "badge badge-soft-danger ms-1", flag_count)
          ),
          value = "tab_flags",
          shiny::div(
            class = "p-3 d-flex flex-column gap-3",
            shiny::div(
              class = "d-flex justify-content-between align-items-center flex-wrap gap-2",
              shiny::tags$span(class = "text-muted fs-7", sprintf("%d active flag(s) for %s. Resolve or mark reviewed to clear.", flag_count, f$locus_tag)),
              shiny::actionButton(
                session$ns("btn_dismiss_flag_all"),
                "Dismiss All Flags",
                class = "btn btn-xs btn-outline-secondary",
                icon = shiny::icon("check-double")
              )
            ),
            if (show_safety_card) {
              shiny::div(
                class = "card border-danger-subtle rounded-3 p-3 bg-white shadow-xs",
                shiny::div(
                  class = "d-flex justify-content-between align-items-center mb-2 flex-wrap gap-2",
                  shiny::tags$h6(class = "mb-0 fw-bold text-danger d-flex align-items-center gap-2", shiny::icon("shield-alt"), "Biosafety Alerts"),
                  shiny::div(
                    class = "d-flex align-items-center gap-2",
                    shiny::tags$span(class = "badge badge-soft-danger", paste(nrow(safety_df), "Alert(s)")),
                    shiny::actionButton(session$ns("btn_dismiss_flag_biosafety"), "Mark Reviewed", class = "btn btn-xs btn-outline-secondary", icon = shiny::icon("check"))
                  )
                ),
                shiny::tags$ul(
                  class = "mb-0 ps-3 fs-7",
                  lapply(seq_len(nrow(safety_df)), function(i) {
                    sf <- safety_df[i, ]
                    shiny::tags$li(
                      shiny::tags$strong(toupper(sf$flag_type)),
                      sprintf(" (%s): %s", sf$severity, sf$description)
                    )
                  })
                )
              )
            },
            if (show_alt_card) {
              max_delta <- max(longer_alts_df$protein_len - curr_aa_len, na.rm = TRUE)
              shiny::div(
                class = "card border-warning-subtle rounded-3 p-3 bg-white shadow-xs",
                shiny::div(
                  class = "d-flex justify-content-between align-items-center mb-2 flex-wrap gap-2",
                  shiny::tags$h6(class = "mb-0 fw-bold text-warning-emphasis d-flex align-items-center gap-2", shiny::icon("dna"), "Longer Alternative Start Available"),
                  shiny::div(
                    class = "d-flex align-items-center gap-2",
                    shiny::actionButton(session$ns("btn_dismiss_flag_longer_alt_start"), "Keep Current Start", class = "btn btn-xs btn-outline-secondary", icon = shiny::icon("check")),
                    shiny::actionButton(
                      session$ns("btn_jump_tab_alt_starts"),
                      "Open Alternative Starts",
                      class = "btn btn-xs btn-outline-primary",
                      icon = shiny::icon("arrow-right")
                    )
                  )
                ),
                shiny::p(
                  class = "fs-7 text-muted mb-0",
                  sprintf(
                    "Found %d upstream in-frame alternative start candidate(s) extending the predicted protein by up to +%d aa (current length: %d aa).",
                    nrow(longer_alts_df), max_delta, curr_aa_len
                  )
                )
              )
            },
            if (show_disagree_card) {
              shiny::div(
                class = "card border-info-subtle rounded-3 p-3 bg-white shadow-xs",
                shiny::div(
                  class = "d-flex justify-content-between align-items-center mb-2 flex-wrap gap-2",
                  shiny::tags$h6(class = "mb-0 fw-bold text-info-emphasis d-flex align-items-center gap-2", shiny::icon("columns"), "Multi-Tool Annotation Disagreement"),
                  shiny::div(
                    class = "d-flex align-items-center gap-2",
                    shiny::actionButton(
                      session$ns("btn_confirm_primary_call"),
                      "Confirm Current Primary",
                      class = "btn btn-xs btn-outline-success",
                      icon = shiny::icon("check")
                    ),
                    shiny::actionButton(
                      session$ns("btn_jump_tab_consensus"),
                      "Compare in Annotation Consensus",
                      class = "btn btn-xs btn-outline-primary",
                      icon = shiny::icon("arrow-right")
                    )
                  )
                ),
                shiny::tags$ul(
                  class = "mb-0 ps-3 fs-7",
                  lapply(seq_len(nrow(tool_annots_only)), function(i) {
                    tr <- tool_annots_only[i, ]
                    shiny::tags$li(
                      shiny::tags$strong(toupper(tr$tool_source)), ": ", tr$product
                    )
                  })
                )
              )
            },
            if (show_qc_card) {
              shiny::div(
                class = "card border-danger-subtle rounded-3 p-3 bg-white shadow-xs",
                shiny::div(
                  class = "d-flex justify-content-between align-items-center mb-2 flex-wrap gap-2",
                  shiny::tags$h6(class = "mb-0 fw-bold text-danger d-flex align-items-center gap-2", shiny::icon("exclamation-triangle"), "Sequence QC Alert"),
                  shiny::actionButton(session$ns("btn_dismiss_flag_seq_qc"), "Mark Reviewed", class = "btn btn-xs btn-outline-secondary", icon = shiny::icon("check"))
                ),
                shiny::tags$ul(
                  class = "mb-0 ps-3 fs-7",
                  lapply(f_flag_res$seq_qc_issues, function(msg) shiny::tags$li(msg))
                )
              )
            },
            if (show_hypo_card) {
              shiny::div(
                class = "card border-secondary-subtle rounded-3 p-3 bg-white shadow-xs",
                shiny::div(
                  class = "d-flex justify-content-between align-items-center mb-2 flex-wrap gap-2",
                  shiny::tags$h6(class = "mb-0 fw-bold text-main d-flex align-items-center gap-2", shiny::icon("question-circle"), "Unannotated Hypothetical Protein"),
                  shiny::div(
                    class = "d-flex align-items-center gap-2",
                    shiny::actionButton(
                      session$ns("btn_confirm_hypothetical_flag"),
                      "Confirm Hypothetical & Clear Flag",
                      class = "btn btn-xs btn-outline-success",
                      icon = shiny::icon("check")
                    ),
                    shiny::actionButton(
                      session$ns("btn_jump_tab_consensus"),
                      "Annotate Manually",
                      class = "btn btn-xs btn-outline-primary",
                      icon = shiny::icon("pen")
                    )
                  )
                ),
                shiny::p(
                  class = "fs-7 text-muted mb-0",
                  "No functional annotation beyond 'hypothetical protein' has been curated yet. Run BLAST, enter a manual annotation, or confirm it is staying hypothetical to clear this flag."
                )
              )
            }
          )
        )
      } else {
        NULL
      }

      tab_cds_evidence <- bslib::nav_panel(
        title = shiny::div(class = "d-flex align-items-center gap-1", shiny::icon("sliders-h"), "Dynamic Consensus"),
        value = "tab_cds_evidence",
        shiny::div(class = "p-3", mod_cds_inspector_ui(session$ns("cds_inspector")))
      )

      # 9. Annotation History Tab
      hist_df <- tryCatch(
        query_annotation_history(pool, f$feature_id),
        error = function(e) data.frame()
      )

      tab_history <- bslib::nav_panel(
        title = shiny::div(class = "d-flex align-items-center gap-1", shiny::icon("history"), "Annotation History"),
        value = "tab_history",
        shiny::div(
          class = "p-3",
          shiny::div(
            class = "d-flex justify-content-between align-items-center mb-3 flex-wrap gap-2",
            shiny::div(
              shiny::tags$h6(class = "mb-1 fw-bold text-main", "Curation & Coordinate Audit Trail"),
              shiny::p(class = "text-muted fs-7 mb-0", "Chronological snapshots of annotation and start-site changes. Rewind to restore any previous state.")
            ),
            shiny::tags$span(class = "badge badge-soft-neutral", sprintf("%d snapshot(s)", nrow(hist_df)))
          ),
          if (nrow(hist_df) == 0) {
            ui_empty_state(
              title = "No History Snapshots",
              description = "No curation or coordinate changes have been recorded for this feature yet.",
              icon_name = "history"
            )
          } else {
            hist_rows <- lapply(seq_len(nrow(hist_df)), function(i) {
              hr <- hist_df[i, ]
              coord_str <- if (!is.na(hr$start_pos) && !is.na(hr$end_pos)) {
                st_ch <- if (!is.na(hr$strand) && hr$strand == -1L) "-" else "+"
                sprintf("%s..%s (%s)", format(hr$start_pos, big.mark = ","), format(hr$end_pos, big.mark = ","), st_ch)
              } else {
                "-"
              }
              btn_rw_id <- session$ns(paste0("history_rewind_", hr$history_id))
              shiny::tags$tr(
                shiny::tags$td(class = "font-monospace fs-8 text-muted fw-semibold", paste0("#", hr$history_id)),
                shiny::tags$td(class = "font-monospace fs-8 text-muted", if (!is.na(hr$created_at) && nzchar(hr$created_at)) hr$created_at else "-"),
                shiny::tags$td(shiny::tags$span(class = "badge badge-soft-primary", hr$action_type)),
                shiny::tags$td(shiny::tags$span(class = "badge badge-soft-neutral", if (!is.na(hr$tool_source)) hr$tool_source else "-")),
                shiny::tags$td(class = "fs-7 fw-medium", if (!is.na(hr$product)) hr$product else "-"),
                shiny::tags$td(class = "font-monospace fs-8", coord_str),
                shiny::tags$td(class = "fs-8 text-muted", if (!is.na(hr$notes) && nzchar(hr$notes)) hr$notes else "-"),
                shiny::tags$td(
                  class = "text-end",
                  shiny::tags$button(
                    id = btn_rw_id,
                    class = "btn btn-xs btn-outline-warning action-button d-inline-flex align-items-center gap-1",
                    shiny::icon("undo"),
                    "Rewind"
                  )
                )
              )
            })

            shiny::tags$div(
              class = "table-responsive border rounded-3 bg-white shadow-xs",
              shiny::tags$table(
                class = "table table-hover align-middle mb-0 fs-7",
                shiny::tags$thead(
                  class = "table-light fs-8 text-uppercase tracking-wider",
                  shiny::tags$tr(
                    shiny::tags$th("#"),
                    shiny::tags$th("Date / Time"),
                    shiny::tags$th("Action"),
                    shiny::tags$th("Source"),
                    shiny::tags$th("Product"),
                    shiny::tags$th("Coordinates"),
                    shiny::tags$th("Notes"),
                    shiny::tags$th(class = "text-end", "Restore")
                  )
                ),
                shiny::tags$tbody(hist_rows)
              )
            )
          }
        )
      )

      nav_panels <- Filter(Negate(is.null), list(
        tab_multi_tool,
        tab_cds_evidence,
        tab_flags,
        tab_3d_structure,
        tab_alt_starts,
        tab_blast_curation,
        tab_sequence_inspector,
        tab_history
      ))

      shiny::tags$div(
        inspector_nav_bar,
        safety_banner,
        coords_strip,
        bslib::card(
          class = "mb-4 border shadow-none",
          bslib::card_body(
            class = "p-0",
            do.call(bslib::navset_card_tab, c(list(id = session$ns("protein_detail_tabs")), nav_panels))
          )
        )
      )
    })

    # Manual annotation save observer
    shiny::observeEvent(input$btn_save_manual_annot, {
      f <- inspector_feature()
      if (is.null(f)) return()
      prod_val <- if (is.null(input$manual_curate_product)) "" else trimws(as.character(input$manual_curate_product))
      if (!nzchar(prod_val)) {
        shiny::showNotification("Product description cannot be empty.", type = "warning", session = session)
        return()
      }
      cat_val <- if (!is.null(input$manual_curate_category) && nzchar(trimws(input$manual_curate_category))) {
        trimws(input$manual_curate_category)
      } else {
        NULL
      }
      note_val <- if (!is.null(input$manual_curate_notes) && nzchar(trimws(input$manual_curate_notes))) {
        trimws(input$manual_curate_notes)
      } else {
        "User-curated manually"
      }
      ok <- tryCatch({
        curate_feature_annotation(
          pool = pool,
          locus_tag = f$locus_tag,
          chosen_product = prod_val,
          notes = note_val,
          phrog_category = cat_val
        )
        TRUE
      }, error = function(e) {
        shiny::showNotification(paste("Failed to save manual annotation:", e$message), type = "error", session = session)
        FALSE
      })
      if (isTRUE(ok)) {
        curation_trigger(curation_trigger() + 1)
        shiny::showNotification(sprintf("Saved manual annotation '%s' for %s.", prod_val, f$locus_tag), type = "message", session = session)
      }
    }, ignoreInit = TRUE)

    # Flag dismissal & hypothetical confirmation observers
    lapply(c("all", "biosafety", "longer_alt_start", "seq_qc"), function(fkey) {
      btn_id <- paste0("btn_dismiss_flag_", fkey)
      shiny::observeEvent(input[[btn_id]], {
        f <- inspector_feature()
        if (is.null(f)) return()
        ok <- tryCatch({
          dismiss_feature_flag(pool, f$feature_id, f$phage_id, flag_key = fkey, notes = "Reviewed in Pharos Inspector")
          TRUE
        }, error = function(e) {
          shiny::showNotification(paste("Failed to dismiss flag:", e$message), type = "error", session = session)
          FALSE
        })
        if (isTRUE(ok)) {
          curation_trigger(curation_trigger() + 1)
          shiny::showNotification(sprintf("Cleared '%s' flag for %s.", fkey, f$locus_tag), type = "message", session = session)
        }
      }, ignoreInit = TRUE)
    })

    shiny::observeEvent(input$btn_confirm_hypothetical_flag, {
      f <- inspector_feature()
      if (is.null(f)) return()
      ok <- tryCatch({
        dismiss_feature_flag(pool, f$feature_id, f$phage_id, flag_key = "hypothetical", notes = "Confirmed hypothetical protein")
        TRUE
      }, error = function(e) {
        shiny::showNotification(paste("Failed to confirm hypothetical:", e$message), type = "error", session = session)
        FALSE
      })
      if (isTRUE(ok)) {
        curation_trigger(curation_trigger() + 1)
        shiny::showNotification(sprintf("Confirmed %s as hypothetical and cleared flag.", f$locus_tag), type = "message", session = session)
      }
    }, ignoreInit = TRUE)

    # Stepper navigation observers (Prev / Next / Next Flagged)
    shiny::observeEvent(input$btn_prev_feature, {
      df <- features_filtered()
      if (nrow(df) == 0) return()
      cur_loc <- current_selected_locus()
      idx <- which(df$locus_tag == cur_loc)[1]
      if (is.na(idx)) idx <- 1L
      target_idx <- if (idx > 1L) idx - 1L else nrow(df)
      current_selected_locus(df$locus_tag[target_idx])
    }, ignoreInit = TRUE)

    shiny::observeEvent(input$btn_next_feature, {
      df <- features_filtered()
      if (nrow(df) == 0) return()
      cur_loc <- current_selected_locus()
      idx <- which(df$locus_tag == cur_loc)[1]
      if (is.na(idx)) idx <- 0L
      target_idx <- if (idx < nrow(df)) idx + 1L else 1L
      current_selected_locus(df$locus_tag[target_idx])
    }, ignoreInit = TRUE)

    shiny::observeEvent(input$btn_next_flagged_feature, {
      df <- raw_features_data()
      if (nrow(df) == 0) return()
      f_map <- tryCatch(compute_phage_feature_flags(pool, df$phage_id[1], df), error = function(e) list())
      flagged_idx <- which(vapply(as.character(df$feature_id), function(fid_str) {
        info <- f_map[[fid_str]]
        !is.null(info) && info$flag_count > 0L
      }, logical(1)))
      if (length(flagged_idx) == 0L) {
        shiny::showNotification("All features are clear -- zero remaining flags!", type = "message", session = session)
        return()
      }
      cur_loc <- current_selected_locus()
      cur_idx <- which(df$locus_tag == cur_loc)[1]
      if (is.na(cur_idx)) cur_idx <- 0L
      next_hits <- flagged_idx[flagged_idx > cur_idx]
      target_idx <- if (length(next_hits) > 0L) next_hits[1] else flagged_idx[1]
      current_selected_locus(df$locus_tag[target_idx])
    }, ignoreInit = TRUE)

    # Jump shortcuts from Flags tab
    shiny::observeEvent(input$btn_jump_tab_alt_starts, {
      bslib::nav_select("protein_detail_tabs", selected = "tab_alt_starts", session = session)
    }, ignoreInit = TRUE)

    shiny::observeEvent(input$btn_jump_tab_consensus, {
      bslib::nav_select("protein_detail_tabs", selected = "tab_multi_tool", session = session)
    }, ignoreInit = TRUE)

    shiny::observeEvent(input$btn_confirm_primary_call, {
      f <- inspector_feature()
      if (is.null(f)) return()
      annots_df <- tryCatch(query_annotations_by_locus(pool, f$locus_tag), error = function(e) data.frame())
      prim <- if (nrow(annots_df) > 0) annots_df[!is.na(annots_df$is_primary) & annots_df$is_primary == 1, , drop = FALSE] else data.frame()
      if (nrow(prim) == 0) return()
      t_src <- prim$tool_source[1]
      ok <- tryCatch({
        set_primary_tool_annotation(pool, f$feature_id, t_src)
        TRUE
      }, error = function(e) {
        shiny::showNotification(paste("Failed to confirm primary call:", e$message), type = "error", session = session)
        FALSE
      })
      if (isTRUE(ok)) {
        curation_trigger(curation_trigger() + 1)
        shiny::showNotification(sprintf("Confirmed '%s' (%s) as primary annotation.", prim$product[1], t_src), type = "message", session = session)
      }
    }, ignoreInit = TRUE)

    # Manual "Set as Primary" observers for Sequence / Structure / Synteny cards
    lapply(c("pharokka", "genbank", "phold", "phynteny"), function(t_src) {
      btn_name <- paste0("btn_set_primary_", t_src)
      shiny::observeEvent(input[[btn_name]], {
        f <- inspector_feature()
        if (is.null(f)) return()
        ok <- tryCatch({
          set_primary_tool_annotation(pool, f$feature_id, t_src)
          TRUE
        }, error = function(e) {
          shiny::showNotification(paste("Failed to switch primary call:", e$message), type = "error", session = session)
          FALSE
        })
        if (isTRUE(ok)) {
          curation_trigger(curation_trigger() + 1)
          shiny::showNotification(sprintf("Primary call for %s switched to %s.", f$locus_tag, t_src), type = "message", session = session)
        }
      }, ignoreInit = TRUE)
    })

    # Rewind observers for Annotation History tab
    shiny::observe({
      curation_trigger()
      f <- inspector_feature()
      if (is.null(f)) return()
      hist_df <- tryCatch(query_annotation_history(pool, f$feature_id), error = function(e) data.frame())
      if (nrow(hist_df) == 0) return()

      already_reg <- shiny::isolate(registered_rewind_ids())
      new_ids <- setdiff(as.character(hist_df$history_id), already_reg)
      if (length(new_ids) == 0) return()

      lapply(new_ids, function(hid_str) {
        btn_name <- paste0("history_rewind_", hid_str)
        shiny::observeEvent(input[[btn_name]], {
          ok <- tryCatch({
            rewind_annotation_history(pool, as.integer(hid_str))
            TRUE
          }, error = function(e) {
            shiny::showNotification(paste("Rewind failed:", e$message), type = "error", session = session)
            FALSE
          })
          if (isTRUE(ok)) {
            curation_trigger(curation_trigger() + 1)
            shiny::showNotification(
              sprintf("Rewound annotation to snapshot #%s.", hid_str),
              type = "message",
              session = session
            )
          }
        }, ignoreInit = TRUE)
      })

      registered_rewind_ids(c(already_reg, new_ids))
    })

    # --------------------------------------------------------------------------
    # 3D Structure & Mol* Viewer Observer and UI
    # --------------------------------------------------------------------------
    shiny::observeEvent(input$btn_load_structure, {
      f <- inspector_feature()
      if (is.null(f)) return()

      cur_locus <- f$locus_tag
      cur_gene  <- if (!is.null(f$gene_symbol) && !is.na(f$gene_symbol)) f$gene_symbol else NULL
      cur_phage <- f$phage_id

      # Resolve phantom_dir from phages$source_file or phantom_runs
      resolved_phantom_dir <- NULL
      phage_meta <- tryCatch(
        DBI::dbGetQuery(pool, "SELECT run_id, source_file FROM phages WHERE phage_id = ? LIMIT 1", params = list(cur_phage)),
        error = function(e) data.frame()
      )
      if (nrow(phage_meta) > 0) {
        r_id <- phage_meta$run_id[1]
        if (!is.na(r_id) && nzchar(trimws(r_id))) {
          pr_df <- tryCatch(
            DBI::dbGetQuery(pool, "SELECT * FROM phantom_runs WHERE run_id = ? LIMIT 1", params = list(r_id)),
            error = function(e) data.frame()
          )
          if (nrow(pr_df) > 0) {
            for (col_nm in intersect(c("output_dir", "snakemake_dir"), names(pr_df))) {
              cand <- pr_df[[col_nm]][1]
              if (!is.na(cand) && nzchar(trimws(cand)) && dir.exists(trimws(cand))) {
                resolved_phantom_dir <- trimws(cand)
                break
              }
            }
          }
        }
        if (is.null(resolved_phantom_dir)) {
          sf_val <- phage_meta$source_file[1]
          if (!is.na(sf_val) && nzchar(trimws(sf_val))) {
            cand_dir <- dirname(trimws(sf_val))
            if (dir.exists(cand_dir)) resolved_phantom_dir <- cand_dir
          }
        }
      }

      # Resolve phold annotation notes / hit ID
      phold_notes <- tryCatch({
        pn <- DBI::dbGetQuery(
          pool,
          "SELECT notes FROM annotations WHERE feature_id = ? AND LOWER(tool_source) = 'phold' LIMIT 1",
          params = list(f$feature_id)
        )
        if (nrow(pn) > 0 && !is.na(pn$notes[1]) && nzchar(trimws(pn$notes[1]))) trimws(pn$notes[1]) else NULL
      }, error = function(e) NULL)

      pref_src <- input$structure_preferred_source
      if (is.null(pref_src) || !nzchar(pref_src)) pref_src <- "auto"

      structure_status("loading")
      structure_error_msg("")
      structure_esmfold_reason(NULL)

      res <- tryCatch({
        resolve_feature_structure(
          locus_tag = cur_locus,
          gene_symbol = cur_gene,
          phage_id = cur_phage,
          phantom_dir = resolved_phantom_dir,
          product = if (!is.null(f$product) && !is.na(f$product)) f$product else NULL,
          aa_seq = if (!is.null(f$aa_seq) && !is.na(f$aa_seq)) f$aa_seq else NULL,
          phold_hit_id = phold_notes,
          annotation_notes = phold_notes,
          preferred_source = pref_src
        )
      }, error = function(e) {
        list(found = FALSE, source = "none", error = e$message, label = "Resolution error", esmfold_skipped_reason = NULL)
      })

      if (isTRUE(res$found)) {
        structure_model_data(res)
        structure_esmfold_reason(NULL)
        structure_status("loaded")
      } else {
        structure_model_data(NULL)
        structure_esmfold_reason(res$esmfold_skipped_reason)
        structure_status("not_found")
        structure_error_msg(if (!is.null(res$error)) res$error else "No 3D structure found.")
      }
    }, ignoreInit = TRUE)

    output$btn_download_structure <- shiny::downloadHandler(
      filename = function() {
        f <- inspector_feature()
        res <- structure_model_data()
        loc <- if (!is.null(f) && !is.na(f$locus_tag)) f$locus_tag else "structure"
        ext <- if (!is.null(res) && !is.null(res$format) && nzchar(res$format)) res$format else "pdb"
        paste0(loc, ".", ext)
      },
      content = function(file) {
        res <- structure_model_data()
        shiny::req(res)
        if (identical(res$data_type, "content") && !is.null(res$data)) {
          writeLines(res$data, con = file)
        } else if (identical(res$data_type, "url") && !is.null(res$data)) {
          if (file.exists(res$data)) {
            file.copy(res$data, file, overwrite = TRUE)
          } else {
            utils::download.file(res$data, destfile = file, quiet = TRUE)
          }
        }
      }
    )

    output$structure_external_link_ui <- shiny::renderUI({
      f <- inspector_feature()
      aa_val <- if (!is.null(f) && !is.null(f$aa_seq) && !is.na(f$aa_seq)) f$aa_seq else NULL
      pref_src <- input$structure_preferred_source
      if (is.null(pref_src) || !nzchar(pref_src)) pref_src <- "auto"
      ext_link <- build_structure_external_link(
        preferred_source = pref_src,
        res = structure_model_data(),
        aa_seq = aa_val
      )
      shiny::tags$a(
        class = "btn btn-xs btn-outline-secondary d-inline-flex align-items-center gap-1",
        href = ext_link$url,
        target = "_blank",
        shiny::icon("external-link-alt"),
        ext_link$label
      )
    })

    output$molstar_viewer_ui <- shiny::renderUI({
      f <- inspector_feature()
      current_locus <- if (!is.null(f)) f$locus_tag else "feature"
      st <- structure_status()

      viewer_dom_id <- session$ns("molstar_viewer")

      if (st == "idle") {
        shiny::tags$div(
          id = viewer_dom_id,
          class = "molstar-container border rounded-3 bg-light d-flex flex-column align-items-center justify-content-center p-4",
          style = "min-height: 420px; position: relative; background: #f8fafc;",
          shiny::div(
            class = "text-center",
            shiny::div(class = "fs-1 mb-2 text-primary", shiny::icon("cube")),
            shiny::tags$h6(class = "fw-bold mb-1", style = "color: #0f172a;", paste("Structure Model for", current_locus)),
            shiny::tags$p(
              class = "fs-7 mb-3",
              style = "color: #475569; max-width: 500px;",
              "Ready to render macromolecular coordinates. Click below to load local PHANTOM predictions or query AlphaFold DB / RCSB PDB / ESMFold."
            ),
            shiny::tags$button(
              id = session$ns("btn_load_structure"),
              class = "btn btn-sm btn-primary action-button d-inline-flex align-items-center gap-2",
              shiny::icon("play"),
              "Load 3D Structure"
            )
          )
        )
      } else if (st == "loading") {
        shiny::tags$div(
          id = viewer_dom_id,
          class = "molstar-container border rounded-3 bg-light d-flex flex-column align-items-center justify-content-center p-4",
          style = "min-height: 420px; position: relative; background: #f8fafc;",
          shiny::div(
            class = "text-center",
            shiny::div(
              class = "spinner-border text-primary mb-3",
              role = "status",
              style = "width: 2.5rem; height: 2.5rem;"
            ),
            shiny::tags$h6(class = "fw-bold mb-1", style = "color: #0f172a;", "Resolving 3D Coordinates..."),
            shiny::tags$p(
              class = "fs-7 mb-0",
              style = "color: #475569;",
              "Searching local PHANTOM run directory and querying AlphaFold DB / RCSB PDB / ESMFold APIs..."
            )
          )
        )
      } else if (st == "not_found") {
        err <- structure_error_msg()
        esm_reason <- structure_esmfold_reason()
        shiny::tags$div(
          id = viewer_dom_id,
          class = "molstar-container border rounded-3 bg-light d-flex flex-column align-items-center justify-content-center p-4",
          style = "min-height: 420px; position: relative; background: #f8fafc;",
          shiny::div(
            class = "text-center",
            shiny::div(class = "fs-1 mb-2 text-warning", shiny::icon("exclamation-circle")),
            shiny::tags$h6(class = "fw-bold mb-2", style = "color: #0f172a;", "No 3D Structure Found"),
            shiny::tags$p(
              class = "fs-7 mb-2",
              style = "color: #475569; max-width: 550px;",
              if (nzchar(err)) err else "No predicted or experimental tertiary structure model found in local PHANTOM run or AlphaFold/PDB databases."
            ),
            if (!is.null(esm_reason) && nzchar(esm_reason)) {
              shiny::tags$div(
                class = "alert alert-light border py-2 px-3 fs-8 mb-3 mx-auto",
                style = "color: #475569; max-width: 520px;",
                shiny::icon("info-circle", class = "me-1 text-info"),
                esm_reason
              )
            },
            shiny::tags$p(
              class = "fs-8 mb-3",
              style = "color: #64748b; max-width: 500px;",
              "Run ColabFold or AlphaFold within the PHANTOM pipeline to generate de novo 3di / tertiary structure models for this locus."
            ),
            shiny::div(
              class = "d-flex gap-2 justify-content-center",
              shiny::tags$button(
                id = session$ns("btn_load_structure"),
                class = "btn btn-sm btn-outline-primary action-button d-inline-flex align-items-center gap-2",
                shiny::icon("redo"),
                "Retry Structure Search"
              ),
              {
                ext_link <- build_structure_external_link(
                  preferred_source = input$structure_preferred_source,
                  res = NULL,
                  aa_seq = if (!is.null(f$aa_seq) && !is.na(f$aa_seq)) f$aa_seq else NULL
                )
                shiny::tags$a(
                  class = "btn btn-sm btn-outline-secondary d-inline-flex align-items-center gap-2",
                  href = ext_link$url,
                  target = "_blank",
                  shiny::icon("external-link-alt"),
                  ext_link$label
                )
              }
            )
          )
        )
      } else if (st == "loaded") {
        res <- structure_model_data()
        target_el_id <- paste0("molstar_viewport_", session$ns("inner"))

        bg_rgb_js <- "{ r: 248, g: 250, b: 252 }"
        bg_css_hex <- "#f8fafc"

        mean_plddt <- if (identical(res$data_type, "content") && !is.null(res$data)) {
          tryCatch(compute_pdb_mean_plddt(res$data, res$format), error = function(e) NA_real_)
        } else {
          NA_real_
        }

        plddt_badge <- if (!is.na(mean_plddt)) {
          cls <- if (mean_plddt >= 90) "badge-soft-success" else if (mean_plddt >= 70) "badge-soft-primary" else if (mean_plddt >= 50) "badge-soft-warning" else "badge-soft-danger"
          shiny::tags$span(class = paste("badge", cls, "me-2"), sprintf("Mean pLDDT: %.1f", mean_plddt))
        } else {
          NULL
        }

        plddt_legend <- if (!is.na(mean_plddt)) {
          shiny::tags$div(
            class = "d-flex align-items-center gap-3 flex-wrap fs-8 text-muted mb-2 px-1",
            shiny::tags$span(class = "fw-semibold text-secondary", "pLDDT Confidence:"),
            shiny::tags$span(shiny::tags$span(class = "d-inline-block rounded-circle me-1", style = "width:8px;height:8px;background:#0053d6;"), "Very high (>90)"),
            shiny::tags$span(shiny::tags$span(class = "d-inline-block rounded-circle me-1", style = "width:8px;height:8px;background:#65cbf3;"), "Confident (70-90)"),
            shiny::tags$span(shiny::tags$span(class = "d-inline-block rounded-circle me-1", style = "width:8px;height:8px;background:#ffdb13;"), "Low (50-70)"),
            shiny::tags$span(shiny::tags$span(class = "d-inline-block rounded-circle me-1", style = "width:8px;height:8px;background:#ff7d45;"), "Very low (<50)")
          )
        } else {
          NULL
        }

        # Serve local cached file via resource path when data_type == "content", with base64 fallback
        molstar_url <- NULL
        if (identical(res$data_type, "url")) {
          molstar_url <- res$data
        } else if (identical(res$data_type, "content") && !is.null(res$data)) {
          served_via_url <- tryCatch({
            cache_dir <- get_structure_cache_dir()
            safe_loc <- gsub("[^A-Za-z0-9_.-]", "_", current_locus)
            safe_src <- gsub("[^A-Za-z0-9_.-]", "_", if (!is.null(res$source)) res$source else "model")
            fname <- paste0(safe_loc, "_", safe_src, ".", res$format)
            fpath <- file.path(cache_dir, fname)
            if (!file.exists(fpath)) {
              writeLines(res$data, con = fpath)
            }
            if (file.exists(fpath)) {
              shiny::addResourcePath("pharos_structures", cache_dir)
              paste0("pharos_structures/", fname)
            } else {
              NULL
            }
          }, error = function(e) NULL)

          if (!is.null(served_via_url) && nzchar(served_via_url)) {
            molstar_url <- served_via_url
          } else {
            b64 <- jsonlite::base64_enc(charToRaw(res$data))
            mime <- if (res$format == "cif") "chemical/x-mmcif" else "chemical/x-pdb"
            molstar_url <- paste0("data:", mime, ";base64,", b64)
          }
        }

        init_js <- sprintf(
          "
          (function() {
            function loadMolstar() {
              var el = document.getElementById('%s');
              if (!el) return;
              if (!window.PDBeMolstarPlugin) {
                console.warn('PDBeMolstarPlugin not ready yet, retrying...');
                setTimeout(loadMolstar, 200);
                return;
              }
              el.innerHTML = '';
              var viewerInstance = new window.PDBeMolstarPlugin();
              viewerInstance.render(el, {
                customData: {
                  url: '%s',
                  format: '%s',
                  ext: '%s',
                  binary: false
                },
                bgColor: %s,
                hideControls: false,
                hideCanvasControls: ['expand', 'selection', 'animation', 'controlToggle', 'controlSwitch'],
                sequencePanel: true,
                defaultPreset: 'default',
                alphafoldView: true
              });
            }
            setTimeout(loadMolstar, 50);
          })();
          ",
          target_el_id,
          molstar_url,
          res$format,
          res$format,
          bg_rgb_js
        )

        shiny::tagList(
          shiny::tags$div(
            class = "d-flex justify-content-between align-items-center mb-2 px-1 flex-wrap gap-2",
            shiny::tags$div(
              class = "d-flex align-items-center flex-wrap gap-1",
              shiny::tags$span(class = "badge badge-soft-success me-1", shiny::icon("check"), "Mounted"),
              plddt_badge,
              shiny::tags$span(class = "text-muted fs-7", res$label)
            ),
            shiny::tags$div(
              class = "d-flex align-items-center gap-2",
              shiny::downloadButton(
                session$ns("btn_download_structure"),
                paste0("Download .", res$format),
                class = "btn btn-xs btn-outline-primary d-inline-flex align-items-center gap-1"
              ),
              shiny::tags$button(
                id = session$ns("btn_load_structure"),
                class = "btn btn-xs btn-outline-secondary action-button d-inline-flex align-items-center gap-1",
                shiny::icon("redo"),
                "Reload"
              )
            )
          ),
          plddt_legend,
          shiny::tags$div(
            id = viewer_dom_id,
            class = "molstar-container border rounded-3 position-relative overflow-hidden",
            style = sprintf("height: 520px; width: 100%%; min-height: 480px; background: %s;", bg_css_hex),
            shiny::tags$div(
              id = target_el_id,
              style = "height: 100%; width: 100%; position: relative;"
            )
          ),
          shiny::tags$script(shiny::HTML(init_js))
        )
      }
    })

    # Alternative Starts UI in Inspector
    output$alt_starts_ui <- shiny::renderUI({
      f <- inspector_feature()
      if (is.null(f)) return(shiny::tags$p(class = "text-muted fs-7", "No feature selected."))

      df_starts <- alt_starts_data()
      current_locus <- f$locus_tag

      annot_rows <- tryCatch(
        query_annotations_by_locus(pool, current_locus),
        error = function(e) data.frame()
      )
      pk_row <- if (nrow(annot_rows) > 0) annot_rows[annot_rows$tool_source == "pharokka", ] else data.frame()

      pred_source <- "PHANOTATE (Ab Initio)"
      coding_val_str <- "Score: N/A"
      coding_badge_cls <- "badge-soft-neutral"

      cds_gc <- if (!is.null(f$nt_seq) && nzchar(trimws(f$nt_seq))) {
        clean_nt <- toupper(gsub("[^A-Z]", "", f$nt_seq))
        gc_cnt <- sum(strsplit(clean_nt, "")[[1]] %in% c("G", "C"))
        round((gc_cnt / nchar(clean_nt)) * 100, 1)
      } else {
        NA_real_
      }

      if (nrow(pk_row) > 0 && !is.na(pk_row$bitscore[1])) {
        coding_val_str <- sprintf("Score: %.2f", pk_row$bitscore[1])
        coding_badge_cls <- "badge-soft-primary"
      } else if (nrow(pk_row) > 0 && !is.na(pk_row$confidence_score[1]) && pk_row$confidence_score[1] < 1.0) {
        coding_val_str <- sprintf("Score: %.2f", pk_row$confidence_score[1])
        coding_badge_cls <- "badge-soft-primary"
      } else if (!is.na(cds_gc)) {
        coding_val_str <- sprintf("Coding GC: %.1f%%", cds_gc)
        coding_badge_cls <- "badge-soft-info"
      }

      curr_row <- if (nrow(df_starts) > 0) df_starts[df_starts$is_current, ] else data.frame()
      curr_codon <- if (nrow(curr_row) > 0) curr_row$codon[1] else {
        if (!is.null(f$nt_seq) && nchar(f$nt_seq) >= 3) substr(f$nt_seq, 1, 3) else "ATG"
      }
      curr_rbs <- if (nrow(curr_row) > 0 && curr_row$rbs_motif[1] != "-") {
        sprintf("%s (%s, %d bp spacer)", curr_row$rbs_motif[1], curr_row$rbs_quality[1], curr_row$rbs_spacer[1])
      } else {
        "None detected within spacer window"
      }

      ribbon_ui <- if (nrow(curr_row) > 0 && !is.null(f$nt_seq) && nchar(f$nt_seq) >= 30) {
        lead_codons <- substr(f$nt_seq, 4, min(nchar(f$nt_seq), 45))
        shiny::div(
          class = "p-3 bg-white border rounded-3 mb-4 shadow-xs",
          shiny::div(
            class = "d-flex justify-content-between align-items-center mb-2",
            shiny::tags$strong(class = "text-main fs-7", "Translation Initiation Region (TIR)"),
            shiny::tags$span(class = "badge badge-soft-neutral font-monospace", sprintf("Strand %s", if (f$strand == 1) "(+)" else "(-)"))
          ),
          shiny::div(
            class = "font-monospace fs-7 p-3 bg-light rounded border text-break",
            style = "letter-spacing: 0.1em; line-height: 1.8;",
            if (curr_row$rbs_motif[1] != "-") {
              shiny::tagList(
                shiny::tags$span(
                  class = "px-1 py-0 rounded border",
                  style = "background-color: #fef08a; border-color: #fde047; color: #854d0e; font-weight: 600;",
                  title = paste("Shine-Dalgarno RBS:", curr_row$rbs_motif[1]),
                  curr_row$rbs_motif[1]
                ),
                shiny::tags$span(class = "text-muted", paste0(strrep(".", max(1, curr_row$rbs_spacer[1]))))
              )
            } else {
              shiny::tags$span(class = "text-muted", "...upstream... ")
            },
            shiny::tags$span(
              class = "px-2 py-1 rounded text-white fw-bold shadow-xs",
              style = "background-color: #10b981;",
              title = paste("Annotated Start Codon:", curr_codon),
              curr_codon
            ),
            shiny::tags$span(class = "text-secondary ms-1", lead_codons),
            shiny::tags$span(class = "text-muted ms-1", "...")
          ),
          shiny::div(
            class = "d-flex align-items-center gap-3 mt-2 fs-8 text-muted",
            shiny::div(class = "d-flex align-items-center gap-1",
                       shiny::tags$span(class = "d-inline-block rounded-circle", style = "width: 10px; height: 10px; background: #10b981;"),
                       "Annotated Start"
            ),
            shiny::div(class = "d-flex align-items-center gap-1",
                       shiny::tags$span(class = "d-inline-block rounded-circle", style = "width: 10px; height: 10px; background: #fef08a; border: 1px solid #fde047;"),
                       "RBS Shine-Dalgarno"
            ),
            shiny::div(class = "d-flex align-items-center gap-1",
                       shiny::tags$span(class = "d-inline-block rounded-circle", style = "width: 10px; height: 10px; background: #60a5fa;"),
                       "Alternative Candidate"
            )
          )
        )
      } else {
        NULL
      }

      if (nrow(df_starts) > 0) {
        df_starts <- df_starts[order(-df_starts$protein_len, -df_starts$offset_bp), , drop = FALSE]
      }
      table_rows <- if (nrow(df_starts) > 0) {
        lapply(seq_len(nrow(df_starts)), function(i) {
          row <- df_starts[i, ]
          is_curr <- row$is_current
          off_str <- if (row$offset_bp == 0) "0 bp" else sprintf("%+d bp", row$offset_bp)
          btn_blast_id <- session$ns(paste0("btn_alt_blast_", i))
          btn_curate_id <- session$ns(paste0("btn_alt_curate_", i))

          rbs_badge <- if (row$rbs_quality == "Strong") {
            "badge-soft-success"
          } else if (row$rbs_quality == "Medium") {
            "badge-soft-primary"
          } else if (row$rbs_quality == "Weak") {
            "badge-soft-warning"
          } else if (row$rbs_quality == "Non-SD") {
            "badge-soft-info"
          } else {
            "badge-soft-neutral"
          }

          shiny::tags$tr(
            class = if (is_curr) "table-primary-subtle fw-semibold" else "",
            shiny::tags$td(
              if (is_curr) {
                shiny::tags$span(class = "badge badge-soft-success", "Current")
              } else {
                shiny::tags$span(class = "badge badge-soft-neutral", "Candidate")
              }
            ),
            shiny::tags$td(
              class = "font-monospace fw-bold",
              shiny::tags$span(
                class = paste("badge", if (is_curr) "badge-soft-success" else "badge-soft-primary"),
                row$codon
              )
            ),
            shiny::tags$td(class = "font-monospace fs-7", format(row$pos, big.mark = ",")),
            shiny::tags$td(
              class = "font-monospace fs-7 text-center",
              shiny::tags$span(
                class = if (row$offset_bp < 0) "text-danger" else if (row$offset_bp > 0) "text-primary" else "text-muted",
                off_str
              )
            ),
            shiny::tags$td(class = "font-monospace fs-7 text-center", sprintf("%d aa", row$protein_len)),
            shiny::tags$td(
              if (row$rbs_motif != "-") {
                shiny::tagList(
                  shiny::tags$code(class = "font-monospace me-1", row$rbs_motif),
                  shiny::tags$span(class = paste("badge", rbs_badge), row$rbs_quality),
                  shiny::tags$small(class = "text-muted ms-1", sprintf("(%d bp spacer)", row$rbs_spacer))
                )
              } else {
                shiny::tags$span(class = "text-muted fs-8", "None")
              }
            ),
            shiny::tags$td(
              class = "font-monospace fs-7",
              if ("rbs_start" %in% names(row) && "rbs_end" %in% names(row) &&
                  !is.na(row$rbs_start) && !is.na(row$rbs_end)) {
                sprintf("%d..%d", as.integer(row$rbs_start), as.integer(row$rbs_end))
              } else {
                shiny::tags$span(class = "text-muted", "\u2014")
              }
            ),
            shiny::tags$td(
              class = "text-end",
              shiny::div(
                class = "d-flex justify-content-end gap-1",
                shiny::tags$button(
                  id = btn_blast_id,
                  class = "btn btn-xs btn-outline-primary action-button",
                  shiny::icon("search"),
                  "BLAST Candidate"
                ),
                if (!is_curr) {
                  shiny::tags$button(
                    id = btn_curate_id,
                    class = "btn btn-xs btn-primary action-button",
                    shiny::icon("check"),
                    "Re-annotate Start"
                  )
                } else NULL
              )
            )
          )
        })
      } else {
        NULL
      }

      shiny::tags$div(
        shiny::div(
          class = "row g-3 mb-4",
          shiny::div(
            class = "col-12 col-md-4",
            shiny::div(
              class = "card p-3 border rounded-3 bg-white shadow-xs",
              shiny::tags$small(class = "text-muted text-uppercase fs-8 fw-semibold d-block mb-1", "Gene Caller / Coding Potential"),
              shiny::div(
                class = "d-flex align-items-center gap-2",
                shiny::tags$span(class = "fw-bold text-main fs-7", pred_source),
                shiny::tags$span(class = paste("badge", coding_badge_cls), coding_val_str)
              )
            )
          ),
          shiny::div(
            class = "col-12 col-md-4",
            shiny::div(
              class = "card p-3 border rounded-3 bg-white shadow-xs",
              shiny::tags$small(class = "text-muted text-uppercase fs-8 fw-semibold d-block mb-1", "Annotated Start Codon"),
              shiny::div(
                class = "d-flex align-items-center gap-2",
                shiny::tags$code(class = "font-monospace fs-6 text-success fw-bold", curr_codon),
                shiny::tags$span(class = "badge badge-soft-success", "Annotated Isoform")
              )
            )
          ),
          shiny::div(
            class = "col-12 col-md-4",
            shiny::div(
              class = "card p-3 border rounded-3 bg-white shadow-xs",
              shiny::tags$small(class = "text-muted text-uppercase fs-8 fw-semibold d-block mb-1", "Detected Shine-Dalgarno RBS"),
              shiny::tags$span(class = "text-main fs-7 fw-medium text-truncate d-block", curr_rbs)
            )
          )
        ),
        bslib::card(
          class = "mb-4 border shadow-none overflow-visible",
          bslib::card_header(
            class = "bg-subtle border-bottom py-2",
            shiny::div(
              class = "d-flex justify-content-between align-items-center",
              shiny::tags$strong(
                class = "text-main fs-7",
                if (isTRUE(tryCatch(nrow(query_gene_predictions(pool, f$phage_id)) > 0, error = function(e) FALSE))) {
                  "Local Genomic Context (CDS, GeneMarkS & Alternative Starts)"
                } else {
                  "Local Genomic Context (CDS & Alternative Starts)"
                }
              ),
              shiny::tags$span(class = "badge badge-soft-neutral", "\u00b1500 bp Window")
            )
          ),
          bslib::card_body(
            class = "p-2 overflow-visible",
            shiny::div(
              class = "gosling-context-fit",
              style = "width: 100%; max-width: 100%; height: 320px; min-height: 320px; padding-bottom: 16px; overflow: visible;",
              shiny.gosling::goslingOutput(session$ns("inspector_micro_viz"))
            )
          )
        ),
        ribbon_ui,
        shiny::div(
          class = "table-responsive border rounded-3 bg-white shadow-xs mb-2",
          shiny::tags$table(
            class = "table table-hover align-middle mb-0 fs-7",
            shiny::tags$thead(
              class = "table-light fs-8 text-uppercase tracking-wider",
              shiny::tags$tr(
                shiny::tags$th("Status"),
                shiny::tags$th("Codon"),
                shiny::tags$th("Genomic Pos"),
                shiny::tags$th(class = "text-center", "Offset"),
                shiny::tags$th(class = "text-center", "Protein Length"),
                shiny::tags$th("RBS Quality & Spacer"),
                shiny::tags$th("RBS Pos"),
                shiny::tags$th(class = "text-end", "Actions")
              )
            ),
            shiny::tags$tbody(
              if (!is.null(table_rows)) table_rows else {
                shiny::tags$tr(
                  shiny::tags$td(colspan = "8", class = "text-center py-3 text-muted", "No alternative start candidates found in scanning window.")
                )
              }
            )
          )
        )
      )
    })

    # Observers for Alternative Starts "Test in BLAST" and "Select this Start"
    registered_alt_indices <- shiny::reactiveVal(integer(0))
    shiny::observe({
      df_starts <- alt_starts_data()
      if (nrow(df_starts) == 0) return()

      already <- shiny::isolate(registered_alt_indices())
      new_idxs <- setdiff(seq_len(nrow(df_starts)), already)
      if (length(new_idxs) == 0) return()
      registered_alt_indices(c(already, new_idxs))

      lapply(new_idxs, function(i) {
        btn_blast <- paste0("btn_alt_blast_", i)
        btn_curate <- paste0("btn_alt_curate_", i)

        # 1. Test in BLAST observer
        shiny::observeEvent(input[[btn_blast]], {
          cur_df <- shiny::isolate(alt_starts_data())
          if (is.null(cur_df) || nrow(cur_df) < i) return()
          row <- cur_df[i, ]
          candidate_aa <- row$aa_seq
          label <- sprintf("%s isoform (%+d bp, %d aa)", row$codon, row$offset_bp, row$protein_len)
          active_blast_seq(candidate_aa)
          active_blast_label(label)

          bslib::nav_select(id = "protein_detail_tabs", selected = "tab_blast_curation", session = session)

          shiny::showNotification(
            sprintf("Alternative isoform selected (%s). Click 'Run BLAST' to align.", label),
            type = "message",
            duration = 4
          )
        }, ignoreInit = TRUE, once = FALSE)

        # 2. Select this Start observer
        shiny::observeEvent(input[[btn_curate]], {
          cur_df <- shiny::isolate(alt_starts_data())
          f <- shiny::isolate(inspector_feature())
          if (is.null(cur_df) || nrow(cur_df) < i || is.null(f)) return()
          row <- cur_df[i, ]
          if (isTRUE(row$is_current)) return()

          cur_locus <- f$locus_tag
          candidate_aa <- row$aa_seq

          new_st <- f$start_pos
          new_en <- f$end_pos
          if (f$strand == 1L) {
            new_st <- row$pos
          } else {
            new_en <- row$pos
          }

          ok <- tryCatch({
            curate_feature_start(
              pool = pool,
              locus_tag = cur_locus,
              new_start = new_st,
              new_end = new_en,
              new_aa_seq = candidate_aa,
              notes = sprintf("Start codon updated to %s (%+d bp, %d aa) by user", row$codon, row$offset_bp, row$protein_len)
            )
            TRUE
          }, error = function(e) {
            shiny::showNotification(paste("Updating start codon failed:", e$message), type = "error")
            FALSE
          })

          if (isTRUE(ok)) {
            curation_trigger(curation_trigger() + 1)
            shiny::showNotification(
              ui = shiny::tagList(
                shiny::tags$strong("Start Codon Re-annotated! "),
                shiny::tags$br(),
                sprintf("%s coordinates updated to %s - %s bp (%d aa).", cur_locus, format(new_st, big.mark = ","), format(new_en, big.mark = ","), nchar(candidate_aa))
              ),
              type = "message",
              duration = 5
            )
          }
        }, ignoreInit = TRUE, once = FALSE)
      })
    })

    # Update BLAST Database choices when BLAST Program changes
    shiny::observeEvent(input$blast_program_select, {
      prog <- input$blast_program_select
      if (is.null(prog)) return()

      if (prog == "blastn") {
        shiny::updateSelectInput(
          session,
          "blast_db_select",
          choices = c(
            "Nucleotide Collection / nt" = "nt",
            "RefSeq Representative Genomes" = "refseq_representative_genomes"
          ),
          selected = "nt"
        )
      } else {
        # Protein targets for blastp
        shiny::updateSelectInput(
          session,
          "blast_db_select",
          choices = c(
            "ClusteredNR (Fast, Non-Redundant)" = "nr_cluster_seq",
            "SwissProt (Fastest)" = "swissprot",
            "RefSeq Protein (Balanced)" = "refseq_protein",
            "Non-Redundant / NR (Deep)" = "nr",
            "PDB Structures" = "pdb"
          ),
          selected = "nr_cluster_seq"
        )
      }
    })

    # Render Active Query Banner in BLAST Tab
    output$blast_query_banner <- shiny::renderUI({
      f <- inspector_feature()
      if (is.null(f)) return(NULL)

      curr_label <- active_blast_label()
      custom_seq <- active_blast_seq()
      selected_prog <- if (!is.null(input$blast_program_select)) input$blast_program_select else "blastp"

      # Determine query sequence and whether translation is occurring
      seq_info <- if (!is.null(custom_seq) && nzchar(trimws(custom_seq))) {
        list(seq = trimws(custom_seq), type = "custom", translated = FALSE)
      } else if (!is.null(f$aa_seq) && !is.na(f$aa_seq) && nzchar(trimws(f$aa_seq))) {
        list(seq = trimws(f$aa_seq), type = "aa", translated = FALSE)
      } else if (!is.null(f$nt_seq) && !is.na(f$nt_seq) && nzchar(trimws(f$nt_seq))) {
        if (selected_prog == "blastp") {
          trans <- translate_dna(f$nt_seq, start_is_methionine = TRUE)
          list(seq = trans, type = "translated_aa", translated = TRUE)
        } else {
          list(seq = trimws(f$nt_seq), type = "nt", translated = FALSE)
        }
      } else {
        list(seq = "", type = "none", translated = FALSE)
      }

      active_len <- nchar(seq_info$seq)
      unit_label <- if (selected_prog == "blastn") "bp" else "aa"

      shiny::div(
        class = "alert alert-secondary py-2 px-3 mb-3 d-flex justify-content-between align-items-center flex-wrap gap-2 rounded-3 border",
        shiny::div(
          class = "d-flex align-items-center gap-2 flex-wrap",
          shiny::tags$span(class = "badge badge-soft-primary", "Active Query"),
          shiny::tags$strong(class = "fs-7 text-main", curr_label),
          shiny::tags$span(class = "font-monospace fs-8 text-muted", sprintf("(Length: %d %s)", active_len, unit_label)),
          if (isTRUE(seq_info$translated)) {
            shiny::tags$span(class = "badge badge-soft-warning", "Auto-translated from NT (Table 11)")
          } else NULL,
          shiny::tags$span(class = "badge badge-soft-info font-monospace", selected_prog),
          if (!is.null(blast_current_rid()) && nzchar(blast_current_rid())) {
            rid_val <- blast_current_rid()
            shiny::tags$a(
              href = sprintf("https://blast.ncbi.nlm.nih.gov/Blast.cgi?CMD=Get&RID=%s", rid_val),
              target = "_blank",
              class = "badge badge-soft-neutral font-monospace text-decoration-none",
              title = "Open RID on NCBI BLAST",
              shiny::icon("external-link-alt"),
              paste(" RID:", rid_val)
            )
          } else NULL
        ),
        if (!is.null(custom_seq) && curr_label != "Annotated Start") {
          shiny::tags$button(
            id = session$ns("btn_reset_blast_query"),
            class = "btn btn-xs btn-outline-secondary action-button",
            shiny::icon("undo"),
            "Reset to Annotated Start"
          )
        } else NULL
      )
    })

    shiny::observeEvent(input$btn_reset_blast_query, {
      active_blast_seq(NULL)
      active_blast_label("Annotated Start")
      blast_status("idle")
      blast_hits(data.frame())
    })

    # Run Remote BLAST Action
    shiny::observeEvent(input$btn_run_blast, {
      f <- inspector_feature()
      if (is.null(f)) {
        shiny::showNotification("No feature selected for BLAST alignment.", type = "warning")
        return()
      }

      prog <- if (!is.null(input$blast_program_select)) input$blast_program_select else "blastp"
      custom_seq <- active_blast_seq()

      # Resolve sequence according to program
      seq_to_blast <- if (!is.null(custom_seq) && nzchar(trimws(custom_seq))) {
        trimws(custom_seq)
      } else if (prog == "blastp") {
        if (!is.null(f$aa_seq) && !is.na(f$aa_seq) && nzchar(trimws(f$aa_seq))) {
          trimws(f$aa_seq)
        } else if (!is.null(f$nt_seq) && !is.na(f$nt_seq) && nzchar(trimws(f$nt_seq))) {
          # Translate nucleotide sequence to amino acids using standard Table 11
          trans <- translate_dna(f$nt_seq, start_is_methionine = TRUE)
          if (nzchar(trans)) trans else NULL
        } else {
          NULL
        }
      } else {
        # blastn or blastx expects nucleotide sequence
        if (!is.null(f$nt_seq) && !is.na(f$nt_seq) && nzchar(trimws(f$nt_seq))) {
          trimws(f$nt_seq)
        } else if (!is.null(f$aa_seq) && !is.na(f$aa_seq) && nzchar(trimws(f$aa_seq))) {
          # If only aa_seq is available but user asked for blastn/blastx
          if (prog == "blastn" || prog == "blastx") {
            shiny::showNotification(sprintf("Selected %s requires nucleotide sequence, but only amino acid sequence is available. Switching to blastp.", prog), type = "warning")
            prog <- "blastp"
            shiny::updateSelectInput(session, "blast_program_select", selected = "blastp")
          }
          trimws(f$aa_seq)
        } else {
          NULL
        }
      }

      if (is.null(seq_to_blast) || !nzchar(seq_to_blast)) {
        shiny::showNotification("No valid sequence found for the selected feature.", type = "error")
        return()
      }

      protein_dbs <- c("nr_cluster_seq", "swissprot", "refseq_protein", "nr", "pdb")
      nt_dbs <- c("nt", "core_nt", "refseq_representative_genomes")
      target_db <- if (!is.null(input$blast_db_select) && nzchar(input$blast_db_select)) {
        if (prog == "blastn" && !input$blast_db_select %in% nt_dbs) {
          "nt"
        } else if (prog != "blastn" && !input$blast_db_select %in% protein_dbs) {
          "nr_cluster_seq"
        } else {
          input$blast_db_select
        }
      } else {
        if (prog == "blastn") "nt" else "nr_cluster_seq"
      }

      blast_status("running")
      blast_hits(data.frame())
      blast_error_msg("")
      blast_current_rid(NULL)
      blast_progress_msg(sprintf("Submitting %s to NCBI QBlast against '%s'...", prog, target_db))

      max_hits_val <- if (!is.null(input$blast_max_hits) && nzchar(input$blast_max_hits)) {
        suppressWarnings(as.integer(input$blast_max_hits))
      } else 10L
      if (is.na(max_hits_val) || max_hits_val < 1L) max_hits_val <- 10L

      hits <- tryCatch({
        shiny::withProgress(message = paste0("NCBI BLAST (", prog, " -> ", target_db, ")"), value = 0.1, {
          run_ncbi_blast(
            sequence = seq_to_blast,
            program = prog,
            database = target_db,
            max_hits = max_hits_val,
            poll_interval = 15,
            max_poll_time = 300,
            mock_fallback = FALSE,
            progress_callback = function(msg, rid, elapsed, rtoe = NULL) {
              blast_progress_msg(msg)
              if (!is.null(rid) && nzchar(rid)) {
                blast_current_rid(rid)
                detail_txt <- if (!is.null(rtoe) && rtoe > 0) {
                  sprintf("RID: %s (%ds, est. ~%ds)", rid, elapsed, rtoe)
                } else {
                  sprintf("RID: %s (%ds)", rid, elapsed)
                }
                shiny::incProgress(0.03, detail = detail_txt)
              } else {
                shiny::incProgress(0.02, detail = msg)
              }
            }
          )
        })
      }, error = function(e) {
        blast_error_msg(e$message)
        NULL
      })

      if (!is.null(hits) && nrow(hits) > 0) {
        blast_hits(hits)
        blast_status("done")
        blast_cache[[f$locus_tag]] <- list(
          hits = hits,
          seq = active_blast_seq(),
          label = active_blast_label()
        )
        shiny::showNotification(sprintf("BLAST complete! Retrieved %d candidate hits.", nrow(hits)), type = "message", duration = 4)
      } else if (is.null(hits)) {
        blast_status("error")
        shiny::showNotification(paste("BLAST error:", blast_error_msg()), type = "error")
      } else {
        blast_status("done")
        blast_hits(data.frame())
        shiny::showNotification("BLAST search completed: 0 matching hits found in NCBI.", type = "warning")
      }
    })

    # Render BLAST results UI
    output$blast_results_ui <- shiny::renderUI({
      st <- blast_status()
      hits <- blast_hits()

      if (st == "idle") {
        return(
          shiny::tags$div(
            class = "blast-results-card rounded-3 border p-4 bg-light text-center py-4 text-muted fs-7",
            shiny::div(class = "fs-2 text-muted mb-2", shiny::icon("search")),
            shiny::tags$p(class = "mb-1 fw-semibold", "Ready to Run Live BLASTp"),
            shiny::tags$p(class = "text-muted fs-8 mb-0", "Click 'Run Remote BLASTp' above to align this sequence against NCBI reference databases.")
          )
        )
      }

      if (st == "running") {
        curr_prog <- blast_progress_msg()
        return(
          shiny::tags$div(
            class = "blast-results-card rounded-3 border p-4 bg-light text-center py-4",
            shiny::tags$div(class = "spinner-border text-primary mb-3", role = "status"),
            shiny::tags$h6(class = "fw-bold text-main mb-1", "Querying NCBI QBlast REST API..."),
            shiny::tags$p(class = "text-primary font-monospace fs-7 mb-1", curr_prog),
            shiny::tags$p(class = "text-muted fs-8 mb-0", "NCBI BLAST queries run remotely against the NCBI BLAST server farm. Hits will appear below automatically.")
          )
        )
      }

      if (st == "error") {
        return(
          shiny::tags$div(
            class = "alert alert-danger d-flex align-items-center gap-2",
            shiny::icon("exclamation-triangle"),
            shiny::div(paste("BLAST execution failed:", blast_error_msg()))
          )
        )
      }

      if (nrow(hits) == 0) {
        return(
          shiny::tags$div(
            class = "blast-results-card rounded-3 border p-4 bg-light text-center py-4 text-muted fs-7",
            shiny::div(class = "fs-2 text-warning mb-2", shiny::icon("search-minus")),
            shiny::tags$p(class = "mb-1 fw-semibold", "No Significant Homologs Found"),
            shiny::tags$p(class = "text-muted fs-8 mb-0", "No matching hits found meeting the alignment threshold.")
          )
        )
      }

      rows <- lapply(seq_len(nrow(hits)), function(i) {
        h <- hits[i, ]
        e_str <- if (!is.na(h$evalue)) {
          if (h$evalue == 0) "0.0" else sprintf("%.2e", h$evalue)
        } else "-"
        bit_str <- if (!is.na(h$bitscore)) sprintf("%.1f", h$bitscore) else "-"
        ident_str <- if (!is.na(h$identity_pct)) sprintf("%.1f%%", h$identity_pct) else "-"
        cov_str <- if (!is.na(h$query_coverage)) sprintf("%.1f%%", h$query_coverage) else "-"
        btn_id <- session$ns(paste0("curate_hit_", i))

        shiny::tags$tr(
          shiny::tags$td(
            class = "font-monospace fs-7 text-primary fw-semibold",
            shiny::tags$a(
              href = paste0("https://www.ncbi.nlm.nih.gov/protein/", h$accession),
              target = "_blank",
              h$accession
            )
          ),
          shiny::tags$td(class = "fs-7 text-main", h$title),
          shiny::tags$td(class = "font-monospace fs-7 text-center", ident_str),
          shiny::tags$td(class = "font-monospace fs-7 text-center", cov_str),
          shiny::tags$td(class = "font-monospace fs-7 text-center", e_str),
          shiny::tags$td(class = "font-monospace fs-7 text-center", bit_str),
          shiny::tags$td(
            class = "text-end",
            shiny::tags$button(
              id = btn_id,
              class = "btn btn-xs btn-primary action-button curate-action-btn",
              shiny::icon("check"),
              "Apply as Annotation"
            )
          )
        )
      })

      shiny::tags$div(
        class = "table-responsive border rounded-3 bg-white mt-2 shadow-xs",
        shiny::tags$table(
          class = "table table-hover align-middle mb-0 fs-7",
          shiny::tags$thead(
            class = "table-light fs-8 text-uppercase tracking-wider",
            shiny::tags$tr(
              shiny::tags$th("Accession"),
              shiny::tags$th("Description / Hit Product"),
              shiny::tags$th(
                class = "text-center",
                "% Identity",
                bslib::tooltip(shiny::tags$span(class = "text-muted ms-1", style = "cursor: help;", shiny::icon("info-circle")), "Exact residue/base matches across the aligned region (Hsp_identity / Hsp_align-len * 100).")
              ),
              shiny::tags$th(
                class = "text-center",
                "% Coverage",
                bslib::tooltip(shiny::tags$span(class = "text-muted ms-1", style = "cursor: help;", shiny::icon("info-circle")), "Percentage of the query gene/protein length covered by the BLAST alignment ((query-to - query-from + 1) / query_len * 100).")
              ),
              shiny::tags$th(
                class = "text-center",
                "E-value",
                bslib::tooltip(shiny::tags$span(class = "text-muted ms-1", style = "cursor: help;", shiny::icon("info-circle")), "Expected number of hits with this bitscore or better occurring by chance in the selected NCBI database. Lower (e.g. < 1e-10) is stronger.")
              ),
              shiny::tags$th(
                class = "text-center",
                "Bitscore",
                bslib::tooltip(shiny::tags$span(class = "text-muted ms-1", style = "cursor: help;", shiny::icon("info-circle")), "Normalized BLAST alignment score in bits (S' = (lambda*S - ln K) / ln 2), independent of NCBI database size; higher is stronger.")
              ),
              shiny::tags$th(class = "text-end", "Action")
            )
          ),
          shiny::tags$tbody(rows)
        )
      )
    })

    # Observers for Curate as Primary hit buttons
    registered_blast_indices <- shiny::reactiveVal(integer(0))
    shiny::observe({
      hits <- blast_hits()
      if (nrow(hits) == 0) return()

      already <- shiny::isolate(registered_blast_indices())
      new_idxs <- setdiff(seq_len(nrow(hits)), already)
      if (length(new_idxs) == 0) return()
      registered_blast_indices(c(already, new_idxs))

      lapply(new_idxs, function(i) {
        btn_name <- paste0("curate_hit_", i)
        shiny::observeEvent(input[[btn_name]], {
          cur_hits <- shiny::isolate(blast_hits())
          f <- shiny::isolate(inspector_feature())
          if (is.null(cur_hits) || nrow(cur_hits) < i || is.null(f)) return()
          h <- cur_hits[i, ]
          cur_locus <- f$locus_tag
          primary_title <- sub("\\s*>.*$", "", as.character(h$title), perl = TRUE)
          stripped_prod <- trimws(gsub("\\s*\\[[^\\]]+\\]", "", primary_title, perl = TRUE))
          cur_prod  <- if (nzchar(stripped_prod)) stripped_prod else trimws(primary_title)
          cur_acc   <- h$accession
          cur_eval  <- h$evalue
          cur_bit   <- h$bitscore

          ok <- tryCatch({
            curate_feature_annotation(
              pool = pool,
              locus_tag = cur_locus,
              chosen_product = cur_prod,
              chosen_accession = cur_acc,
              evalue = cur_eval,
              bitscore = cur_bit,
              notes = "User-curated via NCBI BLAST"
            )
            TRUE
          }, error = function(e) {
            shiny::showNotification(paste("Curation failed:", e$message), type = "error")
            FALSE
          })

          if (isTRUE(ok)) {
            curation_trigger(curation_trigger() + 1)
            shiny::showNotification(
              ui = shiny::tagList(
                shiny::tags$strong("Annotation Curated! "),
                shiny::tags$br(),
                sprintf("%s updated to '%s' (Accession: %s).", cur_locus, cur_prod, cur_acc)
              ),
              type = "message",
              duration = 5
            )
          }
        }, ignoreInit = TRUE, once = FALSE)
      })
    })

    # Function to navigate programmatically to a specific internal view or locus
    navigate_to <- function(view = "catalog_view", locus = NULL) {
      if (!is.null(locus) && nzchar(locus)) {
        current_selected_locus(locus)
      }
      bslib::nav_select("browser_tabs", selected = view, session = session)
    }

    return(list(
      selected_phage_id = selected_phage_id,
      features_data = features_filtered,
      selected_locus_tag = current_selected_locus,
      nav_trigger = nav_to_navbar,
      navigate_to = navigate_to
    ))
  })
}

# Helper formatting functions

#' Format Source Type Badge
#'
#' @param source_type Character vector of isolate source identifiers.
#' @return Character vector of HTML badge spans.
#' @keywords internal
#' @noRd
switch_source_label <- function(source_type) {
  vapply(source_type, function(s) {
    switch(s,
      "phantom" = "<span class='badge badge-soft-primary'>PHANTOM</span>",
      "ncbi_entrez" = "<span class='badge badge-soft-success'>NCBI</span>",
      "genbank" = "<span class='badge badge-soft-neutral'>GenBank</span>",
      "<span class='badge badge-soft-neutral'>Other</span>"
    )
  }, character(1))
}

#' Get Robust CSS Badge Class for PHROG Functional Categories
#'
#' @param category Character string of PHROG category name.
#' @return CSS class names string.
#' @export
get_phrog_badge_class <- function(category) {
  if (is.null(category) || is.na(category) || !nzchar(trimws(category))) {
    return("badge-unknown badge-unknown-function")
  }
  c_lower <- tolower(trimws(category))
  clean_slug <- paste0("badge-", gsub("-+", "-", gsub("[^a-z0-9]", "-", c_lower)))
  clean_slug <- sub("-$", "", sub("^-", "", clean_slug))

  # Explicit mappings for canonical categories to guarantee multi-slug matching
  alias_map <- list(
    "head and packaging" = "badge-head-packaging badge-head-and-packaging badge-structural",
    "connector" = "badge-connector badge-structural",
    "tail" = "badge-tail badge-structural",
    "structural" = "badge-structural",
    "dna, rna and nucleotide metabolism" = "badge-dna-rna-and-nucleotide-metabolism badge-metabolism badge-replication",
    "metabolism" = "badge-metabolism",
    "replication" = "badge-replication badge-metabolism",
    "lysis" = "badge-lysis",
    "integration and excision" = "badge-integration-and-excision badge-integration badge-lysogeny",
    "lysogeny" = "badge-lysogeny badge-integration",
    "transcription regulation" = "badge-transcription-regulation badge-regulation",
    "regulation" = "badge-regulation",
    "moron, auxiliary metabolic gene and host takeover" = "badge-moron-auxiliary-metabolic-gene-and-host-takeover badge-moron badge-amg",
    "moron" = "badge-moron badge-amg",
    "amg" = "badge-amg badge-moron",
    "other" = "badge-other",
    "unknown function" = "badge-unknown-function badge-unknown badge-hypothetical",
    "unknown" = "badge-unknown badge-unknown-function",
    "hypothetical" = "badge-hypothetical badge-unknown"
  )

  if (c_lower %in% names(alias_map)) {
    return(alias_map[[c_lower]])
  }
  paste("badge-unknown", clean_slug)
}

#' Format Safety Alert Badge
#'
#' @param flag_counts Numeric vector of safety flag counts.
#' @return Character vector of HTML badge spans.
#' @keywords internal
#' @noRd
format_safety_badge <- function(flag_counts) {
  vapply(flag_counts, function(n) {
    if (is.na(n) || n == 0) {
      "<span class='badge badge-soft-neutral'>0 Alerts</span>"
    } else {
      sprintf("<span class='badge badge-soft-danger'>%d Alerts</span>", n)
    }
  }, character(1))
}

#' Format PHROG Functional Category Badge
#'
#' @param category Character vector of PHROG category names.
#' @param color_hex Character vector of associated hex color codes.
#' @return Character vector of HTML badge spans.
#' @keywords internal
#' @noRd
format_phrog_badge <- function(category, color_hex) {
  mapply(function(cat, col) {
    if (is.na(cat) || !nzchar(trimws(cat))) cat <- "unknown function"
    badge_slug <- get_phrog_badge_class(cat)
    sprintf("<span class='badge badge-phrog %s'>%s</span>", badge_slug, cat)
  }, category, color_hex, USE.NAMES = FALSE)
}

#' Format Biosafety Safety Table Cell Badge
#'
#' @param flag_type Character vector of safety flag types (e.g. 'toxin', 'amr').
#' @param severity Character vector of flag severity levels (e.g. 'critical', 'warning', 'info').
#' @return Character vector of formatted HTML table cell badge spans.
#' @keywords internal
#' @noRd
format_safety_cell <- function(flag_type, severity) {
  mapply(function(ft, sev) {
    if (is.na(ft) || !nzchar(ft)) {
      "<span class='text-muted'>-</span>"
    } else {
      badge_class <- if (sev == "critical") "badge-soft-danger" else if (sev == "warning") "badge-soft-warning" else "badge-soft-info"
      sprintf("<span class='badge %s'>%s</span>", badge_class, toupper(ft))
    }
  }, flag_type, severity, USE.NAMES = FALSE)
}
