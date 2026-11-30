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

  shiny::tagList(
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
            shinycssloaders::withSpinner(
              DT::dataTableOutput(ns("phages_table")),
              type = 4,
              color = "#0284c7"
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

        # Full-Width Features & Annotations Table
        bslib::card(
          class = "mb-4 border shadow-none",
          bslib::card_header(
            class = "bg-subtle border-bottom py-2",
            shiny::div(
              class = "d-flex justify-content-between align-items-center w-100",
              shiny::div(
                class = "card-header-title",
                shiny::tags$span("Genomic Features & Annotations"),
                shiny::tags$small(class = "text-muted ms-2 fw-normal", "(Select a row to inspect annotations and sequence)")
              ),
              shiny::div(
                class = "d-flex align-items-center gap-2",
                shiny::uiOutput(ns("features_row_counter"))
              )
            )
          ),
          bslib::card_body(
            class = "p-0",
            shinycssloaders::withSpinner(
              DT::dataTableOutput(ns("features_table")),
              type = 4,
              color = "#0284c7"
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
#' @return Reactive list with selected_phage_id, features_data, selected_locus_tag,
#'   nav_trigger (event reactive for tab jumps: list(action, target, phage_id, locus_tag)),
#'   and navigate_to (function to switch internal views or focus locus).
#' @export
mod_browser_server <- function(id, pool, refresh_trigger = NULL,
                               selected_phage_id_init = NULL,
                               selected_locus_tag_init = NULL) {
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

    # Curation trigger for refreshing features
    curation_trigger <- shiny::reactiveVal(0)

    # 1. Catalog Data Reactive
    catalog_data <- shiny::reactive({
      if (!is.null(refresh_trigger)) refresh_trigger()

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
          `Length (bp)` = character(0),
          `GC Content` = character(0),
          Topology = character(0),
          Source = character(0),
          `Features` = character(0),
          `Safety Alerts` = character(0),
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

      display_df <- data.frame(
        `Phage ID` = paste0("<code class='text-primary fw-semibold font-monospace'>", df$phage_id, "</code>"),
        Accession = ifelse(is.na(df$accession) | df$accession == "", "-", paste0("<span class='font-monospace text-secondary'>", df$accession, "</span>")),
        Organism = df$organism,
        `Length (bp)` = paste0("<span class='tabular-nums font-monospace'>", format(df$length_bp, big.mark = ","), "</span>"),
        `GC Content` = paste0("<span class='tabular-nums font-monospace'>", sprintf("%.1f%%", df$gc_content * 100), "</span>"),
        Topology = df$topology,
        Source = switch_source_label(df$source_type),
        `Features` = paste0("<span class='tabular-nums font-monospace'>", format(df$total_features, big.mark = ","), "</span>"),
        `Safety Alerts` = format_safety_badge(df$total_safety_flags),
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
            list(className = "dt-center", targets = c(1, 3, 4, 5, 6, 7, 8))
          )
        ),
        rownames = FALSE
      )
    })

    # Selected Phage Tracking
    selected_phage_id <- shiny::reactive({
      s <- input$phages_table_rows_selected
      df <- catalog_data()
      if (length(s) > 0 && nrow(df) >= s) {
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

      shiny::tags$div(
        shiny::tags$h4(
          class = "mb-1 text-primary fw-bold d-flex align-items-center gap-2",
          phage_row$phage_id,
          shiny::tags$span(class = "text-muted fs-6 fw-normal ms-2", phage_row$organism)
        ),
        shiny::tags$div(
          class = "d-flex gap-2 flex-wrap mt-1",
          shiny::tags$span(class = "badge badge-soft-neutral", paste("Length:", format(phage_row$length_bp, big.mark = ","), "bp")),
          shiny::tags$span(class = "badge badge-soft-neutral", paste("GC:", sprintf("%.1f%%", phage_row$gc_content * 100))),
          shiny::tags$span(class = "badge badge-soft-neutral", paste("Topology:", phage_row$topology)),
          shiny::tags$span(class = "badge badge-soft-info", paste("Source:", phage_row$source_type)),
          shiny::tags$span(class = "badge badge-soft-primary", paste(phage_row$total_features, "CDS/Features")),
          if (phage_row$total_safety_flags > 0) {
            shiny::tags$span(class = "badge badge-soft-danger", paste(phage_row$total_safety_flags, "Safety Flags"))
          }
        )
      )
    })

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
          `Biosafety Alert` = character(0),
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

      gseq <- tryCatch(
        load_phage_genome_seq(pool, df$phage_id[1]),
        error = function(e) NULL
      )

      alt_starts_col <- vapply(seq_len(nrow(df)), function(i) {
        ft <- df$feature_type[i]
        if (is.na(ft) || ft != "CDS") {
          return("<span class='text-muted'>-</span>")
        }
        nt_i <- df$nt_seq[i]
        s_i <- df$start_pos[i]
        e_i <- df$end_pos[i]
        st_i <- df$strand[i]
        n_alt <- if (is.null(nt_i) || is.na(nt_i) || is.na(s_i) || is.na(e_i) || is.na(st_i)) {
          0L
        } else {
          tryCatch(
            count_alternative_starts(
              nt_seq = nt_i,
              current_start = s_i,
              current_end = e_i,
              strand = st_i,
              genome_seq = gseq
            ),
            error = function(e) 0L
          )
        }
        if (n_alt > 0L) {
          sprintf("<span class='badge badge-soft-info'>Yes (%d)</span>", n_alt)
        } else {
          "<span class='text-muted'>No</span>"
        }
      }, character(1))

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
        `Biosafety Alert` = format_safety_cell(df$flag_type, df$safety_severity),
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
                    shiny::tags$span(paste(nchar(feat$aa_seq), "residues"))
                  ),
                  feat$aa_seq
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
                    shiny::tags$span(paste(nchar(feat$nt_seq), "bases"))
                  ),
                  feat$nt_seq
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
    active_blast_seq <- shiny::reactiveVal(NULL)
    active_blast_label <- shiny::reactiveVal("Annotated Start")

    # 3D Structure Resolution state
    structure_status <- shiny::reactiveVal("idle") # 'idle', 'loading', 'loaded', 'not_found', 'error'
    structure_model_data <- shiny::reactiveVal(NULL)
    structure_error_msg <- shiny::reactiveVal("")

    # Reset blast, alt-start & structure state when locus changes
    shiny::observeEvent(current_selected_locus(), {
      blast_status("idle")
      blast_hits(data.frame())
      blast_error_msg("")
      blast_progress_msg("Connecting to NCBI QBlast...")
      active_blast_seq(NULL)
      active_blast_label("Annotated Start")

      structure_status("idle")
      structure_model_data(NULL)
      structure_error_msg("")
    }, ignoreNULL = FALSE)

    # Alternative starts for current inspector feature
    alt_starts_data <- shiny::reactive({
      f <- inspector_feature()
      if (is.null(f)) return(data.frame())

      nt <- if (!is.null(f$nt_seq) && !is.na(f$nt_seq)) f$nt_seq else ""
      gseq <- tryCatch(
        load_phage_genome_seq(pool, f$phage_id),
        error = function(e) NULL
      )
      find_alternative_starts(
        nt_seq = nt,
        current_start = f$start_pos,
        current_end = f$end_pos,
        strand = f$strand,
        genome_seq = gseq,
        window_bp = Inf
      )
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

      build_gosling_feature_micro_track(
        feature_row = f,
        gene_predictions_df = gms_df,
        alt_starts_df = alt_starts_data(),
        genome_length = g_len,
        flank_bp = flank_bp,
        component_id = session$ns("inspector_gosling_micro")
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
                    shiny::tags$span(class = "ms-1 font-monospace text-muted", sprintf("(E-value: %.2e)", sf$evalue))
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
      pharokka_row <- if (nrow(annots_df) > 0) annots_df[annots_df$tool_source == "pharokka", ] else data.frame()
      phold_row    <- if (nrow(annots_df) > 0) annots_df[annots_df$tool_source == "phold", ] else data.frame()
      phynteny_row <- if (nrow(annots_df) > 0) annots_df[annots_df$tool_source == "phynteny", ] else data.frame()
      genbank_row  <- if (nrow(annots_df) > 0) annots_df[annots_df$tool_source == "genbank", ] else data.frame()

      render_tool_block <- function(annotation_type, tool_badge, source_app, product, phrog_id, phrog_cat, metrics_ui = NULL) {
        has_data <- !is.null(product) && nzchar(product) && product != "-"
        shiny::div(
          class = "col-12 col-md-4",
          shiny::div(
            class = "card h-100 border rounded-3 p-3 bg-white shadow-xs",
            shiny::div(
              class = "d-flex justify-content-between align-items-center mb-2 pb-2 border-bottom",
              shiny::tags$span(class = "fw-bold text-main fs-7 text-uppercase tracking-wider", annotation_type),
              shiny::tags$span(class = paste("badge", tool_badge), if (has_data) "Available" else "Not Annotated")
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
                    } else {
                      shiny::tags$span(class = "badge badge-soft-neutral", "Unknown")
                    }
                  )
                ),
                metrics_ui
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
      col_pharokka <- render_tool_block("Sequence", "badge-soft-primary", pk_source, pk_prod, pk_id, pk_cat)

      phold_prod <- if (nrow(phold_row) > 0) phold_row$product[1] else NULL
      phold_id   <- if (nrow(phold_row) > 0) phold_row$phrog_id[1] else NULL
      phold_cat  <- if (nrow(phold_row) > 0) phold_row$phrog_category[1] else NULL
      phold_source <- if (nrow(phold_row) > 0) "Phold (Foldseek / ProstT5)" else "Phold (No prediction)"
      phold_metrics <- if (nrow(phold_row) > 0) {
        shiny::div(
          class = "mt-2 pt-2 border-top d-flex gap-3",
          shiny::div(
            shiny::tags$small(class = "text-secondary fs-8 d-block fw-bold text-uppercase", "Bitscore"),
            shiny::tags$span(class = "font-monospace fw-bold fs-7 text-main",
                             if (!is.na(phold_row$bitscore[1])) sprintf("%.1f", phold_row$bitscore[1]) else "-"
            )
          ),
          shiny::div(
            shiny::tags$small(class = "text-secondary fs-8 d-block fw-bold text-uppercase", "E-value"),
            shiny::tags$span(class = "font-monospace fw-bold fs-7 text-main",
                             if (!is.na(phold_row$evalue[1])) sprintf("%.2e", phold_row$evalue[1]) else "-"
            )
          )
        )
      } else NULL
      col_phold <- render_tool_block("Structure", "badge-soft-info", phold_source, phold_prod, phold_id, phold_cat, phold_metrics)

      phyn_prod <- if (nrow(phynteny_row) > 0) phynteny_row$product[1] else NULL
      phyn_id   <- if (nrow(phynteny_row) > 0) phynteny_row$phrog_id[1] else NULL
      phyn_cat  <- if (nrow(phynteny_row) > 0) phynteny_row$phrog_category[1] else NULL
      phyn_source <- if (nrow(phynteny_row) > 0) "Phynteny (Syntenic Transformer)" else "Phynteny (No prediction)"
      phyn_metrics <- if (nrow(phynteny_row) > 0) {
        conf_val <- phynteny_row$confidence_score[1]
        conf_pct <- if (!is.na(conf_val)) sprintf("%.1f%%", conf_val * 100) else "N/A"
        shiny::div(
          class = "mt-2 pt-2 border-top",
          shiny::div(
            class = "d-flex justify-content-between align-items-center mb-1",
            shiny::tags$small(class = "text-secondary fs-8 fw-bold text-uppercase", "Confidence Score"),
            shiny::tags$span(class = "font-monospace fw-bold fs-7 text-main", conf_pct)
          ),
          if (!is.na(conf_val)) {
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
          }
        )
      } else NULL
      col_phynteny <- render_tool_block("Synteny", "badge-soft-success", phyn_source, phyn_prod, phyn_id, phyn_cat, phyn_metrics)

      tab_multi_tool <- bslib::nav_panel(
        title = shiny::div(class = "d-flex align-items-center gap-1", shiny::icon("columns"), "Annotation Consensus"),
        shiny::div(
          class = "p-3",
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
      tab_3d_structure <- bslib::nav_panel(
        title = shiny::div(class = "d-flex align-items-center gap-1", shiny::icon("cube"), "3D Structure"),
        shiny::div(
          class = "p-3",
          shiny::div(
            class = "d-flex justify-content-between align-items-center mb-3 flex-wrap gap-2",
            shiny::div(
              shiny::tags$h6(class = "mb-1 fw-bold text-main", "AlphaFold / Phold 3D Coordinate Viewer"),
              shiny::p(class = "text-muted fs-7 mb-0", "Interactive Mol* WebGL macromolecular visualization of predicted tertiary structure.")
            ),
            shiny::div(
              class = "d-flex gap-2 align-items-center",
              shiny::tags$span(class = "badge badge-soft-info", "Mol* Container Hook"),
              shiny::tags$a(
                class = "btn btn-xs btn-outline-secondary d-inline-flex align-items-center gap-1",
                href = sprintf("https://alphafold.ebi.ac.uk/search/text/%s", current_locus),
                target = "_blank",
                shiny::icon("external-link-alt"),
                "AlphaFold DB"
              )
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
              shiny::p(class = "text-muted fs-7 mb-0", "Query NCBI remote BLASTp to discover homologous proteins and commit curated annotations directly to SQLite.")
            ),
            shiny::div(
              class = "d-flex align-items-center gap-2 flex-wrap",
              shiny::selectInput(
                inputId = session$ns("blast_program_select"),
                label = NULL,
                choices = c(
                  "blastp (Protein -> Protein)" = "blastp",
                  "blastx (Translated NT -> Protein)" = "blastx",
                  "blastn (Nucleotide -> NT)" = "blastn"
                ),
                selected = "blastp",
                width = "220px"
              ),
              shiny::selectInput(
                inputId = session$ns("blast_db_select"),
                label = NULL,
                choices = c(
                  "SwissProt (Fastest)" = "swissprot",
                  "RefSeq Protein (Balanced)" = "refseq_protein",
                  "Non-Redundant / NR (Deep)" = "nr",
                  "PDB Structures" = "pdb"
                ),
                selected = "swissprot",
                width = "210px"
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
                    shiny::tags$span(paste(nchar(f$aa_seq), "residues"))
                  ),
                  f$aa_seq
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
                    shiny::tags$span(paste(nchar(f$nt_seq), "bases"))
                  ),
                  f$nt_seq
                )
              )
            }
          )
        )
      )

      shiny::tagList(
        safety_banner,
        coords_strip,
        bslib::card(
          class = "mb-4 border shadow-none",
          bslib::card_body(
            class = "p-0",
            bslib::navset_card_tab(
              id = session$ns("protein_detail_tabs"),
              tab_multi_tool,
              tab_3d_structure,
              tab_alt_starts,
              tab_blast_curation,
              tab_sequence_inspector
            )
          )
        )
      )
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

      structure_status("loading")
      structure_error_msg("")

      res <- tryCatch({
        resolve_feature_structure(
          locus_tag = cur_locus,
          gene_symbol = cur_gene,
          phage_id = cur_phage,
          product = if (!is.null(f$product) && !is.na(f$product)) f$product else NULL,
          aa_seq = if (!is.null(f$aa_seq) && !is.na(f$aa_seq)) f$aa_seq else NULL
        )
      }, error = function(e) {
        list(found = FALSE, source = "none", error = e$message, label = "Resolution error")
      })

      if (isTRUE(res$found)) {
        structure_model_data(res)
        structure_status("loaded")
      } else {
        structure_model_data(NULL)
        structure_status("not_found")
        structure_error_msg(if (!is.null(res$error)) res$error else "No 3D structure found.")
      }
    }, ignoreInit = TRUE)

    output$molstar_viewer_ui <- shiny::renderUI({
      f <- inspector_feature()
      current_locus <- if (!is.null(f)) f$locus_tag else "feature"
      st <- structure_status()

      viewer_dom_id <- session$ns("molstar_viewer")

      if (st == "idle") {
        shiny::tags$div(
          id = viewer_dom_id,
          class = "molstar-container border rounded-3 bg-light d-flex flex-column align-items-center justify-content-center p-4",
          style = "min-height: 420px; position: relative; background: #0f172a;",
          shiny::div(
            class = "text-center text-light",
            shiny::div(class = "fs-1 mb-2 text-primary", shiny::icon("cube")),
            shiny::tags$h6(class = "text-white fw-bold mb-1", paste("Structure Model for", current_locus)),
            shiny::tags$p(
              class = "text-subtle fs-7 mb-3",
              style = "color: #94a3b8; max-width: 500px;",
              "Ready to render macromolecular coordinates. Click below to load local PHANTOM predictions or query AlphaFold DB / RCSB PDB."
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
          class = "molstar-container border rounded-3 d-flex flex-column align-items-center justify-content-center p-4",
          style = "min-height: 420px; position: relative; background: #0f172a;",
          shiny::div(
            class = "text-center text-light",
            shiny::div(
              class = "spinner-border text-primary mb-3",
              role = "status",
              style = "width: 2.5rem; height: 2.5rem;"
            ),
            shiny::tags$h6(class = "text-white fw-bold mb-1", "Resolving 3D Coordinates..."),
            shiny::tags$p(
              class = "fs-7 mb-0",
              style = "color: #94a3b8;",
              "Searching local PHANTOM run directory and querying AlphaFold DB / RCSB PDB APIs..."
            )
          )
        )
      } else if (st == "not_found") {
        err <- structure_error_msg()
        shiny::tags$div(
          id = viewer_dom_id,
          class = "molstar-container border rounded-3 d-flex flex-column align-items-center justify-content-center p-4",
          style = "min-height: 420px; position: relative; background: #0f172a;",
          shiny::div(
            class = "text-center text-light",
            shiny::div(class = "fs-1 mb-2 text-warning", shiny::icon("exclamation-circle")),
            shiny::tags$h6(class = "text-white fw-bold mb-2", "No 3D Structure Found"),
            shiny::tags$p(
              class = "fs-7 mb-3",
              style = "color: #cbd5e1; max-width: 550px;",
              if (nzchar(err)) err else "No predicted or experimental tertiary structure model found in local PHANTOM run or AlphaFold/PDB databases."
            ),
            shiny::tags$p(
              class = "fs-8 mb-3 text-muted",
              style = "max-width: 500px;",
              "Run ColabFold or AlphaFold within the PHANTOM pipeline to generate de novo 3di / tertiary structure models for this locus."
            ),
            shiny::div(
              class = "d-flex gap-2 justify-content-center",
              shiny::tags$button(
                id = session$ns("btn_load_structure"),
                class = "btn btn-sm btn-outline-light d-inline-flex align-items-center gap-2",
                shiny::icon("redo"),
                "Retry Structure Search"
              ),
              shiny::tags$a(
                class = "btn btn-sm btn-outline-info d-inline-flex align-items-center gap-2",
                href = sprintf("https://alphafold.ebi.ac.uk/search/text/%s", current_locus),
                target = "_blank",
                shiny::icon("external-link-alt"),
                "Search AlphaFold DB"
              )
            )
          )
        )
      } else if (st == "loaded") {
        res <- structure_model_data()
        target_el_id <- paste0("molstar_viewport_", session$ns("inner"))

        # Prepare JavaScript loader invocation
        init_js <- if (res$data_type == "url") {
          sprintf(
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
                  bgColor: { r: 15, g: 23, b: 42 },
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
            res$data,
            res$format,
            res$format
          )
        } else {
          # Direct content via base64 data URI
          b64 <- jsonlite::base64_enc(charToRaw(res$data))
          mime <- if (res$format == "cif") "chemical/x-mmcif" else "chemical/x-pdb"
          data_uri <- paste0("data:", mime, ";base64,", b64)

          sprintf(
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
                  bgColor: { r: 15, g: 23, b: 42 },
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
            data_uri,
            res$format,
            res$format
          )
        }

        shiny::tagList(
          shiny::tags$div(
            class = "d-flex justify-content-between align-items-center mb-2 px-1",
            shiny::tags$div(
              shiny::tags$span(class = "badge badge-soft-success me-2", shiny::icon("check"), "Mounted"),
              shiny::tags$span(class = "text-muted fs-7", res$label)
            ),
            shiny::tags$button(
              id = session$ns("btn_load_structure"),
              class = "btn btn-xs btn-outline-secondary d-inline-flex align-items-center gap-1",
              shiny::icon("redo"),
              "Reload"
            )
          ),
          shiny::tags$div(
            id = viewer_dom_id,
            class = "molstar-container border rounded-3 position-relative overflow-hidden",
            style = "height: 520px; width: 100%; min-height: 480px; background: #0f172a;",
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

      shiny::tagList(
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
          class = "mb-4 border shadow-none",
          bslib::card_header(
            class = "bg-subtle border-bottom py-2",
            shiny::div(
              class = "d-flex justify-content-between align-items-center",
              shiny::tags$strong(class = "text-main fs-7", "Local Genomic Context (CDS, GeneMarkS & Alternative Starts)"),
              shiny::tags$span(class = "badge badge-soft-neutral", "±500 bp Window")
            )
          ),
          bslib::card_body(
            class = "p-2",
            shiny::div(
              style = "width: 100%; max-width: 100%; height: auto; min-height: 180px; overflow-x: auto;",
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
    shiny::observe({
      df_starts <- alt_starts_data()
      if (nrow(df_starts) == 0) return()
      f <- inspector_feature()
      if (is.null(f)) return()

      lapply(seq_len(nrow(df_starts)), function(i) {
        row <- df_starts[i, ]
        btn_blast <- paste0("btn_alt_blast_", i)
        btn_curate <- paste0("btn_alt_curate_", i)

        # 1. Test in BLAST observer
        shiny::observeEvent(input[[btn_blast]], {
          candidate_aa <- row$aa_seq
          label <- sprintf("%s isoform (%+d bp, %d aa)", row$codon, row$offset_bp, row$protein_len)
          active_blast_seq(candidate_aa)
          active_blast_label(label)

          bslib::nav_select(id = "protein_detail_tabs", selected = "tab_blast_curation", session = session)

          shiny::showNotification(
            sprintf("Alternative isoform selected (%s). Click 'Run Remote BLASTp' to align.", label),
            type = "message",
            duration = 4
          )
        }, ignoreInit = TRUE, once = FALSE)

        # 2. Select this Start observer
        if (!row$is_current) {
          shiny::observeEvent(input[[btn_curate]], {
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
        }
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
        # Protein targets for blastp and blastx
        shiny::updateSelectInput(
          session,
          "blast_db_select",
          choices = c(
            "SwissProt (Fastest)" = "swissprot",
            "RefSeq Protein (Balanced)" = "refseq_protein",
            "Non-Redundant / NR (Deep)" = "nr",
            "PDB Structures" = "pdb"
          ),
          selected = "swissprot"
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
          shiny::tags$span(class = "badge badge-soft-info font-monospace", selected_prog)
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

      target_db <- if (!is.null(input$blast_db_select) && nzchar(input$blast_db_select)) {
        if (prog == "blastn" && !input$blast_db_select %in% c("nt", "refseq_representative_genomes")) "nt" else input$blast_db_select
      } else {
        if (prog == "blastn") "nt" else "swissprot"
      }

      blast_status("running")
      blast_hits(data.frame())
      blast_error_msg("")
      blast_progress_msg(sprintf("Submitting %s to NCBI QBlast against '%s'...", prog, target_db))

      hits <- tryCatch({
        shiny::withProgress(message = paste0("NCBI BLAST (", prog, " -> ", target_db, ")"), value = 0.1, {
          run_ncbi_blast(
            sequence = seq_to_blast,
            program = prog,
            database = target_db,
            max_hits = 10,
            poll_interval = 6,
            max_poll_time = 300,
            mock_fallback = FALSE,
            progress_callback = function(msg, rid, elapsed, rtoe = NULL) {
              blast_progress_msg(msg)
              if (!is.null(rid)) {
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
        e_str <- if (!is.na(h$evalue)) sprintf("%.2e", h$evalue) else "-"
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
              shiny::tags$th(class = "text-center", "% Identity"),
              shiny::tags$th(class = "text-center", "% Coverage"),
              shiny::tags$th(class = "text-center", "E-value"),
              shiny::tags$th(class = "text-center", "Bitscore"),
              shiny::tags$th(class = "text-end", "Action")
            )
          ),
          shiny::tags$tbody(rows)
        )
      )
    })

    # Observers for Curate as Primary hit buttons
    shiny::observe({
      hits <- blast_hits()
      if (nrow(hits) == 0) return()
      f <- inspector_feature()
      if (is.null(f)) return()

      lapply(seq_len(nrow(hits)), function(i) {
        btn_name <- paste0("curate_hit_", i)
        shiny::observeEvent(input[[btn_name]], {
          h <- hits[i, ]
          cur_locus <- f$locus_tag
          cur_prod  <- h$title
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
