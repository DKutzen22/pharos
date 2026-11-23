#' Phage Catalog & Features Browser Shiny Module UI
#'
#' @description
#' Provides an expansive, searchable Phage Catalog view with metric value boxes,
#' and a dedicated full-page Features Drill-Down view styled with a modern SaaS aesthetic.
#'
#' @param id Module namespace id.
#' @export
mod_browser_ui <- function(id) {
  ns <- shiny::NS(id)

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
            shiny::h2(class = "hero-title", shiny::icon("viruses", class = "me-2 text-primary"), "Bacteriophage Catalog"),
            shiny::p(class = "hero-subtitle", "Explore, search, and drill down into annotated phage genomes, coding sequences, and safety alerts.")
          ),
          shiny::div(
            shiny::actionButton(
              ns("btn_open_drilldown"),
              "Open Features Drill-Down",
              icon = shiny::icon("arrow-right"),
              class = "btn-primary"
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
              shiny::icon("filter", class = "text-primary"),
              shiny::tags$span("Filter & Query Parameters")
            )
          ),
          bslib::card_body(
            fillable = FALSE,
            style = "overflow: visible !important;",
            bslib::layout_columns(
              col_widths = c(4, 3, 3, 2),
              shiny::textInput(
                ns("search_query"),
                "Search Isolates / Organism / Accession",
                placeholder = "e.g. Lambda, MN013077, Myoviridae..."
              ),
              shiny::selectizeInput(
                ns("source_filter"),
                "Ingestion Source",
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
                  icon = shiny::icon("rotate-left"),
                  class = "btn-outline-secondary w-100"
                )
              )
            )
          )
        ),

        # Large Searchable Phage Catalog Table
        bslib::card(
          bslib::card_header(
            shiny::div(
              class = "d-flex justify-content-between align-items-center w-100",
              shiny::div(
                class = "card-header-title",
                shiny::icon("table-list", class = "text-primary"),
                shiny::tags$span("Phage Isolates Repository"),
                shiny::tags$small(class = "text-muted ms-2 fw-normal", "(Click a row to select isolate)")
              ),
              shiny::uiOutput(ns("catalog_row_counter"))
            )
          ),
          bslib::card_body(
            shinycssloaders::withSpinner(
              DT::dataTableOutput(ns("phages_table")),
              type = 4,
              color = "#2563eb"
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
                  icon = shiny::icon("arrow-left"),
                  class = "btn-outline-secondary"
                ),
                shiny::uiOutput(ns("phage_detail_header"))
              ),
              shiny::div(
                class = "d-flex gap-2",
                shiny::actionButton(
                  ns("btn_jump_to_viz"),
                  "Explore in Genome Visualizer",
                  icon = shiny::icon("chart-line"),
                  class = "btn-primary"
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
              shiny::icon("sliders", class = "text-primary"),
              shiny::tags$span("Feature Query Filters")
            )
          ),
          bslib::card_body(
            fillable = FALSE,
            style = "overflow: visible !important;",
            bslib::layout_columns(
              col_widths = c(4, 4, 2, 2),
              shiny::textInput(
                ns("feat_search"),
                "Search Gene Symbol / Product",
                placeholder = "e.g. terminase, portal, tail..."
              ),
              shiny::selectizeInput(
                ns("phrog_cat_filter"),
                "Filter by PHROG Category",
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
                "Safety Alerts",
                choices = c("All Features" = "all", "Only Flagged" = "flagged"),
                options = list(dropdownParent = "body")
              )
            )
          )
        ),

        # Full-Width Features & Annotations Table
        bslib::card(
          class = "mb-4",
          bslib::card_header(
            shiny::div(
              class = "d-flex justify-content-between align-items-center w-100",
              shiny::div(
                class = "card-header-title",
                shiny::icon("list-check", class = "text-primary"),
                shiny::tags$span("Detailed CDS & Structural Features Table")
              ),
              shiny::uiOutput(ns("features_row_counter"))
            )
          ),
          bslib::card_body(
            shinycssloaders::withSpinner(
              DT::dataTableOutput(ns("features_table")),
              type = 4,
              color = "#2563eb"
            )
          )
        ),

        # Feature Sequence Inspection Box
        shiny::uiOutput(ns("feature_seq_viewer"))
      )
    )
  )
}

#' Phage Catalog & Features Browser Shiny Module Server
#'
#' @param id Module namespace id.
#' @param pool SQLite database pool.
#' @param refresh_trigger Reactive trigger for invalidating catalog data.
#' @return Reactive list with selected_phage_id and features_data.
#' @export
mod_browser_server <- function(id, pool, refresh_trigger = NULL) {
  shiny::moduleServer(id, function(input, output, session) {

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
        return(DT::datatable(empty_df, rownames = FALSE, options = list(dom = "t")))
      }

      display_df <- data.frame(
        `Phage ID` = df$phage_id,
        Accession = ifelse(is.na(df$accession) | df$accession == "", "-", df$accession),
        Organism = df$organism,
        `Length (bp)` = format(df$length_bp, big.mark = ","),
        `GC Content` = sprintf("%.1f%%", df$gc_content * 100),
        Topology = df$topology,
        Source = switch_source_label(df$source_type),
        `Features` = format(df$total_features, big.mark = ","),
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
          dom = "<'row mb-2'<'col-sm-6'l><'col-sm-6 text-end'f>>rt<'row mt-3'<'col-sm-6'i><'col-sm-6 text-end'p>>",
          scrollX = TRUE,
          searchHighlight = TRUE,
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
      } else if (nrow(df) > 0) {
        df$phage_id[1]
      } else {
        NULL
      }
    })

    # 4. Navigation Flow: Open Features Drill-Down Page
    shiny::observeEvent(input$btn_open_drilldown, {
      p_id <- selected_phage_id()
      shiny::req(p_id)
      bslib::nav_select("browser_tabs", selected = "features_view")
    })

    # Back to Catalog Page
    shiny::observeEvent(input$btn_back_to_catalog, {
      bslib::nav_select("browser_tabs", selected = "catalog_view")
    })

    # Jump to Genome Visualizer Tab in Master Nav
    shiny::observeEvent(input$btn_jump_to_viz, {
      p_session <- session$parent
      if (!is.null(p_session)) {
        tryCatch(
          bslib::nav_select("navbar_id", selected = "Genome Visualizer", session = p_session),
          error = function(e) NULL
        )
      }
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
          shiny::icon("dna"),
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

      if (nzchar(trimws(input$feat_search))) {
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
          `Gene` = character(0),
          `Type` = character(0),
          `Start (bp)` = character(0),
          `End (bp)` = character(0),
          `Strand` = character(0),
          `Product` = character(0),
          `PHROG ID` = character(0),
          `PHROG Category` = character(0),
          `Safety Alert` = character(0),
          check.names = FALSE,
          stringsAsFactors = FALSE
        )
        return(DT::datatable(empty_df, rownames = FALSE, options = list(dom = "t")))
      }

      display_df <- data.frame(
        `Locus Tag` = paste0("<code class='text-primary fw-semibold'>", df$locus_tag, "</code>"),
        `Gene` = ifelse(is.na(df$gene_symbol) | df$gene_symbol == "", "-", df$gene_symbol),
        `Type` = df$feature_type,
        `Start (bp)` = format(df$start_pos, big.mark = ","),
        `End (bp)` = format(df$end_pos, big.mark = ","),
        `Strand` = ifelse(df$strand == 1, "+", "-"),
        `Product` = df$product,
        `PHROG ID` = ifelse(is.na(df$phrog_id) | df$phrog_id == "", "-", df$phrog_id),
        `PHROG Category` = format_phrog_badge(df$phrog_category, df$color_hex),
        `Safety Alert` = format_safety_cell(df$flag_type, df$safety_severity),
        check.names = FALSE,
        stringsAsFactors = FALSE
      )

      DT::datatable(
        display_df,
        selection = "single",
        escape = FALSE,
        options = list(
          pageLength = 20,
          lengthMenu = c(10, 20, 50, 100),
          dom = "<'row mb-2'<'col-sm-6'l><'col-sm-6 text-end'f>>rt<'row mt-3'<'col-sm-6'i><'col-sm-6 text-end'p>>",
          scrollX = TRUE,
          searchHighlight = TRUE,
          columnDefs = list(
            list(className = "dt-center", targets = c(2, 3, 4, 5, 7, 8, 9))
          )
        ),
        rownames = FALSE
      )
    })

    # 7. Sequence Inspection Card
    output$feature_seq_viewer <- shiny::renderUI({
      s <- input$features_table_rows_selected
      df <- features_filtered()
      if (length(s) == 0 || nrow(df) < s) return(NULL)

      feat <- df[s, ]
      has_aa <- isTRUE(!is.na(feat$aa_seq[1]) && nzchar(trimws(feat$aa_seq[1])))
      has_nt <- isTRUE(!is.na(feat$nt_seq[1]) && nzchar(trimws(feat$nt_seq[1])))

      if (!has_aa && !has_nt) return(NULL)

      bslib::card(
        class = "mt-4",
        bslib::card_header(
          shiny::div(
            class = "d-flex justify-content-between align-items-center w-100",
            shiny::div(
              class = "card-header-title",
              shiny::icon("code", class = "text-primary"),
              shiny::tags$span("Sequence Inspector: ", shiny::tags$strong(feat$locus_tag))
            ),
            shiny::tags$span(class = "badge badge-soft-neutral", paste(feat$product))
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

    return(list(
      selected_phage_id = selected_phage_id,
      features_data = features_filtered
    ))
  })
}

# Helper formatting functions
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

format_safety_badge <- function(flag_counts) {
  vapply(flag_counts, function(n) {
    if (is.na(n) || n == 0) {
      "<span class='badge badge-soft-neutral'>0 Alerts</span>"
    } else {
      sprintf("<span class='badge badge-soft-danger'>%d Alerts</span>", n)
    }
  }, character(1))
}

format_phrog_badge <- function(category, color_hex) {
  mapply(function(cat, col) {
    if (is.na(cat) || cat == "") cat <- "unknown function"
    badge_slug <- paste0("badge-", gsub("[^a-z0-9]", "-", tolower(cat)))
    sprintf("<span class='badge badge-phrog %s'>%s</span>", badge_slug, cat)
  }, category, color_hex, USE.NAMES = FALSE)
}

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
