#' Interactive Genome Track Visualizer Module UI
#'
#' @description
#' Provides dedicated, high-performance genomic visualization via Gosling.js GPU tracks
#' alongside CRAN-native linear ggplot tracks, supporting circular wrap-around normalization,
#' multi-track stacking (GC content, GC skew), zoom/pan controls, and clean drill-down
#' links into the dedicated Protein Inspector.
#'
#' @param id Module namespace id.
#' @export
mod_genome_viz_ui <- function(id) {
  ns <- shiny::NS(id)

  shiny::tags$div(
    class = "genome-viz-workbench",
    if (requireNamespace("shiny.gosling", quietly = TRUE)) shiny.gosling::use_gosling(),
    shiny::tags$script(shiny::HTML(sprintf(
      "(function() {
        var containerId = '%s';
        var inputId = '%s';
        var downX = null, downY = null;
        var lastTooltip = null, lastTooltipAt = 0;

        function extractTooltipData() {
          var tips = document.querySelectorAll('[class*=\"tooltip\"], [id*=\"tooltip\"], div[style*=\"position: fixed\"], div[style*=\"position: absolute\"], table');
          for (var i = 0; i < tips.length; i++) {
            var el = tips[i];
            if (el.closest && el.closest('.dataTables_wrapper')) continue;
            var txtRaw = el.textContent || '';
            if (txtRaw.length > 1500) continue;
            var style = window.getComputedStyle(el);
            if (style.display === 'none' || style.visibility === 'hidden' || style.opacity === '0') continue;
            var rect = el.getBoundingClientRect();
            if (!rect || rect.width === 0) continue;
            var locusTag = null, startBp = null, endBp = null;
            var rows = el.querySelectorAll('tr');
            for (var r = 0; r < rows.length; r++) {
              var cells = rows[r].querySelectorAll('td, th');
              if (cells.length >= 2) {
                var key = (cells[0].textContent || '').replace(/:$/, '').trim();
                var val = (cells[1].textContent || '').trim();
                if (key === 'Locus Tag' && val) locusTag = val;
                if (key === 'Start Position (bp)' && val) startBp = parseInt(val.replace(/,/g, ''), 10);
                if (key === 'End Position (bp)' && val) endBp = parseInt(val.replace(/,/g, ''), 10);
              }
            }
            if (!locusTag || !Number.isFinite(startBp) || !Number.isFinite(endBp)) {
              var txt = el.innerText || txtRaw;
              if (!locusTag) {
                var mLocus = txt.match(/Locus\\s*Tag\\s*[:\\t\\r\\n ]+([A-Za-z0-9_.:-]+)/i);
                if (mLocus) locusTag = mLocus[1];
              }
              if (!Number.isFinite(startBp)) {
                var mStart = txt.match(/Start\\s*Position\\s*\\(bp\\)\\s*[:\\t\\r\\n ]+([\\d,]+)/i);
                if (mStart) startBp = parseInt(mStart[1].replace(/,/g, ''), 10);
              }
              if (!Number.isFinite(endBp)) {
                var mEnd = txt.match(/End\\s*Position\\s*\\(bp\\)\\s*[:\\t\\r\\n ]+([\\d,]+)/i);
                if (mEnd) endBp = parseInt(mEnd[1].replace(/,/g, ''), 10);
              }
            }
            if (locusTag || (Number.isFinite(startBp) && Number.isFinite(endBp))) {
              return {
                locus_tag: locusTag || '',
                start: Number.isFinite(startBp) ? startBp : null,
                end: Number.isFinite(endBp) ? endBp : null
              };
            }
          }
          return null;
        }

        document.addEventListener('mousemove', function(e) {
          var box = document.getElementById(containerId);
          if (!box || !box.contains(e.target)) return;
          var tip = extractTooltipData();
          if (tip) { lastTooltip = tip; lastTooltipAt = Date.now(); }
        }, true);

        document.addEventListener('mousedown', function(e) {
          var box = document.getElementById(containerId);
          if (!box || !box.contains(e.target)) { downX = null; downY = null; return; }
          downX = e.clientX;
          downY = e.clientY;
          var tip = extractTooltipData();
          if (tip) { lastTooltip = tip; lastTooltipAt = Date.now(); }
        }, true);

        document.addEventListener('mouseup', function(e) {
          var prevX = downX, prevY = downY;
          downX = null;
          downY = null;
          var box = document.getElementById(containerId);
          if (!box || !box.contains(e.target)) return;
          if (prevX === null || Math.hypot(e.clientX - prevX, e.clientY - prevY) >= 6) return;
          var data = extractTooltipData();
          if (!data && lastTooltip && (Date.now() - lastTooltipAt) < 1500) {
            data = lastTooltip;
          }
          if (data && (data.locus_tag || (data.start !== null && data.end !== null))) {
            if (window.console && console.debug) console.debug('[pharos-gosling-click]', data);
            if (window.Shiny && typeof window.Shiny.setInputValue === 'function') {
              window.Shiny.setInputValue(inputId, {
                locus_tag: data.locus_tag || '',
                start: data.start,
                end: data.end,
                nonce: Date.now()
              }, { priority: 'event' });
            }
          }
        }, true);
      })();",
      ns("gosling_viz"),
      ns("gosling_click")
    ))),

    # Fresnel Optics Docked View Toolbar (36px)
    shiny::div(
      class = "workbench-toolbar-dock",
      shiny::div(
        class = "d-flex align-items-center gap-3",
        shiny::tags$span(class = "fw-bold text-main fs-7 text-uppercase tracking-wider", "Genome Map"),
        shiny::tags$span(class = "badge badge-soft-primary", "Interactive Track Viewer")
      ),
      # Inline Phage Isolate Selector
      shiny::div(
        class = "d-flex align-items-center gap-2",
        shiny::tags$span(class = "fs-8 fw-semibold text-secondary text-uppercase tracking-wider", "Isolate:"),
        shiny::div(
          style = "min-width: 260px; max-width: 380px;",
          shiny::selectizeInput(
            ns("inline_phage_picker"),
            label = NULL,
            choices = NULL,
            multiple = FALSE,
            options = list(
              placeholder = "Select phage isolate...",
              dropdownParent = "body"
            )
          )
        )
      )
    ),

    # Split-Pane Workbench Layout
    shiny::div(
      class = "workbench-panes-split",

      # 1. Collapsible Left Rail (Track Controls & Options)
      shiny::div(
        class = "workbench-rail-left",
        shiny::tags$div(class = "rail-section-header", shiny::icon("sliders-h"), "Render Mode"),
        shiny::div(
          class = "mb-3",
          shiny::radioButtons(
            ns("engine_choice"),
            "Rendering Engine",
            choices = c(
              "Interactive Canvas (Recommended)" = "gosling",
              "Publication Plot (ggplot2)" = "ggplot"
            ),
            selected = "gosling"
          )
        ),
        shiny::tags$div(class = "rail-section-header", shiny::icon("palette"), "Track Styling"),
        shiny::div(
          class = "mb-3",
          shiny::selectInput(
            ns("color_mode"),
            "Color Features By",
            choices = c(
              "Functional Category (PHROG)" = "phrog_category",
              "Strand (+ / -)" = "strand",
              "Feature Type" = "feature_type"
            )
          )
        ),
        shiny::div(
          class = "mb-3",
          shiny::selectInput(
            ns("circular_mode"),
            "Circular Genome Layout",
            choices = c(
              "Split Spanning Features" = "split",
              "Linear Continuous" = "virtual_linear"
            ),
            selected = "split"
          )
        ),
        shiny::conditionalPanel(
          condition = "input.engine_choice == 'ggplot'",
          ns = ns,
          shiny::div(
            class = "mb-3",
            shiny::sliderInput(
              ns("coord_range"),
              "Genomic Window (bp)",
              min = 0,
              max = 50000,
              value = c(0, 50000),
              step = 500
            )
          )
        ),
        shiny::tags$hr(class = "my-3 text-muted"),
        shiny::tags$div(class = "rail-section-header", shiny::icon("chart-line"), "Sequence Metrics Tracks"),
        shiny::uiOutput(ns("genemarks_toggle_ui")),
        shiny::checkboxInput(ns("show_gc_pct"), "GC Content (%)", value = TRUE),
        shiny::checkboxInput(ns("show_gc_skew"), "GC Skew ((G-C)/(G+C))", value = TRUE)
      ),

      # 2. Center Genome Canvas & Compact Feature Overview
      shiny::div(
        class = "workbench-canvas-center",

        # Primary Genome Visualizer Card
        bslib::card(
          class = "mb-4 border shadow-none",
          bslib::card_header(
            shiny::div(
              class = "d-flex justify-content-between align-items-center w-100",
              shiny::div(
                class = "card-header-title",
                shiny::tags$span("Genome Tracks"),
                shiny::tags$small(class = "text-muted ms-2 fw-normal", "(Synchronized pan, zoom, & tooltips)")
              ),
              shiny::tags$span(class = "badge badge-soft-info", "Hover over features for annotations; click for overview")
            )
          ),
          bslib::card_body(
            class = "p-0",
            shiny::conditionalPanel(
              condition = "input.engine_choice == 'gosling'",
              ns = ns,
              shinycssloaders::withSpinner(
                shiny::div(
                  style = "width: 100%; max-width: 100%; overflow-x: auto; height: auto; min-height: 420px;",
                  shiny.gosling::goslingOutput(ns("gosling_viz"))
                ),
                type = 4,
                color = "#0284c7"
              )
            ),
            shiny::conditionalPanel(
              condition = "input.engine_choice == 'ggplot'",
              ns = ns,
              shinycssloaders::withSpinner(
                shiny::plotOutput(ns("genome_plot"), height = "360px", click = ns("plot_click")),
                type = 4,
                color = "#0284c7"
              )
            )
          )
        ),

        # Compact Feature Overview Card (with clean button to Protein Inspector)
        shinycssloaders::withSpinner(
          shiny::uiOutput(ns("gene_overview_card")),
          type = 4,
          color = "#0284c7"
        ),

        # Static Accessory Tracks for ggplot mode
        shiny::conditionalPanel(
          condition = "input.engine_choice == 'ggplot' && input.show_gc_pct == true",
          ns = ns,
          bslib::card(
            class = "mb-4 border shadow-none",
            bslib::card_header(
              shiny::div(
                class = "card-header-title",
                shiny::tags$span("Sliding-Window GC Content Track (%)")
              )
            ),
            bslib::card_body(
              shiny::tags$div(
                class = "w-100",
                shinycssloaders::withSpinner(
                  shiny::plotOutput(ns("gc_pct_plot"), height = "180px"),
                  type = 4,
                  color = "#0284c7"
                )
              )
            )
          )
        ),

        shiny::conditionalPanel(
          condition = "input.engine_choice == 'ggplot' && input.show_gc_skew == true",
          ns = ns,
          bslib::card(
            class = "mb-4 border shadow-none",
            bslib::card_header(
              shiny::div(
                class = "card-header-title",
                shiny::tags$span("Sliding-Window GC Skew Track (G-C)/(G+C)")
              )
            ),
            bslib::card_body(
              shiny::tags$div(
                class = "w-100",
                shinycssloaders::withSpinner(
                  shiny::plotOutput(ns("gc_skew_plot"), height = "180px"),
                  type = 4,
                  color = "#0284c7"
                )
              )
            )
          )
        )
      )
    )
  )
}

#' Interactive Genome Track Visualizer Module Server
#'
#' @param id Module namespace id.
#' @param pool SQLite database pool.
#' @param selected_phage_id Reactive returning active phage ID.
#' @param selected_locus_tag Optional reactive returning locus tag to focus on.
#' @return Reactive returning the currently clicked or selected feature locus tag.
#' @export
mod_genome_viz_server <- function(id, pool, selected_phage_id, selected_locus_tag = NULL) {
  shiny::moduleServer(id, function(input, output, session) {
    # Internal active phage reactive (defaults to selected_phage_id or first in db)
    current_phage_id <- shiny::reactiveVal(NULL)

    # Populate inline isolate selector from database
    shiny::observe({
      shiny::req(pool)
      tryCatch({
        phages <- DBI::dbGetQuery(pool, "SELECT phage_id, accession, organism FROM phages ORDER BY isolate_name ASC, phage_id ASC")
        if (nrow(phages) > 0) {
          labels <- ifelse(
            !is.na(phages$organism) & nzchar(phages$organism),
            paste0(phages$phage_id, " (", phages$organism, ")"),
            phages$phage_id
          )
          choices <- stats::setNames(phages$phage_id, labels)

          # Determine initial selection
          curr <- current_phage_id()
          ext <- if (!is.null(selected_phage_id)) selected_phage_id() else NULL
          init_val <- if (!is.null(curr) && nzchar(curr) && curr %in% phages$phage_id) {
            curr
          } else if (!is.null(ext) && nzchar(ext) && ext %in% phages$phage_id) {
            ext
          } else {
            phages$phage_id[1]
          }

          shiny::updateSelectizeInput(
            session,
            "inline_phage_picker",
            choices = choices,
            selected = init_val
          )
          current_phage_id(init_val)
        }
      }, error = function(e) {
        # Fallback if isolate_name column does not exist
        tryCatch({
          phages <- DBI::dbGetQuery(pool, "SELECT phage_id, accession, organism FROM phages ORDER BY phage_id ASC")
          if (nrow(phages) > 0) {
            labels <- ifelse(
              !is.na(phages$organism) & nzchar(phages$organism),
              paste0(phages$phage_id, " (", phages$organism, ")"),
              phages$phage_id
            )
            choices <- stats::setNames(phages$phage_id, labels)
            curr <- current_phage_id()
            ext <- if (!is.null(selected_phage_id)) selected_phage_id() else NULL
            init_val <- if (!is.null(curr) && nzchar(curr) && curr %in% phages$phage_id) {
              curr
            } else if (!is.null(ext) && nzchar(ext) && ext %in% phages$phage_id) {
              ext
            } else {
              phages$phage_id[1]
            }
            shiny::updateSelectizeInput(
              session,
              "inline_phage_picker",
              choices = choices,
              selected = init_val
            )
            current_phage_id(init_val)
          }
        }, error = function(e2) NULL)
      })
    })

    # Synchronize when parent's selected_phage_id changes
    if (!is.null(selected_phage_id)) {
      shiny::observeEvent(selected_phage_id(), {
        ext_id <- selected_phage_id()
        if (!is.null(ext_id) && nzchar(ext_id) && !identical(ext_id, current_phage_id())) {
          current_phage_id(ext_id)
          shiny::updateSelectizeInput(session, "inline_phage_picker", selected = ext_id)
        }
      }, ignoreInit = TRUE)
    }

    # Synchronize when user changes inline picker
    shiny::observeEvent(input$inline_phage_picker, {
      picker_val <- input$inline_phage_picker
      if (!is.null(picker_val) && nzchar(picker_val) && !identical(picker_val, current_phage_id())) {
        current_phage_id(picker_val)
      }
    }, ignoreInit = TRUE)

    # Effective phage ID: current_phage_id() or fallback to first available in DB
    effective_phage_id <- shiny::reactive({
      p_id <- current_phage_id()
      if (!is.null(p_id) && nzchar(p_id)) return(p_id)

      ext <- if (!is.null(selected_phage_id)) selected_phage_id() else NULL
      if (!is.null(ext) && nzchar(ext)) return(ext)

      if (!is.null(pool)) {
        res <- tryCatch(
          DBI::dbGetQuery(pool, "SELECT phage_id FROM phages ORDER BY phage_id ASC LIMIT 1"),
          error = function(e) data.frame()
        )
        if (nrow(res) > 0 && !is.na(res$phage_id[1])) {
          return(as.character(res$phage_id[1]))
        }
      }
      NULL
    })

    # UI Throttling: Debounce slider inputs by 300ms
    debounced_coords <- shiny::debounce(shiny::reactive(input$coord_range), 300)

    # Active phage length reactive
    phage_len <- shiny::reactive({
      p_id <- effective_phage_id()
      if (is.null(p_id) || is.null(pool)) return(50000L)
      phage_info <- tryCatch(
        DBI::dbGetQuery(pool, "SELECT length_bp FROM phages WHERE phage_id = ?", params = list(p_id)),
        error = function(e) data.frame()
      )
      if (nrow(phage_info) > 0 && !is.na(phage_info$length_bp[1])) {
        as.integer(phage_info$length_bp[1])
      } else {
        50000L
      }
    })

    # Dynamically adjust coordinate slider to match selected phage length
    shiny::observe({
      max_bp <- phage_len()
      shiny::updateSliderInput(session, "coord_range", max = max_bp, value = c(0, max_bp))
    })

    phage_features <- shiny::reactive({
      p_id <- effective_phage_id()
      if (is.null(p_id) || is.null(pool)) return(data.frame())
      tryCatch(query_features_drilldown(pool, p_id), error = function(e) data.frame())
    })

    gc_track_data <- shiny::reactive({
      p_id <- effective_phage_id()
      if (is.null(p_id) || is.null(pool)) return(data.frame())
      tryCatch(query_gc_tracks(pool, p_id), error = function(e) data.frame())
    })

    gene_predictions_data <- shiny::reactive({
      p_id <- effective_phage_id()
      if (is.null(p_id) || is.null(pool)) return(data.frame())
      tryCatch(query_gene_predictions(pool, p_id), error = function(e) data.frame())
    })

    output$genemarks_toggle_ui <- shiny::renderUI({
      gms_df <- gene_predictions_data()
      if (is.null(gms_df) || nrow(gms_df) == 0) {
        return(NULL)
      }
      shiny::checkboxInput(session$ns("show_genemarks"), "GeneMarkS Predictions", value = TRUE)
    })

    # 1. Gosling.js Multi-Track Interactive Visualization
    output$gosling_viz <- shiny.gosling::renderGosling({
      df <- phage_features()
      gc_df <- gc_track_data()
      gms_df <- gene_predictions_data()
      p_len <- phage_len()

      build_gosling_phage_view(
        features_df = df,
        gc_tracks_df = gc_df,
        gene_predictions_df = gms_df,
        genome_length = p_len,
        color_by = if (!is.null(input$color_mode) && input$color_mode == "strand") "strand" else "phrog_category",
        show_genemarks = isTRUE(input$show_genemarks),
        show_gc = isTRUE(input$show_gc_pct),
        show_skew = isTRUE(input$show_gc_skew),
        circular_mode = if (!is.null(input$circular_mode) && nzchar(input$circular_mode)) input$circular_mode else "split",
        component_id = session$ns("phage_gosling_canvas")
      )
    })

    # 2. Static ggplot Fallbacks
    output$genome_plot <- shiny::renderPlot({
      df <- phage_features()
      coords <- debounced_coords()
      c_start <- if (length(coords) >= 1) coords[1] else 0
      c_end <- if (length(coords) >= 2) coords[2] else phage_len()
      c_mode <- if (!is.null(input$color_mode) && input$color_mode %in% c("phrog_category", "strand", "feature_type")) {
        input$color_mode
      } else {
        "phrog_category"
      }
      plot_linear_genome(
        features_df = df,
        color_by = c_mode,
        start_pos = c_start,
        end_pos = c_end
      )
    })

    output$gc_pct_plot <- shiny::renderPlot({
      df <- gc_track_data()
      coords <- debounced_coords()
      c_start <- if (length(coords) >= 1) coords[1] else 0
      c_end <- if (length(coords) >= 2) coords[2] else phage_len()
      plot_gc_track(df, metric = "gc_pct", start_pos = c_start, end_pos = c_end)
    })

    output$gc_skew_plot <- shiny::renderPlot({
      df <- gc_track_data()
      coords <- debounced_coords()
      c_start <- if (length(coords) >= 1) coords[1] else 0
      c_end <- if (length(coords) >= 2) coords[2] else phage_len()
      plot_gc_track(df, metric = "gc_skew", start_pos = c_start, end_pos = c_end)
    })

    # 3. Interactive Gene Click Inspector / Overview
    clicked_feature <- shiny::reactiveVal(NULL)

    # Sync locus tag from external reactive
    if (!is.null(selected_locus_tag)) {
      shiny::observe({
        tag <- selected_locus_tag()
        if (!is.null(tag) && nzchar(tag)) {
          df <- phage_features()
          if (nrow(df) > 0) {
            hit <- df[df$locus_tag == tag, ]
            if (nrow(hit) > 0) {
              clicked_feature(hit[1, ])
            }
          }
        }
      })
    }

    shiny::observeEvent(input$plot_click, {
      click <- input$plot_click
      if (is.null(click$x)) return()
      df <- phage_features()
      if (nrow(df) == 0) return()

      hit <- df[df$start_pos <= click$x & df$end_pos >= click$x, ]
      if (nrow(hit) > 0) {
        clicked_feature(hit[1, ])
      } else {
        dists <- pmin(abs(df$start_pos - click$x), abs(df$end_pos - click$x))
        min_idx <- which.min(dists)
        if (length(min_idx) > 0 && dists[min_idx] <= 500) {
          clicked_feature(df[min_idx, ])
        }
      }
    })

    shiny::observeEvent(input$gosling_click, {
      click <- input$gosling_click
      if (is.null(click)) return()
      df <- phage_features()
      if (is.null(df) || nrow(df) == 0) return()

      hit <- data.frame()
      if (!is.null(click$locus_tag) && nzchar(click$locus_tag)) {
        hit <- df[df$locus_tag == click$locus_tag, , drop = FALSE]
      }
      if (nrow(hit) == 0 && !is.null(click$start) && !is.null(click$end)) {
        start_bp <- suppressWarnings(as.numeric(click$start))
        end_bp <- suppressWarnings(as.numeric(click$end))
        if (!is.na(start_bp) && !is.na(end_bp)) {
          hit <- df[df$start_pos <= end_bp & df$end_pos >= start_bp, , drop = FALSE]
        }
      }
      if (nrow(hit) > 0) {
        clicked_feature(hit[1, , drop = FALSE])
      }
    })

    # Compact Feature Overview Card with Clean Button: "Open in Protein Inspector"
    output$gene_overview_card <- shiny::renderUI({
      f <- clicked_feature()
      if (is.null(f)) {
        return(bslib::card(
          class = "mb-4 border shadow-none",
          bslib::card_body(
            class = "py-3",
            shiny::div(
              class = "d-flex align-items-center justify-content-between flex-wrap gap-2 text-muted fs-7",
              shiny::div(
                class = "d-flex align-items-center gap-2",
                shiny::icon("mouse-pointer"),
                shiny::tags$span("Hover over tracks for tooltips, or click any feature arrow above to view details.")
              ),
              shiny::tags$span(class = "badge badge-soft-neutral", "No Feature Selected")
            )
          )
        ))
      }

      current_locus <- f$locus_tag
      current_phage <- if (!is.null(f$phage_id)) f$phage_id else effective_phage_id()

      badge_class <- get_phrog_badge_class(f$phrog_category)

      # Check for safety flags
      safety_df <- tryCatch(
        query_safety_flags_by_locus(pool, current_phage, current_locus),
        error = function(e) data.frame()
      )

      bslib::card(
        class = "mb-4 border shadow-none",
        bslib::card_header(
          class = "bg-subtle border-bottom py-2",
          shiny::div(
            class = "d-flex justify-content-between align-items-center w-100 flex-wrap gap-2",
            shiny::div(
              class = "d-flex align-items-center gap-2",
              shiny::tags$span(class = "fs-7 fw-bold text-main text-uppercase tracking-wider", "Selected Feature:"),
              shiny::tags$code(class = "font-monospace fs-7 text-primary px-2 py-0 bg-white rounded border", current_locus),
              if (!is.na(f$gene_symbol) && nzchar(f$gene_symbol)) {
                shiny::tags$span(class = "text-muted fw-semibold fs-7", paste0("(", f$gene_symbol, ")"))
              }
            ),
            shiny::div(
              class = "d-flex align-items-center gap-2",
              shiny::tags$span(class = "badge badge-soft-neutral", f$feature_type),
              shiny::tags$span(class = paste("badge badge-phrog", badge_class), f$phrog_category),
              shiny::actionButton(
                session$ns("btn_open_inspector_from_viz"),
                "Inspect Feature",
                class = "btn btn-sm btn-primary",
                icon = shiny::icon("microscope")
              )
            )
          )
        ),
        bslib::card_body(
          class = "py-3 px-4",
          shiny::div(
            class = "row g-3 align-items-center",
            shiny::div(
              class = "col-12 col-md-5",
              shiny::tags$small(class = "text-secondary d-block fs-8 text-uppercase fw-bold", "Predicted Product"),
              shiny::tags$span(class = "fw-medium text-main fs-7", f$product)
            ),
            shiny::div(
              class = "col-6 col-md-2",
              shiny::tags$small(class = "text-secondary d-block fs-8 text-uppercase fw-bold", "Coordinates"),
              shiny::tags$span(class = "font-monospace fs-7 tabular-nums", sprintf("%s - %s bp", format(f$start_pos, big.mark = ","), format(f$end_pos, big.mark = ",")))
            ),
            shiny::div(
              class = "col-6 col-md-2",
              shiny::tags$small(class = "text-secondary d-block fs-8 text-uppercase fw-bold", "Strand"),
              shiny::tags$span(
                class = paste("badge fs-8", if (f$strand == 1) "badge-soft-primary" else "badge-soft-warning"),
                if (f$strand == 1) "+ (Forward)" else "- (Reverse)"
              )
            ),
            shiny::div(
              class = "col-12 col-md-3",
              shiny::tags$small(class = "text-secondary d-block fs-8 text-uppercase fw-bold", "Safety Screening"),
              if (nrow(safety_df) > 0) {
                shiny::tags$span(class = "badge badge-soft-danger fs-8", paste(nrow(safety_df), "Active Safety Flags"))
              } else {
                shiny::tags$span(class = "badge badge-soft-success fs-8", "Clear (No Safety Flags)")
              }
            )
          )
        )
      )
    })

    # Observer for "Inspect Feature" button click
    shiny::observeEvent(input$btn_open_inspector_from_viz, {
      f <- clicked_feature()
      shiny::req(f)
      root_session <- session$userData$root_session
      target_session <- if (!is.null(root_session)) root_session else session$parent

      if (!is.null(target_session)) {
        tryCatch(
          bslib::nav_select("navbar_id", selected = "Phage Catalog", session = target_session),
          error = function(e) NULL
        )
      }
    })

    return(shiny::reactive({
      f <- clicked_feature()
      if (!is.null(f)) f$locus_tag else NULL
    }))
  })
}
