# Pharos Master UI Definition
# Precision Scientific Genome Workbench ("Fresnel Optics" Architecture)

ui <- bslib::page_navbar(
  id = "navbar_id",
  title = shiny::tags$span(
    class = "d-inline-flex align-items-center gap-2",
    # Minimalist Inline SVG Lighthouse / Fresnel Beam Logo
    shiny::HTML('<svg class="pharos-brand-logo" viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="2" stroke-linecap="round" stroke-linejoin="round">
      <path d="M12 2L4 21h16L12 2z"/>
      <path d="M12 2v7"/>
      <circle cx="12" cy="9" r="2"/>
      <path d="M6 17h12"/>
      <line x1="2" y1="9" x2="6" y2="9"/>
      <line x1="18" y1="9" x2="22" y2="9"/>
    </svg>'),
    shiny::tags$span(class = "pharos-brand-text", "PHAROS"),
    shiny::tags$span(
      class = "pharos-version-pill",
      paste0("v", tryCatch(as.character(utils::packageVersion("pharos")), error = function(e) "0.1.0"))
    )
  ),
  window_title = "Pharos | Scientific Genome Workbench",
  theme = bslib::bs_theme(
    version = 5,
    bg = "#f8fafc",
    fg = "#0f172a",
    primary = "#0284c7",
    secondary = "#475569",
    success = "#10b981",
    info = "#0284c7",
    warning = "#d97706",
    danger = "#ef4444",
    base_font = bslib::font_google("Inter"),
    code_font = bslib::font_google("JetBrains Mono")
  ) |>
    bslib::bs_add_variables(
      "border-color" = "#e2e8f0",
      "card-border-color" = "#e2e8f0",
      "card-cap-bg" = "#f1f5f9",
      "card-border-radius" = "6px",
      "btn-border-radius" = "4px",
      "input-border-radius" = "4px",
      "input-border-color" = "#e2e8f0",
      "input-focus-border-color" = "#0284c7",
      "navbar-bg" = "#ffffff"
    ),
  header = shiny::tags$head(
    shiny::tags$meta(charset = "utf-8"),
    shiny::tags$meta(name = "viewport", content = "width=device-width, initial-scale=1"),
    shiny::tags$link(rel = "preconnect", href = "https://fonts.googleapis.com"),
    shiny::tags$link(rel = "preconnect", href = "https://fonts.gstatic.com", crossorigin = "anonymous"),
    shiny::tags$link(
      rel = "stylesheet",
      href = "https://fonts.googleapis.com/css2?family=Inter:wght@400;500;600;700&family=JetBrains+Mono:wght@400;500;600&display=swap"
    ),
    shiny::tags$link(rel = "stylesheet", type = "text/css", href = "custom.css?v=1.3.0"),
    shiny::tags$link(rel = "stylesheet", type = "text/css", href = "pharos.css?v=1.3.1"),
    # PDBe Mol* 3D Macromolecular Viewer CSS and JS
    shiny::tags$link(
      rel = "stylesheet",
      type = "text/css",
      href = "https://cdn.jsdelivr.net/npm/pdbe-molstar@3.12.0/build/pdbe-molstar.css"
    ),
    shiny::tags$script(
      src = "https://cdn.jsdelivr.net/npm/pdbe-molstar@3.12.0/build/pdbe-molstar-plugin.js"
    ),
    shiny::tags$script(shiny::HTML("
      $(document).on('shiny:connected', function() {
        if (!window._pharosCloseHandlerRegistered) {
          window._pharosCloseHandlerRegistered = true;
          Shiny.addCustomMessageHandler('pharos-close-tab', function(msg) {
            try { window.open('', '_self', ''); } catch (e) {}
            try { window.close(); } catch (e) {}
            setTimeout(function() {
              if (!window.closed && document.body) {
                var text = (msg && msg.message) ? msg.message : 'Pharos has stopped. You may close this tab.';
                document.body.innerHTML = '<div style=\"display:flex;align-items:center;justify-content:center;min-height:100vh;font-family:Inter,sans-serif;background:#f8fafc;color:#334155;\"><div style=\"text-align:center;padding:2rem;border:1px solid #e2e8f0;border-radius:8px;background:#fff;\"><h4 style=\"margin:0 0 0.5rem 0;color:#0f172a;\">Pharos</h4><p style=\"margin:0;color:#64748b;\">' + text + '</p></div></div>';
              }
            }, 250);
          });
        }
      });
    "))
  ),

  # WORKBENCH PANEL 1: Phage Catalog, Features Browser & Protein Inspector Workflow
  bslib::nav_panel(
    title = "Phage Catalog",
    shiny::tags$div(
      class = "workbench-page-fillable",
      mod_browser_ui("browser_ui")
    )
  ),

  # WORKBENCH PANEL 2: Standalone Interactive Genome Map
  bslib::nav_panel(
    title = "Genome Map",
    shiny::tags$div(
      class = "workbench-page-fillable",
      mod_genome_viz_ui("genome_viz_ui")
    )
  ),

  # WORKBENCH PANEL 3: Standalone Comparative Genomics (Synteny & Pham Clusters)
  bslib::nav_panel(
    title = "Comparative Genomics",
    shiny::tags$div(
      class = "workbench-page-fillable",
      mod_comparative_ui("comparative_ui")
    )
  ),

  # WORKBENCH PANEL 4: Standalone Import & Pipelines (PHANTOM Runner & GenBank/FASTA Ingest)
  bslib::nav_panel(
    title = "Import & Pipelines",
    shiny::tags$div(
      class = "workbench-page-fillable",
      mod_ingest_ui("ingest_ui")
    )
  ),

  # WORKBENCH PANEL 5: Standalone Batch Export Engine
  bslib::nav_panel(
    title = "Export",
    shiny::tags$div(
      class = "workbench-page-fillable",
      mod_export_ui("export_ui")
    )
  ),

  bslib::nav_spacer(),

  bslib::nav_item(
    shiny::actionLink(
      inputId = "btn_check_update",
      label = shiny::tags$span(
        class = "d-inline-flex align-items-center gap-1 fs-8 fw-semibold text-secondary",
        shiny::icon("sync-alt"),
        "Updates"
      ),
      class = "nav-link"
    )
  ),

  bslib::nav_item(
    shiny::actionLink(
      inputId = "btn_quit_app",
      label = shiny::tags$span(
        class = "d-inline-flex align-items-center gap-1 fs-8 fw-semibold text-danger",
        shiny::icon("power-off"),
        "Quit"
      ),
      class = "nav-link"
    )
  )
)
