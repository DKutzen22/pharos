# Pharos Master UI Definition
# Production-grade layout styled with bslib and Tailwind-inspired SaaS theme

ui <- bslib::page_navbar(
  id = "navbar_id",
  title = shiny::div(
    class = "d-flex align-items-center gap-2",
    shiny::div(
      class = "brand-badge",
      shiny::icon("dna")
    ),
    shiny::tags$span(class = "brand-title", "PHAROS"),
    shiny::tags$span(class = "brand-tag", "PHANTOM HUB")
  ),
  window_title = "Pharos | PHANTOM Phage Genomics Hub",
  theme = bslib::bs_theme(
    version = 5,
    bg = "#f8fafc",
    fg = "#0f172a",
    primary = "#2563eb",
    secondary = "#64748b",
    success = "#10b981",
    info = "#0284c7",
    warning = "#f59e0b",
    danger = "#ef4444",
    base_font = bslib::font_google("Inter"),
    code_font = bslib::font_google("JetBrains Mono")
  ) |>
    bslib::bs_add_variables(
      "border-color" = "#e2e8f0",
      "card-border-color" = "#e2e8f0",
      "card-cap-bg" = "#ffffff",
      "card-border-radius" = "0.75rem",
      "btn-border-radius" = "0.5rem",
      "input-border-radius" = "0.5rem",
      "input-border-color" = "#cbd5e1",
      "input-focus-border-color" = "#3b82f6",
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
    shiny::tags$link(rel = "stylesheet", type = "text/css", href = "custom.css")
  ),
  bslib::nav_panel(
    title = "Phage Catalog",
    icon = shiny::icon("database"),
    shiny::tags$div(
      class = "pharos-shell-container",
      mod_browser_ui("browser_ui")
    )
  ),
  bslib::nav_panel(
    title = "Genome Visualizer",
    icon = shiny::icon("dna"),
    shiny::tags$div(
      class = "pharos-shell-container",
      mod_genome_viz_ui("genome_viz_ui")
    )
  ),
  bslib::nav_panel(
    title = "Comparative Hub",
    icon = shiny::icon("project-diagram"),
    shiny::tags$div(
      class = "pharos-shell-container",
      mod_comparative_ui("comparative_ui")
    )
  ),
  bslib::nav_panel(
    title = "Data Ingestion",
    icon = shiny::icon("cloud-arrow-up"),
    shiny::tags$div(
      class = "pharos-shell-container",
      mod_ingest_ui("ingest_ui")
    )
  ),
  bslib::nav_panel(
    title = "Batch Export",
    icon = shiny::icon("download"),
    shiny::tags$div(
      class = "pharos-shell-container",
      mod_export_ui("export_ui")
    )
  ),
  bslib::nav_spacer(),
  bslib::nav_item(
    shiny::tags$div(
      class = "nav-status-badge d-none d-lg-inline-flex",
      shiny::tags$span(class = "status-dot"),
      shiny::tags$span("SQLite WAL Active"),
      shiny::tags$span(class = "text-muted ms-1", "| v0.1.0")
    )
  )
)
