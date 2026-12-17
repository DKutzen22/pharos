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
        shiny::h2(class = "hero-title", "Import Sequences & Run Pipelines"),
        shiny::p(class = "hero-subtitle", "Upload raw FASTA/FASTQ to run PHANTOM, tune biological settings, or import existing GenBank files.")
      )
    ),

    # Pipeline Card Tabs
    bslib::card(
      class = "mb-4 border shadow-none",
      bslib::card_header(
        shiny::div(
          class = "card-header-title",
          shiny::tags$span("Input Channels")
        )
      ),
      bslib::card_body(
        bslib::navset_card_tab(
          title = NULL,

          # TAB 1: PHANTOM Pipeline (with Run Pipeline, Parameters, and Import Output subpages)
          bslib::nav_panel(
            title = "PHANTOM Pipeline",
            shiny::div(
              class = "pt-3",
              bslib::navset_pill(
                id = ns("pipeline_subtabs"),
                bslib::nav_panel(
                  title = "Run Pipeline",
                  shiny::div(
                    class = "p-3",
              shiny::p(class = "text-muted mb-3", "Upload an assembled phage FASTA/FASTQ file. Pharos will launch PHANTOM asynchronously in the background, run Snakemake annotation rules, and automatically ingest the output into SQLite when complete."),
              bslib::layout_columns(
                col_widths = c(6, 6),
                shiny::div(
                  shiny::fileInput(
                    ns("fasta_file"),
                    "Upload Phage FASTA / FASTQ File",
                    accept = c(".fasta", ".fa", ".fna", ".fastq", ".fq", ".gz"),
                    width = "100%"
                  ),
                  shiny::uiOutput(ns("staged_fasta_info"))
                ),
                shiny::textInput(
                  ns("pipeline_isolate_id"),
                  "Phage Isolate Identifier",
                  placeholder = "Auto-inferred from filename or header (e.g. Lambda_2026)",
                  width = "100%"
                )
              ),
              bslib::layout_columns(
                col_widths = c(4, 4, 4),
                shiny::selectInput(
                  ns("pipeline_program"),
                  "Target Workflow Scope",
                  choices = c(
                    "All Enabled Stages (Annotation + QC + Safety)" = "all",
                    "Annotation + Synteny (Pharokka + Phold + Phynteny)" = "phold_phynteny",
                    "Pharokka Only (Fast Baseline)" = "pharokka",
                    "Phold Only (3D Structural Homology)" = "phold",
                    "Phynteny Only (Syntenic Context)" = "phynteny",
                    "QC Only (SeqKit + CheckV + viralVerify)" = "qc",
                    "Safety Only (BACPHLIP + DefenseFinder)" = "safety"
                  ),
                  selected = "all",
                  width = "100%"
                ),
                shiny::sliderInput(
                  ns("pipeline_cores"),
                  "CPU Cores / Threads",
                  min = 1,
                  max = 16,
                  value = 4,
                  step = 1,
                  width = "100%"
                ),
                shiny::selectInput(
                  ns("pipeline_executor"),
                  "Execution Environment",
                  choices = c("Local Process" = "local", "SLURM Cluster" = "slurm", "Kubernetes" = "k8s"),
                  selected = "local",
                  width = "100%"
                )
              ),
              bslib::layout_columns(
                col_widths = c(4, 8),
                shiny::selectInput(
                  ns("pipeline_backend"),
                  "PHANTOM Backend",
                  choices = c(
                    "Auto-detect" = "auto",
                    "Local (Native)" = "local",
                    "WSL2 (Windows)" = "wsl",
                    "Docker Container" = "docker",
                    "Remote Server (SSH)" = "ssh"
                  ),
                  selected = "auto",
                  width = "100%"
                ),
                shiny::div(
                  shiny::conditionalPanel(
                    condition = sprintf("input['%s'] == 'wsl'", ns("pipeline_backend")),
                    shiny::textInput(
                      ns("backend_wsl_distro"),
                      "WSL Distro (optional)",
                      placeholder = "Default distro (e.g. Ubuntu)",
                      width = "100%"
                    )
                  ),
                  shiny::conditionalPanel(
                    condition = sprintf("input['%s'] == 'docker'", ns("pipeline_backend")),
                    shiny::textInput(
                      ns("backend_docker_image"),
                      "Docker Image",
                      value = "ghcr.io/dkutzen22/phantom:latest",
                      width = "100%"
                    )
                  ),
                  shiny::conditionalPanel(
                    condition = sprintf("input['%s'] == 'ssh'", ns("pipeline_backend")),
                    bslib::layout_columns(
                      col_widths = c(6, 6),
                      shiny::textInput(
                        ns("backend_ssh_host"),
                        "SSH Host (user@server)",
                        placeholder = "e.g. dkutzen@hpc.example.edu",
                        width = "100%"
                      ),
                      shiny::textInput(
                        ns("backend_ssh_dir"),
                        "Remote Work Dir",
                        value = "~/phantom_runs",
                        width = "100%"
                      )
                    )
                  )
                )
              ),
              shiny::uiOutput(ns("phantom_install_banner")),
              shiny::uiOutput(ns("phantom_db_banner")),
              shiny::div(
                class = "mt-3 d-flex align-items-center gap-3 flex-wrap",
                shiny::actionButton(
                  ns("btn_start_pipeline"),
                  "Launch Pipeline",
                  class = "btn-primary",
                  icon = shiny::icon("play")
                ),
                shiny::actionButton(
                  ns("btn_cancel_pipeline"),
                  "Cancel Job",
                  class = "btn-outline-danger",
                  icon = shiny::icon("stop")
                ),
                shiny::uiOutput(ns("pipeline_status_badge"))
              ),

              shiny::uiOutput(ns("pipeline_failure_summary")),

              # Live Console Drawer
              shiny::tags$details(
                class = "mt-3",
                open = NA,
                shiny::tags$summary(class = "fw-bold text-muted fs-7 mb-2", style = "cursor: pointer;", "Execution Console & Milestone Logs (Technical Trace)"),
                shiny::div(
                  class = "p-3 rounded font-monospace pharos-console-drawer",
                  style = "height: 220px; overflow-y: auto; font-size: 0.85rem;",
                  shiny::verbatimTextOutput(ns("pipeline_live_logs"))
                )
              )
            )
          ),

          # Subpage 2: Pipeline Parameters
          bslib::nav_panel(
            title = "Parameters",
            shiny::div(
              class = "p-3",
              shiny::p(class = "text-muted mb-3", "Dynamically tune biological cutoffs, genetic codes, e-value thresholds, and QC parameters in PHANTOM's config.yaml before triggering a run."),
              
              # Section 1: Pharokka Biological Controls
              shiny::tags$h5(class = "text-primary fw-bold mt-2", "Pharokka: CDS Calling & Baseline Homology"),
              bslib::layout_columns(
                col_widths = c(4, 4, 4),
                shiny::selectInput(
                  ns("cfg_gene_predictor"),
                  "Gene Predictor",
                  choices = c(
                    "PHANOTATE (Phage-optimized ab initio)" = "phanotate",
                    "Prodigal (Pyrodigal)" = "prodigal",
                    "Prodigal-GV (Giant viruses / jumbo phages)" = "prodigal-gv",
                    "Pyrodigal-RV (RNA viruses / metagenomes)" = "pyrodigal-rv",
                    "GenBank (Pre-annotated input)" = "genbank"
                  ),
                  selected = "phanotate",
                  width = "100%"
                ),
                shiny::selectInput(
                  ns("cfg_genetic_code"),
                  "Translation Table (Genetic Code)",
                  choices = c("11: Standard Bacterial/Archaeal/Viral" = 11, "4: Mycoplasma/Spiroplasma" = 4),
                  selected = 11,
                  width = "100%"
                ),
                shiny::textInput(
                  ns("cfg_pharokka_evalue"),
                  "PHROG HMM E-Value Cutoff",
                  value = "1e-05",
                  placeholder = "e.g. 1e-05, 1e-10",
                  width = "100%"
                )
              ),
              bslib::layout_columns(
                col_widths = c(4, 4, 4),
                shiny::selectInput(
                  ns("cfg_terminase_strand"),
                  "Terminase (terL) Orientation",
                  choices = c("Positive (+)" = "pos", "Negative (-)" = "neg", "No re-orientation" = "none"),
                  selected = "pos",
                  width = "100%"
                ),
                shiny::checkboxInput(
                  ns("cfg_meta_mode"),
                  "Metagenomic Mode (Non-circular contigs)",
                  value = FALSE
                ),
                shiny::checkboxInput(
                  ns("cfg_split"),
                  "Split multi-contig FASTA files",
                  value = FALSE
                )
              ),
              shiny::tags$hr(class = "my-3"),

              # Section 2: Phold Structural Homology Controls
              shiny::tags$h5(class = "text-primary fw-bold", "Phold: Foldseek 3D Structural Predictions"),
              bslib::layout_columns(
                col_widths = c(4, 4, 4),
                shiny::textInput(
                  ns("cfg_phold_evalue"),
                  "Foldseek E-Value Cutoff",
                  value = "1e-03",
                  placeholder = "e.g. 1e-03, 1e-06",
                  width = "100%"
                ),
                shiny::numericInput(
                  ns("cfg_phold_bitscore"),
                  "Minimum Bitscore",
                  value = 50.0,
                  min = 10.0,
                  max = 500.0,
                  step = 5.0,
                  width = "100%"
                ),
                shiny::sliderInput(
                  ns("cfg_phold_sensitivity"),
                  "Foldseek Search Sensitivity",
                  min = 0.1,
                  max = 1.0,
                  value = 0.6,
                  step = 0.05,
                  width = "100%"
                )
              ),
              shiny::tags$hr(class = "my-3"),

              # Section 3: Phynteny Transformer Controls
              shiny::tags$h5(class = "text-primary fw-bold", "Phynteny: Syntenic Context & Transformer"),
              bslib::layout_columns(
                col_widths = c(6, 6),
                shiny::sliderInput(
                  ns("cfg_phynteny_confidence"),
                  "Minimum Transformer Confidence Cutoff",
                  min = 0.0,
                  max = 1.0,
                  value = 0.50,
                  step = 0.05,
                  width = "100%"
                ),
                shiny::selectInput(
                  ns("cfg_phynteny_model"),
                  "Model Category Weights",
                  choices = c("All Pre-trained Weights" = "all"),
                  selected = "all",
                  width = "100%"
                )
              ),
              shiny::tags$hr(class = "my-3"),

              # Section 4: QC & Safety Controls
              shiny::tags$h5(class = "text-primary fw-bold", "Quality Control & Biosafety Screening"),
              bslib::layout_columns(
                col_widths = c(4, 4, 4),
                shiny::checkboxInput(
                  ns("cfg_run_seqkit"),
                  "Run SeqKit (Sequence Stats)",
                  value = TRUE
                ),
                shiny::checkboxInput(
                  ns("cfg_run_checkv"),
                  "Run CheckV (Completeness & Quality)",
                  value = TRUE
                ),
                shiny::checkboxInput(
                  ns("cfg_run_viral_verify"),
                  "Run viralVerify (Contig Classification)",
                  value = TRUE
                )
              ),
              bslib::layout_columns(
                col_widths = c(4, 4, 4),
                shiny::checkboxInput(
                  ns("cfg_run_bacphlip"),
                  "Run BACPHLIP (Lifestyle Prediction)",
                  value = TRUE
                ),
                shiny::checkboxInput(
                  ns("cfg_run_defense_finder"),
                  "Run DefenseFinder (Anti-Phage Systems)",
                  value = TRUE
                ),
                shiny::numericInput(
                  ns("cfg_checkv_min_len"),
                  "CheckV Minimum Contig Length (bp)",
                  value = 1000,
                  min = 200,
                  max = 50000,
                  step = 500,
                  width = "100%"
                )
              ),
              bslib::layout_columns(
                col_widths = c(6, 6),
                shiny::checkboxInput(
                  ns("cfg_run_card"),
                  "Screen for AMR Genes (CARD)",
                  value = TRUE
                ),
                shiny::checkboxInput(
                  ns("cfg_run_vfdb"),
                  "Screen for Virulence Factors (VFDB)",
                  value = TRUE
                )
              ),
              shiny::div(
                class = "mt-4 d-flex align-items-center gap-3",
                shiny::actionButton(
                  ns("btn_save_config"),
                  "Save Parameters",
                  class = "btn-success",
                  icon = shiny::icon("save")
                ),
                shiny::actionButton(
                  ns("btn_reset_config"),
                  "Reset to Defaults",
                  class = "btn-outline-secondary",
                  icon = shiny::icon("undo")
                ),
                shiny::uiOutput(ns("config_save_status"))
              )
            )
          ),

          # Subpage 3: Import Existing PHANTOM Run Directory
          bslib::nav_panel(
            title = "Import Results",
            shiny::div(
              class = "p-3",
              shiny::p(class = "text-muted mb-3", "Import an entire previously completed PHANTOM Snakemake execution output directory. Supports single-isolate directories or full batch multi-isolate run outputs."),
              shiny::textInput(
                ns("phantom_dir"),
                "PHANTOM Pipeline Output Directory Path",
                placeholder = "e.g. phantom/Output/609 or /path/to/phantom/Output",
                width = "100%"
              ),
              shiny::div(
                class = "mt-3",
                shiny::actionButton(
                  ns("btn_import_phantom"),
                  "Import Annotations",
                  class = "btn-primary"
                )
              )
            )
          )
              )
            )
          ),

          # TAB 2: Combined Local FASTA & GenBank Import
          bslib::nav_panel(
            title = "Upload FASTA / GenBank",
            shiny::div(
              class = "p-3",
              bslib::layout_columns(
                col_widths = c(6, 6),
                shiny::div(
                  class = "p-3 border rounded-3 bg-white h-100",
                  shiny::tags$h6(class = "fw-bold text-main mb-2", "FASTA Genomes (Batch or Single)"),
                  shiny::p(class = "text-muted fs-7 mb-3", "Import unannotated phage genomes from a folder of FASTA files or uploaded FASTA files, then run PHANTOM on them."),
                  shiny::textInput(
                    ns("fasta_batch_dir"),
                    "Folder Path Containing FASTA Files (.fasta, .fa, .fna)",
                    placeholder = "e.g. /path/to/fasta_folder",
                    width = "100%"
                  ),
                  shiny::fileInput(
                    ns("fasta_batch_files"),
                    "Or Upload FASTA File(s)",
                    multiple = TRUE,
                    accept = c(".fasta", ".fa", ".fna", ".fas"),
                    width = "100%"
                  ),
                  shiny::actionButton(
                    ns("btn_import_fasta_batch"),
                    "Import FASTA(s)",
                    class = "btn-primary mt-2",
                    icon = shiny::icon("file-import")
                  )
                ),
                shiny::div(
                  class = "p-3 border rounded-3 bg-white h-100",
                  shiny::tags$h6(class = "fw-bold text-main mb-2", "Annotated GenBank (.gbk / .gbff)"),
                  shiny::p(class = "text-muted fs-7 mb-3", "Import annotated GenBank or GBFF records from a folder or uploaded files to extract locus tags, coordinates, translations, and sliding GC statistics."),
                  shiny::textInput(
                    ns("gbk_batch_dir"),
                    "Folder Path Containing GenBank Files (.gbk, .gbff, .gb)",
                    placeholder = "e.g. /path/to/gbk_folder",
                    width = "100%"
                  ),
                  shiny::fileInput(
                    ns("gbk_file"),
                    "Or Upload GenBank / GBFF File(s)",
                    multiple = TRUE,
                    accept = c(".gbk", ".gbff", ".gb"),
                    width = "100%"
                  ),
                  shiny::actionButton(
                    ns("btn_upload_gbk"),
                    "Import GenBank(s)",
                    class = "btn-primary mt-2",
                    icon = shiny::icon("upload")
                  )
                )
              )
            )
          ),

          # TAB 5: NCBI Entrez Query
          bslib::nav_panel(
            title = "Fetch from NCBI",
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
                  "Fetch & Import Genome",
                  class = "btn-success"
                )
              )
            )
          ),

          # TAB 6: GeneMarkS Predictions Upload
          bslib::nav_panel(
            title = "Upload GeneMarkS (.gff/.lst)",
            shiny::div(
              class = "p-3",
              shiny::p(class = "text-muted mb-3", "Upload GeneMarkS or GeneMarkS-2 gene prediction outputs (.gff, .gff3, .gtf, or .lst) and attach them to an existing phage isolate in the database."),
              bslib::layout_columns(
                col_widths = c(6, 6),
                shiny::selectInput(
                  ns("gms_phage_id"),
                  "Target Phage Isolate",
                  choices = NULL,
                  width = "100%"
                ),
                shiny::fileInput(
                  ns("gms_file"),
                  "Select GeneMarkS File (.gff / .lst)",
                  accept = c(".gff", ".gff3", ".gtf", ".lst"),
                  width = "100%"
                )
              ),
              shiny::checkboxInput(
                ns("gms_replace"),
                "Replace existing predictions from the same caller",
                value = TRUE
              ),
              shiny::div(
                class = "mt-3",
                shiny::actionButton(
                  ns("btn_upload_gms"),
                  "Import GeneMarkS Predictions",
                  class = "btn-primary",
                  icon = shiny::icon("upload")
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
#' @param pipeline_prep Optional reactiveVal carrying pre-populated \code{phage_id} and \code{fasta_path} from the Phage Catalog.
#' @return A reactive value invalidation trigger for sibling modules.
#' @export
mod_ingest_server <- function(id, pool, pipeline_prep = NULL) {
  shiny::moduleServer(id, function(input, output, session) {
    refresh_trigger <- shiny::reactiveVal(0)
    status_msg <- shiny::reactiveVal(NULL)
    cfg_status_msg <- shiny::reactiveVal(NULL)
    staged_fasta_path <- shiny::reactiveVal(NULL)
    staged_fasta_label <- shiny::reactiveVal(NULL)

    # Active Pipeline Job State
    active_job <- shiny::reactiveVal(NULL)
    live_log_text <- shiny::reactiveVal("Waiting for pipeline trigger...")
    db_install_job <- shiny::reactiveVal(tryCatch(discover_active_db_install(), error = function(e) NULL))
    db_install_log_tick <- shiny::reactiveVal(0L)
    phantom_install_job <- shiny::reactiveVal(NULL)
    phantom_install_log_tick <- shiny::reactiveVal(0L)
    db_check_trigger <- shiny::reactiveVal(0)

    # Load initial config settings into inputs
    shiny::observe({
      cfg <- tryCatch(read_phantom_config(), error = function(e) get_default_phantom_settings())
      s <- cfg$settings

      if (!is.null(s$pharokka)) {
        if (!is.null(s$pharokka$gene_predictor)) shiny::updateSelectInput(session, "cfg_gene_predictor", selected = s$pharokka$gene_predictor)
        if (!is.null(s$pharokka$genetic_code)) shiny::updateSelectInput(session, "cfg_genetic_code", selected = s$pharokka$genetic_code)
        if (!is.null(s$pharokka$evalue)) shiny::updateTextInput(session, "cfg_pharokka_evalue", value = sprintf("%g", as.numeric(s$pharokka$evalue)))
        if (!is.null(s$pharokka$terminase_strand)) shiny::updateSelectInput(session, "cfg_terminase_strand", selected = s$pharokka$terminase_strand)
        if (!is.null(s$pharokka$meta_mode)) shiny::updateCheckboxInput(session, "cfg_meta_mode", value = isTRUE(s$pharokka$meta_mode))
        if (!is.null(s$pharokka$split)) shiny::updateCheckboxInput(session, "cfg_split", value = isTRUE(s$pharokka$split))
      }

      if (!is.null(s$phold)) {
        if (!is.null(s$phold$evalue)) shiny::updateTextInput(session, "cfg_phold_evalue", value = sprintf("%g", as.numeric(s$phold$evalue)))
        if (!is.null(s$phold$bitscore)) shiny::updateNumericInput(session, "cfg_phold_bitscore", value = as.numeric(s$phold$bitscore))
        if (!is.null(s$phold$sensitivity)) shiny::updateSliderInput(session, "cfg_phold_sensitivity", value = as.numeric(s$phold$sensitivity))
      }

      if (!is.null(s$phynteny)) {
        if (!is.null(s$phynteny$confidence_threshold)) shiny::updateSliderInput(session, "cfg_phynteny_confidence", value = as.numeric(s$phynteny$confidence_threshold))
        if (!is.null(s$phynteny$model_category)) shiny::updateSelectInput(session, "cfg_phynteny_model", selected = s$phynteny$model_category)
      }

      if (!is.null(s$qc)) {
        if (!is.null(s$qc$seqkit)) shiny::updateCheckboxInput(session, "cfg_run_seqkit", value = isTRUE(s$qc$seqkit))
        if (!is.null(s$qc$checkv)) shiny::updateCheckboxInput(session, "cfg_run_checkv", value = isTRUE(s$qc$checkv))
        if (!is.null(s$qc$viral_verify)) shiny::updateCheckboxInput(session, "cfg_run_viral_verify", value = isTRUE(s$qc$viral_verify))
      }

      if (!is.null(s$safety)) {
        if (!is.null(s$safety$bacphlip)) shiny::updateCheckboxInput(session, "cfg_run_bacphlip", value = isTRUE(s$safety$bacphlip))
        if (!is.null(s$safety$defense_finder)) shiny::updateCheckboxInput(session, "cfg_run_defense_finder", value = isTRUE(s$safety$defense_finder))
      }

      if (!is.null(s$qc_safety)) {
        if (!is.null(s$qc_safety$checkv_min_length)) shiny::updateNumericInput(session, "cfg_checkv_min_len", value = as.integer(s$qc_safety$checkv_min_length))
        if (!is.null(s$qc_safety$run_card_amr)) shiny::updateCheckboxInput(session, "cfg_run_card", value = isTRUE(s$qc_safety$run_card_amr))
        if (!is.null(s$qc_safety$run_vfdb_virulence)) shiny::updateCheckboxInput(session, "cfg_run_vfdb", value = isTRUE(s$qc_safety$run_vfdb_virulence))
      }
    })

    # Save Settings to config.yaml
    shiny::observeEvent(input$btn_save_config, {
      existing_cfg <- tryCatch(read_phantom_config(), error = function(e) get_default_phantom_settings())
      existing_gms <- if (!is.null(existing_cfg$settings$genemarks)) {
        existing_cfg$settings$genemarks
      } else {
        get_default_phantom_settings()$settings$genemarks
      }

      settings_payload <- list(
        genemarks = existing_gms,
        pharokka = list(
          gene_predictor = input$cfg_gene_predictor,
          genetic_code = as.integer(input$cfg_genetic_code),
          terminase_strand = input$cfg_terminase_strand,
          evalue = as.numeric(input$cfg_pharokka_evalue),
          meta_mode = isTRUE(input$cfg_meta_mode),
          split = isTRUE(input$cfg_split)
        ),
        phold = list(
          evalue = as.numeric(input$cfg_phold_evalue),
          bitscore = as.numeric(input$cfg_phold_bitscore),
          sensitivity = as.numeric(input$cfg_phold_sensitivity),
          device = "cpu",
          structures = TRUE
        ),
        phynteny = list(
          confidence_threshold = as.numeric(input$cfg_phynteny_confidence),
          model_category = input$cfg_phynteny_model
        ),
        qc = list(
          seqkit = isTRUE(input$cfg_run_seqkit),
          checkv = isTRUE(input$cfg_run_checkv),
          viral_verify = isTRUE(input$cfg_run_viral_verify)
        ),
        safety = list(
          bacphlip = isTRUE(input$cfg_run_bacphlip),
          defense_finder = isTRUE(input$cfg_run_defense_finder)
        ),
        qc_safety = list(
          checkv_min_length = as.integer(input$cfg_checkv_min_len),
          defense_finder_workers = 4L,
          run_card_amr = isTRUE(input$cfg_run_card),
          run_vfdb_virulence = isTRUE(input$cfg_run_vfdb)
        )
      )

      res <- tryCatch({
        write_phantom_config_settings(settings_payload)
        cfg_status_msg(list(type = "success", text = "Successfully saved settings to PHANTOM config.yaml!"))
      }, error = function(e) {
        cfg_status_msg(list(type = "danger", text = paste0("Error writing config: ", e$message)))
      })
    })

    # Reset Settings to Defaults
    shiny::observeEvent(input$btn_reset_config, {
      defaults <- get_default_phantom_settings()
      write_phantom_config_settings(defaults$settings)

      # Trigger UI update
      s <- defaults$settings
      shiny::updateSelectInput(session, "cfg_gene_predictor", selected = s$pharokka$gene_predictor)
      shiny::updateSelectInput(session, "cfg_genetic_code", selected = s$pharokka$genetic_code)
      shiny::updateTextInput(session, "cfg_pharokka_evalue", value = sprintf("%g", as.numeric(s$pharokka$evalue)))
      shiny::updateSelectInput(session, "cfg_terminase_strand", selected = s$pharokka$terminase_strand)
      shiny::updateCheckboxInput(session, "cfg_meta_mode", value = s$pharokka$meta_mode)
      shiny::updateCheckboxInput(session, "cfg_split", value = s$pharokka$split)

      shiny::updateTextInput(session, "cfg_phold_evalue", value = sprintf("%g", as.numeric(s$phold$evalue)))
      shiny::updateNumericInput(session, "cfg_phold_bitscore", value = s$phold$bitscore)
      shiny::updateSliderInput(session, "cfg_phold_sensitivity", value = s$phold$sensitivity)

      shiny::updateSliderInput(session, "cfg_phynteny_confidence", value = s$phynteny$confidence_threshold)
      shiny::updateSelectInput(session, "cfg_phynteny_model", selected = s$phynteny$model_category)

      if (!is.null(s$qc)) {
        shiny::updateCheckboxInput(session, "cfg_run_seqkit", value = isTRUE(s$qc$seqkit))
        shiny::updateCheckboxInput(session, "cfg_run_checkv", value = isTRUE(s$qc$checkv))
        shiny::updateCheckboxInput(session, "cfg_run_viral_verify", value = isTRUE(s$qc$viral_verify))
      }
      if (!is.null(s$safety)) {
        shiny::updateCheckboxInput(session, "cfg_run_bacphlip", value = isTRUE(s$safety$bacphlip))
        shiny::updateCheckboxInput(session, "cfg_run_defense_finder", value = isTRUE(s$safety$defense_finder))
      }

      shiny::updateNumericInput(session, "cfg_checkv_min_len", value = s$qc_safety$checkv_min_length)
      shiny::updateCheckboxInput(session, "cfg_run_card", value = s$qc_safety$run_card_amr)
      shiny::updateCheckboxInput(session, "cfg_run_vfdb", value = s$qc_safety$run_vfdb_virulence)

      cfg_status_msg(list(type = "info", text = "Reset settings to canonical defaults."))
    })

    output$config_save_status <- shiny::renderUI({
      msg <- cfg_status_msg()
      if (is.null(msg)) return(NULL)
      shiny::tags$span(class = paste0("text-", msg$type, " fw-bold ms-2"), msg$text)
    })

    # Pre-populate PHANTOM Pipeline Runner when staged from Phage Catalog
    if (!is.null(pipeline_prep)) {
      shiny::observeEvent(pipeline_prep(), {
        prep <- pipeline_prep()
        if (is.null(prep)) return()
        shiny::updateTextInput(session, "pipeline_isolate_id", value = prep$phage_id)
        staged_fasta_path(prep$fasta_path)
        staged_fasta_label(paste0(prep$phage_id, ".fasta (staged from Phage Catalog)"))
        shiny::showNotification(
          sprintf("Pre-loaded FASTA for '%s'.", prep$phage_id),
          type = "message"
        )
        status_msg(list(
          type = "info",
          text = sprintf("Pre-loaded FASTA for '%s'. Review parameters and click 'Launch PHANTOM Pipeline'.", prep$phage_id)
        ))
      }, ignoreNULL = TRUE)
    }

    # Auto-infer isolate name from uploaded FASTA file (uploaded file takes precedence over staged FASTA)
    shiny::observeEvent(input$fasta_file, {
      shiny::req(input$fasta_file)
      staged_fasta_path(NULL)
      staged_fasta_label(NULL)
      base <- sub("\\.(fasta|fa|fna|fastq|fq|gz)$", "", input$fasta_file$name, ignore.case = TRUE)
      base <- sub("\\.fasta$", "", base, ignore.case = TRUE)
      clean_base <- gsub("[^A-Za-z0-9_-]", "_", base)
      shiny::updateTextInput(session, "pipeline_isolate_id", value = clean_base)
    })

    # Start PHANTOM Job
    shiny::observeEvent(input$btn_start_pipeline, {
      has_upload <- !is.null(input$fasta_file)
      staged_path <- staged_fasta_path()
      has_staged <- !is.null(staged_path) && nzchar(staged_path) && file.exists(staged_path)
      if (!has_upload && !has_staged) {
        status_msg(list(type = "warning", text = "Please upload a FASTA/FASTQ file or stage a phage from the Phage Catalog first."))
        return()
      }

      fasta_path <- if (has_upload) input$fasta_file$datapath else staged_path
      iso_id <- trimws(input$pipeline_isolate_id)
      if (!nzchar(iso_id) && has_upload) {
        iso_id <- sub("\\.(fasta|fa|fna|fastq|fq|gz)$", "", input$fasta_file$name, ignore.case = TRUE)
        iso_id <- gsub("[^A-Za-z0-9_-]", "_", iso_id)
      } else if (!nzchar(iso_id) && has_staged) {
        iso_id <- sub("\\.(fasta|fa|fna|fastq|fq|gz)$", "", basename(staged_path), ignore.case = TRUE)
        iso_id <- gsub("[^A-Za-z0-9_-]", "_", iso_id)
      }

      selected_backend <- if (!is.null(input$pipeline_backend)) input$pipeline_backend else "auto"
      backend_opts <- list(
        wsl_distro = input$backend_wsl_distro,
        docker_image = input$backend_docker_image,
        ssh_host = input$backend_ssh_host,
        ssh_remote_dir = input$backend_ssh_dir
      )

      job <- tryCatch({
        start_phantom_job(
          isolate_id = iso_id,
          input_file_path = fasta_path,
          cores = input$pipeline_cores,
          executor = input$pipeline_executor,
          program = input$pipeline_program,
          backend = selected_backend,
          backend_opts = backend_opts
        )
      }, error = function(e) {
        if (inherits(e, "phantom_db_missing")) {
          status_msg(list(type = "danger", text = e$message))
          db_check_trigger(db_check_trigger() + 1)
        } else if (inherits(e, "phantom_not_installed") || grepl("PHANTOM is not installed", e$message, fixed = TRUE)) {
          status_msg(list(type = "danger", text = e$message))
          err_backend <- if (!is.null(e$backend) && nzchar(e$backend)) e$backend else selected_backend
          setup_ui <- if (identical(err_backend, "wsl")) {
            list(
              prompt = "Would you like Pharos to install PHANTOM inside your WSL2 environment now?",
              btn_label = "Setup PHANTOM in WSL2",
              can_install = TRUE
            )
          } else if (identical(err_backend, "docker")) {
            list(
              prompt = "Would you like Pharos to pull the PHANTOM Docker image now?",
              btn_label = "Pull PHANTOM Docker Image",
              can_install = TRUE
            )
          } else if (identical(err_backend, "ssh")) {
            list(
              prompt = "Please verify your SSH Host (user@server) and ensure PHANTOM is installed on the remote server.",
              btn_label = NULL,
              can_install = FALSE
            )
          } else {
            list(
              prompt = "Would you like Pharos to download and install the latest PHANTOM release from GitHub now?",
              btn_label = "Install Latest PHANTOM",
              can_install = TRUE
            )
          }
          modal_footer <- if (isTRUE(setup_ui$can_install)) {
            shiny::tagList(
              shiny::modalButton("Cancel"),
              shiny::actionButton(session$ns("btn_install_phantom"), setup_ui$btn_label, class = "btn-primary", icon = shiny::icon("download"))
            )
          } else {
            shiny::modalButton("Close")
          }
          shiny::showModal(shiny::modalDialog(
            title = "PHANTOM Pipeline Not Installed",
            shiny::p(class = "mb-2", e$message),
            shiny::p(class = "text-muted fs-7 mb-0", setup_ui$prompt),
            footer = modal_footer,
            easyClose = TRUE
          ))
        } else {
          status_msg(list(type = "danger", text = paste0("Failed to launch PHANTOM: ", e$message)))
        }
        NULL
      })

      if (!is.null(job)) {
        active_job(job)
        status_msg(list(
          type = "info",
          text = sprintf("Started PHANTOM run for isolate '%s' (Job ID: %s).", iso_id, job$job_id)
        ))
      }
    })

    # Install latest PHANTOM release from GitHub on user confirmation (async via processx)
    shiny::observeEvent(input$btn_install_phantom, {
      cur_inst <- phantom_install_job()
      if (!is.null(cur_inst) && identical(cur_inst$status, "running")) {
        shiny::showNotification("PHANTOM installation is already in progress.", type = "message", session = session)
        return()
      }
      selected_backend <- if (!is.null(input$pipeline_backend)) input$pipeline_backend else "auto"
      install_backend <- if (selected_backend %in% c("local", "wsl", "docker")) {
        selected_backend
      } else if (identical(.Platform$OS.type, "windows") && (nzchar(Sys.which("wsl")) || nzchar(Sys.which("wsl.exe")))) {
        "wsl"
      } else {
        "local"
      }
      backend_opts <- list(
        wsl_distro = input$backend_wsl_distro,
        docker_image = input$backend_docker_image
      )
      shiny::withProgress(message = sprintf("Preparing PHANTOM (%s backend)...", install_backend), value = 0.25, {
        res <- tryCatch({
          install_phantom_from_github(backend = install_backend, backend_opts = backend_opts, async = TRUE)
        }, error = function(e) {
          phantom_install_job(list(status = "failed", error_msg = e$message, log_tail = "", backend = install_backend))
          shiny::showNotification(paste("PHANTOM installation failed:", e$message), type = "error", session = session)
          NULL
        })
        if (!is.null(res) && identical(res$status, "running")) {
          shiny::removeModal()
          phantom_install_job(res)
          status_msg(list(
            type = "info",
            text = sprintf("Installing PHANTOM (%s, %s backend) in background (PID %s)...", res$version, install_backend, as.character(res$pid))
          ))
        } else if (!is.null(res) && isTRUE(res$installed)) {
          shiny::removeModal()
          db_check_trigger(db_check_trigger() + 1)
          status_msg(list(
            type = "success",
            text = sprintf("Installed PHANTOM (%s, %s backend) to %s. Click 'Launch Pipeline' to start your run.", res$version, install_backend, res$install_dir)
          ))
          shiny::showNotification(sprintf("PHANTOM (%s) installed!", res$version), type = "message", session = session)
        }
      })
    }, ignoreInit = TRUE)

    output$phantom_install_banner <- shiny::renderUI({
      phantom_install_log_tick()
      inst_job <- phantom_install_job()
      if (is.null(inst_job)) return(NULL)

      if (identical(inst_job$status, "running")) {
        log_tail <- if (!is.null(inst_job$log_file) && file.exists(inst_job$log_file)) {
          lines <- tryCatch(readLines(inst_job$log_file, warn = FALSE), error = function(e) character(0))
          if (length(lines) > 0) paste(utils::tail(lines, 6), collapse = "\n") else "Waiting for installer output..."
        } else {
          "Waiting for installer output..."
        }
        return(shiny::div(
          class = "alert alert-info mt-3 mb-0",
          shiny::div(
            class = "d-flex align-items-center justify-content-between gap-3 flex-wrap",
            shiny::div(
              class = "d-flex align-items-center gap-2",
              shiny::tags$span(class = "spinner-border spinner-border-sm"),
              shiny::tags$span(
                shiny::tags$strong(sprintf("Installing PHANTOM (%s, %s)... ", inst_job$version, inst_job$backend)),
                sprintf("PID %s | Log: %s", as.character(inst_job$pid), inst_job$log_file)
              )
            )
          ),
          shiny::tags$pre(
            class = "mt-2 mb-0 p-2 bg-white border rounded fs-8 text-dark",
            style = "max-height: 120px; overflow-y: auto; white-space: pre-wrap;",
            log_tail
          )
        ))
      }

      if (identical(inst_job$status, "failed")) {
        return(shiny::div(
          class = "alert alert-danger mt-3 mb-0",
          shiny::div(
            class = "d-flex align-items-center justify-content-between gap-3 flex-wrap",
            shiny::div(shiny::tags$strong("PHANTOM installation failed: "), inst_job$error_msg),
            shiny::div(
              class = "d-flex align-items-center gap-2",
              shiny::actionButton(session$ns("btn_install_phantom"), "Retry Install", class = "btn-danger btn-sm", icon = shiny::icon("redo")),
              shiny::actionButton(session$ns("btn_dismiss_phantom_install_err"), "Dismiss", class = "btn-outline-secondary btn-sm")
            )
          ),
          if (!is.null(inst_job$log_tail) && nzchar(inst_job$log_tail)) {
            shiny::tags$pre(
              class = "mt-2 mb-0 p-2 bg-white border rounded fs-8 text-dark",
              style = "max-height: 120px; overflow-y: auto; white-space: pre-wrap;",
              inst_job$log_tail
            )
          }
        ))
      }
      NULL
    })

    shiny::observeEvent(input$btn_dismiss_phantom_install_err, {
      phantom_install_job(NULL)
    }, ignoreInit = TRUE)

    shiny::observe({
      inst_job <- phantom_install_job()
      if (is.null(inst_job) || !identical(inst_job$status, "running")) return()

      shiny::invalidateLater(2000, session)
      cur <- shiny::isolate(phantom_install_job())
      if (is.null(cur) || !identical(cur$status, "running")) return()

      proc <- cur$process
      alive <- if (inherits(proc, "process")) proc$is_alive() else is_pid_alive(cur$pid)
      if (isTRUE(alive)) {
        phantom_install_log_tick(shiny::isolate(phantom_install_log_tick()) + 1L)
        return()
      }

      exit_status <- if (inherits(proc, "process")) proc$get_exit_status() else 0L
      if (!is.null(exit_status) && identical(as.integer(exit_status), 0L)) {
        phantom_install_job(NULL)
        db_check_trigger(db_check_trigger() + 1)
        status_msg(list(
          type = "success",
          text = sprintf("Installed PHANTOM (%s, %s backend) to %s. Download reference DBs if prompted below, or click 'Launch Pipeline'.", cur$version, cur$backend, cur$install_dir)
        ))
        shiny::showNotification(sprintf("PHANTOM (%s) installed!", cur$version), type = "message", session = session)
      } else {
        tail_lines <- if (!is.null(cur$log_file) && file.exists(cur$log_file)) {
          utils::tail(readLines(cur$log_file, warn = FALSE), 10)
        } else {
          character(0)
        }
        cur$status <- "failed"
        cur$error_msg <- sprintf("Exited with status %s. See log: %s", as.character(exit_status), cur$log_file)
        cur$log_tail <- paste(tail_lines, collapse = "\n")
        phantom_install_job(cur)
        status_msg(list(type = "danger", text = paste("PHANTOM installation failed:", cur$error_msg)))
      }
    })

    # Reference Database Status Banner & Async Download
    output$phantom_db_banner <- shiny::renderUI({
      db_check_trigger()
      db_install_log_tick()
      selected_backend <- if (!is.null(input$pipeline_backend)) input$pipeline_backend else "auto"
      if (!selected_backend %in% c("auto", "local")) return(NULL)

      install_job <- db_install_job()
      if (!is.null(install_job) && identical(install_job$status, "running")) {
        log_tail <- if (!is.null(install_job$log_file) && file.exists(install_job$log_file)) {
          lines <- tryCatch(readLines(install_job$log_file, warn = FALSE), error = function(e) character(0))
          if (length(lines) > 0) paste(utils::tail(lines, 6), collapse = "\n") else "Waiting for installer output..."
        } else {
          "Waiting for installer output..."
        }
        return(shiny::div(
          class = "alert alert-info mt-3 mb-0",
          shiny::div(
            class = "d-flex align-items-center justify-content-between gap-3 flex-wrap",
            shiny::div(
              class = "d-flex align-items-center gap-2",
              shiny::tags$span(class = "spinner-border spinner-border-sm"),
              shiny::tags$span(
                shiny::tags$strong("Downloading PHANTOM reference databases... "),
                sprintf("PID %s | Log: %s", as.character(install_job$pid), install_job$log_file)
              )
            )
          ),
          shiny::tags$pre(
            class = "mt-2 mb-0 p-2 bg-white border rounded fs-8 text-dark",
            style = "max-height: 120px; overflow-y: auto; white-space: pre-wrap;",
            log_tail
          )
        ))
      }

      if (!is.null(install_job) && identical(install_job$status, "failed")) {
        return(shiny::div(
          class = "alert alert-danger mt-3 mb-0",
          shiny::div(
            class = "d-flex align-items-center justify-content-between gap-3 flex-wrap",
            shiny::div(
              shiny::tags$strong("Database download failed: "),
              install_job$error_msg
            ),
            shiny::div(
              class = "d-flex align-items-center gap-2",
              shiny::actionButton(
                session$ns("btn_install_phantom_dbs"),
                "Retry Download",
                class = "btn-danger btn-sm",
                icon = shiny::icon("redo")
              ),
              shiny::actionButton(
                session$ns("btn_dismiss_db_install_err"),
                "Dismiss",
                class = "btn-outline-secondary btn-sm"
              )
            )
          ),
          if (!is.null(install_job$log_tail) && nzchar(install_job$log_tail)) {
            shiny::tags$pre(
              class = "mt-2 mb-0 p-2 bg-white border rounded fs-8 text-dark",
              style = "max-height: 120px; overflow-y: auto; white-space: pre-wrap;",
              install_job$log_tail
            )
          }
        ))
      }

      det <- tryCatch(detect_phantom_installation(backend = "local"), error = function(e) list(installed = FALSE))
      if (!isTRUE(det$installed)) return(NULL)

      db_status <- tryCatch(check_phantom_databases(phantom_root = det$phantom_root), error = function(e) NULL)
      if (is.null(db_status) || isTRUE(db_status$ready)) return(NULL)

      shiny::div(
        class = "alert alert-warning d-flex align-items-center justify-content-between flex-wrap gap-3 mt-3 mb-0",
        shiny::div(
          shiny::tags$strong("Reference databases missing: "),
          sprintf(
            "Missing %s at %s. Download reference databases before running PHANTOM locally.",
            paste(db_status$missing, collapse = ", "),
            db_status$db_path
          )
        ),
        shiny::actionButton(
          session$ns("btn_install_phantom_dbs"),
          "Download Reference DBs",
          class = "btn-warning btn-sm",
          icon = shiny::icon("database")
        )
      )
    })

    shiny::observeEvent(input$btn_install_phantom_dbs, {
      cur_install <- db_install_job()
      if (!is.null(cur_install) && identical(cur_install$status, "running")) {
        shiny::showNotification("Reference database download is already in progress.", type = "message", session = session)
        return()
      }
      job <- tryCatch({
        start_phantom_db_install()
      }, error = function(e) {
        status_msg(list(type = "danger", text = paste0("Failed to start database download: ", e$message)))
        shiny::showNotification(paste("Database download failed:", e$message), type = "error", session = session)
        NULL
      })
      if (!is.null(job)) {
        db_install_job(job)
        status_msg(list(
          type = "info",
          text = sprintf("Started PHANTOM reference database download in the background (PID %s).", as.character(job$pid))
        ))
      }
    }, ignoreInit = TRUE)

    shiny::observeEvent(input$btn_dismiss_db_install_err, {
      db_install_job(NULL)
      db_check_trigger(db_check_trigger() + 1)
    }, ignoreInit = TRUE)

    shiny::observe({
      install_job <- db_install_job()
      if (is.null(install_job) || !identical(install_job$status, "running")) return()

      shiny::invalidateLater(2000, session)
      cur <- shiny::isolate(db_install_job())
      if (is.null(cur) || !identical(cur$status, "running")) return()

      proc <- cur$process
      alive <- if (inherits(proc, "process")) proc$is_alive() else is_pid_alive(cur$pid)
      if (isTRUE(alive)) {
        db_install_log_tick(shiny::isolate(db_install_log_tick()) + 1L)
        return()
      }

      if (!is.null(cur$state_file) && file.exists(cur$state_file)) {
        unlink(cur$state_file)
      }

      # Check exit status: if process object is absent (re-attached), check check_phantom_databases()
      db_ok <- tryCatch(isTRUE(check_phantom_databases(phantom_root = cur$phantom_root)$ready), error = function(e) FALSE)
      exit_status <- if (inherits(proc, "process")) proc$get_exit_status() else if (db_ok) 0L else 1L
      if (!is.null(exit_status) && identical(as.integer(exit_status), 0L)) {
        cur$status <- "completed"
        db_install_job(NULL)
        db_check_trigger(db_check_trigger() + 1)
        status_msg(list(
          type = "success",
          text = "PHANTOM reference databases downloaded and installed successfully!"
        ))
        shiny::showNotification("PHANTOM reference databases installed!", type = "message", session = session)
      } else {
        tail_lines <- if (!is.null(cur$log_file) && file.exists(cur$log_file)) {
          utils::tail(readLines(cur$log_file, warn = FALSE), 10)
        } else {
          character(0)
        }
        tail_txt <- paste(tail_lines, collapse = "\n")
        err_hint <- if (grepl("No rule to produce install", tail_txt, fixed = TRUE)) {
          "Installed PHANTOM CLI is older than v1.1.0 and lacks 'phantom db install'. Update PHANTOM to v1.1.0+ first."
        } else {
          sprintf("Exited with status %s. See log: %s", as.character(exit_status), cur$log_file)
        }
        cur$status <- "failed"
        cur$error_msg <- err_hint
        cur$log_tail <- tail_txt
        db_install_job(cur)
        db_check_trigger(db_check_trigger() + 1)
        status_msg(list(type = "danger", text = paste("PHANTOM database download failed:", err_hint)))
      }
    })

    # Cancel active detached PHANTOM Job
    shiny::observeEvent(input$btn_cancel_pipeline, {
      job <- active_job()
      if (is.null(job) || job$status != "running") {
        shiny::showNotification("No running PHANTOM job to cancel.", type = "warning", session = session)
        return()
      }
      cancelled <- cancel_phantom_job(job)
      active_job(cancelled)
      status_msg(list(
        type = "warning",
        text = sprintf("Cancelled PHANTOM job '%s' for isolate '%s'.", job$job_id, job$isolate_id)
      ))
    }, ignoreInit = TRUE)

    # Re-attach any detached PHANTOM job (and recover completed runs) on session startup
    shiny::observeEvent(TRUE, {
      pending <- tryCatch(discover_pending_phantom_jobs(), error = function(e) list())
      if (length(pending) == 0) return()

      recovered_n <- 0L
      running_job <- NULL
      for (j in pending) {
        polled <- tryCatch(poll_phantom_job(j), error = function(e) j)
        if (identical(polled$status, "completed") && !isTRUE(polled$ingested)) {
          target_dir <- if (!is.null(polled$output_dir) && dir.exists(polled$output_dir)) polled$output_dir else polled$run_dir
          ok <- tryCatch({
            parsed <- ingest_phantom_dir(target_dir)
            if (length(parsed$phages) > 0 && nrow(parsed$phages) > 0) {
              db_merge_phantom_phage(pool, parsed, target_phage_id = polled$isolate_id)
              mark_phantom_job_ingested(polled)
              TRUE
            } else {
              FALSE
            }
          }, error = function(e) FALSE)
          if (isTRUE(ok)) recovered_n <- recovered_n + 1L
        } else if (identical(polled$status, "running") && is.null(running_job)) {
          running_job <- polled
        }
      }

      if (recovered_n > 0L) {
        refresh_trigger(refresh_trigger() + 1)
        shiny::showNotification(
          sprintf("Recovered and ingested %d completed background PHANTOM run(s)!", recovered_n),
          type = "message",
          duration = 6,
          session = session
        )
      }

      if (!is.null(running_job)) {
        active_job(running_job)
        logs <- read_job_log_tail(running_job, n_lines = 40)
        if (length(logs) > 0) {
          live_log_text(paste(logs, collapse = "\n"))
        }
        status_msg(list(
          type = "info",
          text = sprintf("Re-attached to PHANTOM job '%s' for isolate '%s'.", running_job$job_id, running_job$isolate_id)
        ))
      }
    }, once = TRUE)

    # Polling Timer for Active Pipeline Job
    shiny::observe({
      job <- active_job()
      if (is.null(job) || !identical(job$status, "running")) return()

      shiny::invalidateLater(1000, session)
      cur_job <- shiny::isolate(active_job())
      if (is.null(cur_job) || !identical(cur_job$status, "running")) return()

      updated_job <- poll_phantom_job(cur_job)

      # Update Live Logs (strip ANSI color codes for clean drawer rendering)
      logs <- read_job_log_tail(updated_job, n_lines = 60)
      if (length(logs) > 0) {
        clean_logs <- gsub("\033\\[[0-9;]*[A-Za-z]", "", logs)
        live_log_text(paste(clean_logs, collapse = "\n"))
      }

      if (!identical(updated_job$status, cur_job$status) ||
          !identical(updated_job$current_stage, cur_job$current_stage) ||
          !identical(updated_job$progress, cur_job$progress)) {
        active_job(updated_job)
      }

        # Check for completion
        if (updated_job$status == "completed" && !isTRUE(updated_job$ingested)) {
          status_msg(list(
            type = "info",
            text = sprintf("PHANTOM execution completed! Auto-ingesting annotations for '%s'...", updated_job$isolate_id)
          ))

          # Trigger automatic SQLite ingestion
          tryCatch({
            # Prefer output_dir or run_dir
            target_dir <- if (!is.null(updated_job$output_dir)) updated_job$output_dir else updated_job$run_dir
            manifest_file <- if (!is.null(updated_job$manifest_file)) updated_job$manifest_file else file.path(target_dir, "pharos_manifest.json")

            parsed <- ingest_phantom_dir(target_dir)
            db_merge_phantom_phage(pool, parsed, target_phage_id = updated_job$isolate_id)
            updated_job <- mark_phantom_job_ingested(updated_job)
            active_job(updated_job)

            status_msg(list(
              type = "success",
              text = sprintf("Successfully annotated and auto-ingested '%s' into Pharos database (%d features, %d safety flags)!",
                             updated_job$isolate_id,
                             nrow(parsed$features),
                             nrow(parsed$safety_flags))
            ))
            refresh_trigger(refresh_trigger() + 1)
          }, error = function(e) {
            status_msg(list(type = "warning", text = paste0("Run completed but ingestion encountered an error: ", e$message)))
          })
        } else if (updated_job$status == "failed") {
          fail_info <- tryCatch(summarize_phantom_failure(updated_job), error = function(e) NULL)
          fail_txt <- if (!is.null(fail_info)) {
            sprintf("%s failed for '%s': %s", fail_info$failed_step, updated_job$isolate_id, fail_info$root_cause)
          } else {
            sprintf("PHANTOM execution failed for isolate '%s'.", updated_job$isolate_id)
          }
          status_msg(list(type = "danger", text = fail_txt))
        }
    })

    output$pipeline_live_logs <- shiny::renderText({
      live_log_text()
    })

    output$pipeline_status_badge <- shiny::renderUI({
      job <- active_job()
      if (is.null(job)) {
        return(shiny::tags$span(class = "badge bg-secondary", "Idle"))
      }
      if (job$status == "running") {
        prog_pct <- if (!is.null(job$progress) && job$progress > 0) paste0(" (", round(job$progress * 100), "%)") else ""
        stage_desc <- if (!is.null(job$current_stage) && nzchar(job$current_stage) && job$current_stage != "Initializing") {
          job$current_stage
        } else {
          detect_pipeline_milestone(read_job_log_tail(job, 15))$stage
        }
        return(shiny::tagList(
          shiny::tags$span(
            class = "badge bg-primary d-flex align-items-center gap-1",
            shiny::tags$span(class = "spinner-border spinner-border-sm"),
            paste0("Running: ", stage_desc, prog_pct)
          ),
          shiny::tags$small(
            class = "text-muted",
            shiny::icon("info-circle"),
            " Safe to close this browser tab -- PHANTOM runs detached in the background."
          )
        ))
      }
      if (job$status == "completed") {
        return(shiny::tags$span(class = "badge bg-success", "Completed & Ingested (100%)"))
      }
      if (job$status == "failed") {
        return(shiny::tags$span(class = "badge bg-danger", "Execution Failed"))
      }
    })

    output$pipeline_failure_summary <- shiny::renderUI({
      job <- active_job()
      if (is.null(job) || !identical(job$status, "failed")) return(NULL)
      info <- tryCatch(summarize_phantom_failure(job), error = function(e) NULL)
      if (is.null(info)) return(NULL)

      log_ref <- if (!is.null(info$tool_log_file) && nzchar(info$tool_log_file)) info$tool_log_file else job$log_file
      shiny::div(
        class = "alert alert-danger mt-3 mb-0",
        shiny::div(
          class = "d-flex justify-content-between align-items-start flex-wrap gap-2",
          shiny::div(
            shiny::div(
              class = "fw-bold mb-1",
              shiny::icon("exclamation-triangle"),
              sprintf(" %s failed for '%s'", info$failed_step, job$isolate_id)
            ),
            shiny::div(class = "font-monospace fs-8 bg-white border rounded p-2 mb-1 text-dark", info$root_cause),
            if (!is.null(log_ref) && nzchar(log_ref)) {
              shiny::tags$small(class = "text-muted", sprintf("Log: %s", log_ref))
            }
          ),
          if (isTRUE(info$has_partial_pharokka) && !isTRUE(job$ingested)) {
            shiny::actionButton(
              session$ns("btn_import_partial_phantom"),
              "Import Partial Results (Pharokka)",
              class = "btn btn-sm btn-warning",
              icon = shiny::icon("download")
            )
          }
        )
      )
    })

    shiny::observeEvent(input$btn_import_partial_phantom, {
      job <- active_job()
      if (is.null(job)) return()
      target_dir <- if (!is.null(job$output_dir) && dir.exists(job$output_dir)) job$output_dir else job$run_dir
      tryCatch({
        parsed <- ingest_phantom_dir(target_dir)
        if (length(parsed$phages) == 0 || nrow(parsed$phages) == 0) {
          stop("No valid Pharokka/PHANTOM annotations found in: ", target_dir)
        }
        db_merge_phantom_phage(pool, parsed, target_phage_id = job$isolate_id)
        updated_job <- mark_phantom_job_ingested(job)
        active_job(updated_job)
        refresh_trigger(refresh_trigger() + 1)
        status_msg(list(
          type = "success",
          text = sprintf("Imported partial PHANTOM results for '%s' (%d features).", job$isolate_id, nrow(parsed$features))
        ))
        shiny::showNotification(sprintf("Imported partial results for '%s'!", job$isolate_id), type = "message", session = session)
      }, error = function(e) {
        status_msg(list(type = "danger", text = paste0("Partial import failed: ", e$message)))
        shiny::showNotification(paste("Partial import failed:", e$message), type = "error", session = session)
      })
    }, ignoreInit = TRUE)

    # Tab 3: Local GenBank Upload / Folder Batch Import
    shiny::observeEvent(input$btn_upload_gbk, {
      dir_val <- if (!is.null(input$gbk_batch_dir)) trimws(as.character(input$gbk_batch_dir)) else ""
      up_files <- input$gbk_file

      file_paths <- character(0)
      if (nzchar(dir_val)) {
        if (!dir.exists(path.expand(dir_val))) {
          status_msg(list(type = "danger", text = paste0("Directory does not exist: ", dir_val)))
          return()
        }
        dir_files <- list.files(path.expand(dir_val), pattern = "\\.(gbk|gbff|gb)$", full.names = TRUE, ignore.case = TRUE)
        file_paths <- c(file_paths, dir_files)
      }
      if (!is.null(up_files) && nrow(up_files) > 0) {
        file_paths <- c(file_paths, up_files$datapath)
      }

      if (length(file_paths) == 0) {
        status_msg(list(type = "warning", text = "Provide a folder path or upload at least one GenBank (.gbk/.gbff/.gb) file."))
        return()
      }

      shiny::withProgress(message = sprintf("Parsing %d GenBank record(s)...", length(file_paths)), {
        tryCatch({
          n_imported <- 0L
          n_skipped <- 0L
          n_features <- 0L
          existing_ids <- tryCatch(DBI::dbGetQuery(pool, "SELECT phage_id FROM phages")$phage_id, error = function(e) character(0))

          for (fp in file_paths) {
            parsed <- parse_genbank_record(fp, source_type = "genbank")
            pid <- parsed$phage$phage_id[1]
            if (pid %in% existing_ids) {
              n_skipped <- n_skipped + 1L
            } else {
              db_insert_phage_transaction(
                pool = pool,
                phage_df = parsed$phage,
                features_df = parsed$features,
                annotations_df = parsed$annotations,
                gc_tracks_df = parsed$gc_tracks
              )
              existing_ids <- c(existing_ids, pid)
              n_imported <- n_imported + 1L
              n_features <- n_features + nrow(parsed$features)
            }
          }

          status_msg(list(
            type = if (n_imported > 0L) "success" else "warning",
            text = sprintf("GenBank import complete: %d genome(s) imported (%d features), %d skipped (already in DB).", n_imported, n_features, n_skipped)
          ))
          if (n_imported > 0L) refresh_trigger(refresh_trigger() + 1)
        }, error = function(e) {
          status_msg(list(type = "danger", text = paste0("Ingestion failed: ", e$message)))
        })
      })
    })

    # Tab 4: PHANTOM Existing Run Directory Import (supports single isolate or entire Output folder)
    shiny::observeEvent(input$btn_import_phantom, {
      shiny::req(input$phantom_dir)
      shiny::withProgress(message = "Importing PHANTOM Snakemake run...", {
        tryCatch({
          parsed <- ingest_phantom_dir(input$phantom_dir)
          if (is.null(parsed$phages) || nrow(parsed$phages) == 0) {
            stop("No valid PHANTOM isolate directories found in: ", input$phantom_dir)
          }

          n_phages <- nrow(parsed$phages)
          for (i in seq_len(n_phages)) {
            pid <- parsed$phages$phage_id[i]
            p_sub <- parsed$phages[i, , drop = FALSE]
            f_sub <- if (nrow(parsed$features) > 0) parsed$features[parsed$features$phage_id == pid, , drop = FALSE] else data.frame()
            a_sub <- if (nrow(parsed$annotations) > 0 && nrow(f_sub) > 0) {
              if ("phage_id" %in% colnames(parsed$annotations)) {
                parsed$annotations[parsed$annotations$phage_id == pid & parsed$annotations$locus_tag %in% f_sub$locus_tag, , drop = FALSE]
              } else {
                parsed$annotations[parsed$annotations$locus_tag %in% f_sub$locus_tag, , drop = FALSE]
              }
            } else data.frame()
            s_sub <- if (nrow(parsed$safety_flags) > 0) parsed$safety_flags[parsed$safety_flags$phage_id == pid, , drop = FALSE] else data.frame()
            g_sub <- if (nrow(parsed$gc_tracks) > 0) parsed$gc_tracks[parsed$gc_tracks$phage_id == pid, , drop = FALSE] else data.frame()
            gp_sub <- if (nrow(parsed$gene_predictions) > 0) parsed$gene_predictions[parsed$gene_predictions$phage_id == pid, , drop = FALSE] else data.frame()
            ev_sub <- if (!is.null(parsed$cds_evidence) && nrow(parsed$cds_evidence) > 0 && "genome_id" %in% colnames(parsed$cds_evidence)) {
              parsed$cds_evidence[parsed$cds_evidence$genome_id == pid, , drop = FALSE]
            } else data.frame()

            sub_bundle <- list(
              phantom_run = if (i == 1L) parsed$phantom_run else data.frame(),
              phages = p_sub,
              features = f_sub,
              annotations = a_sub,
              safety_flags = s_sub,
              gc_tracks = g_sub,
              gene_predictions = gp_sub,
              cds_evidence = ev_sub
            )
            db_merge_phantom_phage(pool, sub_bundle, target_phage_id = pid)
          }

          status_msg(list(
            type = "success",
            text = sprintf("Ingested PHANTOM run '%s' (%d isolate(s), %d features, %d safety flags).",
                           parsed$phantom_run$run_name[1],
                           n_phages,
                           nrow(parsed$features),
                           nrow(parsed$safety_flags))
          ))
          refresh_trigger(refresh_trigger() + 1)
        }, error = function(e) {
          status_msg(list(type = "danger", text = paste0("PHANTOM import failed: ", e$message)))
        })
      })
    })

    # Tab 4b: Batch FASTA / Folder Import
    shiny::observeEvent(input$btn_import_fasta_batch, {
      dir_val <- if (!is.null(input$fasta_batch_dir)) trimws(as.character(input$fasta_batch_dir)) else ""
      up_files <- input$fasta_batch_files

      file_paths <- character(0)
      disp_names <- character(0)
      if (nzchar(dir_val)) {
        if (!dir.exists(path.expand(dir_val))) {
          status_msg(list(type = "danger", text = paste0("Directory does not exist: ", dir_val)))
          return()
        }
        dir_files <- list.files(path.expand(dir_val), pattern = "\\.(fasta|fa|fna|fas)$", full.names = TRUE, ignore.case = TRUE)
        file_paths <- c(file_paths, dir_files)
        disp_names <- c(disp_names, basename(dir_files))
      }
      if (!is.null(up_files) && nrow(up_files) > 0) {
        file_paths <- c(file_paths, up_files$datapath)
        disp_names <- c(disp_names, up_files$name)
      }

      if (length(file_paths) == 0) {
        status_msg(list(type = "warning", text = "Provide a folder path or upload at least one FASTA file."))
        return()
      }

      shiny::withProgress(message = sprintf("Importing %d FASTA file(s)...", length(file_paths)), {
        n_imported <- 0L
        n_skipped <- 0L
        existing_ids <- tryCatch(DBI::dbGetQuery(pool, "SELECT phage_id FROM phages")$phage_id, error = function(e) character(0))

        for (i in seq_along(file_paths)) {
          bundles <- tryCatch(parse_fasta_file(file_paths[i], display_name = disp_names[i]), error = function(e) list())
          for (b in bundles) {
            pid <- b$phage$phage_id[1]
            if (pid %in% existing_ids) {
              n_skipped <- n_skipped + 1L
            } else {
              db_insert_phage_transaction(pool, phage_df = b$phage, gc_tracks_df = b$gc_tracks)
              existing_ids <- c(existing_ids, pid)
              n_imported <- n_imported + 1L
            }
          }
        }

        status_msg(list(
          type = if (n_imported > 0L) "success" else "warning",
          text = sprintf("FASTA batch import complete: %d genome(s) imported, %d skipped (already in DB).", n_imported, n_skipped)
        ))
        if (n_imported > 0L) refresh_trigger(refresh_trigger() + 1)
      })
    })

    # Tab 5: NCBI Entrez Query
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

    # Populate target phage isolate dropdown for GeneMarkS upload
    shiny::observe({
      refresh_trigger()
      shiny::req(pool)
      phages <- tryCatch(
        DBI::dbGetQuery(pool, "SELECT phage_id, organism FROM phages ORDER BY phage_id ASC"),
        error = function(e) data.frame()
      )
      if (nrow(phages) > 0) {
        labels <- ifelse(
          !is.na(phages$organism) & nzchar(phages$organism),
          paste0(phages$phage_id, " (", phages$organism, ")"),
          phages$phage_id
        )
        choices <- stats::setNames(phages$phage_id, labels)
        curr <- shiny::isolate(input$gms_phage_id)
        sel <- if (!is.null(curr) && nzchar(curr) && curr %in% phages$phage_id) curr else phages$phage_id[1]
        shiny::updateSelectInput(session, "gms_phage_id", choices = choices, selected = sel)
      } else {
        shiny::updateSelectInput(session, "gms_phage_id", choices = character(0))
      }
    })

    # Tab 6: Upload GeneMarkS (.gff/.lst)
    shiny::observeEvent(input$btn_upload_gms, {
      shiny::req(input$gms_phage_id, input$gms_file)
      shiny::withProgress(message = "Parsing GeneMarkS predictions...", {
        tryCatch({
          preds <- parse_genemarks_file(
            file_path = input$gms_file$datapath,
            phage_id = input$gms_phage_id
          )
          db_insert_gene_predictions(
            pool = pool,
            phage_id = input$gms_phage_id,
            predictions_df = preds,
            replace_caller = isTRUE(input$gms_replace)
          )
          status_msg(list(
            type = "success",
            text = sprintf(
              "Imported %d GeneMarkS predictions for isolate '%s'.",
              nrow(preds),
              input$gms_phage_id
            )
          ))
          refresh_trigger(refresh_trigger() + 1)
        }, error = function(e) {
          status_msg(list(type = "danger", text = paste0("GeneMarkS import failed: ", e$message)))
        })
      })
    })

    output$staged_fasta_info <- shiny::renderUI({
      lbl <- staged_fasta_label()
      spath <- staged_fasta_path()
      if (is.null(lbl) || is.null(spath) || !file.exists(spath)) return(NULL)
      shiny::div(
        class = "small text-info mt-n2 mb-2",
        shiny::icon("file-code"),
        " ",
        lbl
      )
    })

    output$config_save_status <- shiny::renderUI({
      msg <- cfg_status_msg()
      if (is.null(msg)) return(NULL)
      ui_dismissible_alert(message = msg$text, type = msg$type, id = session$ns("cfg_alert"))
    })

    output$ingest_status <- shiny::renderUI({
      msg <- status_msg()
      if (is.null(msg)) return(NULL)
      ui_dismissible_alert(message = msg$text, type = msg$type, id = session$ns("ingest_alert"))
    })

    return(refresh_trigger)
  })
}
