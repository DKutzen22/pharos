#' Asynchronous PHANTOM Snakemake Pipeline Runner
#'
#' @description
#' Provides non-blocking execution management for upstream PHANTOM bioinformatics
#' pipelines from within Pharos using `processx`. Handles input FASTA/FASTQ staging,
#' log polling, milestone progress detection, structured events, and post-run database ingestion.
#'
#' @param isolate_id Phage identifier string.
#' @param input_file_path Path to uploaded FASTA file.
#' @param phantom_root Path to PHANTOM repository root (optional).
#' @param settings_override Optional list of tuned parameters from UI.
#' @param output_root Base directory for run results (defaults to temp or workspace runs).
#' @param cores Number of CPU threads/cores (default: 4).
#' @param device Acceleration device: 'auto', 'cpu', or 'cuda' (default: 'auto').
#' @param executor Execution target: 'local', 'slurm', or 'k8s' (default: 'local').
#' @param program Target pipeline tool: 'all', 'phold_phynteny', 'pharokka', 'phold', or 'phynteny'.
#' @return Job handle object with active process.
#' @export
start_phantom_job <- function(isolate_id,
                              input_file_path,
                              phantom_root = NULL,
                              settings_override = NULL,
                              output_root = NULL,
                              cores = 4,
                              device = "auto",
                              executor = c("local", "slurm", "k8s"),
                              program = c("all", "phold_phynteny", "pharokka", "phold", "phynteny")) {
  executor <- match.arg(executor)
  program <- match.arg(program)
  clean_id <- gsub("[^A-Za-z0-9_-]", "_", isolate_id)
  if (!nzchar(clean_id)) clean_id <- paste0("phage_", format(Sys.time(), "%Y%m%d_%H%M%S"))

  # 1. Resolve PHANTOM root directory
  if (is.null(phantom_root) || phantom_root == "") {
    candidates <- c(
      file.path(Sys.getenv("HOME"), "projects", "phage", "phantom"),
      here::here("..", "phantom"),
      here::here("phantom")
    )
    found <- candidates[dir.exists(candidates)]
    phantom_root <- if (length(found) > 0) normalizePath(found[1], mustWork = TRUE) else candidates[1]
  }

  # 2. Resolve run directory
  if (is.null(output_root) || !nzchar(output_root)) {
    runs_candidate <- file.path(Sys.getenv("HOME"), "projects", "phage", "runs")
    if (!dir.exists(runs_candidate)) {
      runs_candidate <- file.path(phantom_root, "Output")
    }
    output_root <- runs_candidate
  }
  run_dir <- file.path(output_root, clean_id)
  if (!dir.exists(run_dir)) dir.create(run_dir, recursive = TRUE)

  # 3. Stage FASTA cleanly into isolated run directory
  staged_fasta <- file.path(run_dir, paste0(clean_id, ".fasta"))
  file.copy(input_file_path, staged_fasta, overwrite = TRUE)

  # 4. Generate isolated run_config.json
  config_file <- file.path(run_dir, "run_config.json")
  run_config <- list(
    sample_ids = list(clean_id),
    directories = list(
      input_dir = run_dir,
      output_dir = run_dir,
      logs_dir = file.path(run_dir, "logs"),
      environments_dir = file.path(phantom_root, "workflow", "envs")
    ),
    threads = list(
      pharokka = as.integer(cores),
      phold = as.integer(cores),
      phynteny = as.integer(cores),
      defense_finder = as.integer(cores),
      checkv = as.integer(cores),
      viral_verify = as.integer(cores)
    ),
    device = device,
    target_program = if (program == "phold_phynteny") "all" else program,
    settings = if (!is.null(settings_override)) settings_override else list()
  )
  jsonlite::write_json(run_config, config_file, auto_unbox = TRUE, pretty = TRUE)

  # 5. Build execution command using modern CLI flags
  log_file <- file.path(run_dir, "phantom_execution.log")
  args <- c(
    "-i", staged_fasta,
    "-o", run_dir,
    "-c", config_file,
    "-t", as.character(cores),
    "-d", device,
    "-e", executor,
    "--quiet"
  )
  if (program != "all" && program != "phold_phynteny") {
    args <- c(args, "-p", program)
  }

  cli_path <- Sys.which("phantom")
  if (!nzchar(cli_path)) {
    # Check conda env
    conda_phantom <- file.path(Sys.getenv("HOME"), "miniconda3", "envs", "snakemake", "bin", "phantom")
    if (file.exists(conda_phantom)) {
      executable <- conda_phantom
    } else {
      py_exec <- Sys.which("python3")
      if (!nzchar(py_exec)) py_exec <- "python"
      executable <- py_exec
      args <- c("-m", "phantom.UI.cli", args)
    }
  } else {
    executable <- cli_path
  }

  # 6. Spawn with full process tree tracking
  proc <- tryCatch({
    processx::process$new(
      command = executable,
      args = args,
      wd = phantom_root,
      stdout = log_file,
      stderr = "2>&1",
      cleanup_tree = TRUE # Guarantees cancellation of child processes
    )
  }, error = function(e) {
    list(
      is_alive = function() FALSE,
      get_exit_status = function() 1L,
      error = e$message
    )
  })

  list(
    job_id = paste0("job_", clean_id, "_", format(Sys.time(), "%Y%m%d_%H%M%S")),
    isolate_id = clean_id,
    process = proc,
    run_dir = run_dir,
    output_dir = run_dir,
    staged_fasta = staged_fasta,
    log_file = log_file,
    events_file = file.path(run_dir, "events.jsonl"),
    manifest_file = file.path(run_dir, "pharos_manifest.json"),
    phantom_root = phantom_root,
    program = program,
    started_at = Sys.time(),
    status = "running",
    progress = 0.0,
    current_stage = "Initializing"
  )
}

#' Poll Status of an Active PHANTOM Job
#'
#' @param job_handle Job handle created by `start_phantom_job`.
#' @return An updated list with status: 'running', 'completed', or 'failed', progress, and stage.
#' @export
poll_phantom_job <- function(job_handle) {
  if (is.null(job_handle)) return(NULL)

  # Check if already terminated
  if (job_handle$status %in% c("completed", "failed")) {
    return(job_handle)
  }

  proc <- job_handle$process
  if (is.null(proc)) {
    job_handle$status <- "failed"
    return(job_handle)
  }

  is_alive <- FALSE
  exit_status <- NULL

  if (inherits(proc, "process")) {
    is_alive <- proc$is_alive()
    if (!is_alive) exit_status <- proc$get_exit_status()
  } else if (is.list(proc) && !is.null(proc$is_alive)) {
    is_alive <- proc$is_alive()
    if (!is_alive) exit_status <- proc$get_exit_status()
  }

  # Read structured events if file exists
  events_file <- if (!is.null(job_handle$events_file)) job_handle$events_file else file.path(job_handle$run_dir, "events.jsonl")
  latest_progress <- if (!is.null(job_handle$progress)) job_handle$progress else 0.0
  current_rule <- if (!is.null(job_handle$current_stage)) job_handle$current_stage else "Initializing"

  if (file.exists(events_file)) {
    lines <- tryCatch(readLines(events_file, warn = FALSE), error = function(e) character(0))
    if (length(lines) > 0) {
      parsed <- lapply(lines[nzchar(lines)], function(x) tryCatch(jsonlite::fromJSON(x), error = function(e) NULL))
      valid_events <- Filter(Negate(is.null), parsed)
      if (length(valid_events) > 0) {
        last_ev <- valid_events[[length(valid_events)]]
        if (!is.null(last_ev$progress)) latest_progress <- as.numeric(last_ev$progress)
        if (!is.null(last_ev$rule)) {
          st <- if (!is.null(last_ev$status)) last_ev$status else ""
          current_rule <- paste0(last_ev$rule, " (", st, ")")
        }
      }
    }
  }

  status <- if (is_alive) {
    "running"
  } else if (!is.null(exit_status) && exit_status == 0L) {
    "completed"
  } else {
    "failed"
  }

  job_handle$status <- status
  job_handle$progress <- latest_progress
  job_handle$current_stage <- current_rule
  job_handle$exit_status <- exit_status
  job_handle
}

#' Read Recent Log Output from a PHANTOM Job
#'
#' @param job_handle Job handle created by `start_phantom_job`.
#' @param n_lines Number of recent lines to read (default: 50).
#' @return A character vector of log lines.
#' @export
read_job_log_tail <- function(job_handle, n_lines = 50) {
  if (is.null(job_handle) || is.null(job_handle$log_file)) return(character(0))
  if (!file.exists(job_handle$log_file)) return(character(0))

  lines <- tryCatch(readLines(job_handle$log_file, warn = FALSE), error = function(e) character(0))
  if (length(lines) == 0) return(character(0))

  tail_len <- min(length(lines), n_lines)
  tail(lines, tail_len)
}

#' Detect Active Milestone from Job Logs
#'
#' @param log_lines Character vector of log lines from `read_job_log_tail`.
#' @return A list with `stage` and `detail`.
#' @export
detect_pipeline_milestone <- function(log_lines) {
  if (length(log_lines) == 0) {
    return(list(stage = "Initializing", detail = "Starting Snakemake execution environment..."))
  }

  text <- paste(log_lines, collapse = "\n")

  if (grepl("phynteny.*Complete", text, ignore.case = TRUE)) {
    list(stage = "Phynteny Finished", detail = "Syntenic gene predictions complete.")
  } else if (grepl("Starting.*phynteny", text, ignore.case = TRUE) || grepl("phynteny_transformer", text)) {
    list(stage = "Running Phynteny", detail = "Applying Transformer models to predict syntenic gene functions...")
  } else if (grepl("phold.*Complete", text, ignore.case = TRUE)) {
    list(stage = "Phold Finished", detail = "3D protein structure homology predictions complete.")
  } else if (grepl("Starting.*phold", text, ignore.case = TRUE) || grepl("foldseek", text)) {
    list(stage = "Running Phold", detail = "Querying Foldseek & ProstT5 for structural homologs...")
  } else if (grepl("Starting.*pharokka", text, ignore.case = TRUE)) {
    list(stage = "Running Pharokka", detail = "Calling CDS features with PHANOTATE and mapping PHROGs...")
  } else if (grepl("checkv", text, ignore.case = TRUE)) {
    list(stage = "QC / CheckV", detail = "Assessing phage genome completeness and contamination...")
  } else {
    list(stage = "Pipeline Active", detail = "Processing genome records...")
  }
}
