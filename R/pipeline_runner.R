#' Asynchronous PHANTOM Snakemake Pipeline Runner
#'
#' @description
#' Provides non-blocking execution management for upstream PHANTOM bioinformatics
#' pipelines from within Pharos using `processx`. Handles input FASTA/FASTQ staging,
#' log polling, milestone progress detection, and post-run database ingestion.
#'
#' @param isolate_id Sanitized phage identifier (e.g. 'Lambda_2026').
#' @param input_file_path Path to uploaded temporary FASTA or FASTQ file.
#' @param phantom_root Path to PHANTOM repository root (default searches relative to workspace).
#' @param cores Number of CPU threads/cores for Snakemake (default: 4).
#' @param executor Execution target: 'local', 'slurm', or 'k8s' (default: 'local').
#' @param program Target pipeline tool: 'phold_phynteny', 'pharokka', 'phold', or 'phynteny'.
#' @return A list representing the active job handle.
#' @export
start_phantom_job <- function(isolate_id,
                              input_file_path,
                              phantom_root = NULL,
                              cores = 4,
                              executor = c("local", "slurm", "k8s"),
                              program = c("phold_phynteny", "pharokka", "phold", "phynteny")) {
  executor <- match.arg(executor)
  program <- match.arg(program)

  # 1. Resolve PHANTOM root directory
  if (is.null(phantom_root) || phantom_root == "") {
    candidates <- c(
      here::here("..", "phantom"),
      here::here("phantom"),
      file.path(Sys.getenv("HOME"), "projects", "phage", "phantom")
    )
    found <- candidates[dir.exists(candidates)]
    phantom_root <- if (length(found) > 0) normalizePath(found[1], mustWork = TRUE) else candidates[1]
  }

  if (!dir.exists(phantom_root)) {
    stop("PHANTOM root directory not found at: ", phantom_root)
  }

  # 2. Sanitize isolate_id
  clean_id <- gsub("[^A-Za-z0-9_-]", "_", isolate_id)
  if (!nzchar(clean_id)) clean_id <- paste0("phage_", format(Sys.time(), "%Y%m%d_%H%M%S"))

  # 3. Stage input into phantom/Input/
  input_dir <- file.path(phantom_root, "Input")
  if (!dir.exists(input_dir)) dir.create(input_dir, recursive = TRUE)
  staged_fasta <- file.path(input_dir, paste0(clean_id, ".fasta"))

  file.copy(input_file_path, staged_fasta, overwrite = TRUE)

  # 4. Prepare logging directory
  log_dir <- file.path(phantom_root, "workflow", "logs", "phantom_run")
  if (!dir.exists(log_dir)) dir.create(log_dir, recursive = TRUE)
  timestamp <- format(Sys.time(), "%Y%m%d_%H%M%S")
  log_file <- file.path(log_dir, paste0("job_", clean_id, "_", timestamp, ".log"))

  # 5. Resolve CLI or python module invocation
  cli_script <- file.path(phantom_root, "UI", "cli.py")
  snakefile <- file.path(phantom_root, "workflow", "Snakefile")

  # Build execution command
  args <- character(0)
  executable <- Sys.which("phantom")
  if (nzchar(executable)) {
    args <- c("-i", clean_id, "--cores", as.character(cores), "-e", executor)
    if (program == "pharokka") args <- c(args, "--pharokka")
    if (program == "phold") args <- c(args, "--phold")
    if (program == "phynteny") args <- c(args, "--phynteny")
  } else if (file.exists(cli_script)) {
    py_exec <- Sys.which("python3")
    if (!nzchar(py_exec)) py_exec <- Sys.which("python")
    if (!nzchar(py_exec)) py_exec <- "python"
    executable <- py_exec
    args <- c(cli_script, "-i", clean_id, "--cores", as.character(cores), "-e", executor)
    if (program == "pharokka") args <- c(args, "--pharokka")
    if (program == "phold") args <- c(args, "--phold")
    if (program == "phynteny") args <- c(args, "--phynteny")
  } else {
    executable <- Sys.which("snakemake")
    if (!nzchar(executable)) executable <- "snakemake"
    target_out <- file.path("Output", clean_id, program)
    args <- c("-s", snakefile, "--cores", as.character(cores), target_out)
  }

  # 6. Spawn asynchronous background process
  proc <- tryCatch({
    processx::process$new(
      command = executable,
      args = args,
      wd = phantom_root,
      stdout = log_file,
      stderr = "2>&1",
      cleanup = FALSE
    )
  }, error = function(e) {
    # Fallback simulation or error wrapper if processx fails
    list(
      is_alive = function() FALSE,
      get_exit_status = function() 1L,
      error = e$message
    )
  })

  job_handle <- list(
    job_id = paste0("job_", clean_id, "_", timestamp),
    isolate_id = clean_id,
    process = proc,
    log_file = log_file,
    output_dir = file.path(phantom_root, "Output", clean_id),
    phantom_root = phantom_root,
    program = program,
    started_at = Sys.time(),
    status = "running"
  )

  job_handle
}

#' Poll Status of an Active PHANTOM Job
#'
#' @param job_handle Job handle created by `start_phantom_job`.
#' @return An updated list with status: 'running', 'completed', or 'failed'.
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

  # If proc is a processx object
  if (inherits(proc, "process")) {
    alive <- proc$is_alive()
    if (alive) {
      job_handle$status <- "running"
    } else {
      exit_code <- proc$get_exit_status()
      job_handle$exit_code <- exit_code
      job_handle$status <- if (!is.null(exit_code) && exit_code == 0) "completed" else "failed"
    }
  } else if (is.list(proc) && !is.null(proc$is_alive)) {
    if (proc$is_alive()) {
      job_handle$status <- "running"
    } else {
      job_handle$status <- if (identical(proc$get_exit_status(), 0L)) "completed" else "failed"
    }
  }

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
