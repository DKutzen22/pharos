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
#' Detect Local PHANTOM Installation
#'
#' @param phantom_root Optional explicit PHANTOM repository root path.
#' @return A list with \code{installed} (logical), \code{executable},
#'   \code{phantom_root}, and \code{reason}.
#' @export
detect_phantom_installation <- function(phantom_root = NULL) {
  cli_path <- Sys.which("phantom")
  conda_phantom <- file.path(Sys.getenv("HOME"), "miniconda3", "envs", "snakemake", "bin", "phantom")
  miniforge_phantom <- file.path(Sys.getenv("HOME"), "miniforge3", "envs", "snakemake", "bin", "phantom")

  candidates <- c(
    if (!is.null(phantom_root) && nzchar(trimws(phantom_root))) trimws(phantom_root) else character(0),
    file.path(Sys.getenv("HOME"), "projects", "phage", "phantom"),
    here::here("..", "phantom"),
    here::here("phantom"),
    file.path(tools::R_user_dir("pharos", which = "data"), "phantom")
  )
  found_roots <- candidates[dir.exists(candidates)]
  resolved_root <- if (length(found_roots) > 0) normalizePath(found_roots[1], mustWork = TRUE) else NULL

  has_cli <- nzchar(cli_path) || file.exists(conda_phantom) || file.exists(miniforge_phantom)
  has_root <- !is.null(resolved_root) && (
    file.exists(file.path(resolved_root, "workflow", "Snakefile")) ||
    dir.exists(file.path(resolved_root, "phantom"))
  )

  exec_path <- if (nzchar(cli_path)) {
    cli_path
  } else if (file.exists(conda_phantom)) {
    conda_phantom
  } else if (file.exists(miniforge_phantom)) {
    miniforge_phantom
  } else {
    Sys.which("python3")
  }

  if (!has_cli && !has_root) {
    return(list(
      installed = FALSE,
      executable = NULL,
      phantom_root = NULL,
      reason = "PHANTOM is not installed (no 'phantom' executable or PHANTOM workflow directory found)."
    ))
  }

  if (!has_cli && has_root) {
    py_exec <- Sys.which("python3")
    if (!nzchar(py_exec)) py_exec <- Sys.which("python")
    if (!nzchar(py_exec)) {
      return(list(
        installed = FALSE,
        executable = NULL,
        phantom_root = resolved_root,
        reason = "PHANTOM directory found, but Python 3 is not installed on PATH."
      ))
    }
    mod_ok <- tryCatch({
      rc <- suppressWarnings(system2(py_exec, c("-c", shQuote("import phantom")), stdout = FALSE, stderr = FALSE))
      identical(as.integer(rc), 0L)
    }, error = function(e) FALSE)
    if (!isTRUE(mod_ok)) {
      return(list(
        installed = FALSE,
        executable = NULL,
        phantom_root = resolved_root,
        reason = "PHANTOM is not installed in the active Python environment ('import phantom' failed)."
      ))
    }
    exec_path <- py_exec
  }

  list(
    installed = TRUE,
    executable = exec_path,
    phantom_root = resolved_root,
    reason = NULL
  )
}

#' Install PHANTOM from the Latest GitHub Release
#'
#' @param repo GitHub repository slug (default: \code{"DKutzen22/phantom"}).
#' @param install_dir Target installation directory (defaults to
#'   \code{file.path(tools::R_user_dir("pharos", "data"), "phantom")}).
#' @return A list with \code{installed}, \code{install_dir}, and \code{version}.
#' @export
install_phantom_from_github <- function(repo = "DKutzen22/phantom", install_dir = NULL) {
  target_dir <- if (!is.null(install_dir) && nzchar(trimws(install_dir))) {
    trimws(install_dir)
  } else {
    file.path(tools::R_user_dir("pharos", which = "data"), "phantom")
  }
  if (!dir.exists(dirname(target_dir))) dir.create(dirname(target_dir), recursive = TRUE)

  rel_url <- sprintf("https://api.github.com/repos/%s/releases/latest", repo)
  res <- tryCatch(
    httr::GET(rel_url, httr::user_agent("pharos-phantom-installer"), httr::timeout(10)),
    error = function(e) NULL
  )

  tarball_url <- sprintf("https://github.com/%s/archive/refs/heads/main.tar.gz", repo)
  ver_label <- "main"
  if (!is.null(res) && httr::status_code(res) == 200) {
    body <- tryCatch(jsonlite::fromJSON(httr::content(res, as = "text", encoding = "UTF-8")), error = function(e) NULL)
    if (!is.null(body) && !is.null(body$tarball_url) && nzchar(body$tarball_url)) {
      tarball_url <- as.character(body$tarball_url[1])
      if (!is.null(body$tag_name)) ver_label <- as.character(body$tag_name[1])
    }
  }

  tmp_tar <- tempfile(fileext = ".tar.gz")
  tmp_ext <- tempfile("phantom_extract_")
  on.exit(unlink(c(tmp_tar, tmp_ext), recursive = TRUE), add = TRUE)

  dl_res <- httr::GET(tarball_url, httr::user_agent("pharos-phantom-installer"), httr::write_disk(tmp_tar, overwrite = TRUE), httr::timeout(60))
  if (httr::status_code(dl_res) != 200) {
    stop("Failed to download PHANTOM release archive (HTTP ", httr::status_code(dl_res), ").")
  }

  dir.create(tmp_ext, recursive = TRUE)
  utils::untar(tmp_tar, exdir = tmp_ext)
  extracted <- list.dirs(tmp_ext, full.names = TRUE, recursive = FALSE)
  if (length(extracted) == 0) {
    stop("Downloaded PHANTOM archive was empty.")
  }

  if (dir.exists(target_dir)) unlink(target_dir, recursive = TRUE)
  dir.create(target_dir, recursive = TRUE)
  src_items <- list.files(extracted[1], full.names = TRUE, all.files = TRUE, no.. = TRUE)
  file.copy(src_items, target_dir, recursive = TRUE)

  py_exec <- Sys.which("python3")
  if (!nzchar(py_exec)) py_exec <- Sys.which("python")
  if (nzchar(py_exec) && (file.exists(file.path(target_dir, "pyproject.toml")) || file.exists(file.path(target_dir, "setup.py")))) {
    suppressWarnings(system2(py_exec, c("-m", "pip", "install", "--user", "-e", target_dir), stdout = FALSE, stderr = FALSE))
  }

  list(
    installed = TRUE,
    install_dir = target_dir,
    version = ver_label
  )
}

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

  # 0. Verify PHANTOM is installed before creating run directories or staging files
  det <- detect_phantom_installation(phantom_root)
  if (!isTRUE(det$installed)) {
    stop(structure(
      list(message = det$reason),
      class = c("phantom_not_installed", "error", "condition")
    ))
  }

  # 1. Resolve PHANTOM root directory
  if (is.null(phantom_root) || phantom_root == "") {
    phantom_root <- if (!is.null(det$phantom_root)) det$phantom_root else file.path(Sys.getenv("HOME"), "projects", "phage", "phantom")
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

  # 6. Spawn detached process so closing browser/UI does not abort long runs
  proc <- tryCatch({
    processx::process$new(
      command = executable,
      args = args,
      wd = phantom_root,
      stdout = log_file,
      stderr = "2>&1",
      cleanup = FALSE,
      cleanup_tree = FALSE
    )
  }, error = function(e) {
    list(
      is_alive = function() FALSE,
      get_exit_status = function() 1L,
      error = e$message
    )
  })

  pid_val <- if (inherits(proc, "process")) {
    tryCatch(as.integer(proc$get_pid()), error = function(e) NA_integer_)
  } else {
    NA_integer_
  }

  job_id_val <- paste0("job_", clean_id, "_", format(Sys.time(), "%Y%m%d_%H%M%S"))
  job_meta_file <- file.path(run_dir, "pharos_job.json")

  job_handle <- list(
    job_id = job_id_val,
    isolate_id = clean_id,
    pid = pid_val,
    process = proc,
    run_dir = run_dir,
    output_dir = run_dir,
    staged_fasta = staged_fasta,
    log_file = log_file,
    events_file = file.path(run_dir, "events.jsonl"),
    manifest_file = file.path(run_dir, "pharos_manifest.json"),
    job_meta_file = job_meta_file,
    phantom_root = phantom_root,
    program = program,
    started_at = format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
    status = "running",
    ingested = FALSE,
    progress = 0.0,
    current_stage = "Initializing"
  )

  persist_phantom_job_meta(job_handle)
  job_handle
}

#' Persist PHANTOM Job Metadata to Disk
#'
#' @param job_handle Job handle list.
#' @return Invisible \code{TRUE} on success.
persist_phantom_job_meta <- function(job_handle) {
  if (is.null(job_handle) || is.null(job_handle$run_dir) || !dir.exists(job_handle$run_dir)) {
    return(invisible(FALSE))
  }
  meta_path <- if (!is.null(job_handle$job_meta_file)) job_handle$job_meta_file else file.path(job_handle$run_dir, "pharos_job.json")
  meta <- list(
    job_id = job_handle$job_id,
    isolate_id = job_handle$isolate_id,
    pid = if (!is.null(job_handle$pid) && !is.na(job_handle$pid)) as.integer(job_handle$pid) else NULL,
    run_dir = job_handle$run_dir,
    output_dir = job_handle$output_dir,
    staged_fasta = job_handle$staged_fasta,
    log_file = job_handle$log_file,
    events_file = job_handle$events_file,
    manifest_file = job_handle$manifest_file,
    phantom_root = job_handle$phantom_root,
    program = job_handle$program,
    started_at = as.character(job_handle$started_at),
    status = job_handle$status,
    ingested = isTRUE(job_handle$ingested)
  )
  tryCatch({
    jsonlite::write_json(meta, meta_path, auto_unbox = TRUE, pretty = TRUE)
    invisible(TRUE)
  }, error = function(e) invisible(FALSE))
}

#' Check Whether a Detached OS Process ID Is Alive
#'
#' @param pid Integer process ID.
#' @return Logical scalar.
#' @export
is_pid_alive <- function(pid) {
  if (is.null(pid) || length(pid) == 0 || is.na(pid)) return(FALSE)
  pid_int <- suppressWarnings(as.integer(pid[1]))
  if (is.na(pid_int) || pid_int <= 0L) return(FALSE)

  if (requireNamespace("ps", quietly = TRUE)) {
    alive <- tryCatch({
      p <- ps::ps_handle(pid_int)
      ps::ps_is_running(p)
    }, error = function(e) FALSE)
    return(isTRUE(alive))
  }

  if (.Platform$OS.type == "unix") {
    if (dir.exists(paste0("/proc/", pid_int))) return(TRUE)
    rc <- tryCatch(suppressWarnings(system2("kill", c("-0", as.character(pid_int)), stdout = FALSE, stderr = FALSE)), error = function(e) 1L)
    return(identical(as.integer(rc), 0L))
  }
  FALSE
}

#' Mark a Persisted PHANTOM Job as Ingested
#'
#' @param job_handle Job handle list.
#' @return Updated job handle.
#' @export
mark_phantom_job_ingested <- function(job_handle) {
  if (is.null(job_handle)) return(NULL)
  job_handle$ingested <- TRUE
  persist_phantom_job_meta(job_handle)
  job_handle
}

#' Cancel a Running PHANTOM Job
#'
#' @param job_handle Job handle list.
#' @return Updated job handle with \code{status = "failed"}.
#' @export
cancel_phantom_job <- function(job_handle) {
  if (is.null(job_handle)) return(NULL)
  proc <- job_handle$process
  if (inherits(proc, "process")) {
    tryCatch(proc$kill_tree(), error = function(e) NULL)
  } else if (!is.null(job_handle$pid) && !is.na(job_handle$pid)) {
    if (.Platform$OS.type == "unix") {
      tryCatch(system2("kill", c("-TERM", as.character(as.integer(job_handle$pid))), stdout = FALSE, stderr = FALSE), error = function(e) NULL)
    } else {
      tryCatch(tools::pskill(as.integer(job_handle$pid)), error = function(e) NULL)
    }
  }
  job_handle$status <- "failed"
  job_handle$current_stage <- "Cancelled by user"
  persist_phantom_job_meta(job_handle)
  job_handle
}

#' Discover Un-Ingested PHANTOM Jobs on Disk
#'
#' @param phantom_root Optional PHANTOM repository root path.
#' @return List of job handles with \code{ingested == FALSE}, newest first.
#' @export
discover_pending_phantom_jobs <- function(phantom_root = NULL) {
  if (is.null(phantom_root) || !nzchar(phantom_root)) {
    cands <- c(file.path(getwd(), "phantom"), file.path(dirname(getwd()), "phantom"), "/home/dkutzen/projects/phage/phantom")
    for (c_dir in cands) {
      if (dir.exists(c_dir) && (file.exists(file.path(c_dir, "workflow", "Snakefile")) || dir.exists(file.path(c_dir, "phantom")))) {
        phantom_root <- normalizePath(c_dir, mustWork = FALSE)
        break
      }
    }
  }
  if (is.null(phantom_root) || !dir.exists(phantom_root)) return(list())

  out_root <- file.path(phantom_root, "Output")
  if (!dir.exists(out_root)) return(list())

  meta_files <- list.files(out_root, pattern = "^pharos_job\\.json$", full.names = TRUE, recursive = TRUE)
  if (length(meta_files) == 0) return(list())

  jobs <- lapply(meta_files, function(mf) {
    m <- tryCatch(jsonlite::fromJSON(mf), error = function(e) NULL)
    if (is.null(m) || isTRUE(m$ingested)) return(NULL)
    list(
      job_id = m$job_id,
      isolate_id = m$isolate_id,
      pid = if (!is.null(m$pid)) as.integer(m$pid) else NA_integer_,
      process = NULL,
      run_dir = m$run_dir,
      output_dir = if (!is.null(m$output_dir)) m$output_dir else m$run_dir,
      staged_fasta = m$staged_fasta,
      log_file = m$log_file,
      events_file = m$events_file,
      manifest_file = m$manifest_file,
      job_meta_file = mf,
      phantom_root = m$phantom_root,
      program = m$program,
      started_at = m$started_at,
      status = if (!is.null(m$status)) m$status else "running",
      ingested = FALSE,
      progress = 0.0,
      current_stage = "Re-attached"
    )
  })
  jobs <- Filter(Negate(is.null), jobs)
  if (length(jobs) > 1) {
    ord <- order(vapply(jobs, function(j) as.character(j$started_at), character(1)), decreasing = TRUE)
    jobs <- jobs[ord]
  }
  jobs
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
  is_alive <- FALSE
  exit_status <- NULL

  if (inherits(proc, "process")) {
    is_alive <- proc$is_alive()
    if (!is_alive) exit_status <- proc$get_exit_status()
  } else if (is.list(proc) && !is.null(proc$is_alive)) {
    is_alive <- proc$is_alive()
    if (!is_alive) exit_status <- proc$get_exit_status()
  } else if (!is.null(job_handle$pid) && !is.na(job_handle$pid)) {
    # Re-attached detached job without processx handle
    is_alive <- is_pid_alive(job_handle$pid)
    if (!is_alive) {
      manifest_f <- if (!is.null(job_handle$manifest_file)) job_handle$manifest_file else file.path(job_handle$run_dir, "pharos_manifest.json")
      if (file.exists(manifest_f)) {
        exit_status <- 0L
      } else {
        # Check if pharokka/phold outputs exist as completion signal
        pharokka_tsv <- list.files(job_handle$run_dir, pattern = "pharokka.*\\.tsv$", recursive = TRUE)
        exit_status <- if (length(pharokka_tsv) > 0) 0L else 1L
      }
    }
  } else {
    job_handle$status <- "failed"
    return(job_handle)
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
  if (status != "running") {
    persist_phantom_job_meta(job_handle)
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
  utils::tail(lines, tail_len)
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
