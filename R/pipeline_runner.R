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
#' @param backend Execution backend: 'auto', 'local', 'wsl', 'docker', or 'ssh'.
#' @param backend_opts Optional named list of backend-specific options
#'   (\code{wsl_distro}, \code{docker_image}, \code{ssh_host}, \code{ssh_user}, \code{ssh_remote_dir}).
#' @return Job handle object with active process.
#' @export
#' Convert Windows Path to WSL2 Mount Path
#'
#' @param p Character path (e.g. \code{C:\\Users\\name\\file.fasta}).
#' @return Character path converted for WSL2 (e.g. \code{/mnt/c/Users/name/file.fasta}).
win_to_wsl_path <- function(p) {
  if (is.null(p) || length(p) == 0 || !nzchar(p[1])) return(p)
  p_norm <- gsub("\\\\", "/", as.character(p[1]))
  m <- regexec("^([A-Za-z]):(/.*)?$", p_norm)
  parts <- regmatches(p_norm, m)[[1]]
  if (length(parts) >= 2) {
    drive <- tolower(parts[2])
    rest <- if (length(parts) >= 3 && nzchar(parts[3])) parts[3] else ""
    return(paste0("/mnt/", drive, rest))
  }
  p_norm
}

#' Detect PHANTOM Installation Across Backends
#'
#' @param phantom_root Optional explicit PHANTOM repository root path.
#' @param backend Execution backend: \code{"auto"}, \code{"local"}, \code{"wsl"},
#'   \code{"docker"}, or \code{"ssh"}.
#' @param backend_opts Optional named list of backend-specific options
#'   (\code{wsl_distro}, \code{docker_image}, \code{ssh_host}, \code{ssh_user}).
#' @return A list with \code{installed} (logical), \code{backend}, \code{executable},
#'   \code{phantom_root}, and \code{reason}.
#' @export
detect_phantom_installation <- function(phantom_root = NULL,
                                        backend = c("auto", "local", "wsl", "docker", "ssh"),
                                        backend_opts = list()) {
  backend <- match.arg(backend)
  if (is.null(backend_opts)) backend_opts <- list()

  if (identical(backend, "auto")) {
    candidates_order <- if (identical(.Platform$OS.type, "windows")) {
      c("wsl", "docker", "local")
    } else {
      c("local", "docker")
    }
    reasons <- character(0)
    for (b in candidates_order) {
      res <- detect_phantom_installation(phantom_root = phantom_root, backend = b, backend_opts = backend_opts)
      if (isTRUE(res$installed)) return(res)
      if (!is.null(res$reason)) reasons <- c(reasons, sprintf("[%s] %s", b, res$reason))
    }
    return(list(
      installed = FALSE,
      backend = "auto",
      executable = NULL,
      phantom_root = NULL,
      reason = paste("PHANTOM is not installed on any auto-detected backend:", paste(reasons, collapse = " | "))
    ))
  }

  if (identical(backend, "wsl")) {
    wsl_exec <- Sys.which("wsl")
    if (!nzchar(wsl_exec)) wsl_exec <- Sys.which("wsl.exe")
    if (!nzchar(wsl_exec)) {
      return(list(
        installed = FALSE,
        backend = "wsl",
        executable = NULL,
        phantom_root = NULL,
        reason = "WSL2 ('wsl' / 'wsl.exe') was not found on PATH."
      ))
    }
    wsl_prefix <- if (!is.null(backend_opts$wsl_distro) && nzchar(trimws(backend_opts$wsl_distro))) {
      c("-d", trimws(backend_opts$wsl_distro))
    } else {
      character(0)
    }
    wsl_probe <- "which phantom >/dev/null 2>&1 || python3 -c 'import phantom' >/dev/null 2>&1"
    mod_ok <- tryCatch({
      rc <- suppressWarnings(system2(wsl_exec, c(wsl_prefix, "bash", "-lc", shQuote(wsl_probe)), stdout = FALSE, stderr = FALSE))
      identical(as.integer(rc), 0L)
    }, error = function(e) FALSE)
    if (!isTRUE(mod_ok)) {
      return(list(
        installed = FALSE,
        backend = "wsl",
        executable = wsl_exec,
        phantom_root = NULL,
        reason = "PHANTOM is not installed inside WSL2 (neither 'phantom' nor 'python3 -c import phantom' succeeded)."
      ))
    }
    return(list(
      installed = TRUE,
      backend = "wsl",
      executable = wsl_exec,
      phantom_root = NULL,
      reason = NULL
    ))
  }

  if (identical(backend, "docker")) {
    docker_exec <- Sys.which("docker")
    if (!nzchar(docker_exec)) {
      return(list(
        installed = FALSE,
        backend = "docker",
        executable = NULL,
        phantom_root = NULL,
        reason = "Docker CLI ('docker') was not found on PATH."
      ))
    }
    img_name <- if (!is.null(backend_opts$docker_image) && nzchar(trimws(backend_opts$docker_image))) {
      trimws(backend_opts$docker_image)
    } else {
      "ghcr.io/dkutzen22/phantom:latest"
    }
    img_ok <- tryCatch({
      rc <- suppressWarnings(system2(docker_exec, c("image", "inspect", shQuote(img_name)), stdout = FALSE, stderr = FALSE))
      identical(as.integer(rc), 0L)
    }, error = function(e) FALSE)
    if (!isTRUE(img_ok)) {
      return(list(
        installed = FALSE,
        backend = "docker",
        executable = docker_exec,
        phantom_root = NULL,
        reason = sprintf("PHANTOM Docker image '%s' is not available locally.", img_name)
      ))
    }
    return(list(
      installed = TRUE,
      backend = "docker",
      executable = docker_exec,
      phantom_root = NULL,
      reason = NULL
    ))
  }

  if (identical(backend, "ssh")) {
    ssh_exec <- Sys.which("ssh")
    if (!nzchar(ssh_exec)) {
      return(list(
        installed = FALSE,
        backend = "ssh",
        executable = NULL,
        phantom_root = NULL,
        reason = "SSH client ('ssh') was not found on PATH."
      ))
    }
    ssh_host <- if (!is.null(backend_opts$ssh_host)) trimws(as.character(backend_opts$ssh_host)) else ""
    if (!nzchar(ssh_host)) {
      return(list(
        installed = FALSE,
        backend = "ssh",
        executable = ssh_exec,
        phantom_root = NULL,
        reason = "SSH host (backend_opts$ssh_host) is required for the SSH backend."
      ))
    }
    return(list(
      installed = TRUE,
      backend = "ssh",
      executable = ssh_exec,
      phantom_root = NULL,
      reason = NULL
    ))
  }

  # Local backend
  cli_path <- Sys.which("phantom")
  local_bin_phantom <- file.path(Sys.getenv("HOME"), ".local", "bin", "phantom")
  conda_phantom <- file.path(Sys.getenv("HOME"), "miniconda3", "envs", "snakemake", "bin", "phantom")
  conda_phantom_env <- file.path(Sys.getenv("HOME"), "miniconda3", "envs", "phantom_env", "bin", "phantom")
  miniforge_phantom <- file.path(Sys.getenv("HOME"), "miniforge3", "envs", "snakemake", "bin", "phantom")
  miniforge_phantom_env <- file.path(Sys.getenv("HOME"), "miniforge3", "envs", "phantom_env", "bin", "phantom")
  win_conda_phantom <- file.path(Sys.getenv("USERPROFILE"), "miniconda3", "envs", "snakemake", "Scripts", "phantom.exe")
  win_miniforge_phantom <- file.path(Sys.getenv("USERPROFILE"), "miniforge3", "envs", "snakemake", "Scripts", "phantom.exe")

  candidates <- c(
    if (!is.null(phantom_root) && nzchar(trimws(phantom_root))) trimws(phantom_root) else character(0),
    file.path(Sys.getenv("HOME"), "projects", "phage", "phantom"),
    here::here("..", "phantom"),
    here::here("phantom"),
    file.path(Sys.getenv("HOME"), ".local", "share", "pharos", "phantom"),
    file.path(Sys.getenv("HOME"), ".local", "share", "phantom"),
    file.path(tools::R_user_dir("pharos", which = "data"), "phantom")
  )
  found_roots <- candidates[dir.exists(candidates)]
  resolved_root <- if (length(found_roots) > 0) normalizePath(found_roots[1], mustWork = TRUE) else NULL

  win_venv_phantom <- if (!is.null(resolved_root)) file.path(resolved_root, ".venv", "Scripts", "phantom.exe") else ""
  unix_venv_phantom <- if (!is.null(resolved_root)) file.path(resolved_root, ".venv", "bin", "phantom") else ""

  has_cli <- nzchar(cli_path) || file.exists(local_bin_phantom) ||
    file.exists(conda_phantom) || file.exists(conda_phantom_env) ||
    file.exists(miniforge_phantom) || file.exists(miniforge_phantom_env) ||
    (nzchar(win_conda_phantom) && file.exists(win_conda_phantom)) ||
    (nzchar(win_miniforge_phantom) && file.exists(win_miniforge_phantom)) ||
    (nzchar(win_venv_phantom) && file.exists(win_venv_phantom)) ||
    (nzchar(unix_venv_phantom) && file.exists(unix_venv_phantom))
  has_root <- !is.null(resolved_root) && (
    file.exists(file.path(resolved_root, "workflow", "Snakefile")) ||
    dir.exists(file.path(resolved_root, "phantom"))
  )

  exec_path <- if (nzchar(cli_path)) {
    cli_path
  } else if (file.exists(local_bin_phantom)) {
    local_bin_phantom
  } else if (file.exists(conda_phantom_env)) {
    conda_phantom_env
  } else if (file.exists(miniforge_phantom_env)) {
    miniforge_phantom_env
  } else if (file.exists(conda_phantom)) {
    conda_phantom
  } else if (file.exists(miniforge_phantom)) {
    miniforge_phantom
  } else if (nzchar(win_conda_phantom) && file.exists(win_conda_phantom)) {
    win_conda_phantom
  } else if (nzchar(win_miniforge_phantom) && file.exists(win_miniforge_phantom)) {
    win_miniforge_phantom
  } else if (nzchar(win_venv_phantom) && file.exists(win_venv_phantom)) {
    win_venv_phantom
  } else if (nzchar(unix_venv_phantom) && file.exists(unix_venv_phantom)) {
    unix_venv_phantom
  } else {
    py <- Sys.which("python3")
    if (!nzchar(py)) py <- Sys.which("python")
    py
  }

  if (has_cli && nzchar(exec_path)) {
    cli_ok <- tryCatch({
      rc <- suppressWarnings(system2(exec_path, "--version", stdout = FALSE, stderr = FALSE))
      identical(as.integer(rc), 0L)
    }, error = function(e) FALSE)
    if (!isTRUE(cli_ok)) {
      has_cli <- FALSE
    }
  }

  if (!has_cli && !has_root) {
    return(list(
      installed = FALSE,
      backend = "local",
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
        backend = "local",
        executable = NULL,
        phantom_root = resolved_root,
        reason = "PHANTOM directory found, but Python 3 is not installed on PATH."
      ))
    }
    has_local_ui <- file.exists(file.path(resolved_root, "UI", "cli.py"))
    mod_ok <- if (has_local_ui) {
      TRUE
    } else {
      tryCatch({
        rc <- suppressWarnings(system2(py_exec, c("-c", shQuote("import phantom")), stdout = FALSE, stderr = FALSE))
        identical(as.integer(rc), 0L)
      }, error = function(e) FALSE)
    }
    if (!isTRUE(mod_ok)) {
      return(list(
        installed = FALSE,
        backend = "local",
        executable = NULL,
        phantom_root = resolved_root,
        reason = "PHANTOM is not installed in the active Python environment ('import phantom' failed)."
      ))
    }
    exec_path <- py_exec
  }

  list(
    installed = TRUE,
    backend = "local",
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
#' @param backend Target backend: \code{"local"}, \code{"wsl"}, or \code{"docker"}.
#' @param backend_opts Optional named list of backend-specific options
#'   (\code{wsl_distro}, \code{docker_image}).
#' @param async Logical; if \code{TRUE}, spawns long-running setup scripts
#'   (\code{install_phantom.sh}, \code{docker pull}, or WSL setup) via
#'   \code{processx} and returns a running job handle with \code{log_file}.
#' @return A list with \code{installed}, \code{install_dir}, \code{version}, \code{backend},
#'   and (when \code{async = TRUE}) \code{status}, \code{process}, \code{pid}, and \code{log_file}.
#' @export
install_phantom_from_github <- function(repo = "DKutzen22/phantom",
                                        install_dir = NULL,
                                        backend = c("local", "wsl", "docker"),
                                        backend_opts = list(),
                                        async = FALSE) {
  backend <- match.arg(backend)
  if (is.null(backend_opts)) backend_opts <- list()

  spawn_async_install <- function(cmd, cmd_args, wd, install_target, ver, bk) {
    state_dir <- if (!identical(.Platform$OS.type, "windows")) {
      file.path(Sys.getenv("HOME"), ".local", "share", "pharos")
    } else {
      tools::R_user_dir("pharos", which = "data")
    }
    if (!dir.exists(state_dir)) dir.create(state_dir, recursive = TRUE)
    log_file <- file.path(state_dir, "phantom_install.log")
    if (file.exists(log_file)) unlink(log_file)

    exec_env <- build_phantom_exec_env(cmd)
    proc <- processx::process$new(
      command = cmd,
      args = cmd_args,
      wd = wd,
      env = exec_env,
      stdout = log_file,
      stderr = "2>&1",
      cleanup = FALSE,
      cleanup_tree = FALSE
    )
    list(
      installed = FALSE,
      status = "running",
      process = proc,
      pid = tryCatch(as.integer(proc$get_pid()), error = function(e) NA_integer_),
      log_file = log_file,
      install_dir = install_target,
      version = ver,
      backend = bk
    )
  }

  if (identical(backend, "wsl")) {
    wsl_exec <- Sys.which("wsl")
    if (!nzchar(wsl_exec)) wsl_exec <- Sys.which("wsl.exe")
    if (!nzchar(wsl_exec)) {
      stop("WSL2 ('wsl' / 'wsl.exe') was not found on PATH.")
    }
    wsl_prefix <- if (!is.null(backend_opts$wsl_distro) && nzchar(trimws(backend_opts$wsl_distro))) {
      c("-d", trimws(backend_opts$wsl_distro))
    } else {
      character(0)
    }
    wsl_target <- "~/.local/share/pharos/phantom"
    wsl_cmd <- sprintf(
      "mkdir -p ~/.local/share/pharos && rm -rf %s && (git clone --depth 1 https://github.com/%s.git %s || (mkdir -p %s && curl -fsSL https://github.com/%s/archive/refs/heads/main.tar.gz | tar -xz --strip-components=1 -C %s)) && python3 -m pip install --user -e %s",
      wsl_target, repo, wsl_target, wsl_target, repo, wsl_target, wsl_target
    )
    if (isTRUE(async)) {
      return(spawn_async_install(wsl_exec, c(wsl_prefix, "bash", "-lc", wsl_cmd), getwd(), wsl_target, "latest", "wsl"))
    }
    rc <- suppressWarnings(system2(wsl_exec, c(wsl_prefix, "bash", "-lc", shQuote(wsl_cmd))))
    if (!identical(as.integer(rc), 0L)) {
      stop("Failed to install PHANTOM inside WSL2 (exit status ", rc, ").")
    }
    return(list(
      installed = TRUE,
      install_dir = wsl_target,
      version = "latest",
      backend = "wsl"
    ))
  }

  if (identical(backend, "docker")) {
    docker_exec <- Sys.which("docker")
    if (!nzchar(docker_exec)) {
      stop("Docker CLI ('docker') was not found on PATH.")
    }
    img_name <- if (!is.null(backend_opts$docker_image) && nzchar(trimws(backend_opts$docker_image))) {
      trimws(backend_opts$docker_image)
    } else {
      "ghcr.io/dkutzen22/phantom:latest"
    }
    if (isTRUE(async)) {
      return(spawn_async_install(docker_exec, c("pull", img_name), getwd(), img_name, img_name, "docker"))
    }
    rc <- suppressWarnings(system2(docker_exec, c("pull", shQuote(img_name))))
    if (!identical(as.integer(rc), 0L)) {
      stop(sprintf("Failed to pull PHANTOM Docker image '%s' (exit status %s).", img_name, rc))
    }
    return(list(
      installed = TRUE,
      install_dir = img_name,
      version = img_name,
      backend = "docker"
    ))
  }

  target_dir <- if (!is.null(install_dir) && nzchar(trimws(install_dir))) {
    trimws(install_dir)
  } else if (!identical(.Platform$OS.type, "windows")) {
    # Avoid spaces in macOS ~/Library/Application Support/... which break conda/snakemake/bioinfo tools
    file.path(Sys.getenv("HOME"), ".local", "share", "pharos", "phantom")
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

  install_script <- file.path(target_dir, "scripts", "install_phantom.sh")
  if (!identical(.Platform$OS.type, "windows") && file.exists(install_script)) {
    bash_exec <- Sys.which("bash")
    if (!nzchar(bash_exec)) bash_exec <- "/bin/bash"
    if (isTRUE(async)) {
      return(spawn_async_install(
        bash_exec,
        c(install_script, "--dir", target_dir, "--skip-download", "--skip-db-install"),
        target_dir,
        target_dir,
        ver_label,
        "local"
      ))
    }
    out <- suppressWarnings(system2(
      bash_exec,
      c(shQuote(install_script), "--dir", shQuote(target_dir), "--skip-download", "--skip-db-install"),
      stdout = TRUE,
      stderr = TRUE
    ))
    rc <- attr(out, "status")
    if (is.null(rc)) rc <- 0L
    if (!identical(as.integer(rc), 0L)) {
      tail_msg <- paste(utils::tail(out, 15), collapse = "\n")
      stop("PHANTOM setup script failed (exit status ", rc, "):\n", tail_msg)
    }
  } else {
    py_exec <- Sys.which("python3")
    if (!nzchar(py_exec)) py_exec <- Sys.which("python")
    if (nzchar(py_exec) && (file.exists(file.path(target_dir, "pyproject.toml")) || file.exists(file.path(target_dir, "setup.py")))) {
      venv_dir <- file.path(target_dir, ".venv")
      venv_rc <- suppressWarnings(system2(py_exec, c("-m", "venv", shQuote(venv_dir)), stdout = FALSE, stderr = FALSE))
      venv_pip <- if (identical(.Platform$OS.type, "windows")) {
        file.path(venv_dir, "Scripts", "pip.exe")
      } else {
        file.path(venv_dir, "bin", "pip")
      }
      if (identical(as.integer(venv_rc), 0L) && file.exists(venv_pip)) {
        suppressWarnings(system2(venv_pip, c("install", "-e", shQuote(target_dir)), stdout = FALSE, stderr = FALSE))
      } else {
        suppressWarnings(system2(py_exec, c("-m", "pip", "install", "--user", "-e", shQuote(target_dir)), stdout = FALSE, stderr = FALSE))
      }
    }
  }

  list(
    installed = TRUE,
    install_dir = target_dir,
    version = ver_label,
    backend = "local"
  )
}

#' Resolve PHANTOM Database Configuration
#'
#' @param phantom_root Optional PHANTOM repository root path.
#' @param settings_override Optional settings override list (may contain \code{database}).
#' @return Named list with \code{db_dir}, \code{db_version}, and \code{db_base_url}.
resolve_phantom_database_config <- function(phantom_root = NULL, settings_override = NULL) {
  cfg_path <- if (!is.null(phantom_root) && nzchar(trimws(phantom_root))) {
    file.path(trimws(phantom_root), "workflow", "config.yaml")
  } else {
    NULL
  }
  phantom_cfg <- tryCatch(read_phantom_config(cfg_path), error = function(e) get_default_phantom_settings())
  db_from_cfg <- if (is.list(phantom_cfg$database)) phantom_cfg$database else list()
  db_from_override <- if (is.list(settings_override) && is.list(settings_override$database)) settings_override$database else list()

  pick_db_val <- function(key, default_val) {
    val <- db_from_override[[key]]
    if (is.null(val) || !nzchar(trimws(as.character(val)[1]))) val <- db_from_cfg[[key]]
    if (is.null(val) || !nzchar(trimws(as.character(val)[1]))) val <- default_val
    trimws(as.character(val)[1])
  }

  list(
    db_dir = pick_db_val("db_dir", "workflow/databases"),
    db_version = pick_db_val("db_version", "v1.0.0"),
    db_base_url = pick_db_val("db_base_url", "https://db.kutzen.org/phantom")
  )
}

#' Build Enriched Environment for PHANTOM Subprocesses
#'
#' @param executable Optional executable path whose parent directory is prepended to PATH.
#' @return Named character vector suitable for \code{processx::process$new(env = ...)}.
build_phantom_exec_env <- function(executable = NULL) {
  exec_env <- Sys.getenv()
  exec_bin_dir <- if (!is.null(executable) && nzchar(executable)) dirname(executable) else character(0)
  extra_bins <- c(
    exec_bin_dir,
    file.path(Sys.getenv("HOME"), ".local", "bin"),
    Sys.glob(file.path(Sys.getenv("HOME"), c("miniforge3", "miniconda3", "mambaforge", "anaconda3", ".conda"), "envs", "*", "bin")),
    file.path(Sys.getenv("HOME"), c("miniforge3", "miniconda3", "mambaforge", "anaconda3"), "bin"),
    Sys.glob("/opt/homebrew/Caskroom/miniforge/base/envs/*/bin"),
    "/opt/homebrew/Caskroom/miniforge/base/bin",
    Sys.glob("/opt/homebrew/Caskroom/miniconda/base/envs/*/bin"),
    "/opt/homebrew/Caskroom/miniconda/base/bin",
    Sys.glob("/opt/anaconda3/envs/*/bin"),
    "/opt/anaconda3/bin",
    "/opt/homebrew/bin",
    "/usr/local/bin"
  )
  extra_bins <- unique(extra_bins[dir.exists(extra_bins)])
  if (length(extra_bins) > 0) {
    cur_path <- exec_env[["PATH"]]
    if (is.null(cur_path) || is.na(cur_path)) cur_path <- ""
    exec_env[["PATH"]] <- paste(c(extra_bins, cur_path), collapse = .Platform$path.sep)
  }
  exec_env[["PYTHONUNBUFFERED"]] <- "1"
  exec_env
}

#' Resolve Local PHANTOM CLI Executable or Python Fallback
#'
#' @param phantom_root Optional PHANTOM repository root path.
#' @param proc_wd Working directory used for fallback module detection.
#' @return List with \code{executable} and \code{prefix_args}.
resolve_local_phantom_cli <- function(phantom_root = NULL, proc_wd = getwd()) {
  cli_path <- Sys.which("phantom")
  home_dir <- Sys.getenv("HOME")
  conda_candidates <- c(
    file.path(home_dir, ".local", "bin", "phantom"),
    Sys.glob(file.path(home_dir, c("miniforge3", "miniconda3", "mambaforge", "anaconda3", ".conda"), "envs", c("phantom_env", "snakemake"), "bin", "phantom")),
    Sys.glob(file.path(home_dir, "opt", c("miniforge3", "miniconda3", "anaconda3"), "envs", c("phantom_env", "snakemake"), "bin", "phantom")),
    Sys.glob("/opt/homebrew/Caskroom/miniforge/base/envs/*/bin/phantom"),
    Sys.glob("/opt/homebrew/Caskroom/miniconda/base/envs/*/bin/phantom"),
    Sys.glob("/opt/miniforge3/envs/*/bin/phantom"),
    Sys.glob("/opt/miniconda3/envs/*/bin/phantom"),
    Sys.glob("/opt/anaconda3/envs/*/bin/phantom")
  )
  conda_phantom <- { hits <- conda_candidates[file.exists(conda_candidates)]; if (length(hits) > 0) hits[1] else "" }
  win_conda_phantom <- file.path(Sys.getenv("USERPROFILE"), "miniconda3", "envs", "snakemake", "Scripts", "phantom.exe")
  win_miniforge_phantom <- file.path(Sys.getenv("USERPROFILE"), "miniforge3", "envs", "snakemake", "Scripts", "phantom.exe")
  win_venv_phantom <- if (!is.null(phantom_root) && nzchar(phantom_root)) file.path(phantom_root, ".venv", "Scripts", "phantom.exe") else ""
  unix_venv_phantom <- if (!is.null(phantom_root) && nzchar(phantom_root)) file.path(phantom_root, ".venv", "bin", "phantom") else ""

  if (nzchar(cli_path)) {
    list(executable = cli_path, prefix_args = character(0))
  } else if (nzchar(conda_phantom)) {
    list(executable = conda_phantom, prefix_args = character(0))
  } else if (nzchar(win_conda_phantom) && file.exists(win_conda_phantom)) {
    list(executable = win_conda_phantom, prefix_args = character(0))
  } else if (nzchar(win_miniforge_phantom) && file.exists(win_miniforge_phantom)) {
    list(executable = win_miniforge_phantom, prefix_args = character(0))
  } else if (nzchar(win_venv_phantom) && file.exists(win_venv_phantom)) {
    list(executable = win_venv_phantom, prefix_args = character(0))
  } else if (nzchar(unix_venv_phantom) && file.exists(unix_venv_phantom)) {
    list(executable = unix_venv_phantom, prefix_args = character(0))
  } else {
    py_candidates <- c(
      if (!is.null(phantom_root) && nzchar(phantom_root)) file.path(phantom_root, ".venv", "bin", "python") else character(0),
      Sys.glob(file.path(home_dir, c("miniforge3", "miniconda3", "mambaforge", "anaconda3", ".conda"), "envs", c("phantom_env", "snakemake"), "bin", "python")),
      Sys.glob(file.path(home_dir, "opt", c("miniforge3", "miniconda3", "anaconda3"), "envs", c("phantom_env", "snakemake"), "bin", "python")),
      Sys.glob("/opt/homebrew/Caskroom/miniforge/base/envs/*/bin/python"),
      Sys.glob("/opt/homebrew/Caskroom/miniconda/base/envs/*/bin/python"),
      Sys.glob("/opt/miniforge3/envs/*/bin/python"),
      Sys.glob("/opt/miniconda3/envs/*/bin/python"),
      Sys.glob("/opt/anaconda3/envs/*/bin/python"),
      Sys.which("python3"),
      Sys.which("python")
    )
    py_hits <- py_candidates[nzchar(py_candidates) & file.exists(py_candidates)]
    executable <- if (length(py_hits) > 0) py_hits[1] else "python3"
    cli_mod <- if (file.exists(file.path(proc_wd, "UI", "cli.py"))) "UI.cli" else "phantom.UI.cli"
    list(executable = executable, prefix_args = c("-m", cli_mod))
  }
}

#' Check Whether PHANTOM Reference Databases Are Installed
#'
#' Resolves \code{db_dir} and \code{db_version} from \code{read_phantom_config()}
#' (or \code{get_default_phantom_settings()}) when omitted, and verifies that
#' \code{<db_dir>/<db_version>/\{pharokka,phold,phynteny\}} exist and are non-empty.
#'
#' @param phantom_root Optional PHANTOM repository root path.
#' @param db_dir Optional database base directory override.
#' @param db_version Optional database version subdirectory override (e.g. \code{"v1.0.0"}).
#' @return A list with \code{ready} (logical), \code{db_path} (character), and
#'   \code{missing} (character vector of missing tool database names).
#' @export
check_phantom_databases <- function(phantom_root = NULL, db_dir = NULL, db_version = NULL) {
  resolved_root <- if (!is.null(phantom_root) && nzchar(trimws(phantom_root))) {
    trimws(phantom_root)
  } else {
    det <- tryCatch(detect_phantom_installation(backend = "local"), error = function(e) NULL)
    if (!is.null(det) && !is.null(det$phantom_root) && nzchar(det$phantom_root)) det$phantom_root else NULL
  }

  db_cfg <- resolve_phantom_database_config(phantom_root = resolved_root)
  if (!is.null(db_dir) && nzchar(trimws(as.character(db_dir)[1]))) {
    db_cfg$db_dir <- trimws(as.character(db_dir)[1])
  }
  if (!is.null(db_version) && nzchar(trimws(as.character(db_version)[1]))) {
    db_cfg$db_version <- trimws(as.character(db_version)[1])
  }

  raw_dir <- db_cfg$db_dir
  is_abs <- grepl("^(/|~|[A-Za-z]:[/\\\\])", raw_dir)
  base_dir <- if (!is_abs && !is.null(resolved_root) && nzchar(resolved_root)) {
    file.path(resolved_root, raw_dir)
  } else {
    path.expand(raw_dir)
  }

  db_path <- file.path(base_dir, db_cfg$db_version)
  required_tools <- c("pharokka", "phold", "phynteny")
  is_non_empty <- vapply(required_tools, function(tool) {
    tool_dir <- file.path(db_path, tool)
    dir.exists(tool_dir) && length(list.files(tool_dir, all.files = TRUE, no.. = TRUE)) > 0L
  }, logical(1))

  missing <- required_tools[!is_non_empty]
  list(
    ready = length(missing) == 0L,
    db_path = db_path,
    missing = unname(missing)
  )
}

#' Asynchronously Download and Install PHANTOM Reference Databases
#'
#' Spawns \code{phantom db install} in a detached \code{processx} subprocess
#' with an enriched \code{PATH} so Shiny remains responsive during multi-GB
#' database downloads.
#'
#' @param phantom_root Optional PHANTOM repository root path.
#' @param log_file Optional path to write installation stdout/stderr logs.
#' @return A list handle with \code{process}, \code{pid}, \code{log_file},
#'   \code{phantom_root}, \code{started_at}, and \code{status}.
#' @export
#' Discover an Active Background PHANTOM Database Install
#'
#' @return A job list if a background database install PID is still alive, or \code{NULL}.
#' @export
discover_active_db_install <- function() {
  state_dir <- if (!identical(.Platform$OS.type, "windows")) {
    file.path(Sys.getenv("HOME"), ".local", "share", "pharos")
  } else {
    tools::R_user_dir("pharos", which = "data")
  }
  state_file <- file.path(state_dir, "db_install_state.json")
  if (!file.exists(state_file)) return(NULL)

  meta <- tryCatch(jsonlite::fromJSON(state_file), error = function(e) NULL)
  if (is.null(meta) || is.null(meta$pid) || is.na(meta$pid)) return(NULL)
  if (!isTRUE(is_pid_alive(meta$pid))) return(NULL)

  list(
    process = NULL,
    pid = as.integer(meta$pid),
    log_file = meta$log_file,
    state_file = state_file,
    phantom_root = meta$phantom_root,
    started_at = meta$started_at,
    status = "running"
  )
}

start_phantom_db_install <- function(phantom_root = NULL, log_file = NULL) {
  det <- detect_phantom_installation(phantom_root = phantom_root, backend = "local")
  if (!isTRUE(det$installed)) {
    stop(structure(
      list(message = det$reason, backend = "local"),
      class = c("phantom_not_installed", "error", "condition")
    ))
  }
  if (is.null(phantom_root) || !nzchar(trimws(phantom_root))) {
    phantom_root <- det$phantom_root
  }
  proc_wd <- if (!is.null(phantom_root) && dir.exists(phantom_root)) phantom_root else getwd()

  db_cfg <- resolve_phantom_database_config(phantom_root = phantom_root)
  cli_info <- resolve_local_phantom_cli(phantom_root = phantom_root, proc_wd = proc_wd)
  executable <- cli_info$executable
  args <- c(
    cli_info$prefix_args,
    "db", "install",
    "--db-dir", db_cfg$db_dir,
    "--db-version", db_cfg$db_version,
    "--db-base-url", db_cfg$db_base_url
  )
  exec_env <- build_phantom_exec_env(executable)

  state_dir <- if (!identical(.Platform$OS.type, "windows")) {
    file.path(Sys.getenv("HOME"), ".local", "share", "pharos")
  } else {
    tools::R_user_dir("pharos", which = "data")
  }
  if (!dir.exists(state_dir)) dir.create(state_dir, recursive = TRUE)

  if (is.null(log_file) || !nzchar(trimws(log_file))) {
    log_file <- file.path(state_dir, "phantom_db_install.log")
  }
  log_parent <- dirname(log_file)
  if (!dir.exists(log_parent)) dir.create(log_parent, recursive = TRUE)
  if (file.exists(log_file)) unlink(log_file)

  proc <- tryCatch({
    processx::process$new(
      command = executable,
      args = args,
      wd = proc_wd,
      env = exec_env,
      stdout = log_file,
      stderr = "2>&1",
      cleanup = FALSE,
      cleanup_tree = FALSE
    )
  }, error = function(e) {
    stop("Failed to start PHANTOM database installer: ", e$message)
  })

  pid_val <- tryCatch(as.integer(proc$get_pid()), error = function(e) NA_integer_)
  state_file <- file.path(state_dir, "db_install_state.json")
  started_val <- format(Sys.time(), "%Y-%m-%d %H:%M:%S")
  tryCatch(
    jsonlite::write_json(
      list(pid = pid_val, log_file = log_file, phantom_root = phantom_root, started_at = started_val),
      state_file,
      auto_unbox = TRUE
    ),
    error = function(e) NULL
  )

  list(
    process = proc,
    pid = pid_val,
    log_file = log_file,
    state_file = state_file,
    phantom_root = phantom_root,
    started_at = started_val,
    status = "running"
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
                              program = c("all", "phold_phynteny", "pharokka", "phold", "phynteny", "qc", "safety"),
                              backend = c("auto", "local", "wsl", "docker", "ssh"),
                              backend_opts = list()) {
  executor <- match.arg(executor)
  program <- match.arg(program)
  backend <- match.arg(backend)
  if (is.null(backend_opts)) backend_opts <- list()

  clean_id <- gsub("[^A-Za-z0-9_-]", "_", isolate_id)
  if (!nzchar(clean_id)) clean_id <- paste0("phage_", format(Sys.time(), "%Y%m%d_%H%M%S"))

  # 0. Verify PHANTOM is installed before creating run directories or staging files
  det <- detect_phantom_installation(phantom_root, backend = backend, backend_opts = backend_opts)
  if (!isTRUE(det$installed)) {
    stop(structure(
      list(message = det$reason, backend = det$backend),
      class = c("phantom_not_installed", "error", "condition")
    ))
  }
  resolved_backend <- if (!is.null(det$backend) && nzchar(det$backend)) det$backend else backend

  # 1. Resolve PHANTOM root directory and database config
  if (is.null(phantom_root) || !nzchar(phantom_root)) {
    phantom_root <- det$phantom_root
  }
  db_cfg <- resolve_phantom_database_config(
    phantom_root = phantom_root,
    settings_override = settings_override
  )

  # 1b. Preflight database check for local backend
  if (identical(resolved_backend, "local")) {
    db_check <- check_phantom_databases(
      phantom_root = phantom_root,
      db_dir = db_cfg$db_dir,
      db_version = db_cfg$db_version
    )
    if (!isTRUE(db_check$ready)) {
      stop(structure(
        list(
          message = sprintf(
            "PHANTOM reference databases are missing at %s (missing: %s). Run 'phantom db install' or click 'Install Reference DBs' in Pharos.",
            db_check$db_path,
            paste(db_check$missing, collapse = ", ")
          ),
          db_path = db_check$db_path,
          missing = db_check$missing
        ),
        class = c("phantom_db_missing", "error", "condition")
      ))
    }
  }

  # 2. Resolve run directory (prefer space-free path on macOS/Linux)
  if (is.null(output_root) || !nzchar(output_root)) {
    runs_candidate <- file.path(Sys.getenv("HOME"), "projects", "phage", "runs")
    if (dir.exists(runs_candidate)) {
      output_root <- runs_candidate
    } else if (!is.null(phantom_root) && nzchar(phantom_root) && !grepl("\\s", phantom_root)) {
      output_root <- file.path(phantom_root, "Output")
    } else if (!identical(.Platform$OS.type, "windows")) {
      output_root <- file.path(Sys.getenv("HOME"), ".local", "share", "pharos", "runs")
    } else {
      output_root <- file.path(tools::R_user_dir("pharos", which = "data"), "runs")
    }
  }
  run_dir <- file.path(output_root, clean_id)
  if (!dir.exists(run_dir)) dir.create(run_dir, recursive = TRUE)

  # 3. Stage FASTA cleanly into isolated run directory
  fasta_name <- paste0(clean_id, ".fasta")
  staged_fasta <- file.path(run_dir, fasta_name)
  file.copy(input_file_path, staged_fasta, overwrite = TRUE)

  # 4. Generate isolated run_config.json (paths adjusted per backend)
  config_file <- file.path(run_dir, "run_config.json")
  ssh_target <- NULL
  ssh_remote_run <- NULL

  if (identical(resolved_backend, "docker")) {
    cfg_input_dir <- "/data"
    cfg_output_dir <- "/data"
    cfg_logs_dir <- "/data/logs"
    cfg_envs_dir <- "/opt/phantom/workflow/envs"
  } else if (identical(resolved_backend, "wsl")) {
    wsl_run_dir <- win_to_wsl_path(run_dir)
    cfg_input_dir <- wsl_run_dir
    cfg_output_dir <- wsl_run_dir
    cfg_logs_dir <- paste0(wsl_run_dir, "/logs")
    cfg_envs_dir <- "~/.local/share/pharos/phantom/workflow/envs"
  } else if (identical(resolved_backend, "ssh")) {
    ssh_host <- trimws(as.character(backend_opts$ssh_host))
    ssh_target <- if (!is.null(backend_opts$ssh_user) && nzchar(trimws(backend_opts$ssh_user)) && !grepl("@", ssh_host, fixed = TRUE)) {
      paste0(trimws(backend_opts$ssh_user), "@", ssh_host)
    } else {
      ssh_host
    }
    ssh_remote_base <- if (!is.null(backend_opts$ssh_remote_dir) && nzchar(trimws(backend_opts$ssh_remote_dir))) {
      trimws(backend_opts$ssh_remote_dir)
    } else {
      "~/phantom_runs"
    }
    ssh_remote_base <- sub("/+$", "", ssh_remote_base)
    ssh_remote_run <- paste0(ssh_remote_base, "/", clean_id)
    cfg_input_dir <- ssh_remote_run
    cfg_output_dir <- ssh_remote_run
    cfg_logs_dir <- paste0(ssh_remote_run, "/logs")
    cfg_envs_dir <- "workflow/envs"
  } else {
    cfg_input_dir <- run_dir
    cfg_output_dir <- run_dir
    cfg_logs_dir <- file.path(run_dir, "logs")
    cfg_envs_dir <- if (!is.null(phantom_root) && nzchar(phantom_root)) {
      file.path(phantom_root, "workflow", "envs")
    } else {
      file.path(run_dir, "envs")
    }
  }

  run_config <- list(
    sample_ids = list(clean_id),
    directories = list(
      input_dir = cfg_input_dir,
      output_dir = cfg_output_dir,
      logs_dir = cfg_logs_dir,
      environments_dir = cfg_envs_dir
    ),
    database = db_cfg,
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

  # 5. Build backend-specific execution command
  log_file <- file.path(run_dir, "phantom_execution.log")
  prog_args <- if (program != "all" && program != "phold_phynteny") c("-p", program) else character(0)
  proc_wd <- if (!is.null(phantom_root) && dir.exists(phantom_root)) phantom_root else run_dir

  if (identical(resolved_backend, "wsl")) {
    wsl_exec <- if (!is.null(det$executable) && nzchar(det$executable)) det$executable else {
      w <- Sys.which("wsl")
      if (nzchar(w)) w else Sys.which("wsl.exe")
    }
    wsl_prefix <- if (!is.null(backend_opts$wsl_distro) && nzchar(trimws(backend_opts$wsl_distro))) {
      c("-d", trimws(backend_opts$wsl_distro))
    } else {
      character(0)
    }
    wsl_fasta <- win_to_wsl_path(staged_fasta)
    wsl_run <- win_to_wsl_path(run_dir)
    wsl_cfg <- win_to_wsl_path(config_file)
    wsl_flags <- c(
      "-i", shQuote(wsl_fasta),
      "-o", shQuote(wsl_run),
      "-c", shQuote(wsl_cfg),
      "-t", as.character(cores),
      "-d", shQuote(device),
      "-e", shQuote(executor),
      "--quiet",
      prog_args
    )
    flags_str <- paste(wsl_flags, collapse = " ")
    bash_script <- sprintf(
      "if command -v phantom >/dev/null 2>&1; then phantom %s; else python3 -m phantom.UI.cli %s; fi",
      flags_str, flags_str
    )
    executable <- wsl_exec
    args <- c(wsl_prefix, "bash", "-lc", bash_script)
    proc_wd <- run_dir
  } else if (identical(resolved_backend, "docker")) {
    docker_exec <- if (!is.null(det$executable) && nzchar(det$executable)) det$executable else Sys.which("docker")
    img_name <- if (!is.null(backend_opts$docker_image) && nzchar(trimws(backend_opts$docker_image))) {
      trimws(backend_opts$docker_image)
    } else {
      "ghcr.io/dkutzen22/phantom:latest"
    }
    host_run_dir <- normalizePath(run_dir, winslash = "/", mustWork = FALSE)
    executable <- docker_exec
    args <- c(
      "run", "--rm",
      "-v", paste0(host_run_dir, ":/data"),
      img_name,
      "phantom",
      "-i", paste0("/data/", fasta_name),
      "-o", "/data",
      "-c", "/data/run_config.json",
      "-t", as.character(cores),
      "-d", device,
      "-e", executor,
      "--quiet",
      prog_args
    )
    proc_wd <- run_dir
  } else if (identical(resolved_backend, "ssh")) {
    ssh_exec <- if (!is.null(det$executable) && nzchar(det$executable)) det$executable else Sys.which("ssh")
    scp_exec <- Sys.which("scp")
    if (!nzchar(scp_exec)) {
      stop("SCP client ('scp') was not found on PATH; cannot stage files for SSH backend.")
    }
    mk_rc <- suppressWarnings(system2(ssh_exec, c(ssh_target, shQuote(sprintf("mkdir -p %s", ssh_remote_run)))))
    if (!identical(as.integer(mk_rc), 0L)) {
      stop(sprintf("Failed to create remote run directory '%s' on '%s'.", ssh_remote_run, ssh_target))
    }
    scp_rc <- suppressWarnings(system2(scp_exec, c(staged_fasta, config_file, paste0(ssh_target, ":", ssh_remote_run, "/"))))
    if (!identical(as.integer(scp_rc), 0L)) {
      stop(sprintf("Failed to stage FASTA and config to '%s:%s/'.", ssh_target, ssh_remote_run))
    }
    prog_flag <- if (length(prog_args) > 0) paste("", paste(prog_args, collapse = " ")) else ""
    remote_cmd <- sprintf(
      "mkdir -p %s && phantom -i %s/%s -o %s -c %s/run_config.json -t %d -d %s -e %s --quiet%s",
      ssh_remote_run, ssh_remote_run, fasta_name, ssh_remote_run, ssh_remote_run,
      as.integer(cores), device, executor, prog_flag
    )
    executable <- ssh_exec
    args <- c(ssh_target, remote_cmd)
    proc_wd <- run_dir
  } else {
    # Local backend
    base_args <- c(
      "-i", staged_fasta,
      "-o", run_dir,
      "-c", config_file,
      "-t", as.character(cores),
      "-d", device,
      "-e", executor,
      "--quiet",
      prog_args
    )
    cli_info <- resolve_local_phantom_cli(phantom_root = phantom_root, proc_wd = proc_wd)
    executable <- cli_info$executable
    args <- c(cli_info$prefix_args, base_args)
  }

  # Enrich PATH for GUI-launched R/Pharos sessions (macOS Finder lacks conda/homebrew PATH)
  exec_env <- build_phantom_exec_env(executable)

  # 6. Spawn detached process so closing browser/UI does not abort long runs
  proc <- tryCatch({
    processx::process$new(
      command = executable,
      args = args,
      wd = proc_wd,
      env = exec_env,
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
    backend = resolved_backend,
    ssh_target = ssh_target,
    ssh_remote_run = ssh_remote_run,
    ssh_synced = FALSE,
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
    backend = job_handle$backend,
    ssh_target = job_handle$ssh_target,
    ssh_remote_run = job_handle$ssh_remote_run,
    ssh_synced = isTRUE(job_handle$ssh_synced),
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
    det <- tryCatch(detect_phantom_installation(backend = "local"), error = function(e) list(installed = FALSE))
    if (isTRUE(det$installed) && !is.null(det$phantom_root) && nzchar(det$phantom_root)) {
      phantom_root <- det$phantom_root
    } else {
      cands <- c(file.path(getwd(), "phantom"), file.path(dirname(getwd()), "phantom"))
      for (c_dir in cands) {
        if (dir.exists(c_dir) && (file.exists(file.path(c_dir, "workflow", "Snakefile")) || dir.exists(file.path(c_dir, "phantom")))) {
          phantom_root <- normalizePath(c_dir, mustWork = FALSE)
          break
        }
      }
    }
  }

  search_roots <- c(
    file.path(Sys.getenv("HOME"), "projects", "phage", "runs"),
    if (!is.null(phantom_root) && nzchar(phantom_root)) file.path(phantom_root, "Output") else character(0),
    if (!identical(.Platform$OS.type, "windows")) file.path(Sys.getenv("HOME"), ".local", "share", "pharos", "runs") else character(0),
    file.path(tools::R_user_dir("pharos", which = "data"), "runs")
  )
  search_roots <- unique(normalizePath(search_roots[dir.exists(search_roots)], mustWork = FALSE))
  if (length(search_roots) == 0) return(list())

  meta_files <- unique(unlist(lapply(search_roots, function(sr) {
    list.files(sr, pattern = "^pharos_job\\.json$", full.names = TRUE, recursive = TRUE)
  })))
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
      backend = m$backend,
      ssh_target = m$ssh_target,
      ssh_remote_run = m$ssh_remote_run,
      ssh_synced = isTRUE(m$ssh_synced),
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
        m_data <- tryCatch(jsonlite::fromJSON(manifest_f, simplifyVector = TRUE), error = function(e) NULL)
        m_status <- if (is.list(m_data) && !is.null(m_data$pipeline_status)) tolower(as.character(m_data$pipeline_status[1])) else "completed"
        exit_status <- if (identical(m_status, "failed")) 1L else 0L
      } else {
        # Without pharos_manifest.json, only mark completed if logs show clean Snakemake completion without errors
        exec_log <- if (!is.null(job_handle$log_file) && file.exists(job_handle$log_file)) {
          job_handle$log_file
        } else {
          file.path(job_handle$run_dir, "phantom_execution.log")
        }
        log_lines <- if (file.exists(exec_log)) {
          tryCatch(readLines(exec_log, warn = FALSE), error = function(e) character(0))
        } else {
          character(0)
        }
        has_error <- any(grepl("WorkflowError|Exiting because a job execution failed|\\[ERROR\\]", log_lines))
        has_done <- any(grepl("\\(100%\\) done|Nothing to be done", log_lines))
        exit_status <- if (!has_error && has_done) 0L else 1L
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

  if (identical(status, "completed") && identical(job_handle$backend, "ssh") &&
      !isTRUE(job_handle$ssh_synced) &&
      !is.null(job_handle$ssh_target) && !is.null(job_handle$ssh_remote_run)) {
    scp_exec <- Sys.which("scp")
    if (nzchar(scp_exec)) {
      remote_src <- paste0(job_handle$ssh_target, ":", job_handle$ssh_remote_run, "/.")
      scp_rc <- suppressWarnings(system2(scp_exec, c("-r", remote_src, job_handle$run_dir), stdout = FALSE, stderr = FALSE))
      if (identical(as.integer(scp_rc), 0L)) {
        job_handle$ssh_synced <- TRUE
      }
    }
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
  out <- utils::tail(lines, tail_len)

  # When a job fails, also surface the tail of the most recent tool/rule log
  # under <run_dir>/logs/ so users see the underlying error in Pharos without opening Terminal.
  if (identical(job_handle$status, "failed") && !is.null(job_handle$run_dir) && dir.exists(job_handle$run_dir)) {
    logs_dir <- file.path(job_handle$run_dir, "logs")
    if (dir.exists(logs_dir)) {
      rule_logs <- list.files(logs_dir, pattern = "\\.log$", recursive = TRUE, full.names = TRUE)
      rule_logs <- rule_logs[!grepl("phantom_run", rule_logs, fixed = TRUE)]
      if (length(rule_logs) > 0) {
        info <- file.info(rule_logs)
        non_empty <- rule_logs[!is.na(info$size) & info$size > 0]
        if (length(non_empty) > 0) {
          latest_log <- non_empty[which.max(info[non_empty, "mtime"])]
          tool_lines <- tryCatch(readLines(latest_log, warn = FALSE), error = function(e) character(0))
          if (length(tool_lines) > 0) {
            out <- c(
              out,
              "",
              sprintf("--- Tool Log (%s) ---", basename(latest_log)),
              utils::tail(tool_lines, min(length(tool_lines), 25L))
            )
          }
        }
      }
    }
  }

  gsub("\033\\[[0-9;]*[A-Za-z]", "", out)
}

#' Summarize a Failed PHANTOM Job in Human-Readable Form
#'
#' @param job_handle Job handle list.
#' @return A list with \code{failed_step}, \code{root_cause}, \code{tool_log_file},
#'   and \code{has_partial_pharokka}.
#' @export
summarize_phantom_failure <- function(job_handle) {
  out <- list(
    failed_step = "Pipeline",
    root_cause = "Execution exited with an error. Expand the technical trace below for details.",
    tool_log_file = NULL,
    has_partial_pharokka = FALSE
  )
  if (is.null(job_handle)) return(out)

  target_dir <- if (!is.null(job_handle$output_dir) && dir.exists(job_handle$output_dir)) {
    job_handle$output_dir
  } else {
    job_handle$run_dir
  }
  if (!is.null(target_dir) && dir.exists(target_dir)) {
    pharokka_hits <- list.files(
      target_dir,
      pattern = "(pharokka_cds_final_merged_output\\.tsv|pharokka\\.gbk)$",
      recursive = TRUE,
      full.names = TRUE
    )
    out$has_partial_pharokka <- length(pharokka_hits) > 0L
  }

  latest_log <- NULL
  if (!is.null(job_handle$run_dir) && dir.exists(file.path(job_handle$run_dir, "logs"))) {
    rule_logs <- list.files(file.path(job_handle$run_dir, "logs"), pattern = "\\.log$", recursive = TRUE, full.names = TRUE)
    rule_logs <- rule_logs[!grepl("phantom_run", rule_logs, fixed = TRUE)]
    if (length(rule_logs) > 0) {
      info <- file.info(rule_logs)
      non_empty <- rule_logs[!is.na(info$size) & info$size > 0]
      if (length(non_empty) > 0) {
        latest_log <- non_empty[which.max(info[non_empty, "mtime"])]
        out$tool_log_file <- latest_log
        step_dir <- basename(dirname(latest_log))
        if (nzchar(step_dir) && step_dir != "logs") {
          out$failed_step <- tools::toTitleCase(gsub("_", " ", step_dir))
        }
      }
    }
  }

  # Fallback step from current_stage if no tool log was identified
  if (identical(out$failed_step, "Pipeline") && !is.null(job_handle$current_stage) && nzchar(job_handle$current_stage)) {
    st_clean <- trimws(sub("\\(.*\\)$", "", job_handle$current_stage))
    if (nzchar(st_clean) && !(st_clean %in% c("Initializing", "Re-attached"))) {
      out$failed_step <- tools::toTitleCase(gsub("_", " ", st_clean))
    }
  }

  # Extract concise root-cause line from tool log first, then main execution log
  candidate_lines <- character(0)
  if (!is.null(latest_log) && file.exists(latest_log)) {
    candidate_lines <- c(candidate_lines, tryCatch(readLines(latest_log, warn = FALSE), error = function(e) character(0)))
  }
  if (!is.null(job_handle$log_file) && file.exists(job_handle$log_file)) {
    candidate_lines <- c(candidate_lines, tryCatch(readLines(job_handle$log_file, warn = FALSE), error = function(e) character(0)))
  }
  candidate_lines <- trimws(gsub("\033\\[[0-9;]*[A-Za-z]", "", candidate_lines))
  candidate_lines <- candidate_lines[nzchar(candidate_lines)]

  if (length(candidate_lines) > 0) {
    err_pats <- "^([A-Za-z0-9_]*Error:|MissingRuleException:|WorkflowError:|\\[ERROR\\]|ERROR:)"
    err_hits <- candidate_lines[grepl(err_pats, candidate_lines)]
    if (length(err_hits) > 0) {
      out$root_cause <- err_hits[1]
    } else {
      out$root_cause <- utils::tail(candidate_lines, 1)
    }
  }

  out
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
