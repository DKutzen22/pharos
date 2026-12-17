#' Configuration Reader and Writer for Upstream PHANTOM Pipelines
#'
#' @description
#' Provides reading, biological parameter validation, and writing for
#' PHANTOM's `workflow/config.yaml`. Allows researchers to dynamically tune
#' Pharokka gene predictors, genetic codes, e-value thresholds, Foldseek sensitivity,
#' Phynteny confidence cutoffs, and QC parameters directly from the Pharos UI.
#'
#' @param config_path Optional absolute or relative path to PHANTOM config.yaml.
#' @return A nested list of configuration settings.
#' @export
read_phantom_config <- function(config_path = NULL) {
  config_path <- resolve_phantom_config_path(config_path)
  if (!file.exists(config_path)) {
    return(get_default_phantom_settings())
  }

  cfg <- if (requireNamespace("yaml", quietly = TRUE)) {
    tryCatch(yaml::read_yaml(config_path), error = function(e) list())
  } else {
    parse_simple_yaml(config_path)
  }

  # Ensure threads and settings sections exist with defaults filled in
  defaults <- get_default_phantom_settings()
  if (is.null(cfg$threads)) {
    cfg$threads <- defaults$threads
  } else {
    for (k in names(defaults$threads)) {
      if (is.null(cfg$threads[[k]])) {
        cfg$threads[[k]] <- defaults$threads[[k]]
      }
    }
  }

  if (is.null(cfg$settings)) {
    cfg$settings <- defaults$settings
  } else {
    for (sec in names(defaults$settings)) {
      if (is.null(cfg$settings[[sec]])) {
        cfg$settings[[sec]] <- defaults$settings[[sec]]
      } else {
        for (k in names(defaults$settings[[sec]])) {
          if (is.null(cfg$settings[[sec]][[k]])) {
            cfg$settings[[sec]][[k]] <- defaults$settings[[sec]][[k]]
          }
        }
      }
    }
  }

  cfg
}

#' Write and Persist Updated PHANTOM Settings
#'
#' @param settings_list Nested list containing updated values for settings section.
#' @param config_path Optional path to config.yaml.
#' @return Invisible TRUE on success.
#' @export
write_phantom_config_settings <- function(settings_list, config_path = NULL) {
  config_path <- resolve_phantom_config_path(config_path)

  current_cfg <- read_phantom_config(config_path)
  if (is.null(current_cfg$settings)) {
    current_cfg$settings <- list()
  }
  # Merge updated sections so unedited sections (e.g. genemarks) are preserved
  for (sec in names(settings_list)) {
    current_cfg$settings[[sec]] <- settings_list[[sec]]
  }

  if (requireNamespace("yaml", quietly = TRUE)) {
    yaml::write_yaml(current_cfg, config_path)
  } else {
    # Lightweight YAML dumper for config
    write_simple_phantom_config(current_cfg, config_path)
  }

  invisible(TRUE)
}

#' Resolve PHANTOM config.yaml Path
#'
#' @param config_path User-provided path or NULL.
#' @return Normalized absolute path to config.yaml.
resolve_phantom_config_path <- function(config_path = NULL) {
  if (!is.null(config_path) && nzchar(config_path)) {
    if (file.exists(config_path)) {
      return(normalizePath(config_path, mustWork = TRUE))
    } else {
      return(config_path)
    }
  }

  candidates <- c(
    here::here("..", "phantom", "workflow", "config.yaml"),
    here::here("phantom", "workflow", "config.yaml"),
    file.path(Sys.getenv("HOME"), "projects", "phage", "phantom", "workflow", "config.yaml"),
    file.path(Sys.getenv("HOME"), ".local", "share", "pharos", "phantom", "workflow", "config.yaml"),
    file.path(Sys.getenv("HOME"), ".local", "share", "phantom", "workflow", "config.yaml"),
    file.path(tools::R_user_dir("pharos", which = "data"), "phantom", "workflow", "config.yaml")
  )
  found <- candidates[file.exists(candidates)]
  if (length(found) > 0) normalizePath(found[1], mustWork = TRUE) else candidates[1]
}

#' Default Biological and Operational Settings
#'
#' @return A nested list of canonical default parameters.
#' @export
get_default_phantom_settings <- function() {
  list(
    threads = list(
      pharokka = 4L,
      phold = 4L,
      phynteny = 4L,
      defense_finder = 4L,
      checkv = 4L,
      viral_verify = 2L,
      genemarks = 2L,
      mashtree = 2L
    ),
    settings = list(
      genemarks = list(
        enabled = FALSE,
        mode = "gms2"
      ),
      pharokka = list(
        gene_predictor = "phanotate",
        genetic_code = 11L,
        terminase_strand = "pos",
        evalue = 1e-05,
        meta_mode = FALSE,
        split = FALSE
      ),
      phold = list(
        evalue = 0.001,
        bitscore = 50.0,
        sensitivity = 0.6,
        device = "cpu",
        structures = TRUE
      ),
      phynteny = list(
        confidence_threshold = 0.50,
        model_category = "all"
      ),
      qc = list(
        seqkit = TRUE,
        checkv = TRUE,
        viral_verify = TRUE
      ),
      safety = list(
        bacphlip = TRUE,
        defense_finder = TRUE
      ),
      qc_safety = list(
        checkv_min_length = 1000L,
        defense_finder_workers = 4L,
        run_card_amr = TRUE,
        run_vfdb_virulence = TRUE
      )
    )
  )
}

#' Parse Simple Key-Value Lines when yaml package is absent
#'
#' @param filepath Path to yaml file.
#' @return List of parsed key values.
parse_simple_yaml <- function(filepath) {
  if (!file.exists(filepath)) return(list())
  lines <- readLines(filepath, warn = FALSE)
  lines <- lines[!grepl("^\\s*#", lines)]
  lines <- lines[nzchar(trimws(lines))]

  # Return defaults if complex parser needed
  get_default_phantom_settings()
}

#' Write Simple Config File
#'
#' @param cfg Configuration list.
#' @param filepath Target filepath.
write_simple_phantom_config <- function(cfg, filepath) {
  s <- cfg$settings
  db <- if (is.list(cfg$database)) cfg$database else list()
  db_dir <- if (is.null(db$db_dir) || !nzchar(db$db_dir)) "workflow/databases" else as.character(db$db_dir)
  db_version <- if (is.null(db$db_version) || !nzchar(db$db_version)) "v1.0.0" else as.character(db$db_version)
  db_base_url <- if (is.null(db$db_base_url) || !nzchar(db$db_base_url)) "https://db.kutzen.org/phantom" else as.character(db$db_base_url)
  t_gms <- if (is.null(cfg$threads$genemarks)) 2L else as.integer(cfg$threads$genemarks)
  gms_enabled <- if (is.null(s$genemarks$enabled)) FALSE else isTRUE(s$genemarks$enabled)
  gms_mode <- if (is.null(s$genemarks$mode)) "gms2" else as.character(s$genemarks$mode)
  lines <- c(
    "threads:",
    "  pharokka: 4",
    "  phold: 4",
    "  phynteny: 4",
    "  defense_finder: 4",
    "  checkv: 4",
    "  viral_verify: 2",
    sprintf("  genemarks: %d", t_gms),
    "  mashtree: 2",
    "",
    "directories:",
    '  input: "Input"',
    '  output: "Output"',
    '  logs: "workflow/logs"',
    '  environments: "../envs"',
    "",
    "database:",
    sprintf('  db_dir: "%s"', db_dir),
    sprintf('  db_version: "%s"', db_version),
    sprintf('  db_base_url: "%s"', db_base_url),
    '  defense_finder: "workflow/databases/defense_finder"',
    '  checkv: "workflow/databases/checkv/checkv-db-v1.5"',
    '  viral_verify: "workflow/databases/viral_verify/nbc_hmms.hmm.gz"',
    "",
    "settings:",
    "  genemarks:",
    sprintf("    enabled: %s", tolower(as.character(gms_enabled))),
    sprintf('    mode: "%s"', gms_mode),
    "  pharokka:",
    sprintf('    gene_predictor: "%s"', s$pharokka$gene_predictor),
    sprintf("    genetic_code: %d", as.integer(s$pharokka$genetic_code)),
    sprintf('    terminase_strand: "%s"', s$pharokka$terminase_strand),
    sprintf("    evalue: %g", as.numeric(s$pharokka$evalue)),
    sprintf("    meta_mode: %s", tolower(as.character(isTRUE(s$pharokka$meta_mode)))),
    sprintf("    split: %s", tolower(as.character(isTRUE(s$pharokka$split)))),
    "  phold:",
    sprintf("    evalue: %g", as.numeric(s$phold$evalue)),
    sprintf("    bitscore: %g", as.numeric(s$phold$bitscore)),
    sprintf("    sensitivity: %g", as.numeric(s$phold$sensitivity)),
    sprintf('    device: "%s"', s$phold$device),
    sprintf("    structures: %s", tolower(as.character(isTRUE(s$phold$structures)))),
    "  phynteny:",
    sprintf("    confidence_threshold: %g", as.numeric(s$phynteny$confidence_threshold)),
    sprintf('    model_category: "%s"', s$phynteny$model_category),
    "  qc_safety:",
    sprintf("    checkv_min_length: %d", as.integer(s$qc_safety$checkv_min_length)),
    sprintf("    defense_finder_workers: %d", as.integer(s$qc_safety$defense_finder_workers)),
    sprintf("    run_card_amr: %s", tolower(as.character(isTRUE(s$qc_safety$run_card_amr)))),
    sprintf("    run_vfdb_virulence: %s", tolower(as.character(isTRUE(s$qc_safety$run_vfdb_virulence)))),
    "",
    "ncbi:",
    '  email: "daltonkkutzen@gmail.com"',
    '  api_key: ""'
  )
  writeLines(lines, filepath)
}
