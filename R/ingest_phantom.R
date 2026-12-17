#' Ingestion and Dictionary Column Resolver for PHANTOM Snakemake Outputs
#'
#' @description
#' Provides robust parsing and schema drift protection for upstream tools
#' (Pharokka, Phold, Phynteny, Safety screenings).
#'
#' @param df Raw data.frame from tool output.
#' @param tool Tool identifier ('pharokka', 'phold', 'phynteny', or 'safety').
#' @return A data.frame with standardized column names.
#' @export
.normalize_phrog_id <- function(vals) {
  if (is.null(vals) || length(vals) == 0) return(character(0))
  v <- trimws(as.character(vals))
  is_missing <- is.na(v) | v %in% c("No_PHROG", "None", "none", "NA", "-", "")
  ifelse(is_missing, NA_character_, sub("^phrog_", "", v, ignore.case = TRUE))
}

.pack_tool_metrics <- function(df, field_map, prefix = NULL) {
  n <- nrow(df)
  if (n == 0) return(list(notes = character(0), metrics_json = character(0)))
  is_ok <- function(x) {
    !is.na(x) && nzchar(trimws(as.character(x))) && !(trimws(as.character(x)) %in% c("NA", "None", "none", "No_PHROG"))
  }
  notes_out <- character(n)
  json_out <- character(n)
  present_fields <- field_map[vapply(field_map, function(col) col %in% colnames(df), logical(1))]

  for (i in seq_len(n)) {
    parts <- character(0)
    m_list <- list()
    for (label in names(present_fields)) {
      col <- present_fields[[label]]
      val <- df[[col]][i]
      if (is_ok(val)) {
        v_chr <- trimws(as.character(val))
        parts <- c(parts, paste0(label, ": ", v_chr))
        m_list[[col]] <- v_chr
      }
    }
    notes_out[i] <- if (length(parts) > 0) {
      if (!is.null(prefix) && nzchar(prefix)) paste0("[", prefix, "] ", paste(parts, collapse = " | ")) else paste(parts, collapse = " | ")
    } else {
      NA_character_
    }
    json_out[i] <- if (length(m_list) > 0) {
      as.character(jsonlite::toJSON(m_list, auto_unbox = TRUE))
    } else {
      NA_character_
    }
  }
  list(notes = notes_out, metrics_json = json_out)
}

resolve_tool_columns <- function(df, tool = c("pharokka", "phold", "phynteny", "safety")) {
  tool <- match.arg(tool)
  if (nrow(df) == 0) return(df)

  aliases <- list(
    pharokka = list(
      locus_tag = c("gene", "locus_tag", "gene_id", "ID", "cds_id"),
      start_pos = c("start", "start_pos", "begin"),
      end_pos = c("stop", "end", "end_pos"),
      strand = c("strand", "frame", "orientation"),
      product = c("annot", "product", "annotation", "function"),
      phrog_id = c("phrog", "phrog_id", "PHROG"),
      phrog_category = c("category", "phrog_category", "functional_category"),
      evalue = c("mmseqs_eVal", "mmseqs_eval", "pyhmmer_evalue", "evalue", "eval", "phrog_evalue"),
      bitscore = c("mmseqs_alnScore", "pyhmmer_bitscore", "bitscore", "alnScore", "phrog_bitscore"),
      pident = c("mmseqs_seqIdentity", "mmseqs_pident", "pident", "identity"),
      qcov = c("mmseqs_qcov", "mmseqs_qCov", "qcov"),
      tcov = c("mmseqs_tcov", "mmseqs_tCov", "tcov"),
      method = c("Method", "method", "annotation_method"),
      top_hit = c("top_hit", "mmseqs_top_hit")
    ),
    phold = list(
      locus_tag = c("cds_id", "locus_tag", "ID"),
      product = c("phold_product", "product"),
      phrog_id = c("phold_phrog", "phrog", "phrog_id"),
      phrog_category = c("phold_category", "category"),
      evalue = c("evalue", "foldseek_evalue"),
      bitscore = c("bitscore", "foldseek_bitscore"),
      tophit_protein = c("tophit_protein", "target", "foldseek_target", "hit_accession"),
      annotation_source = c("annotation_source", "annotation_method"),
      annotation_confidence = c("annotation_confidence", "confidence"),
      fident = c("fident", "pident", "identity"),
      qcov = c("qcov", "foldseek_qcov"),
      tcov = c("tcov", "foldseek_tcov"),
      alntmscore = c("alntmscore", "tmscore"),
      lddt = c("lddt"),
      prostt5_confidence = c("prostt5_confidence", "plddt")
    ),
    phynteny = list(
      locus_tag = c("locus_tag", "cds_id", "gene_id", "ID"),
      start_pos = c("start", "start_pos", "begin"),
      end_pos = c("end", "stop", "end_pos"),
      strand = c("strand", "frame", "orientation"),
      phrog_id = c("phrog_id", "phrog", "PHROG"),
      phrog_category = c("phrog_category", "category"),
      phynteny_category = c("phynteny_category", "phynteny_cat", "predicted_category"),
      confidence_score = c("phynteny_confidence", "confidence", "probability", "phynteny_score"),
      phynteny_score = c("phynteny_score", "score"),
      product = c("phynteny_product", "product")
    ),
    safety = list(
      flag_type = c("flag_type", "type", "category", "risk_class"),
      severity = c("severity", "level", "risk_level"),
      gene_name = c("gene_name", "gene", "locus_tag", "hit_id"),
      database_source = c("database", "db", "source", "database_source"),
      hit_accession = c("accession", "hit_id", "target_id"),
      identity_pct = c("identity", "identity_pct", "pident"),
      coverage_pct = c("coverage", "coverage_pct", "qcov"),
      evalue = c("evalue", "e_value", "hit_i_eval")
    )
  )

  tool_map <- aliases[[tool]]
  for (std_col in names(tool_map)) {
    candidates <- tool_map[[std_col]]
    found <- intersect(candidates, colnames(df))
    if (length(found) > 0 && !(std_col %in% colnames(df))) {
      colnames(df)[colnames(df) == found[1]] <- std_col
    }
  }

  df
}

#' Helper to parse locus_tag to protein_id mapping from Phynteny GenBank file
#'
#' @param gbk_path Path to phynteny.gbk file.
#' @return Named character vector where names are protein_ids (e.g. "609_0") and values are locus_tags.
parse_phynteny_gbk_map <- function(gbk_path) {
  if (is.null(gbk_path) || !file.exists(gbk_path)) return(character(0))
  lines <- readLines(gbk_path, warn = FALSE)
  if (length(lines) == 0) return(character(0))

  locus_tags <- character(0)
  protein_ids <- character(0)
  cur_locus <- NA_character_
  cur_protein <- NA_character_
  in_cds <- FALSE

  for (line in lines) {
    if (grepl("^\\s*CDS\\s+", line)) {
      if (in_cds && !is.na(cur_locus)) {
        locus_tags <- c(locus_tags, cur_locus)
        protein_ids <- c(protein_ids, if (!is.na(cur_protein)) cur_protein else cur_locus)
      }
      in_cds <- TRUE
      cur_locus <- NA_character_
      cur_protein <- NA_character_
    } else if (in_cds && (grepl("^ORIGIN", line) || grepl("^\\s{0,4}[A-Za-z]", line))) {
      if (!is.na(cur_locus)) {
        locus_tags <- c(locus_tags, cur_locus)
        protein_ids <- c(protein_ids, if (!is.na(cur_protein)) cur_protein else cur_locus)
      }
      in_cds <- FALSE
      cur_locus <- NA_character_
      cur_protein <- NA_character_
    } else if (in_cds) {
      if (grepl("/locus_tag=", line)) {
        cur_locus <- sub('.*?/locus_tag="([^"]+)".*', "\\1", line)
      }
      if (grepl("/protein_id=", line)) {
        cur_protein <- sub('.*?/protein_id="([^"]+)".*', "\\1", line)
      }
    }
  }

  if (in_cds && !is.na(cur_locus)) {
    locus_tags <- c(locus_tags, cur_locus)
    protein_ids <- c(protein_ids, if (!is.na(cur_protein)) cur_protein else cur_locus)
  }

  if (length(protein_ids) > 0) {
    names(locus_tags) <- protein_ids
  }
  locus_tags
}

#' Parse Simple FASTA File to Named Vector
#'
#' @param filepath Path to FASTA file.
#' @return Named character vector of sequences with header IDs as names.
parse_simple_fasta <- function(filepath) {
  if (!file.exists(filepath)) return(character(0))
  lines <- readLines(filepath, warn = FALSE)
  hdr_idx <- which(grepl("^>", lines))
  if (length(hdr_idx) == 0) return(character(0))

  headers <- sub("^>([A-Za-z0-9_.-]+).*", "\\1", lines[hdr_idx])
  seqs <- character(length(hdr_idx))
  for (i in seq_along(hdr_idx)) {
    s_start <- hdr_idx[i] + 1
    s_end <- if (i < length(hdr_idx)) hdr_idx[i + 1] - 1 else length(lines)
    if (s_end >= s_start) {
      seqs[i] <- paste(trimws(lines[s_start:s_end]), collapse = "")
    }
  }
  names(seqs) <- headers
  seqs
}

#' Infer Phage Genome Topology from CheckV and Pharokka Outputs
#'
#' @description
#' Determines whether a PHANTOM isolate genome is `"circular"`, `"linear"`, or
#' `"unknown"` by inspecting CheckV terminal repeat / topology fields
#' (`quality_summary.tsv`, `completeness.tsv`, `complete_genomes.tsv`) and
#' `pharokka.gbk` `LOCUS` lines.
#'
#' @param iso_dir Path to the PHANTOM isolate directory.
#' @param q_row Optional 1-row data.frame from CheckV `quality_summary.tsv`.
#' @param c_row Optional 1-row data.frame from CheckV `completeness.tsv` or `complete_genomes.tsv`.
#' @return Character scalar: `"circular"`, `"linear"`, or `"unknown"`.
infer_phantom_topology <- function(iso_dir, q_row = NULL, c_row = NULL) {
  topo_cols <- c("completeness_method", "prediction_type", "termini", "topology")
  checkv_pattern <- "\\b(DTR|ITR|circular)\\b"

  has_circular_checkv <- function(row_df) {
    if (is.null(row_df) || !is.data.frame(row_df) || nrow(row_df) == 0) {
      return(FALSE)
    }
    cols <- intersect(topo_cols, colnames(row_df))
    for (col in cols) {
      val <- as.character(row_df[[col]][1])
      if (!is.na(val) && nzchar(trimws(val)) &&
          grepl(checkv_pattern, val, ignore.case = TRUE, perl = TRUE)) {
        return(TRUE)
      }
    }
    FALSE
  }

  has_linear_checkv <- function(row_df) {
    if (is.null(row_df) || !is.data.frame(row_df) || nrow(row_df) == 0) {
      return(FALSE)
    }
    if ("topology" %in% colnames(row_df)) {
      val <- as.character(row_df[["topology"]][1])
      if (!is.na(val) && tolower(trimws(val)) == "linear") {
        return(TRUE)
      }
    }
    FALSE
  }

  if (has_circular_checkv(q_row) || has_circular_checkv(c_row)) {
    return("circular")
  }

  has_dir <- !is.null(iso_dir) && length(iso_dir) == 1 && !is.na(iso_dir) &&
    nzchar(iso_dir) && dir.exists(iso_dir)

  cg_row <- NULL
  gbk_tokens <- character(0)

  if (has_dir) {
    cg_file <- file.path(iso_dir, "checkv", "complete_genomes.tsv")
    if (!file.exists(cg_file)) {
      cg_candidates <- list.files(iso_dir, pattern = "^complete_genomes\\.tsv$", full.names = TRUE, recursive = TRUE)
      if (length(cg_candidates) > 0) cg_file <- cg_candidates[1]
    }
    if (file.exists(cg_file)) {
      raw_cg <- tryCatch(utils::read.delim(cg_file, stringsAsFactors = FALSE), error = function(e) NULL)
      if (!is.null(raw_cg) && nrow(raw_cg) > 0) {
        cg_row <- raw_cg[1, , drop = FALSE]
        if (!is.null(q_row) && "contig_id" %in% colnames(q_row) && "contig_id" %in% colnames(raw_cg)) {
          idx <- which(as.character(raw_cg$contig_id) == as.character(q_row$contig_id[1]))
          if (length(idx) > 0) cg_row <- raw_cg[idx[1], , drop = FALSE]
        }
        if (has_circular_checkv(cg_row)) {
          return("circular")
        }
      }
    }

    gbk_file <- file.path(iso_dir, "pharokka", "pharokka.gbk")
    if (!file.exists(gbk_file)) {
      gbk_candidates <- list.files(iso_dir, pattern = "^pharokka\\.gbk$", full.names = TRUE, recursive = TRUE)
      if (length(gbk_candidates) > 0) gbk_file <- gbk_candidates[1]
    }
    if (file.exists(gbk_file)) {
      lines <- tryCatch(readLines(gbk_file, warn = FALSE), error = function(e) character(0))
      locus_lines <- grep("^LOCUS\\b", lines, value = TRUE)
      if (length(locus_lines) > 0) {
        gbk_tokens <- unlist(strsplit(trimws(locus_lines), "\\s+"))
        if (any(tolower(gbk_tokens) == "circular")) {
          return("circular")
        }
      }
    }
  }

  if (has_linear_checkv(q_row) || has_linear_checkv(c_row) || has_linear_checkv(cg_row)) {
    return("linear")
  }
  if (any(tolower(gbk_tokens) == "linear")) {
    return("linear")
  }

  "unknown"
}

#' Ingest PHANTOM Pipeline Run Directory
#'
#' @description
#' Reads PHANTOM Snakemake output directories (supporting either a single-isolate
#' folder or a parent batch folder containing multiple isolates). Parses
#' Pharokka merged CDS annotations, Phold structural predictions, Phynteny
#' syntenic functional categories, CheckV quality summary metrics, DefenseFinder
#' systems, and CARD/VFDB safety screening flags.
#'
#' @param run_dir Relative or absolute path to PHANTOM run directory.
#' @return A list containing parsed data frames ready for db_insert_phage_transaction.
#' @export
ingest_phantom_dir <- function(run_dir) {
  run_dir <- path.expand(run_dir)
  stopifnot(dir.exists(run_dir))

  # Determine if run_dir is an isolate dir or a parent directory with multiple isolates
  .is_isolate_dir <- function(d) {
    bn <- basename(d)
    if (bn %in% c("logs", "Input", "databases") || startsWith(bn, ".")) {
      return(FALSE)
    }
    if (file.exists(file.path(d, "pharos_manifest.json"))) {
      return(TRUE)
    }
    pk_dir <- file.path(d, "pharokka")
    if (dir.exists(pk_dir) && (
      file.exists(file.path(pk_dir, "pharokka_cds_final_merged_output.tsv")) ||
        file.exists(file.path(pk_dir, "pharokka.gbk")) ||
        length(list.files(pk_dir, pattern = "\\.(tsv|gbk)$")) > 0
    )) {
      return(TRUE)
    }
    df_dir <- file.path(d, "defense_finder")
    if (dir.exists(df_dir) && length(list.files(df_dir, pattern = "\\.tsv$")) > 0) {
      return(TRUE)
    }
    length(list.files(d, pattern = "pharokka.*\\.(tsv|gbk)$")) > 0
  }

  isolate_dirs <- if (.is_isolate_dir(run_dir)) {
    run_dir
  } else {
    subdirs <- list.dirs(run_dir, full.names = TRUE, recursive = FALSE)
    has_sub <- vapply(subdirs, .is_isolate_dir, logical(1))
    subdirs[has_sub]
  }

  if (length(isolate_dirs) == 0) {
    # Check for flat files in run_dir
    isolate_dirs <- run_dir
  }

  run_id <- paste0("run_", basename(run_dir), "_", format(Sys.time(), "%Y%m%d_%H%M%S"))
  run_df <- data.frame(
    run_id = run_id,
    run_name = basename(run_dir),
    pipeline_version = "1.0.0",
    snakemake_dir = normalizePath(run_dir, mustWork = FALSE),
    pharokka_version = "1.7.0",
    phold_version = "0.2.0",
    phynteny_version = "0.1.0",
    safety_db_version = "2026.11",
    notes = paste("Ingested from PHANTOM Snakemake directory:", run_dir),
    stringsAsFactors = FALSE
  )

  all_phages <- list()
  all_features <- list()
  all_annotations <- list()
  all_safety <- list()
  all_gc <- list()
  all_gene_predictions <- list()
  all_cds_evidence <- list()

  for (iso_dir in isolate_dirs) {
    iso_name <- basename(iso_dir)

    # 1. Genome metadata & sequence
    nt_seq <- ""
    length_bp <- 50000L
    gc_content <- 0.50
    organism <- paste("Phage isolate", iso_name)
    parsed_gbk <- NULL

    # Read pharos_manifest.json when present for deterministic artifact resolution
    manifest_file <- file.path(iso_dir, "pharos_manifest.json")
    manifest_arts <- list()
    if (file.exists(manifest_file)) {
      m_json <- tryCatch(jsonlite::fromJSON(manifest_file, simplifyVector = TRUE), error = function(e) NULL)
      if (is.list(m_json) && is.list(m_json$artifacts)) {
        manifest_arts <- m_json$artifacts
      }
    }

    # Check for pharokka.gbk first
    gbk_file <- file.path(iso_dir, "pharokka", "pharokka.gbk")
    if (file.exists(gbk_file)) {
      parsed_gbk <- tryCatch(parse_genbank_record(gbk_file, source_type = "phantom"), error = function(e) NULL)
      if (!is.null(parsed_gbk)) {
        length_bp <- parsed_gbk$phage$length_bp[1]
        gc_content <- parsed_gbk$phage$gc_content[1]
        if ("genome_seq" %in% colnames(parsed_gbk$phage) && !is.na(parsed_gbk$phage$genome_seq[1]) && nzchar(parsed_gbk$phage$genome_seq[1])) {
          nt_seq <- parsed_gbk$phage$genome_seq[1]
        }
        if (nrow(parsed_gbk$gc_tracks) > 0) {
          parsed_gbk$gc_tracks$phage_id <- iso_name
          all_gc[[length(all_gc) + 1]] <- parsed_gbk$gc_tracks
        }
      }
    }

    # Check density file if gbk wasn't present
    density_file <- file.path(iso_dir, "pharokka", "pharokka_length_gc_cds_density.tsv")
    if (file.exists(density_file)) {
      d_df <- tryCatch(utils::read.delim(density_file, stringsAsFactors = FALSE), error = function(e) NULL)
      if (!is.null(d_df) && nrow(d_df) > 0) {
        if ("length" %in% colnames(d_df)) length_bp <- as.integer(d_df$length[1])
        if ("gc_perc" %in% colnames(d_df)) gc_content <- as.numeric(d_df$gc_perc[1])
        if ("contig" %in% colnames(d_df) && nzchar(d_df$contig[1])) iso_name <- d_df$contig[1]
      }
    }

    # Fallback to seqkit.tsv when pharokka outputs are absent (e.g., qc-only runs)
    seqkit_file <- if (!is.null(manifest_arts$qc_summary)) {
      file.path(iso_dir, manifest_arts$qc_summary)
    } else {
      file.path(iso_dir, "seqkit", "seqkit.tsv")
    }
    if (file.exists(seqkit_file) && length_bp == 50000L) {
      sq_df <- tryCatch(utils::read.delim(seqkit_file, stringsAsFactors = FALSE, check.names = FALSE), error = function(e) NULL)
      if (!is.null(sq_df) && nrow(sq_df) > 0) {
        if ("sum_len" %in% colnames(sq_df) && !is.na(suppressWarnings(as.integer(sq_df$sum_len[1])))) {
          length_bp <- as.integer(sq_df$sum_len[1])
        }
        if ("GC(%)" %in% colnames(sq_df) && !is.na(suppressWarnings(as.numeric(sq_df[["GC(%)"]][1])))) {
          gc_val <- as.numeric(sq_df[["GC(%)"]][1])
          gc_content <- if (gc_val > 1) gc_val / 100 else gc_val
        }
      }
    }

    # If parsed_gbk generated gc_tracks earlier, ensure phage_id matches canonical iso_name
    if (!is.null(parsed_gbk) && nrow(parsed_gbk$gc_tracks) > 0) {
      all_gc[[length(all_gc)]]$phage_id <- iso_name
    }

    # Parse CheckV quality metrics if available
    checkv_quality <- NA_character_
    checkv_completeness <- NA_real_
    checkv_kmer_freq <- NA_real_
    checkv_notes <- NA_character_
    q_row <- NULL
    c_row <- NULL

    checkv_q_file <- file.path(iso_dir, "checkv", "quality_summary.tsv")
    if (!file.exists(checkv_q_file)) {
      candidates <- list.files(iso_dir, pattern = "quality_summary\\.tsv$", full.names = TRUE, recursive = TRUE)
      if (length(candidates) > 0) checkv_q_file <- candidates[1]
    }

    checkv_c_file <- file.path(iso_dir, "checkv", "completeness.tsv")
    if (!file.exists(checkv_c_file)) {
      candidates <- list.files(iso_dir, pattern = "completeness\\.tsv$", full.names = TRUE, recursive = TRUE)
      if (length(candidates) > 0) checkv_c_file <- candidates[1]
    }

    if (file.exists(checkv_q_file)) {
      raw_q <- tryCatch(utils::read.delim(checkv_q_file, stringsAsFactors = FALSE), error = function(e) NULL)
      if (!is.null(raw_q) && nrow(raw_q) > 0) {
        # Match contig / isolate row if possible, else take first row
        q_row <- if ("contig_id" %in% colnames(raw_q) && any(as.character(raw_q$contig_id) == as.character(iso_name))) {
          raw_q[which(as.character(raw_q$contig_id) == as.character(iso_name))[1], ]
        } else {
          raw_q[1, ]
        }

        if ("checkv_quality" %in% colnames(q_row) && nzchar(trimws(as.character(q_row$checkv_quality)))) {
          checkv_quality <- trimws(as.character(q_row$checkv_quality))
        }
        if ("completeness" %in% colnames(q_row) && !is.na(q_row$completeness)) {
          checkv_completeness <- as.numeric(q_row$completeness)
        }
        if ("kmer_freq" %in% colnames(q_row) && !is.na(q_row$kmer_freq)) {
          checkv_kmer_freq <- as.numeric(q_row$kmer_freq)
        }
        if ("contig_length" %in% colnames(q_row) && !is.na(q_row$contig_length) && length_bp == 50000L) {
          length_bp <- as.integer(q_row$contig_length)
        }

        # Build informative checkv summary notes
        cv_fields <- c(
          if (!is.na(checkv_quality)) paste0("Quality: ", checkv_quality) else NULL,
          if (!is.na(checkv_completeness)) sprintf("Completeness: %.2f%%", checkv_completeness) else NULL,
          if ("completeness_method" %in% colnames(q_row) && nzchar(trimws(as.character(q_row$completeness_method))))
            paste0("Method: ", trimws(as.character(q_row$completeness_method))) else NULL,
          if ("contamination" %in% colnames(q_row) && !is.na(q_row$contamination))
            sprintf("Contamination: %s", q_row$contamination) else NULL,
          if ("miuvig_quality" %in% colnames(q_row) && nzchar(trimws(as.character(q_row$miuvig_quality))))
            paste0("MIUVIG: ", trimws(as.character(q_row$miuvig_quality))) else NULL
        )
        if (length(cv_fields) > 0) {
          checkv_notes <- paste0("[CheckV] ", paste(cv_fields, collapse = " | "))
        }
      }
    }

    if (is.na(checkv_completeness) && file.exists(checkv_c_file)) {
      raw_c <- tryCatch(utils::read.delim(checkv_c_file, stringsAsFactors = FALSE), error = function(e) NULL)
      if (!is.null(raw_c) && nrow(raw_c) > 0) {
        c_row <- if ("contig_id" %in% colnames(raw_c) && any(as.character(raw_c$contig_id) == as.character(iso_name))) {
          raw_c[which(as.character(raw_c$contig_id) == as.character(iso_name))[1], ]
        } else {
          raw_c[1, ]
        }
        comp_val <- if ("aai_completeness" %in% colnames(c_row)) {
          as.numeric(c_row$aai_completeness)
        } else if ("completeness" %in% colnames(c_row)) {
          as.numeric(c_row$completeness)
        } else NA_real_
        if (!is.na(comp_val)) checkv_completeness <- comp_val
        if (is.na(checkv_kmer_freq) && "kmer_freq" %in% colnames(c_row)) {
          checkv_kmer_freq <- as.numeric(c_row$kmer_freq)
        }
        if (is.na(checkv_notes) && !is.na(checkv_completeness)) {
          checkv_notes <- sprintf("[CheckV] Completeness: %.2f%%", checkv_completeness)
        }
      }
    }

    phage_row <- data.frame(
      phage_id = iso_name,
      run_id = run_id,
      accession = iso_name,
      organism = organism,
      length_bp = length_bp,
      gc_content = gc_content,
      topology = infer_phantom_topology(iso_dir, q_row = q_row, c_row = c_row),
      source_type = "phantom",
      source_file = basename(iso_dir),
      genome_seq = if (nzchar(nt_seq)) nt_seq else NA_character_,
      checkv_quality = checkv_quality,
      checkv_completeness = checkv_completeness,
      kmer_freq = checkv_kmer_freq,
      notes = checkv_notes,
      stringsAsFactors = FALSE
    )
    all_phages[[length(all_phages) + 1]] <- phage_row

    # 2. Parse Pharokka Merged TSV
    p_tsv <- file.path(iso_dir, "pharokka", "pharokka_cds_final_merged_output.tsv")
    if (!file.exists(p_tsv)) {
      candidates <- list.files(iso_dir, pattern = "pharokka_cds_final.*\\.(tsv|csv)$", full.names = TRUE, recursive = TRUE)
      if (length(candidates) > 0) p_tsv <- candidates[1]
    }

    if (file.exists(p_tsv)) {
      raw_p <- utils::read.delim(p_tsv, stringsAsFactors = FALSE)
      clean_p <- resolve_tool_columns(raw_p, tool = "pharokka")

      if (all(c("locus_tag", "start_pos", "end_pos") %in% colnames(clean_p))) {
        raw_start <- as.integer(clean_p$start_pos)
        raw_end <- as.integer(clean_p$end_pos)

        # Pharokka reverse-strand features have start > stop (5' -> 3' transcription coordinates).
        # Normalise to 0-based intervals where end_pos > start_pos >= 0.
        clean_p$start_pos <- pmax(0L, pmin(raw_start, raw_end) - 1L)
        clean_p$end_pos <- pmax(clean_p$start_pos + 1L, pmax(raw_start, raw_end))
        clean_p$strand <- ifelse(clean_p$strand %in% c("-", "-1"), -1L, 1L)

        # Attempt to load sequences from phanotate.faa and phanotate.ffn
        faa_candidates <- list.files(iso_dir, pattern = "(phanotate\\.faa|phold_aa\\.fasta)$", full.names = TRUE, recursive = TRUE)
        ffn_candidates <- list.files(iso_dir, pattern = "phanotate\\.ffn$", full.names = TRUE, recursive = TRUE)
        aa_map <- if (length(faa_candidates) > 0) parse_simple_fasta(faa_candidates[1]) else character(0)
        nt_map <- if (length(ffn_candidates) > 0) parse_simple_fasta(ffn_candidates[1]) else character(0)

        feat_aa <- if (length(aa_map) > 0) ifelse(clean_p$locus_tag %in% names(aa_map), aa_map[clean_p$locus_tag], "") else ""
        feat_nt <- if (length(nt_map) > 0) ifelse(clean_p$locus_tag %in% names(nt_map), nt_map[clean_p$locus_tag], "") else ""

        raw_ft <- if ("feature" %in% colnames(clean_p)) {
          as.character(clean_p$feature)
        } else if ("feature_type" %in% colnames(clean_p)) {
          as.character(clean_p$feature_type)
        } else {
          rep("CDS", nrow(clean_p))
        }
        valid_ft <- c("CDS", "tRNA", "tmRNA", "CRISPR", "repeat_region")
        parsed_ft <- ifelse(raw_ft %in% valid_ft, raw_ft, "CDS")

        feat_df <- data.frame(
          phage_id = iso_name,
          locus_tag = clean_p$locus_tag,
          feature_type = parsed_ft,
          start_pos = clean_p$start_pos,
          end_pos = clean_p$end_pos,
          strand = clean_p$strand,
          is_partial = 0L,
          nt_seq = feat_nt,
          aa_seq = feat_aa,
          gene_symbol = clean_p$locus_tag,
          stringsAsFactors = FALSE
        )
        all_features[[length(all_features) + 1]] <- feat_df

        # Format PHROG ID
        phrog_ids <- if ("phrog_id" %in% colnames(clean_p)) {
          .normalize_phrog_id(clean_p$phrog_id)
        } else NA_character_

        # Normalize category
        categories <- if ("phrog_category" %in% colnames(clean_p)) {
          ifelse(is.na(clean_p$phrog_category) | clean_p$phrog_category == "", "unknown function", clean_p$phrog_category)
        } else "unknown function"

        products <- if ("product" %in% colnames(clean_p)) {
          ifelse(is.na(clean_p$product) | clean_p$product == "", "hypothetical protein", clean_p$product)
        } else "hypothetical protein"

        pk_packed <- .pack_tool_metrics(
          clean_p,
          list("Method" = "method", "Ident" = "pident", "qCov" = "qcov", "tCov" = "tcov", "TopHit" = "top_hit"),
          prefix = "Pharokka"
        )
        pk_eval <- if ("evalue" %in% colnames(clean_p)) suppressWarnings(as.numeric(clean_p$evalue)) else rep(NA_real_, nrow(clean_p))
        pk_bit <- if ("bitscore" %in% colnames(clean_p)) suppressWarnings(as.numeric(clean_p$bitscore)) else rep(NA_real_, nrow(clean_p))

        annot_df <- data.frame(
          phage_id = iso_name,
          locus_tag = clean_p$locus_tag,
          tool_source = "pharokka",
          product = products,
          phrog_id = phrog_ids,
          phrog_category = categories,
          evalue = pk_eval,
          bitscore = pk_bit,
          confidence_score = NA_real_,
          is_primary = 1L,
          notes = pk_packed$notes,
          metrics_json = pk_packed$metrics_json,
          stringsAsFactors = FALSE
        )
        all_annotations[[length(all_annotations) + 1]] <- annot_df

        # 3. Extract Safety Flags from CARD / VFDB in Pharokka
        if ("CARD_hit" %in% colnames(raw_p)) {
          card_hits <- raw_p[!is.na(raw_p$CARD_hit) & raw_p$CARD_hit != "None" & raw_p$CARD_hit != "", ]
          if (nrow(card_hits) > 0) {
            all_safety[[length(all_safety) + 1]] <- data.frame(
              phage_id = iso_name,
              flag_type = "amr",
              severity = "warning",
              gene_name = if ("gene" %in% colnames(card_hits)) card_hits$gene else card_hits$locus_tag,
              database_source = "CARD",
              hit_accession = if ("ARO_Accession" %in% colnames(card_hits)) card_hits$ARO_Accession else card_hits$CARD_hit,
              identity_pct = if ("CARD_seqIdentity" %in% colnames(card_hits)) as.numeric(card_hits$CARD_seqIdentity) else NA_real_,
              coverage_pct = NA_real_,
              evalue = if ("CARD_eVal" %in% colnames(card_hits)) as.numeric(card_hits$CARD_eVal) else NA_real_,
              description = if ("AMR_Gene_Family" %in% colnames(card_hits)) paste("AMR:", card_hits$AMR_Gene_Family) else "AMR hit detected",
              stringsAsFactors = FALSE
            )
          }
        }

        if ("vfdb_hit" %in% colnames(raw_p)) {
          vfdb_hits <- raw_p[!is.na(raw_p$vfdb_hit) & raw_p$vfdb_hit != "None" & raw_p$vfdb_hit != "", ]
          if (nrow(vfdb_hits) > 0) {
            all_safety[[length(all_safety) + 1]] <- data.frame(
              phage_id = iso_name,
              flag_type = "virulence",
              severity = "critical",
              gene_name = if ("gene" %in% colnames(vfdb_hits)) vfdb_hits$gene else vfdb_hits$locus_tag,
              database_source = "VFDB",
              hit_accession = if ("vfdb_short_name" %in% colnames(vfdb_hits)) vfdb_hits$vfdb_short_name else vfdb_hits$vfdb_hit,
              identity_pct = if ("vfdb_seqIdentity" %in% colnames(vfdb_hits)) as.numeric(vfdb_hits$vfdb_seqIdentity) else NA_real_,
              coverage_pct = NA_real_,
              evalue = if ("vfdb_eVal" %in% colnames(vfdb_hits)) as.numeric(vfdb_hits$vfdb_eVal) else NA_real_,
              description = if ("vfdb_description" %in% colnames(vfdb_hits)) paste("Toxin/Virulence:", vfdb_hits$vfdb_description) else "Virulence factor detected",
              stringsAsFactors = FALSE
            )
          }
        }
      }
    }

    # 4. Parse Phold Output (Secondary Annotations)
    phold_file <- file.path(iso_dir, "phold", "phold_per_cds_predictions.tsv")
    if (!file.exists(phold_file)) {
      candidates <- list.files(iso_dir, pattern = "phold.*\\.(tsv|csv)$", full.names = TRUE, recursive = TRUE)
      if (length(candidates) > 0) phold_file <- candidates[1]
    }
    if (file.exists(phold_file)) {
      raw_ph <- tryCatch(utils::read.delim(phold_file, stringsAsFactors = FALSE), error = function(e) NULL)
      if (!is.null(raw_ph) && nrow(raw_ph) > 0) {
        clean_ph <- resolve_tool_columns(raw_ph, tool = "phold")
        if ("locus_tag" %in% colnames(clean_ph)) {
          n_ph <- nrow(clean_ph)
          ph_packed <- .pack_tool_metrics(
            clean_ph,
            list(
              "Hit" = "tophit_protein",
              "Source" = "annotation_source",
              "Ident" = "fident",
              "qCov" = "qcov",
              "tCov" = "tcov",
              "TM-score" = "alntmscore",
              "lDDT" = "lddt",
              "ProstT5" = "prostt5_confidence"
            ),
            prefix = "Phold"
          )

          ph_conf <- if ("prostt5_confidence" %in% colnames(clean_ph)) {
            raw_p5 <- suppressWarnings(as.numeric(clean_ph$prostt5_confidence))
            ifelse(!is.na(raw_p5), pmin(1.0, pmax(0.0, raw_p5 / 100)), 1.0)
          } else {
            rep(1.0, n_ph)
          }

          annot_ph <- data.frame(
            phage_id = iso_name,
            locus_tag = clean_ph$locus_tag,
            tool_source = "phold",
            product = if ("product" %in% colnames(clean_ph)) clean_ph$product else "hypothetical protein",
            phrog_id = if ("phrog_id" %in% colnames(clean_ph)) .normalize_phrog_id(clean_ph$phrog_id) else NA_character_,
            phrog_category = if ("phrog_category" %in% colnames(clean_ph)) clean_ph$phrog_category else "unknown function",
            evalue = if ("evalue" %in% colnames(clean_ph)) as.numeric(clean_ph$evalue) else NA_real_,
            bitscore = if ("bitscore" %in% colnames(clean_ph)) as.numeric(clean_ph$bitscore) else NA_real_,
            confidence_score = ph_conf,
            is_primary = 0L,
            notes = ph_packed$notes,
            metrics_json = ph_packed$metrics_json,
            stringsAsFactors = FALSE
          )
          all_annotations[[length(all_annotations) + 1]] <- annot_ph
        }
      }
    }

    # 5. Parse Phynteny Output (Secondary Annotations)
    phynteny_file <- file.path(iso_dir, "phynteny", "phynteny.tsv")
    if (!file.exists(phynteny_file)) {
      candidates <- list.files(iso_dir, pattern = "phynteny.*\\.(tsv|csv)$", full.names = TRUE, recursive = TRUE)
      if (length(candidates) > 0) phynteny_file <- candidates[1]
    }
    if (file.exists(phynteny_file)) {
      raw_py <- tryCatch(utils::read.delim(phynteny_file, stringsAsFactors = FALSE), error = function(e) NULL)
      if (!is.null(raw_py) && nrow(raw_py) > 0) {
        clean_py <- resolve_tool_columns(raw_py, tool = "phynteny")

        # Map locus_tag:
        # Strategy A: Check phynteny.gbk mapping
        py_gbk <- file.path(iso_dir, "phynteny", "phynteny.gbk")
        if (!file.exists(py_gbk)) {
          py_gbk_cand <- list.files(iso_dir, pattern = "phynteny.*\\.(gbk|gb)$", full.names = TRUE, recursive = TRUE)
          if (length(py_gbk_cand) > 0) py_gbk <- py_gbk_cand[1]
        }
        gbk_map <- if (file.exists(py_gbk)) parse_phynteny_gbk_map(py_gbk) else character(0)

        mapped_locus <- character(nrow(clean_py))

        # Check if locus_tag in clean_py is already an actual locus_tag in clean_p
        has_clean_p <- exists("clean_p") && !is.null(clean_p) && ("locus_tag" %in% colnames(clean_p))
        if ("locus_tag" %in% colnames(clean_py) && has_clean_p && all(clean_py$locus_tag %in% clean_p$locus_tag)) {
          mapped_locus <- clean_py$locus_tag
        } else if (length(gbk_map) > 0 && "locus_tag" %in% colnames(clean_py) && any(clean_py$locus_tag %in% names(gbk_map))) {
          mapped_locus <- ifelse(clean_py$locus_tag %in% names(gbk_map), gbk_map[clean_py$locus_tag], clean_py$locus_tag)
        } else if (has_clean_p && all(c("start_pos", "end_pos", "strand") %in% colnames(clean_py))) {
          # Strategy B: Coordinate matching against clean_p
          # clean_p coordinates are 0-based: start_pos (0-based) and end_pos (1-based)
          py_strand_clean <- ifelse(clean_py$strand %in% c("-", "-1"), -1L, 1L)
          py_key <- paste(clean_py$start_pos, clean_py$end_pos, py_strand_clean, sep = "_")
          p_key <- paste(clean_p$start_pos, clean_p$end_pos, clean_p$strand, sep = "_")
          match_idx <- match(py_key, p_key)
          mapped_locus <- ifelse(!is.na(match_idx), clean_p$locus_tag[match_idx], NA_character_)
        }

        # Fallback Strategy C: Genome order index match if row counts align
        if (has_clean_p && (all(is.na(mapped_locus)) || all(mapped_locus == "")) && nrow(clean_py) == nrow(clean_p)) {
          mapped_locus <- clean_p$locus_tag
        } else if (all(is.na(mapped_locus)) || all(mapped_locus == "")) {
          if ("locus_tag" %in% colnames(clean_py)) {
            mapped_locus <- clean_py$locus_tag
          }
        }

        clean_py$locus_tag <- mapped_locus

        # Filter to rows that have a valid mapped locus_tag
        valid_rows <- !is.na(clean_py$locus_tag) & nzchar(clean_py$locus_tag)
        if (any(valid_rows)) {
          clean_py <- clean_py[valid_rows, ]

          # Standardize PHROG ID
          phrog_ids <- if ("phrog_id" %in% colnames(clean_py)) {
            .normalize_phrog_id(clean_py$phrog_id)
          } else NA_character_

          # Categories: phynteny_category first, fallback to phrog_category
          categories <- if ("phynteny_category" %in% colnames(clean_py)) {
            ifelse(!is.na(clean_py$phynteny_category) & clean_py$phynteny_category != "" & clean_py$phynteny_category != "NA",
                   clean_py$phynteny_category,
                   if ("phrog_category" %in% colnames(clean_py)) {
                     ifelse(!is.na(clean_py$phrog_category) & clean_py$phrog_category != "" & clean_py$phrog_category != "NA",
                            clean_py$phrog_category,
                            "unknown function")
                   } else "unknown function")
          } else if ("phrog_category" %in% colnames(clean_py)) {
            ifelse(!is.na(clean_py$phrog_category) & clean_py$phrog_category != "" & clean_py$phrog_category != "NA",
                   clean_py$phrog_category,
                   "unknown function")
          } else "unknown function"

          # Confidence score (bounded between 0.0 and 1.0)
          conf_scores <- if ("confidence_score" %in% colnames(clean_py)) {
            suppressWarnings(as.numeric(clean_py$confidence_score))
          } else NA_real_
          # Clamp scores > 1 (e.g. if raw phynteny_score log-odds were supplied instead of probability)
          conf_scores <- ifelse(!is.na(conf_scores) & conf_scores > 1.0, 1.0, conf_scores)
          conf_scores <- ifelse(!is.na(conf_scores) & conf_scores < 0.0, 0.0, conf_scores)

          # Product
          products <- if ("product" %in% colnames(clean_py)) {
            ifelse(is.na(clean_py$product) | clean_py$product %in% c("", "NA"),
                   "hypothetical protein",
                   clean_py$product)
          } else "hypothetical protein"

          py_packed <- .pack_tool_metrics(
            clean_py,
            list("PhyntenyScore" = "phynteny_score"),
            prefix = "Phynteny"
          )

          annot_py <- data.frame(
            phage_id = iso_name,
            locus_tag = clean_py$locus_tag,
            tool_source = "phynteny",
            product = products,
            phrog_id = phrog_ids,
            phrog_category = categories,
            evalue = NA_real_,
            bitscore = NA_real_,
            confidence_score = conf_scores,
            is_primary = 0L,
            notes = py_packed$notes,
            metrics_json = py_packed$metrics_json,
            stringsAsFactors = FALSE
          )
          all_annotations[[length(all_annotations) + 1]] <- annot_py
        }
      }
    }

    # 5. Parse Standalone Safety Summaries
    saf_candidates <- list.files(iso_dir, pattern = "(safety.*summary|amr|toxin).*\\.(tsv|csv)$", full.names = TRUE, recursive = TRUE)
    if (length(saf_candidates) > 0) {
      for (sf in saf_candidates) {
        raw_s <- tryCatch(utils::read.delim(sf, stringsAsFactors = FALSE), error = function(e) NULL)
        if (!is.null(raw_s) && nrow(raw_s) > 0) {
          clean_s <- resolve_tool_columns(raw_s, tool = "safety")
          if (all(c("flag_type", "severity", "gene_name") %in% colnames(clean_s))) {
            all_safety[[length(all_safety) + 1]] <- data.frame(
              phage_id = iso_name,
              flag_type = clean_s$flag_type,
              severity = clean_s$severity,
              gene_name = clean_s$gene_name,
              database_source = if ("database_source" %in% colnames(clean_s)) clean_s$database_source else "SafetySummary",
              hit_accession = if ("hit_accession" %in% colnames(clean_s)) clean_s$hit_accession else NA_character_,
              identity_pct = if ("identity_pct" %in% colnames(clean_s)) as.numeric(clean_s$identity_pct) else NA_real_,
              coverage_pct = if ("coverage_pct" %in% colnames(clean_s)) as.numeric(clean_s$coverage_pct) else NA_real_,
              evalue = if ("evalue" %in% colnames(clean_s)) as.numeric(clean_s$evalue) else NA_real_,
              description = paste(clean_s$flag_type, "detected in", clean_s$gene_name),
              stringsAsFactors = FALSE
            )
          }
        }
      }
    }

    # 6. Parse DefenseFinder outputs if present
    def_genes_file <- if (!is.null(manifest_arts$defense_genes)) {
      file.path(iso_dir, manifest_arts$defense_genes)
    } else {
      list.files(file.path(iso_dir, "defense_finder"), pattern = "defense_finder_genes\\.tsv$", full.names = TRUE)
    }
    def_sys_file <- if (!is.null(manifest_arts$defense_systems)) {
      file.path(iso_dir, manifest_arts$defense_systems)
    } else {
      list.files(file.path(iso_dir, "defense_finder"), pattern = "defense_finder_systems\\.tsv$", full.names = TRUE)
    }
    added_def <- FALSE
    if (length(def_genes_file) > 0 && file.exists(def_genes_file[1])) {
      def_df <- tryCatch(utils::read.delim(def_genes_file[1], stringsAsFactors = FALSE), error = function(e) NULL)
      if (!is.null(def_df) && nrow(def_df) > 0 && "type" %in% colnames(def_df)) {
        added_def <- TRUE
        all_safety[[length(all_safety) + 1]] <- data.frame(
          phage_id = iso_name,
          flag_type = "defense_system",
          severity = "info",
          gene_name = if ("gene_name" %in% colnames(def_df)) def_df$gene_name else def_df$hit_id,
          database_source = "DefenseFinder",
          hit_accession = if ("hit_id" %in% colnames(def_df)) def_df$hit_id else NA_character_,
          identity_pct = NA_real_,
          coverage_pct = NA_real_,
          evalue = if ("hit_i_eval" %in% colnames(def_df)) as.numeric(def_df$hit_i_eval) else NA_real_,
          description = paste("Antiviral defense system:", def_df$type, def_df$subtype),
          stringsAsFactors = FALSE
        )
      }
    }
    if (!added_def && length(def_sys_file) > 0 && file.exists(def_sys_file[1])) {
      sys_df <- tryCatch(utils::read.delim(def_sys_file[1], stringsAsFactors = FALSE), error = function(e) NULL)
      if (!is.null(sys_df) && nrow(sys_df) > 0 && "type" %in% colnames(sys_df)) {
        all_safety[[length(all_safety) + 1]] <- data.frame(
          phage_id = iso_name,
          flag_type = "defense_system",
          severity = "info",
          gene_name = if ("sys_id" %in% colnames(sys_df)) sys_df$sys_id else iso_name,
          database_source = "DefenseFinder",
          hit_accession = if ("sys_id" %in% colnames(sys_df)) sys_df$sys_id else NA_character_,
          identity_pct = NA_real_,
          coverage_pct = NA_real_,
          evalue = NA_real_,
          description = paste("Antiviral defense system:", sys_df$type, if ("subtype" %in% colnames(sys_df)) sys_df$subtype else ""),
          stringsAsFactors = FALSE
        )
      }
    }

    # 6b. Parse BACPHLIP lifestyle predictions if present
    bacphlip_file <- if (!is.null(manifest_arts$bacphlip)) {
      file.path(iso_dir, manifest_arts$bacphlip)
    } else {
      list.files(file.path(iso_dir, "bacphlip"), pattern = "\\.bacphlip$", full.names = TRUE)
    }
    if (length(bacphlip_file) > 0 && file.exists(bacphlip_file[1])) {
      bp_df <- tryCatch(utils::read.delim(bacphlip_file[1], stringsAsFactors = FALSE), error = function(e) NULL)
      if (!is.null(bp_df) && nrow(bp_df) > 0) {
        vir_prob <- if ("Virulent" %in% colnames(bp_df)) suppressWarnings(as.numeric(bp_df$Virulent[1])) else NA_real_
        tmp_prob <- if ("Temperate" %in% colnames(bp_df)) suppressWarnings(as.numeric(bp_df$Temperate[1])) else NA_real_
        if (!is.na(vir_prob) || !is.na(tmp_prob)) {
          lifestyle_lbl <- if (!is.na(tmp_prob) && (is.na(vir_prob) || tmp_prob >= vir_prob)) "Temperate" else "Virulent"
          bp_note <- sprintf("[BACPHLIP] Lifestyle: %s (Virulent=%.2f, Temperate=%.2f)",
                             lifestyle_lbl, ifelse(is.na(vir_prob), 0, vir_prob), ifelse(is.na(tmp_prob), 0, tmp_prob))
          p_idx <- length(all_phages)
          if (p_idx > 0) {
            cur_n <- all_phages[[p_idx]]$notes
            all_phages[[p_idx]]$notes <- if (is.na(cur_n) || !nzchar(cur_n)) bp_note else paste(cur_n, bp_note, sep = "\n")
          }
          if (identical(lifestyle_lbl, "Temperate")) {
            all_safety[[length(all_safety) + 1]] <- data.frame(
              phage_id = iso_name,
              flag_type = "temperate_lifestyle",
              severity = "warning",
              gene_name = iso_name,
              database_source = "BACPHLIP",
              hit_accession = NA_character_,
              identity_pct = NA_real_,
              coverage_pct = NA_real_,
              evalue = NA_real_,
              description = bp_note,
              stringsAsFactors = FALSE
            )
          }
        }
      }
    }

    # 6c. Parse viralVerify contig classification if present
    vv_file <- if (!is.null(manifest_arts$viral_verify)) {
      file.path(iso_dir, manifest_arts$viral_verify)
    } else {
      list.files(file.path(iso_dir, "viral_verify"), pattern = "_result_table\\.csv$", full.names = TRUE)
    }
    if (length(vv_file) > 0 && file.exists(vv_file[1])) {
      vv_df <- tryCatch(utils::read.csv(vv_file[1], stringsAsFactors = FALSE), error = function(e) NULL)
      if (!is.null(vv_df) && nrow(vv_df) > 0 && "Prediction" %in% colnames(vv_df)) {
        vv_pred <- as.character(vv_df$Prediction[1])
        vv_score <- if ("Score" %in% colnames(vv_df)) suppressWarnings(as.numeric(vv_df$Score[1])) else NA_real_
        vv_note <- if (!is.na(vv_score)) {
          sprintf("[viralVerify] Prediction: %s (Score=%.2f)", vv_pred, vv_score)
        } else {
          sprintf("[viralVerify] Prediction: %s", vv_pred)
        }
        p_idx <- length(all_phages)
        if (p_idx > 0) {
          cur_n <- all_phages[[p_idx]]$notes
          all_phages[[p_idx]]$notes <- if (is.na(cur_n) || !nzchar(cur_n)) vv_note else paste(cur_n, vv_note, sep = "\n")
        }
      }
    }

    # 7. Parse optional GeneMarkS / GeneMarkS-2 predictions if present
    gms_dir <- file.path(iso_dir, "genemarks")
    if (dir.exists(gms_dir)) {
      gms_files <- list.files(gms_dir, pattern = "\\.(gff|gff3|gtf|lst)$", full.names = TRUE, ignore.case = TRUE)
      if (length(gms_files) > 0) {
        ext_rank <- ifelse(grepl("\\.(gff|gff3)$", gms_files, ignore.case = TRUE), 1L,
                    ifelse(grepl("\\.gtf$", gms_files, ignore.case = TRUE), 2L, 3L))
        gms_file <- gms_files[order(ext_rank)][1]
        gms_df <- tryCatch(
          parse_genemarks_file(gms_file, phage_id = iso_name),
          error = function(e) NULL
        )
        if (!is.null(gms_df) && nrow(gms_df) > 0) {
          all_gene_predictions[[length(all_gene_predictions) + 1]] <- gms_df
        }
      }
    }

    # 8. Build joined per-CDS evidence table (Pharokka + Phold + Phynteny)
    ev_iso <- .build_cds_evidence_for_isolate(
      genome_id = iso_name,
      clean_p = if (exists("clean_p") && is.data.frame(clean_p)) clean_p else NULL,
      raw_p = if (exists("raw_p") && is.data.frame(raw_p)) raw_p else NULL,
      clean_ph = if (exists("clean_ph") && is.data.frame(clean_ph)) clean_ph else NULL,
      clean_py = if (exists("clean_py") && is.data.frame(clean_py)) clean_py else NULL
    )
    if (!is.null(ev_iso) && nrow(ev_iso) > 0) {
      all_cds_evidence[[length(all_cds_evidence) + 1]] <- ev_iso
    }
    if (exists("clean_p")) rm(clean_p)
    if (exists("raw_p")) rm(raw_p)
    if (exists("clean_ph")) rm(clean_ph)
    if (exists("clean_py")) rm(clean_py)
  }

  phages_res <- if (length(all_phages) > 0) do.call(rbind, all_phages) else data.frame()
  features_res <- if (length(all_features) > 0) do.call(rbind, all_features) else data.frame()
  annotations_res <- if (length(all_annotations) > 0) do.call(rbind, all_annotations) else data.frame()
  if (nrow(annotations_res) > 0) {
    annotations_res <- assign_primary_annotations(annotations_res)
  }
  safety_res <- if (length(all_safety) > 0) do.call(rbind, all_safety) else data.frame()
  gc_res <- if (length(all_gc) > 0) do.call(rbind, all_gc) else data.frame()
  predictions_res <- if (length(all_gene_predictions) > 0) do.call(rbind, all_gene_predictions) else data.frame()
  evidence_res <- if (length(all_cds_evidence) > 0) do.call(rbind, all_cds_evidence) else data.frame()

  list(
    phantom_run = run_df,
    phages = phages_res,
    features = features_res,
    annotations = annotations_res,
    safety_flags = safety_res,
    gc_tracks = gc_res,
    gene_predictions = predictions_res,
    cds_evidence = evidence_res
  )
}

.build_cds_evidence_for_isolate <- function(genome_id,
                                            clean_p = NULL,
                                            raw_p = NULL,
                                            clean_ph = NULL,
                                            clean_py = NULL) {
  if (is.null(clean_p) || nrow(clean_p) == 0 || !("locus_tag" %in% colnames(clean_p))) {
    return(data.frame())
  }
  n <- nrow(clean_p)
  lt <- as.character(clean_p$locus_tag)
  get_col_chr <- function(df, col) {
    if (!is.null(df) && col %in% colnames(df)) as.character(df[[col]]) else rep(NA_character_, n)
  }
  get_col_num <- function(df, col) {
    if (!is.null(df) && col %in% colnames(df)) suppressWarnings(as.numeric(df[[col]])) else rep(NA_real_, n)
  }
  clean_hit <- function(x) {
    v <- trimws(as.character(x))
    ifelse(is.na(v) | v %in% c("", "None", "none", "No_PHROG", "NA", "-"), NA_character_, v)
  }

  pk_card <- if (!is.null(raw_p) && "CARD_hit" %in% colnames(raw_p)) clean_hit(raw_p$CARD_hit) else rep(NA_character_, n)
  pk_vfdb <- if (!is.null(raw_p) && "vfdb_hit" %in% colnames(raw_p)) clean_hit(raw_p$vfdb_hit) else rep(NA_character_, n)
  pk_def <- if (!is.null(raw_p) && "defensefinder_hit" %in% colnames(raw_p)) clean_hit(raw_p$defensefinder_hit) else rep(NA_character_, n)
  pk_acr <- if (!is.null(raw_p) && "acr_hit" %in% colnames(raw_p)) clean_hit(raw_p$acr_hit) else rep(NA_character_, n)
  contig_col <- if (!is.null(raw_p) && "contig" %in% colnames(raw_p)) as.character(raw_p$contig) else rep(genome_id, n)

  ev <- data.frame(
    genome_id = rep(as.character(genome_id), n),
    locus_tag = lt,
    contig = contig_col,
    start = as.integer(clean_p$start_pos),
    end = as.integer(clean_p$end_pos),
    strand = as.integer(clean_p$strand),
    pk_annot = get_col_chr(clean_p, "product"),
    pk_category = get_col_chr(clean_p, "phrog_category"),
    pk_phrog = if ("phrog_id" %in% colnames(clean_p)) .normalize_phrog_id(clean_p$phrog_id) else rep(NA_character_, n),
    pk_evalue = get_col_num(clean_p, "evalue"),
    pk_pident = get_col_num(clean_p, "pident"),
    pk_qcov = get_col_num(clean_p, "qcov"),
    pk_card = pk_card,
    pk_vfdb = pk_vfdb,
    pk_defensefinder = pk_def,
    pk_acr = pk_acr,
    ph_product = rep(NA_character_, n),
    ph_function = rep(NA_character_, n),
    ph_phrog = rep(NA_character_, n),
    ph_annotation_confidence = rep(NA_character_, n),
    ph_prostt5_conf = rep(NA_real_, n),
    ph_evalue = rep(NA_real_, n),
    ph_qcov = rep(NA_real_, n),
    ph_tcov = rep(NA_real_, n),
    py_function = rep(NA_character_, n),
    py_confidence = rep(NA_real_, n),
    py_score = rep(NA_real_, n),
    stringsAsFactors = FALSE
  )

  if (!is.null(clean_ph) && nrow(clean_ph) > 0 && "locus_tag" %in% colnames(clean_ph)) {
    idx <- match(lt, as.character(clean_ph$locus_tag))
    hit <- !is.na(idx)
    if (any(hit)) {
      if ("product" %in% colnames(clean_ph)) ev$ph_product[hit] <- as.character(clean_ph$product[idx[hit]])
      if ("phrog_category" %in% colnames(clean_ph)) ev$ph_function[hit] <- as.character(clean_ph$phrog_category[idx[hit]])
      if ("phrog_id" %in% colnames(clean_ph)) ev$ph_phrog[hit] <- .normalize_phrog_id(clean_ph$phrog_id[idx[hit]])
      if ("annotation_confidence" %in% colnames(clean_ph)) ev$ph_annotation_confidence[hit] <- tolower(trimws(as.character(clean_ph$annotation_confidence[idx[hit]])))
      if ("prostt5_confidence" %in% colnames(clean_ph)) ev$ph_prostt5_conf[hit] <- suppressWarnings(as.numeric(clean_ph$prostt5_confidence[idx[hit]]))
      if ("evalue" %in% colnames(clean_ph)) ev$ph_evalue[hit] <- suppressWarnings(as.numeric(clean_ph$evalue[idx[hit]]))
      if ("qcov" %in% colnames(clean_ph)) ev$ph_qcov[hit] <- suppressWarnings(as.numeric(clean_ph$qcov[idx[hit]]))
      if ("tcov" %in% colnames(clean_ph)) ev$ph_tcov[hit] <- suppressWarnings(as.numeric(clean_ph$tcov[idx[hit]]))
    }
  }

  if (!is.null(clean_py) && nrow(clean_py) > 0 && "locus_tag" %in% colnames(clean_py)) {
    idx <- match(lt, as.character(clean_py$locus_tag))
    hit <- !is.na(idx)
    if (any(hit)) {
      py_cat <- if ("phynteny_category" %in% colnames(clean_py)) {
        as.character(clean_py$phynteny_category[idx[hit]])
      } else if ("phrog_category" %in% colnames(clean_py)) {
        as.character(clean_py$phrog_category[idx[hit]])
      } else {
        rep(NA_character_, sum(hit))
      }
      ev$py_function[hit] <- py_cat
      if ("confidence_score" %in% colnames(clean_py)) ev$py_confidence[hit] <- suppressWarnings(as.numeric(clean_py$confidence_score[idx[hit]]))
      if ("phynteny_score" %in% colnames(clean_py)) ev$py_score[hit] <- suppressWarnings(as.numeric(clean_py$phynteny_score[idx[hit]]))
    }
  }

  ev
}

#' Assign Primary Annotation Flag Across Multi-Tool PHANTOM Calls
#'
#' @description
#' Applies hierarchical evidence prioritization per \code{locus_tag} so that
#' exactly one row receives \code{is_primary = 1L}, matching
#' \code{select_hierarchical_annotation()}:
#' 1. \code{curated} (if present)
#' 2. \code{phold} when \code{pharokka} is hypothetical/missing and Phold is
#'    non-hypothetical with \code{evalue < 1e-4}
#' 3. \code{pharokka}
#' 4. \code{phynteny}
#' 5. \code{phold} fallback (or first row)
#'
#' @param annotations_df Data frame of parsed annotations with \code{locus_tag}
#'   and \code{tool_source}.
#' @return \code{annotations_df} with updated \code{is_primary} integer flags.
assign_primary_annotations <- function(annotations_df) {
  if (is.null(annotations_df) || nrow(annotations_df) == 0) {
    return(annotations_df)
  }

  annotations_df$is_primary <- 0L
  hypo_re <- "hypothetical|unknown|uncharacterized"

  split_key <- if ("phage_id" %in% colnames(annotations_df)) {
    paste(annotations_df$phage_id, annotations_df$locus_tag, sep = "::")
  } else {
    annotations_df$locus_tag
  }
  idx_by_locus <- split(seq_len(nrow(annotations_df)), split_key)
  for (idxs in idx_by_locus) {
    sub <- annotations_df[idxs, , drop = FALSE]
    tools <- sub$tool_source

    pick_first <- function(mask) {
      hits <- which(mask)
      if (length(hits) > 0) idxs[hits[1]] else NULL
    }

    chosen <- pick_first(tools == "curated")

    if (is.null(chosen)) {
      pk_idx <- which(tools == "pharokka")
      ph_idx <- which(tools == "phold")
      py_idx <- which(tools == "phynteny")

      pk_hypo <- length(pk_idx) == 0 ||
        is.na(sub$product[pk_idx[1]]) ||
        !nzchar(sub$product[pk_idx[1]]) ||
        grepl(hypo_re, sub$product[pk_idx[1]], ignore.case = TRUE)

      if (pk_hypo && length(ph_idx) > 0) {
        ph_i <- ph_idx[1]
        ph_eval <- sub$evalue[ph_i]
        ph_prod <- sub$product[ph_i]
        if (!is.na(ph_eval) && ph_eval < 1e-4 &&
            !is.na(ph_prod) && nzchar(ph_prod) &&
            !grepl(hypo_re, ph_prod, ignore.case = TRUE)) {
          chosen <- idxs[ph_i]
        }
      }

      if (is.null(chosen) && length(pk_idx) > 0) chosen <- idxs[pk_idx[1]]
      if (is.null(chosen) && length(py_idx) > 0) chosen <- idxs[py_idx[1]]
      if (is.null(chosen) && length(ph_idx) > 0) chosen <- idxs[ph_idx[1]]
      if (is.null(chosen)) chosen <- idxs[1]
    }

    annotations_df$is_primary[chosen] <- 1L
  }

  annotations_df
}
