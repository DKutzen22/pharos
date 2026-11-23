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
      phrog_category = c("category", "phrog_category", "functional_category")
    ),
    phold = list(
      locus_tag = c("cds_id", "locus_tag", "ID"),
      product = c("phold_product", "product"),
      phrog_id = c("phold_phrog", "phrog", "phrog_id"),
      phrog_category = c("phold_category", "category"),
      evalue = c("evalue", "foldseek_evalue"),
      bitscore = c("bitscore", "foldseek_bitscore")
    ),
    phynteny = list(
      locus_tag = c("locus_tag", "cds_id", "gene_id"),
      phrog_category = c("phynteny_category", "category"),
      confidence_score = c("phynteny_score", "confidence", "probability"),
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

#' Ingest PHANTOM Pipeline Run Directory
#'
#' @description
#' Reads PHANTOM Snakemake output directories (supporting either a single-isolate
#' folder or a parent batch folder containing multiple isolates). Parses
#' Pharokka merged CDS annotations, Phold structural predictions, DefenseFinder
#' systems, and CARD/VFDB safety screening flags.
#'
#' @param run_dir Relative or absolute path to PHANTOM run directory.
#' @return A list containing parsed data frames ready for db_insert_phage_transaction.
#' @export
ingest_phantom_dir <- function(run_dir) {
  run_dir <- path.expand(run_dir)
  stopifnot(dir.exists(run_dir))

  # Determine if run_dir is an isolate dir or a parent directory with multiple isolates
  isolate_dirs <- if (dir.exists(file.path(run_dir, "pharokka")) || dir.exists(file.path(run_dir, "defense_finder"))) {
    run_dir
  } else {
    subdirs <- list.dirs(run_dir, full.names = TRUE, recursive = FALSE)
    has_sub <- vapply(subdirs, function(d) {
      dir.exists(file.path(d, "pharokka")) || dir.exists(file.path(d, "defense_finder")) || length(list.files(d, pattern = "pharokka")) > 0
    }, logical(1))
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

  for (iso_dir in isolate_dirs) {
    iso_name <- basename(iso_dir)

    # 1. Genome metadata & sequence
    nt_seq <- ""
    length_bp <- 50000L
    gc_content <- 0.50
    organism <- paste("Phage isolate", iso_name)

    # Check for pharokka.gbk first
    gbk_file <- file.path(iso_dir, "pharokka", "pharokka.gbk")
    if (file.exists(gbk_file)) {
      parsed_gbk <- tryCatch(parse_genbank_record(gbk_file, source_type = "phantom"), error = function(e) NULL)
      if (!is.null(parsed_gbk)) {
        length_bp <- parsed_gbk$phage$length_bp[1]
        gc_content <- parsed_gbk$phage$gc_content[1]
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

    phage_row <- data.frame(
      phage_id = iso_name,
      run_id = run_id,
      accession = iso_name,
      organism = organism,
      length_bp = length_bp,
      gc_content = gc_content,
      topology = "linear",
      source_type = "phantom",
      source_file = basename(iso_dir),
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

        feat_df <- data.frame(
          phage_id = iso_name,
          locus_tag = clean_p$locus_tag,
          feature_type = "CDS",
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
          ifelse(is.na(clean_p$phrog_id) | clean_p$phrog_id %in% c("No_PHROG", "None", ""),
                 NA_character_,
                 ifelse(grepl("^phrog_", clean_p$phrog_id), clean_p$phrog_id, paste0("phrog_", clean_p$phrog_id)))
        } else NA_character_

        # Normalize category
        categories <- if ("phrog_category" %in% colnames(clean_p)) {
          ifelse(is.na(clean_p$phrog_category) | clean_p$phrog_category == "", "unknown function", clean_p$phrog_category)
        } else "unknown function"

        products <- if ("product" %in% colnames(clean_p)) {
          ifelse(is.na(clean_p$product) | clean_p$product == "", "hypothetical protein", clean_p$product)
        } else "hypothetical protein"

        annot_df <- data.frame(
          locus_tag = clean_p$locus_tag,
          tool_source = "pharokka",
          product = products,
          phrog_id = phrog_ids,
          phrog_category = categories,
          evalue = NA_real_,
          bitscore = NA_real_,
          confidence_score = 1.0,
          is_primary = 1L,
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
          annot_ph <- data.frame(
            locus_tag = clean_ph$locus_tag,
            tool_source = "phold",
            product = if ("product" %in% colnames(clean_ph)) clean_ph$product else "hypothetical protein",
            phrog_id = if ("phrog_id" %in% colnames(clean_ph)) clean_ph$phrog_id else NA_character_,
            phrog_category = if ("phrog_category" %in% colnames(clean_ph)) clean_ph$phrog_category else "unknown function",
            evalue = if ("evalue" %in% colnames(clean_ph)) as.numeric(clean_ph$evalue) else NA_real_,
            bitscore = if ("bitscore" %in% colnames(clean_ph)) as.numeric(clean_ph$bitscore) else NA_real_,
            confidence_score = 1.0,
            is_primary = 0L,
            stringsAsFactors = FALSE
          )
          all_annotations[[length(all_annotations) + 1]] <- annot_ph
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
    def_genes_file <- list.files(file.path(iso_dir, "defense_finder"), pattern = "defense_finder_genes\\.tsv$", full.names = TRUE)
    if (length(def_genes_file) > 0 && file.exists(def_genes_file[1])) {
      def_df <- tryCatch(utils::read.delim(def_genes_file[1], stringsAsFactors = FALSE), error = function(e) NULL)
      if (!is.null(def_df) && nrow(def_df) > 0 && "type" %in% colnames(def_df)) {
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
  }

  phages_res <- if (length(all_phages) > 0) do.call(rbind, all_phages) else data.frame()
  features_res <- if (length(all_features) > 0) do.call(rbind, all_features) else data.frame()
  annotations_res <- if (length(all_annotations) > 0) do.call(rbind, all_annotations) else data.frame()
  safety_res <- if (length(all_safety) > 0) do.call(rbind, all_safety) else data.frame()
  gc_res <- if (length(all_gc) > 0) do.call(rbind, all_gc) else data.frame()

  list(
    phantom_run = run_df,
    phages = phages_res,
    features = features_res,
    annotations = annotations_res,
    safety_flags = safety_res,
    gc_tracks = gc_res
  )
}
