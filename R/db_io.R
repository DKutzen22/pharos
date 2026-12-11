#' Database Input/Output & Query Helpers for Pharos
#'
#' @description
#' Provides transactional bulk inserts and filterable query functions
#' decoupled from Shiny reactivity.
#'
#' @param pool A \code{pool} or \code{DBI} database connection.
#' @param phage_df A data.frame containing metadata for the phage isolate.
#' @param features_df Optional data.frame containing genomic features/CDS coordinates.
#' @param annotations_df Optional data.frame of functional annotations (PHROG, products).
#' @param safety_flags_df Optional data.frame of detected virulence/resistance/toxin flags.
#' @param gc_tracks_df Optional data.frame containing precomputed sliding-window GC statistics.
#' @param phantom_run_df Optional data.frame containing PHANTOM execution metadata.
#' @param gene_predictions_df Optional data.frame of ab-initio gene predictions.
#' @param cds_evidence_df Optional data.frame of raw multi-tool CDS evidence.
#' @return Invisibly returns \code{TRUE} upon successful transaction commit.
#'
#' @importFrom DBI dbGetQuery dbAppendTable dbExecute
#' @importFrom pool poolWithTransaction
#' @importFrom rlang .data
#' @export
db_insert_phage_transaction <- function(pool,
                                        phage_df,
                                        features_df = NULL,
                                        annotations_df = NULL,
                                        safety_flags_df = NULL,
                                        gc_tracks_df = NULL,
                                        phantom_run_df = NULL,
                                        gene_predictions_df = NULL,
                                        cds_evidence_df = NULL) {
  stopifnot(!is.null(phage_df), nrow(phage_df) == 1L)

  pool::poolWithTransaction(pool, function(con) {
    if (!is.null(phantom_run_df) && nrow(phantom_run_df) > 0) {
      DBI::dbAppendTable(con, "phantom_runs", phantom_run_df)
    }

    DBI::dbAppendTable(con, "phages", phage_df)

    if (!is.null(features_df) && nrow(features_df) > 0) {
      if ("feature_id" %in% colnames(features_df)) features_df$feature_id <- NULL
      DBI::dbAppendTable(con, "features", features_df)

      feat_map <- DBI::dbGetQuery(
        con,
        "SELECT feature_id, locus_tag FROM features WHERE phage_id = ?",
        params = list(phage_df$phage_id[1])
      )

      if (!is.null(annotations_df) && nrow(annotations_df) > 0) {
        if (!("feature_id" %in% colnames(annotations_df)) || all(is.na(annotations_df$feature_id))) {
          if ("locus_tag" %in% colnames(annotations_df)) {
            annotations_df$feature_id <- feat_map$feature_id[match(annotations_df$locus_tag, feat_map$locus_tag)]
          } else {
            annotations_df$feature_id <- feat_map$feature_id[seq_len(min(nrow(annotations_df), nrow(feat_map)))]
          }
        }
        annotations_df$locus_tag <- NULL
        annotations_df$phage_id <- NULL
        annotations_df <- annotations_df[!is.na(annotations_df$feature_id), ]
        if (nrow(annotations_df) > 0) {
          DBI::dbAppendTable(con, "annotations", annotations_df)
        }
      }

      if (!is.null(safety_flags_df) && nrow(safety_flags_df) > 0) {
        if (!("feature_id" %in% colnames(safety_flags_df)) || all(is.na(safety_flags_df$feature_id))) {
          if ("gene_name" %in% colnames(safety_flags_df)) {
            safety_flags_df$feature_id <- feat_map$feature_id[match(safety_flags_df$gene_name, feat_map$locus_tag)]
          }
        }
        DBI::dbAppendTable(con, "safety_flags", safety_flags_df)
      }
    }

    if (!is.null(gc_tracks_df) && nrow(gc_tracks_df) > 0) {
      DBI::dbAppendTable(con, "gc_tracks", gc_tracks_df)
    }

    if (!is.null(gene_predictions_df) && nrow(gene_predictions_df) > 0) {
      if ("prediction_id" %in% colnames(gene_predictions_df)) {
        gene_predictions_df$prediction_id <- NULL
      }
      if (!("phage_id" %in% colnames(gene_predictions_df))) {
        gene_predictions_df$phage_id <- phage_df$phage_id[1]
      }
      DBI::dbAppendTable(con, "gene_predictions", gene_predictions_df)
    }

    if (!is.null(cds_evidence_df) && nrow(cds_evidence_df) > 0 && "cds_evidence" %in% DBI::dbListTables(con)) {
      ev_df <- cds_evidence_df
      ev_df$genome_id <- phage_df$phage_id[1]
      valid_ev_cols <- DBI::dbListFields(con, "cds_evidence")
      ev_df <- ev_df[, intersect(valid_ev_cols, colnames(ev_df)), drop = FALSE]
      DBI::dbExecute(con, "DELETE FROM cds_evidence WHERE genome_id = ?", params = list(phage_df$phage_id[1]))
      DBI::dbAppendTable(con, "cds_evidence", ev_df)
    }

    gseq_val <- if ("genome_seq" %in% colnames(phage_df) && !is.na(phage_df$genome_seq[1]) && nzchar(phage_df$genome_seq[1])) {
      phage_df$genome_seq[1]
    } else {
      NULL
    }
    populate_phage_alternative_starts(con, phage_df$phage_id[1], genome_seq = gseq_val)
  })

  invisible(TRUE)
}

#' Query Catalog of Ingested Phages
#'
#' @param pool Database pool connection.
#' @param min_length Minimum length in bp.
#' @param max_length Maximum length in bp.
#' @param search_term Text substring match on organism, accession, or phage_id.
#' @param source_type Optional filter on source ('all', 'phantom', 'genbank', 'ncbi_entrez').
#' @return A data.frame of phages.
#' @export
query_phage_catalog <- function(pool, min_length = 0, max_length = 1e7, search_term = "", source_type = "all") {
  min_length <- if (is.null(min_length) || length(min_length) == 0 || is.na(min_length)) 0 else min_length
  max_length <- if (is.null(max_length) || length(max_length) == 0 || is.na(max_length)) 1e7 else max_length
  search_term <- if (is.null(search_term) || length(search_term) == 0 || is.na(search_term)) "" else search_term
  source_type <- if (is.null(source_type) || length(source_type) == 0 || is.na(source_type)) "all" else source_type

  sql <- "
    SELECT p.phage_id, p.accession, p.organism, p.host, p.length_bp, p.gc_content,
           p.topology, p.source_type, p.created_at,
           COUNT(DISTINCT f.feature_id) AS total_features,
           COUNT(DISTINCT s.flag_id) AS total_safety_flags
    FROM phages p
    LEFT JOIN features f ON p.phage_id = f.phage_id
    LEFT JOIN safety_flags s ON p.phage_id = s.phage_id
    WHERE p.length_bp >= ? AND p.length_bp <= ?
  "

  params <- list(as.integer(min_length), as.integer(max_length))

  if (!is.null(source_type) && source_type != "all" && nzchar(source_type)) {
    sql <- paste0(sql, " AND p.source_type = ?")
    params <- c(params, list(source_type))
  }

  if (nzchar(trimws(search_term))) {
    sql <- paste0(sql, " AND (p.phage_id LIKE ? OR p.organism LIKE ? OR p.accession LIKE ? OR COALESCE(p.host, '') LIKE ?)")
    term_pattern <- paste0("%", trimws(search_term), "%")
    params <- c(params, list(term_pattern, term_pattern, term_pattern, term_pattern))
  }

  sql <- paste0(sql, " GROUP BY p.phage_id ORDER BY p.created_at DESC")
  DBI::dbGetQuery(pool, sql, params = params)
}

#' Query Features and Annotations for a Phage
#'
#' @param pool Database pool connection.
#' @param phage_id Selected phage ID.
#' @param phrog_category Optional PHROG functional category filter.
#' @return A data.frame of features and their primary annotations.
#' @export
query_features_drilldown <- function(pool, phage_id, phrog_category = NULL) {
  stopifnot(!is.null(phage_id), nzchar(phage_id))

  sql <- "
    SELECT f.feature_id, f.phage_id, f.locus_tag, f.feature_type,
           f.start_pos, f.end_pos, f.strand, f.is_partial, f.gene_symbol,
           f.nt_seq, f.aa_seq,
           COALESCE(a.product, 'hypothetical protein') AS product,
           a.phrog_id,
           COALESCE(a.phrog_category, 'unknown function') AS phrog_category,
           c.color_hex,
           a.confidence_score,
           sf.flag_type,
           sf.severity AS safety_severity
    FROM features f
    LEFT JOIN annotations a ON f.feature_id = a.feature_id AND a.is_primary = 1
    LEFT JOIN phrog_categories c ON a.phrog_category = c.category_name
    LEFT JOIN safety_flags sf ON f.feature_id = sf.feature_id
    WHERE f.phage_id = ?
  "

  params <- list(phage_id)
  if (!is.null(phrog_category) && length(phrog_category) > 0 && !("all" %in% phrog_category)) {
    placeholders <- paste(rep("?", length(phrog_category)), collapse = ", ")
    sql <- paste0(sql, " AND a.phrog_category IN (", placeholders, ")")
    params <- c(params, as.list(phrog_category))
  }

  sql <- paste0(sql, " ORDER BY f.start_pos ASC")
  DBI::dbGetQuery(pool, sql, params = params)
}

#' Query Pre-computed GC Tracks for a Phage
#'
#' @param pool Database pool connection.
#' @param phage_id Selected phage ID.
#' @return A data.frame with window_start, window_end, gc_pct, gc_skew.
#' @export
query_gc_tracks <- function(pool, phage_id) {
  stopifnot(!is.null(phage_id), nzchar(phage_id))
  sql <- "
    SELECT window_start, window_end, gc_pct, gc_skew
    FROM gc_tracks
    WHERE phage_id = ?
    ORDER BY window_start ASC
  "
  DBI::dbGetQuery(pool, sql, params = list(phage_id))
}

#' Query Features across Multiple Phages for Synteny Comparison
#'
#' @param pool Database pool connection.
#' @param phage_ids Vector of phage IDs.
#' @return A data.frame of features with coordinates, strand, and PHROG categories.
#' @export
query_features_multi <- function(pool, phage_ids) {
  if (is.null(phage_ids) || length(phage_ids) == 0) {
    return(data.frame())
  }
  placeholders <- paste(rep("?", length(phage_ids)), collapse = ", ")
  sql <- sprintf("
    SELECT f.feature_id, f.phage_id, f.locus_tag, f.feature_type,
           f.start_pos, f.end_pos, f.strand, f.is_partial, f.gene_symbol,
           COALESCE(a.product, 'hypothetical protein') AS product,
           a.phrog_id,
           COALESCE(a.phrog_category, 'unknown function') AS phrog_category,
           c.color_hex
    FROM features f
    LEFT JOIN annotations a ON f.feature_id = a.feature_id AND a.is_primary = 1
    LEFT JOIN phrog_categories c ON a.phrog_category = c.category_name
    WHERE f.phage_id IN (%s)
    ORDER BY f.phage_id, f.start_pos ASC
  ", placeholders)

  DBI::dbGetQuery(pool, sql, params = as.list(phage_ids))
}

#' Query All Functional Annotations for a Given Locus Tag
#'
#' @description
#' Retrieves all annotations across tools (pharokka, phold, phynteny, genbank)
#' associated with a specific locus_tag, including PHROG metadata, alignment
#' statistics (bitscore, evalue), and confidence scores.
#'
#' @param pool Database pool or connection.
#' @param locus_tag Feature locus tag identifier.
#' @param phage_id Optional phage identifier to disambiguate shared locus tags.
#' @return A data.frame of annotations ordered by is_primary DESC, tool_source ASC.
#' @export
query_annotations_by_locus <- function(pool, locus_tag, phage_id = NULL) {
  if (is.null(locus_tag) || !nzchar(trimws(locus_tag))) {
    return(data.frame())
  }

  sql <- "
    SELECT a.annotation_id, a.feature_id, a.tool_source,
           COALESCE(a.product, 'hypothetical protein') AS product,
           a.phrog_id,
           COALESCE(a.phrog_category, 'unknown function') AS phrog_category,
           c.color_hex,
           a.evalue, a.bitscore, a.confidence_score, a.is_primary,
           f.locus_tag, f.phage_id, f.gene_symbol, f.feature_type,
           f.start_pos, f.end_pos, f.strand, f.nt_seq, f.aa_seq
    FROM annotations a
    JOIN features f ON a.feature_id = f.feature_id
    LEFT JOIN phrog_categories c ON a.phrog_category = c.category_name
    WHERE f.locus_tag = ?
  "
  params <- list(trimws(locus_tag))
  if (!is.null(phage_id) && !is.na(phage_id) && nzchar(trimws(as.character(phage_id[1])))) {
    sql <- paste0(sql, " AND f.phage_id = ?")
    params <- c(params, list(trimws(as.character(phage_id[1]))))
  }
  sql <- paste0(sql, " ORDER BY a.is_primary DESC, a.annotation_id ASC")
  DBI::dbGetQuery(pool, sql, params = params)
}

#' Query Co-localized Safety Flags for a Phage Locus Tag
#'
#' @description
#' Retrieves all safety alerts (AMR, virulence, toxins, defense systems)
#' mapped to a specific phage and gene/locus tag.
#'
#' @param pool Database pool or connection.
#' @param phage_id Phage identifier.
#' @param gene_name Gene symbol or locus tag.
#' @return A data.frame of safety flags.
#' @export
query_safety_flags_by_locus <- function(pool, phage_id, gene_name) {
  if (is.null(phage_id) || !nzchar(trimws(phage_id)) ||
      is.null(gene_name) || !nzchar(trimws(gene_name))) {
    return(data.frame())
  }

  sql <- "
    SELECT sf.flag_id, sf.phage_id, sf.feature_id, sf.flag_type,
           sf.severity, sf.gene_name, sf.database_source, sf.hit_accession,
           sf.identity_pct, sf.coverage_pct, sf.evalue, sf.description
    FROM safety_flags sf
    LEFT JOIN features f ON sf.feature_id = f.feature_id
    WHERE sf.phage_id = ? AND (sf.gene_name = ? OR f.locus_tag = ?)
    ORDER BY
      CASE sf.severity
        WHEN 'critical' THEN 1
        WHEN 'warning' THEN 2
        WHEN 'info' THEN 3
        ELSE 4
      END ASC,
      sf.flag_id ASC
  "
  DBI::dbGetQuery(pool, sql, params = list(trimws(phage_id), trimws(gene_name), trimws(gene_name)))
}

#' Insert Ab-Initio Gene Predictions for a Phage
#'
#' @param pool Database pool connection.
#' @param phage_id Phage identifier.
#' @param predictions_df Data.frame of gene predictions matching \code{gene_predictions} columns.
#' @param replace_caller Logical; if \code{TRUE}, deletes existing predictions for
#'   the same \code{(phage_id, caller)} before inserting.
#' @return Invisibly returns the number of inserted rows.
#' @export
db_insert_gene_predictions <- function(pool, phage_id, predictions_df, replace_caller = TRUE) {
  stopifnot(!is.null(phage_id), nzchar(trimws(phage_id)))
  if (is.null(predictions_df) || nrow(predictions_df) == 0) {
    return(invisible(0L))
  }

  valid_cols <- c("phage_id", "caller", "start_pos", "end_pos", "strand",
                  "score", "start_codon", "frame", "notes")
  predictions_df$phage_id <- as.character(phage_id)
  if ("prediction_id" %in% colnames(predictions_df)) {
    predictions_df$prediction_id <- NULL
  }
  keep_cols <- intersect(valid_cols, colnames(predictions_df))
  predictions_df <- predictions_df[, keep_cols, drop = FALSE]

  pool::poolWithTransaction(pool, function(con) {
    if (isTRUE(replace_caller) && "caller" %in% colnames(predictions_df)) {
      for (clr in unique(predictions_df$caller)) {
        DBI::dbExecute(
          con,
          "DELETE FROM gene_predictions WHERE phage_id = ? AND caller = ?",
          params = list(phage_id, clr)
        )
      }
    }
    DBI::dbAppendTable(con, "gene_predictions", predictions_df)
  })

  invisible(nrow(predictions_df))
}

#' Query Ab-Initio Gene Predictions for a Phage
#'
#' @param pool Database pool connection.
#' @param phage_id Phage identifier.
#' @param caller Optional character vector of caller names to filter by.
#' @return A \code{data.frame} of gene predictions ordered by \code{start_pos ASC}.
#' @export
query_gene_predictions <- function(pool, phage_id, caller = NULL) {
  if (is.null(phage_id) || !nzchar(trimws(phage_id))) {
    return(data.frame())
  }

  sql <- "
    SELECT prediction_id, phage_id, caller, start_pos, end_pos, strand,
           score, start_codon, frame, notes
    FROM gene_predictions
    WHERE phage_id = ?
  "
  params <- list(trimws(phage_id))

  if (!is.null(caller) && length(caller) > 0 && !("all" %in% caller)) {
    placeholders <- paste(rep("?", length(caller)), collapse = ", ")
    sql <- paste0(sql, " AND caller IN (", placeholders, ")")
    params <- c(params, as.list(caller))
  }

  sql <- paste0(sql, " ORDER BY start_pos ASC, end_pos ASC, caller ASC")
  DBI::dbGetQuery(pool, sql, params = params)
}

#' Query Overlapping Ab-Initio Gene Predictions for a Genomic Interval
#'
#' @param pool Database pool connection.
#' @param phage_id Phage identifier.
#' @param start_pos 0-based inclusive interval start.
#' @param end_pos 0-based exclusive interval end.
#' @return A \code{data.frame} of overlapping gene predictions.
#' @export
query_overlapping_gene_predictions <- function(pool, phage_id, start_pos, end_pos) {
  if (is.null(phage_id) || !nzchar(trimws(phage_id)) ||
      is.null(start_pos) || is.na(start_pos) ||
      is.null(end_pos) || is.na(end_pos)) {
    return(data.frame())
  }

  sql <- "
    SELECT prediction_id, phage_id, caller, start_pos, end_pos, strand,
           score, start_codon, frame, notes
    FROM gene_predictions
    WHERE phage_id = ? AND start_pos < ? AND end_pos > ?
    ORDER BY start_pos ASC, end_pos ASC, caller ASC
  "
  DBI::dbGetQuery(pool, sql, params = list(trimws(phage_id), as.integer(end_pos), as.integer(start_pos)))
}

# ==============================================================================
# Annotation History, Rewind, PHANTOM Merge & Manual Curation Helpers
# ==============================================================================

#' Seed Initial Annotation History Snapshot for a Feature
#'
#' @description
#' Internal helper that checks if \code{annotation_history} exists and has 0 rows
#' for \code{feature_id}; if so, inserts an \code{'initial'} snapshot from the
#' current \code{features} row and primary \code{annotations} row.
#'
#' @param con Active DBI connection (typically inside a transaction).
#' @param feature_id Integer feature ID.
#' @return Invisibly returns \code{TRUE} if a snapshot was seeded, \code{FALSE} otherwise.
#' @keywords internal
seed_initial_annotation_history <- function(con, feature_id) {
  if (is.null(con) || is.null(feature_id) || length(feature_id) == 0 || is.na(feature_id[1])) {
    return(invisible(FALSE))
  }
  if (!("annotation_history" %in% DBI::dbListTables(con))) {
    return(invisible(FALSE))
  }

  f_id <- as.integer(feature_id[1])
  existing <- DBI::dbGetQuery(
    con,
    "SELECT COUNT(*) AS n FROM annotation_history WHERE feature_id = ?",
    params = list(f_id)
  )
  if (nrow(existing) > 0 && existing$n[1] > 0) {
    return(invisible(FALSE))
  }

  feat <- DBI::dbGetQuery(
    con,
    "SELECT feature_id, phage_id, locus_tag, start_pos, end_pos, strand
     FROM features WHERE feature_id = ? LIMIT 1",
    params = list(f_id)
  )
  if (nrow(feat) == 0) {
    return(invisible(FALSE))
  }

  ann <- DBI::dbGetQuery(
    con,
    "SELECT tool_source, product, phrog_id, phrog_category, evalue, bitscore, notes
     FROM annotations
     WHERE feature_id = ?
     ORDER BY is_primary DESC, annotation_id ASC
     LIMIT 1",
    params = list(f_id)
  )

  tool_src <- if (nrow(ann) > 0 && !is.na(ann$tool_source[1]) && nzchar(ann$tool_source[1])) ann$tool_source[1] else "genbank"
  prod_val <- if (nrow(ann) > 0 && !is.na(ann$product[1]) && nzchar(ann$product[1])) ann$product[1] else "hypothetical protein"
  phrog_id_val <- if (nrow(ann) > 0) ann$phrog_id[1] else NA_character_
  phrog_cat_val <- if (nrow(ann) > 0) ann$phrog_category[1] else NA_character_
  eval_val <- if (nrow(ann) > 0) ann$evalue[1] else NA_real_
  bit_val <- if (nrow(ann) > 0) ann$bitscore[1] else NA_real_
  notes_val <- if (nrow(ann) > 0) ann$notes[1] else NA_character_

  DBI::dbExecute(
    con,
    "INSERT INTO annotation_history (
       feature_id, phage_id, locus_tag, action_type, tool_source, product,
       phrog_id, phrog_category, evalue, bitscore, start_pos, end_pos, strand, notes
     ) VALUES (?, ?, ?, 'initial', ?, ?, ?, ?, ?, ?, ?, ?, ?, ?)",
    params = list(
      f_id,
      feat$phage_id[1],
      feat$locus_tag[1],
      tool_src,
      prod_val,
      phrog_id_val,
      phrog_cat_val,
      eval_val,
      bit_val,
      feat$start_pos[1],
      feat$end_pos[1],
      feat$strand[1],
      notes_val
    )
  )

  invisible(TRUE)
}

#' Record an Annotation History Entry
#'
#' @description
#' Internal helper that appends an audit snapshot to \code{annotation_history}.
#' Safely acts as a no-op if the \code{annotation_history} table does not exist.
#'
#' @param con Active DBI connection.
#' @param feature_id Integer feature ID.
#' @param action_type One of \code{'initial'}, \code{'curated'}, \code{'alt_start'},
#'   \code{'phantom_merge'}, \code{'custom_gene'}, or \code{'rewind'}.
#' @param tool_source Annotation tool source string.
#' @param product Functional product description.
#' @param phrog_id Optional PHROG ID.
#' @param phrog_category Optional PHROG category name.
#' @param evalue Optional alignment E-value.
#' @param bitscore Optional alignment bitscore.
#' @param start_pos Optional 0-based start coordinate.
#' @param end_pos Optional 0-based end coordinate.
#' @param strand Optional strand (\code{1L} or \code{-1L}).
#' @param notes Optional audit notes.
#' @return Invisibly returns \code{TRUE} if inserted, \code{FALSE} if skipped.
#' @keywords internal
record_annotation_history <- function(con,
                                      feature_id,
                                      action_type,
                                      tool_source,
                                      product,
                                      phrog_id = NA_character_,
                                      phrog_category = NA_character_,
                                      evalue = NA_real_,
                                      bitscore = NA_real_,
                                      start_pos = NA_integer_,
                                      end_pos = NA_integer_,
                                      strand = NA_integer_,
                                      notes = NA_character_) {
  if (is.null(con) || is.null(feature_id) || length(feature_id) == 0 || is.na(feature_id[1])) {
    return(invisible(FALSE))
  }
  if (!("annotation_history" %in% DBI::dbListTables(con))) {
    return(invisible(FALSE))
  }

  f_id <- as.integer(feature_id[1])
  feat <- DBI::dbGetQuery(
    con,
    "SELECT phage_id, locus_tag FROM features WHERE feature_id = ? LIMIT 1",
    params = list(f_id)
  )
  if (nrow(feat) == 0) {
    return(invisible(FALSE))
  }

  to_chr <- function(x) if (is.null(x) || length(x) == 0 || is.na(x[1])) NA_character_ else as.character(x[1])
  to_num <- function(x) if (is.null(x) || length(x) == 0 || is.na(x[1])) NA_real_ else as.numeric(x[1])
  to_int <- function(x) if (is.null(x) || length(x) == 0 || is.na(x[1])) NA_integer_ else as.integer(x[1])

  tool_val <- to_chr(tool_source)
  if (is.na(tool_val) || !nzchar(trimws(tool_val))) tool_val <- "curated"

  prod_val <- to_chr(product)
  if (is.na(prod_val) || !nzchar(trimws(prod_val))) prod_val <- "hypothetical protein"

  DBI::dbExecute(
    con,
    "INSERT INTO annotation_history (
       feature_id, phage_id, locus_tag, action_type, tool_source, product,
       phrog_id, phrog_category, evalue, bitscore, start_pos, end_pos, strand, notes
     ) VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?)",
    params = list(
      f_id,
      feat$phage_id[1],
      feat$locus_tag[1],
      as.character(action_type[1]),
      tool_val,
      prod_val,
      to_chr(phrog_id),
      to_chr(phrog_category),
      to_num(evalue),
      to_num(bitscore),
      to_int(start_pos),
      to_int(end_pos),
      to_int(strand),
      to_chr(notes)
    )
  )

  invisible(TRUE)
}

#' Query Annotation History for a Feature
#'
#' @param pool Database pool or DBI connection.
#' @param feature_id Integer feature ID.
#' @return A \code{data.frame} of \code{annotation_history} rows ordered by
#'   \code{history_id DESC}, or an empty \code{data.frame()} if the table is
#'   missing or \code{feature_id} is invalid.
#' @export
query_annotation_history <- function(pool, feature_id) {
  if (is.null(pool) || is.null(feature_id) || length(feature_id) == 0 || is.na(feature_id[1])) {
    return(data.frame())
  }

  f_id <- suppressWarnings(as.integer(feature_id[1]))
  if (is.na(f_id) || f_id <= 0L) {
    return(data.frame())
  }

  if (!("annotation_history" %in% DBI::dbListTables(pool))) {
    return(data.frame())
  }

  sql <- "
    SELECT history_id, feature_id, phage_id, locus_tag, action_type, tool_source,
           product, phrog_id, phrog_category, evalue, bitscore,
           start_pos, end_pos, strand, notes, created_at
    FROM annotation_history
    WHERE feature_id = ?
    ORDER BY history_id DESC
  "
  DBI::dbGetQuery(pool, sql, params = list(f_id))
}

#' Rewind a Feature Annotation to a Historical Snapshot
#'
#' @description
#' Restores a feature's coordinates (if non-NA in the snapshot) and primary
#' functional annotation from an \code{annotation_history} entry inside a
#' transaction, and appends a \code{'rewind'} entry to the audit log.
#'
#' @param pool Database pool or DBI connection.
#' @param history_id Integer \code{history_id} to restore.
#' @return Invisibly returns \code{TRUE} on success.
#' @export
rewind_annotation_history <- function(pool, history_id) {
  stopifnot(!is.null(pool), !is.null(history_id), length(history_id) > 0, !is.na(history_id[1]))
  h_id <- as.integer(history_id[1])

  pool::poolWithTransaction(pool, function(con) {
    if (!("annotation_history" %in% DBI::dbListTables(con))) {
      stop("annotation_history table does not exist.")
    }

    hist_row <- DBI::dbGetQuery(
      con,
      "SELECT * FROM annotation_history WHERE history_id = ? LIMIT 1",
      params = list(h_id)
    )
    if (nrow(hist_row) == 0) {
      stop("No annotation_history entry found for history_id: ", h_id)
    }

    f_id <- as.integer(hist_row$feature_id[1])
    seed_initial_annotation_history(con, f_id)

    # Restore coordinates if non-NA
    has_coords <- !is.na(hist_row$start_pos[1]) && !is.na(hist_row$end_pos[1]) &&
      hist_row$end_pos[1] > hist_row$start_pos[1]
    has_strand <- !is.na(hist_row$strand[1]) && hist_row$strand[1] %in% c(1L, -1L)

    if (has_coords && has_strand) {
      DBI::dbExecute(
        con,
        "UPDATE features SET start_pos = ?, end_pos = ?, strand = ? WHERE feature_id = ?",
        params = list(as.integer(hist_row$start_pos[1]), as.integer(hist_row$end_pos[1]), as.integer(hist_row$strand[1]), f_id)
      )
    } else if (has_coords) {
      DBI::dbExecute(
        con,
        "UPDATE features SET start_pos = ?, end_pos = ? WHERE feature_id = ?",
        params = list(as.integer(hist_row$start_pos[1]), as.integer(hist_row$end_pos[1]), f_id)
      )
    } else if (has_strand) {
      DBI::dbExecute(
        con,
        "UPDATE features SET strand = ? WHERE feature_id = ?",
        params = list(as.integer(hist_row$strand[1]), f_id)
      )
    }

    # Reset all primary flags for this feature
    DBI::dbExecute(
      con,
      "UPDATE annotations SET is_primary = 0 WHERE feature_id = ?",
      params = list(f_id)
    )

    valid_tools <- c("pharokka", "phold", "phynteny", "genbank", "consensus", "curated")
    ts <- as.character(hist_row$tool_source[1])
    if (is.na(ts) || !(ts %in% valid_tools)) {
      ts <- "curated"
    }

    phrog_cat <- hist_row$phrog_category[1]
    if (!is.na(phrog_cat) && !nzchar(trimws(phrog_cat))) {
      phrog_cat <- NA_character_
    }

    existing_ann <- DBI::dbGetQuery(
      con,
      "SELECT annotation_id FROM annotations WHERE feature_id = ? AND tool_source = ? ORDER BY annotation_id ASC LIMIT 1",
      params = list(f_id, ts)
    )

    if (nrow(existing_ann) > 0) {
      DBI::dbExecute(
        con,
        "UPDATE annotations
         SET product = ?, phrog_id = ?, phrog_category = ?, evalue = ?, bitscore = ?, notes = ?, is_primary = 1
         WHERE annotation_id = ?",
        params = list(
          hist_row$product[1],
          hist_row$phrog_id[1],
          phrog_cat,
          hist_row$evalue[1],
          hist_row$bitscore[1],
          hist_row$notes[1],
          existing_ann$annotation_id[1]
        )
      )
    } else {
      DBI::dbExecute(
        con,
        "INSERT INTO annotations (
           feature_id, tool_source, product, phrog_id, phrog_category, evalue, bitscore, is_primary, notes
         ) VALUES (?, ?, ?, ?, ?, ?, ?, 1, ?)",
        params = list(
          f_id,
          ts,
          hist_row$product[1],
          hist_row$phrog_id[1],
          phrog_cat,
          hist_row$evalue[1],
          hist_row$bitscore[1],
          hist_row$notes[1]
        )
      )
    }

    target_ts <- if ("created_at" %in% names(hist_row) && !is.na(hist_row$created_at[1]) && nzchar(trimws(as.character(hist_row$created_at[1])))) {
      trimws(as.character(hist_row$created_at[1]))
    } else {
      NA_character_
    }
    rewind_note <- if (!is.na(target_ts)) {
      paste0("Rewound to history #", h_id, " (", hist_row$action_type[1], ", ", target_ts, ")")
    } else {
      paste0("Rewound to history #", h_id, " (", hist_row$action_type[1], ")")
    }
    record_annotation_history(
      con,
      feature_id = f_id,
      action_type = "rewind",
      tool_source = ts,
      product = hist_row$product[1],
      phrog_id = hist_row$phrog_id[1],
      phrog_category = phrog_cat,
      evalue = hist_row$evalue[1],
      bitscore = hist_row$bitscore[1],
      start_pos = hist_row$start_pos[1],
      end_pos = hist_row$end_pos[1],
      strand = hist_row$strand[1],
      notes = rewind_note
    )
    if (has_coords || has_strand) {
      populate_feature_alternative_starts(con, f_id)
    }
  })

  invisible(TRUE)
}

#' Merge or Enrich an Existing Phage with PHANTOM Pipeline Output
#'
#' @description
#' Implements merge/enrich in-place when \code{target_phage_id} (or
#' \code{parsed_bundle$phages$phage_id[1]}) already exists in \code{phages},
#' preserving existing curated annotations and unmatched custom genes while
#' updating PHANTOM annotations, CheckV metadata, safety flags, GC tracks,
#' and gene predictions. Falls back to \code{db_insert_phage_transaction()} if
#' the target phage does not yet exist.
#'
#' @param pool Database pool or DBI connection.
#' @param parsed_bundle List returned by \code{ingest_phantom_dir()}.
#' @param target_phage_id Optional existing \code{phage_id} to merge into.
#' @return Invisibly returns \code{TRUE} on success.
#' @export
db_merge_phantom_phage <- function(pool, parsed_bundle, target_phage_id = NULL) {
  stopifnot(!is.null(pool), !is.null(parsed_bundle), !is.null(parsed_bundle$phages), nrow(parsed_bundle$phages) > 0)

  phage_df <- parsed_bundle$phages[1, , drop = FALSE]
  orig_pid <- as.character(phage_df$phage_id[1])
  p_id <- if (!is.null(target_phage_id) && length(target_phage_id) > 0 && !is.na(target_phage_id[1]) && nzchar(trimws(target_phage_id[1]))) {
    trimws(as.character(target_phage_id[1]))
  } else {
    orig_pid
  }

  existing_phage <- DBI::dbGetQuery(
    pool,
    "SELECT phage_id, topology FROM phages WHERE phage_id = ? LIMIT 1",
    params = list(p_id)
  )

  if (nrow(existing_phage) == 0) {
    phage_df$phage_id[1] <- p_id
    feats <- parsed_bundle$features
    if (!is.null(feats) && nrow(feats) > 0 && "phage_id" %in% colnames(feats)) feats$phage_id <- p_id
    sflags <- parsed_bundle$safety_flags
    if (!is.null(sflags) && nrow(sflags) > 0 && "phage_id" %in% colnames(sflags)) sflags$phage_id <- p_id
    gct <- parsed_bundle$gc_tracks
    if (!is.null(gct) && nrow(gct) > 0 && "phage_id" %in% colnames(gct)) gct$phage_id <- p_id
    gpred <- parsed_bundle$gene_predictions
    if (!is.null(gpred) && nrow(gpred) > 0 && "phage_id" %in% colnames(gpred)) gpred$phage_id <- p_id
    ev <- parsed_bundle$cds_evidence
    if (!is.null(ev) && nrow(ev) > 0 && "genome_id" %in% colnames(ev)) ev$genome_id <- p_id

    return(db_insert_phage_transaction(
      pool = pool,
      phage_df = phage_df,
      features_df = feats,
      annotations_df = parsed_bundle$annotations,
      safety_flags_df = sflags,
      gc_tracks_df = gct,
      phantom_run_df = parsed_bundle$phantom_run,
      gene_predictions_df = gpred,
      cds_evidence_df = ev
    ))
  }

  pool::poolWithTransaction(pool, function(con) {
    # 1. Insert phantom_runs if present and not already recorded
    if (!is.null(parsed_bundle$phantom_run) && nrow(parsed_bundle$phantom_run) > 0) {
      run_df <- parsed_bundle$phantom_run[1, , drop = FALSE]
      run_exists <- DBI::dbGetQuery(
        con,
        "SELECT 1 FROM phantom_runs WHERE run_id = ? LIMIT 1",
        params = list(run_df$run_id[1])
      )
      if (nrow(run_exists) == 0) {
        DBI::dbAppendTable(con, "phantom_runs", run_df)
      }
    }

    # 2. Update phages metadata
    get_col <- function(df, col, default = NA) {
      if (col %in% colnames(df)) df[[col]][1] else default
    }

    new_run_id <- get_col(phage_df, "run_id", NA_character_)
    new_cv_qual <- get_col(phage_df, "checkv_quality", NA_character_)
    new_cv_comp <- get_col(phage_df, "checkv_completeness", NA_real_)
    new_kmer <- get_col(phage_df, "kmer_freq", NA_real_)
    new_notes <- get_col(phage_df, "notes", NA_character_)
    new_genome_seq <- get_col(phage_df, "genome_seq", NA_character_)
    if (!is.na(new_genome_seq) && !nzchar(trimws(new_genome_seq))) {
      new_genome_seq <- NA_character_
    }
    inc_topo <- get_col(phage_df, "topology", "unknown")
    if (is.na(inc_topo) || !(inc_topo %in% c("linear", "circular", "unknown"))) {
      inc_topo <- "unknown"
    }
    final_topo <- if (!is.na(existing_phage$topology[1]) && existing_phage$topology[1] != "unknown") {
      existing_phage$topology[1]
    } else {
      inc_topo
    }

    DBI::dbExecute(
      con,
      "UPDATE phages
       SET run_id = ?, source_type = 'phantom', checkv_quality = ?,
           checkv_completeness = ?, kmer_freq = ?, notes = ?, topology = ?,
           genome_seq = COALESCE(?, genome_seq)
       WHERE phage_id = ?",
      params = list(new_run_id, new_cv_qual, new_cv_comp, new_kmer, new_notes, final_topo, new_genome_seq, p_id)
    )

    # 3. Match incoming features to existing features
    existing_feats <- DBI::dbGetQuery(
      con,
      "SELECT feature_id, locus_tag, start_pos, end_pos, strand FROM features WHERE phage_id = ?",
      params = list(p_id)
    )

    inc_feats <- parsed_bundle$features
    inc_annots <- parsed_bundle$annotations
    locus_to_fid <- list()
    matched_fids <- integer(0)

    valid_annot_cols <- c("feature_id", "tool_source", "product", "phrog_id", "phrog_category",
                          "evalue", "bitscore", "confidence_score", "is_primary", "notes", "metrics_json")
    valid_feat_cols <- c("phage_id", "locus_tag", "feature_type", "start_pos", "end_pos",
                         "strand", "is_partial", "nt_seq", "aa_seq", "gene_symbol")

    if (!is.null(inc_feats) && nrow(inc_feats) > 0) {
      if ("phage_id" %in% colnames(inc_feats)) {
        inc_feats <- inc_feats[inc_feats$phage_id == orig_pid | inc_feats$phage_id == p_id, , drop = FALSE]
      }
      inc_feats$phage_id <- p_id

      for (i in seq_len(nrow(inc_feats))) {
        inc_st <- as.integer(inc_feats$start_pos[i])
        inc_en <- as.integer(inc_feats$end_pos[i])
        inc_str <- as.integer(inc_feats$strand[i])
        inc_lt <- as.character(inc_feats$locus_tag[i])

        avail_mask <- !(existing_feats$feature_id %in% matched_fids)
        coord_hits <- which(
          avail_mask &
            existing_feats$start_pos == inc_st &
            existing_feats$end_pos == inc_en &
            existing_feats$strand == inc_str
        )

        match_idx <- if (length(coord_hits) > 0) {
          coord_hits[1]
        } else {
          lt_hits <- which(avail_mask & existing_feats$locus_tag == inc_lt)
          if (length(lt_hits) > 0) lt_hits[1] else NA_integer_
        }

        # Extract incoming annotations for this feature
        feat_annots <- if (!is.null(inc_annots) && nrow(inc_annots) > 0 && "locus_tag" %in% colnames(inc_annots)) {
          inc_annots[inc_annots$locus_tag == inc_lt, , drop = FALSE]
        } else {
          data.frame()
        }

        if (!is.na(match_idx)) {
          f_id <- as.integer(existing_feats$feature_id[match_idx])
          matched_fids <- c(matched_fids, f_id)
          locus_to_fid[[inc_lt]] <- f_id

          seed_initial_annotation_history(con, f_id)

          curated_rows <- DBI::dbGetQuery(
            con,
            "SELECT annotation_id FROM annotations WHERE feature_id = ? AND tool_source = 'curated' LIMIT 1",
            params = list(f_id)
          )
          has_curated <- nrow(curated_rows) > 0

          # Determine primary incoming call for history snapshot before modifying is_primary
          hist_ann <- if (nrow(feat_annots) > 0) {
            prim_idx <- which(feat_annots$is_primary == 1L)
            if (length(prim_idx) > 0) feat_annots[prim_idx[1], , drop = FALSE] else feat_annots[1, , drop = FALSE]
          } else {
            data.frame()
          }

          if (has_curated) {
            DBI::dbExecute(
              con,
              "UPDATE annotations SET is_primary = CASE WHEN tool_source = 'curated' THEN 1 ELSE 0 END WHERE feature_id = ?",
              params = list(f_id)
            )
            DBI::dbExecute(
              con,
              "DELETE FROM annotations WHERE feature_id = ? AND tool_source IN ('pharokka', 'phold', 'phynteny')",
              params = list(f_id)
            )
            if (nrow(feat_annots) > 0) {
              feat_annots$feature_id <- f_id
              feat_annots$is_primary <- 0L
              keep_a <- intersect(valid_annot_cols, colnames(feat_annots))
              DBI::dbAppendTable(con, "annotations", feat_annots[, keep_a, drop = FALSE])
            }
          } else {
            DBI::dbExecute(
              con,
              "DELETE FROM annotations WHERE feature_id = ? AND tool_source != 'curated'",
              params = list(f_id)
            )
            if (nrow(feat_annots) > 0) {
              feat_annots$feature_id <- f_id
              keep_a <- intersect(valid_annot_cols, colnames(feat_annots))
              DBI::dbAppendTable(con, "annotations", feat_annots[, keep_a, drop = FALSE])
            }
          }

          if (nrow(hist_ann) > 0) {
            record_annotation_history(
              con,
              feature_id = f_id,
              action_type = "phantom_merge",
              tool_source = hist_ann$tool_source[1],
              product = hist_ann$product[1],
              phrog_id = if ("phrog_id" %in% colnames(hist_ann)) hist_ann$phrog_id[1] else NA_character_,
              phrog_category = if ("phrog_category" %in% colnames(hist_ann)) hist_ann$phrog_category[1] else NA_character_,
              evalue = if ("evalue" %in% colnames(hist_ann)) hist_ann$evalue[1] else NA_real_,
              bitscore = if ("bitscore" %in% colnames(hist_ann)) hist_ann$bitscore[1] else NA_real_,
              start_pos = inc_st,
              end_pos = inc_en,
              strand = inc_str,
              notes = if (has_curated) "PHANTOM merge (curated primary preserved)" else "PHANTOM merge"
            )
          }
        } else {
          # Insert unmatched new PHANTOM feature
          row_f <- inc_feats[i, intersect(valid_feat_cols, colnames(inc_feats)), drop = FALSE]
          DBI::dbAppendTable(con, "features", row_f)
          new_fid <- as.integer(DBI::dbGetQuery(con, "SELECT last_insert_rowid() AS id")$id[1])
          locus_to_fid[[inc_lt]] <- new_fid

          if (nrow(feat_annots) > 0) {
            feat_annots$feature_id <- new_fid
            keep_a <- intersect(valid_annot_cols, colnames(feat_annots))
            DBI::dbAppendTable(con, "annotations", feat_annots[, keep_a, drop = FALSE])
          }
        }
      }
    }

    # 4. Refresh safety_flags, gc_tracks, and gene_predictions for p_id
    DBI::dbExecute(con, "DELETE FROM safety_flags WHERE phage_id = ?", params = list(p_id))
    if (!is.null(parsed_bundle$safety_flags) && nrow(parsed_bundle$safety_flags) > 0) {
      sf_df <- parsed_bundle$safety_flags
      if ("flag_id" %in% colnames(sf_df)) sf_df$flag_id <- NULL
      sf_df$phage_id <- p_id
      if ("gene_name" %in% colnames(sf_df) && length(locus_to_fid) > 0) {
        mapped <- vapply(as.character(sf_df$gene_name), function(gn) {
          if (gn %in% names(locus_to_fid)) locus_to_fid[[gn]] else NA_integer_
        }, integer(1))
        sf_df$feature_id <- unname(mapped)
      }
      DBI::dbAppendTable(con, "safety_flags", sf_df)
    }

    DBI::dbExecute(con, "DELETE FROM gc_tracks WHERE phage_id = ?", params = list(p_id))
    if (!is.null(parsed_bundle$gc_tracks) && nrow(parsed_bundle$gc_tracks) > 0) {
      gc_df <- parsed_bundle$gc_tracks
      if ("track_id" %in% colnames(gc_df)) gc_df$track_id <- NULL
      gc_df$phage_id <- p_id
      DBI::dbAppendTable(con, "gc_tracks", gc_df)
    }

    DBI::dbExecute(con, "DELETE FROM gene_predictions WHERE phage_id = ?", params = list(p_id))
    if (!is.null(parsed_bundle$gene_predictions) && nrow(parsed_bundle$gene_predictions) > 0) {
      gp_df <- parsed_bundle$gene_predictions
      if ("prediction_id" %in% colnames(gp_df)) gp_df$prediction_id <- NULL
      gp_df$phage_id <- p_id
      DBI::dbAppendTable(con, "gene_predictions", gp_df)
    }

    if ("cds_evidence" %in% DBI::dbListTables(con)) {
      DBI::dbExecute(con, "DELETE FROM cds_evidence WHERE genome_id = ?", params = list(p_id))
      if (!is.null(parsed_bundle$cds_evidence) && nrow(parsed_bundle$cds_evidence) > 0) {
        ev_df <- parsed_bundle$cds_evidence
        if ("genome_id" %in% colnames(ev_df)) {
          ev_df <- ev_df[ev_df$genome_id == orig_pid | ev_df$genome_id == p_id, , drop = FALSE]
        }
        ev_df$genome_id <- p_id
        valid_ev_cols <- DBI::dbListFields(con, "cds_evidence")
        ev_df <- ev_df[, intersect(valid_ev_cols, colnames(ev_df)), drop = FALSE]
        if (nrow(ev_df) > 0) DBI::dbAppendTable(con, "cds_evidence", ev_df)
      }
    }

    populate_phage_alternative_starts(con, p_id, genome_seq = new_genome_seq)
  })

  invisible(TRUE)
}

#' Query Raw Multi-Tool CDS Evidence for a Genome
#'
#' @param pool Database pool or DBI connection.
#' @param genome_id Character genome/phage ID.
#' @return A data.frame of \code{cds_evidence} rows (or empty data.frame).
#' @export
query_cds_evidence <- function(pool, genome_id) {
  if (is.null(pool) || is.null(genome_id) || !nzchar(trimws(as.character(genome_id[1])))) {
    return(data.frame())
  }
  if (!("cds_evidence" %in% DBI::dbListTables(pool))) {
    return(data.frame())
  }
  DBI::dbGetQuery(
    pool,
    "SELECT * FROM cds_evidence WHERE genome_id = ? ORDER BY start ASC",
    params = list(trimws(as.character(genome_id[1])))
  )
}

#' Query Saved CDS Curations for a Genome
#'
#' @param pool Database pool or DBI connection.
#' @param genome_id Character genome/phage ID.
#' @return A data.frame of \code{cds_curations} rows.
#' @export
query_cds_curations <- function(pool, genome_id) {
  if (is.null(pool) || is.null(genome_id) || !nzchar(trimws(as.character(genome_id[1])))) {
    return(data.frame())
  }
  if (!("cds_curations" %in% DBI::dbListTables(pool))) {
    return(data.frame())
  }
  DBI::dbGetQuery(
    pool,
    "SELECT * FROM cds_curations WHERE genome_id = ?",
    params = list(trimws(as.character(genome_id[1])))
  )
}

#' Save or Update a Manual CDS Curation in cds_curations
#'
#' @param pool Database pool or DBI connection.
#' @param genome_id Character genome/phage ID.
#' @param locus_tag Character locus tag.
#' @param curated_product Curated product description.
#' @param curated_category Curated PHROG functional category.
#' @param curator_note Optional curator note.
#' @return Invisible \code{TRUE} on success.
#' @export
save_cds_curation <- function(pool,
                              genome_id,
                              locus_tag,
                              curated_product,
                              curated_category,
                              curator_note = "") {
  stopifnot(!is.null(pool), !is.null(genome_id), nzchar(trimws(genome_id)))
  stopifnot(!is.null(locus_tag), nzchar(trimws(locus_tag)))
  stopifnot(!is.null(curated_product), nzchar(trimws(curated_product)))

  g_id <- trimws(as.character(genome_id[1]))
  l_tag <- trimws(as.character(locus_tag[1]))
  prod <- trimws(as.character(curated_product[1]))
  cat_val <- if (!is.null(curated_category) && nzchar(trimws(as.character(curated_category[1])))) {
    trimws(as.character(curated_category[1]))
  } else {
    "unknown function"
  }
  note_val <- if (!is.null(curator_note) && !is.na(curator_note[1])) trimws(as.character(curator_note[1])) else ""

  pool::poolWithTransaction(pool, function(con) {
    migrate_cds_consensus_tables(con)
    DBI::dbExecute(
      con,
      "INSERT OR REPLACE INTO cds_curations (genome_id, locus_tag, curated_product, curated_category, curator_note, updated_at)
       VALUES (?, ?, ?, ?, ?, datetime('now'))",
      params = list(g_id, l_tag, prod, cat_val, note_val)
    )
  })
  invisible(TRUE)
}

#' Delete a Manual CDS Curation from cds_curations
#'
#' @param pool Database pool or DBI connection.
#' @param genome_id Character genome/phage ID.
#' @param locus_tag Character locus tag.
#' @return Invisible \code{TRUE} on success.
#' @export
delete_cds_curation <- function(pool, genome_id, locus_tag) {
  if (is.null(pool) || is.null(genome_id) || is.null(locus_tag)) return(invisible(FALSE))
  if (!("cds_curations" %in% DBI::dbListTables(pool))) return(invisible(TRUE))
  DBI::dbExecute(
    pool,
    "DELETE FROM cds_curations WHERE genome_id = ? AND locus_tag = ?",
    params = list(trimws(as.character(genome_id[1])), trimws(as.character(locus_tag[1])))
  )
  invisible(TRUE)
}

#' Update Phage Metadata (ID, Accession, Topology)
#'
#' @description
#' Updates \code{phage_id}, \code{accession}, and/or \code{topology} for a
#' non-NCBI phage inside an atomic transaction. When renaming \code{phage_id},
#' inserts the new parent row, updates child tables (\code{features},
#' \code{safety_flags}, \code{gc_tracks}, \code{gene_predictions}, and
#' \code{annotation_history}), and deletes the old parent row so foreign key
#' constraints remain satisfied.
#'
#' @param pool Database pool or DBI connection.
#' @param old_phage_id Existing phage ID.
#' @param new_phage_id Optional new phage ID.
#' @param new_accession Optional new accession string.
#' @param new_topology Optional new topology (\code{'linear'}, \code{'circular'}, or \code{'unknown'}).
#' @return Invisibly returns \code{TRUE} on success.
#' @export
update_phage_metadata <- function(pool,
                                  old_phage_id,
                                  new_phage_id = NULL,
                                  new_accession = NULL,
                                  new_topology = NULL,
                                  new_host = NULL,
                                  new_organism = NULL) {
  stopifnot(!is.null(pool), !is.null(old_phage_id), nzchar(trimws(old_phage_id)))
  old_pid <- trimws(as.character(old_phage_id[1]))

  topo_val <- NULL
  if (!is.null(new_topology) && length(new_topology) > 0 && !is.na(new_topology[1]) && nzchar(trimws(new_topology[1]))) {
    topo_val <- trimws(as.character(new_topology[1]))
    if (!(topo_val %in% c("linear", "circular", "unknown"))) {
      stop("Invalid topology '", topo_val, "'. Must be one of 'linear', 'circular', 'unknown'.")
    }
  }

  new_pid <- if (!is.null(new_phage_id) && length(new_phage_id) > 0 && !is.na(new_phage_id[1]) && nzchar(trimws(new_phage_id[1]))) {
    trimws(as.character(new_phage_id[1]))
  } else {
    old_pid
  }

  pool::poolWithTransaction(pool, function(con) {
    phage_row <- DBI::dbGetQuery(
      con,
      "SELECT * FROM phages WHERE phage_id = ? LIMIT 1",
      params = list(old_pid)
    )
    if (nrow(phage_row) == 0) {
      stop("No phage found with phage_id: ", old_pid)
    }

    src_type <- as.character(phage_row$source_type[1])
    is_ncbi <- src_type %in% c("ncbi", "ncbi_entrez")

    final_acc <- if (!is.null(new_accession)) {
      if (length(new_accession) == 0 || is.na(new_accession[1]) || !nzchar(trimws(new_accession[1]))) {
        NA_character_
      } else {
        trimws(as.character(new_accession[1]))
      }
    } else {
      phage_row$accession[1]
    }

    final_topo <- if (!is.null(topo_val)) topo_val else phage_row$topology[1]

    existing_host <- if ("host" %in% colnames(phage_row)) phage_row$host[1] else NA_character_
    final_host <- if (!is.null(new_host)) {
      if (length(new_host) == 0 || is.na(new_host[1]) || !nzchar(trimws(new_host[1]))) {
        NA_character_
      } else {
        trimws(as.character(new_host[1]))
      }
    } else {
      existing_host
    }

    existing_org <- if ("organism" %in% colnames(phage_row)) phage_row$organism[1] else "Bacteriophage"
    final_org <- if (!is.null(new_organism)) {
      if (length(new_organism) == 0 || is.na(new_organism[1]) || !nzchar(trimws(new_organism[1]))) {
        existing_org
      } else {
        trimws(as.character(new_organism[1]))
      }
    } else {
      existing_org
    }

    if (is_ncbi) {
      # Allow editing host and organism on NCBI phages, but disallow mutating phage_id/accession/topology
      acc_changed <- !identical(final_acc, phage_row$accession[1])
      topo_changed <- !identical(final_topo, phage_row$topology[1])
      if (new_pid != old_pid || acc_changed || topo_changed) {
        stop("Cannot edit phage_id, accession, or topology for NCBI-sourced phage (source_type = '", src_type, "').")
      }
      if ("host" %in% DBI::dbListFields(con, "phages")) {
        DBI::dbExecute(con, "UPDATE phages SET host = ?, organism = ? WHERE phage_id = ?", params = list(final_host, final_org, old_pid))
      } else {
        DBI::dbExecute(con, "UPDATE phages SET organism = ? WHERE phage_id = ?", params = list(final_org, old_pid))
      }
      return(invisible(TRUE))
    }

    if (new_pid != old_pid) {
      dup_check <- DBI::dbGetQuery(
        con,
        "SELECT 1 FROM phages WHERE phage_id = ? LIMIT 1",
        params = list(new_pid)
      )
      if (nrow(dup_check) > 0) {
        stop("Target phage_id already exists: ", new_pid)
      }

      new_row <- phage_row
      new_row$phage_id[1] <- new_pid
      new_row$accession[1] <- final_acc
      new_row$topology[1] <- final_topo
      if ("organism" %in% colnames(new_row)) new_row$organism[1] <- final_org
      if ("host" %in% colnames(new_row)) new_row$host[1] <- final_host
      DBI::dbAppendTable(con, "phages", new_row)

      child_tables <- c("features", "safety_flags", "gc_tracks", "gene_predictions")
      if ("annotation_history" %in% DBI::dbListTables(con)) {
        child_tables <- c(child_tables, "annotation_history")
      }
      if ("alternative_starts" %in% DBI::dbListTables(con)) {
        child_tables <- c(child_tables, "alternative_starts")
      }
      for (tbl in child_tables) {
        DBI::dbExecute(
          con,
          sprintf("UPDATE %s SET phage_id = ? WHERE phage_id = ?", tbl),
          params = list(new_pid, old_pid)
        )
      }

      DBI::dbExecute(
        con,
        "DELETE FROM phages WHERE phage_id = ?",
        params = list(old_pid)
      )
    } else {
      if ("host" %in% DBI::dbListFields(con, "phages")) {
        DBI::dbExecute(
          con,
          "UPDATE phages SET accession = ?, topology = ?, host = ?, organism = ? WHERE phage_id = ?",
          params = list(final_acc, final_topo, final_host, final_org, old_pid)
        )
      } else {
        DBI::dbExecute(
          con,
          "UPDATE phages SET accession = ?, topology = ?, organism = ? WHERE phage_id = ?",
          params = list(final_acc, final_topo, final_org, old_pid)
        )
      }
    }
  })

  invisible(TRUE)
}

#' Insert a Custom User-Defined Gene Feature
#'
#' @description
#' Validates coordinates and locus tag uniqueness, optionally translates
#' \code{nt_seq} to \code{aa_seq}, inserts a new \code{CDS} feature and primary
#' \code{'curated'} annotation, and records a \code{'custom_gene'} entry in
#' \code{annotation_history}.
#'
#' @param pool Database pool or DBI connection.
#' @param phage_id Target phage ID.
#' @param locus_tag Unique locus tag for the custom gene.
#' @param start_pos 0-based inclusive start coordinate (\code{>= 0}).
#' @param end_pos 0-based exclusive end coordinate (\code{> start_pos}).
#' @param strand Strand orientation (\code{1L} or \code{-1L}).
#' @param product Functional product description (default: \code{"hypothetical protein"}).
#' @param nt_seq Optional nucleotide sequence.
#' @param aa_seq Optional amino acid sequence (auto-translated from \code{nt_seq} if omitted).
#' @param gene_symbol Optional short gene symbol.
#' @return Invisibly returns the newly created \code{feature_id}.
#' @export
#' Suggest a Unique Location-Aware Custom Locus Tag
#'
#' @param pool A \code{pool} or \code{DBI} database connection.
#' @param phage_id Phage identifier.
#' @param start_pos Optional 0-based start coordinate used to place a suffix tag
#'   after the nearest preceding feature.
#' @return Character scalar locus tag guaranteed not to exist in \code{features}.
#' @export
suggest_custom_locus_tag <- function(pool, phage_id, start_pos = NULL) {
  stopifnot(!is.null(pool), !is.null(phage_id), nzchar(trimws(phage_id)))
  p_id <- trimws(as.character(phage_id[1]))

  existing_all <- tryCatch(
    DBI::dbGetQuery(pool, "SELECT locus_tag FROM features")$locus_tag,
    error = function(e) character(0)
  )

  if (!is.null(start_pos) && !is.na(start_pos)) {
    st <- as.integer(start_pos[1])
    prev_df <- tryCatch(
      DBI::dbGetQuery(
        pool,
        "SELECT locus_tag FROM features WHERE phage_id = ? AND start_pos <= ? ORDER BY start_pos DESC LIMIT 1",
        params = list(p_id, st)
      ),
      error = function(e) data.frame()
    )
    if (nrow(prev_df) > 0 && nzchar(trimws(prev_df$locus_tag[1]))) {
      base_tag <- trimws(prev_df$locus_tag[1])
      for (sfx in letters) {
        cand <- paste0(base_tag, sfx)
        if (!(cand %in% existing_all)) return(cand)
      }
    }
  }

  idx <- 1L
  repeat {
    cand <- sprintf("%s_custom_%03d", p_id, idx)
    if (!(cand %in% existing_all)) return(cand)
    idx <- idx + 1L
  }
}

insert_custom_gene <- function(pool,
                               phage_id,
                               locus_tag,
                               start_pos,
                               end_pos,
                               strand = 1L,
                               product = "hypothetical protein",
                               nt_seq = NULL,
                               aa_seq = NULL,
                               gene_symbol = NULL,
                               feature_type = "CDS") {
  stopifnot(!is.null(pool), !is.null(phage_id), nzchar(trimws(phage_id)))
  stopifnot(!is.null(locus_tag), nzchar(trimws(locus_tag)))

  p_id <- trimws(as.character(phage_id[1]))
  l_tag <- trimws(as.character(locus_tag[1]))
  st <- as.integer(start_pos[1])
  en <- as.integer(end_pos[1])
  str_val <- as.integer(strand[1])
  ft_val <- if (!is.null(feature_type) && nzchar(trimws(as.character(feature_type[1])))) {
    trimws(as.character(feature_type[1]))
  } else {
    "CDS"
  }
  valid_fts <- c("CDS", "tRNA", "tmRNA", "CRISPR", "repeat_region")
  if (!(ft_val %in% valid_fts)) {
    stop("Invalid feature_type '", ft_val, "'. Must be one of: ", paste(valid_fts, collapse = ", "), ".")
  }

  if (is.na(st) || is.na(en) || st < 0L || en <= st) {
    stop("Invalid coordinates: require 0 <= start_pos < end_pos.")
  }
  if (is.na(str_val) || !(str_val %in% c(1L, -1L))) {
    stop("Invalid strand: must be 1 or -1.")
  }

  nt_val <- if (!is.null(nt_seq) && length(nt_seq) > 0 && !is.na(nt_seq[1]) && nzchar(trimws(nt_seq[1]))) {
    lines <- strsplit(as.character(nt_seq[1]), "\r?\n")[[1]]
    lines <- lines[!grepl("^\\s*>", lines)]
    cleaned_nt <- toupper(gsub("[^A-Za-z]", "", paste(lines, collapse = "")))
    if (nzchar(cleaned_nt)) cleaned_nt else NA_character_
  } else {
    NA_character_
  }

  # Auto-extract nt_seq from genome sequence if not explicitly provided
  gseq <- tryCatch(load_phage_genome_seq(pool, p_id), error = function(e) NULL)
  if (is.na(nt_val)) {
    if (!is.null(gseq) && length(gseq) == 1 && !is.na(gseq) && nzchar(gseq)) {
      gseq_len <- nchar(gseq)
      if (en <= gseq_len) {
        sub_nt <- substr(gseq, st + 1L, en)
      } else if (st < gseq_len && (en - st) <= gseq_len) {
        # Circular origin-spanning slice
        tail_part <- substr(gseq, st + 1L, gseq_len)
        head_part <- substr(gseq, 1L, en - gseq_len)
        sub_nt <- paste0(tail_part, head_part)
      } else {
        sub_nt <- ""
      }
      if (nzchar(sub_nt)) {
        if (str_val == -1L) {
          sub_nt <- reverse_complement_dna(sub_nt)
        }
        nt_val <- toupper(sub_nt)
      }
    }
  }

  aa_val <- if (!is.null(aa_seq) && length(aa_seq) > 0 && !is.na(aa_seq[1]) && nzchar(trimws(aa_seq[1]))) {
    trimws(as.character(aa_seq[1]))
  } else {
    NA_character_
  }

  if (identical(ft_val, "CDS") && is.na(aa_val) && !is.na(nt_val)) {
    translated <- translate_dna(nt_val, start_is_methionine = TRUE)
    if (nzchar(translated)) aa_val <- translated
  }

  prod_val <- if (!is.null(product) && length(product) > 0 && !is.na(product[1]) && nzchar(trimws(product[1]))) {
    trimws(as.character(product[1]))
  } else {
    "hypothetical protein"
  }

  phrog_cat <- if (identical(ft_val, "CDS") && exists("infer_phrog_category", mode = "function")) {
    infer_phrog_category(prod_val)
  } else {
    "unknown function"
  }

  gene_sym <- if (!is.null(gene_symbol) && length(gene_symbol) > 0 && !is.na(gene_symbol[1]) && nzchar(trimws(gene_symbol[1]))) {
    trimws(as.character(gene_symbol[1]))
  } else {
    NA_character_
  }

  new_fid <- NA_integer_

  pool::poolWithTransaction(pool, function(con) {
    phage_row <- DBI::dbGetQuery(
      con,
      "SELECT length_bp, topology FROM phages WHERE phage_id = ? LIMIT 1",
      params = list(p_id)
    )
    if (nrow(phage_row) == 0) {
      stop("No phage found with phage_id: ", p_id)
    }

    g_len <- suppressWarnings(as.integer(phage_row$length_bp[1]))
    if (!is.null(gseq) && length(gseq) == 1 && !is.na(gseq) && nzchar(gseq)) {
      g_len <- if (is.na(g_len) || g_len <= 0L) nchar(gseq) else min(g_len, nchar(gseq))
    }
    is_circular <- !is.na(phage_row$topology[1]) && identical(tolower(trimws(phage_row$topology[1])), "circular")
    if (!is.na(g_len) && g_len > 0L) {
      if (is_circular) {
        if (st >= g_len || (en - st) > g_len) {
          stop(sprintf("Invalid circular coordinates: start_pos (%d) must be < genome_length (%d) and span <= %d bp.", st, g_len, g_len))
        }
      } else if (en > g_len) {
        stop(sprintf("Invalid coordinates: end_pos (%d) exceeds genome length (%d bp).", en, g_len))
      }
    }

    lt_exists <- DBI::dbGetQuery(
      con,
      "SELECT 1 FROM features WHERE locus_tag = ? LIMIT 1",
      params = list(l_tag)
    )
    if (nrow(lt_exists) > 0) {
      stop("Locus tag already exists in features: ", l_tag)
    }

    DBI::dbExecute(
      con,
      "INSERT INTO features (
         phage_id, locus_tag, feature_type, start_pos, end_pos, strand,
         is_partial, nt_seq, aa_seq, gene_symbol
       ) VALUES (?, ?, ?, ?, ?, ?, 0, ?, ?, ?)",
      params = list(p_id, l_tag, ft_val, st, en, str_val, nt_val, aa_val, gene_sym)
    )

    new_fid <<- as.integer(DBI::dbGetQuery(con, "SELECT last_insert_rowid() AS id")$id[1])

    DBI::dbExecute(
      con,
      "INSERT INTO annotations (feature_id, tool_source, product, phrog_category, is_primary, notes)
       VALUES (?, 'curated', ?, ?, 1, 'Custom gene added by user')",
      params = list(new_fid, prod_val, phrog_cat)
    )

    record_annotation_history(
      con,
      feature_id = new_fid,
      action_type = "custom_gene",
      tool_source = "curated",
      product = prod_val,
      phrog_category = phrog_cat,
      start_pos = st,
      end_pos = en,
      strand = str_val,
      notes = "Custom gene added by user"
    )
    if (identical(ft_val, "CDS")) {
      populate_feature_alternative_starts(con, new_fid, genome_seq = gseq)
    }
  })

  invisible(new_fid)
}

#' Delete a Phage Isolate and All Associated Records
#'
#' @param pool A \code{pool} or \code{DBI} database connection.
#' @param phage_id Phage identifier to delete.
#' @return Invisible \code{TRUE} on success.
#' @export
db_delete_phage <- function(pool, phage_id) {
  stopifnot(!is.null(pool), !is.null(phage_id), nzchar(trimws(phage_id)))
  p_id <- trimws(as.character(phage_id[1]))

  pool::poolWithTransaction(pool, function(con) {
    exists_row <- DBI::dbGetQuery(
      con,
      "SELECT 1 FROM phages WHERE phage_id = ? LIMIT 1",
      params = list(p_id)
    )
    if (nrow(exists_row) == 0) {
      stop("No phage found with phage_id: ", p_id)
    }

    DBI::dbExecute(con, "PRAGMA foreign_keys = ON;")
    if ("annotation_history" %in% DBI::dbListTables(con)) {
      DBI::dbExecute(con, "DELETE FROM annotation_history WHERE phage_id = ?", params = list(p_id))
    }
    DBI::dbExecute(
      con,
      "DELETE FROM annotations WHERE feature_id IN (SELECT feature_id FROM features WHERE phage_id = ?)",
      params = list(p_id)
    )
    DBI::dbExecute(con, "DELETE FROM safety_flags WHERE phage_id = ?", params = list(p_id))
    DBI::dbExecute(con, "DELETE FROM gc_tracks WHERE phage_id = ?", params = list(p_id))
    if ("gene_predictions" %in% DBI::dbListTables(con)) {
      DBI::dbExecute(con, "DELETE FROM gene_predictions WHERE phage_id = ?", params = list(p_id))
    }
    DBI::dbExecute(con, "DELETE FROM features WHERE phage_id = ?", params = list(p_id))
    DBI::dbExecute(con, "DELETE FROM phages WHERE phage_id = ?", params = list(p_id))
  })

  invisible(TRUE)
}

#' Switch Primary Annotation to a Specific Tool Source
#'
#' @param pool A \code{pool} or \code{DBI} database connection.
#' @param feature_id Integer feature ID.
#' @param tool_source Character tool source name (e.g. \code{"pharokka"}, \code{"phold"}, \code{"phynteny"}, \code{"genbank"}).
#' @return Invisible \code{TRUE} on success.
#' @export
set_primary_tool_annotation <- function(pool, feature_id, tool_source) {
  stopifnot(!is.null(pool), !is.null(feature_id), !is.na(feature_id), !is.null(tool_source), nzchar(trimws(tool_source)))
  f_id <- as.integer(feature_id[1])
  t_src <- tolower(trimws(as.character(tool_source[1])))

  pool::poolWithTransaction(pool, function(con) {
    feat_row <- DBI::dbGetQuery(
      con,
      "SELECT feature_id, start_pos, end_pos, strand FROM features WHERE feature_id = ? LIMIT 1",
      params = list(f_id)
    )
    if (nrow(feat_row) == 0) {
      stop("No feature found with feature_id: ", f_id)
    }

    target <- DBI::dbGetQuery(
      con,
      "SELECT * FROM annotations WHERE feature_id = ? AND LOWER(tool_source) = ? LIMIT 1",
      params = list(f_id, t_src)
    )
    if (nrow(target) == 0) {
      stop("No annotation found for tool_source '", t_src, "' on feature_id ", f_id)
    }

    seed_initial_annotation_history(con, f_id)

    DBI::dbExecute(con, "UPDATE annotations SET is_primary = 0 WHERE feature_id = ?", params = list(f_id))
    DBI::dbExecute(con, "UPDATE annotations SET is_primary = 1 WHERE annotation_id = ?", params = list(target$annotation_id[1]))

    record_annotation_history(
      con,
      feature_id = f_id,
      action_type = "curated",
      tool_source = target$tool_source[1],
      product = target$product[1],
      phrog_id = target$phrog_id[1],
      phrog_category = target$phrog_category[1],
      evalue = target$evalue[1],
      bitscore = target$bitscore[1],
      start_pos = feat_row$start_pos[1],
      end_pos = feat_row$end_pos[1],
      strand = feat_row$strand[1],
      notes = paste("Switched primary call to", target$tool_source[1])
    )
  })

  invisible(TRUE)
}

#' Populate Precomputed Alternative Starts & RBS for a Single Feature
#'
#' @param con Database connection or pool.
#' @param feature_id Integer feature ID.
#' @param genome_seq Optional pre-loaded genome sequence string.
#' @return Invisibly returns the number of rows inserted.
#' @export
populate_feature_alternative_starts <- function(con, feature_id, genome_seq = NULL) {
  if (is.null(con) || is.null(feature_id) || length(feature_id) == 0 || is.na(feature_id[1])) {
    return(invisible(0L))
  }
  if (!("alternative_starts" %in% DBI::dbListTables(con))) {
    return(invisible(0L))
  }

  f_id <- as.integer(feature_id[1])
  feat <- DBI::dbGetQuery(
    con,
    "SELECT feature_id, phage_id, feature_type, start_pos, end_pos, strand, nt_seq
     FROM features WHERE feature_id = ? LIMIT 1",
    params = list(f_id)
  )
  DBI::dbExecute(con, "DELETE FROM alternative_starts WHERE feature_id = ?", params = list(f_id))

  if (nrow(feat) == 0 || is.na(feat$feature_type[1]) || feat$feature_type[1] != "CDS") {
    return(invisible(0L))
  }

  gseq <- if (!is.null(genome_seq) && !is.na(genome_seq[1]) && nzchar(genome_seq[1])) {
    genome_seq[1]
  } else {
    tryCatch(load_phage_genome_seq(con, feat$phage_id[1]), error = function(e) NULL)
  }

  nt_val <- if (!is.na(feat$nt_seq[1])) feat$nt_seq[1] else ""
  alt_df <- tryCatch(
    find_alternative_starts(
      nt_seq = nt_val,
      current_start = feat$start_pos[1],
      current_end = feat$end_pos[1],
      strand = feat$strand[1],
      genome_seq = gseq,
      window_bp = Inf
    ),
    error = function(e) data.frame()
  )
  if (!is.data.frame(alt_df) || nrow(alt_df) == 0) {
    return(invisible(0L))
  }

  ins_df <- data.frame(
    feature_id = rep(f_id, nrow(alt_df)),
    phage_id = rep(as.character(feat$phage_id[1]), nrow(alt_df)),
    is_current = as.integer(isTRUE(alt_df$is_current) | alt_df$is_current == 1L),
    codon = as.character(alt_df$codon),
    pos = as.integer(alt_df$pos),
    offset_bp = as.integer(alt_df$offset_bp),
    protein_len = as.integer(alt_df$protein_len),
    rbs_motif = as.character(alt_df$rbs_motif),
    rbs_spacer = as.integer(alt_df$rbs_spacer),
    rbs_quality = as.character(alt_df$rbs_quality),
    rbs_start = as.integer(alt_df$rbs_start),
    rbs_end = as.integer(alt_df$rbs_end),
    aa_seq = as.character(alt_df$aa_seq),
    stringsAsFactors = FALSE
  )
  DBI::dbAppendTable(con, "alternative_starts", ins_df)
  invisible(nrow(ins_df))
}

#' Populate Precomputed Alternative Starts & RBS for an Entire Phage
#'
#' @param con Database connection or pool.
#' @param phage_id Character phage ID.
#' @param genome_seq Optional pre-loaded genome sequence string.
#' @return Invisibly returns the total number of rows inserted.
#' @export
populate_phage_alternative_starts <- function(con, phage_id, genome_seq = NULL) {
  if (is.null(con) || is.null(phage_id) || !nzchar(trimws(as.character(phage_id[1])))) {
    return(invisible(0L))
  }
  if (!("alternative_starts" %in% DBI::dbListTables(con))) {
    return(invisible(0L))
  }

  p_id <- as.character(phage_id[1])
  feats <- DBI::dbGetQuery(
    con,
    "SELECT feature_id, phage_id, start_pos, end_pos, strand, nt_seq
     FROM features WHERE phage_id = ? AND feature_type = 'CDS'
     ORDER BY start_pos ASC",
    params = list(p_id)
  )
  DBI::dbExecute(con, "DELETE FROM alternative_starts WHERE phage_id = ?", params = list(p_id))

  if (nrow(feats) == 0) {
    return(invisible(0L))
  }

  gseq <- if (!is.null(genome_seq) && !is.na(genome_seq[1]) && nzchar(genome_seq[1])) {
    genome_seq[1]
  } else {
    tryCatch(load_phage_genome_seq(con, p_id), error = function(e) NULL)
  }

  all_rows <- vector("list", nrow(feats))
  for (i in seq_len(nrow(feats))) {
    nt_val <- if (!is.na(feats$nt_seq[i])) feats$nt_seq[i] else ""
    alt_df <- tryCatch(
      find_alternative_starts(
        nt_seq = nt_val,
        current_start = feats$start_pos[i],
        current_end = feats$end_pos[i],
        strand = feats$strand[i],
        genome_seq = gseq,
        window_bp = Inf
      ),
      error = function(e) data.frame()
    )
    if (is.data.frame(alt_df) && nrow(alt_df) > 0) {
      all_rows[[i]] <- data.frame(
        feature_id = rep(as.integer(feats$feature_id[i]), nrow(alt_df)),
        phage_id = rep(p_id, nrow(alt_df)),
        is_current = as.integer(as.logical(alt_df$is_current)),
        codon = as.character(alt_df$codon),
        pos = as.integer(alt_df$pos),
        offset_bp = as.integer(alt_df$offset_bp),
        protein_len = as.integer(alt_df$protein_len),
        rbs_motif = as.character(alt_df$rbs_motif),
        rbs_spacer = as.integer(alt_df$rbs_spacer),
        rbs_quality = as.character(alt_df$rbs_quality),
        rbs_start = as.integer(alt_df$rbs_start),
        rbs_end = as.integer(alt_df$rbs_end),
        aa_seq = as.character(alt_df$aa_seq),
        stringsAsFactors = FALSE
      )
    }
  }

  non_empty <- Filter(Negate(is.null), all_rows)
  if (length(non_empty) == 0) {
    return(invisible(0L))
  }
  combined <- do.call(rbind, non_empty)
  DBI::dbAppendTable(con, "alternative_starts", combined)
  invisible(nrow(combined))
}

#' Query Saved Alternative Starts & RBS for a Feature
#'
#' @param pool Database pool or DBI connection.
#' @param feature_id Integer feature ID.
#' @return A data.frame matching \code{find_alternative_starts()} schema.
#' @export
query_feature_alternative_starts <- function(pool, feature_id) {
  if (is.null(pool) || is.null(feature_id) || length(feature_id) == 0 || is.na(feature_id[1])) {
    return(data.frame())
  }
  f_id <- suppressWarnings(as.integer(feature_id[1]))
  if (is.na(f_id) || f_id <= 0L) return(data.frame())
  if (!("alternative_starts" %in% DBI::dbListTables(pool))) {
    return(data.frame())
  }

  sql <- "
    SELECT is_current, codon, pos, offset_bp, protein_len,
           rbs_motif, rbs_spacer, rbs_quality, rbs_start, rbs_end, aa_seq
    FROM alternative_starts
    WHERE feature_id = ?
    ORDER BY protein_len DESC, offset_bp DESC
  "
  df <- DBI::dbGetQuery(pool, sql, params = list(f_id))
  if (nrow(df) == 0) {
    populate_feature_alternative_starts(pool, f_id)
    df <- DBI::dbGetQuery(pool, sql, params = list(f_id))
  }
  if (nrow(df) > 0) {
    df$is_current <- as.logical(df$is_current)
  }
  df
}

#' Query Saved Alternative Start Summary Counts for All Features in a Phage
#'
#' @param pool Database pool or DBI connection.
#' @param phage_id Character phage ID.
#' @return A data.frame with \code{feature_id}, \code{n_alt}, and \code{has_upstream}.
#' @export
query_phage_alt_start_summary <- function(pool, phage_id) {
  if (is.null(pool) || is.null(phage_id) || !nzchar(trimws(as.character(phage_id[1])))) {
    return(data.frame(feature_id = integer(0), n_alt = integer(0), has_upstream = integer(0)))
  }
  if (!("alternative_starts" %in% DBI::dbListTables(pool))) {
    return(data.frame(feature_id = integer(0), n_alt = integer(0), has_upstream = integer(0)))
  }

  p_id <- as.character(phage_id[1])
  existing_n <- DBI::dbGetQuery(
    pool,
    "SELECT COUNT(*) AS n FROM alternative_starts WHERE phage_id = ?",
    params = list(p_id)
  )$n[1]

  if (is.na(existing_n) || existing_n == 0L) {
    populate_phage_alternative_starts(pool, p_id)
  }

  DBI::dbGetQuery(
    pool,
    "SELECT feature_id,
            SUM(CASE WHEN is_current = 0 THEN 1 ELSE 0 END) AS n_alt,
            MAX(CASE WHEN is_current = 0 AND offset_bp > 0 THEN 1 ELSE 0 END) AS has_upstream
     FROM alternative_starts
     WHERE phage_id = ?
     GROUP BY feature_id",
    params = list(p_id)
  )
}
