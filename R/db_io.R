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
                                        gene_predictions_df = NULL) {
  stopifnot(!is.null(phage_df), nrow(phage_df) > 0)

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
    SELECT p.phage_id, p.accession, p.organism, p.length_bp, p.gc_content,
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
    sql <- paste0(sql, " AND (p.phage_id LIKE ? OR p.organism LIKE ? OR p.accession LIKE ?)")
    term_pattern <- paste0("%", trimws(search_term), "%")
    params <- c(params, list(term_pattern, term_pattern, term_pattern))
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
#' @return A data.frame of annotations ordered by is_primary DESC, tool_source ASC.
#' @export
query_annotations_by_locus <- function(pool, locus_tag) {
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
    ORDER BY a.is_primary DESC, a.annotation_id ASC
  "
  DBI::dbGetQuery(pool, sql, params = list(trimws(locus_tag)))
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
