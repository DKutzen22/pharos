# Unified Feature Flagging & Review Resolution Engine
# Single source of truth for biosafety, alternative-start, tool-disagreement,
# sequence QC, and unannotated hypothetical flags across Catalog, Table, and Inspector.

#' Ensure the feature_flag_reviews Table Exists
#'
#' @param con A DBI connection or pool.
#' @return Invisible \code{TRUE}.
#' @export
ensure_flag_reviews_table <- function(con) {
  if (is.null(con)) return(invisible(FALSE))
  DBI::dbExecute(
    con,
    "CREATE TABLE IF NOT EXISTS feature_flag_reviews (
       review_id  INTEGER PRIMARY KEY AUTOINCREMENT,
       feature_id INTEGER NOT NULL,
       phage_id   TEXT NOT NULL,
       flag_key   TEXT NOT NULL,
       notes      TEXT,
       created_at TEXT DEFAULT CURRENT_TIMESTAMP,
       UNIQUE(feature_id, flag_key)
     )"
  )
  invisible(TRUE)
}

#' Dismiss / Acknowledge a Feature Flag
#'
#' @param pool A DBI pool or connection.
#' @param feature_id Integer feature ID.
#' @param phage_id Character phage ID.
#' @param flag_key Flag key (\code{"biosafety"}, \code{"longer_alt_start"},
#'   \code{"tool_disagreement"}, \code{"seq_qc"}, \code{"hypothetical"}, or \code{"all"}).
#' @param notes Optional review note.
#' @return Invisible \code{TRUE}.
#' @export
dismiss_feature_flag <- function(pool, feature_id, phage_id, flag_key = "all", notes = NULL) {
  stopifnot(!is.null(pool), !is.null(feature_id), !is.null(phage_id), nzchar(trimws(flag_key)))
  f_id <- as.integer(feature_id[1])
  p_id <- as.character(phage_id[1])
  k <- tolower(trimws(as.character(flag_key[1])))
  note_val <- if (is.null(notes) || !nzchar(trimws(as.character(notes[1])))) "" else trimws(as.character(notes[1]))

  pool::poolWithTransaction(pool, function(con) {
    ensure_flag_reviews_table(con)
    DBI::dbExecute(
      con,
      "INSERT OR REPLACE INTO feature_flag_reviews (feature_id, phage_id, flag_key, notes)
       VALUES (?, ?, ?, ?)",
      params = list(f_id, p_id, k, note_val)
    )
  })
  invisible(TRUE)
}

#' Normalize Annotation Product Text for Disagreement Comparison
#'
#' @param x Character vector of product descriptions.
#' @return Normalized lowercase character vector stripped of punctuation and extra whitespace.
#' @export
normalize_flag_product <- function(x) {
  if (is.null(x) || length(x) == 0) return(character(0))
  out <- tolower(trimws(ifelse(is.na(x), "", as.character(x))))
  out <- gsub("[^a-z0-9]+", " ", out)
  trimws(gsub("\\s+", " ", out))
}

#' Evaluate Sequence QC Issues for a Single Feature
#'
#' @param feature_type Character feature type (only \code{"CDS"} is checked).
#' @param nt_seq Coding nucleotide sequence.
#' @param aa_seq Amino acid sequence.
#' @return Character vector of human-readable QC issue messages.
#' @export
evaluate_feature_seq_qc <- function(feature_type, nt_seq, aa_seq) {
  if (is.null(feature_type) || is.na(feature_type) || !identical(toupper(trimws(feature_type[1])), "CDS")) {
    return(character(0))
  }
  issues <- character(0)

  nt_clean <- if (!is.null(nt_seq) && !is.na(nt_seq[1])) toupper(gsub("[^A-Za-z]", "", as.character(nt_seq[1]))) else ""
  if (nchar(nt_clean) >= 3L) {
    start_codon <- substr(nt_clean, 1L, 3L)
    if (!(start_codon %in% c("ATG", "GTG", "TTG"))) {
      issues <- c(issues, sprintf("Non-canonical start codon (%s)", start_codon))
    }
    if ((nchar(nt_clean) %% 3L) != 0L) {
      issues <- c(issues, sprintf("CDS length (%d bp) is not a multiple of 3", nchar(nt_clean)))
    }
  }

  aa_clean <- if (!is.null(aa_seq) && !is.na(aa_seq[1])) toupper(trimws(as.character(aa_seq[1]))) else ""
  if (nzchar(aa_clean)) {
    aa_no_term <- sub("\\*$", "", aa_clean)
    if (grepl("\\*", aa_no_term, fixed = FALSE)) {
      issues <- c(issues, "Internal stop codon (*) detected in protein sequence")
    }
    if (nchar(aa_no_term) > 0L && nchar(aa_no_term) < 30L) {
      issues <- c(issues, sprintf("Very short CDS (%d aa < 30 aa)", nchar(aa_no_term)))
    }
  }

  issues
}

#' Compute Unified Feature Flags for All Features in a Phage
#'
#' @param pool Database pool or DBI connection.
#' @param phage_id Character phage ID.
#' @param features_df Data frame of features (must include \code{feature_id},
#'   \code{feature_type}, \code{product}, and optionally \code{nt_seq},
#'   \code{aa_seq}, \code{flag_type}, \code{safety_severity}).
#' @return A named list keyed by \code{as.character(feature_id)}, each element
#'   containing \code{flag_keys}, \code{flag_count}, \code{seq_qc_issues}, and
#'   \code{has_manual_decision}.
#' @export
compute_phage_feature_flags <- function(pool, phage_id, features_df) {
  out <- list()
  if (is.null(pool) || is.null(features_df) || nrow(features_df) == 0) {
    return(out)
  }

  p_id <- as.character(phage_id[1])
  tables <- tryCatch(DBI::dbListTables(pool), error = function(e) character(0))

  # 1. Dismissed/reviewed flags
  reviews_map <- list()
  if ("feature_flag_reviews" %in% tables) {
    rev_df <- tryCatch(
      DBI::dbGetQuery(pool, "SELECT feature_id, flag_key FROM feature_flag_reviews WHERE phage_id = ?", params = list(p_id)),
      error = function(e) data.frame()
    )
    if (nrow(rev_df) > 0) {
      for (r in seq_len(nrow(rev_df))) {
        fk <- as.character(rev_df$feature_id[r])
        reviews_map[[fk]] <- unique(c(reviews_map[[fk]], tolower(rev_df$flag_key[r])))
      }
    }
  }

  # 2. Alternative start summary
  alt_summary_df <- tryCatch(
    query_phage_alt_start_summary(pool, p_id),
    error = function(e) data.frame(feature_id = integer(0), n_alt = integer(0), has_upstream = integer(0))
  )
  alt_upstream_ids <- if (nrow(alt_summary_df) > 0) {
    as.character(alt_summary_df$feature_id[!is.na(alt_summary_df$has_upstream) & alt_summary_df$has_upstream > 0L])
  } else {
    character(0)
  }

  # 3. Annotation history (curated + alt_start resolutions)
  curated_hist_ids <- character(0)
  alt_start_hist_ids <- character(0)
  if ("annotation_history" %in% tables) {
    hist_df <- tryCatch(
      DBI::dbGetQuery(pool, "SELECT DISTINCT feature_id, action_type FROM annotation_history WHERE phage_id = ?", params = list(p_id)),
      error = function(e) data.frame()
    )
    if (nrow(hist_df) > 0) {
      curated_hist_ids <- as.character(hist_df$feature_id[hist_df$action_type == "curated"])
      alt_start_hist_ids <- as.character(hist_df$feature_id[hist_df$action_type == "alt_start"])
    }
  }

  # 4. Multi-tool annotations for disagreement + curated checks
  ann_df <- tryCatch(
    DBI::dbGetQuery(
      pool,
      "SELECT a.feature_id, a.tool_source, a.product, a.phrog_category
       FROM annotations a
       JOIN features f ON a.feature_id = f.feature_id
       WHERE f.phage_id = ? AND LOWER(a.tool_source) IN ('pharokka', 'phold', 'phynteny', 'curated')",
      params = list(p_id)
    ),
    error = function(e) data.frame()
  )
  curated_annot_ids <- if (nrow(ann_df) > 0) {
    as.character(unique(ann_df$feature_id[tolower(ann_df$tool_source) == "curated"]))
  } else {
    character(0)
  }
  resolved_annot_ids <- unique(c(curated_hist_ids, curated_annot_ids))

  disagree_ids <- character(0)
  tool_ann <- if (nrow(ann_df) > 0) {
    ann_df[tolower(ann_df$tool_source) %in% c("pharokka", "phold", "phynteny"), , drop = FALSE]
  } else {
    data.frame()
  }
  if (nrow(tool_ann) > 0) {
    tool_ann$norm_prod <- normalize_flag_product(tool_ann$product)
    tool_ann$norm_cat <- tolower(trimws(ifelse(is.na(tool_ann$phrog_category), "", tool_ann$phrog_category)))
    is_hypo <- !nzchar(tool_ann$norm_prod) | grepl("hypothetical|unknown|uncharacterized", tool_ann$norm_prod, ignore.case = TRUE)
    valid_ann <- tool_ann[!is_hypo & !(as.character(tool_ann$feature_id) %in% resolved_annot_ids), , drop = FALSE]
    if (nrow(valid_ann) > 0) {
      split_f <- split(valid_ann, valid_ann$feature_id)
      disagree_ids <- names(split_f)[vapply(split_f, function(sub_df) {
        if (length(unique(tolower(sub_df$tool_source))) < 2L) return(FALSE)
        prod_diff <- length(unique(sub_df$norm_prod)) >= 2L
        cats <- unique(sub_df$norm_cat[nzchar(sub_df$norm_cat) & sub_df$norm_cat != "unknown function"])
        cat_diff <- length(cats) >= 2L
        prod_diff || cat_diff
      }, logical(1))]
    }
  }

  is_dismissed <- function(fid_str, key) {
    revs <- reviews_map[[fid_str]]
    !is.null(revs) && (key %in% revs || "all" %in% revs)
  }

  for (i in seq_len(nrow(features_df))) {
    fid_str <- as.character(features_df$feature_id[i])
    ft <- if ("feature_type" %in% names(features_df)) features_df$feature_type[i] else "CDS"
    prod <- if ("product" %in% names(features_df)) features_df$product[i] else ""
    nt_s <- if ("nt_seq" %in% names(features_df)) features_df$nt_seq[i] else NA_character_
    aa_s <- if ("aa_seq" %in% names(features_df)) features_df$aa_seq[i] else NA_character_
    sf_type <- if ("flag_type" %in% names(features_df)) features_df$flag_type[i] else NA_character_

    keys <- character(0)
    if (!is.na(sf_type) && nzchar(sf_type) && !is_dismissed(fid_str, "biosafety")) {
      keys <- c(keys, "biosafety")
    }
    if (!is.na(ft) && identical(toupper(trimws(ft)), "CDS") &&
        (fid_str %in% alt_upstream_ids) &&
        !(fid_str %in% alt_start_hist_ids) &&
        !is_dismissed(fid_str, "longer_alt_start")) {
      keys <- c(keys, "longer_alt_start")
    }
    if ((fid_str %in% disagree_ids) && !is_dismissed(fid_str, "tool_disagreement")) {
      keys <- c(keys, "tool_disagreement")
    }
    qc_issues <- evaluate_feature_seq_qc(ft, nt_s, aa_s)
    if (length(qc_issues) > 0 && !is_dismissed(fid_str, "seq_qc")) {
      keys <- c(keys, "seq_qc")
    }
    norm_primary <- normalize_flag_product(prod)
    is_primary_hypo <- !nzchar(norm_primary) || grepl("hypothetical|unknown|uncharacterized", norm_primary, ignore.case = TRUE)
    if (!is.na(ft) && identical(toupper(trimws(ft)), "CDS") &&
        is_primary_hypo &&
        !(fid_str %in% resolved_annot_ids) &&
        !is_dismissed(fid_str, "hypothetical")) {
      keys <- c(keys, "hypothetical")
    }

    out[[fid_str]] <- list(
      flag_keys = keys,
      flag_count = length(keys),
      seq_qc_issues = qc_issues,
      has_manual_decision = (fid_str %in% resolved_annot_ids)
    )
  }

  out
}
