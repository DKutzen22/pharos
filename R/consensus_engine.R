# Dynamic Multi-Tool Annotation Consensus Engine
# Vectorized 9-state priority cascade resolving Pharokka, Phold, Phynteny,
# safety overrides, and manual curations in memory.

#' Default Configuration for Dynamic CDS Consensus
#'
#' @return A named list of default consensus thresholds and flags.
#' @export
default_consensus_config <- function() {
  list(
    pk_max_evalue = 1e-10,
    pk_min_qcov = 70.0,
    pk_high_pident = 35.0,
    ph_allowed_tiers = c("high", "medium"),
    py_min_conf = 0.80,
    allow_low_fold_synteny = TRUE,
    enforce_safety_overrides = TRUE
  )
}

#' Preset Configurations for Dynamic CDS Consensus
#'
#' @param preset Character preset name: \code{"balanced"}, \code{"strict"}, or \code{"exploratory"}.
#' @return A named list matching \code{default_consensus_config()}.
#' @export
consensus_preset_config <- function(preset = c("balanced", "strict", "exploratory")) {
  preset <- match.arg(tolower(preset), c("balanced", "strict", "exploratory"))
  switch(
    preset,
    "balanced" = default_consensus_config(),
    "strict" = list(
      pk_max_evalue = 1e-15,
      pk_min_qcov = 85.0,
      pk_high_pident = 50.0,
      ph_allowed_tiers = "high",
      py_min_conf = 0.92,
      allow_low_fold_synteny = FALSE,
      enforce_safety_overrides = TRUE
    ),
    "exploratory" = list(
      pk_max_evalue = 1e-5,
      pk_min_qcov = 50.0,
      pk_high_pident = 25.0,
      ph_allowed_tiers = c("high", "medium"),
      py_min_conf = 0.65,
      allow_low_fold_synteny = TRUE,
      enforce_safety_overrides = TRUE
    )
  )
}

.is_known_annotation <- function(x) {
  v <- tolower(trimws(ifelse(is.na(x), "", as.character(x))))
  !(v %in% c("unknown function", "hypothetical protein", "", "none", "no_phrog", "na", "-"))
}

.clean_phrog_or_default <- function(x, default = "No_PHROG") {
  v <- trimws(ifelse(is.na(x), "", as.character(x)))
  bad <- tolower(v) %in% c("", "none", "no_phrog", "na", "-")
  ifelse(bad, default, v)
}

#' Resolve Dynamic Multi-Tool CDS Consensus
#'
#' @description
#' Evaluates a deterministic 9-state priority cascade in vectorized base R over
#' raw \code{cds_evidence} and optional \code{cds_curations}.
#'
#' @param evidence_df Data frame of raw per-CDS evidence from \code{cds_evidence}.
#' @param curations_df Optional data frame of manual curations from \code{cds_curations}.
#' @param config Threshold configuration list from \code{default_consensus_config()}.
#' @return \code{evidence_df} augmented with \code{consensus_product},
#'   \code{consensus_phrog}, \code{consensus_category}, \code{consensus_status},
#'   \code{consensus_tier}, and \code{evidence_mask}.
#' @export
resolve_cds_consensus <- function(evidence_df,
                                  curations_df = NULL,
                                  config = default_consensus_config()) {
  if (is.null(evidence_df) || nrow(evidence_df) == 0) {
    out <- if (is.null(evidence_df)) data.frame() else evidence_df
    out$consensus_product <- character(0)
    out$consensus_phrog <- character(0)
    out$consensus_category <- character(0)
    out$consensus_status <- character(0)
    out$consensus_tier <- character(0)
    out$evidence_mask <- character(0)
    return(out)
  }

  cfg <- utils::modifyList(default_consensus_config(), if (is.null(config)) list() else config)
  df <- evidence_df
  n <- nrow(df)

  get_chr <- function(col) {
    if (col %in% colnames(df)) as.character(df[[col]]) else rep(NA_character_, n)
  }
  get_num <- function(col) {
    if (col %in% colnames(df)) suppressWarnings(as.numeric(df[[col]])) else rep(NA_real_, n)
  }

  pk_annot <- get_chr("pk_annot")
  pk_cat   <- get_chr("pk_category")
  pk_phrog <- get_chr("pk_phrog")
  pk_eval  <- get_num("pk_evalue")
  pk_pid   <- get_num("pk_pident")
  pk_qcov  <- get_num("pk_qcov")
  pk_card  <- get_chr("pk_card")
  pk_vfdb  <- get_chr("pk_vfdb")
  pk_def   <- get_chr("pk_defensefinder")
  pk_acr   <- get_chr("pk_acr")

  ph_prod  <- get_chr("ph_product")
  ph_func  <- get_chr("ph_function")
  ph_phrog <- get_chr("ph_phrog")
  ph_conf_tier <- tolower(trimws(ifelse(is.na(get_chr("ph_annotation_confidence")), "", get_chr("ph_annotation_confidence"))))

  py_func  <- get_chr("py_function")
  py_conf  <- get_num("py_confidence")

  # Active tool signals
  pk_cat_known <- .is_known_annotation(pk_cat)
  pk_valid <- pk_cat_known &
    !is.na(pk_eval) & (pk_eval <= cfg$pk_max_evalue) &
    !is.na(pk_qcov) & (pk_qcov >= cfg$pk_min_qcov)

  ph_cat_known <- .is_known_annotation(ph_func)
  ph_strong <- ph_cat_known & (ph_conf_tier %in% tolower(cfg$ph_allowed_tiers))
  ph_low_known <- ph_cat_known & (ph_conf_tier == "low")

  py_cat_known <- .is_known_annotation(py_func)
  py_valid <- py_cat_known & !is.na(py_conf) & (py_conf >= cfg$py_min_conf)

  # Evidence mask ("SEQ+STR+SYN" or "NONE")
  has_seq <- pk_valid
  has_str <- ph_strong | (isTRUE(cfg$allow_low_fold_synteny) & ph_low_known & py_valid & (tolower(trimws(py_func)) == tolower(trimws(ph_func))))
  has_syn <- py_valid
  evidence_mask <- vapply(seq_len(n), function(i) {
    sigs <- c(if (has_seq[i]) "SEQ", if (has_str[i]) "STR", if (has_syn[i]) "SYN")
    if (length(sigs) == 0L) "NONE" else paste(sigs, collapse = "+")
  }, character(1))

  # Manual curations lookup
  has_manual <- rep(FALSE, n)
  cur_prod <- rep(NA_character_, n)
  cur_cat <- rep(NA_character_, n)
  if (!is.null(curations_df) && nrow(curations_df) > 0 && "locus_tag" %in% colnames(curations_df)) {
    lt_vec <- as.character(df$locus_tag)
    m_idx <- match(lt_vec, as.character(curations_df$locus_tag))
    has_manual <- !is.na(m_idx)
    if (any(has_manual)) {
      cur_prod[has_manual] <- as.character(curations_df$curated_product[m_idx[has_manual]])
      cur_cat[has_manual]  <- as.character(curations_df$curated_category[m_idx[has_manual]])
    }
  }

  # Safety override detection
  has_pk_safety <- .is_known_annotation(pk_card) | .is_known_annotation(pk_vfdb) |
                   .is_known_annotation(pk_def) | .is_known_annotation(pk_acr)
  kw_pat <- "integrase|excisionase|recombinase|transposase|repressor|toxin"
  pk_kw <- .is_known_annotation(pk_annot) & grepl(kw_pat, pk_annot, ignore.case = TRUE)
  ph_kw <- (ph_conf_tier %in% tolower(cfg$ph_allowed_tiers)) & .is_known_annotation(ph_prod) & grepl(kw_pat, ph_prod, ignore.case = TRUE)
  is_safety <- isTRUE(cfg$enforce_safety_overrides) & (has_pk_safety | pk_kw | ph_kw)

  # Initialize fallback: 9. DARK_MATTER
  c_prod   <- rep("hypothetical protein", n)
  c_phrog  <- rep("No_PHROG", n)
  c_cat    <- rep("unknown function", n)
  c_status <- rep("DARK_MATTER", n)
  c_tier   <- rep("NONE", n)

  # 8. RESCUED_SYNTENY
  idx8 <- !pk_valid & !ph_strong & py_valid
  if (any(idx8)) {
    c_cat[idx8]    <- py_func[idx8]
    c_phrog[idx8]  <- "No_PHROG"
    c_prod[idx8]   <- paste0("hypothetical protein (putative ", py_func[idx8], ")")
    c_status[idx8] <- "RESCUED_SYNTENY"
    c_tier[idx8]   <- ifelse(py_conf[idx8] >= 0.90, "MODERATE", "LOW")
  }

  # 7. LOW_FOLD_SYNTENY
  same_ph_py <- ph_low_known & py_valid & (tolower(trimws(ph_func)) == tolower(trimws(py_func)))
  idx7 <- isTRUE(cfg$allow_low_fold_synteny) & !pk_valid & same_ph_py
  if (any(idx7)) {
    c_prod[idx7]   <- ifelse(.is_known_annotation(ph_prod[idx7]), ph_prod[idx7], paste0("putative ", ph_func[idx7]))
    c_phrog[idx7]  <- .clean_phrog_or_default(ph_phrog[idx7])
    c_cat[idx7]    <- ph_func[idx7]
    c_status[idx7] <- "LOW_FOLD_SYNTENY"
    c_tier[idx7]   <- "MODERATE"
  }

  # 6. CONFLICT (pk_valid & ph_strong & pk_category != ph_function)
  cat_match <- tolower(trimws(pk_cat)) == tolower(trimws(ph_func))
  idx6 <- pk_valid & ph_strong & !cat_match
  if (any(idx6)) {
    py_matches_pk <- py_valid[idx6] & (tolower(trimws(py_func[idx6])) == tolower(trimws(pk_cat[idx6])))
    use_pk_tie <- py_matches_pk
    c_cat[idx6]    <- ifelse(use_pk_tie, pk_cat[idx6], ph_func[idx6])
    c_prod[idx6]   <- ifelse(use_pk_tie, pk_annot[idx6], ph_prod[idx6])
    c_phrog[idx6]  <- ifelse(use_pk_tie, .clean_phrog_or_default(pk_phrog[idx6]), .clean_phrog_or_default(ph_phrog[idx6]))
    c_status[idx6] <- "CONFLICT"
    c_tier[idx6]   <- "REVIEW"
  }

  # 5. SEQUENCE_ONLY
  idx5 <- pk_valid & !ph_strong
  if (any(idx5)) {
    c_prod[idx5]   <- ifelse(.is_known_annotation(pk_annot[idx5]), pk_annot[idx5], paste0("putative ", pk_cat[idx5]))
    c_phrog[idx5]  <- .clean_phrog_or_default(pk_phrog[idx5])
    c_cat[idx5]    <- pk_cat[idx5]
    c_status[idx5] <- "SEQUENCE_ONLY"
    c_tier[idx5]   <- "HIGH"
  }

  # 4. RESCUED_STRUCTURE
  idx4 <- !pk_valid & ph_strong
  if (any(idx4)) {
    c_prod[idx4]   <- ifelse(.is_known_annotation(ph_prod[idx4]), ph_prod[idx4], paste0("putative ", ph_func[idx4]))
    c_phrog[idx4]  <- .clean_phrog_or_default(ph_phrog[idx4])
    c_cat[idx4]    <- ph_func[idx4]
    c_status[idx4] <- "RESCUED_STRUCTURE"
    c_tier[idx4]   <- ifelse(ph_conf_tier[idx4] == "high", "HIGH", "MODERATE")
  }

  # 3. CONCORDANT
  idx3 <- pk_valid & ph_strong & cat_match
  if (any(idx3)) {
    use_pk <- !is.na(pk_pid[idx3]) & (pk_pid[idx3] >= cfg$pk_high_pident) & .is_known_annotation(pk_annot[idx3])
    c_prod[idx3]   <- ifelse(use_pk, pk_annot[idx3], ph_prod[idx3])
    c_phrog[idx3]  <- ifelse(use_pk, .clean_phrog_or_default(pk_phrog[idx3]), .clean_phrog_or_default(ph_phrog[idx3]))
    c_cat[idx3]    <- pk_cat[idx3]
    c_status[idx3] <- "CONCORDANT"
    c_tier[idx3]   <- "HIGH"
  }

  # 2. SAFETY_OVERRIDE
  idx2 <- is_safety
  if (any(idx2)) {
    safety_lbl <- ifelse(
      .is_known_annotation(pk_card[idx2]), paste0("AMR [CARD: ", pk_card[idx2], "]"),
      ifelse(
        .is_known_annotation(pk_vfdb[idx2]), paste0("Virulence [VFDB: ", pk_vfdb[idx2], "]"),
        ifelse(
          .is_known_annotation(pk_def[idx2]), paste0("DefenseSystem [", pk_def[idx2], "]"),
          ifelse(
            .is_known_annotation(pk_acr[idx2]), paste0("Anti-CRISPR [", pk_acr[idx2], "]"),
            ifelse(pk_kw[idx2], pk_annot[idx2], ph_prod[idx2])
          )
        )
      )
    )
    safety_cat <- ifelse(
      pk_cat_known[idx2], pk_cat[idx2],
      ifelse(ph_cat_known[idx2], ph_func[idx2], "moron, auxiliary metabolic gene and host takeover")
    )
    c_prod[idx2]   <- safety_lbl
    c_cat[idx2]    <- safety_cat
    c_status[idx2] <- "SAFETY_OVERRIDE"
    c_tier[idx2]   <- "CRITICAL"
  }

  # 1. MANUAL_CURATION (highest priority)
  idx1 <- has_manual
  if (any(idx1)) {
    c_prod[idx1]   <- cur_prod[idx1]
    c_cat[idx1]    <- ifelse(.is_known_annotation(cur_cat[idx1]), cur_cat[idx1], c_cat[idx1])
    c_status[idx1] <- "MANUAL_CURATION"
    c_tier[idx1]   <- "CURATED"
  }

  df$consensus_product  <- c_prod
  df$consensus_phrog    <- c_phrog
  df$consensus_category <- c_cat
  df$consensus_status   <- c_status
  df$consensus_tier     <- c_tier
  df$evidence_mask      <- evidence_mask
  df
}
