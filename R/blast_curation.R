#' In-App NCBI BLAST & Functional Annotation Curation Engine
#'
#' @description
#' Provides remote NCBI BLAST execution via the NCBI QBlast REST API with
#' automated polling, XML result parsing into standardized tabular hits,
#' and atomic curation workflows to promote user-reviewed functional calls
#' as primary annotations in SQLite.
#'
#' @param sequence Amino acid or nucleotide query sequence.
#' @param program Character string indicating the BLAST program ("blastp", "blastx", or "blastn").
#' @param database Character string indicating target database (defaults to "nr_cluster_seq" for protein BLAST or "nt" for blastn; e.g., "nr_cluster_seq", "swissprot", "refseq_protein", "nr", "pdb", "nt", "core_nt", "refseq_representative_genomes").
#' @param max_hits Maximum number of alignments to return (default 10).
#' @param api_key Optional NCBI API key to increase rate limits to 10 req/s.
#' @param poll_interval Seconds between status polling requests (default 15, enforced >= 10s per NCBI QBlast policy).
#' @param max_poll_time Maximum seconds to wait before timing out (default 300).
#' @param mock_fallback If TRUE, returns synthetic mock results on timeout or offline.
#' @param progress_callback Optional callback function `f(msg, rid, elapsed, rtoe)` for live progress updates.
#' @param tool Tool identifier sent to NCBI QBlast (default "pharos").
#' @param email Contact email sent to NCBI QBlast (default "dalton@kutzen.org").
#' @param megablast Logical; for \code{blastn}, use Megablast (default TRUE, matching NCBI web BLAST).
#' @return A data.frame of BLAST hit alignments with columns:
#'   \code{accession}, \code{title}, \code{evalue}, \code{bitscore},
#'   \code{identity_pct}, and \code{query_coverage}.
#'
#' @importFrom DBI dbGetQuery dbExecute
#' @importFrom pool poolWithTransaction
#' @importFrom xml2 read_xml xml_find_all xml_find_first xml_text
#' @importFrom httr POST GET content user_agent
#' @export
run_ncbi_blast <- function(sequence,
                           program = c("blastp", "blastx", "blastn"),
                           database = c("nr_cluster_seq", "swissprot", "refseq_protein", "nr", "pdb", "nt", "core_nt", "refseq_representative_genomes"),
                           max_hits = 10,
                           api_key = NULL,
                           poll_interval = 15,
                           max_poll_time = 300,
                           mock_fallback = FALSE,
                           progress_callback = NULL,
                           tool = "pharos",
                           email = "dalton@kutzen.org",
                           megablast = TRUE) {
  program <- match.arg(program)
  if (missing(database) && program == "blastn") {
    database <- "nt"
  } else if (is.character(database) && length(database) > 1) {
    database <- database[1]
  }
  database <- as.character(database)
  max_hits <- as.integer(max_hits)
  poll_interval <- max(10, as.numeric(poll_interval)) # Enforce NCBI QBlast >= 10s between requests
  max_poll_time <- max(30, as.numeric(max_poll_time))
  if (is.null(api_key) || !nzchar(trimws(api_key))) {
    api_key <- Sys.getenv("NCBI_API_KEY", unset = "")
    if (!nzchar(api_key)) api_key <- NULL
  }

  empty_result <- data.frame(
    accession = character(0),
    title = character(0),
    evalue = numeric(0),
    bitscore = numeric(0),
    identity_pct = numeric(0),
    query_coverage = numeric(0),
    stringsAsFactors = FALSE
  )

  if (is.null(sequence) || !nzchar(trimws(sequence))) {
    return(empty_result)
  }

  clean_seq <- gsub("[^A-Za-z*]", "", sequence)
  clean_seq <- sub("\\*$", "", clean_seq)
  if (!nzchar(clean_seq)) {
    return(empty_result)
  }

  url <- "https://blast.ncbi.nlm.nih.gov/Blast.cgi"
  ua <- httr::user_agent(sprintf("%s/0.1.0 (%s)", tool, email))

  put_body <- list(
    CMD = "Put",
    PROGRAM = program,
    DATABASE = database,
    QUERY = clean_seq,
    HITLIST_SIZE = as.character(max_hits),
    FORMAT_TYPE = "XML",
    TOOL = tool,
    EMAIL = email
  )
  if (program == "blastn" && isTRUE(megablast)) {
    put_body$MEGABLAST <- "on"
    put_body$BLAST_PROGRAM <- "megaBlast"
  }
  if (!is.null(api_key)) {
    put_body$API_KEY <- api_key
  }

  if (is.function(progress_callback)) {
    tryCatch(progress_callback(sprintf("Submitting query to NCBI QBlast service (%s, %s)...", program, database), NULL, 0, NULL), error = function(e) NULL)
  }

  # Submit job via QBlast PUT
  put_res <- tryCatch({
    httr::POST(url, body = put_body, encode = "form", ua, httr::timeout(30))
  }, error = function(e) {
    NULL
  })

  if (is.null(put_res) || httr::status_code(put_res) != 200) {
    if (mock_fallback) {
      return(mock_blast_results(clean_seq, program = program, max_hits = max_hits))
    }
    stop("Failed to submit query to NCBI QBlast service (HTTP error or network offline).")
  }

  put_txt <- httr::content(put_res, as = "text", encoding = "UTF-8")
  rid_match <- regmatches(put_txt, regexec("RID = ([A-Z0-9]+)", put_txt))
  rid <- if (length(rid_match[[1]]) >= 2) rid_match[[1]][2] else NULL

  # Parse RTOE (Request Time Of Execution in seconds) if provided by NCBI
  rtoe_match <- regmatches(put_txt, regexec("RTOE = ([0-9]+)", put_txt))
  rtoe <- if (length(rtoe_match[[1]]) >= 2) as.integer(rtoe_match[[1]][2]) else NULL

  if (is.null(rid) || !nzchar(rid)) {
    if (mock_fallback) {
      return(mock_blast_results(clean_seq, program = program, max_hits = max_hits))
    }
    # Check if there's an error message returned by NCBI
    comment_match <- regmatches(put_txt, regexec("<!-- QBlastInfoBegin(.*?)QBlastInfoEnd -->", put_txt))
    detail <- if (length(comment_match[[1]]) >= 2) trimws(comment_match[[1]][2]) else ""
    stop("NCBI BLAST did not return a valid Request ID (RID). ", detail)
  }

  rtoe_msg <- if (!is.null(rtoe) && !is.na(rtoe)) sprintf(" (Est. wait: ~%ds)", rtoe) else ""
  if (is.function(progress_callback)) {
    tryCatch(progress_callback(sprintf("Job submitted. RID: %s%s. Polling NCBI queue...", rid, rtoe_msg), rid, 0, rtoe), error = function(e) NULL)
  }

  # Initial wait based on RTOE if available (respecting NCBI >= 10s rate limit)
  initial_wait <- if (!is.null(rtoe) && !is.na(rtoe) && rtoe > 0) max(10, min(rtoe, 20)) else poll_interval
  Sys.sleep(initial_wait)

  # Poll loop
  start_time <- Sys.time()
  is_ready <- FALSE

  while (as.numeric(difftime(Sys.time(), start_time, units = "secs")) < max_poll_time) {
    elapsed <- round(as.numeric(difftime(Sys.time(), start_time, units = "secs")), 0)

    query_params <- list(
      CMD = "Get",
      FORMAT_OBJECT = "SearchInfo",
      RID = rid,
      TOOL = tool,
      EMAIL = email
    )
    if (!is.null(api_key)) query_params$API_KEY <- api_key

    stat_res <- tryCatch({
      httr::GET(url, query = query_params, ua, httr::timeout(20))
    }, error = function(e) NULL)

    if (is.null(stat_res) || httr::status_code(stat_res) != 200) {
      if (is.function(progress_callback)) {
        tryCatch(progress_callback(sprintf("Polling NCBI (RID: %s)... elapsed %ds (retrying connection)", rid, elapsed), rid, elapsed, rtoe), error = function(e) NULL)
      }
      Sys.sleep(poll_interval)
      next
    }

    stat_txt <- httr::content(stat_res, as = "text", encoding = "UTF-8")

    if (grepl("Status\\s*=\\s*READY", stat_txt)) {
      if (grepl("ThereAreHits\\s*=\\s*yes", stat_txt)) {
        is_ready <- TRUE
        break
      } else if (grepl("ThereAreHits\\s*=\\s*no", stat_txt)) {
        # Search completed with 0 hits
        return(empty_result)
      } else {
        # READY with unspecified hits status
        is_ready <- TRUE
        break
      }
    } else if (grepl("Status\\s*=\\s*(FAILED|UNKNOWN)", stat_txt)) {
      if (mock_fallback) {
        return(mock_blast_results(clean_seq, program = program, max_hits = max_hits))
      }
      stop("NCBI BLAST search status reported: FAILED or UNKNOWN for RID: ", rid)
    } else if (!grepl("Status\\s*=\\s*WAITING", stat_txt)) {
      if (mock_fallback) {
        return(mock_blast_results(clean_seq, program = program, max_hits = max_hits))
      }
      stop("Unexpected response from NCBI QBlast while polling RID: ", rid)
    }

    if (is.function(progress_callback)) {
      status_detail <- if (!is.null(rtoe)) sprintf("est. %ds", rtoe) else "queued"
      tryCatch(progress_callback(sprintf("Polling NCBI (RID: %s, %s)... elapsed %ds / max %ds (Status: WAITING)", rid, status_detail, elapsed, as.integer(max_poll_time)), rid, elapsed, rtoe), error = function(e) NULL)
    }

    Sys.sleep(poll_interval)
  }

  if (!is_ready) {
    if (mock_fallback) {
      return(mock_blast_results(clean_seq, program = program, max_hits = max_hits))
    }
    stop(sprintf(
      "NCBI BLAST search timed out after %d seconds (RID: %s, Database: %s). NCBI QBLAST servers may be under heavy load. Tip: Search 'SwissProt' or 'RefSeq' instead of 'NR' for faster responses, or increase the timeout limit.",
      as.integer(max_poll_time), rid, database
    ))
  }

  if (is.function(progress_callback)) {
    tryCatch(progress_callback(sprintf("Results ready (RID: %s)! Downloading XML report...", rid), rid, max_poll_time, rtoe), error = function(e) NULL)
  }

  # Fetch XML results
  get_params <- list(
    CMD = "Get",
    FORMAT_TYPE = "XML",
    RID = rid,
    TOOL = tool,
    EMAIL = email
  )
  if (!is.null(api_key)) get_params$API_KEY <- api_key

  xml_res <- tryCatch({
    httr::GET(url, query = get_params, ua, httr::timeout(45))
  }, error = function(e) NULL)

  if (is.null(xml_res) || httr::status_code(xml_res) != 200) {
    if (mock_fallback) {
      return(mock_blast_results(clean_seq, program = program, max_hits = max_hits))
    }
    stop("Failed to retrieve XML results for BLAST RID: ", rid)
  }

  xml_txt <- httr::content(xml_res, as = "text", encoding = "UTF-8")
  parse_blast_xml(xml_txt, max_hits = max_hits)
}

#' Parse NCBI BLAST XML Output
#'
#' @param xml_content XML string or parsed xml2 document.
#' @param max_hits Maximum number of top hits to retain.
#' @return A data.frame of parsed hits.
#' @export
parse_blast_xml <- function(xml_content, max_hits = 10) {
  empty_df <- data.frame(
    accession = character(0),
    title = character(0),
    evalue = numeric(0),
    bitscore = numeric(0),
    identity_pct = numeric(0),
    query_coverage = numeric(0),
    stringsAsFactors = FALSE
  )

  if (is.null(xml_content) || !nzchar(trimws(as.character(xml_content)))) {
    return(empty_df)
  }

  doc <- tryCatch({
    if (inherits(xml_content, "xml_document") || inherits(xml_content, "xml_node")) {
      xml_content
    } else {
      xml2::read_xml(xml_content)
    }
  }, error = function(e) NULL)

  if (is.null(doc)) return(empty_df)

  qlen_node <- xml2::xml_find_first(doc, ".//BlastOutput_query-len")
  qlen <- if (length(qlen_node) > 0) as.numeric(xml2::xml_text(qlen_node)) else NA_real_

  hit_nodes <- xml2::xml_find_all(doc, ".//Hit")
  if (length(hit_nodes) == 0) return(empty_df)

  hits_to_process <- utils::head(hit_nodes, max_hits)

  parsed_rows <- lapply(hits_to_process, function(h) {
    acc_node <- xml2::xml_find_first(h, "./Hit_accession")
    acc <- if (length(acc_node) > 0) xml2::xml_text(acc_node) else NA_character_

    def_node <- xml2::xml_find_first(h, "./Hit_def")
    title <- if (length(def_node) > 0) xml2::xml_text(def_node) else NA_character_

    hsp1 <- xml2::xml_find_first(h, ".//Hsp[1]")
    if (length(hsp1) == 0) {
      return(data.frame(
        accession = acc,
        title = title,
        evalue = NA_real_,
        bitscore = NA_real_,
        identity_pct = NA_real_,
        query_coverage = NA_real_,
        stringsAsFactors = FALSE
      ))
    }

    eval_node <- xml2::xml_find_first(hsp1, "./Hsp_evalue")
    evalue <- if (length(eval_node) > 0) as.numeric(xml2::xml_text(eval_node)) else NA_real_

    bit_node <- xml2::xml_find_first(hsp1, "./Hsp_bit-score")
    bitscore <- if (length(bit_node) > 0) as.numeric(xml2::xml_text(bit_node)) else NA_real_

    ident_node <- xml2::xml_find_first(hsp1, "./Hsp_identity")
    ident <- if (length(ident_node) > 0) as.numeric(xml2::xml_text(ident_node)) else NA_real_

    align_node <- xml2::xml_find_first(hsp1, "./Hsp_align-len")
    align_len <- if (length(align_node) > 0) as.numeric(xml2::xml_text(align_node)) else NA_real_

    qfrom_node <- xml2::xml_find_first(hsp1, "./Hsp_query-from")
    qfrom <- if (length(qfrom_node) > 0) as.numeric(xml2::xml_text(qfrom_node)) else NA_real_

    qto_node <- xml2::xml_find_first(hsp1, "./Hsp_query-to")
    qto <- if (length(qto_node) > 0) as.numeric(xml2::xml_text(qto_node)) else NA_real_

    identity_pct <- if (!is.na(ident) && !is.na(align_len) && align_len > 0) {
      round((ident / align_len) * 100, 2)
    } else {
      NA_real_
    }

    query_coverage <- if (!is.na(qlen) && qlen > 0 && !is.na(qfrom) && !is.na(qto)) {
      qspan <- abs(qto - qfrom) + 1
      round((qspan / qlen) * 100, 2)
    } else {
      NA_real_
    }

    data.frame(
      accession = acc,
      title = title,
      evalue = evalue,
      bitscore = bitscore,
      identity_pct = identity_pct,
      query_coverage = query_coverage,
      stringsAsFactors = FALSE
    )
  })

  do.call(rbind, parsed_rows)
}

#' Generate Synthetic Mock BLAST Results for Offline/Testing Environments
#'
#' @param sequence Amino acid or nucleotide sequence.
#' @param program BLAST program type.
#' @param max_hits Max hits.
#' @return A realistic candidate hits data.frame.
#' @export
mock_blast_results <- function(sequence, program = "blastp", max_hits = 5) {
  seq_len <- nchar(gsub("[^A-Za-z]", "", sequence))
  if (seq_len == 0) seq_len <- 150

  templates <- list(
    list(acc = "NP_040580.1", title = "major capsid protein [Escherichia phage lambda]", ident = 98.5, cov = 100.0, eval = 1.2e-65, bit = 210.4),
    list(acc = "YP_009149821.1", title = "terminase large subunit [Klebsiella phage KP34]", ident = 89.2, cov = 95.0, eval = 4.5e-48, bit = 168.2),
    list(acc = "YP_001285324.1", title = "tail spike protein [Pseudomonas phage phiKMV]", ident = 78.4, cov = 88.5, eval = 2.1e-35, bit = 135.0),
    list(acc = "NP_040602.1", title = "endolysin [Escherichia phage T4]", ident = 99.1, cov = 100.0, eval = 8.9e-72, bit = 245.8),
    list(acc = "YP_009007123.1", title = "portal protein [Acinetobacter phage AP22]", ident = 65.4, cov = 75.0, eval = 3.4e-20, bit = 98.6),
    list(acc = "NP_040595.1", title = "head morphogenesis protein [Bacteriophage P22]", ident = 55.0, cov = 60.0, eval = 7.8e-12, bit = 74.3)
  )

  n <- min(max_hits, length(templates))
  sel <- templates[seq_len(n)]

  df_rows <- lapply(sel, function(item) {
    data.frame(
      accession = item$acc,
      title = item$title,
      evalue = item$eval,
      bitscore = item$bit,
      identity_pct = item$ident,
      query_coverage = item$cov,
      stringsAsFactors = FALSE
    )
  })

  do.call(rbind, df_rows)
}

#' Curate Feature Annotation via Atomic SQLite Transaction
#'
#' @description
#' Updates existing automated annotations for a locus tag to `is_primary = 0`,
#' and inserts (or updates) a curated annotation row with `tool_source = 'curated'`,
#' `product = chosen_product`, `evalue = evalue`, `bitscore = bitscore`,
#' `is_primary = 1`, and `notes = 'User-curated via NCBI BLAST'`.
#'
#' @param pool SQLite database pool or DBI connection.
#' @param locus_tag Feature locus tag identifier.
#' @param chosen_product Curated functional product name.
#' @param chosen_accession Curated hit accession (e.g. NCBI RefSeq accession).
#' @param evalue Alignment E-value (numeric or NULL).
#' @param bitscore Alignment bit score (numeric or NULL).
#' @param notes Custom curator notes (defaults to 'User-curated via NCBI BLAST').
#' @param phrog_category Optional explicit PHROG functional category; when NULL,
#'   inferred from \code{chosen_product}.
#' @return Invisible TRUE on success.
#' @export
curate_feature_annotation <- function(pool,
                                      locus_tag,
                                      chosen_product,
                                      chosen_accession = NULL,
                                      evalue = NULL,
                                      bitscore = NULL,
                                      notes = "User-curated via NCBI BLAST",
                                      phrog_category = NULL) {
  stopifnot(!is.null(pool), !is.null(locus_tag), nzchar(trimws(locus_tag)))
  stopifnot(!is.null(chosen_product), nzchar(trimws(chosen_product)))

  clean_locus <- trimws(locus_tag)
  clean_prod  <- trimws(chosen_product)
  inferred_cat <- if (!is.null(phrog_category) && nzchar(trimws(as.character(phrog_category[1])))) {
    trimws(as.character(phrog_category[1]))
  } else if (exists("infer_phrog_category", mode = "function")) {
    infer_phrog_category(clean_prod)
  } else {
    "unknown function"
  }
  if (!is.null(chosen_accession) && nzchar(trimws(chosen_accession))) {
    notes <- paste0(notes, " [Accession: ", trimws(chosen_accession), "]")
  }

  eval_val <- if (!is.null(evalue) && !is.na(evalue)) as.numeric(evalue) else NA_real_
  bit_val  <- if (!is.null(bitscore) && !is.na(bitscore)) as.numeric(bitscore) else NA_real_

  pool::poolWithTransaction(pool, function(con) {
    # 1. Lookup feature_id for the locus_tag
    feat_row <- DBI::dbGetQuery(
      con,
      "SELECT feature_id, phage_id, start_pos, end_pos, strand FROM features WHERE locus_tag = ? LIMIT 1",
      params = list(clean_locus)
    )

    if (nrow(feat_row) == 0) {
      stop("No feature found matching locus tag: ", clean_locus)
    }

    f_id <- feat_row$feature_id[1]
    seed_initial_annotation_history(con, f_id)

    # 2. Reset existing primary flags for this feature to 0
    DBI::dbExecute(
      con,
      "UPDATE annotations SET is_primary = 0 WHERE feature_id = ?",
      params = list(f_id)
    )

    # 3. Check if a curated row already exists for this feature
    existing_curated <- DBI::dbGetQuery(
      con,
      "SELECT annotation_id FROM annotations WHERE feature_id = ? AND tool_source = 'curated'",
      params = list(f_id)
    )

    if (nrow(existing_curated) > 0) {
      # Update existing curated row
      DBI::dbExecute(
        con,
        "UPDATE annotations
         SET product = ?, phrog_category = ?, evalue = ?, bitscore = ?, is_primary = 1, notes = ?
         WHERE annotation_id = ?",
        params = list(clean_prod, inferred_cat, eval_val, bit_val, notes, existing_curated$annotation_id[1])
      )
    } else {
      # Insert new curated annotation row
      DBI::dbExecute(
        con,
        "INSERT INTO annotations (feature_id, tool_source, product, phrog_category, evalue, bitscore, is_primary, notes)
         VALUES (?, 'curated', ?, ?, ?, ?, 1, ?)",
        params = list(f_id, clean_prod, inferred_cat, eval_val, bit_val, notes)
      )
    }

    record_annotation_history(
      con,
      feature_id = f_id,
      action_type = "curated",
      tool_source = "curated",
      product = clean_prod,
      phrog_category = inferred_cat,
      evalue = eval_val,
      bitscore = bit_val,
      start_pos = feat_row$start_pos[1],
      end_pos = feat_row$end_pos[1],
      strand = feat_row$strand[1],
      notes = notes
    )
  })

  invisible(TRUE)
}

#' Curate and Update Feature Start Coordinates and Translated Sequence
#'
#' @description
#' Updates the genomic coordinates (`start_pos` or `end_pos`), nucleotide sequence,
#' and amino acid sequence of a curated feature in SQLite. Also records a curation
#' note in the annotations table to maintain provenance.
#'
#' @param pool SQLite database pool or DBI connection.
#' @param locus_tag Feature locus tag identifier.
#' @param new_start New 0-based start coordinate.
#' @param new_end New 0-based end coordinate.
#' @param new_aa_seq Newly translated amino acid sequence.
#' @param new_nt_seq Optional newly trimmed nucleotide sequence.
#' @param notes Audit note describing the re-annotation.
#' @return Invisible TRUE on success.
#' @export
curate_feature_start <- function(pool,
                                 locus_tag,
                                 new_start,
                                 new_end,
                                 new_aa_seq,
                                 new_nt_seq = NULL,
                                 notes = "Start codon re-annotated by user") {
  stopifnot(!is.null(pool), !is.null(locus_tag), nzchar(trimws(locus_tag)))
  clean_locus <- trimws(locus_tag)
  new_st <- as.integer(new_start)
  new_en <- as.integer(new_end)
  stopifnot(new_en > new_st)

  pool::poolWithTransaction(pool, function(con) {
    feat_row <- DBI::dbGetQuery(
      con,
      "SELECT feature_id, phage_id, start_pos, end_pos, strand, nt_seq, aa_seq FROM features WHERE locus_tag = ? LIMIT 1",
      params = list(clean_locus)
    )

    if (nrow(feat_row) == 0) {
      stop("No feature found matching locus tag: ", clean_locus)
    }

    f_id <- feat_row$feature_id[1]
    old_st <- feat_row$start_pos[1]
    old_en <- feat_row$end_pos[1]

    seed_initial_annotation_history(con, f_id)

    # Update features table
    if (!is.null(new_nt_seq) && nzchar(trimws(new_nt_seq))) {
      DBI::dbExecute(
        con,
        "UPDATE features SET start_pos = ?, end_pos = ?, aa_seq = ?, nt_seq = ? WHERE feature_id = ?",
        params = list(new_st, new_en, trimws(new_aa_seq), trimws(new_nt_seq), f_id)
      )
    } else {
      DBI::dbExecute(
        con,
        "UPDATE features SET start_pos = ?, end_pos = ?, aa_seq = ? WHERE feature_id = ?",
        params = list(new_st, new_en, trimws(new_aa_seq), f_id)
      )
    }

    # Add audit log note into annotations or update notes
    audit_msg <- sprintf("%s (coords: %d-%d -> %d-%d)", notes, old_st, old_en, new_st, new_en)
    DBI::dbExecute(
      con,
      "UPDATE annotations SET notes = CASE WHEN notes IS NULL OR notes = '' THEN ? ELSE notes || ' | ' || ? END WHERE feature_id = ? AND is_primary = 1",
      params = list(audit_msg, audit_msg, f_id)
    )

    prim_ann <- DBI::dbGetQuery(
      con,
      "SELECT tool_source, product, phrog_id, phrog_category, evalue, bitscore
       FROM annotations
       WHERE feature_id = ?
       ORDER BY is_primary DESC, annotation_id ASC
       LIMIT 1",
      params = list(f_id)
    )

    record_annotation_history(
      con,
      feature_id = f_id,
      action_type = "alt_start",
      tool_source = if (nrow(prim_ann) > 0) prim_ann$tool_source[1] else "curated",
      product = if (nrow(prim_ann) > 0) prim_ann$product[1] else "hypothetical protein",
      phrog_id = if (nrow(prim_ann) > 0) prim_ann$phrog_id[1] else NA_character_,
      phrog_category = if (nrow(prim_ann) > 0) prim_ann$phrog_category[1] else NA_character_,
      evalue = if (nrow(prim_ann) > 0) prim_ann$evalue[1] else NA_real_,
      bitscore = if (nrow(prim_ann) > 0) prim_ann$bitscore[1] else NA_real_,
      start_pos = new_st,
      end_pos = new_en,
      strand = feat_row$strand[1],
      notes = audit_msg
    )
    if (exists("populate_feature_alternative_starts", mode = "function")) {
      populate_feature_alternative_starts(con, f_id)
    }
  })

  invisible(TRUE)
}

