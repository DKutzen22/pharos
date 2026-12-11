#' Non-Blocking Streamed Data Exporters for Pharos
#'
#' @description
#' Streams FASTA sequences and tabular queries directly to disk in chunks,
#' preventing high RAM spikes and event loop blocking in Shiny.
#'
#' @param pool A \code{pool} or \code{DBI} database connection.
#' @param phage_ids Character vector of phage identifiers to export.
#' @param seq_type Sequence type to export: \code{"aa"} for amino acid (default) or \code{"nt"} for nucleotide.
#' @param output_file Path to the destination FASTA output file.
#' @param chunk_size Number of feature records to fetch and write per streaming batch (default: 500).
#' @param phrog_category Optional character vector of PHROG categories to filter by.
#' @param phrog_id Optional character vector of PHROG IDs to filter by.
#' @param product_query Optional case-insensitive substring filter for \code{product}.
#' @return Invisibly returns the destination \code{output_file} path.
#'
#' @importFrom DBI dbSendQuery dbFetch dbClearResult
#' @importFrom writexl write_xlsx
#' @export
stream_fasta_export <- function(pool,
                                phage_ids,
                                seq_type = c("aa", "nt"),
                                output_file,
                                chunk_size = 500,
                                phrog_category = NULL,
                                phrog_id = NULL,
                                product_query = NULL) {
  seq_type <- match.arg(seq_type)
  stopifnot(length(phage_ids) > 0, nzchar(output_file))

  col_name <- if (seq_type == "aa") "f.aa_seq" else "f.nt_seq"
  placeholders <- paste(rep("?", length(phage_ids)), collapse = ", ")

  sql <- sprintf("
    SELECT f.locus_tag, f.phage_id, f.gene_symbol,
           COALESCE(a.product, 'hypothetical protein') AS product,
           %s AS sequence
    FROM features f
    LEFT JOIN annotations a ON f.feature_id = a.feature_id AND a.is_primary = 1
    WHERE f.phage_id IN (%s) AND %s IS NOT NULL AND LENGTH(%s) > 0
  ", col_name, placeholders, col_name, col_name)

  params <- as.list(phage_ids)

  clean_cats <- if (!is.null(phrog_category)) tolower(trimws(as.character(phrog_category))) else character(0)
  clean_cats <- clean_cats[nzchar(clean_cats)]
  if (length(clean_cats) > 0) {
    cat_ph <- paste(rep("?", length(clean_cats)), collapse = ", ")
    sql <- paste0(sql, sprintf(" AND LOWER(COALESCE(a.phrog_category, 'unknown function')) IN (%s)", cat_ph))
    params <- c(params, as.list(clean_cats))
  }

  clean_pids <- if (!is.null(phrog_id)) tolower(trimws(as.character(phrog_id))) else character(0)
  clean_pids <- clean_pids[nzchar(clean_pids)]
  if (length(clean_pids) > 0) {
    pid_ph <- paste(rep("?", length(clean_pids)), collapse = ", ")
    sql <- paste0(sql, sprintf(" AND LOWER(COALESCE(a.phrog_id, '')) IN (%s)", pid_ph))
    params <- c(params, as.list(clean_pids))
  }

  if (!is.null(product_query) && length(product_query) > 0 && !is.na(product_query[1]) && nzchar(trimws(product_query[1]))) {
    sql <- paste0(sql, " AND LOWER(COALESCE(a.product, '')) LIKE ?")
    params <- c(params, list(paste0("%", tolower(trimws(as.character(product_query[1]))), "%")))
  }

  con <- pool::poolCheckout(pool)
  on.exit(pool::poolReturn(con), add = TRUE)

  res <- DBI::dbSendQuery(con, sql, params = params)
  on.exit(DBI::dbClearResult(res), add = TRUE)

  out_conn <- file(output_file, open = "wt")
  on.exit(close(out_conn), add = TRUE)

  repeat {
    chunk <- DBI::dbFetch(res, n = chunk_size)
    if (nrow(chunk) == 0) break

    headers <- sprintf(">%s %s [%s] %s",
                       chunk$locus_tag,
                       chunk$phage_id,
                       ifelse(is.na(chunk$gene_symbol) | chunk$gene_symbol == "", "gene", chunk$gene_symbol),
                       chunk$product)
    lines <- paste0(headers, "\n", chunk$sequence, "\n")
    cat(lines, file = out_conn, sep = "")
  }

  invisible(output_file)
}

#' Export Datasets to Excel via writexl
#'
#' @param data_list Named list of data frames (one per worksheet).
#' @param output_file Output Excel file path.
#' @return Output file path invisibly.
#' @export
export_excel_sheets <- function(data_list, output_file) {
  stopifnot(is.list(data_list), nzchar(output_file))
  writexl::write_xlsx(data_list, path = output_file)
  invisible(output_file)
}

#' Format GenBank Feature Location String
#'
#' @param start_pos 0-based start coordinate.
#' @param end_pos 0-based end coordinate.
#' @param strand Strand direction (1 or -1).
#' @param is_partial Integer 1 if truncated or split across origin, else 0.
#' @return Location string formatted according to GenBank specifications.
format_genbank_feature_location <- function(start_pos, end_pos, strand, is_partial = 0L) {
  start_1based <- as.integer(start_pos) + 1L
  end_1based <- as.integer(end_pos)
  if (isTRUE(as.integer(is_partial) == 1L)) {
    loc <- sprintf("<%d..>%d", start_1based, end_1based)
  } else {
    loc <- sprintf("%d..%d", start_1based, end_1based)
  }
  if (as.integer(strand) == -1L) {
    loc <- sprintf("complement(%s)", loc)
  }
  loc
}

#' Format GenBank Qualifier with Compliant Line Wrapping
#'
#' @param tag Qualifier tag name (e.g. 'locus_tag', 'translation').
#' @param value Qualifier value.
#' @param is_quoted Logical indicating whether the value should be enclosed in quotes.
#' @return Formatted character vector of wrapped lines starting with 21 spaces.
format_genbank_qualifier <- function(tag, value, is_quoted = TRUE) {
  if (is.null(value) || is.na(value) || !nzchar(as.character(value))) return(character(0))
  val_str <- as.character(value)
  target <- if (is_quoted) sprintf('/%s="%s"', tag, val_str) else sprintf('/%s=%s', tag, val_str)
  prefix <- "                     " # 21 leading spaces
  max_width <- 79
  content_width <- max_width - nchar(prefix) # 58 chars

  if (nchar(target) <= content_width) {
    return(paste0(prefix, target))
  }

  words <- strsplit(target, " ", fixed = TRUE)[[1]]
  lines <- character(0)
  current_line <- ""
  for (w in words) {
    if (!nzchar(current_line)) {
      current_line <- w
    } else if (nchar(current_line) + 1 + nchar(w) <= content_width) {
      current_line <- paste0(current_line, " ", w)
    } else {
      lines <- c(lines, paste0(prefix, current_line))
      current_line <- w
    }
  }

  if (nzchar(current_line)) {
    while (nchar(current_line) > content_width) {
      lines <- c(lines, paste0(prefix, substr(current_line, 1, content_width)))
      current_line <- substr(current_line, content_width + 1, nchar(current_line))
    }
    if (nzchar(current_line)) {
      lines <- c(lines, paste0(prefix, current_line))
    }
  }

  lines
}

#' Format GenBank ORIGIN Sequence Block
#'
#' @param seq Full contiguous nucleotide sequence.
#' @return Formatted character vector representing the ORIGIN block ending with '//'.
format_genbank_origin <- function(seq) {
  if (is.null(seq) || is.na(seq) || !nzchar(seq)) return(c("ORIGIN", "//"))
  seq <- tolower(gsub("[^a-zA-Z]", "", seq))
  len <- nchar(seq)
  lines <- "ORIGIN"
  chunk_size <- 60
  num_chunks <- ceiling(len / chunk_size)
  for (i in seq_len(num_chunks)) {
    start_pos <- (i - 1) * chunk_size + 1
    end_pos <- min(i * chunk_size, len)
    chunk <- substr(seq, start_pos, end_pos)
    blocks <- substring(chunk, seq(1, nchar(chunk), 10), seq(10, nchar(chunk) + 9, 10))
    blocks <- blocks[nzchar(blocks)]
    block_str <- paste(blocks, collapse = " ")
    line_num_str <- sprintf("%9d", start_pos)
    lines <- c(lines, paste(line_num_str, block_str))
  }
  lines <- c(lines, "//")
  lines
}

#' Hierarchical Evidence Prioritization for Annotations
#'
#' @param annots data.frame of annotations for a single feature.
#' @return List with elements product, func, phrog, inference.
select_hierarchical_annotation <- function(annots) {
  if (is.null(annots) || nrow(annots) == 0) {
    return(list(
      product = "hypothetical protein",
      func = NULL,
      phrog = NULL,
      inference = NULL
    ))
  }

  # Tier 1: User-curated annotations ('curated' tool_source)
  curated <- annots[annots$tool_source == "curated", ]
  if (nrow(curated) > 0) {
    row <- curated[1, ]
    return(list(
      product = if (!is.null(row$product) && !is.na(row$product) && nzchar(row$product)) row$product else "hypothetical protein",
      func = if (!is.null(row$phrog_category) && !is.na(row$phrog_category) && nzchar(row$phrog_category)) row$phrog_category else NULL,
      phrog = if (!is.null(row$phrog_id) && !is.na(row$phrog_id) && nzchar(row$phrog_id)) row$phrog_id else NULL,
      inference = "COORDINATES:curated annotation"
    ))
  }

  pharokka <- annots[annots$tool_source == "pharokka", ]
  phold <- annots[annots$tool_source == "phold", ]
  phynteny <- annots[annots$tool_source == "phynteny", ]

  pharokka_row <- if (nrow(pharokka) > 0) pharokka[1, ] else NULL
  phold_row <- if (nrow(phold) > 0) phold[1, ] else NULL
  phynteny_row <- if (nrow(phynteny) > 0) phynteny[1, ] else NULL

  is_hypo <- is.null(pharokka_row) || is.na(pharokka_row$product) ||
    !nzchar(pharokka_row$product) ||
    grepl("hypothetical|unknown|uncharacterized", pharokka_row$product, ignore.case = TRUE)

  # Tier 2: Phold structural annotations if Pharokka is hypothetical and Phold has high confidence (evalue < 1e-4)
  if (is_hypo && !is.null(phold_row) && !is.na(phold_row$evalue) && phold_row$evalue < 1e-4) {
    if (!grepl("hypothetical|unknown|uncharacterized", phold_row$product, ignore.case = TRUE)) {
      inf <- sprintf("protein motif:Phold:evalue:%g", phold_row$evalue)
      return(list(
        product = phold_row$product,
        func = if (!is.null(phold_row$phrog_category) && !is.na(phold_row$phrog_category) && nzchar(phold_row$phrog_category)) phold_row$phrog_category else NULL,
        phrog = if (!is.null(phold_row$phrog_id) && !is.na(phold_row$phrog_id) && nzchar(phold_row$phrog_id)) phold_row$phrog_id else NULL,
        inference = inf
      ))
    }
  }

  # Tier 3: Pharokka ab initio predictions
  if (!is.null(pharokka_row)) {
    inf <- if (!is.na(pharokka_row$evalue)) sprintf("ab initio prediction:Pharokka:evalue:%g", pharokka_row$evalue) else "ab initio prediction:Pharokka"
    return(list(
      product = pharokka_row$product,
      func = if (!is.null(pharokka_row$phrog_category) && !is.na(pharokka_row$phrog_category) && nzchar(pharokka_row$phrog_category)) pharokka_row$phrog_category else NULL,
      phrog = if (!is.null(pharokka_row$phrog_id) && !is.na(pharokka_row$phrog_id) && nzchar(pharokka_row$phrog_id)) pharokka_row$phrog_id else NULL,
      inference = inf
    ))
  }

  # Tier 4: Phynteny predictions if unannotated
  if (!is.null(phynteny_row)) {
    inf <- if (!is.na(phynteny_row$confidence_score)) sprintf("ab initio prediction:Phynteny:confidence:%.2f", phynteny_row$confidence_score) else "ab initio prediction:Phynteny"
    return(list(
      product = phynteny_row$product,
      func = if (!is.null(phynteny_row$phrog_category) && !is.na(phynteny_row$phrog_category) && nzchar(phynteny_row$phrog_category)) phynteny_row$phrog_category else NULL,
      phrog = if (!is.null(phynteny_row$phrog_id) && !is.na(phynteny_row$phrog_id) && nzchar(phynteny_row$phrog_id)) phynteny_row$phrog_id else NULL,
      inference = inf
    ))
  }

  # Phold non-hypothetical fallback
  if (!is.null(phold_row)) {
    inf <- if (!is.na(phold_row$evalue)) sprintf("protein motif:Phold:evalue:%g", phold_row$evalue) else "protein motif:Phold"
    return(list(
      product = phold_row$product,
      func = if (!is.null(phold_row$phrog_category) && !is.na(phold_row$phrog_category) && nzchar(phold_row$phrog_category)) phold_row$phrog_category else NULL,
      phrog = if (!is.null(phold_row$phrog_id) && !is.na(phold_row$phrog_id) && nzchar(phold_row$phrog_id)) phold_row$phrog_id else NULL,
      inference = inf
    ))
  }

  fallback_row <- annots[1, ]
  list(
    product = if (!is.null(fallback_row$product) && !is.na(fallback_row$product) && nzchar(fallback_row$product)) fallback_row$product else "hypothetical protein",
    func = if (!is.null(fallback_row$phrog_category) && !is.na(fallback_row$phrog_category) && nzchar(fallback_row$phrog_category)) fallback_row$phrog_category else NULL,
    phrog = if (!is.null(fallback_row$phrog_id) && !is.na(fallback_row$phrog_id) && nzchar(fallback_row$phrog_id)) fallback_row$phrog_id else NULL,
    inference = paste0("similar to sequence:tool:", fallback_row$tool_source)
  )
}

#' Export Phage Record to Hierarchical GenBank (.gbk) Format
#'
#' @description
#' Queries phage metadata, structural genomic features, and annotations with strict
#' Hierarchical Evidence Prioritization, generating a fully compliant GenBank flatfile.
#'
#' @param pool Database pool or DBI connection.
#' @param phage_id Identifier of the phage isolate to export.
#' @param output_file Optional output filepath. If NULL, returns the GenBank flatfile as a character string.
#' @param consensus_df Optional data.frame from \code{resolve_cds_consensus()} reflecting active thresholds/curations.
#' @return If output_file is provided, invisibly returns output_file; otherwise returns GenBank string.
#' @export
export_phage_to_genbank <- function(pool, phage_id, output_file = NULL, consensus_df = NULL) {
  stopifnot(!is.null(phage_id), nzchar(phage_id))

  phage_meta <- DBI::dbGetQuery(
    pool,
    "SELECT phage_id, accession, organism, length_bp, gc_content, topology, created_at, source_file
     FROM phages WHERE phage_id = ?",
    params = list(phage_id)
  )

  if (nrow(phage_meta) == 0) {
    stop("Phage isolate '", phage_id, "' not found in database.")
  }

  meta <- phage_meta[1, ]
  locus_name <- if (!is.na(meta$accession) && nzchar(meta$accession)) meta$accession else meta$phage_id
  locus_name <- substr(gsub("[^A-Za-z0-9_.-]", "_", locus_name), 1, 16)
  length_bp <- as.integer(meta$length_bp)
  topology_str <- if (tolower(meta$topology) == "circular") "circular" else "linear  "
  date_str <- tryCatch(
    toupper(format(as.Date(meta$created_at), "%d-%b-%Y")),
    error = function(e) toupper(format(Sys.Date(), "%d-%b-%Y"))
  )
  if (is.na(date_str) || !nzchar(date_str)) {
    date_str <- toupper(format(Sys.Date(), "%d-%b-%Y"))
  }

  organism_name <- if (!is.na(meta$organism) && nzchar(meta$organism)) meta$organism else "Bacteriophage"
  accession_val <- if (!is.na(meta$accession) && nzchar(meta$accession)) meta$accession else meta$phage_id

  # Format LOCUS line (exactly 79-80 columns)
  locus_line <- sprintf(
    "%-12s%-16s %11d bp    DNA     %-8s BCT %s",
    "LOCUS", locus_name, length_bp, topology_str, date_str
  )

  header_lines <- c(
    locus_line,
    sprintf("%-12s%s, complete genome.", "DEFINITION", organism_name),
    sprintf("%-12s%s", "ACCESSION", accession_val),
    sprintf("%-12s%s", "VERSION", accession_val),
    sprintf("%-12s.", "KEYWORDS"),
    sprintf("%-12s%s", "SOURCE", organism_name),
    sprintf("  %-10s%s", "ORGANISM", organism_name),
    "            Viruses; Duplodnaviria; Heunggongvirae; Uroviricota; Caudoviricetes.",
    "FEATURES             Location/Qualifiers",
    sprintf("     %-16s%s", "source", sprintf("1..%d", length_bp)),
    format_genbank_qualifier("organism", organism_name),
    format_genbank_qualifier("mol_type", "genomic DNA")
  )

  # Fetch features
  features <- DBI::dbGetQuery(
    pool,
    "SELECT feature_id, phage_id, locus_tag, feature_type,
            start_pos, end_pos, strand, is_partial, nt_seq, aa_seq, gene_symbol
     FROM features
     WHERE phage_id = ?
     ORDER BY start_pos ASC, end_pos ASC",
    params = list(phage_id)
  )

  feature_lines <- character(0)

  if (nrow(features) > 0) {
    # Fetch all annotations for these features
    feat_ids <- features$feature_id
    placeholders <- paste(rep("?", length(feat_ids)), collapse = ", ")
    annot_sql <- sprintf("
      SELECT annotation_id, feature_id, tool_source, product,
             phrog_id, phrog_category, evalue, bitscore, confidence_score, is_primary
      FROM annotations
      WHERE feature_id IN (%s)
      ORDER BY feature_id, is_primary DESC, evalue ASC
    ", placeholders)
    all_annots <- DBI::dbGetQuery(pool, annot_sql, params = as.list(feat_ids))

    annots_by_feat <- if (nrow(all_annots) > 0) split(all_annots, all_annots$feature_id) else list()

    for (i in seq_len(nrow(features))) {
      feat <- features[i, ]
      loc_str <- format_genbank_feature_location(
        feat$start_pos, feat$end_pos, feat$strand, feat$is_partial
      )
      feat_type_str <- if (!is.na(feat$feature_type) && nzchar(feat$feature_type)) feat$feature_type else "CDS"
      feat_hdr <- sprintf("     %-16s%s", feat_type_str, loc_str)

      f_annots <- annots_by_feat[[as.character(feat$feature_id)]]
      best_call <- select_hierarchical_annotation(f_annots)
      c_status <- NULL
      c_mask <- NULL
      if (!is.null(consensus_df) && is.data.frame(consensus_df) && nrow(consensus_df) > 0 && "locus_tag" %in% colnames(consensus_df)) {
        c_hit <- consensus_df[consensus_df$locus_tag == feat$locus_tag, , drop = FALSE]
        if (nrow(c_hit) > 0) {
          if ("consensus_product" %in% colnames(c_hit) && !is.na(c_hit$consensus_product[1])) best_call$product <- c_hit$consensus_product[1]
          if ("consensus_category" %in% colnames(c_hit) && !is.na(c_hit$consensus_category[1])) best_call$func <- c_hit$consensus_category[1]
          if ("consensus_phrog" %in% colnames(c_hit) && !is.na(c_hit$consensus_phrog[1])) best_call$phrog <- c_hit$consensus_phrog[1]
          if ("consensus_status" %in% colnames(c_hit)) c_status <- c_hit$consensus_status[1]
          if ("evidence_mask" %in% colnames(c_hit)) c_mask <- c_hit$evidence_mask[1]
        }
      }

      # Qualifiers
      q_lines <- character(0)
      # gene symbol if present
      if (!is.na(feat$gene_symbol) && nzchar(feat$gene_symbol)) {
        q_lines <- c(q_lines, format_genbank_qualifier("gene", feat$gene_symbol))
      }
      # locus_tag
      q_lines <- c(q_lines, format_genbank_qualifier("locus_tag", feat$locus_tag))
      # product
      q_lines <- c(q_lines, format_genbank_qualifier("product", best_call$product))
      # function
      if (!is.null(best_call$func)) {
        q_lines <- c(q_lines, format_genbank_qualifier("function", best_call$func))
      }
      # phrog
      if (!is.null(best_call$phrog)) {
        q_lines <- c(q_lines, format_genbank_qualifier("phrog", best_call$phrog))
      }
      # inference
      if (!is.null(best_call$inference)) {
        q_lines <- c(q_lines, format_genbank_qualifier("inference", best_call$inference))
      }
      if (!is.null(consensus_df) && is.data.frame(consensus_df) && nrow(consensus_df) > 0 && "locus_tag" %in% colnames(consensus_df)) {
        c_hit <- consensus_df[consensus_df$locus_tag == feat$locus_tag, , drop = FALSE]
        if (nrow(c_hit) > 0) {
          c_note <- sprintf("consensus_status=%s; evidence_mask=%s; consensus_category=%s",
                            c_hit$consensus_status[1], c_hit$evidence_mask[1], c_hit$consensus_category[1])
          q_lines <- c(q_lines, format_genbank_qualifier("note", c_note))
        }
      }
      # transl_table=11 for CDS
      if (feat_type_str == "CDS") {
        q_lines <- c(q_lines, format_genbank_qualifier("transl_table", 11, is_quoted = FALSE))
      }
      # translation
      if (!is.na(feat$aa_seq) && nzchar(feat$aa_seq)) {
        q_lines <- c(q_lines, format_genbank_qualifier("translation", feat$aa_seq))
      }

      feature_lines <- c(feature_lines, feat_hdr, q_lines)
    }
  }

  # Build ORIGIN sequence
  full_genome_seq <- ""
  # Check if entire genome is reconstructible from source_file if available
  if (!is.na(meta$source_file) && nzchar(meta$source_file) && file.exists(meta$source_file)) {
    tryCatch({
      rec <- parse_genbank_record(meta$source_file, source_type = "genbank")
      # If source_file was gbk and had whole sequence
      if (length(rec$phage$length_bp) > 0) {
        # Can check features nt_seq
      }
    }, error = function(e) NULL)
  }

  # Reconstruct sequence or tile from features
  if (nrow(features) > 0 && any(nzchar(features$nt_seq))) {
    seq_vec <- rep("N", length_bp)
    for (i in seq_len(nrow(features))) {
      f <- features[i, ]
      if (!is.na(f$nt_seq) && nzchar(f$nt_seq)) {
        s_idx <- f$start_pos + 1L
        e_idx <- f$end_pos
        sub_len <- e_idx - s_idx + 1L
        feat_nt <- substr(f$nt_seq, 1, sub_len)
        if (s_idx <= length_bp && e_idx <= length_bp && nchar(feat_nt) == sub_len) {
          seq_vec[s_idx:e_idx] <- strsplit(feat_nt, "")[[1]]
        }
      }
    }
    full_genome_seq <- paste(seq_vec, collapse = "")
  } else {
    full_genome_seq <- paste(rep("N", length_bp), collapse = "")
  }

  origin_lines <- format_genbank_origin(full_genome_seq)

  all_lines <- c(header_lines, feature_lines, origin_lines)
  full_text <- paste0(paste(all_lines, collapse = "\n"), "\n")

  if (!is.null(output_file) && nzchar(output_file)) {
    writeLines(all_lines, output_file)
    invisible(output_file)
  } else {
    full_text
  }
}

#' Export Phage Record to GFF3 (.gff) Format
#'
#' @description
#' Exports phage genomic features to standard GFF3 format with hierarchical annotations.
#'
#' @param pool Database pool or DBI connection.
#' @param phage_id Identifier of the phage isolate to export.
#' @param output_file Output filepath.
#' @param consensus_df Optional data.frame from \code{resolve_cds_consensus()} reflecting active thresholds/curations.
#' @return Output file path invisibly.
#' @export
export_phage_to_gff3 <- function(pool, phage_id, output_file, consensus_df = NULL) {
  stopifnot(!is.null(phage_id), nzchar(phage_id), !is.null(output_file), nzchar(output_file))

  phage_meta <- DBI::dbGetQuery(
    pool,
    "SELECT phage_id, accession, organism, length_bp FROM phages WHERE phage_id = ?",
    params = list(phage_id)
  )

  if (nrow(phage_meta) == 0) {
    stop("Phage isolate '", phage_id, "' not found in database.")
  }

  meta <- phage_meta[1, ]
  seq_id <- if (!is.na(meta$accession) && nzchar(meta$accession)) meta$accession else meta$phage_id
  length_bp <- as.integer(meta$length_bp)

  header <- c(
    "##gff-version 3",
    sprintf("##sequence-region %s 1 %d", seq_id, length_bp),
    sprintf("##species %s", meta$organism)
  )

  features <- DBI::dbGetQuery(
    pool,
    "SELECT feature_id, phage_id, locus_tag, feature_type,
            start_pos, end_pos, strand, is_partial, gene_symbol
     FROM features
     WHERE phage_id = ?
     ORDER BY start_pos ASC, end_pos ASC",
    params = list(phage_id)
  )

  rows <- character(0)

  if (nrow(features) > 0) {
    feat_ids <- features$feature_id
    placeholders <- paste(rep("?", length(feat_ids)), collapse = ", ")
    annot_sql <- sprintf("
      SELECT annotation_id, feature_id, tool_source, product,
             phrog_id, phrog_category, evalue, bitscore, confidence_score, is_primary
      FROM annotations
      WHERE feature_id IN (%s)
      ORDER BY feature_id, is_primary DESC, evalue ASC
    ", placeholders)
    all_annots <- DBI::dbGetQuery(pool, annot_sql, params = as.list(feat_ids))
    annots_by_feat <- if (nrow(all_annots) > 0) split(all_annots, all_annots$feature_id) else list()

    for (i in seq_len(nrow(features))) {
      feat <- features[i, ]
      f_annots <- annots_by_feat[[as.character(feat$feature_id)]]
      best_call <- select_hierarchical_annotation(f_annots)
      c_status <- NULL
      c_mask <- NULL
      if (!is.null(consensus_df) && is.data.frame(consensus_df) && nrow(consensus_df) > 0 && "locus_tag" %in% colnames(consensus_df)) {
        c_hit <- consensus_df[consensus_df$locus_tag == feat$locus_tag, , drop = FALSE]
        if (nrow(c_hit) > 0) {
          if ("consensus_product" %in% colnames(c_hit) && !is.na(c_hit$consensus_product[1])) best_call$product <- c_hit$consensus_product[1]
          if ("consensus_category" %in% colnames(c_hit) && !is.na(c_hit$consensus_category[1])) best_call$func <- c_hit$consensus_category[1]
          if ("consensus_phrog" %in% colnames(c_hit) && !is.na(c_hit$consensus_phrog[1])) best_call$phrog <- c_hit$consensus_phrog[1]
          if ("consensus_status" %in% colnames(c_hit)) c_status <- c_hit$consensus_status[1]
          if ("evidence_mask" %in% colnames(c_hit)) c_mask <- c_hit$evidence_mask[1]
        }
      }

      start_1based <- feat$start_pos + 1L
      end_1based <- feat$end_pos
      strand_char <- if (feat$strand == 1) "+" else "-"
      type_str <- if (!is.na(feat$feature_type) && nzchar(feat$feature_type)) feat$feature_type else "CDS"

      encode_gff <- function(val) {
        v <- gsub("%", "%25", as.character(val))
        v <- gsub(";", "%3B", v)
        v <- gsub("=", "%3D", v)
        v <- gsub("&", "%26", v)
        gsub(",", "%2C", v)
      }

      attrs <- paste0("ID=", encode_gff(feat$locus_tag), ";locus_tag=", encode_gff(feat$locus_tag))
      if (!is.na(feat$gene_symbol) && nzchar(feat$gene_symbol)) {
        attrs <- paste0(attrs, ";gene=", encode_gff(feat$gene_symbol))
      }
      attrs <- paste0(attrs, ";product=", encode_gff(best_call$product))
      if (!is.null(best_call$func)) {
        attrs <- paste0(attrs, ";function=", encode_gff(best_call$func))
      }
      if (!is.null(best_call$phrog)) {
        attrs <- paste0(attrs, ";phrog=", encode_gff(best_call$phrog))
      }
      if (!is.null(best_call$inference)) {
        attrs <- paste0(attrs, ";inference=", encode_gff(best_call$inference))
      }
      if (!is.null(c_status) && nzchar(c_status)) {
        attrs <- paste0(attrs, ";consensus_status=", encode_gff(c_status))
      }
      if (!is.null(c_mask) && nzchar(c_mask)) {
        attrs <- paste0(attrs, ";evidence_mask=", encode_gff(c_mask))
      }

      row_line <- paste(
        seq_id,
        "PHAROS",
        type_str,
        start_1based,
        end_1based,
        ".",
        strand_char,
        if (type_str == "CDS") "0" else ".",
        attrs,
        sep = "\t"
      )
      rows <- c(rows, row_line)
    }
  }

  writeLines(c(header, rows), output_file)
  invisible(output_file)
}

#' Export Active Dynamic Consensus Table to TSV
#'
#' @param consensus_df Data frame returned by \code{resolve_cds_consensus()}.
#' @param output_file Output TSV filepath.
#' @return Output file path invisibly.
#' @export
export_consensus_tsv <- function(consensus_df, output_file) {
  stopifnot(!is.null(consensus_df), is.data.frame(consensus_df), !is.null(output_file), nzchar(output_file))
  utils::write.table(consensus_df, file = output_file, sep = "\t", row.names = FALSE, quote = FALSE)
  invisible(output_file)
}
