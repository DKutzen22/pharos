#' Ingest GenBank Files into Normalized Data Structures
#'
#' @description
#' Parses local GenBank (.gbk / .gbff) files or raw NCBI text into normalized data frames
#' corresponding to the Pharos SQLite schema tables. Handles circular
#' wrap-around features, CDS extraction, product qualifiers, amino acid translations,
#' nucleotide sequence extraction, and PHROG category matching.
#'
#' @param gbk_path Path to the GenBank file.
#' @param source_type One of 'genbank', 'ncbi_entrez', or 'phantom'.
#' @return A named list containing:
#'   \item{phage}{data.frame with 1 row}
#'   \item{features}{data.frame of CDS/RNA features}
#'   \item{annotations}{data.frame of functional annotations}
#'   \item{gc_tracks}{data.frame of sliding window GC tracks}
#' @export
parse_genbank_record <- function(gbk_path, source_type = c("genbank", "ncbi_entrez", "phantom")) {
  source_type <- match.arg(source_type)
  stopifnot(file.exists(gbk_path))

  lines <- readLines(gbk_path, warn = FALSE)
  if (length(lines) == 0) {
    stop("GenBank file is empty.")
  }

  # 1. Parse Header
  locus_line <- grep("^LOCUS", lines, value = TRUE)
  if (length(locus_line) == 0) {
    stop("Invalid GenBank record: Missing LOCUS line.")
  }

  tokens <- strsplit(trimws(locus_line[1]), "\\s+")[[1]]
  phage_id <- ifelse(length(tokens) >= 2, tokens[2], basename(gbk_path))
  topology <- if (any(grepl("^circular$", tokens, ignore.case = TRUE))) {
    "circular"
  } else if (any(grepl("^linear$", tokens, ignore.case = TRUE))) {
    "linear"
  } else {
    "unknown"
  }

  # Accession & Organism
  acc_line <- grep("^ACCESSION", lines, value = TRUE)
  accession <- if (length(acc_line) > 0) {
    acc_toks <- strsplit(trimws(acc_line[1]), "\\s+")[[1]]
    if (length(acc_toks) >= 2) acc_toks[2] else phage_id
  } else phage_id

  org_idx <- grep("^\\s*ORGANISM", lines)
  organism <- if (length(org_idx) > 0) {
    trimws(sub("^\\s*ORGANISM\\s*", "", lines[org_idx[1]]))
  } else "Bacteriophage"

  # 2. Extract ORIGIN sequence
  origin_idx <- grep("^ORIGIN", lines)
  nt_seq <- ""
  if (length(origin_idx) > 0) {
    slash_idx <- grep("^//", lines)
    end_seq_idx <- if (length(slash_idx) > 0) slash_idx[slash_idx > origin_idx[1]][1] else length(lines)
    if (!is.na(end_seq_idx) && end_seq_idx > origin_idx[1]) {
      seq_lines <- lines[(origin_idx[1] + 1):(end_seq_idx - 1)]
      seq_clean <- gsub("[0-9[:space:]/]", "", paste(seq_lines, collapse = ""))
      nt_seq <- toupper(seq_clean)
    }
  }

  length_bp <- if (nzchar(nt_seq)) nchar(nt_seq) else {
    len_num <- as.integer(gsub("[^0-9]", "", grep("bp", tokens, value = TRUE)[1]))
    if (is.na(len_num) || len_num <= 0) 50000L else len_num
  }

  gc_content <- if (nzchar(nt_seq)) {
    chars <- strsplit(nt_seq, "")[[1]]
    round(sum(chars %in% c("G", "C")) / length(chars), 4)
  } else 0.50

  # Infer host from /host or /lab_host qualifier, or fall back to organism prefix (e.g. "Escherichia phage T4")
  host_val <- NA_character_
  host_lines <- grep('^\\s+/(?:lab_)?host="', lines, value = TRUE)
  if (length(host_lines) > 0) {
    h_match <- regmatches(host_lines[1], regexec('/(?:lab_)?host="([^"]+)"', host_lines[1]))
    if (length(h_match[[1]]) >= 2 && nzchar(trimws(h_match[[1]][2]))) {
      host_val <- trimws(h_match[[1]][2])
    }
  }
  if (is.na(host_val) && !is.na(organism) && nzchar(organism)) {
    org_match <- regmatches(organism, regexec("^([A-Z][a-z]+(?:\\s+[a-z]+)?)\\s+(?:bacterio)?phage\\b", organism))
    if (length(org_match[[1]]) >= 2 && nzchar(trimws(org_match[[1]][2]))) {
      host_val <- trimws(org_match[[1]][2])
    }
  }

  phage_df <- data.frame(
    phage_id = phage_id,
    run_id = NA_character_,
    accession = accession,
    organism = organism,
    host = host_val,
    length_bp = length_bp,
    gc_content = gc_content,
    topology = topology,
    source_type = source_type,
    source_file = basename(gbk_path),
    genome_seq = if (nzchar(nt_seq)) nt_seq else NA_character_,
    stringsAsFactors = FALSE
  )

  # 3. Parse FEATURES section
  features_list <- list()
  annotations_list <- list()

  feat_start <- grep("^FEATURES", lines)
  if (length(feat_start) > 0) {
    feat_end <- if (length(origin_idx) > 0) origin_idx[1] else length(lines)
    feat_lines <- lines[(feat_start[1] + 1):(feat_end - 1)]

    # Feature headers start at column 6 (5 leading spaces followed by non-space)
    # e.g., "     CDS             191..736"
    hdr_regex <- "^ {5}([A-Za-z0-9_-]+)\\s+(.*)$"
    hdr_indices <- grep(hdr_regex, feat_lines)

    if (length(hdr_indices) > 0) {
      for (k in seq_along(hdr_indices)) {
        h_idx <- hdr_indices[k]
        line <- feat_lines[h_idx]

        m <- regexec(hdr_regex, line)
        matches <- regmatches(line, m)[[1]]
        feat_type <- matches[2]
        loc_str <- trimws(matches[3])

        # Skip source, gene (keep CDS and RNA features)
        if (feat_type %in% c("source", "gene")) next
        if (!feat_type %in% c("CDS", "tRNA", "tmRNA", "CRISPR", "repeat_region")) {
          feat_type <- "CDS"
        }

        # Next feature index boundary
        next_h_idx <- if (k < length(hdr_indices)) hdr_indices[k + 1] - 1 else length(feat_lines)
        qual_lines <- if (next_h_idx > h_idx) feat_lines[(h_idx + 1):next_h_idx] else character(0)

        # Parse coordinates & strand
        is_complement <- grepl("complement", loc_str)
        is_join <- grepl("join", loc_str)
        coords_raw <- gsub("[^0-9.]", "", loc_str)
        coord_parts <- as.integer(strsplit(coords_raw, "\\.+")[[1]])
        coord_parts <- coord_parts[!is.na(coord_parts)]

        if (length(coord_parts) < 2) next

        start_1based <- coord_parts[1]
        end_1based <- coord_parts[length(coord_parts)]
        start_pos <- as.integer(min(start_1based, end_1based) - 1L)
        end_pos <- as.integer(max(start_1based, end_1based))
        if (start_pos < 0L) start_pos <- 0L
        if (end_pos <= start_pos) end_pos <- start_pos + 1L
        strand <- ifelse(is_complement, -1L, 1L)

        # Parse qualifiers
        qual_text <- paste(trimws(qual_lines), collapse = " ")
        extract_qual <- function(tag, text) {
          pattern <- paste0("/", tag, "=(?:\"([^\"]*)\"|([^/[:space:]]+))")
          reg_match <- regmatches(text, regexec(pattern, text))[[1]]
          if (length(reg_match) >= 2) {
            val <- if (nzchar(reg_match[2])) reg_match[2] else if (length(reg_match) >= 3) reg_match[3] else ""
            trimws(val)
          } else ""
        }

        locus_tag <- extract_qual("locus_tag", qual_text)
        gene_symbol <- extract_qual("gene", qual_text)
        product <- extract_qual("product", qual_text)
        aa_seq <- gsub("[^A-Z*]", "", toupper(extract_qual("translation", qual_text)))
        aa_seq <- sub("\\*$", "", aa_seq)
        protein_id <- extract_qual("protein_id", qual_text)
        func_call <- extract_qual("function", qual_text)

        if (!nzchar(locus_tag)) {
          locus_tag <- if (nzchar(protein_id)) protein_id else if (nzchar(gene_symbol)) gene_symbol else paste0(phage_id, "_", feat_type, "_", k)
        }
        if (!nzchar(product)) {
          product <- if (nzchar(func_call)) func_call else "hypothetical protein"
        }

        # Extract feature nucleotide sequence if whole genome sequence is present
        feat_nt <- if (nzchar(nt_seq) && start_pos >= 0 && end_pos <= nchar(nt_seq) && end_pos > start_pos) {
          substr(nt_seq, start_pos + 1, end_pos)
        } else ""

        # Handle circular wrap-around feature join(start..end, 1..overlap)
        if (is_join && length(coord_parts) >= 4 && coord_parts[3] <= 100) {
          overlap_bp <- coord_parts[4]
          split_rows <- split_circular_feature(
            locus_tag = locus_tag,
            start_pos = start_pos,
            genome_length = length_bp,
            overlap_bp = overlap_bp,
            strand = strand
          )
          split_rows$phage_id <- phage_id
          split_rows$nt_seq <- feat_nt
          split_rows$aa_seq <- aa_seq
          split_rows$gene_symbol <- gene_symbol
          features_list[[length(features_list) + 1]] <- split_rows
        } else {
          feat_row <- data.frame(
            phage_id = phage_id,
            locus_tag = locus_tag,
            feature_type = feat_type,
            start_pos = start_pos,
            end_pos = end_pos,
            strand = strand,
            is_partial = 0L,
            nt_seq = feat_nt,
            aa_seq = aa_seq,
            gene_symbol = gene_symbol,
            stringsAsFactors = FALSE
          )
          features_list[[length(features_list) + 1]] <- feat_row
        }

        # Infer PHROG category from product / function keywords
        phrog_cat <- infer_phrog_category(product)

        annot_row <- data.frame(
          locus_tag = locus_tag,
          tool_source = "genbank",
          product = product,
          phrog_id = NA_character_,
          phrog_category = phrog_cat,
          evalue = NA_real_,
          bitscore = NA_real_,
          confidence_score = 1.0,
          is_primary = 1L,
          stringsAsFactors = FALSE
        )
        annotations_list[[length(annotations_list) + 1]] <- annot_row
      }
    }
  }

  features_df <- if (length(features_list) > 0) do.call(rbind, features_list) else data.frame(
    phage_id = character(0), locus_tag = character(0), feature_type = character(0),
    start_pos = integer(0), end_pos = integer(0), strand = integer(0),
    is_partial = integer(0), nt_seq = character(0), aa_seq = character(0),
    gene_symbol = character(0), stringsAsFactors = FALSE
  )

  # De-duplicate features by locus_tag if multiple qualifiers generated identical tag
  if (nrow(features_df) > 0) {
    features_df$locus_tag <- make.unique(features_df$locus_tag, sep = "_")
  }

  annotations_df <- if (length(annotations_list) > 0) do.call(rbind, annotations_list) else data.frame(
    locus_tag = character(0), tool_source = character(0), product = character(0),
    phrog_id = character(0), phrog_category = character(0), evalue = numeric(0),
    bitscore = numeric(0), confidence_score = numeric(0), is_primary = integer(0),
    stringsAsFactors = FALSE
  )

  if (nrow(annotations_df) > 0 && nrow(features_df) > 0) {
    annotations_df$locus_tag <- features_df$locus_tag[1:nrow(annotations_df)]
  }

  # 4. Pre-compute sliding window GC tracks
  gc_tracks_df <- if (nzchar(nt_seq)) {
    calc_gc_sliding_window(phage_id = phage_id, nt_seq = nt_seq, window_size = 500, step_size = 250)
  } else data.frame(
    phage_id = character(0), window_start = integer(0), window_end = integer(0),
    gc_pct = numeric(0), gc_skew = numeric(0), stringsAsFactors = FALSE
  )

  list(
    phage = phage_df,
    features = features_df,
    annotations = annotations_df,
    gc_tracks = gc_tracks_df
  )
}

#' Infer Standard PHROG Functional Category from Product Description
#'
#' @param product Product string description.
#' @return Matched PHROG category name.
#' @export
infer_phrog_category <- function(product) {
  if (is.na(product) || !nzchar(product)) return("unknown function")
  p_low <- tolower(product)

  if (grepl("terminase|portal|capsid|head|coat|scaffold", p_low)) {
    "head and packaging"
  } else if (grepl("tail|fiber|baseplate|tube|sheath", p_low)) {
    "tail"
  } else if (grepl("connector|neck|collar", p_low)) {
    "connector"
  } else if (grepl("lysin|holin|spanin|endolysin|peptidoglycan|hydrolase", p_low)) {
    "lysis"
  } else if (grepl("integrase|recombinase|excisionase", p_low)) {
    "integration and excision"
  } else if (grepl("polymerase|helicase|primase|ligase|nuclease|ssb|kinase|ribonucleotide|methylase", p_low)) {
    "DNA, RNA and nucleotide metabolism"
  } else if (grepl("repressor|cro|activator|promoter|sigma|antiterminator|regulat", p_low)) {
    "transcription regulation"
  } else if (grepl("toxin|antitoxin|moron|amg", p_low)) {
    "moron, auxiliary metabolic gene and host takeover"
  } else if (grepl("hypothetical|unknown|uncharacterized", p_low)) {
    "unknown function"
  } else {
    "other"
  }
}

#' Split Circular Feature Spanning Genome Origin
#'
#' @description
#' Splits a circular wrap-around feature join(start..end, 1..overlap) into
#' two contiguous interval segments with is_partial = 1.
#'
#' @param locus_tag Feature identifier.
#' @param start_pos 0-based coordinate of first segment start.
#' @param genome_length Total length of circular contig.
#' @param overlap_bp Number of base pairs overlapping origin into 5' end.
#' @param strand Strand direction (1 or -1).
#' @return A data.frame with two normalized feature rows.
#' @export
split_circular_feature <- function(locus_tag, start_pos, genome_length, overlap_bp, strand = 1) {
  stopifnot(start_pos < genome_length, overlap_bp > 0)

  seg1 <- data.frame(
    locus_tag = paste0(locus_tag, "_part1"),
    feature_type = "CDS",
    start_pos = as.integer(start_pos),
    end_pos = as.integer(genome_length),
    strand = as.integer(strand),
    is_partial = 1L,
    stringsAsFactors = FALSE
  )

  seg2 <- data.frame(
    locus_tag = paste0(locus_tag, "_part2"),
    feature_type = "CDS",
    start_pos = 0L,
    end_pos = as.integer(overlap_bp),
    strand = as.integer(strand),
    is_partial = 1L,
    stringsAsFactors = FALSE
  )

  rbind(seg1, seg2)
}

#' Parse a FASTA File into Phage Metadata and GC Track Bundles
#'
#' @param fasta_path Path to a FASTA file (\code{.fasta}, \code{.fa}, \code{.fna}).
#' @param display_name Optional original filename to use when deriving fallback IDs.
#' @return A list of parsed phage bundles (one per FASTA record), each containing
#'   \code{phage} and \code{gc_tracks}.
#' @export
parse_fasta_file <- function(fasta_path, display_name = NULL) {
  stopifnot(file.exists(fasta_path))
  lines <- readLines(fasta_path, warn = FALSE)
  lines <- trimws(lines)
  lines <- lines[nzchar(lines)]
  if (length(lines) == 0) {
    stop("FASTA file is empty: ", fasta_path)
  }

  hdr_idx <- grep("^>", lines)
  if (length(hdr_idx) == 0) {
    stop("Invalid FASTA file (no '>' header lines): ", fasta_path)
  }

  stem <- if (!is.null(display_name) && nzchar(trimws(display_name))) {
    sub("\\.(fasta|fa|fna|fas)$", "", basename(display_name), ignore.case = TRUE)
  } else {
    sub("\\.(fasta|fa|fna|fas)$", "", basename(fasta_path), ignore.case = TRUE)
  }
  abs_path <- normalizePath(fasta_path, mustWork = FALSE)

  bundles <- list()
  for (i in seq_along(hdr_idx)) {
    start_i <- hdr_idx[i]
    end_i <- if (i < length(hdr_idx)) hdr_idx[i + 1] - 1L else length(lines)
    if (end_i <= start_i) next

    hdr <- sub("^>\\s*", "", lines[start_i])
    toks <- strsplit(hdr, "\\s+")[[1]]
    rec_id <- if (length(toks) > 0 && nzchar(toks[1])) toks[1] else if (length(hdr_idx) == 1L) stem else paste0(stem, "_", i)
    rec_id <- gsub("[^A-Za-z0-9._-]", "_", rec_id)
    org_desc <- if (nzchar(hdr)) hdr else paste("Phage isolate", rec_id)

    nt_seq <- toupper(gsub("[^A-Za-z]", "", paste(lines[(start_i + 1L):end_i], collapse = "")))
    if (!nzchar(nt_seq)) next

    chars <- strsplit(nt_seq, "")[[1]]
    len_bp <- as.integer(length(chars))
    gc_val <- round(sum(chars %in% c("G", "C")) / len_bp, 4)

    phage_df <- data.frame(
      phage_id = rec_id,
      run_id = NA_character_,
      accession = NA_character_,
      organism = org_desc,
      host = NA_character_,
      length_bp = len_bp,
      gc_content = gc_val,
      topology = "unknown",
      source_type = "genbank",
      source_file = abs_path,
      genome_seq = if (nzchar(nt_seq)) nt_seq else NA_character_,
      stringsAsFactors = FALSE
    )

    gc_df <- tryCatch(
      calc_gc_sliding_window(phage_id = rec_id, nt_seq = nt_seq, window_size = min(1000L, max(100L, as.integer(len_bp / 10L))), step_size = min(200L, max(50L, as.integer(len_bp / 50L)))),
      error = function(e) data.frame()
    )

    bundles[[length(bundles) + 1L]] <- list(
      phage = phage_df,
      gc_tracks = gc_df
    )
  }

  bundles
}
