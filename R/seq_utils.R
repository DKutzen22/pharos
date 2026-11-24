#' Sequence Manipulation and Gene Initiation Analysis Utilities
#'
#' @description
#' Provides standard genetic code translation, reverse complementation,
#' Shine-Dalgarno Ribosome Binding Site (RBS) detection, and in-frame
#' alternative start codon discovery for bacterial and bacteriophage genomes.
#'
#' @name seq_utils
NULL

#' Standard and Phage Bacterial Genetic Code (Table 11) Translation Map
#'
#' @keywords internal
GENETIC_CODE_TABLE_11 <- c(
  "TTT" = "F", "TTC" = "F", "TTA" = "L", "TTG" = "L",
  "TCT" = "S", "TCC" = "S", "TCA" = "S", "TCG" = "S",
  "TAT" = "Y", "TAC" = "Y", "TAA" = "*", "TAG" = "*",
  "TGT" = "C", "TGC" = "C", "TGA" = "*", "TGG" = "W",

  "CTT" = "L", "CTC" = "L", "CTA" = "L", "CTG" = "L",
  "CCT" = "P", "CCC" = "P", "CCA" = "P", "CCG" = "P",
  "CAT" = "H", "CAC" = "H", "CAA" = "Q", "CAG" = "Q",
  "CGT" = "R", "CGC" = "R", "CGA" = "R", "CGG" = "R",

  "ATT" = "I", "ATC" = "I", "ATA" = "I", "ATG" = "M",
  "ACT" = "T", "ACC" = "T", "ACA" = "T", "ACG" = "T",
  "AAT" = "N", "AAC" = "N", "AAA" = "K", "AAG" = "K",
  "AGT" = "S", "AGC" = "S", "AGA" = "R", "AGG" = "R",

  "GTT" = "V", "GTC" = "V", "GTA" = "V", "GTG" = "V",
  "GCT" = "A", "GCC" = "A", "GCA" = "A", "GCG" = "A",
  "GAT" = "D", "GAC" = "D", "GAA" = "E", "GAG" = "E",
  "GGT" = "G", "GGC" = "G", "GGA" = "G", "GGG" = "G"
)

#' Reverse Complement a DNA Sequence
#'
#' @param seq Character string containing DNA nucleotide sequence.
#' @return Uppercase reverse complement DNA string.
#' @export
reverse_complement_dna <- function(seq) {
  if (is.null(seq) || length(seq) == 0 || is.na(seq) || !nzchar(seq)) {
    return("")
  }
  clean_seq <- toupper(gsub("[^A-Za-z]", "", seq))
  if (!nzchar(clean_seq)) return("")

  # Complement mapping
  chartr("ACGTMRWSYKVHDBN", "TGCAKYWSRMBDHVN", paste(rev(strsplit(clean_seq, "")[[1]]), collapse = ""))
}

#' Translate DNA Sequence into Amino Acids (Genetic Code Table 11)
#'
#' @param dna_seq Nucleotide sequence string.
#' @param start_is_methionine Whether to translate the initial start codon as Methionine ('M')
#'   regardless of standard codon table assignment (standard bacterial translation convention).
#' @return Amino acid sequence string.
#' @export
translate_dna <- function(dna_seq, start_is_methionine = TRUE) {
  if (is.null(dna_seq) || length(dna_seq) == 0 || is.na(dna_seq) || !nzchar(dna_seq)) {
    return("")
  }
  dna <- toupper(gsub("[^A-Z]", "", dna_seq))
  dna <- gsub("U", "T", dna) # Allow RNA input
  n <- nchar(dna)
  if (n < 3) return("")

  codons <- substring(dna, seq(1, n - 2, by = 3), seq(3, n, by = 3))
  aa_vec <- unname(GENETIC_CODE_TABLE_11[codons])
  aa_vec[is.na(aa_vec)] <- "X"

  if (start_is_methionine && length(aa_vec) > 0) {
    first_codon <- codons[1]
    if (first_codon %in% c("ATG", "GTG", "TTG", "CTG")) {
      aa_vec[1] <- "M"
    }
  }

  # Stop at first in-frame stop codon
  stop_idx <- which(aa_vec == "*")
  if (length(stop_idx) > 0) {
    aa_vec <- aa_vec[1:stop_idx[1]]
  }

  paste(aa_vec, collapse = "")
}

#' Scan an Upstream Sequence Window for Shine-Dalgarno RBS Motifs
#'
#' @description
#' Scans a 5' untranslated leader region (typically -4 to -20 bp relative to a start codon)
#' for canonical bacterial Shine-Dalgarno motifs:
#' \code{AGGAGG} (Strong), \code{GGAGG} (Strong), \code{GAGG} (Medium),
#' \code{AGGA} (Medium), \code{AAGG} (Weak).
#'
#' @param upstream_seq Nucleotide sequence upstream of the candidate start codon (5' -> 3').
#'   The 3' end of this string immediately precedes the start codon.
#' @param min_spacer Minimum spacer distance between RBS 3' end and start codon (default: 4 bp).
#' @param max_spacer Maximum spacer distance between RBS 3' end and start codon (default: 15 bp).
#' @return A list with \code{motif}, \code{spacer}, \code{score}, and \code{quality}
#'   ("Strong", "Medium", "Weak", or "None").
#' @export
find_rbs_motif <- function(upstream_seq, min_spacer = 3, max_spacer = 16) {
  if (is.null(upstream_seq) || !nzchar(trimws(upstream_seq))) {
    return(list(motif = "-", spacer = NA_integer_, score = 0, quality = "None"))
  }

  seq_up <- toupper(gsub("[^A-Z]", "", upstream_seq))
  seq_up <- gsub("U", "T", seq_up)
  len_up <- nchar(seq_up)

  motifs <- list(
    list(pat = "AGGAGG", score = 10, quality = "Strong"),
    list(pat = "GGAGG",  score = 8,  quality = "Strong"),
    list(pat = "GAGG",   score = 6,  quality = "Medium"),
    list(pat = "AGGA",   score = 5,  quality = "Medium"),
    list(pat = "AAGG",   score = 4,  quality = "Weak"),
    list(pat = "GAG",    score = 2,  quality = "Weak"),
    list(pat = "GGA",    score = 2,  quality = "Weak")
  )

  best_match <- NULL

  for (m in motifs) {
    pat <- m$pat
    matches <- gregexpr(pat, seq_up)[[1]]
    if (matches[1] != -1) {
      for (pos in matches) {
        match_end <- pos + attr(matches, "match.length")[1] - 1
        spacer <- len_up - match_end
        if (spacer >= min_spacer && spacer <= max_spacer) {
          if (is.null(best_match) || m$score > best_match$score ||
              (m$score == best_match$score && abs(spacer - 7) < abs(best_match$spacer - 7))) {
            best_match <- list(
              motif = pat,
              spacer = as.integer(spacer),
              score = m$score,
              quality = m$quality
            )
          }
        }
      }
    }
  }

  if (is.null(best_match)) {
    list(motif = "-", spacer = NA_integer_, score = 0, quality = "None")
  } else {
    best_match
  }
}

#' Identify In-Frame Alternative Start Codons and RBS Sites
#'
#' @description
#' Scans a genomic or CDS neighborhood for alternative in-frame start codons
#' (\code{ATG}, \code{GTG}, \code{TTG}) upstream and downstream of the current
#' annotated start. Evaluates Shine-Dalgarno RBS strength, offset, and translates
#' the resulting protein to the same original stop codon.
#'
#' @param nt_seq Full contig/genome sequence OR gene nucleotide sequence (character string).
#' @param current_start 0-based start coordinate of the feature.
#' @param current_end 0-based end coordinate of the feature.
#' @param strand Strand orientation (\code{1} for forward, \code{-1} for reverse).
#' @param genome_seq Optional full genome sequence string. If NULL and \code{nt_seq}
#'   is longer than the feature span, \code{nt_seq} is treated as the full genome.
#' @param window_bp Number of base pairs to scan upstream and downstream of start (default: 90 bp).
#' @return A tidy data.frame with columns:
#'   \code{is_current}, \code{codon}, \code{pos}, \code{offset_bp}, \code{protein_len},
#'   \code{rbs_motif}, \code{rbs_spacer}, \code{rbs_quality}, \code{aa_seq}.
#' @export
find_alternative_starts <- function(nt_seq,
                                    current_start,
                                    current_end,
                                    strand = 1L,
                                    genome_seq = NULL,
                                    window_bp = 90) {
  strand <- if (strand %in% c("-", "-1", -1L)) -1L else 1L
  current_start <- as.integer(current_start)
  current_end <- as.integer(current_end)
  window_bp <- as.integer(window_bp)

  # Determine if genome_seq is available
  has_genome <- FALSE
  full_dna <- ""

  if (!is.null(genome_seq) && nzchar(trimws(genome_seq))) {
    has_genome <- TRUE
    full_dna <- toupper(gsub("[^A-Z]", "", genome_seq))
  } else if (!is.null(nt_seq) && nchar(nt_seq) > (current_end - current_start)) {
    has_genome <- TRUE
    full_dna <- toupper(gsub("[^A-Z]", "", nt_seq))
  }

  empty_df <- data.frame(
    is_current = logical(0),
    codon = character(0),
    pos = integer(0),
    offset_bp = integer(0),
    protein_len = integer(0),
    rbs_motif = character(0),
    rbs_spacer = integer(0),
    rbs_quality = character(0),
    aa_seq = character(0),
    stringsAsFactors = FALSE
  )

  # Case A: We have the genome sequence
  if (has_genome && nchar(full_dna) >= current_end) {
    genome_len <- nchar(full_dna)

    if (strand == 1L) {
      # Forward strand
      # Stop codon is at coordinates current_end - 3 to current_end (0-based)
      stop_coord_end <- current_end
      cds_dna_current <- substr(full_dna, current_start + 1, stop_coord_end)
      current_codon <- substr(cds_dna_current, 1, 3)

      # In-frame candidate start positions: multiples of 3 bp from current_start
      min_search_pos <- max(0L, current_start - window_bp)
      max_search_pos <- min(stop_coord_end - 6L, current_start + window_bp)

      offsets <- if (current_start >= min_search_pos) seq(from = 0, to = (current_start - min_search_pos), by = 3) else 0
      upstream_candidates <- current_start - offsets[offsets > 0]
      downstream_candidates <- if (max_search_pos >= current_start) seq(from = current_start, to = max_search_pos, by = 3) else current_start
      all_start_positions <- sort(unique(c(upstream_candidates, downstream_candidates)))

      rows <- lapply(all_start_positions, function(st_pos) {
        if (st_pos < 0 || st_pos + 3 > genome_len) return(NULL)
        codon <- substr(full_dna, st_pos + 1, st_pos + 3)
        is_curr <- (st_pos == current_start)

        if (is_curr || codon %in% c("ATG", "GTG", "TTG", "CTG")) {
          # Check whether there's an internal stop codon between st_pos and stop_coord_end
          transcript_dna <- substr(full_dna, st_pos + 1, stop_coord_end)
          trans_aa <- translate_dna(transcript_dna, start_is_methionine = TRUE)
          clean_aa <- sub("\\*$", "", trans_aa)

          # Upstream 30 bp for RBS
          up_start <- max(0L, st_pos - 30L)
          up_seq <- if (st_pos > up_start) substr(full_dna, up_start + 1, st_pos) else ""
          rbs <- find_rbs_motif(up_seq)

          data.frame(
            is_current = is_curr,
            codon = codon,
            pos = as.integer(st_pos),
            offset_bp = as.integer(st_pos - current_start),
            protein_len = nchar(clean_aa),
            rbs_motif = rbs$motif,
            rbs_spacer = rbs$spacer,
            rbs_quality = rbs$quality,
            aa_seq = clean_aa,
            stringsAsFactors = FALSE
          )
        } else {
          NULL
        }
      })
      res <- do.call(rbind, rows)
      if (is.null(res) || nrow(res) == 0) return(empty_df)
      return(res[order(res$offset_bp), ])

    } else {
      # Reverse strand:
      # Transcription goes from current_end down to current_start.
      # Start codon is at 0-based coordinates (current_end - 3) to current_end.
      # Stop codon is at current_start to current_start + 3 on the genomic strand.
      # Stop coordinate on top strand is current_start.
      stop_coord_start <- current_start

      # Candidate starts go in increments of 3 bp relative to current_end.
      # A start located upstream (5' of transcription) means genomic coordinate > current_end.
      # A start located downstream (3' of transcription) means genomic coordinate < current_end.
      min_search_end <- max(stop_coord_start + 6L, current_end - window_bp)
      max_search_end <- min(genome_len, current_end + window_bp)

      offsets <- if (max_search_end >= current_end) seq(from = 0, to = (max_search_end - current_end), by = 3) else 0
      upstream_candidates <- current_end + offsets[offsets > 0]
      downstream_candidates <- if (current_end >= min_search_end) seq(from = current_end, to = min_search_end, by = -3) else current_end
      all_end_positions <- sort(unique(c(upstream_candidates, downstream_candidates)))

      rows <- lapply(all_end_positions, function(end_pos) {
        if (end_pos - 3 < 0 || end_pos > genome_len) return(NULL)
        # Codon on reverse strand
        raw_codon_dna <- substr(full_dna, end_pos - 2, end_pos)
        codon <- reverse_complement_dna(raw_codon_dna)
        is_curr <- (end_pos == current_end)

        if (is_curr || codon %in% c("ATG", "GTG", "TTG", "CTG")) {
          transcript_dna <- reverse_complement_dna(substr(full_dna, stop_coord_start + 1, end_pos))
          trans_aa <- translate_dna(transcript_dna, start_is_methionine = TRUE)
          clean_aa <- sub("\\*$", "", trans_aa)

          # Upstream for reverse strand: genomic positions end_pos to end_pos + 30
          up_end <- min(genome_len, end_pos + 30L)
          up_raw <- if (up_end > end_pos) substr(full_dna, end_pos + 1, up_end) else ""
          up_seq <- reverse_complement_dna(up_raw)
          rbs <- find_rbs_motif(up_seq)

          # Offset: on reverse strand, starting further 5' (upstream) means larger end_pos,
          # so offset_bp = current_end - end_pos (negative = upstream extension, positive = downstream truncation)
          # Alternatively: end_pos - current_end in genomic coordinates.
          # To keep offset_bp intuitive: negative = 5' upstream extension, positive = 3' downstream truncation.
          offset_bp <- (current_end - end_pos)

          data.frame(
            is_current = is_curr,
            codon = codon,
            pos = as.integer(end_pos),
            offset_bp = as.integer(offset_bp),
            protein_len = nchar(clean_aa),
            rbs_motif = rbs$motif,
            rbs_spacer = rbs$spacer,
            rbs_quality = rbs$quality,
            aa_seq = clean_aa,
            stringsAsFactors = FALSE
          )
        } else {
          NULL
        }
      })
      res <- do.call(rbind, rows)
      if (is.null(res) || nrow(res) == 0) return(empty_df)
      return(res[order(res$offset_bp), ])
    }
  }

  # Case B: We only have nt_seq of the CDS itself (no genome context)
  if (!is.null(nt_seq) && nzchar(trimws(nt_seq))) {
    cds_dna <- toupper(gsub("[^A-Z]", "", nt_seq))
    cds_dna <- gsub("U", "T", cds_dna)
    cds_len <- nchar(cds_dna)
    if (cds_len < 30) return(empty_df)

    # In CDS-only mode, we can only scan downstream alternative starts in frame
    max_scan <- min(cds_len - 30L, window_bp)
    offsets <- seq(0, max_scan, by = 3)

    rows <- lapply(offsets, function(off) {
      sub_dna <- substr(cds_dna, off + 1, cds_len)
      codon <- substr(sub_dna, 1, 3)
      is_curr <- (off == 0)

      if (is_curr || codon %in% c("ATG", "GTG", "TTG", "CTG")) {
        trans_aa <- translate_dna(sub_dna, start_is_methionine = TRUE)
        clean_aa <- sub("\\*$", "", trans_aa)

        # For off > 0, we have an upstream portion within the CDS
        up_seq <- if (off > 0) substr(cds_dna, max(1, off - 30 + 1), off) else ""
        rbs <- find_rbs_motif(up_seq)

        data.frame(
          is_current = is_curr,
          codon = codon,
          pos = as.integer(if (strand == 1L) current_start + off else current_end - off),
          offset_bp = as.integer(off),
          protein_len = nchar(clean_aa),
          rbs_motif = rbs$motif,
          rbs_spacer = rbs$spacer,
          rbs_quality = rbs$quality,
          aa_seq = clean_aa,
          stringsAsFactors = FALSE
        )
      } else {
        NULL
      }
    })
    res <- do.call(rbind, rows)
    if (is.null(res) || nrow(res) == 0) return(empty_df)
    return(res[order(res$offset_bp), ])
  }

  empty_df
}
