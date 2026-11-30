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
#' @param window_bp Maximum number of base pairs to scan upstream and downstream
#'   of the current start codon (default: \code{Inf} for full stop-to-stop ORF scan).
#' @return A tidy data.frame with columns:
#'   \code{is_current}, \code{codon}, \code{pos}, \code{offset_bp}, \code{protein_len},
#'   \code{rbs_motif}, \code{rbs_spacer}, \code{rbs_quality}, \code{rbs_start},
#'   \code{rbs_end}, \code{aa_seq}.
#' @export
find_alternative_starts <- function(nt_seq,
                                    current_start,
                                    current_end,
                                    strand = 1L,
                                    genome_seq = NULL,
                                    window_bp = Inf) {
  strand <- if (strand %in% c("-", "-1", -1L)) -1L else 1L
  current_start <- as.integer(current_start)
  current_end <- as.integer(current_end)
  if (is.null(window_bp) || length(window_bp) == 0 || is.na(window_bp)) {
    window_bp <- Inf
  }
  window_bp <- as.numeric(window_bp[1])

  start_codons <- c("ATG", "GTG", "TTG", "CTG")
  stop_codons <- c("TAA", "TAG", "TGA")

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
    rbs_start = integer(0),
    rbs_end = integer(0),
    aa_seq = character(0),
    stringsAsFactors = FALSE
  )

  # Case A: We have the genome sequence
  if (has_genome && nchar(full_dna) >= current_end) {
    genome_len <- nchar(full_dna)

    if (strand == 1L) {
      # Forward strand
      # Upstream: step backwards by 3 bp from current_start - 3 until in-frame stop or window limit
      min_search_pos <- as.integer(max(0, current_start - window_bp))
      upstream_positions <- integer(0)
      st_pos <- current_start - 3L
      while (st_pos >= min_search_pos) {
        codon <- substr(full_dna, st_pos + 1L, st_pos + 3L)
        if (codon %in% stop_codons) {
          break
        }
        if (codon %in% start_codons) {
          upstream_positions <- c(upstream_positions, st_pos)
        }
        st_pos <- st_pos - 3L
      }

      # Downstream: step forwards by 3 bp from current_start until in-frame stop or window limit
      max_search_pos <- as.integer(min(genome_len - 3L, current_start + window_bp))
      downstream_positions <- current_start
      stop_coord_end <- current_end
      st_pos <- current_start + 3L
      while (st_pos <= max_search_pos) {
        codon <- substr(full_dna, st_pos + 1L, st_pos + 3L)
        if (codon %in% stop_codons) {
          stop_coord_end <- st_pos + 3L
          break
        }
        if (codon %in% start_codons) {
          downstream_positions <- c(downstream_positions, st_pos)
        }
        st_pos <- st_pos + 3L
      }

      all_start_positions <- sort(unique(c(upstream_positions, downstream_positions)))

      rows <- lapply(all_start_positions, function(st_pos) {
        if (st_pos < 0L || st_pos + 3L > genome_len) return(NULL)
        codon <- substr(full_dna, st_pos + 1L, st_pos + 3L)
        is_curr <- (st_pos == current_start)

        transcript_dna <- substr(full_dna, st_pos + 1L, stop_coord_end)
        trans_aa <- translate_dna(transcript_dna, start_is_methionine = TRUE)
        clean_aa <- sub("\\*$", "", trans_aa)

        # Upstream 30 bp for RBS
        up_start <- max(0L, st_pos - 30L)
        up_seq <- if (st_pos > up_start) substr(full_dna, up_start + 1L, st_pos) else ""
        rbs <- find_rbs_motif(up_seq)
        rbs_end <- if (!is.na(rbs$spacer) && rbs$motif != "-") as.integer(st_pos - rbs$spacer) else NA_integer_
        rbs_start <- if (!is.na(rbs_end)) as.integer(rbs_end - nchar(rbs$motif)) else NA_integer_

        data.frame(
          is_current = is_curr,
          codon = codon,
          pos = as.integer(st_pos),
          offset_bp = as.integer(st_pos - current_start),
          protein_len = nchar(clean_aa),
          rbs_motif = rbs$motif,
          rbs_spacer = rbs$spacer,
          rbs_quality = rbs$quality,
          rbs_start = rbs_start,
          rbs_end = rbs_end,
          aa_seq = clean_aa,
          stringsAsFactors = FALSE
        )
      })
      res <- do.call(rbind, rows)
      if (is.null(res) || nrow(res) == 0) return(empty_df)
      return(res[order(res$offset_bp), ])

    } else {
      # Reverse strand:
      # Transcription goes from current_end down to current_start.
      # Upstream (5' of transcription): larger genomic end_pos, stepping +3 from current_end + 3
      max_search_end <- as.integer(min(genome_len, current_end + window_bp))
      upstream_ends <- integer(0)
      end_pos <- current_end + 3L
      while (end_pos <= max_search_end) {
        raw_codon_dna <- substr(full_dna, end_pos - 2L, end_pos)
        codon <- reverse_complement_dna(raw_codon_dna)
        if (codon %in% stop_codons) {
          break
        }
        if (codon %in% start_codons) {
          upstream_ends <- c(upstream_ends, end_pos)
        }
        end_pos <- end_pos + 3L
      }

      # Downstream (3' of transcription): smaller genomic end_pos, stepping -3 from current_end
      min_search_end <- as.integer(max(3L, current_end - window_bp))
      downstream_ends <- current_end
      stop_coord_start <- current_start
      end_pos <- current_end - 3L
      while (end_pos >= min_search_end) {
        raw_codon_dna <- substr(full_dna, end_pos - 2L, end_pos)
        codon <- reverse_complement_dna(raw_codon_dna)
        if (codon %in% stop_codons) {
          stop_coord_start <- end_pos - 3L
          break
        }
        if (codon %in% start_codons) {
          downstream_ends <- c(downstream_ends, end_pos)
        }
        end_pos <- end_pos - 3L
      }

      all_end_positions <- sort(unique(c(upstream_ends, downstream_ends)))

      rows <- lapply(all_end_positions, function(end_pos) {
        if (end_pos - 3L < 0L || end_pos > genome_len) return(NULL)
        raw_codon_dna <- substr(full_dna, end_pos - 2L, end_pos)
        codon <- reverse_complement_dna(raw_codon_dna)
        is_curr <- (end_pos == current_end)

        transcript_dna <- reverse_complement_dna(substr(full_dna, stop_coord_start + 1L, end_pos))
        trans_aa <- translate_dna(transcript_dna, start_is_methionine = TRUE)
        clean_aa <- sub("\\*$", "", trans_aa)

        # Upstream for reverse strand: genomic positions end_pos to end_pos + 30
        up_end <- min(genome_len, end_pos + 30L)
        up_raw <- if (up_end > end_pos) substr(full_dna, end_pos + 1L, up_end) else ""
        up_seq <- reverse_complement_dna(up_raw)
        rbs <- find_rbs_motif(up_seq)
        rbs_start <- if (!is.na(rbs$spacer) && rbs$motif != "-") as.integer(end_pos + rbs$spacer) else NA_integer_
        rbs_end <- if (!is.na(rbs_start)) as.integer(rbs_start + nchar(rbs$motif)) else NA_integer_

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
          rbs_start = rbs_start,
          rbs_end = rbs_end,
          aa_seq = clean_aa,
          stringsAsFactors = FALSE
        )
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
    if (cds_len < 3L) return(empty_df)

    # In CDS-only mode, scan downstream alternative starts in frame up to stop codon or window_bp
    max_scan <- as.integer(min(cds_len - 3L, window_bp))
    offsets <- 0L
    off <- 3L
    while (off <= max_scan) {
      codon <- substr(cds_dna, off + 1L, off + 3L)
      if (codon %in% stop_codons) {
        break
      }
      if (codon %in% start_codons) {
        offsets <- c(offsets, off)
      }
      off <- off + 3L
    }

    rows <- lapply(offsets, function(off) {
      sub_dna <- substr(cds_dna, off + 1L, cds_len)
      codon <- substr(sub_dna, 1L, 3L)
      is_curr <- (off == 0L)

      trans_aa <- translate_dna(sub_dna, start_is_methionine = TRUE)
      clean_aa <- sub("\\*$", "", trans_aa)

      # For off > 0, we have an upstream portion within the CDS
      up_seq <- if (off > 0L) substr(cds_dna, max(1L, off - 30L + 1L), off) else ""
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
        rbs_start = NA_integer_,
        rbs_end = NA_integer_,
        aa_seq = clean_aa,
        stringsAsFactors = FALSE
      )
    })
    res <- do.call(rbind, rows)
    if (is.null(res) || nrow(res) == 0) return(empty_df)
    return(res[order(res$offset_bp), ])
  }

  empty_df
}

#' Count Non-Current In-Frame Alternative Start Codons
#'
#' @description
#' Fast counter for non-current (\code{!is_current}) in-frame alternative start
#' codons (\code{ATG}, \code{GTG}, \code{TTG}, \code{CTG}) upstream and
#' downstream of the annotated start codon before the next in-frame stop codon
#' (\code{TAA}, \code{TAG}, \code{TGA}). Uses the same genome-context (Case A)
#' and CDS-only fallback (Case B) logic as \code{find_alternative_starts()}
#' without protein translation or RBS scanning.
#'
#' @param nt_seq Full contig/genome sequence OR gene nucleotide sequence (character string).
#' @param current_start 0-based start coordinate of the feature.
#' @param current_end 0-based end coordinate of the feature.
#' @param strand Strand orientation (\code{1} for forward, \code{-1} for reverse).
#' @param genome_seq Optional full genome sequence string. If NULL and \code{nt_seq}
#'   is longer than the feature span, \code{nt_seq} is treated as the full genome.
#' @param window_bp Maximum number of base pairs to scan upstream and downstream
#'   of the current start codon (default: \code{Inf} for full stop-to-stop ORF scan).
#' @return A single \code{integer(1)} count of non-current alternative start codons
#'   (\code{0L} if none or invalid inputs).
#' @export
count_alternative_starts <- function(nt_seq,
                                     current_start,
                                     current_end,
                                     strand = 1L,
                                     genome_seq = NULL,
                                     window_bp = Inf) {
  strand <- if (strand %in% c("-", "-1", -1L)) -1L else 1L
  current_start <- suppressWarnings(as.integer(current_start[1]))
  current_end <- suppressWarnings(as.integer(current_end[1]))
  if (is.na(current_start) || is.na(current_end) || current_start < 0L || current_end < current_start) {
    return(0L)
  }

  if (is.null(window_bp) || length(window_bp) == 0 || is.na(window_bp[1])) {
    window_bp <- Inf
  }
  window_bp <- suppressWarnings(as.numeric(window_bp[1]))
  if (is.na(window_bp) || window_bp < 0) {
    return(0L)
  }

  start_codons <- c("ATG", "GTG", "TTG", "CTG")
  stop_codons <- c("TAA", "TAG", "TGA")
  rev_start_codons <- c("CAT", "CAC", "CAA", "CAG")
  rev_stop_codons <- c("TTA", "CTA", "TCA")

  has_genome <- FALSE
  full_dna <- ""

  if (!is.null(genome_seq) && length(genome_seq) > 0 && !is.na(genome_seq[1]) && nzchar(trimws(genome_seq[1]))) {
    has_genome <- TRUE
    full_dna <- toupper(gsub("[^A-Z]", "", genome_seq[1]))
  } else if (!is.null(nt_seq) && length(nt_seq) > 0 && !is.na(nt_seq[1]) &&
             nchar(nt_seq[1]) > (current_end - current_start)) {
    has_genome <- TRUE
    full_dna <- toupper(gsub("[^A-Z]", "", nt_seq[1]))
  }

  # Case A: Full genome sequence available
  if (has_genome && nchar(full_dna) >= current_end) {
    genome_len <- nchar(full_dna)
    cnt <- 0L

    if (strand == 1L) {
      min_search_pos <- as.integer(max(0, current_start - window_bp))
      st_pos <- current_start - 3L
      while (st_pos >= min_search_pos) {
        codon <- substr(full_dna, st_pos + 1L, st_pos + 3L)
        if (codon %in% stop_codons) break
        if (codon %in% start_codons) cnt <- cnt + 1L
        st_pos <- st_pos - 3L
      }

      max_search_pos <- as.integer(min(genome_len - 3L, current_start + window_bp))
      st_pos <- current_start + 3L
      while (st_pos <= max_search_pos) {
        codon <- substr(full_dna, st_pos + 1L, st_pos + 3L)
        if (codon %in% stop_codons) break
        if (codon %in% start_codons) cnt <- cnt + 1L
        st_pos <- st_pos + 3L
      }

      return(cnt)
    } else {
      max_search_end <- as.integer(min(genome_len, current_end + window_bp))
      end_pos <- current_end + 3L
      while (end_pos <= max_search_end) {
        raw_codon <- substr(full_dna, end_pos - 2L, end_pos)
        if (raw_codon %in% rev_stop_codons) break
        if (raw_codon %in% rev_start_codons) cnt <- cnt + 1L
        end_pos <- end_pos + 3L
      }

      min_search_end <- as.integer(max(3L, current_end - window_bp))
      end_pos <- current_end - 3L
      while (end_pos >= min_search_end) {
        raw_codon <- substr(full_dna, end_pos - 2L, end_pos)
        if (raw_codon %in% rev_stop_codons) break
        if (raw_codon %in% rev_start_codons) cnt <- cnt + 1L
        end_pos <- end_pos - 3L
      }

      return(cnt)
    }
  }

  # Case B: CDS-only fallback (no genome context)
  if (!is.null(nt_seq) && length(nt_seq) > 0 && !is.na(nt_seq[1]) && nzchar(trimws(nt_seq[1]))) {
    cds_dna <- toupper(gsub("[^A-Z]", "", nt_seq[1]))
    cds_dna <- gsub("U", "T", cds_dna)
    cds_len <- nchar(cds_dna)
    if (cds_len < 3L) return(0L)

    max_scan <- as.integer(min(cds_len - 3L, window_bp))
    cnt <- 0L
    off <- 3L
    while (off <= max_scan) {
      codon <- substr(cds_dna, off + 1L, off + 3L)
      if (codon %in% stop_codons) break
      if (codon %in% start_codons) cnt <- cnt + 1L
      off <- off + 3L
    }
    return(cnt)
  }

  0L
}

#' Load Full Phage Genome Sequence from Source File on Disk
#'
#' @description
#' Queries the \code{phages} table for \code{source_type} and \code{source_file}
#' and reads the full nucleotide sequence from a FASTA file, GenBank file, or
#' PHANTOM isolate directory on disk.
#'
#' @param pool A DBI database connection or pool object.
#' @param phage_id Character scalar identifying the phage record in \code{phages}.
#' @return Uppercase nucleotide sequence string, or \code{NULL} if the record or
#'   source file is missing or unreadable.
#' @export
load_phage_genome_seq <- function(pool, phage_id) {
  if (is.null(pool) || is.null(phage_id) || length(phage_id) == 0 ||
      is.na(phage_id[1]) || !nzchar(trimws(as.character(phage_id[1])))) {
    return(NULL)
  }

  res <- tryCatch(
    DBI::dbGetQuery(
      pool,
      "SELECT source_type, source_file FROM phages WHERE phage_id = ?",
      params = list(as.character(phage_id[1]))
    ),
    error = function(e) data.frame()
  )

  if (nrow(res) == 0 || is.na(res$source_file[1]) || !nzchar(trimws(res$source_file[1]))) {
    return(NULL)
  }

  src_path <- trimws(res$source_file[1])
  if (!file.exists(src_path)) {
    return(NULL)
  }

  if (dir.exists(src_path)) {
    cand_gbk <- file.path(src_path, "pharokka.gbk")
    if (file.exists(cand_gbk)) {
      src_path <- cand_gbk
    } else {
      gbk_files <- list.files(src_path, pattern = "\\.(gbk|gb|gbff)$",
                              full.names = TRUE, ignore.case = TRUE)
      if (length(gbk_files) > 0) {
        src_path <- gbk_files[1]
      } else {
        fa_files <- list.files(src_path, pattern = "\\.(fasta|fa|fna)$",
                               full.names = TRUE, ignore.case = TRUE)
        if (length(fa_files) > 0) {
          src_path <- fa_files[1]
        } else {
          return(NULL)
        }
      }
    }
  }

  if (!file.exists(src_path) || dir.exists(src_path)) {
    return(NULL)
  }

  ext <- tolower(tools::file_ext(src_path))
  lines <- tryCatch(readLines(src_path, warn = FALSE), error = function(e) character(0))
  if (length(lines) == 0) return(NULL)

  if (ext %in% c("fasta", "fa", "fna")) {
    hdr_idx <- grep("^>", lines)
    seq_lines <- if (length(hdr_idx) > 0) {
      start_i <- hdr_idx[1] + 1L
      end_i <- if (length(hdr_idx) > 1) hdr_idx[2] - 1L else length(lines)
      if (start_i <= end_i) lines[start_i:end_i] else character(0)
    } else {
      lines
    }
    seq_str <- toupper(gsub("[^A-Za-z]", "", paste(seq_lines, collapse = "")))
    if (!nzchar(seq_str)) return(NULL)
    return(seq_str)
  }

  if (ext %in% c("gbk", "gb", "gbff")) {
    origin_idx <- grep("^ORIGIN", lines)
    if (length(origin_idx) == 0) return(NULL)
    slash_idx <- grep("^//", lines)
    end_seq_idx <- if (length(slash_idx) > 0) slash_idx[slash_idx > origin_idx[1]][1] else length(lines) + 1L
    if (is.na(end_seq_idx)) end_seq_idx <- length(lines) + 1L
    if (end_seq_idx <= origin_idx[1] + 1L) return(NULL)
    seq_lines <- lines[(origin_idx[1] + 1L):(end_seq_idx - 1L)]
    seq_str <- toupper(gsub("[0-9[:space:]/]", "", paste(seq_lines, collapse = "")))
    if (!nzchar(seq_str)) return(NULL)
    return(seq_str)
  }

  NULL
}
