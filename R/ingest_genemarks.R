# GeneMarkS / Ab-Initio Gene Prediction Parsers for Pharos
#
# Parses GeneMarkS and GeneMarkS-2 output files (GFF3/GTF and `.lst` formats)
# into normalized 0-based half-open `[start_pos, end_pos)` data frames ready
# for insertion into the `gene_predictions` table.

# Typed 0-row data.frame matching the gene_predictions table schema
empty_gene_predictions_df <- function() {
  data.frame(
    phage_id = character(0),
    caller = character(0),
    start_pos = integer(0),
    end_pos = integer(0),
    strand = integer(0),
    score = numeric(0),
    start_codon = character(0),
    frame = integer(0),
    notes = character(0),
    stringsAsFactors = FALSE
  )
}

# Resolve caller identifier from explicit argument or file content
resolve_prediction_caller <- function(caller, lines = character(0), sources = character(0)) {
  valid_callers <- c("genemarks", "genemarks2", "prodigal", "phanotate", "glimmer")
  if (!is.null(caller) && length(caller) == 1 && !is.na(caller) && nzchar(trimws(caller))) {
    c_clean <- tolower(trimws(as.character(caller)))
    if (!(c_clean %in% valid_callers)) {
      stop("Unsupported gene prediction caller: ", caller)
    }
    return(c_clean)
  }

  probe <- paste(c(utils::head(lines, 40L), unique(sources)), collapse = "\n")
  if (grepl("genemark\\.hmm-?2|genemarks-?2|gms2", probe, ignore.case = TRUE)) {
    return("genemarks2")
  }
  if (grepl("prodigal", probe, ignore.case = TRUE)) {
    return("prodigal")
  }
  if (grepl("phanotate", probe, ignore.case = TRUE)) {
    return("phanotate")
  }
  if (grepl("glimmer", probe, ignore.case = TRUE)) {
    return("glimmer")
  }
  "genemarks"
}

#' Parse GeneMarkS GFF/GFF3/GTF Lines
#'
#' @param lines Character vector of lines from a GFF/GFF3/GTF file.
#' @param phage_id Phage identifier string.
#' @param caller Optional caller name (\code{"genemarks"}, \code{"genemarks2"},
#'   \code{"prodigal"}, \code{"phanotate"}, or \code{"glimmer"}). Auto-detected
#'   if \code{NULL}.
#' @return A \code{data.frame} formatted for \code{gene_predictions}.
#' @export
parse_genemarks_gff <- function(lines, phage_id, caller = NULL) {
  if (is.null(lines) || length(lines) == 0 || is.null(phage_id) || !nzchar(trimws(phage_id))) {
    return(empty_gene_predictions_df())
  }

  # Truncate at ##FASTA if embedded sequence block is present
  fasta_idx <- which(grepl("^##FASTA\\b", lines, ignore.case = TRUE))
  if (length(fasta_idx) > 0) {
    if (fasta_idx[1] <= 1L) return(empty_gene_predictions_df())
    lines <- lines[seq_len(fasta_idx[1] - 1L)]
  }

  data_lines <- lines[!grepl("^\\s*$", lines) & !grepl("^\\s*#", lines)]
  if (length(data_lines) == 0) {
    return(empty_gene_predictions_df())
  }

  split_rows <- strsplit(data_lines, "\t", fixed = TRUE)
  keep <- vapply(split_rows, function(x) length(x) >= 9L, logical(1))
  split_rows <- split_rows[keep]
  if (length(split_rows) == 0) {
    return(empty_gene_predictions_df())
  }

  mat <- do.call(rbind, lapply(split_rows, `[`, 1:9))
  feat_type <- tolower(trimws(mat[, 3]))
  cds_idx <- which(feat_type == "cds")
  if (length(cds_idx) == 0) {
    return(empty_gene_predictions_df())
  }
  mat <- mat[cds_idx, , drop = FALSE]

  raw_start <- suppressWarnings(as.integer(trimws(mat[, 4])))
  raw_end <- suppressWarnings(as.integer(trimws(mat[, 5])))
  raw_strand <- trimws(mat[, 7])

  valid_idx <- which(!is.na(raw_start) & !is.na(raw_end) & raw_strand %in% c("+", "-"))
  if (length(valid_idx) == 0) {
    return(empty_gene_predictions_df())
  }

  mat <- mat[valid_idx, , drop = FALSE]
  raw_start <- raw_start[valid_idx]
  raw_end <- raw_end[valid_idx]
  raw_strand <- raw_strand[valid_idx]

  # Normalize 1-based inclusive GFF coords to 0-based half-open [start_pos, end_pos)
  start_pos <- pmax(0L, pmin(raw_start, raw_end) - 1L)
  end_pos <- pmax(start_pos + 1L, pmax(raw_start, raw_end))
  strand <- ifelse(raw_strand == "-", -1L, 1L)

  raw_score <- trimws(mat[, 6])
  score <- suppressWarnings(as.numeric(ifelse(raw_score == "." | !nzchar(raw_score), NA_character_, raw_score)))

  raw_frame <- trimws(mat[, 8])
  frame <- ifelse(raw_frame %in% c("0", "1", "2"), suppressWarnings(as.integer(raw_frame)), NA_integer_)

  attrs <- trimws(mat[, 9])
  start_codon <- vapply(attrs, function(a) {
    if (!nzchar(a) || a == ".") return(NA_character_)
    m <- regexec("(?:^|;)\\s*start_codon=([^;\\s]+)", a, ignore.case = TRUE, perl = TRUE)
    reg <- regmatches(a, m)[[1]]
    if (length(reg) >= 2 && nzchar(reg[2])) toupper(reg[2]) else NA_character_
  }, character(1), USE.NAMES = FALSE)

  notes <- ifelse(nzchar(attrs) & attrs != ".", attrs, NA_character_)
  resolved_caller <- resolve_prediction_caller(caller, lines = lines, sources = mat[, 2])

  data.frame(
    phage_id = rep(as.character(phage_id), length(start_pos)),
    caller = rep(resolved_caller, length(start_pos)),
    start_pos = as.integer(start_pos),
    end_pos = as.integer(end_pos),
    strand = as.integer(strand),
    score = as.numeric(score),
    start_codon = as.character(start_codon),
    frame = as.integer(frame),
    notes = as.character(notes),
    stringsAsFactors = FALSE
  )
}

#' Parse GeneMarkS `.lst` Format Lines
#'
#' @param lines Character vector of lines from a GeneMarkS/GeneMarkS-2 `.lst` file.
#' @param phage_id Phage identifier string.
#' @param caller Optional caller name. Auto-detected if \code{NULL}.
#' @return A \code{data.frame} formatted for \code{gene_predictions}.
#' @export
parse_genemarks_lst <- function(lines, phage_id, caller = NULL) {
  if (is.null(lines) || length(lines) == 0 || is.null(phage_id) || !nzchar(trimws(phage_id))) {
    return(empty_gene_predictions_df())
  }

  # GeneMark .lst gene rows: <gene_num> <+/-> <[<>]?left> <[<>]?right> <length> [class/extra...]
  row_pattern <- "^\\s*(\\d+)\\s+([+-])\\s+([<>]?\\d+)\\s+([<>]?\\d+)\\s+(\\d+)(?:\\s+(.*))?$"
  matched_lines <- grep(row_pattern, lines, value = TRUE, perl = TRUE)
  if (length(matched_lines) == 0) {
    return(empty_gene_predictions_df())
  }

  m <- regexec(row_pattern, matched_lines, perl = TRUE)
  parts_list <- regmatches(matched_lines, m)
  valid <- vapply(parts_list, function(p) length(p) >= 6L, logical(1))
  parts_list <- parts_list[valid]
  if (length(parts_list) == 0) {
    return(empty_gene_predictions_df())
  }

  gene_nums <- vapply(parts_list, `[`, character(1), 2L)
  raw_strand <- vapply(parts_list, `[`, character(1), 3L)
  raw_start <- suppressWarnings(as.integer(gsub("[<>]", "", vapply(parts_list, `[`, character(1), 4L))))
  raw_end <- suppressWarnings(as.integer(gsub("[<>]", "", vapply(parts_list, `[`, character(1), 5L))))
  trailing <- vapply(parts_list, function(p) if (length(p) >= 7L) trimws(p[7L]) else "", character(1))

  ok <- !is.na(raw_start) & !is.na(raw_end) & raw_strand %in% c("+", "-")
  if (!any(ok)) {
    return(empty_gene_predictions_df())
  }

  raw_start <- raw_start[ok]
  raw_end <- raw_end[ok]
  raw_strand <- raw_strand[ok]
  gene_nums <- gene_nums[ok]
  trailing <- trailing[ok]

  start_pos <- pmax(0L, pmin(raw_start, raw_end) - 1L)
  end_pos <- pmax(start_pos + 1L, pmax(raw_start, raw_end))
  strand <- ifelse(raw_strand == "-", -1L, 1L)

  start_codon <- vapply(trailing, function(tr) {
    if (!nzchar(tr)) return(NA_character_)
    cm <- regexec("\\b(ATG|GTG|TTG|CTG|ATT|ATC|ATA)\\b", tr, ignore.case = TRUE, perl = TRUE)
    reg <- regmatches(tr, cm)[[1]]
    if (length(reg) >= 2 && nzchar(reg[2])) toupper(reg[2]) else NA_character_
  }, character(1), USE.NAMES = FALSE)

  notes <- vapply(seq_along(gene_nums), function(i) {
    if (nzchar(trailing[i])) {
      paste0("gene=", gene_nums[i], ";info=", trailing[i])
    } else {
      paste0("gene=", gene_nums[i])
    }
  }, character(1))

  resolved_caller <- resolve_prediction_caller(caller, lines = lines)

  data.frame(
    phage_id = rep(as.character(phage_id), length(start_pos)),
    caller = rep(resolved_caller, length(start_pos)),
    start_pos = as.integer(start_pos),
    end_pos = as.integer(end_pos),
    strand = as.integer(strand),
    score = rep(NA_real_, length(start_pos)),
    start_codon = as.character(start_codon),
    frame = rep(NA_integer_, length(start_pos)),
    notes = as.character(notes),
    stringsAsFactors = FALSE
  )
}

#' Parse a GeneMarkS Output File (GFF3/GTF or `.lst`)
#'
#' @param file_path Path to the GeneMarkS output file.
#' @param phage_id Phage identifier string.
#' @param caller Optional caller name (\code{"genemarks"}, \code{"genemarks2"},
#'   \code{"prodigal"}, \code{"phanotate"}, or \code{"glimmer"}). Auto-detected
#'   if \code{NULL}.
#' @return A \code{data.frame} formatted for \code{gene_predictions}.
#' @export
parse_genemarks_file <- function(file_path, phage_id, caller = NULL) {
  if (is.null(file_path) || !nzchar(trimws(file_path)) || !file.exists(file_path)) {
    stop("GeneMarkS file not found: ", file_path)
  }

  lines <- readLines(file_path, warn = FALSE)
  if (length(lines) == 0) {
    return(empty_gene_predictions_df())
  }

  if (grepl("\\.lst$", file_path, ignore.case = TRUE)) {
    return(parse_genemarks_lst(lines, phage_id = phage_id, caller = caller))
  }

  res <- parse_genemarks_gff(lines, phage_id = phage_id, caller = caller)
  if (nrow(res) == 0 && !grepl("\\.(gff|gff3|gtf)$", file_path, ignore.case = TRUE)) {
    res <- parse_genemarks_lst(lines, phage_id = phage_id, caller = caller)
  }
  res
}
