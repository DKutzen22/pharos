#' Sliding Window GC Content and Skew Calculation
#'
#' @description
#' Pre-computes GC percentage and GC skew (G - C)/(G + C) across a nucleotide
#' sequence in sliding windows. Designed to run during ingestion to avoid
#' runtime plot latency.
#'
#' @param phage_id Phage identifier.
#' @param nt_seq Character string containing DNA nucleotide sequence.
#' @param window_size Window size in base pairs (default: 500).
#' @param step_size Step size in base pairs (default: 250).
#' @return A data.frame with columns: phage_id, window_start, window_end, gc_pct, gc_skew.
#' @export
calc_gc_sliding_window <- function(phage_id, nt_seq, window_size = 500, step_size = 250) {
  stopifnot(is.character(nt_seq), nchar(nt_seq) > 0)
  seq_len <- nchar(nt_seq)

  if (seq_len < window_size) {
    window_size <- seq_len
    step_size <- seq_len
  }

  starts <- seq(1, seq_len - window_size + 1, by = step_size)
  ends <- pmin(starts + window_size - 1, seq_len)
  n_windows <- length(starts)

  upper_seq <- toupper(nt_seq)
  chars <- strsplit(upper_seq, "")[[1]]

  gc_pct_vec <- numeric(n_windows)
  gc_skew_vec <- numeric(n_windows)

  for (i in seq_len_idx(n_windows)) {
    sub_chars <- chars[starts[i]:ends[i]]
    g_count <- sum(sub_chars == "G")
    c_count <- sum(sub_chars == "C")
    total_gc <- g_count + c_count
    total_len <- length(sub_chars)

    gc_pct_vec[i] <- round(total_gc / total_len, 4)
    gc_skew_vec[i] <- if (total_gc > 0) round((g_count - c_count) / total_gc, 4) else 0.0
  }

  data.frame(
    phage_id = phage_id,
    window_start = as.integer(starts - 1), # 0-based coordinate
    window_end = as.integer(ends),
    gc_pct = gc_pct_vec,
    gc_skew = gc_skew_vec,
    stringsAsFactors = FALSE
  )
}

#' Safe Sequence Length Index Vector
#'
#' @param n Non-negative integer length.
#' @return An integer sequence from 1 to \code{n}, or \code{integer(0)} if \code{n <= 0}.
#' @keywords internal
#' @noRd
seq_len_idx <- function(n) {
  if (n <= 0) integer(0) else seq_len(n)
}
