#' Non-Blocking Streamed Data Exporters for Pharos
#'
#' @description
#' Streams FASTA sequences and tabular queries directly to disk in chunks,
#' preventing high RAM spikes and event loop blocking in Shiny.
#'
#' @importFrom DBI dbSendQuery dbFetch dbClearResult
#' @importFrom writexl write_xlsx
#' @export
stream_fasta_export <- function(pool, phage_ids, seq_type = c("aa", "nt"), output_file, chunk_size = 500) {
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

  con <- pool::poolCheckout(pool)
  on.exit(pool::poolReturn(con), add = TRUE)

  res <- DBI::dbSendQuery(con, sql, params = as.list(phage_ids))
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
