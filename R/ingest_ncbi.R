#' NCBI Entrez Fetcher with Exponential Backoff and Validation
#'
#' @description
#' Fetches GenBank records from NCBI Nucleotide using rentrez, wrapping
#' requests in exponential backoff retries and enforcing LOCUS record validation.
#'
#' @param accession NCBI accession string (e.g. 'NC_001416.1').
#' @param api_key NCBI API key (defaults to NCBI_API_KEY environment variable).
#' @param max_retries Maximum number of retry attempts.
#' @param base_delay Base delay in seconds between retries.
#' @return Raw GenBank character string on success.
#' @importFrom rentrez entrez_fetch
#' @export
fetch_ncbi_genbank <- function(accession,
                               api_key = Sys.getenv("NCBI_API_KEY", unset = ""),
                               max_retries = 3,
                               base_delay = 1.0) {
  stopifnot(!is.null(accession), nzchar(trimws(accession)))
  clean_acc <- trimws(accession)

  attempt <- 1
  result <- NULL
  last_err <- NULL

  while (attempt <= max_retries) {
    result <- tryCatch({
      args <- list(
        db = "nucleotide",
        id = clean_acc,
        rettype = "gb",
        retmode = "text"
      )
      if (nzchar(api_key)) {
        args$api_key <- api_key
      }
      do.call(rentrez::entrez_fetch, args)
    }, error = function(e) {
      last_err <<- e$message
      NULL
    })

    if (!is.null(result) && is.character(result) && nzchar(result)) {
      if (grepl("^LOCUS", trimws(result))) {
        return(result)
      } else {
        last_err <- "Downloaded payload does not begin with LOCUS header."
      }
    }

    delay <- base_delay * (2 ^ (attempt - 1))
    Sys.sleep(delay)
    attempt <- attempt + 1
  }

  stop(sprintf(
    "Failed to fetch valid GenBank record for '%s' after %d attempts. Last error: %s",
    clean_acc, max_retries, last_err
  ))
}
