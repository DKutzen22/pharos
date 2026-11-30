# Structure Resolution and Mol* Integration for Pharos Feature Inspector

#' Get Local Structure Cache Directory
#'
#' @param cache_dir Optional explicit cache directory path.
#' @return Character path to the structure cache directory.
#' @export
get_structure_cache_dir <- function(cache_dir = NULL) {
  if (!is.null(cache_dir) && length(cache_dir) == 1 && !is.na(cache_dir) && nzchar(trimws(cache_dir))) {
    return(trimws(cache_dir))
  }
  base_dir <- trimws(Sys.getenv("PHAROS_STRUCTURE_CACHE", unset = ""))
  if (!nzchar(base_dir)) {
    base_dir <- tools::R_user_dir("pharos", which = "cache")
  }
  file.path(base_dir, "structures")
}

#' Cache 3D Structure Content to Local Disk
#'
#' @param locus_tag Feature locus tag used as the cache filename stem.
#' @param content Character string containing PDB or mmCIF structure coordinates.
#' @param format Structure format extension (\code{"pdb"} or \code{"cif"}).
#' @param cache_dir Optional explicit cache directory path.
#' @return Invisibly returns the written file path, or \code{NULL} on failure.
#' @export
cache_structure_content <- function(locus_tag, content, format = "pdb", cache_dir = NULL) {
  if (is.null(locus_tag) || !nzchar(trimws(locus_tag)) ||
      is.null(content) || !nzchar(content)) {
    return(invisible(NULL))
  }
  target_dir <- get_structure_cache_dir(cache_dir)
  safe_stem <- gsub("[/\\\\]", "_", trimws(locus_tag))
  fmt <- if (tolower(trimws(format)) %in% c("cif", "mmcif")) "cif" else "pdb"
  out_path <- file.path(target_dir, paste0(safe_stem, ".", fmt))

  tryCatch({
    if (!dir.exists(target_dir)) {
      dir.create(target_dir, recursive = TRUE, showWarnings = FALSE)
    }
    writeChar(content, out_path, eos = NULL)
    invisible(out_path)
  }, error = function(e) {
    invisible(NULL)
  })
}

#' Build RCSB PDB Sequence Search v2 Query Payload
#'
#' @param aa_seq Amino acid sequence string.
#' @param evalue_cutoff Maximum E-value threshold (default 0.1).
#' @param identity_cutoff Minimum sequence identity fraction 0-1 (default 0.3).
#' @return A named \code{list} representing the RCSB Search API v2 JSON payload.
#' @export
build_rcsb_seq_query <- function(aa_seq, evalue_cutoff = 0.1, identity_cutoff = 0.3) {
  clean_seq <- gsub("\\s+", "", trimws(as.character(aa_seq)))
  list(
    query = list(
      type = "terminal",
      service = "sequence",
      parameters = list(
        evalue_cutoff = evalue_cutoff,
        identity_cutoff = identity_cutoff,
        sequence_type = "protein",
        value = clean_seq
      )
    ),
    request_options = list(
      paginate = list(start = 0L, rows = 1L)
    ),
    return_type = "polymer_entity"
  )
}

#' Resolve 3D Macromolecular Structure for a Feature
#'
#' Attempts to locate or fetch a 3D coordinate model (.pdb / .cif) for a phage genomic
#' feature across:
#' 1. Local filesystem (cache dir, PHANTOM run directories, user-supplied structures folder, extdata)
#' 2. AlphaFold DB API (via UniProt accession or locus query)
#' 3. UniProt / RCSB PDB API (gene/product lookup and RCSB sequence search)
#' 4. Configurable local/external folding predictor hook or public ESMFold API
#'
#' @param locus_tag Character. The feature's locus tag.
#' @param gene_symbol Character or NULL. Optional gene name/symbol (e.g., 'cro', 'gp10').
#' @param phage_id Character or NULL. Phage isolate identifier.
#' @param phantom_dir Character or NULL. Base directory of PHANTOM run if known.
#' @param custom_dir Character or NULL. Additional directory path to search for structure files.
#' @param product Character or NULL. Functional product annotation for UniProt homolog lookup.
#' @param aa_seq Character or NULL. Amino acid sequence for sequence search and folding fallback.
#' @param cache_dir Character or NULL. Optional local structure cache directory override.
#' @param use_cache Logical. Whether to read from and write to the local structure cache (default TRUE).
#' @param fold_endpoint Character or NULL. Optional HTTP folding endpoint URL (defaults to \code{PHAROS_FOLD_ENDPOINT}).
#' @param fold_cmd Character or NULL. Optional local folding CLI command (defaults to \code{PHAROS_FOLD_CMD}).
#' @param allow_remote Logical. Whether to query remote public databases (AlphaFold DB, UniProt, RCSB PDB, ESMFold) when no local model is found (default TRUE).
#' @return A list with fields:
#'   \item{found}{Logical, TRUE if structure coordinates or remote model URL found.}
#'   \item{source}{Character: 'local', 'alphafold', 'pdb', 'custom_api', 'custom_cli', 'esmfold', or 'none'.}
#'   \item{format}{Character: 'pdb', 'cif', or NULL.}
#'   \item{data_type}{Character: 'url', 'content', or 'none'.}
#'   \item{data}{Character: direct file content string, data URL, or remote CDN URL.}
#'   \item{label}{Character: human-readable label / accession / description.}
#'   \item{error}{Character or NULL: message if resolution failed or not found.}
#' @export
resolve_feature_structure <- function(locus_tag,
                                      gene_symbol = NULL,
                                      phage_id = NULL,
                                      phantom_dir = NULL,
                                      custom_dir = NULL,
                                      product = NULL,
                                      aa_seq = NULL,
                                      cache_dir = NULL,
                                      use_cache = TRUE,
                                      fold_endpoint = NULL,
                                      fold_cmd = NULL,
                                      allow_remote = TRUE) {
  if (is.null(locus_tag) || !nzchar(trimws(locus_tag))) {
    return(list(
      found = FALSE,
      source = "none",
      format = NULL,
      data_type = "none",
      data = NULL,
      label = "No locus tag provided",
      error = "Locus tag is empty."
    ))
  }

  clean_locus <- trimws(locus_tag)
  clean_gene  <- if (!is.null(gene_symbol) && nzchar(trimws(gene_symbol))) trimws(gene_symbol) else NULL
  clean_aa    <- if (!is.null(aa_seq) && nzchar(trimws(aa_seq))) gsub("\\s+", "", trimws(aa_seq)) else NULL

  # --------------------------------------------------------------------------
  # 1. Search Local Filesystem Candidates
  # --------------------------------------------------------------------------
  search_dirs <- character(0)
  if (isTRUE(use_cache)) {
    resolved_cache_dir <- get_structure_cache_dir(cache_dir)
    if (dir.exists(resolved_cache_dir)) {
      search_dirs <- c(search_dirs, resolved_cache_dir)
    }
  }
  if (!is.null(custom_dir) && nzchar(custom_dir) && dir.exists(custom_dir)) {
    search_dirs <- c(search_dirs, custom_dir)
  }
  if (!is.null(phantom_dir) && nzchar(phantom_dir) && dir.exists(phantom_dir)) {
    search_dirs <- c(search_dirs, phantom_dir)
    search_dirs <- c(search_dirs, file.path(phantom_dir, "phold"))
    search_dirs <- c(search_dirs, file.path(phantom_dir, "structures"))
    search_dirs <- c(search_dirs, file.path(phantom_dir, "alphafold"))
    search_dirs <- c(search_dirs, file.path(phantom_dir, "colabfold"))
  }
  if (!is.null(phage_id) && nzchar(phage_id)) {
    # Check default PHANTOM Output location relative to current working dir or workspace
    phage_ids <- unique(c(phage_id, sub("\\.\\d+$", "", phage_id)))
    base_prefixes <- c(file.path("phantom", "Output"), file.path("..", "phantom", "Output"))
    for (pid in phage_ids) {
      for (bp in base_prefixes) {
        repo_cand <- file.path(bp, pid)
        if (dir.exists(repo_cand)) {
          search_dirs <- c(search_dirs, repo_cand, file.path(repo_cand, "phold"), file.path(repo_cand, "structures"))
        }
      }
    }
  }

  # Also check package extdata structures if present
  pkg_extdata <- system.file("extdata", "structures", package = "pharos")
  if (nzchar(pkg_extdata) && dir.exists(pkg_extdata)) {
    search_dirs <- c(search_dirs, pkg_extdata)
  }

  valid_dirs <- if (length(search_dirs) > 0) unique(search_dirs[vapply(search_dirs, dir.exists, logical(1))]) else character(0)

  # Filename patterns to check for this locus
  file_patterns <- c(
    paste0("^", clean_locus, "\\.(pdb|cif|mmcif|ent)$"),
    paste0("^.*_", clean_locus, "\\.(pdb|cif|mmcif|ent)$"),
    paste0("^", clean_locus, "_.*\\.(pdb|cif|mmcif|ent)$")
  )
  if (!is.null(clean_gene)) {
    file_patterns <- c(file_patterns, paste0("^", clean_gene, "\\.(pdb|cif|mmcif|ent)$"))
  }

  for (d in valid_dirs) {
    all_files <- list.files(d, full.names = TRUE, recursive = TRUE)
    for (pat in file_patterns) {
      matches <- all_files[grepl(pat, basename(all_files), ignore.case = TRUE)]
      if (length(matches) > 0) {
        matched_file <- matches[1]
        ext <- tolower(tools::file_ext(matched_file))
        fmt <- if (ext %in% c("cif", "mmcif")) "cif" else "pdb"
        content_txt <- tryCatch(
          readChar(matched_file, file.info(matched_file)$size),
          error = function(e) NULL
        )
        if (!is.null(content_txt) && nzchar(content_txt)) {
          return(list(
            found = TRUE,
            source = "local",
            format = fmt,
            data_type = "content",
            data = content_txt,
            label = paste0("Local file: ", basename(matched_file)),
            error = NULL
          ))
        }
      }
    }
  }

  if (isTRUE(allow_remote)) {
  # --------------------------------------------------------------------------
  # 2. Query AlphaFold Database API (by Locus or UniProt)
  # --------------------------------------------------------------------------
  # Try direct AlphaFold DB query with locus tag or accession
  af_candidates <- c(clean_locus)
  if (!is.null(clean_gene)) af_candidates <- c(af_candidates, clean_gene)

  for (cand_id in af_candidates) {
    af_res <- tryCatch({
      httr::GET(
        paste0("https://alphafold.ebi.ac.uk/api/prediction/", cand_id),
        httr::timeout(6)
      )
    }, error = function(e) NULL)

    if (!is.null(af_res) && httr::status_code(af_res) == 200) {
      af_data <- tryCatch({
        jsonlite::fromJSON(httr::content(af_res, as = "text", encoding = "UTF-8"))
      }, error = function(e) NULL)

      if (!is.null(af_data)) {
        # Check for cifUrl or pdbUrl
        cif_url <- if (!is.null(af_data$cifUrl)) af_data$cifUrl[1] else NULL
        pdb_url <- if (!is.null(af_data$pdbUrl)) af_data$pdbUrl[1] else NULL
        target_url <- if (!is.null(cif_url) && nzchar(cif_url)) cif_url else pdb_url
        target_fmt <- if (!is.null(cif_url) && nzchar(cif_url)) "cif" else "pdb"

        if (!is.null(target_url) && nzchar(target_url)) {
          return(list(
            found = TRUE,
            source = "alphafold",
            format = target_fmt,
            data_type = "url",
            data = target_url,
            label = paste0("AlphaFold DB (", cand_id, ")"),
            error = NULL
          ))
        }
      }
    }
  }

  # --------------------------------------------------------------------------
  # 3. Query UniProt to map Gene / Locus / Product to Accession and Structures
  # --------------------------------------------------------------------------
  resolve_uniprot_query <- function(up_url) {
    up_res <- tryCatch({
      httr::GET(up_url, httr::timeout(6))
    }, error = function(e) NULL)

    if (!is.null(up_res) && httr::status_code(up_res) == 200) {
      up_data <- tryCatch({
        jsonlite::fromJSON(httr::content(up_res, as = "text", encoding = "UTF-8"))
      }, error = function(e) NULL)

      if (!is.null(up_data) && !is.null(up_data$results) && length(up_data$results) > 0 && nrow(up_data$results) > 0) {
        primary_acc <- up_data$results$primaryAccession[1]

        # Check AlphaFold DB for mapped UniProt Accession
        af_res2 <- tryCatch({
          httr::GET(paste0("https://alphafold.ebi.ac.uk/api/prediction/", primary_acc), httr::timeout(6))
        }, error = function(e) NULL)

        if (!is.null(af_res2) && httr::status_code(af_res2) == 200) {
          af_data2 <- tryCatch({
            jsonlite::fromJSON(httr::content(af_res2, as = "text", encoding = "UTF-8"))
          }, error = function(e) NULL)

          if (!is.null(af_data2)) {
            cif_url <- if (!is.null(af_data2$cifUrl)) af_data2$cifUrl[1] else NULL
            pdb_url <- if (!is.null(af_data2$pdbUrl)) af_data2$pdbUrl[1] else NULL
            target_url <- if (!is.null(cif_url) && nzchar(cif_url)) cif_url else pdb_url
            target_fmt <- if (!is.null(cif_url) && nzchar(cif_url)) "cif" else "pdb"

            if (!is.null(target_url) && nzchar(target_url)) {
              return(list(
                found = TRUE,
                source = "alphafold",
                format = target_fmt,
                data_type = "url",
                data = target_url,
                label = paste0("AlphaFold DB (UniProt: ", primary_acc, ")"),
                error = NULL
              ))
            }
          }
        }

        # If AlphaFold DB did not have it, check UniProt for experimental PDB cross-references
        xrefs <- up_data$results$uniProtKBCrossReferences[[1]]
        if (!is.null(xrefs) && "database" %in% names(xrefs)) {
          pdb_rows <- xrefs[xrefs$database == "PDB", ]
          if (nrow(pdb_rows) > 0 && !is.na(pdb_rows$id[1])) {
            pdb_id <- pdb_rows$id[1]
            rcsb_url <- paste0("https://files.rcsb.org/download/", pdb_id, ".cif")
            return(list(
              found = TRUE,
              source = "pdb",
              format = "cif",
              data_type = "url",
              data = rcsb_url,
              label = paste0("RCSB PDB (ID: ", pdb_id, ", UniProt: ", primary_acc, ")"),
              error = NULL
            ))
          }
        }
      }
    }
    NULL
  }

  uniprot_query <- paste0("query=(", clean_locus, ")")
  if (!is.null(clean_gene)) {
    uniprot_query <- paste0("query=(gene:", clean_gene, "+OR+", clean_locus, ")")
  }
  up_url <- paste0("https://rest.uniprot.org/uniprotkb/search?", uniprot_query, "&format=json&size=1")
  up_hit <- resolve_uniprot_query(up_url)
  if (!is.null(up_hit)) return(up_hit)

  # 3b. Query UniProt by viral protein product name if non-hypothetical
  clean_product <- if (!is.null(product) && nzchar(trimws(product))) trimws(product) else NULL
  if (!is.null(clean_product) && tolower(clean_product) != "hypothetical protein") {
    prod_url <- paste0(
      "https://rest.uniprot.org/uniprotkb/search?query=(protein_name:\"",
      utils::URLencode(clean_product, reserved = TRUE),
      "\")+AND+(taxonomy_id:10239)&format=json&size=1"
    )
    prod_hit <- resolve_uniprot_query(prod_url)
    if (!is.null(prod_hit)) return(prod_hit)
  }

  # If clean_gene looks like a 4-letter PDB code (e.g. 1CRN, 2CRO)
  if (!is.null(clean_gene) && grepl("^[0-9][a-zA-Z0-9]{3}$", clean_gene)) {
    rcsb_res <- tryCatch({
      httr::HEAD(paste0("https://files.rcsb.org/download/", toupper(clean_gene), ".cif"), httr::timeout(4))
    }, error = function(e) NULL)
    if (!is.null(rcsb_res) && httr::status_code(rcsb_res) == 200) {
      return(list(
        found = TRUE,
        source = "pdb",
        format = "cif",
        data_type = "url",
        data = paste0("https://files.rcsb.org/download/", toupper(clean_gene), ".cif"),
        label = paste0("RCSB PDB (ID: ", toupper(clean_gene), ")"),
        error = NULL
      ))
    }
  }

  # 3c. RCSB PDB Sequence Search API (works for any protein length >= 20 aa)
  if (!is.null(clean_aa) && nchar(clean_aa) >= 20) {
    rcsb_seq_res <- tryCatch({
      httr::POST(
        "https://search.rcsb.org/rcsbsearch/v2/query",
        body = build_rcsb_seq_query(clean_aa),
        encode = "json",
        httr::timeout(8)
      )
    }, error = function(e) NULL)

    if (!is.null(rcsb_seq_res) && httr::status_code(rcsb_seq_res) == 200) {
      rcsb_data <- tryCatch({
        jsonlite::fromJSON(httr::content(rcsb_seq_res, as = "text", encoding = "UTF-8"))
      }, error = function(e) NULL)

      if (!is.null(rcsb_data) && !is.null(rcsb_data$result_set) &&
          is.data.frame(rcsb_data$result_set) && nrow(rcsb_data$result_set) > 0 &&
          !is.na(rcsb_data$result_set$identifier[1])) {
        top_id <- sub("_.*$", "", as.character(rcsb_data$result_set$identifier[1]))
        rcsb_url <- paste0("https://files.rcsb.org/download/", top_id, ".cif")
        head_res <- tryCatch(httr::HEAD(rcsb_url, httr::timeout(4)), error = function(e) NULL)
        if (!is.null(head_res) && httr::status_code(head_res) == 200) {
          return(list(
            found = TRUE,
            source = "pdb",
            format = "cif",
            data_type = "url",
            data = rcsb_url,
            label = paste0("RCSB PDB Seq Match (ID: ", top_id, ")"),
            error = NULL
          ))
        }
      }
    }
  }
  } # end if (isTRUE(allow_remote))

  # --------------------------------------------------------------------------
  # 4a. Configurable Local / External Folding Predictor Hook
  # --------------------------------------------------------------------------
  endpoint <- if (!is.null(fold_endpoint) && nzchar(trimws(fold_endpoint))) {
    trimws(fold_endpoint)
  } else {
    trimws(Sys.getenv("PHAROS_FOLD_ENDPOINT", unset = ""))
  }

  if (nzchar(endpoint) && !is.null(clean_aa) && nzchar(clean_aa)) {
    api_key <- trimws(Sys.getenv("PHAROS_FOLD_API_KEY", unset = ""))
    hdrs <- if (nzchar(api_key)) httr::add_headers(Authorization = paste("Bearer", api_key)) else NULL
    api_res <- tryCatch({
      if (!is.null(hdrs)) {
        httr::POST(
          endpoint,
          hdrs,
          body = list(sequence = clean_aa, locus_tag = clean_locus),
          encode = "json",
          httr::timeout(30)
        )
      } else {
        httr::POST(
          endpoint,
          body = list(sequence = clean_aa, locus_tag = clean_locus),
          encode = "json",
          httr::timeout(30)
        )
      }
    }, error = function(e) NULL)

    if (!is.null(api_res) && httr::status_code(api_res) == 200) {
      api_txt <- tryCatch(
        httr::content(api_res, as = "text", encoding = "UTF-8"),
        error = function(e) NULL
      )
      if (!is.null(api_txt) && grepl("^(ATOM|HEADER|PARENT|data_)", api_txt)) {
        api_fmt <- if (grepl("^data_", api_txt)) "cif" else "pdb"
        if (isTRUE(use_cache)) {
          cache_structure_content(clean_locus, api_txt, format = api_fmt, cache_dir = cache_dir)
        }
        return(list(
          found = TRUE,
          source = "custom_api",
          format = api_fmt,
          data_type = "content",
          data = api_txt,
          label = paste0("Custom Fold API (", clean_locus, ")"),
          error = NULL
        ))
      }
    }
  }

  cmd <- if (!is.null(fold_cmd) && nzchar(trimws(fold_cmd))) {
    trimws(fold_cmd)
  } else {
    trimws(Sys.getenv("PHAROS_FOLD_CMD", unset = ""))
  }

  if (nzchar(cmd) && !is.null(clean_aa) && nzchar(clean_aa)) {
    tmp_fasta <- tempfile(fileext = ".fasta")
    out_file <- tempfile(fileext = ".pdb")
    cli_res <- tryCatch({
      writeChar(paste0(">", clean_locus, "\n", clean_aa, "\n"), tmp_fasta, eos = NULL)
      system2(cmd, args = c(tmp_fasta, out_file), stdout = TRUE, stderr = TRUE)
      if (file.exists(out_file) && isTRUE(file.info(out_file)$size > 0)) {
        readChar(out_file, file.info(out_file)$size)
      } else {
        NULL
      }
    }, error = function(e) NULL)
    unlink(c(tmp_fasta, out_file))

    if (!is.null(cli_res) && grepl("^(ATOM|HEADER|PARENT|data_)", cli_res)) {
      cli_fmt <- if (grepl("^data_", cli_res)) "cif" else "pdb"
      if (isTRUE(use_cache)) {
        cache_structure_content(clean_locus, cli_res, format = cli_fmt, cache_dir = cache_dir)
      }
      return(list(
        found = TRUE,
        source = "custom_cli",
        format = cli_fmt,
        data_type = "content",
        data = cli_res,
        label = paste0("Custom Fold CLI (", clean_locus, ")"),
        error = NULL
      ))
    }
  }

  # --------------------------------------------------------------------------
  # 4b. ESMFold API Fallback (for sequences 20-400 aa)
  # --------------------------------------------------------------------------
  if (isTRUE(allow_remote) && !is.null(clean_aa) && nchar(clean_aa) >= 20 && nchar(clean_aa) <= 400) {
    esm_res <- tryCatch({
      httr::POST(
        "https://api.esmatlas.com/foldSequence/v1/pdb/",
        body = clean_aa,
        httr::timeout(15)
      )
    }, error = function(e) NULL)

    if (!is.null(esm_res) && httr::status_code(esm_res) == 200) {
      pdb_txt <- tryCatch(
        httr::content(esm_res, as = "text", encoding = "UTF-8"),
        error = function(e) NULL
      )
      if (!is.null(pdb_txt) && grepl("^(ATOM|HEADER|PARENT)", pdb_txt)) {
        if (isTRUE(use_cache)) {
          cache_structure_content(clean_locus, pdb_txt, format = "pdb", cache_dir = cache_dir)
        }
        return(list(
          found = TRUE,
          source = "esmfold",
          format = "pdb",
          data_type = "content",
          data = pdb_txt,
          label = paste0("ESMFold Predicted Structure (", clean_locus, ")"),
          error = NULL
        ))
      }
    }
  }

  # None found
  list(
    found = FALSE,
    source = "none",
    format = NULL,
    data_type = "none",
    data = NULL,
    label = paste0("No 3D structure found for ", clean_locus),
    error = "No predicted or experimental tertiary structure model found in local PHANTOM run or AlphaFold/PDB databases."
  )
}
