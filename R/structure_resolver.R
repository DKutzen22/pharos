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

#' Build External Investigation Link Matching Active Structure Tool
#'
#' @param preferred_source Character: \code{"auto"}, \code{"pdb"}, or \code{"esmfold"}.
#' @param res Optional list returned by \code{resolve_feature_structure()}.
#' @param aa_seq Optional amino acid sequence string for sequence-based search URLs.
#' @return A list with \code{url} and \code{label}.
#' @export
build_structure_external_link <- function(preferred_source = "auto", res = NULL, aa_seq = NULL) {
  clean_aa <- if (!is.null(aa_seq) && length(aa_seq) > 0 && !is.na(aa_seq[1]) && nzchar(trimws(aa_seq[1]))) {
    gsub("\\s+", "", trimws(as.character(aa_seq[1])))
  } else {
    NULL
  }

  rcsb_seq_url <- if (!is.null(clean_aa) && nchar(clean_aa) >= 20L) {
    payload <- jsonlite::toJSON(
      build_rcsb_seq_query(clean_aa, evalue_cutoff = 1.0, identity_cutoff = 0.3),
      auto_unbox = TRUE
    )
    paste0("https://www.rcsb.org/search?request=", utils::URLencode(as.character(payload), reserved = TRUE))
  } else {
    "https://www.rcsb.org/search"
  }

  if (!is.null(res) && isTRUE(res$found)) {
    src <- if (!is.null(res$source)) as.character(res$source[1]) else ""
    if (identical(src, "esmfold")) {
      return(list(url = "https://esmatlas.com/resources?action=fold", label = "Open in ESMFold"))
    }
    if (identical(src, "alphafold")) {
      acc <- NULL
      if (!is.null(res$data) && is.character(res$data)) {
        m <- regexec("AF-([A-Za-z0-9]+)-F[0-9]+", res$data[1])
        hits <- regmatches(res$data[1], m)[[1]]
        if (length(hits) >= 2) acc <- hits[2]
      }
      if (is.null(acc) && !is.null(res$label) && is.character(res$label)) {
        m <- regexec("(?:UniProt|Phold hit):\\s*([A-Za-z0-9]+)", res$label[1])
        hits <- regmatches(res$label[1], m)[[1]]
        if (length(hits) >= 2) acc <- hits[2]
      }
      af_url <- if (!is.null(acc) && nzchar(acc)) {
        paste0("https://alphafold.ebi.ac.uk/entry/", acc)
      } else {
        "https://alphafold.ebi.ac.uk/search"
      }
      return(list(url = af_url, label = "Open in AlphaFold DB"))
    }
    return(list(url = rcsb_seq_url, label = "Sequence Search (RCSB PDB)"))
  }

  if (identical(preferred_source, "esmfold")) {
    return(list(url = "https://esmatlas.com/resources?action=fold", label = "Open in ESMFold"))
  }

  list(url = rcsb_seq_url, label = "Sequence Search (RCSB PDB)")
}

#' Extract Structural Hit Identifier from Phold Annotations
#'
#' Parses Phold structural hit identifiers or annotation notes to extract
#' PDB IDs, AlphaFold/UniProt accessions, or BFVD/Foldseek identifiers.
#'
#' @param phold_hit_id Character or NULL. Phold structural hit identifier.
#' @param annotation_notes Character or NULL. Free-text annotation notes.
#' @return A list with \code{id}, \code{type} (\code{"pdb"}, \code{"alphafold"},
#'   \code{"bfvd"}, or \code{"foldseek"}), and \code{raw}, or \code{NULL} if
#'   no recognizable structural identifier is found.
#' @export
extract_phold_structure_id <- function(phold_hit_id = NULL, annotation_notes = NULL) {
  pdb_re <- "^[0-9][A-Za-z0-9]{3}$"
  uniprot_re <- "^[OPQ][0-9][A-Z0-9]{3}[0-9]$|^[A-NR-Z][0-9]([A-Z][A-Z0-9]{2}[0-9]){1,2}$"

  scan_text <- function(txt) {
    if (is.null(txt) || length(txt) == 0L) return(NULL)
    txt <- paste(txt[!is.na(txt)], collapse = " ")
    if (!nzchar(trimws(txt))) return(NULL)

    tokens <- unlist(strsplit(txt, "[\\s,;:|/()\\[\\]{}=]+", perl = TRUE))
    tokens <- tokens[nzchar(tokens)]

    for (raw_tok in tokens) {
      tok <- sub("\\.(cif|mmcif|pdb|ent)(\\.gz)?$", "", raw_tok, ignore.case = TRUE)

      if (grepl("^AF-[A-Z0-9]+-F[0-9]+", tok, ignore.case = TRUE)) {
        acc <- toupper(sub("^AF-([A-Z0-9]+)-F[0-9]+.*$", "\\1", tok, ignore.case = TRUE))
        if (grepl(uniprot_re, acc)) {
          return(list(id = acc, type = "alphafold", raw = raw_tok))
        }
      }

      if (grepl("^BFVD[_-]?", tok, ignore.case = TRUE)) {
        inner <- toupper(sub("^BFVD[_-]?", "", tok, ignore.case = TRUE))
        if (grepl(uniprot_re, inner)) {
          return(list(id = inner, type = "bfvd", raw = raw_tok))
        }
        if (nzchar(inner)) {
          return(list(id = tok, type = "bfvd", raw = raw_tok))
        }
      }

      tok_upper <- toupper(tok)
      if (grepl(uniprot_re, tok_upper)) {
        return(list(id = tok_upper, type = "alphafold", raw = raw_tok))
      }
      base_tok <- sub("_.*$", "", tok_upper)
      if (nzchar(base_tok) && grepl(uniprot_re, base_tok)) {
        return(list(id = base_tok, type = "alphafold", raw = raw_tok))
      }

      pdb_cand <- sub("[_-][A-Za-z0-9]+$", "", tok)
      if (grepl(pdb_re, pdb_cand) && grepl("[A-Za-z]", pdb_cand)) {
        return(list(id = toupper(pdb_cand), type = "pdb", raw = raw_tok))
      }

      if (grepl("^MGYP[0-9]{6,}$", tok_upper)) {
        return(list(id = tok_upper, type = "foldseek", raw = raw_tok))
      }
    }
    NULL
  }

  hit <- scan_text(phold_hit_id)
  if (!is.null(hit)) return(hit)
  scan_text(annotation_notes)
}

#' Compute Mean pLDDT / B-factor from PDB or mmCIF Content
#'
#' Parses per-atom B-factor / pLDDT values from PDB \code{ATOM} records
#' (columns 61-66) or mmCIF \code{_ma_qa_metric_local.metric_value} /
#' \code{_atom_site.B_iso_or_equiv} loop columns.
#'
#' @param content Character string (or vector of lines) containing PDB or mmCIF data.
#' @param format Structure format: \code{"pdb"} (default), \code{"cif"}, or \code{"mmcif"}.
#' @return A \code{numeric(1)} mean pLDDT value, or \code{NA_real_} if unavailable.
#' @export
compute_pdb_mean_plddt <- function(content, format = "pdb") {
  if (is.null(content) || !is.character(content) || length(content) == 0L ||
      all(is.na(content)) || !nzchar(trimws(paste(content, collapse = "")))) {
    return(NA_real_)
  }

  fmt <- if (is.null(format) || !length(format) || is.na(format[1L])) {
    "pdb"
  } else {
    tolower(trimws(as.character(format[1L])))
  }

  lines <- unlist(strsplit(content, "\r?\n"))
  if (length(lines) == 0L) return(NA_real_)

  if (fmt %in% c("cif", "mmcif")) {
    parse_cif_loop_col <- function(target_col) {
      loop_starts <- which(trimws(lines) == "loop_")
      n <- length(lines)
      for (start_i in loop_starts) {
        cols <- character(0)
        j <- start_i + 1L
        while (j <= n) {
          tr <- trimws(lines[j])
          if (!nzchar(tr) || startsWith(tr, "#")) {
            j <- j + 1L
            next
          }
          if (startsWith(tr, "_")) {
            cols <- c(cols, strsplit(tr, "\\s+")[[1L]][1L])
            j <- j + 1L
          } else {
            break
          }
        }
        col_pos <- match(target_col, cols)
        if (is.na(col_pos) || length(cols) == 0L) next

        row_start <- j
        while (j <= n) {
          tr <- trimws(lines[j])
          if (nzchar(tr) && (startsWith(tr, "#") || tr == "loop_" || startsWith(tr, "data_") || startsWith(tr, "_"))) {
            break
          }
          j <- j + 1L
        }
        if (j <= row_start) next

        data_lines <- trimws(lines[row_start:(j - 1L)])
        data_lines <- data_lines[nzchar(data_lines)]
        if (length(data_lines) == 0L) next

        if (!any(grepl("['\"]", data_lines))) {
          split_rows <- strsplit(data_lines, "\\s+")
          raw_vals <- vapply(split_rows, function(x) {
            if (length(x) >= col_pos) x[col_pos] else NA_character_
          }, character(1L))
        } else {
          raw_vals <- vapply(data_lines, function(row) {
            toks <- tryCatch(
              scan(text = row, what = character(), quote = "\"'", quiet = TRUE),
              error = function(e) strsplit(row, "\\s+")[[1L]]
            )
            if (length(toks) >= col_pos) toks[col_pos] else NA_character_
          }, character(1L))
        }

        vals <- suppressWarnings(as.numeric(raw_vals))
        vals <- vals[!is.na(vals) & is.finite(vals)]
        if (length(vals) > 0L) return(vals)
      }
      numeric(0)
    }

    vals <- parse_cif_loop_col("_ma_qa_metric_local.metric_value")
    if (length(vals) == 0L) {
      vals <- parse_cif_loop_col("_atom_site.B_iso_or_equiv")
    }
    if (length(vals) == 0L) return(NA_real_)
    return(mean(vals))
  }

  atom_lines <- lines[startsWith(lines, "ATOM  ") | grepl("^ATOM\\s", lines)]
  atom_lines <- atom_lines[nchar(atom_lines) >= 61L]
  if (length(atom_lines) == 0L) return(NA_real_)

  raw_vals <- trimws(substr(atom_lines, 61L, 66L))
  vals <- suppressWarnings(as.numeric(raw_vals))
  vals <- vals[!is.na(vals) & is.finite(vals)]
  if (length(vals) == 0L) return(NA_real_)
  mean(vals)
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
#' @param phold_hit_id Character or NULL. Optional Phold structural hit ID (PDB ID, UniProt/AlphaFold accession, or BFVD/Foldseek ID).
#' @param annotation_notes Character or NULL. Optional annotation notes that may contain structural hit IDs.
#' @param preferred_source Character. Resolution strategy: \code{"auto"} (default, local -> homologs -> folding),
#'   \code{"pdb"} (local and RCSB/UniProt/AlphaFold homologs only; skip folding), or
#'   \code{"esmfold"} (local/cache and de novo folding only; skip remote homolog lookups).
#' @return A list with fields:
#'   \item{found}{Logical, TRUE if structure coordinates or remote model URL found.}
#'   \item{source}{Character: 'local', 'alphafold', 'pdb', 'custom_api', 'custom_cli', 'esmfold', or 'none'.}
#'   \item{format}{Character: 'pdb', 'cif', or NULL.}
#'   \item{data_type}{Character: 'url', 'content', or 'none'.}
#'   \item{data}{Character: direct file content string, data URL, or remote CDN URL.}
#'   \item{label}{Character: human-readable label / accession / description.}
#'   \item{error}{Character or NULL: message if resolution failed or not found.}
#'   \item{has_aa_for_fold}{Logical: TRUE if \code{aa_seq} is 20-400 aa (eligible for ESMFold API).}
#'   \item{esmfold_skipped_reason}{Character or NULL: explanation when ESMFold is skipped or ineligible.}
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
                                      allow_remote = TRUE,
                                      phold_hit_id = NULL,
                                      annotation_notes = NULL,
                                      preferred_source = c("auto", "pdb", "esmfold")) {
  if (is.null(preferred_source) || length(preferred_source) == 0L) {
    preferred_source <- "auto"
  }
  preferred_source <- match.arg(preferred_source)

  clean_aa <- if (!is.null(aa_seq) && nzchar(trimws(aa_seq))) gsub("\\s+", "", trimws(aa_seq)) else NULL
  aa_len <- if (!is.null(clean_aa)) nchar(clean_aa) else 0L
  has_aa_for_fold <- !is.null(clean_aa) && aa_len >= 20L && aa_len <= 400L

  esmfold_skipped_reason <- if (is.null(clean_aa) || aa_len == 0L) {
    "No amino acid sequence available for ESMFold."
  } else if (aa_len < 20L) {
    sprintf("Sequence length (%d aa) is below the 20 aa ESMFold minimum.", aa_len)
  } else if (aa_len > 400L) {
    sprintf("Sequence length (%d aa) exceeds the 400 aa ESMFold API limit.", aa_len)
  } else if (preferred_source == "pdb") {
    "ESMFold skipped because preferred_source is 'pdb'."
  } else if (!isTRUE(allow_remote)) {
    "ESMFold skipped because allow_remote is FALSE."
  } else {
    NULL
  }

  make_result <- function(found, source, format = NULL, data_type = "none",
                          data = NULL, label = "", error = NULL,
                          skip_reason = esmfold_skipped_reason) {
    list(
      found = found,
      source = source,
      format = format,
      data_type = data_type,
      data = data,
      label = label,
      error = error,
      has_aa_for_fold = has_aa_for_fold,
      esmfold_skipped_reason = skip_reason
    )
  }

  if (is.null(locus_tag) || !nzchar(trimws(locus_tag))) {
    return(make_result(
      found = FALSE,
      source = "none",
      label = "No locus tag provided",
      error = "Locus tag is empty."
    ))
  }

  clean_locus <- trimws(locus_tag)
  clean_gene  <- if (!is.null(gene_symbol) && nzchar(trimws(gene_symbol))) trimws(gene_symbol) else NULL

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
          return(make_result(
            found = TRUE,
            source = "local",
            format = fmt,
            data_type = "content",
            data = content_txt,
            label = paste0("Local file: ", basename(matched_file))
          ))
        }
      }
    }
  }

  if (isTRUE(allow_remote) && preferred_source %in% c("auto", "pdb")) {
    fetch_alphafold_entry <- function(acc, label) {
      af_res <- tryCatch({
        httr::GET(
          paste0("https://alphafold.ebi.ac.uk/api/prediction/", acc),
          httr::timeout(6)
        )
      }, error = function(e) NULL)

      if (!is.null(af_res) && httr::status_code(af_res) == 200) {
        af_data <- tryCatch({
          jsonlite::fromJSON(httr::content(af_res, as = "text", encoding = "UTF-8"))
        }, error = function(e) NULL)

        if (!is.null(af_data)) {
          cif_url <- if (!is.null(af_data$cifUrl)) af_data$cifUrl[1] else NULL
          pdb_url <- if (!is.null(af_data$pdbUrl)) af_data$pdbUrl[1] else NULL
          target_url <- if (!is.null(cif_url) && nzchar(cif_url)) cif_url else pdb_url
          target_fmt <- if (!is.null(cif_url) && nzchar(cif_url)) "cif" else "pdb"

          if (!is.null(target_url) && nzchar(target_url)) {
            return(make_result(
              found = TRUE,
              source = "alphafold",
              format = target_fmt,
              data_type = "url",
              data = target_url,
              label = label
            ))
          }
        }
      }
      NULL
    }

    fetch_rcsb_cif <- function(pdb_id, label) {
      rcsb_url <- paste0("https://files.rcsb.org/download/", toupper(pdb_id), ".cif")
      head_res <- tryCatch(httr::HEAD(rcsb_url, httr::timeout(4)), error = function(e) NULL)
      if (!is.null(head_res) && httr::status_code(head_res) == 200) {
        return(make_result(
          found = TRUE,
          source = "pdb",
          format = "cif",
          data_type = "url",
          data = rcsb_url,
          label = label
        ))
      }
      NULL
    }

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

          af_hit <- fetch_alphafold_entry(
            primary_acc,
            label = paste0("AlphaFold DB (UniProt: ", primary_acc, ")")
          )
          if (!is.null(af_hit)) return(af_hit)

          xrefs <- up_data$results$uniProtKBCrossReferences[[1]]
          if (!is.null(xrefs) && "database" %in% names(xrefs)) {
            pdb_rows <- xrefs[xrefs$database == "PDB", ]
            if (nrow(pdb_rows) > 0 && !is.na(pdb_rows$id[1])) {
              pdb_id <- pdb_rows$id[1]
              return(make_result(
                found = TRUE,
                source = "pdb",
                format = "cif",
                data_type = "url",
                data = paste0("https://files.rcsb.org/download/", pdb_id, ".cif"),
                label = paste0("RCSB PDB (ID: ", pdb_id, ", UniProt: ", primary_acc, ")")
              ))
            }
          }
        }
      }
      NULL
    }

    # ------------------------------------------------------------------------
    # 1b. Direct Phold Structural Hit ID Lookup (PDB / AlphaFold / BFVD)
    # ------------------------------------------------------------------------
    phold_info <- extract_phold_structure_id(phold_hit_id, annotation_notes)
    if (!is.null(phold_info)) {
      if (identical(phold_info$type, "pdb")) {
        phold_pdb <- fetch_rcsb_cif(
          phold_info$id,
          label = paste0("RCSB PDB (Phold hit: ", phold_info$id, ")")
        )
        if (!is.null(phold_pdb)) return(phold_pdb)
      } else {
        phold_af <- fetch_alphafold_entry(
          phold_info$id,
          label = paste0("AlphaFold DB (Phold hit: ", phold_info$id, ")")
        )
        if (!is.null(phold_af)) return(phold_af)

        if (phold_info$type %in% c("alphafold", "uniprot", "bfvd")) {
          up_phold_url <- paste0(
            "https://rest.uniprot.org/uniprotkb/search?query=(accession:",
            phold_info$id,
            ")&format=json&size=1"
          )
          up_phold_hit <- resolve_uniprot_query(up_phold_url)
          if (!is.null(up_phold_hit)) return(up_phold_hit)
        }
      }
    }

    # ------------------------------------------------------------------------
    # 2. RCSB PDB Sequence Search API (primary sequence-based homolog lookup)
    # ------------------------------------------------------------------------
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
          seq_hit <- fetch_rcsb_cif(
            top_id,
            label = paste0("RCSB PDB Seq Match (ID: ", top_id, ")")
          )
          if (!is.null(seq_hit)) return(seq_hit)
        }
      }
    }

    # ------------------------------------------------------------------------
    # 3. Viral-Scoped UniProt Product Lookup (never query by locus_tag)
    # ------------------------------------------------------------------------
    clean_product <- if (!is.null(product) && nzchar(trimws(product))) trimws(product) else NULL
    if (!is.null(clean_product) && !grepl("hypothetical|unknown|uncharacterized", clean_product, ignore.case = TRUE)) {
      prod_url <- paste0(
        "https://rest.uniprot.org/uniprotkb/search?query=(protein_name:\"",
        utils::URLencode(clean_product, reserved = TRUE),
        "\")+AND+(taxonomy_id:10239)&format=json&size=1"
      )
      prod_hit <- resolve_uniprot_query(prod_url)
      if (!is.null(prod_hit)) return(prod_hit)
    }

    # If clean_gene looks explicitly like a 4-letter PDB code (e.g. 1CRN, 2CRO)
    if (!is.null(clean_gene) && grepl("^[0-9][a-zA-Z0-9]{3}$", clean_gene)) {
      pdb_hit <- fetch_rcsb_cif(
        clean_gene,
        label = paste0("RCSB PDB (ID: ", toupper(clean_gene), ")")
      )
      if (!is.null(pdb_hit)) return(pdb_hit)
    }
  } # end if (isTRUE(allow_remote) && preferred_source %in% c("auto", "pdb"))

  if (preferred_source %in% c("auto", "esmfold")) {
    # ------------------------------------------------------------------------
    # 4a. Configurable Local / External Folding Predictor Hook
    # ------------------------------------------------------------------------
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
          return(make_result(
            found = TRUE,
            source = "custom_api",
            format = api_fmt,
            data_type = "content",
            data = api_txt,
            label = paste0("Custom Fold API (", clean_locus, ")")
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
        return(make_result(
          found = TRUE,
          source = "custom_cli",
          format = cli_fmt,
          data_type = "content",
          data = cli_res,
          label = paste0("Custom Fold CLI (", clean_locus, ")")
        ))
      }
    }

    # ------------------------------------------------------------------------
    # 4b. ESMFold API Fallback (for sequences 20-400 aa)
    # ------------------------------------------------------------------------
    if (isTRUE(allow_remote) && has_aa_for_fold) {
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
          return(make_result(
            found = TRUE,
            source = "esmfold",
            format = "pdb",
            data_type = "content",
            data = pdb_txt,
            label = paste0("ESMFold Predicted Structure (", clean_locus, ")"),
            skip_reason = NULL
          ))
        }
      }
    }
  } # end if (preferred_source %in% c("auto", "esmfold"))

  # None found
  make_result(
    found = FALSE,
    source = "none",
    label = paste0("No 3D structure found for ", clean_locus),
    error = "No predicted or experimental tertiary structure model found in local PHANTOM run or AlphaFold/PDB databases."
  )
}
