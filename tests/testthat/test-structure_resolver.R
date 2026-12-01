testthat::test_that("build_rcsb_seq_query builds valid RCSB Search v2 JSON structure", {
  payload <- build_rcsb_seq_query("  MKTIIALSYIFCLVFADYKDDDDA\n  ", evalue_cutoff = 0.05, identity_cutoff = 0.4)

  testthat::expect_type(payload, "list")
  testthat::expect_equal(payload$query$type, "terminal")
  testthat::expect_equal(payload$query$service, "sequence")
  testthat::expect_equal(payload$query$parameters$sequence_type, "protein")
  testthat::expect_equal(payload$query$parameters$evalue_cutoff, 0.05)
  testthat::expect_equal(payload$query$parameters$identity_cutoff, 0.4)
  testthat::expect_equal(payload$query$parameters$value, "MKTIIALSYIFCLVFADYKDDDDA")
  testthat::expect_equal(payload$return_type, "polymer_entity")

  json_str <- jsonlite::toJSON(payload, auto_unbox = TRUE)
  testthat::expect_true(grepl("\"service\":\"sequence\"", json_str, fixed = TRUE))
})

testthat::test_that("cache_structure_content writes file and resolve_feature_structure hits cache in Step 1", {
  tmp_cache <- tempfile("struct_cache_")
  on.exit(unlink(tmp_cache, recursive = TRUE), add = TRUE)

  dummy_pdb <- "HEADER    MOCK STRUCTURE\nATOM      1  N   MET A   1       0.000   0.000   0.000  1.00 90.00           N\n"
  written_path <- cache_structure_content("PHAGE_001", dummy_pdb, format = "pdb", cache_dir = tmp_cache)

  testthat::expect_true(file.exists(written_path))
  testthat::expect_equal(basename(written_path), "PHAGE_001.pdb")

  res <- resolve_feature_structure(
    locus_tag = "PHAGE_001",
    cache_dir = tmp_cache,
    use_cache = TRUE
  )

  testthat::expect_true(res$found)
  testthat::expect_equal(res$source, "local")
  testthat::expect_equal(res$format, "pdb")
  testthat::expect_equal(res$data_type, "content")
  testthat::expect_equal(res$data, dummy_pdb)
})

testthat::test_that("PHAROS_FOLD_CMD hook runs local predictor and caches result", {
  tmp_cache <- tempfile("fold_cache_")
  is_win <- identical(.Platform$OS.type, "windows")
  mock_script <- tempfile("mock_fold_", fileext = if (is_win) ".bat" else ".sh")
  on.exit(unlink(c(tmp_cache, mock_script), recursive = TRUE), add = TRUE)

  if (is_win) {
    writeLines(c(
      "@echo off",
      "echo ATOM      1  CA  ALA A   1       1.000   2.000   3.000  1.00 85.00           C> \"%~2\""
    ), mock_script)
  } else {
    writeLines(c(
      "#!/usr/bin/env bash",
      "cat <<'EOF' > \"$2\"",
      "ATOM      1  CA  ALA A   1       1.000   2.000   3.000  1.00 85.00           C",
      "EOF"
    ), mock_script)
    Sys.chmod(mock_script, mode = "0755")
  }

  old_cmd <- Sys.getenv("PHAROS_FOLD_CMD", unset = NA_character_)
  on.exit({
    if (is.na(old_cmd)) Sys.unsetenv("PHAROS_FOLD_CMD") else Sys.setenv(PHAROS_FOLD_CMD = old_cmd)
  }, add = TRUE)
  Sys.setenv(PHAROS_FOLD_CMD = mock_script)

  res <- resolve_feature_structure(
    locus_tag = "PHAGE_CLI_01",
    aa_seq = "MKKLLVVAAFFYYWW",
    cache_dir = tmp_cache,
    use_cache = TRUE,
    allow_remote = FALSE
  )

  testthat::expect_true(res$found)
  testthat::expect_equal(res$source, "custom_cli")
  testthat::expect_equal(res$format, "pdb")
  testthat::expect_equal(res$data_type, "content")
  testthat::expect_true(grepl("^ATOM", res$data))

  # Verify it was cached to disk and subsequent lookup hits local cache
  cached_file <- file.path(tmp_cache, "PHAGE_CLI_01.pdb")
  testthat::expect_true(file.exists(cached_file))

  Sys.unsetenv("PHAROS_FOLD_CMD")
  res_cached <- resolve_feature_structure(
    locus_tag = "PHAGE_CLI_01",
    cache_dir = tmp_cache,
    use_cache = TRUE,
    allow_remote = FALSE
  )
  testthat::expect_true(res_cached$found)
  testthat::expect_equal(res_cached$source, "local")
})

testthat::test_that("extract_phold_structure_id parses PDB, UniProt, and AlphaFold IDs", {
  pdb_hit <- extract_phold_structure_id(phold_hit_id = "1crn_A")
  testthat::expect_equal(pdb_hit$type, "pdb")
  testthat::expect_equal(pdb_hit$id, "1CRN")

  af_hit <- extract_phold_structure_id(annotation_notes = "Foldseek hit AF-P03712-F1-model_v4")
  testthat::expect_equal(af_hit$type, "alphafold")
  testthat::expect_equal(af_hit$id, "P03712")
})

testthat::test_that("compute_pdb_mean_plddt computes mean B-factor from PDB ATOM lines", {
  pdb_txt <- paste(
    "ATOM      1  N   MET A   1       0.000   0.000   0.000  1.00 85.00           N",
    "ATOM      2  CA  MET A   1       1.000   0.000   0.000  1.00 95.00           C",
    "END",
    sep = "\n"
  )
  testthat::expect_equal(compute_pdb_mean_plddt(pdb_txt, format = "pdb"), 90.0)
  testthat::expect_true(is.na(compute_pdb_mean_plddt("HEADER EMPTY", format = "pdb")))
})

testthat::test_that("resolve_feature_structure reports >400 aa ESMFold skip reason", {
  long_aa <- paste(rep("M", 450), collapse = "")
  res <- resolve_feature_structure(
    locus_tag = "LONG_PROT_01",
    aa_seq = long_aa,
    use_cache = FALSE,
    allow_remote = FALSE
  )
  testthat::expect_false(res$found)
  testthat::expect_false(isTRUE(res$has_aa_for_fold))
  testthat::expect_true(grepl("400 aa", res$esmfold_skipped_reason))
})
