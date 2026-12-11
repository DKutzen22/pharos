testthat::test_that("normalize_flag_product strips punctuation and whitespace", {
  testthat::expect_equal(
    normalize_flag_product(c("Terminase, large subunit", "  terminase large subunit ")),
    c("terminase large subunit", "terminase large subunit")
  )
})

testthat::test_that("evaluate_feature_seq_qc detects non-canonical start, internal stop, and short CDS", {
  issues <- evaluate_feature_seq_qc("CDS", "CCCAAAGGGTTT", "MA*KD")
  testthat::expect_true(any(grepl("Non-canonical start codon", issues)))
  testthat::expect_true(any(grepl("Internal stop codon", issues)))
  testthat::expect_true(any(grepl("Very short CDS", issues)))

  ok_aa <- paste(rep("M", 40), collapse = "")
  ok_nt <- paste(rep("ATG", 40), collapse = "")
  testthat::expect_length(evaluate_feature_seq_qc("CDS", ok_nt, ok_aa), 0L)
})

testthat::test_that("compute_phage_feature_flags detects and dismisses hypothetical and seq_qc flags", {
  tmp_db <- tempfile(fileext = ".sqlite")
  on.exit(unlink(tmp_db), add = TRUE)
  pool <- get_db_pool(db_path = tmp_db)
  on.exit(pool::poolClose(pool), add = TRUE)

  DBI::dbExecute(
    pool,
    "INSERT INTO phages (phage_id, accession, length_bp, gc_content, source_type) VALUES ('P1', 'P1', 5000, 0.5, 'phantom')"
  )
  DBI::dbExecute(
    pool,
    "INSERT INTO features (phage_id, locus_tag, feature_type, start_pos, end_pos, strand, nt_seq, aa_seq)
     VALUES ('P1', 'P1_001', 'CDS', 0, 120, 1, 'ATGAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA', 'MKKKKKKKKKKKKKKKKKKKKKKKKKKKKKKKKKKKKKKKK')"
  )
  feat_id <- DBI::dbGetQuery(pool, "SELECT feature_id FROM features WHERE locus_tag = 'P1_001'")$feature_id[1]
  DBI::dbExecute(
    pool,
    "INSERT INTO annotations (feature_id, tool_source, product, phrog_category, is_primary)
     VALUES (?, 'pharokka', 'hypothetical protein', 'unknown function', 1)",
    params = list(feat_id)
  )

  feats_df <- data.frame(
    feature_id = feat_id,
    feature_type = "CDS",
    product = "hypothetical protein",
    nt_seq = paste0("ATG", paste(rep("AAA", 39), collapse = "")),
    aa_seq = paste0("M", paste(rep("K", 39), collapse = "")),
    flag_type = NA_character_,
    safety_severity = NA_character_,
    stringsAsFactors = FALSE
  )

  flags_before <- compute_phage_feature_flags(pool, "P1", feats_df)
  testthat::expect_true("hypothetical" %in% flags_before[[as.character(feat_id)]]$flag_keys)

  dismiss_feature_flag(pool, feat_id, "P1", flag_key = "hypothetical", notes = "Confirmed hypothetical")
  flags_after <- compute_phage_feature_flags(pool, "P1", feats_df)
  testthat::expect_false("hypothetical" %in% flags_after[[as.character(feat_id)]]$flag_keys)
  testthat::expect_equal(flags_after[[as.character(feat_id)]]$flag_count, 0L)
})
