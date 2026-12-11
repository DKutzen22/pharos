testthat::test_that("insert_custom_gene enforces genome bounds and supports non-CDS types and pasted FASTA", {
  tmp_db <- tempfile(fileext = ".sqlite")
  on.exit(unlink(tmp_db), add = TRUE)
  pool <- get_db_pool(db_path = tmp_db)
  on.exit(pool::poolClose(pool), add = TRUE)

  DBI::dbExecute(
    pool,
    "INSERT INTO phages (phage_id, accession, length_bp, gc_content, source_type) VALUES ('P1', 'P1', 1000, 0.5, 'genbank')"
  )

  # Bounds check
  testthat::expect_error(
    insert_custom_gene(pool, "P1", "P1_oob", start_pos = 900, end_pos = 1200),
    "exceeds genome length"
  )

  # Non-CDS feature (tRNA) does not translate aa_seq
  fid_trna <- insert_custom_gene(
    pool, "P1", "P1_trna1", start_pos = 10, end_pos = 85, strand = 1L,
    product = "tRNA-Met(cat)", nt_seq = ">hdr\nATGGCCGGTTAG", feature_type = "tRNA"
  )
  row_trna <- DBI::dbGetQuery(pool, "SELECT feature_type, nt_seq, aa_seq FROM features WHERE feature_id = ?", params = list(fid_trna))
  testthat::expect_equal(row_trna$feature_type[1], "tRNA")
  testthat::expect_equal(row_trna$nt_seq[1], "ATGGCCGGTTAG")
  testthat::expect_true(is.na(row_trna$aa_seq[1]))

  # Location-aware locus tag suggestion
  testthat::expect_equal(suggest_custom_locus_tag(pool, "P1", start_pos = 50), "P1_trna1a")
  testthat::expect_equal(suggest_custom_locus_tag(pool, "P1", start_pos = NULL), "P1_custom_001")
})

testthat::test_that("insert_custom_gene allows origin-spanning coordinates on circular genomes", {
  tmp_db <- tempfile(fileext = ".sqlite")
  on.exit(unlink(tmp_db), add = TRUE)
  pool <- get_db_pool(db_path = tmp_db)
  on.exit(pool::poolClose(pool), add = TRUE)

  gseq <- paste0("TTTTAA", paste(rep("C", 94), collapse = ""), "ATGAAA")
  DBI::dbExecute(
    pool,
    "INSERT INTO phages (phage_id, accession, length_bp, gc_content, topology, genome_seq, source_type)
     VALUES ('P_CIRC', 'P_CIRC', ?, 0.5, 'circular', ?, 'genbank')",
    params = list(nchar(gseq), gseq)
  )

  fid <- insert_custom_gene(pool, "P_CIRC", "P_CIRC_wrap", start_pos = 100L, end_pos = 112L, strand = 1L)
  row <- DBI::dbGetQuery(pool, "SELECT start_pos, end_pos, nt_seq, aa_seq FROM features WHERE feature_id = ?", params = list(fid))
  testthat::expect_equal(row$nt_seq[1], "ATGAAATTTTAA")
  testthat::expect_equal(row$aa_seq[1], "MKF*")
})
