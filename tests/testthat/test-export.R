testthat::test_that("Non-blocking chunked FASTA streaming writes valid records", {
  tmp_db <- tempfile(fileext = ".sqlite")
  tmp_fasta <- tempfile(fileext = ".faa")
  on.exit(unlink(c(tmp_db, tmp_fasta)), add = TRUE)

  pool <- get_db_pool(db_path = tmp_db)
  on.exit(pool::poolClose(pool), add = TRUE)

  phage_df <- data.frame(
    phage_id = "stream_phage",
    run_id = NA_character_,
    accession = "ACC_001",
    organism = "Phage isolate",
    length_bp = 10000L,
    gc_content = 0.5,
    topology = "linear",
    source_type = "genbank",
    source_file = "test.gbk",
    stringsAsFactors = FALSE
  )

  features_df <- data.frame(
    phage_id = "stream_phage",
    locus_tag = paste0("TAG_", 1:10),
    feature_type = "CDS",
    start_pos = (0:9) * 1000L,
    end_pos = (1:10) * 1000L,
    strand = 1L,
    is_partial = 0L,
    nt_seq = "ATG",
    aa_seq = "MKLL",
    gene_symbol = "geneA",
    stringsAsFactors = FALSE
  )

  db_insert_phage_transaction(pool, phage_df = phage_df, features_df = features_df)

  stream_fasta_export(pool, phage_ids = "stream_phage", seq_type = "aa", output_file = tmp_fasta, chunk_size = 3)

  testthat::expect_true(file.exists(tmp_fasta))
  lines <- readLines(tmp_fasta)
  testthat::expect_equal(sum(grepl("^>TAG_", lines)), 10)
})
