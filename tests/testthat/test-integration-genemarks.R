testthat::test_that("gene_predictions table and indexes are initialized and migrated cleanly", {
  tmp_db <- tempfile(fileext = ".sqlite")
  on.exit(unlink(tmp_db), add = TRUE)

  pool <- get_db_pool(db_path = tmp_db)
  on.exit(pool::poolClose(pool), add = TRUE)

  testthat::expect_true("gene_predictions" %in% DBI::dbListTables(pool))

  idx_df <- DBI::dbGetQuery(
    pool,
    "SELECT name FROM sqlite_master WHERE type = 'index' AND tbl_name = 'gene_predictions'"
  )
  testthat::expect_true(all(c(
    "idx_gene_predictions_phage",
    "idx_gene_predictions_coords",
    "idx_gene_predictions_caller"
  ) %in% idx_df$name))

  # Verify migration creates table if dropped from an older DB
  DBI::dbExecute(pool, "DROP TABLE gene_predictions;")
  testthat::expect_false("gene_predictions" %in% DBI::dbListTables(pool))
  migrate_gene_predictions_table(pool)
  testthat::expect_true("gene_predictions" %in% DBI::dbListTables(pool))
})

testthat::test_that("db_insert_gene_predictions, query_gene_predictions, and overlap queries work", {
  tmp_db <- tempfile(fileext = ".sqlite")
  on.exit(unlink(tmp_db), add = TRUE)

  pool <- get_db_pool(db_path = tmp_db)
  on.exit(pool::poolClose(pool), add = TRUE)

  phage_df <- data.frame(
    phage_id = "phage_gms_01",
    run_id = NA_character_,
    accession = "PHG_GMS_01",
    organism = "Test Phage",
    length_bp = 10000L,
    gc_content = 0.50,
    topology = "linear",
    source_type = "genbank",
    source_file = "test.gbk",
    stringsAsFactors = FALSE
  )

  gms2_df <- data.frame(
    phage_id = "phage_gms_01",
    caller = c("genemarks2", "genemarks2"),
    start_pos = c(100L, 1200L),
    end_pos = c(900L, 2100L),
    strand = c(1L, -1L),
    score = c(55.2, 31.0),
    start_codon = c("ATG", "GTG"),
    frame = c(0L, 1L),
    notes = c("id=1", "id=2"),
    stringsAsFactors = FALSE
  )

  db_insert_phage_transaction(pool, phage_df = phage_df, gene_predictions_df = gms2_df)

  all_preds <- query_gene_predictions(pool, "phage_gms_01")
  testthat::expect_equal(nrow(all_preds), 2L)

  # Insert prodigal predictions without clobbering genemarks2
  prodigal_df <- data.frame(
    phage_id = "phage_gms_01",
    caller = "prodigal",
    start_pos = 103L,
    end_pos = 900L,
    strand = 1L,
    score = 70.1,
    start_codon = "ATG",
    frame = 0L,
    notes = "prodigal_1",
    stringsAsFactors = FALSE
  )
  db_insert_gene_predictions(pool, "phage_gms_01", prodigal_df, replace_caller = TRUE)

  testthat::expect_equal(nrow(query_gene_predictions(pool, "phage_gms_01")), 3L)
  testthat::expect_equal(nrow(query_gene_predictions(pool, "phage_gms_01", caller = "prodigal")), 1L)

  # Replace genemarks2 predictions only
  gms2_updated <- gms2_df[1, , drop = FALSE]
  db_insert_gene_predictions(pool, "phage_gms_01", gms2_updated, replace_caller = TRUE)
  testthat::expect_equal(nrow(query_gene_predictions(pool, "phage_gms_01", caller = "genemarks2")), 1L)
  testthat::expect_equal(nrow(query_gene_predictions(pool, "phage_gms_01", caller = "prodigal")), 1L)

  # Overlap query [500, 1200) overlaps [100, 900) and [103, 900), NOT [1200, 2100)
  ov <- query_overlapping_gene_predictions(pool, "phage_gms_01", start_pos = 500L, end_pos = 1200L)
  testthat::expect_equal(nrow(ov), 2L)
  testthat::expect_true(all(ov$end_pos == 900L))
})

testthat::test_that("ingest_phantom_dir auto-discovers genemarks outputs preferring GFF over LST", {
  tmp_iso <- file.path(tempdir(), paste0("phantom_gms_", as.integer(Sys.time())))
  dir.create(file.path(tmp_iso, "pharokka"), recursive = TRUE, showWarnings = FALSE)
  dir.create(file.path(tmp_iso, "genemarks"), recursive = TRUE, showWarnings = FALSE)
  on.exit(unlink(tmp_iso, recursive = TRUE), add = TRUE)

  mock_tsv <- data.frame(
    gene = "CDS_1",
    start = 100,
    stop = 500,
    strand = "+",
    phrog = "1",
    annot = "portal protein",
    category = "head and packaging",
    stringsAsFactors = FALSE
  )
  utils::write.table(
    mock_tsv,
    file.path(tmp_iso, "pharokka", "pharokka_cds_final_merged_output.tsv"),
    sep = "\t", row.names = FALSE, quote = FALSE
  )

  writeLines(c(
    "##gff-version 3",
    "# GeneMark.hmm-2.0",
    "iso1\tGeneMark.hmm2\tCDS\t95\t500\t88.4\t+\t0\tID=gms_1;start_codon=GTG"
  ), file.path(tmp_iso, "genemarks", "genemarks.gff"))

  writeLines(c(
    "GeneMarkS",
    "    1        +           1          100          100        1"
  ), file.path(tmp_iso, "genemarks", "genemarks.lst"))

  parsed <- ingest_phantom_dir(tmp_iso)
  testthat::expect_true("gene_predictions" %in% names(parsed))
  testthat::expect_equal(nrow(parsed$gene_predictions), 1L)
  testthat::expect_equal(parsed$gene_predictions$caller, "genemarks2")
  testthat::expect_equal(parsed$gene_predictions$start_pos, 94L)
  testthat::expect_equal(parsed$gene_predictions$end_pos, 500L)
  testthat::expect_equal(parsed$gene_predictions$start_codon, "GTG")
})
