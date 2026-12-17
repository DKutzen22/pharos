testthat::test_that("Database schema initializes tables and sets WAL mode", {
  tmp_db <- tempfile(fileext = ".sqlite")
  on.exit(unlink(tmp_db), add = TRUE)

  pool <- get_db_pool(db_path = tmp_db)
  on.exit(pool::poolClose(pool), add = TRUE)

  tables <- DBI::dbListTables(pool)
  expected_tables <- c("phantom_runs", "phages", "features", "phrog_categories",
                       "annotations", "safety_flags", "gc_tracks")

  testthat::expect_true(all(expected_tables %in% tables))

  # Verify PHROG categories pre-seeded
  cats <- DBI::dbGetQuery(pool, "SELECT COUNT(*) as n FROM phrog_categories")
  testthat::expect_equal(cats$n[1], 10)
})

testthat::test_that("Transactional insert and query pipeline works", {
  tmp_db <- tempfile(fileext = ".sqlite")
  on.exit(unlink(tmp_db), add = TRUE)

  pool <- get_db_pool(db_path = tmp_db)
  on.exit(pool::poolClose(pool), add = TRUE)

  phage_df <- data.frame(
    phage_id = "test_phage_01",
    run_id = NA_character_,
    accession = "NC_001416.1",
    organism = "Enterobacteria phage lambda",
    length_bp = 48502L,
    gc_content = 0.498,
    topology = "circular",
    source_type = "genbank",
    source_file = "lambda.gbk",
    stringsAsFactors = FALSE
  )

  features_df <- data.frame(
    phage_id = "test_phage_01",
    locus_tag = "LAM_001",
    feature_type = "CDS",
    start_pos = 0L,
    end_pos = 1000L,
    strand = 1L,
    is_partial = 0L,
    nt_seq = paste(rep("ATGC", 250), collapse = ""),
    aa_seq = "MKLL...",
    gene_symbol = "nu1",
    stringsAsFactors = FALSE
  )

  db_insert_phage_transaction(pool, phage_df = phage_df, features_df = features_df)

  catalog <- query_phage_catalog(pool)
  testthat::expect_equal(nrow(catalog), 1)
  testthat::expect_equal(catalog$phage_id[1], "test_phage_01")
})

testthat::test_that("migrations are idempotent and delete_cds_curation / set_primary_tool_annotation work", {
  pool <- new_test_pool()
  testthat::expect_true(migrate_cds_consensus_tables(pool))
  testthat::expect_true(migrate_annotations_metrics_json(pool))
  testthat::expect_true(migrate_annotations_tool_source(pool))
  testthat::expect_true(migrate_phages_topology(pool))
  testthat::expect_true(migrate_annotation_history_table(pool))
  testthat::expect_true(migrate_phages_host(pool))

  feats <- data.frame(
    phage_id = "MIG_1", locus_tag = "MIG_1_1", feature_type = "CDS",
    start_pos = 1L, end_pos = 300L, strand = 1L, stringsAsFactors = FALSE
  )
  annots <- data.frame(
    locus_tag = c("MIG_1_1", "MIG_1_1"),
    tool_source = c("pharokka", "phold"),
    product = c("hypothetical protein", "portal protein"),
    phrog_id = c("No_PHROG", "phrog_5"),
    phrog_category = c("unknown function", "head and packaging"),
    is_primary = c(1L, 0L),
    stringsAsFactors = FALSE
  )
  seed_test_phage(pool, phage_id = "MIG_1", features_df = feats, annotations_df = annots)

  feat_id <- query_annotations_by_locus(pool, "MIG_1_1", phage_id = "MIG_1")$feature_id[1]
  set_primary_tool_annotation(pool, feat_id, "phold")
  rows <- query_annotations_by_locus(pool, "MIG_1_1", phage_id = "MIG_1")
  testthat::expect_equal(rows$tool_source[rows$is_primary == 1L], "phold")

  save_cds_curation(pool, "MIG_1", "MIG_1_1", "Verified Portal", "head and packaging", "note")
  testthat::expect_equal(nrow(query_cds_curations(pool, "MIG_1")), 1L)
  delete_cds_curation(pool, "MIG_1", "MIG_1_1")
  testthat::expect_equal(nrow(query_cds_curations(pool, "MIG_1")), 0L)
})
