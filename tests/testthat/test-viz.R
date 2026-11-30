testthat::test_that("Genome track and GC track plotters return ggplot objects", {
  features_df <- data.frame(
    phage_id = "viz_phage",
    locus_tag = c("P1_001", "P1_002"),
    feature_type = c("CDS", "CDS"),
    start_pos = c(0L, 1200L),
    end_pos = c(1000L, 2500L),
    strand = c(1L, -1L),
    is_partial = c(0L, 0L),
    gene_symbol = c("orf1", "orf2"),
    product = c("terminase", "portal"),
    phrog_id = c("phrog_1", "phrog_2"),
    phrog_category = c("head and packaging", "connector"),
    color_hex = c("#ff7f0e", "#1f77b4"),
    stringsAsFactors = FALSE
  )

  p_genome <- plot_linear_genome(features_df, color_by = "phrog_category")
  testthat::expect_s3_class(p_genome, "ggplot")

  colors <- get_phrog_colors()
  testthat::expect_type(colors, "character")
  testthat::expect_equal(colors[["head and packaging"]], "#1e40af")

  gc_df <- data.frame(
    window_start = c(0L, 500L),
    window_end = c(500L, 1000L),
    gc_pct = c(0.48, 0.52),
    gc_skew = c(-0.1, 0.1),
    stringsAsFactors = FALSE
  )

  p_gc <- plot_gc_track(gc_df, metric = "gc_pct")
  testthat::expect_s3_class(p_gc, "ggplot")
})

testthat::test_that("Comparative visualizers build matrix and render plots", {
  tmp_db <- tempfile(fileext = ".sqlite")
  on.exit(unlink(tmp_db), add = TRUE)
  pool <- get_db_pool(tmp_db)
  on.exit(pool::poolClose(pool), add = TRUE)

  # Insert 2 test phages
  p1 <- data.frame(phage_id = "p1", accession = "ACC1", organism = "Phage 1", length_bp = 5000L, gc_content = 0.5, topology = "linear", source_type = "genbank", stringsAsFactors = FALSE)
  f1 <- data.frame(phage_id = "p1", locus_tag = "p1_1", feature_type = "CDS", start_pos = 0L, end_pos = 500L, strand = 1L, is_partial = 0L, stringsAsFactors = FALSE)
  a1 <- data.frame(locus_tag = "p1_1", tool_source = "pharokka", product = "terminase", phrog_id = "phrog_1", phrog_category = "head and packaging", is_primary = 1L, stringsAsFactors = FALSE)

  p2 <- data.frame(phage_id = "p2", accession = "ACC2", organism = "Phage 2", length_bp = 5000L, gc_content = 0.5, topology = "linear", source_type = "genbank", stringsAsFactors = FALSE)
  f2 <- data.frame(phage_id = "p2", locus_tag = "p2_1", feature_type = "CDS", start_pos = 0L, end_pos = 500L, strand = 1L, is_partial = 0L, stringsAsFactors = FALSE)
  a2 <- data.frame(locus_tag = "p2_1", tool_source = "pharokka", product = "terminase", phrog_id = "phrog_1", phrog_category = "head and packaging", is_primary = 1L, stringsAsFactors = FALSE)

  db_insert_phage_transaction(pool, phage_df = p1, features_df = f1, annotations_df = a1)
  db_insert_phage_transaction(pool, phage_df = p2, features_df = f2, annotations_df = a2)

  matrix_df <- build_phrog_cluster_matrix(pool, c("p1", "p2"))
  testthat::expect_equal(nrow(matrix_df), 2)
  testthat::expect_equal(matrix_df$cluster_id[1], "phrog_1")

  p_heat <- plot_cluster_heatmap(matrix_df)
  testthat::expect_s3_class(p_heat, "ggplot")

  multi_feats <- query_features_multi(pool, c("p1", "p2"))
  testthat::expect_equal(nrow(multi_feats), 2)

  p_synteny <- plot_synteny_alignment(multi_feats)
  testthat::expect_s3_class(p_synteny, "ggplot")
})
