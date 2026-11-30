testthat::test_that("build_gosling_phage_view renders with and without GeneMarkS track", {
  testthat::skip_if_not_installed("shiny.gosling")

  feats <- data.frame(
    phage_id = "test_phage_gms",
    locus_tag = c("P1_001", "P1_002"),
    feature_type = c("CDS", "CDS"),
    start_pos = c(500L, 2000L),
    end_pos = c(1500L, 3500L),
    strand = c(1L, -1L),
    gene_symbol = c("orf1", "orf2"),
    product = c("terminase", "portal"),
    phrog_category = c("head and packaging", "connector"),
    flag_type = c("", ""),
    safety_severity = c("", ""),
    stringsAsFactors = FALSE
  )

  gms_df <- data.frame(
    phage_id = c("test_phage_gms", "test_phage_gms"),
    gene_id = c("gms_1", "gms_2"),
    caller = c("GeneMarkS", "GeneMarkS"),
    start_pos = c(480L, 2010L),
    end_pos = c(1500L, 3490L),
    strand = c(1L, -1L),
    score = c(95.2, 88.4),
    stringsAsFactors = FALSE
  )

  gc_df <- data.frame(
    window_start = c(0L, 2500L),
    window_end = c(2500L, 5000L),
    gc_pct = c(0.48, 0.52),
    gc_skew = c(-0.05, 0.05),
    stringsAsFactors = FALSE
  )

  g_with <- build_gosling_phage_view(
    features_df = feats,
    gc_tracks_df = gc_df,
    gene_predictions_df = gms_df,
    genome_length = 5000L,
    show_genemarks = TRUE,
    show_gc = TRUE,
    show_skew = TRUE,
    component_id = "test_gos_with_gms"
  )
  testthat::expect_s3_class(g_with, "gosling")

  g_without <- build_gosling_phage_view(
    features_df = feats,
    gc_tracks_df = gc_df,
    gene_predictions_df = gms_df,
    genome_length = 5000L,
    show_genemarks = FALSE,
    show_gc = TRUE,
    show_skew = TRUE,
    component_id = "test_gos_without_gms"
  )
  testthat::expect_s3_class(g_without, "gosling")

  g_empty_gms <- build_gosling_phage_view(
    features_df = feats,
    gc_tracks_df = gc_df,
    gene_predictions_df = data.frame(),
    genome_length = 5000L,
    show_genemarks = TRUE,
    component_id = "test_gos_empty_gms"
  )
  testthat::expect_s3_class(g_empty_gms, "gosling")
})

testthat::test_that("build_gosling_phage_view handles origin-wrapping GeneMarkS predictions", {
  testthat::skip_if_not_installed("shiny.gosling")

  feats <- data.frame(
    phage_id = "test_circ_gms",
    locus_tag = "P1_001",
    feature_type = "CDS",
    start_pos = 100L,
    end_pos = 900L,
    strand = 1L,
    gene_symbol = "orf1",
    product = "terminase",
    phrog_category = "head and packaging",
    stringsAsFactors = FALSE
  )

  gms_wrap <- data.frame(
    phage_id = "test_circ_gms",
    gene_id = "gms_wrap",
    caller = "GeneMarkS",
    start_pos = 4800L,
    end_pos = 300L,
    strand = 1L,
    stringsAsFactors = FALSE
  )

  g_wrap <- build_gosling_phage_view(
    features_df = feats,
    gene_predictions_df = gms_wrap,
    genome_length = 5000L,
    show_genemarks = TRUE,
    circular_mode = "split",
    component_id = "test_gos_wrap_gms"
  )
  testthat::expect_s3_class(g_wrap, "gosling")
})

testthat::test_that("build_gosling_feature_micro_track builds valid 3-track gosling view", {
  testthat::skip_if_not_installed("shiny.gosling")

  feat <- data.frame(
    phage_id = "test_phage_micro",
    locus_tag = "P1_005",
    gene_symbol = "terL",
    product = "terminase large subunit",
    start_pos = 1200L,
    end_pos = 2400L,
    strand = 1L,
    stringsAsFactors = FALSE
  )

  gms_df <- data.frame(
    phage_id = "test_phage_micro",
    gene_id = "gms_5",
    caller = "GeneMarkS",
    start_pos = 1185L,
    end_pos = 2400L,
    strand = 1L,
    stringsAsFactors = FALSE
  )

  alt_df <- data.frame(
    is_current = c(FALSE, TRUE),
    codon = c("GTG", "ATG"),
    pos = c(1170L, 1200L),
    offset_bp = c(-30L, 0L),
    protein_len = c(410L, 400L),
    rbs_motif = c("AGGAG", "GGAGG"),
    rbs_spacer = c(7L, 6L),
    rbs_quality = c("Strong", "Strong"),
    aa_seq = c("M...", "M..."),
    stringsAsFactors = FALSE
  )

  g_micro <- build_gosling_feature_micro_track(
    feature_row = feat,
    gene_predictions_df = gms_df,
    alt_starts_df = alt_df,
    genome_length = 10000L,
    flank_bp = 500L,
    component_id = "test_micro_full"
  )
  testthat::expect_s3_class(g_micro, "gosling")
})

testthat::test_that("build_gosling_feature_micro_track handles empty predictions, alt starts, and boundary clamping", {
  testthat::skip_if_not_installed("shiny.gosling")

  testthat::expect_null(build_gosling_feature_micro_track(NULL))
  testthat::expect_null(build_gosling_feature_micro_track(data.frame()))

  edge_feat <- data.frame(
    phage_id = "test_edge",
    locus_tag = "P1_001",
    start_pos = 50L,
    end_pos = 400L,
    strand = -1L,
    stringsAsFactors = FALSE
  )

  g_empty <- build_gosling_feature_micro_track(
    feature_row = edge_feat,
    gene_predictions_df = NULL,
    alt_starts_df = data.frame(),
    genome_length = 600L,
    flank_bp = 500L,
    component_id = "test_micro_empty"
  )
  testthat::expect_s3_class(g_empty, "gosling")
})

testthat::test_that("mod_genome_viz_server selects feature on gosling_click", {
  tmp_db <- tempfile(fileext = ".sqlite")
  on.exit(unlink(tmp_db), add = TRUE)

  pool <- get_db_pool(db_path = tmp_db)
  on.exit(pool::poolClose(pool), add = TRUE)

  phage_df <- data.frame(
    phage_id = "phage_viz_01",
    run_id = NA_character_,
    accession = "NC_000001.1",
    organism = "Test Phage Viz",
    length_bp = 5000L,
    gc_content = 0.50,
    topology = "linear",
    source_type = "phantom",
    source_file = "viz.gbk",
    stringsAsFactors = FALSE
  )

  features_df <- data.frame(
    phage_id = "phage_viz_01",
    locus_tag = c("VIZ_0001", "VIZ_0002"),
    feature_type = c("CDS", "CDS"),
    start_pos = c(100L, 1500L),
    end_pos = c(900L, 2400L),
    strand = c(1L, -1L),
    is_partial = c(0L, 0L),
    nt_seq = c("ATGAAATTTTAA", "ATGCCCCCC"),
    aa_seq = c("MKF*", "MP"),
    gene_symbol = c("gp1", "gp2"),
    stringsAsFactors = FALSE
  )

  db_insert_phage_transaction(
    pool,
    phage_df = phage_df,
    features_df = features_df,
    annotations_df = data.frame(),
    safety_flags_df = data.frame()
  )

  shiny::testServer(
    mod_genome_viz_server,
    args = list(
      id = "viz_test",
      pool = pool,
      selected_phage_id = shiny::reactive("phage_viz_01")
    ),
    {
      # Select by locus_tag
      session$setInputs(gosling_click = list(locus_tag = "VIZ_0002", nonce = 1))
      testthat::expect_equal(session$returned(), "VIZ_0002")

      # Fallback selection by start/end coordinate overlap
      session$setInputs(gosling_click = list(locus_tag = "", start = 100L, end = 900L, nonce = 2))
      testthat::expect_equal(session$returned(), "VIZ_0001")
    }
  )
})
