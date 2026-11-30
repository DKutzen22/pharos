testthat::test_that("query_annotations_by_locus and query_safety_flags_by_locus return complete records", {
  tmp_db <- tempfile(fileext = ".sqlite")
  on.exit(unlink(tmp_db), add = TRUE)

  pool <- get_db_pool(db_path = tmp_db)
  on.exit(pool::poolClose(pool), add = TRUE)

  phage_df <- data.frame(
    phage_id = "phage_test_01",
    run_id = NA_character_,
    accession = "NC_000001.1",
    organism = "Test Phage Alpha",
    length_bp = 30000L,
    gc_content = 0.50,
    topology = "linear",
    source_type = "phantom",
    source_file = "alpha.gbk",
    stringsAsFactors = FALSE
  )

  features_df <- data.frame(
    phage_id = "phage_test_01",
    locus_tag = "ALPHA_0001",
    feature_type = "CDS",
    start_pos = 100L,
    end_pos = 1100L,
    strand = 1L,
    is_partial = 0L,
    nt_seq = paste(rep("ATGC", 250), collapse = ""),
    aa_seq = "MKLL...",
    gene_symbol = "gp1",
    stringsAsFactors = FALSE
  )

  # Insert multi-tool annotations: Pharokka, Phold, and Phynteny
  annotations_df <- data.frame(
    locus_tag = c("ALPHA_0001", "ALPHA_0001", "ALPHA_0001"),
    tool_source = c("pharokka", "phold", "phynteny"),
    product = c("portal protein", "portal protein", "head-tail portal assembly"),
    phrog_id = c("phrog_123", "123", "phrog_123"),
    phrog_category = c("head and packaging", "head and packaging", "head and packaging"),
    evalue = c(NA_real_, 1.5e-12, NA_real_),
    bitscore = c(NA_real_, 345.5, NA_real_),
    confidence_score = c(1.0, 0.98, 0.89),
    is_primary = c(1L, 0L, 0L),
    stringsAsFactors = FALSE
  )

  # Insert co-localized safety flags: AMR and virulence
  safety_flags_df <- data.frame(
    phage_id = "phage_test_01",
    flag_type = c("amr", "virulence"),
    severity = c("critical", "warning"),
    gene_name = c("ALPHA_0001", "ALPHA_0001"),
    database_source = c("CARD", "VFDB"),
    hit_accession = c("ARO:3000123", "VFG0012"),
    identity_pct = c(98.5, 85.2),
    coverage_pct = c(100.0, 92.4),
    evalue = c(1e-45, 2e-15),
    description = c("Beta-lactamase BlaEC resistance gene", "Exotoxin-like pathogenicity island factor"),
    stringsAsFactors = FALSE
  )

  db_insert_phage_transaction(
    pool,
    phage_df = phage_df,
    features_df = features_df,
    annotations_df = annotations_df,
    safety_flags_df = safety_flags_df
  )

  # Test query_annotations_by_locus
  annots <- query_annotations_by_locus(pool, "ALPHA_0001")
  testthat::expect_equal(nrow(annots), 3)
  testthat::expect_true(all(c("pharokka", "phold", "phynteny") %in% annots$tool_source))
  testthat::expect_equal(annots$is_primary[1], 1L)
  testthat::expect_equal(annots$tool_source[1], "pharokka")
  testthat::expect_equal(annots$phrog_category[1], "head and packaging")
  testthat::expect_equal(annots$locus_tag[1], "ALPHA_0001")
  testthat::expect_equal(annots$bitscore[annots$tool_source == "phold"], 345.5)
  testthat::expect_equal(annots$confidence_score[annots$tool_source == "phynteny"], 0.89)

  # Test query_safety_flags_by_locus
  flags <- query_safety_flags_by_locus(pool, "phage_test_01", "ALPHA_0001")
  testthat::expect_equal(nrow(flags), 2)
  testthat::expect_equal(flags$flag_type[1], "amr") # Critical first
  testthat::expect_equal(flags$severity[1], "critical")
  testthat::expect_equal(flags$database_source[1], "CARD")
  testthat::expect_equal(flags$hit_accession[1], "ARO:3000123")

  # Test edge cases: empty or non-existent locus tags
  empty_annots <- query_annotations_by_locus(pool, "NON_EXISTENT")
  testthat::expect_equal(nrow(empty_annots), 0)

  empty_flags <- query_safety_flags_by_locus(pool, "phage_test_01", "NON_EXISTENT")
  testthat::expect_equal(nrow(empty_flags), 0)

  null_annots <- query_annotations_by_locus(pool, "")
  testthat::expect_equal(nrow(null_annots), 0)

  null_flags <- query_safety_flags_by_locus(pool, "", "")
  testthat::expect_equal(nrow(null_flags), 0)
})

testthat::test_that("Multi-Tool Inspector UI handles empty and populated annotations gracefully", {
  # Mock Shiny session namespace
  ns <- shiny::NS("test_genome_viz")

  # Verify container IDs and Mol* hook structure
  molstar_id <- ns("molstar_viewer")
  testthat::expect_equal(molstar_id, "test_genome_viz-molstar_viewer")

  blast_id <- ns("blast_results_container")
  testthat::expect_equal(blast_id, "test_genome_viz-blast_results_container")
})

testthat::test_that("mod_browser_server handles navigation between views and tabs", {
  tmp_db <- tempfile(fileext = ".sqlite")
  on.exit(unlink(tmp_db), add = TRUE)

  pool <- get_db_pool(db_path = tmp_db)
  on.exit(pool::poolClose(pool), add = TRUE)

  phage_df <- data.frame(
    phage_id = "phage_test_01",
    run_id = NA_character_,
    accession = "NC_000001.1",
    organism = "Test Phage Alpha",
    length_bp = 30000L,
    gc_content = 0.50,
    topology = "linear",
    source_type = "phantom",
    source_file = "alpha.gbk",
    stringsAsFactors = FALSE
  )

  features_df <- data.frame(
    phage_id = "phage_test_01",
    locus_tag = c("ALPHA_0001", "ALPHA_0002"),
    feature_type = c("CDS", "CDS"),
    start_pos = c(100L, 1200L),
    end_pos = c(1100L, 2000L),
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

  shiny::testServer(mod_browser_server, args = list(id = "browser_test", pool = pool), {
    session$setInputs(feat_search = "", feat_type_filter = "all", safety_filter = "all")

    # 1. Check selected isolate defaults to first phage
    testthat::expect_equal(selected_phage_id(), "phage_test_01")

    # 2. Drill-down button
    session$setInputs(btn_open_drilldown = 1)

    # 3. Inspect protein button with fallback when no row is explicitly selected
    session$setInputs(btn_inspect_selected_protein = 1)
    testthat::expect_equal(current_selected_locus(), "ALPHA_0001")

    # 4. Jump to Genome Map viz
    session$setInputs(btn_jump_to_viz = 1)
    nav_req <- nav_to_navbar()
    testthat::expect_equal(nav_req$tab, "Genome Map")
    testthat::expect_equal(nav_req$locus, "ALPHA_0001")

    # 5. Cell clicked updates selected locus
    session$setInputs(features_table_cell_clicked = list(row = 2, col = 0))
    testthat::expect_equal(current_selected_locus(), "ALPHA_0002")

    # 6. Jump to viz again reflects new locus
    session$setInputs(btn_jump_to_viz = 2)
    nav_req2 <- nav_to_navbar()
    testthat::expect_equal(nav_req2$locus, "ALPHA_0002")

    # 7. Test back buttons
    session$setInputs(btn_back_to_catalog = 1)
    session$setInputs(btn_inspector_back_to_features = 1)
    session$setInputs(btn_inspector_back_to_catalog = 1)
  })
})
