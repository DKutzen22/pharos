testthat::test_that("resolve_cds_consensus handles all 9 cascade states and precedence", {
  ev <- data.frame(
    genome_id = rep("P1", 9),
    locus_tag = paste0("G", 1:9),
    contig = rep("P1", 9),
    start = seq(0L, 800L, by = 100L),
    end = seq(99L, 899L, by = 100L),
    strand = rep(1L, 9),
    pk_annot = c(
      "terminase", "hypothetical protein", "major capsid", "hypothetical protein",
      "portal protein", "tail fiber", "hypothetical protein", "hypothetical protein", "hypothetical protein"
    ),
    pk_category = c(
      "head and packaging", "unknown function", "head and packaging", "unknown function",
      "head and packaging", "tail", "unknown function", "unknown function", "unknown function"
    ),
    pk_phrog = c("1", NA, "2", NA, "3", "4", NA, NA, NA),
    pk_evalue = c(1e-20, NA, 1e-30, NA, 1e-20, 1e-20, NA, NA, NA),
    pk_pident = c(40, NA, 50, NA, 45, 45, NA, NA, NA),
    pk_qcov = c(90, NA, 95, NA, 85, 85, NA, NA, NA),
    pk_card = c(NA, "blaTEM-1", NA, NA, NA, NA, NA, NA, NA),
    pk_vfdb = rep(NA_character_, 9),
    pk_defensefinder = rep(NA_character_, 9),
    pk_acr = rep(NA_character_, 9),
    ph_product = c(
      "old phold", "phold hypo", "capsid struct", "endolysin",
      "hypothetical protein", "holin", "putative tail", "hypothetical protein", "hypothetical protein"
    ),
    ph_function = c(
      "head and packaging", "unknown function", "head and packaging", "lysis",
      "unknown function", "lysis", "tail", "unknown function", "unknown function"
    ),
    ph_phrog = c("1", NA, "20", "10", NA, "11", "12", NA, NA),
    ph_annotation_confidence = c("high", "low", "high", "high", "low", "high", "low", "low", "low"),
    ph_prostt5_conf = rep(85, 9),
    ph_evalue = rep(1e-15, 9),
    ph_qcov = rep(0.9, 9),
    ph_tcov = rep(0.9, 9),
    py_function = c(
      "head and packaging", "unknown function", "head and packaging", "lysis",
      "unknown function", "tail", "tail", "lysis", "lysis"
    ),
    py_confidence = c(0.9, 0.2, 0.9, 0.9, 0.3, 0.92, 0.85, 0.91, 0.50),
    py_score = rep(1.0, 9),
    stringsAsFactors = FALSE
  )

  cur <- data.frame(
    genome_id = "P1",
    locus_tag = "G1",
    curated_product = "Curated Terminase",
    curated_category = "head and packaging",
    stringsAsFactors = FALSE
  )

  res <- resolve_cds_consensus(ev, curations_df = cur)
  testthat::expect_equal(res$consensus_status, c(
    "MANUAL_CURATION",
    "SAFETY_OVERRIDE",
    "CONCORDANT",
    "RESCUED_STRUCTURE",
    "SEQUENCE_ONLY",
    "CONFLICT",
    "LOW_FOLD_SYNTENY",
    "RESCUED_SYNTENY",
    "DARK_MATTER"
  ))
  testthat::expect_equal(res$consensus_tier, c(
    "CURATED", "CRITICAL", "HIGH", "HIGH", "HIGH", "REVIEW", "MODERATE", "MODERATE", "NONE"
  ))
  testthat::expect_equal(res$consensus_product[1], "Curated Terminase")
  testthat::expect_equal(res$consensus_category[6], "tail") # Phynteny broke tie in favor of pk_category
  testthat::expect_equal(res$consensus_product[8], "hypothetical protein (putative lysis)")
  testthat::expect_equal(res$evidence_mask[9], "NONE")
})

testthat::test_that("dynamic threshold shift moves RESCUED_SYNTENY to DARK_MATTER", {
  ev <- data.frame(
    genome_id = "P1", locus_tag = "G_SYN",
    pk_annot = "hypothetical protein", pk_category = "unknown function",
    ph_product = "hypothetical protein", ph_function = "unknown function", ph_annotation_confidence = "low",
    py_function = "lysis", py_confidence = 0.82,
    stringsAsFactors = FALSE
  )

  r_low <- resolve_cds_consensus(ev, config = list(py_min_conf = 0.75))
  testthat::expect_equal(r_low$consensus_status[1], "RESCUED_SYNTENY")

  r_high <- resolve_cds_consensus(ev, config = list(py_min_conf = 0.90))
  testthat::expect_equal(r_high$consensus_status[1], "DARK_MATTER")
})

testthat::test_that("Pharokka-only imports and SQLite cds_evidence/cds_curations round-trip cleanly", {
  tmp_db <- tempfile(fileext = ".sqlite")
  on.exit(unlink(tmp_db), add = TRUE)
  pool <- get_db_pool(db_path = tmp_db)
  on.exit(pool::poolClose(pool), add = TRUE)

  tmp_run <- tempfile("pk_only_")
  iso_dir <- file.path(tmp_run, "P_ONLY")
  dir.create(file.path(iso_dir, "pharokka"), recursive = TRUE)
  on.exit(unlink(tmp_run, recursive = TRUE), add = TRUE)

  utils::write.table(
    data.frame(
      gene = "P_ONLY_1", start = 1L, stop = 300L, frame = "+",
      annot = "portal protein", phrog = "phrog_5", category = "head and packaging",
      mmseqs_eVal = 1e-25, mmseqs_seqIdentity = 45.0, mmseqs_qcov = 90.0,
      stringsAsFactors = FALSE
    ),
    file = file.path(iso_dir, "pharokka", "pharokka_cds_final_merged_output.tsv"),
    sep = "\t", row.names = FALSE, quote = FALSE
  )

  parsed <- ingest_phantom_dir(tmp_run)
  testthat::expect_true(nrow(parsed$cds_evidence) == 1L)
  testthat::expect_true(is.na(parsed$cds_evidence$ph_product[1]))
  testthat::expect_true(is.na(parsed$cds_evidence$py_function[1]))

  db_insert_phage_transaction(
    pool = pool,
    phage_df = parsed$phages,
    features_df = parsed$features,
    annotations_df = parsed$annotations,
    phantom_run_df = parsed$phantom_run,
    cds_evidence_df = parsed$cds_evidence
  )

  ev_db <- query_cds_evidence(pool, "P_ONLY")
  testthat::expect_equal(nrow(ev_db), 1L)
  testthat::expect_equal(ev_db$pk_annot[1], "portal protein")

  save_cds_curation(pool, "P_ONLY", "P_ONLY_1", "Manual Portal", "head and packaging", "verified")
  cur_db <- query_cds_curations(pool, "P_ONLY")
  testthat::expect_equal(nrow(cur_db), 1L)
  testthat::expect_equal(cur_db$curated_product[1], "Manual Portal")

  res <- resolve_cds_consensus(ev_db, cur_db)
  testthat::expect_equal(res$consensus_status[1], "MANUAL_CURATION")
})

testthat::test_that("mod_consensus_controls_server and mod_cds_inspector_server react to presets and curations", {
  pool <- new_test_pool()
  seed_test_phage(pool, phage_id = "SHINY_P1")
  ev <- data.frame(
    genome_id = "SHINY_P1", locus_tag = "SHINY_P1_1", contig = "SHINY_P1",
    start = 1L, end = 300L, strand = "+",
    pk_annot = "hypothetical protein", pk_category = "unknown function",
    pk_phrog = "No_PHROG", pk_evalue = NA_real_, pk_pident = NA_real_, pk_qcov = NA_real_,
    pk_card = NA_character_, pk_vfdb = NA_character_, pk_defensefinder = NA_character_, pk_acr = NA_character_,
    ph_product = NA_character_, ph_function = NA_character_, ph_phrog = NA_character_,
    ph_annotation_confidence = NA_character_, ph_prostt5_conf = NA_real_,
    ph_evalue = NA_real_, ph_qcov = NA_real_, ph_tcov = NA_real_,
    py_function = "tail", py_confidence = 0.85, py_score = 0.85,
    stringsAsFactors = FALSE
  )
  cons <- shiny::reactive(resolve_cds_consensus(ev))

  shiny::testServer(mod_consensus_controls_server, args = list(consensus_df = cons), {
    session$setInputs(py_min_conf = 0.90)
    cfg <- session$returned$config()
    testthat::expect_equal(cfg$py_min_conf, 0.90)
    session$setInputs(chip_all = 1L)
    testthat::expect_equal(session$returned$status_filter(), "all")
  })

  sel <- shiny::reactive(cons()[1, , drop = FALSE])
  gid <- shiny::reactive("SHINY_P1")
  changed <- 0L
  shiny::testServer(
    mod_cds_inspector_server,
    args = list(pool = pool, genome_id = gid, selected_row = sel, on_curation_change = function() { changed <<- changed + 1L }),
    {
      session$setInputs(btn_save_curation = 0L, btn_reset_curation = 0L)
      session$setInputs(curated_product = "Tail Fiber", curated_category = "tail", curator_note = "checked", btn_save_curation = 1L)
      testthat::expect_equal(changed, 1L)
      testthat::expect_equal(query_cds_curations(pool, "SHINY_P1")$curated_product[1], "Tail Fiber")
      session$setInputs(btn_reset_curation = 1L)
      testthat::expect_equal(changed, 2L)
      testthat::expect_equal(nrow(query_cds_curations(pool, "SHINY_P1")), 0L)
    }
  )
})
