testthat::test_that("Dictionary column resolver standardizes tool outputs", {
  # Mock Pharokka output with non-standard column names
  pharokka_raw <- data.frame(
    gene_id = c("CDS_1", "CDS_2"),
    begin = c(100, 1500),
    stop = c(1200, 2400),
    frame = c("+", "-"),
    annotation = c("terminase", "portal protein"),
    PHROG = c("phrog_1", "phrog_2"),
    functional_category = c("head and packaging", "connector"),
    stringsAsFactors = FALSE
  )

  resolved <- resolve_tool_columns(pharokka_raw, tool = "pharokka")

  testthat::expect_true("locus_tag" %in% colnames(resolved))
  testthat::expect_true("start_pos" %in% colnames(resolved))
  testthat::expect_true("end_pos" %in% colnames(resolved))
  testthat::expect_true("product" %in% colnames(resolved))
  testthat::expect_true("phrog_id" %in% colnames(resolved))
  testthat::expect_true("phrog_category" %in% colnames(resolved))
})

testthat::test_that("Circular feature origin splitting works cleanly", {
  split_res <- split_circular_feature(
    locus_tag = "TERM_LARGE",
    start_pos = 48000,
    genome_length = 48500,
    overlap_bp = 300,
    strand = 1
  )

  testthat::expect_equal(nrow(split_res), 2)
  testthat::expect_equal(split_res$start_pos, c(48000L, 0L))
  testthat::expect_equal(split_res$end_pos, c(48500L, 300L))
  testthat::expect_equal(split_res$is_partial, c(1L, 1L))
})

testthat::test_that("PHANTOM run directory ingestion parses fixtures properly", {
  fixture_dir <- system.file("extdata", "example_data", "phantom_run_fixture", package = "pharos")
  if (!nzchar(fixture_dir) || !dir.exists(fixture_dir)) {
    candidates <- c(
      here::here("inst", "extdata", "example_data", "phantom_run_fixture"),
      here::here("pharos", "inst", "extdata", "example_data", "phantom_run_fixture")
    )
    existing <- candidates[dir.exists(candidates)]
    fixture_dir <- if (length(existing) > 0) existing[1] else ""
  }
  testthat::skip_if_not(nzchar(fixture_dir) && dir.exists(fixture_dir))

  parsed <- ingest_phantom_dir(fixture_dir)
  testthat::expect_equal(nrow(parsed$phages), 1)
  testthat::expect_equal(nrow(parsed$features), 2)
  testthat::expect_equal(nrow(parsed$annotations), 4) # 2 pharokka + 2 phold
  testthat::expect_equal(nrow(parsed$safety_flags), 2) # CARD + VFDB
  testthat::expect_true("head and packaging" %in% parsed$annotations$phrog_category)
})

testthat::test_that("Reverse-strand features with start > stop are normalized to end_pos > start_pos", {
  # Create a mock isolate directory with reverse-strand Pharokka output
  tmp_iso <- file.path(tempdir(), "test_iso_reverse")
  dir.create(file.path(tmp_iso, "pharokka"), recursive = TRUE, showWarnings = FALSE)
  on.exit(unlink(tmp_iso, recursive = TRUE), add = TRUE)

  # Write mock Pharokka TSV with reverse coordinates (5' -> 3')
  mock_tsv <- data.frame(
    gene = c("CDS_FWD", "CDS_REV"),
    start = c(100, 2926),
    stop = c(500, 1826),
    strand = c("+", "-"),
    phrog = c("1", "2"),
    annot = c("portal protein", "tail tube"),
    category = c("head and packaging", "tail"),
    stringsAsFactors = FALSE
  )
  write.table(mock_tsv, file.path(tmp_iso, "pharokka", "pharokka_cds_final_merged_output.tsv"),
              sep = "\t", row.names = FALSE, quote = FALSE)

  parsed <- ingest_phantom_dir(tmp_iso)
  feats <- parsed$features

  testthat::expect_equal(nrow(feats), 2)
  # Check constraints: start_pos >= 0, end_pos > start_pos
  testthat::expect_true(all(feats$end_pos > feats$start_pos))
  testthat::expect_true(all(feats$start_pos >= 0))
  # Check reverse feature: 1826..2926 -> start_pos 1825, end_pos 2926, strand -1
  rev_f <- feats[feats$locus_tag == "CDS_REV", ]
  testthat::expect_equal(rev_f$start_pos, 1825L)
  testthat::expect_equal(rev_f$end_pos, 2926L)
  testthat::expect_equal(rev_f$strand, -1L)
})

testthat::test_that("Ingest PHANTOM directory parses Phynteny and CheckV outputs", {
  # Create a mock isolate directory with Pharokka, Phynteny, and CheckV
  tmp_iso <- file.path(tempdir(), "test_iso_phantom_full")
  dir.create(file.path(tmp_iso, "pharokka"), recursive = TRUE, showWarnings = FALSE)
  dir.create(file.path(tmp_iso, "phynteny"), recursive = TRUE, showWarnings = FALSE)
  dir.create(file.path(tmp_iso, "checkv"), recursive = TRUE, showWarnings = FALSE)
  on.exit(unlink(tmp_iso, recursive = TRUE), add = TRUE)

  # Write mock Pharokka TSV
  mock_pharokka <- data.frame(
    gene = c("CDS_0001", "CDS_0002"),
    start = c(100, 1500),
    stop = c(1200, 2400),
    strand = c("+", "-"),
    phrog = c("254", "4100"),
    annot = c("terminase", "hypothetical protein"),
    category = c("head and packaging", "unknown function"),
    stringsAsFactors = FALSE
  )
  write.table(mock_pharokka, file.path(tmp_iso, "pharokka", "pharokka_cds_final_merged_output.tsv"),
              sep = "\t", row.names = FALSE, quote = FALSE)

  # Write mock Phynteny TSV
  mock_phynteny <- data.frame(
    ID = c("iso_0", "iso_1"),
    start = c(99, 1499),
    end = c(1200, 2400),
    strand = c("+", "-"),
    phrog_id = c("254", "4100"),
    phrog_category = c("head and packaging", "unknown function"),
    phynteny_category = c("NA", "DNA, RNA and nucleotide metabolism"),
    phynteny_score = c("NA", "2.4427"),
    phynteny_confidence = c("NA", "0.8500"),
    phage = c("test_iso", "test_iso"),
    stringsAsFactors = FALSE
  )
  write.table(mock_phynteny, file.path(tmp_iso, "phynteny", "phynteny.tsv"),
              sep = "\t", row.names = FALSE, quote = FALSE)

  # Write mock CheckV quality_summary.tsv
  mock_checkv <- data.frame(
    contig_id = "test_iso_phantom_full",
    contig_length = 52000L,
    provirus = "No",
    proviral_length = NA,
    gene_count = 55L,
    viral_genes = 50L,
    host_genes = 0L,
    checkv_quality = "High-quality",
    miuvig_quality = "High-quality",
    completeness = 99.64,
    completeness_method = "AAI-based",
    contamination = 0.0,
    kmer_freq = 1.0,
    warnings = "",
    stringsAsFactors = FALSE
  )
  write.table(mock_checkv, file.path(tmp_iso, "checkv", "quality_summary.tsv"),
              sep = "\t", row.names = FALSE, quote = FALSE)

  parsed <- ingest_phantom_dir(tmp_iso)

  # Verify CheckV quality metrics in phages table
  testthat::expect_equal(nrow(parsed$phages), 1)
  testthat::expect_equal(parsed$phages$checkv_quality[1], "High-quality")
  testthat::expect_equal(parsed$phages$checkv_completeness[1], 99.64)
  testthat::expect_equal(parsed$phages$kmer_freq[1], 1.0)
  testthat::expect_true(grepl("CheckV", parsed$phages$notes[1]))

  # Verify Phynteny annotations
  py_annot <- parsed$annotations[parsed$annotations$tool_source == "phynteny", ]
  testthat::expect_equal(nrow(py_annot), 2)
  testthat::expect_equal(py_annot$locus_tag, c("CDS_0001", "CDS_0002"))
  testthat::expect_equal(py_annot$is_primary, c(0L, 0L))
  testthat::expect_equal(py_annot$phrog_id, c("254", "4100"))
  testthat::expect_equal(py_annot$phrog_category, c("head and packaging", "DNA, RNA and nucleotide metabolism"))
  testthat::expect_true(is.na(py_annot$confidence_score[1]))
  testthat::expect_equal(py_annot$confidence_score[2], 0.85)
})

testthat::test_that("ingest_phantom_dir captures Pharokka evalue/bitscore and metrics_json across tools", {
  tmp_run <- tempfile("phantom_metrics_")
  iso_dir <- file.path(tmp_run, "iso_m")
  dir.create(file.path(iso_dir, "pharokka"), recursive = TRUE)
  dir.create(file.path(iso_dir, "phold"), recursive = TRUE)
  on.exit(unlink(tmp_run, recursive = TRUE), add = TRUE)

  utils::write.table(
    data.frame(
      gene = "iso_0001", start = 1L, stop = 300L, frame = "+",
      annot = "terminase large subunit", phrog = "phrog_101", category = "head and packaging",
      mmseqs_eval = 1.5e-42, mmseqs_alnScore = 185.0, mmseqs_pident = 94.2, Method = "MMseqs2",
      stringsAsFactors = FALSE
    ),
    file = file.path(iso_dir, "pharokka", "pharokka_cds_final_merged_output.tsv"),
    sep = "\t", row.names = FALSE, quote = FALSE
  )
  utils::write.table(
    data.frame(
      cds_id = "iso_0001", phold_product = "terminase large subunit", phold_phrog = "101",
      phold_category = "head and packaging", foldseek_evalue = 2.0e-30, foldseek_bitscore = 210.5,
      qcov = 0.92, alntmscore = 0.88, prostt5_confidence = 85.0,
      stringsAsFactors = FALSE
    ),
    file = file.path(iso_dir, "phold", "phold_per_cds_predictions.tsv"),
    sep = "\t", row.names = FALSE, quote = FALSE
  )

  parsed <- ingest_phantom_dir(tmp_run)
  pk <- parsed$annotations[parsed$annotations$tool_source == "pharokka", ]
  ph <- parsed$annotations[parsed$annotations$tool_source == "phold", ]
  testthat::expect_equal(pk$evalue[1], 1.5e-42)
  testthat::expect_equal(pk$bitscore[1], 185.0)
  testthat::expect_true(grepl("94.2", pk$metrics_json[1]))
  testthat::expect_true(grepl("0.88", ph$metrics_json[1]))
})

testthat::test_that("infer_phantom_topology detects CheckV DTR/ITR and pharokka.gbk circularity", {
  # 1. CheckV completeness_method containing "DTR (high-confidence)" -> "circular"
  tmp_dtr <- file.path(tempdir(), "test_topo_dtr")
  dir.create(tmp_dtr, recursive = TRUE, showWarnings = FALSE)
  on.exit(unlink(tmp_dtr, recursive = TRUE), add = TRUE)

  q_dtr <- data.frame(
    contig_id = "iso_dtr",
    completeness_method = "DTR (high-confidence)",
    stringsAsFactors = FALSE
  )
  testthat::expect_equal(infer_phantom_topology(tmp_dtr, q_row = q_dtr), "circular")

  # 2. CheckV prediction_type = "ITR" -> "circular"
  c_itr <- data.frame(
    contig_id = "iso_itr",
    prediction_type = "ITR",
    stringsAsFactors = FALSE
  )
  testthat::expect_equal(infer_phantom_topology(tmp_dtr, c_row = c_itr), "circular")

  # 3. pharokka.gbk LOCUS line containing circular (when CheckV is absent/linear) -> "circular"
  tmp_gbk <- file.path(tempdir(), "test_topo_gbk")
  dir.create(file.path(tmp_gbk, "pharokka"), recursive = TRUE, showWarnings = FALSE)
  on.exit(unlink(tmp_gbk, recursive = TRUE), add = TRUE)

  writeLines(
    c(
      "LOCUS       phage_circ             45000 bp    DNA     circular PHG 01-JAN-2026",
      "DEFINITION  Mock circular phage.",
      "//"
    ),
    file.path(tmp_gbk, "pharokka", "pharokka.gbk")
  )
  q_lin <- data.frame(
    contig_id = "phage_circ",
    completeness_method = "AAI-based",
    stringsAsFactors = FALSE
  )
  testthat::expect_equal(infer_phantom_topology(tmp_gbk, q_row = q_lin), "circular")

  # 4. pharokka.gbk LOCUS line explicitly stating linear -> "linear"
  tmp_lin <- file.path(tempdir(), "test_topo_lin")
  dir.create(file.path(tmp_lin, "pharokka"), recursive = TRUE, showWarnings = FALSE)
  on.exit(unlink(tmp_lin, recursive = TRUE), add = TRUE)

  writeLines(
    c(
      "LOCUS       phage_lin              45000 bp    DNA     linear   PHG 01-JAN-2026",
      "DEFINITION  Mock linear phage.",
      "//"
    ),
    file.path(tmp_lin, "pharokka", "pharokka.gbk")
  )
  testthat::expect_equal(infer_phantom_topology(tmp_lin, q_row = q_lin), "linear")

  # 5. Neither CheckV nor pharokka.gbk specifies topology -> "unknown"
  tmp_unk <- file.path(tempdir(), "test_topo_unk")
  dir.create(tmp_unk, recursive = TRUE, showWarnings = FALSE)
  on.exit(unlink(tmp_unk, recursive = TRUE), add = TRUE)

  testthat::expect_equal(infer_phantom_topology(tmp_unk, q_row = q_lin), "unknown")
})

testthat::test_that("Phold column aliases, notes, and normalized confidence_score are preserved in SQLite", {
  phold_raw <- data.frame(
    cds_id = c("CDS_0001", "CDS_0002"),
    phold_product = c("terminase large subunit", "hypothetical protein"),
    phold_phrog = c("254", "No_PHROG"),
    phold_category = c("head and packaging", "unknown function"),
    foldseek_target = c("YP_001234.1", "NA"),
    annotation_method = c("foldseek", "prostt5"),
    pident = c(64.5, NA),
    plddt = c(91.2, 42.0),
    stringsAsFactors = FALSE
  )

  resolved <- resolve_tool_columns(phold_raw, tool = "phold")
  testthat::expect_true(all(c("tophit_protein", "prostt5_confidence", "fident", "annotation_source") %in% colnames(resolved)))
  testthat::expect_equal(resolved$tophit_protein[1], "YP_001234.1")
  testthat::expect_equal(resolved$prostt5_confidence, c(91.2, 42.0))

  tmp_iso <- file.path(tempdir(), "test_iso_phold_sqlite")
  dir.create(file.path(tmp_iso, "pharokka"), recursive = TRUE, showWarnings = FALSE)
  dir.create(file.path(tmp_iso, "phold"), recursive = TRUE, showWarnings = FALSE)
  on.exit(unlink(tmp_iso, recursive = TRUE), add = TRUE)

  mock_pharokka <- data.frame(
    gene = c("CDS_0001", "CDS_0002"),
    start = c(100, 1500),
    stop = c(1200, 2400),
    strand = c("+", "-"),
    phrog = c("254", "No_PHROG"),
    annot = c("terminase", "hypothetical protein"),
    category = c("head and packaging", "unknown function"),
    stringsAsFactors = FALSE
  )
  write.table(mock_pharokka, file.path(tmp_iso, "pharokka", "pharokka_cds_final_merged_output.tsv"),
              sep = "\t", row.names = FALSE, quote = FALSE)

  mock_phold <- data.frame(
    cds_id = c("CDS_0001", "CDS_0002"),
    phold_product = c("terminase large subunit", "hypothetical protein"),
    phold_phrog = c("phrog_254", "No_PHROG"),
    phold_category = c("head and packaging", "unknown function"),
    tophit_protein = c("YP_009999.1", ""),
    annotation_source = c("foldseek", "prostt5"),
    fident = c(78.4, NA),
    prostt5_confidence = c(88.5, 120.0),
    stringsAsFactors = FALSE
  )
  write.table(mock_phold, file.path(tmp_iso, "phold", "phold_per_cds_predictions.tsv"),
              sep = "\t", row.names = FALSE, quote = FALSE)

  parsed <- ingest_phantom_dir(tmp_iso)
  ph_rows <- parsed$annotations[parsed$annotations$tool_source == "phold", ]
  testthat::expect_equal(nrow(ph_rows), 2)
  testthat::expect_true(grepl("YP_009999\\.1", ph_rows$notes[1]))
  testthat::expect_equal(ph_rows$confidence_score, c(0.885, 1.0))

  tmp_db <- tempfile(fileext = ".sqlite")
  on.exit(unlink(tmp_db), add = TRUE)
  pool <- get_db_pool(db_path = tmp_db)
  on.exit(pool::poolClose(pool), add = TRUE)

  db_insert_phage_transaction(
    pool,
    phage_df = parsed$phages,
    features_df = parsed$features,
    annotations_df = parsed$annotations,
    safety_flags_df = parsed$safety_flags,
    gc_tracks_df = parsed$gc_tracks,
    phantom_run_df = parsed$phantom_run
  )

  db_ph <- DBI::dbGetQuery(
    pool,
    "SELECT f.locus_tag, a.confidence_score, a.notes
     FROM annotations a
     JOIN features f ON a.feature_id = f.feature_id
     WHERE a.tool_source = 'phold'
     ORDER BY f.locus_tag"
  )
  testthat::expect_equal(nrow(db_ph), 2)
  testthat::expect_true(grepl("YP_009999\\.1", db_ph$notes[1]))
  testthat::expect_equal(db_ph$confidence_score, c(0.885, 1.0))
})

testthat::test_that("resolve_feature_structure resolves versioned phage_id against unversioned PHANTOM folder", {
  tmp_root <- file.path(tempdir(), "test_struct_versioned")
  phold_dir <- file.path(tmp_root, "phantom", "Output", "MN013077", "phold")
  dir.create(phold_dir, recursive = TRUE, showWarnings = FALSE)
  on.exit(unlink(tmp_root, recursive = TRUE), add = TRUE)

  pdb_path <- file.path(phold_dir, "YVDLDFGI_CDS_0001.pdb")
  writeLines(c("HEADER    MOCK PHAGE PROTEIN", "ATOM      1  N   MET A   1       0.000   0.000   0.000  1.00 90.00           N", "END"), pdb_path)

  old_wd <- getwd()
  on.exit(setwd(old_wd), add = TRUE)
  setwd(tmp_root)

  res <- resolve_feature_structure(
    locus_tag = "YVDLDFGI_CDS_0001",
    phage_id = "MN013077.1"
  )
  testthat::expect_true(res$found)
  testthat::expect_equal(res$source, "local")
  testthat::expect_equal(res$format, "pdb")
  testthat::expect_true(grepl("ATOM", res$data))
})

testthat::test_that("assign_primary_annotations applies hierarchical priority on import", {
  df <- data.frame(
    locus_tag = c("L1", "L1", "L1", "L2", "L2", "L3", "L3"),
    tool_source = c("pharokka", "phold", "phynteny", "pharokka", "phold", "phynteny", "phold"),
    product = c(
      "hypothetical protein", "major capsid protein", "tail protein",
      "terminase large subunit", "portal protein",
      "integrase", "hypothetical protein"
    ),
    evalue = c(NA_real_, 1e-8, NA_real_, NA_real_, 1e-12, NA_real_, 1e-2),
    is_primary = c(1L, 0L, 0L, 1L, 0L, 0L, 0L),
    stringsAsFactors = FALSE
  )

  res <- assign_primary_annotations(df)

  # L1: Pharokka is hypothetical & Phold has evalue < 1e-4 -> Phold wins
  testthat::expect_equal(res$is_primary[res$locus_tag == "L1"], c(0L, 1L, 0L))
  # L2: Pharokka is non-hypothetical -> Pharokka wins over Phold
  testthat::expect_equal(res$is_primary[res$locus_tag == "L2"], c(1L, 0L))
  # L3: Pharokka absent, Phold is hypothetical -> Phynteny wins
  testthat::expect_equal(res$is_primary[res$locus_tag == "L3"], c(1L, 0L))
})

testthat::test_that("ingest_phantom_dir ignores logs and hidden directories", {
  tmp_run <- tempfile("phantom_logs_test_")
  iso_dir <- file.path(tmp_run, "363", "pharokka")
  logs_dir <- file.path(tmp_run, "logs", "pharokka")
  snk_dir <- file.path(tmp_run, ".snakemake", "pharokka")
  dir.create(iso_dir, recursive = TRUE)
  dir.create(logs_dir, recursive = TRUE)
  dir.create(snk_dir, recursive = TRUE)
  on.exit(unlink(tmp_run, recursive = TRUE), add = TRUE)

  utils::write.table(
    data.frame(
      gene = "363_1", start = 1L, stop = 300L, frame = "+",
      annot = "portal protein", phrog = "phrog_5", category = "head and packaging",
      stringsAsFactors = FALSE
    ),
    file = file.path(iso_dir, "pharokka_cds_final_merged_output.tsv"),
    sep = "\t", row.names = FALSE, quote = FALSE
  )
  writeLines("log line", file.path(logs_dir, "363.log"))

  parsed <- ingest_phantom_dir(tmp_run)
  testthat::expect_equal(parsed$phages$phage_id, "363")
})

testthat::test_that("ingest_phantom_dir parses pharos_manifest.json, seqkit, bacphlip, and viralVerify", {
  tmp_run <- tempfile("phantom_full_tools_")
  iso_dir <- file.path(tmp_run, "364")
  dir.create(file.path(iso_dir, "seqkit"), recursive = TRUE)
  dir.create(file.path(iso_dir, "bacphlip"), recursive = TRUE)
  dir.create(file.path(iso_dir, "viral_verify"), recursive = TRUE)
  dir.create(file.path(iso_dir, "defense_finder"), recursive = TRUE)
  on.exit(unlink(tmp_run, recursive = TRUE), add = TRUE)

  writeLines(
    c("file\tformat\ttype\tnum_seqs\tsum_len\tmin_len\tavg_len\tmax_len\tGC(%)",
      "364.fasta\tFASTA\tDNA\t1\t42123\t42123\t42123\t42123\t48.5"),
    file.path(iso_dir, "seqkit", "seqkit.tsv")
  )
  writeLines(
    c("\tVirulent\tTemperate", "364\t0.15\t0.85"),
    file.path(iso_dir, "bacphlip", "364.fasta.bacphlip")
  )
  writeLines(
    c("Contig name,Circular,Length,Prediction,Score", "364,No,42123,Virus,41.2"),
    file.path(iso_dir, "viral_verify", "364_result_table.csv")
  )
  writeLines(
    c("sys_id\ttype\tsubtype\tactivity\tsys_beg\tsys_end",
      "364_RM_1\tRM\tRM_Type_I\tDefense\t364_1\t364_3"),
    file.path(iso_dir, "defense_finder", "defense_finder_systems.tsv")
  )
  jsonlite::write_json(
    list(
      version = "1.1",
      sample_id = "364",
      pipeline_status = "completed",
      artifacts = list(
        qc_summary = "seqkit/seqkit.tsv",
        bacphlip = "bacphlip/364.fasta.bacphlip",
        viral_verify = "viral_verify/364_result_table.csv",
        defense_systems = "defense_finder/defense_finder_systems.tsv"
      )
    ),
    file.path(iso_dir, "pharos_manifest.json"),
    auto_unbox = TRUE
  )

  parsed <- ingest_phantom_dir(tmp_run)
  testthat::expect_equal(parsed$phages$phage_id[1], "364")
  testthat::expect_equal(parsed$phages$length_bp[1], 42123L)
  testthat::expect_equal(parsed$phages$gc_content[1], 0.485, tolerance = 1e-4)
  testthat::expect_true(grepl("\\[BACPHLIP\\] Lifestyle: Temperate", parsed$phages$notes[1]))
  testthat::expect_true(grepl("\\[viralVerify\\] Prediction: Virus", parsed$phages$notes[1]))
  testthat::expect_true("temperate_lifestyle" %in% parsed$safety_flags$flag_type)
  testthat::expect_true("defense_system" %in% parsed$safety_flags$flag_type)
})
