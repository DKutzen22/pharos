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
  fixture_dir <- here::here("inst", "extdata", "example_data", "phantom_run_fixture")
  testthat::skip_if_not(dir.exists(fixture_dir))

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
  testthat::expect_equal(py_annot$phrog_id, c("phrog_254", "phrog_4100"))
  testthat::expect_equal(py_annot$phrog_category, c("head and packaging", "DNA, RNA and nucleotide metabolism"))
  testthat::expect_true(is.na(py_annot$confidence_score[1]))
  testthat::expect_equal(py_annot$confidence_score[2], 0.85)
})
