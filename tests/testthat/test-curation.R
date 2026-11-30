testthat::test_that("mock_blast_results returns valid candidate hits data.frame", {
  res <- mock_blast_results("MKLLVLLLLAAFAVVAAPEEK", program = "blastp", max_hits = 5)
  testthat::expect_s3_class(res, "data.frame")
  testthat::expect_true(nrow(res) > 0)
  testthat::expect_true(all(c("accession", "title", "evalue", "bitscore", "identity_pct", "query_coverage") %in% colnames(res)))
  testthat::expect_type(res$accession, "character")
  testthat::expect_type(res$title, "character")
  testthat::expect_type(res$evalue, "double")
  testthat::expect_type(res$bitscore, "double")
  testthat::expect_type(res$identity_pct, "double")
  testthat::expect_type(res$query_coverage, "double")
  testthat::expect_true(all(!is.na(res$accession)))
  testthat::expect_true(all(!is.na(res$title)))
})

testthat::test_that("parse_blast_xml parses NCBI XML output correctly", {
  sample_xml <- '<?xml version="1.0"?>
<!DOCTYPE BlastOutput PUBLIC "-//NCBI//NCBI BlastOutput/EN" "http://www.ncbi.nlm.nih.gov/dtd/NCBI_BlastOutput.dtd">
<BlastOutput>
  <BlastOutput_program>blastp</BlastOutput_program>
  <BlastOutput_version>BLASTP 2.16.0+</BlastOutput_version>
  <BlastOutput_db>nr</BlastOutput_db>
  <BlastOutput_query-ID>Query_1</BlastOutput_query-ID>
  <BlastOutput_query-def>test_protein</BlastOutput_query-def>
  <BlastOutput_query-len>100</BlastOutput_query-len>
  <BlastOutput_iterations>
    <Iteration>
      <Iteration_iter-num>1</Iteration_iter-num>
      <Iteration_hits>
        <Hit>
          <Hit_num>1</Hit_num>
          <Hit_id>ref|NP_040580.1|</Hit_id>
          <Hit_def>major capsid protein [Escherichia phage lambda]</Hit_def>
          <Hit_accession>NP_040580</Hit_accession>
          <Hit_len>341</Hit_len>
          <Hit_hsps>
            <Hsp>
              <Hsp_num>1</Hsp_num>
              <Hsp_bit-score>185.5</Hsp_bit-score>
              <Hsp_evalue>2.5e-55</Hsp_evalue>
              <Hsp_query-from>1</Hsp_query-from>
              <Hsp_query-to>100</Hsp_query-to>
              <Hsp_hit-from>15</Hsp_hit-from>
              <Hsp_hit-to>114</Hsp_hit-to>
              <Hsp_identity>95</Hsp_identity>
              <Hsp_align-len>100</Hsp_align-len>
            </Hsp>
          </Hit_hsps>
        </Hit>
        <Hit>
          <Hit_num>2</Hit_num>
          <Hit_id>ref|NP_040581.1|</Hit_id>
          <Hit_def>terminase large subunit [Enterobacteria phage T4]</Hit_def>
          <Hit_accession>NP_040581</Hit_accession>
          <Hit_len>610</Hit_len>
          <Hit_hsps>
            <Hsp>
              <Hsp_num>1</Hsp_num>
              <Hsp_bit-score>120.2</Hsp_bit-score>
              <Hsp_evalue>1.2e-30</Hsp_evalue>
              <Hsp_query-from>1</Hsp_query-from>
              <Hsp_query-to>80</Hsp_query-to>
              <Hsp_hit-from>1</Hsp_hit-from>
              <Hsp_hit-to>80</Hsp_hit-to>
              <Hsp_identity>60</Hsp_identity>
              <Hsp_align-len>80</Hsp_align-len>
            </Hsp>
          </Hit_hsps>
        </Hit>
      </Iteration_hits>
    </Iteration>
  </BlastOutput_iterations>
</BlastOutput>'

  hits <- parse_blast_xml(sample_xml, max_hits = 5)
  testthat::expect_equal(nrow(hits), 2)
  testthat::expect_equal(hits$accession, c("NP_040580", "NP_040581"))
  testthat::expect_equal(hits$title[1], "major capsid protein [Escherichia phage lambda]")
  testthat::expect_equal(hits$evalue[1], 2.5e-55)
  testthat::expect_equal(hits$bitscore[1], 185.5)
  testthat::expect_equal(hits$identity_pct[1], 95.0)
  testthat::expect_equal(hits$query_coverage[1], 100.0)
  testthat::expect_equal(hits$identity_pct[2], 75.0)
  testthat::expect_equal(hits$query_coverage[2], 80.0)
})

testthat::test_that("parse_blast_xml handles empty or invalid XML gracefully", {
  res_empty <- parse_blast_xml("")
  testthat::expect_equal(nrow(res_empty), 0)
  testthat::expect_true(all(c("accession", "title", "evalue", "bitscore", "identity_pct", "query_coverage") %in% colnames(res_empty)))

  res_invalid <- parse_blast_xml("invalid xml text not well formed <><>")
  testthat::expect_equal(nrow(res_invalid), 0)
})

testthat::test_that("run_ncbi_blast handles empty sequence, database selection, and mock fallback", {
  empty_res <- run_ncbi_blast("")
  testthat::expect_equal(nrow(empty_res), 0)

  empty_res_swissprot <- run_ncbi_blast("", database = "swissprot")
  testthat::expect_equal(nrow(empty_res_swissprot), 0)

  # Mock fallback with mock_blast_results
  mock_res <- mock_blast_results("MKLLVLLLLAAFAVVAAPEEK", program = "blastp", max_hits = 5)
  testthat::expect_true(nrow(mock_res) > 0)
  testthat::expect_true("accession" %in% colnames(mock_res))
})

testthat::test_that("curate_feature_annotation performs atomic primary promotion in SQLite", {
  tmp_db <- tempfile(fileext = ".sqlite")
  on.exit(unlink(tmp_db), add = TRUE)

  pool <- get_db_pool(db_path = tmp_db)
  on.exit(pool::poolClose(pool), add = TRUE)

  # Insert test phage and feature
  p_df <- data.frame(
    phage_id = "phage_curate_test",
    accession = "NC_001416.1",
    organism = "Lambda test phage",
    length_bp = 48502L,
    gc_content = 0.50,
    topology = "circular",
    source_type = "phantom",
    stringsAsFactors = FALSE
  )
  f_df <- data.frame(
    phage_id = "phage_curate_test",
    locus_tag = "LAMBDA_TEST_01",
    feature_type = "CDS",
    start_pos = 100L,
    end_pos = 400L,
    strand = 1L,
    is_partial = 0L,
    aa_seq = "MKLLVLLLLA",
    gene_symbol = "gpD",
    stringsAsFactors = FALSE
  )
  a_df <- data.frame(
    locus_tag = "LAMBDA_TEST_01",
    tool_source = "pharokka",
    product = "hypothetical protein",
    phrog_id = "phrog_99",
    phrog_category = "unknown function",
    confidence_score = 0.5,
    is_primary = 1L,
    stringsAsFactors = FALSE
  )

  db_insert_phage_transaction(
    pool = pool,
    phage_df = p_df,
    features_df = f_df,
    annotations_df = a_df
  )

  # Confirm initial primary annotation is pharokka
  initial_annots <- query_annotations_by_locus(pool, "LAMBDA_TEST_01")
  testthat::expect_equal(nrow(initial_annots), 1)
  testthat::expect_equal(initial_annots$tool_source[1], "pharokka")
  testthat::expect_equal(initial_annots$is_primary[1], 1L)

  # Run curation helper
  curate_feature_annotation(
    pool = pool,
    locus_tag = "LAMBDA_TEST_01",
    chosen_product = "major capsid protein D",
    chosen_accession = "NP_040580.1",
    evalue = 1.5e-50,
    bitscore = 175.2,
    notes = "User-curated via NCBI BLAST"
  )

  # Verify atomic transaction outcome
  updated_annots <- query_annotations_by_locus(pool, "LAMBDA_TEST_01")
  testthat::expect_equal(nrow(updated_annots), 2)

  # Old pharokka annotation must now have is_primary = 0
  old_annot <- updated_annots[updated_annots$tool_source == "pharokka", ]
  testthat::expect_equal(old_annot$is_primary[1], 0L)

  # New curated annotation must have is_primary = 1 and correct fields
  curated_annot <- updated_annots[updated_annots$tool_source == "curated", ]
  testthat::expect_equal(nrow(curated_annot), 1)
  testthat::expect_equal(curated_annot$is_primary[1], 1L)
  testthat::expect_equal(curated_annot$product[1], "major capsid protein D")
  testthat::expect_equal(curated_annot$evalue[1], 1.5e-50)
  testthat::expect_equal(curated_annot$bitscore[1], 175.2)

  # Verify query_features_drilldown returns the newly curated primary annotation
  drilldown <- query_features_drilldown(pool, "phage_curate_test")
  testthat::expect_equal(drilldown$product[1], "major capsid protein D")

  # Test updating an existing curated row
  curate_feature_annotation(
    pool = pool,
    locus_tag = "LAMBDA_TEST_01",
    chosen_product = "major head protein D revised",
    chosen_accession = "NP_040580.2",
    evalue = 2.0e-55,
    bitscore = 190.0,
    notes = "Revised curation"
  )

  updated_annots2 <- query_annotations_by_locus(pool, "LAMBDA_TEST_01")
  # Still exactly 2 rows (pharokka + curated)
  testthat::expect_equal(nrow(updated_annots2), 2)
  curated_annot2 <- updated_annots2[updated_annots2$tool_source == "curated", ]
  testthat::expect_equal(curated_annot2$product[1], "major head protein D revised")
  testthat::expect_equal(curated_annot2$bitscore[1], 190.0)
})

testthat::test_that("curate_feature_annotation errors informatively for missing locus", {
  tmp_db <- tempfile(fileext = ".sqlite")
  on.exit(unlink(tmp_db), add = TRUE)
  pool <- get_db_pool(db_path = tmp_db)
  on.exit(pool::poolClose(pool), add = TRUE)

  testthat::expect_error(
    curate_feature_annotation(pool, "NON_EXISTENT_LOCUS", "some product"),
    "No feature found matching locus tag"
  )
})
