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
  # Default database for protein BLAST should be ClusteredNR (nr_cluster_seq)
  db_formals <- eval(formals(run_ncbi_blast)$database)
  testthat::expect_equal(db_formals[1], "nr_cluster_seq")
  testthat::expect_true(all(c("nr_cluster_seq", "swissprot", "refseq_protein", "nr", "pdb", "nt") %in% db_formals))

  empty_res <- run_ncbi_blast("")
  testthat::expect_equal(nrow(empty_res), 0)

  empty_res_clustered <- run_ncbi_blast("", program = "blastp", database = "nr_cluster_seq")
  testthat::expect_equal(nrow(empty_res_clustered), 0)

  empty_res_swissprot <- run_ncbi_blast("", database = "swissprot")
  testthat::expect_equal(nrow(empty_res_swissprot), 0)

  empty_res_blastn <- run_ncbi_blast("", program = "blastn", database = "nt")
  testthat::expect_equal(nrow(empty_res_blastn), 0)

  empty_res_blastn_refseq <- run_ncbi_blast("", program = "blastn", database = "refseq_representative_genomes")
  testthat::expect_equal(nrow(empty_res_blastn_refseq), 0)

  # Mock fallback with mock_blast_results
  mock_res <- mock_blast_results("MKLLVLLLLAAFAVVAAPEEK", program = "blastp", max_hits = 5)
  testthat::expect_true(nrow(mock_res) > 0)
  testthat::expect_true("accession" %in% colnames(mock_res))
})

testthat::test_that("run_ncbi_blast submits nr_cluster_seq for blastp and nt for blastn by default", {
  captured_bodies <- list()
  testthat::local_mocked_bindings(
    POST = function(url, body = NULL, ...) {
      captured_bodies[[length(captured_bodies) + 1]] <<- body
      NULL
    },
    .package = "httr"
  )

  # Default blastp -> nr_cluster_seq
  res_p <- run_ncbi_blast("MKLLVLLLLAAFAVVAAPEEK", program = "blastp", mock_fallback = TRUE)
  testthat::expect_true(nrow(res_p) > 0)
  testthat::expect_equal(captured_bodies[[1]]$PROGRAM, "blastp")
  testthat::expect_equal(captured_bodies[[1]]$DATABASE, "nr_cluster_seq")

  # Default blastn -> nt
  res_n <- run_ncbi_blast("ATGGCTAGCTAGCTAGCTAG", program = "blastn", mock_fallback = TRUE)
  testthat::expect_true(nrow(res_n) > 0)
  testthat::expect_equal(captured_bodies[[2]]$PROGRAM, "blastn")
  testthat::expect_equal(captured_bodies[[2]]$DATABASE, "nt")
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

testthat::test_that("annotation history records curations and supports rewind", {
  tmp_db <- tempfile(fileext = ".sqlite")
  on.exit(unlink(tmp_db), add = TRUE)
  pool <- get_db_pool(db_path = tmp_db)
  on.exit(pool::poolClose(pool), add = TRUE)

  phage_df <- data.frame(
    phage_id = "hist_phage",
    accession = "HIST01",
    organism = "Test phage",
    length_bp = 1000L,
    gc_content = 0.50,
    topology = "linear",
    source_type = "genbank",
    stringsAsFactors = FALSE
  )
  feat_df <- data.frame(
    phage_id = "hist_phage",
    locus_tag = "HIST_01",
    feature_type = "CDS",
    start_pos = 10L,
    end_pos = 310L,
    strand = 1L,
    nt_seq = paste(rep("ATG", 100), collapse = ""),
    aa_seq = paste(rep("M", 100), collapse = ""),
    stringsAsFactors = FALSE
  )
  annot_df <- data.frame(
    locus_tag = "HIST_01",
    tool_source = "genbank",
    product = "original protein",
    phrog_category = "unknown function",
    is_primary = 1L,
    stringsAsFactors = FALSE
  )
  db_insert_phage_transaction(pool, phage_df, feat_df, annot_df)

  curate_feature_annotation(pool, "HIST_01", "curated capsid", notes = "First curation")
  feats <- query_features_drilldown(pool, "hist_phage")
  hist_df <- query_annotation_history(pool, feats$feature_id[1])

  testthat::expect_equal(nrow(hist_df), 2)
  testthat::expect_true(all(c("initial", "curated") %in% hist_df$action_type))

  init_row <- hist_df[hist_df$action_type == "initial", , drop = FALSE][1, ]
  init_id <- init_row$history_id[1]
  rewind_annotation_history(pool, init_id)

  feats_after <- query_features_drilldown(pool, "hist_phage")
  testthat::expect_equal(feats_after$product[1], "original protein")
  hist_after <- query_annotation_history(pool, feats$feature_id[1])
  testthat::expect_equal(hist_after$action_type[1], "rewind")
  testthat::expect_true(grepl(paste0("#", init_id), hist_after$notes[1], fixed = TRUE))
  testthat::expect_true(grepl(init_row$created_at[1], hist_after$notes[1], fixed = TRUE))
  testthat::expect_true(!is.na(hist_after$created_at[1]) && nzchar(hist_after$created_at[1]))
})

testthat::test_that("db_merge_phantom_phage preserves curated calls and appends history", {
  tmp_db <- tempfile(fileext = ".sqlite")
  on.exit(unlink(tmp_db), add = TRUE)
  pool <- get_db_pool(db_path = tmp_db)
  on.exit(pool::poolClose(pool), add = TRUE)

  phage_df <- data.frame(
    phage_id = "merge_phage",
    accession = "MRG01",
    organism = "Test phage",
    length_bp = 1000L,
    gc_content = 0.50,
    topology = "unknown",
    source_type = "genbank",
    stringsAsFactors = FALSE
  )
  feat_df <- data.frame(
    phage_id = "merge_phage",
    locus_tag = "MRG_01",
    feature_type = "CDS",
    start_pos = 10L,
    end_pos = 310L,
    strand = 1L,
    nt_seq = paste(rep("ATG", 100), collapse = ""),
    aa_seq = paste(rep("M", 100), collapse = ""),
    stringsAsFactors = FALSE
  )
  annot_df <- data.frame(
    locus_tag = "MRG_01",
    tool_source = "genbank",
    product = "hypothetical protein",
    phrog_category = "unknown function",
    is_primary = 1L,
    stringsAsFactors = FALSE
  )
  db_insert_phage_transaction(pool, phage_df, feat_df, annot_df)
  curate_feature_annotation(pool, "MRG_01", "user curated terminase")

  bundle <- list(
    phantom_run = data.frame(run_name = "run_merge", stringsAsFactors = FALSE),
    phages = data.frame(
      phage_id = "merge_phage", accession = "MRG01", organism = "Test phage",
      length_bp = 1000L, gc_content = 0.50, topology = "circular",
      source_type = "phantom", checkv_quality = "Complete",
      checkv_completeness = 100.0, kmer_freq = 1.0, notes = "CheckV",
      stringsAsFactors = FALSE
    ),
    features = data.frame(
      phage_id = "merge_phage", locus_tag = "PHANTOM_01", feature_type = "CDS",
      start_pos = 10L, end_pos = 310L, strand = 1L,
      nt_seq = paste(rep("ATG", 100), collapse = ""),
      aa_seq = paste(rep("M", 100), collapse = ""),
      stringsAsFactors = FALSE
    ),
    annotations = data.frame(
      locus_tag = "PHANTOM_01", tool_source = "pharokka",
      product = "terminase large subunit", phrog_id = "phrog_1",
      phrog_category = "head and packaging", is_primary = 1L,
      stringsAsFactors = FALSE
    )
  )

  db_merge_phantom_phage(pool, bundle, target_phage_id = "merge_phage")

  feats_after <- query_features_drilldown(pool, "merge_phage")
  testthat::expect_equal(feats_after$product[1], "user curated terminase")
  annots_after <- query_annotations_by_locus(pool, "MRG_01")
  testthat::expect_true("pharokka" %in% annots_after$tool_source)
  testthat::expect_equal(annots_after$is_primary[annots_after$tool_source == "pharokka"][1], 0L)
})

testthat::test_that("update_phage_metadata blocks NCBI phages and updates non-NCBI phages", {
  tmp_db <- tempfile(fileext = ".sqlite")
  on.exit(unlink(tmp_db), add = TRUE)
  pool <- get_db_pool(db_path = tmp_db)
  on.exit(pool::poolClose(pool), add = TRUE)

  ncbi_df <- data.frame(
    phage_id = "ncbi_p", accession = "NC_001", organism = "NCBI",
    length_bp = 500L, gc_content = 0.50, topology = "linear",
    source_type = "ncbi_entrez", stringsAsFactors = FALSE
  )
  gbk_df <- data.frame(
    phage_id = "gbk_p", accession = "GBK01", organism = "Local",
    length_bp = 500L, gc_content = 0.50, topology = "unknown",
    source_type = "genbank", stringsAsFactors = FALSE
  )
  db_insert_phage_transaction(pool, ncbi_df)
  db_insert_phage_transaction(pool, gbk_df)

  testthat::expect_error(update_phage_metadata(pool, "ncbi_p", new_accession = "NEW"), "NCBI")
  update_phage_metadata(pool, "ncbi_p", new_host = "Escherichia coli")
  ncbi_row <- DBI::dbGetQuery(pool, "SELECT host FROM phages WHERE phage_id = 'ncbi_p'")
  testthat::expect_equal(ncbi_row$host[1], "Escherichia coli")

  update_phage_metadata(pool, "gbk_p", new_phage_id = "gbk_renamed", new_accession = "ACC_NEW", new_topology = "circular", new_host = "Salmonella enterica")
  row <- DBI::dbGetQuery(pool, "SELECT phage_id, accession, topology, host FROM phages WHERE phage_id = 'gbk_renamed'")
  testthat::expect_equal(nrow(row), 1)
  testthat::expect_equal(row$accession[1], "ACC_NEW")
  testthat::expect_equal(row$topology[1], "circular")
  testthat::expect_equal(row$host[1], "Salmonella enterica")
})

testthat::test_that("insert_custom_gene validates input, translates nt_seq, and records history", {
  tmp_db <- tempfile(fileext = ".sqlite")
  on.exit(unlink(tmp_db), add = TRUE)
  pool <- get_db_pool(db_path = tmp_db)
  on.exit(pool::poolClose(pool), add = TRUE)

  db_insert_phage_transaction(pool, data.frame(
    phage_id = "cust_p", accession = "CUST01", organism = "Custom",
    length_bp = 1000L, gc_content = 0.50, topology = "linear",
    source_type = "genbank", stringsAsFactors = FALSE
  ))

  insert_custom_gene(
    pool = pool, phage_id = "cust_p", locus_tag = "CUST_CDS_1",
    start_pos = 0L, end_pos = 9L, strand = 1L,
    product = "custom holin", nt_seq = "ATGGCCTAA"
  )
  feats <- query_features_drilldown(pool, "cust_p")
  testthat::expect_equal(nrow(feats), 1)
  testthat::expect_equal(feats$locus_tag[1], "CUST_CDS_1")
  testthat::expect_true(nzchar(feats$aa_seq[1]))
  testthat::expect_error(
    insert_custom_gene(pool, "cust_p", "CUST_CDS_1", 10L, 20L),
    "already exists"
  )
})

testthat::test_that("db_delete_phage removes phage and cascades child records", {
  tmp_db <- tempfile(fileext = ".sqlite")
  on.exit(unlink(tmp_db), add = TRUE)
  pool <- get_db_pool(db_path = tmp_db)
  on.exit(pool::poolClose(pool), add = TRUE)

  db_insert_phage_transaction(pool, data.frame(
    phage_id = "del_p", accession = "DEL01", organism = "Delete Me",
    length_bp = 1000L, gc_content = 0.50, topology = "linear",
    source_type = "genbank", stringsAsFactors = FALSE
  ))
  insert_custom_gene(pool, "del_p", "DEL_CDS_1", 0L, 9L, 1L, "test protein", nt_seq = "ATGGCCTAA")

  db_delete_phage(pool, "del_p")

  testthat::expect_equal(nrow(DBI::dbGetQuery(pool, "SELECT 1 FROM phages WHERE phage_id = 'del_p'")), 0)
  testthat::expect_equal(nrow(DBI::dbGetQuery(pool, "SELECT 1 FROM features WHERE phage_id = 'del_p'")), 0)
  testthat::expect_equal(nrow(DBI::dbGetQuery(pool, "SELECT 1 FROM annotation_history WHERE phage_id = 'del_p'")), 0)
  testthat::expect_error(db_delete_phage(pool, "del_p"), "No phage found")
})
