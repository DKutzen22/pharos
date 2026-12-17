testthat::test_that("Non-blocking chunked FASTA streaming writes valid records", {
  tmp_db <- tempfile(fileext = ".sqlite")
  tmp_fasta <- tempfile(fileext = ".faa")
  on.exit(unlink(c(tmp_db, tmp_fasta)), add = TRUE)

  pool <- get_db_pool(db_path = tmp_db)
  on.exit(pool::poolClose(pool), add = TRUE)

  phage_df <- data.frame(
    phage_id = "stream_phage",
    run_id = NA_character_,
    accession = "ACC_001",
    organism = "Phage isolate",
    length_bp = 10000L,
    gc_content = 0.5,
    topology = "linear",
    source_type = "genbank",
    source_file = "test.gbk",
    stringsAsFactors = FALSE
  )

  features_df <- data.frame(
    phage_id = "stream_phage",
    locus_tag = paste0("TAG_", 1:10),
    feature_type = "CDS",
    start_pos = (0:9) * 1000L,
    end_pos = (1:10) * 1000L,
    strand = 1L,
    is_partial = 0L,
    nt_seq = "ATG",
    aa_seq = "MKLL",
    gene_symbol = "geneA",
    stringsAsFactors = FALSE
  )

  db_insert_phage_transaction(pool, phage_df = phage_df, features_df = features_df)

  stream_fasta_export(pool, phage_ids = "stream_phage", seq_type = "aa", output_file = tmp_fasta, chunk_size = 3)

  testthat::expect_true(file.exists(tmp_fasta))
  lines <- readLines(tmp_fasta)
  testthat::expect_equal(sum(grepl("^>TAG_", lines)), 10)
})

testthat::test_that("export_phage_to_genbank generates valid GenBank and enforces evidence hierarchy", {
  tmp_db <- tempfile(fileext = ".sqlite")
  tmp_gbk <- tempfile(fileext = ".gbk")
  on.exit(unlink(c(tmp_db, tmp_gbk)), add = TRUE)

  pool <- get_db_pool(db_path = tmp_db)
  on.exit(pool::poolClose(pool), add = TRUE)

  # Insert test phage
  phage_df <- data.frame(
    phage_id = "phage_hier",
    run_id = NA_character_,
    accession = "PH_HIER_01",
    organism = "Hierarchical Phage Test",
    length_bp = 1000L,
    gc_content = 0.5,
    topology = "circular",
    source_type = "phantom",
    source_file = "test.gbk",
    stringsAsFactors = FALSE
  )

  # Insert 4 CDS features testing each tier of evidence hierarchy:
  # CDS 1: Has user-curated annotation (Tier 1) -> must override automated calls
  # CDS 2: Pharokka says 'hypothetical protein', Phold has high-confidence (evalue 1e-6) (Tier 2) -> Phold wins
  # CDS 3: Pharokka has valid annotation (evalue 1e-8) and Phold has hit (Tier 3) -> Pharokka wins
  # CDS 4: Pharokka/Phold absent, Phynteny predicted (Tier 4) -> Phynteny wins
  features_df <- data.frame(
    phage_id = "phage_hier",
    locus_tag = c("CDS_TIER1", "CDS_TIER2", "CDS_TIER3", "CDS_TIER4"),
    feature_type = c("CDS", "CDS", "CDS", "CDS"),
    start_pos = c(0L, 200L, 500L, 800L),
    end_pos = c(150L, 450L, 750L, 950L),
    strand = c(1L, -1L, 1L, -1L),
    is_partial = c(0L, 0L, 0L, 0L),
    nt_seq = c(paste(rep("ATG", 50), collapse = ""),
               paste(rep("CTA", 83), collapse = ""),
               paste(rep("GCG", 83), collapse = ""),
               paste(rep("TAT", 50), collapse = "")),
    aa_seq = c("MKLLV", "MTAIL", "MPORT", "MLYSN"),
    gene_symbol = c("curG", "pholdG", "pharG", "phynG"),
    stringsAsFactors = FALSE
  )

  db_insert_phage_transaction(pool, phage_df = phage_df, features_df = features_df)

  # Get feature IDs
  con <- pool::poolCheckout(pool)
  f_map <- DBI::dbGetQuery(con, "SELECT feature_id, locus_tag FROM features WHERE phage_id = 'phage_hier'")

  # Create annotations table entries
  annots <- data.frame(
    feature_id = c(
      # CDS 1 (Tier 1 curated vs pharokka)
      f_map$feature_id[f_map$locus_tag == "CDS_TIER1"],
      f_map$feature_id[f_map$locus_tag == "CDS_TIER1"],
      # CDS 2 (Tier 2 phold overrides hypothetical pharokka)
      f_map$feature_id[f_map$locus_tag == "CDS_TIER2"],
      f_map$feature_id[f_map$locus_tag == "CDS_TIER2"],
      # CDS 3 (Tier 3 pharokka wins over phold when pharokka is specific)
      f_map$feature_id[f_map$locus_tag == "CDS_TIER3"],
      f_map$feature_id[f_map$locus_tag == "CDS_TIER3"],
      # CDS 4 (Tier 4 phynteny prediction)
      f_map$feature_id[f_map$locus_tag == "CDS_TIER4"]
    ),
    tool_source = c(
      "curated", "pharokka",
      "pharokka", "phold",
      "pharokka", "phold",
      "phynteny"
    ),
    product = c(
      "manually curated tail fiber", "automated pharokka call",
      "hypothetical protein", "structural baseplate wedge",
      "major capsid protein", "structural capsid like protein",
      "predicted endolysin"
    ),
    phrog_id = c(
      "phrog_10", "phrog_99",
      NA_character_, "phrog_50",
      "phrog_1", "phrog_2",
      "phrog_30"
    ),
    phrog_category = c(
      "tail", "tail",
      "unknown function", "tail",
      "head and packaging", "head and packaging",
      "lysis"
    ),
    evalue = c(
      NA_real_, 1e-10,
      NA_real_, 1e-08,
      1e-15, 1e-05,
      NA_real_
    ),
    bitscore = c(
      NA_real_, 100.0,
      NA_real_, 85.0,
      150.0, 70.0,
      NA_real_
    ),
    confidence_score = c(
      1.0, 0.9,
      0.1, 0.85,
      0.95, 0.75,
      0.80
    ),
    is_primary = c(
      1L, 0L,
      1L, 0L,
      1L, 0L,
      1L
    ),
    stringsAsFactors = FALSE
  )
  DBI::dbAppendTable(con, "annotations", annots)
  pool::poolReturn(con)

  # Test export_phage_to_genbank
  gbk_text <- export_phage_to_genbank(pool, phage_id = "phage_hier", output_file = tmp_gbk)
  testthat::expect_true(file.exists(tmp_gbk))

  lines <- readLines(tmp_gbk)

  # 1. Structural GenBank Header Validation
  testthat::expect_true(any(grepl("^LOCUS\\s+PH_HIER_01\\s+1000 bp\\s+DNA\\s+circular\\s+BCT", lines)))
  testthat::expect_true(any(grepl("^DEFINITION\\s+Hierarchical Phage Test, complete genome.", lines)))
  testthat::expect_true(any(grepl("^ACCESSION\\s+PH_HIER_01", lines)))
  testthat::expect_true(any(grepl("^VERSION\\s+PH_HIER_01", lines)))
  testthat::expect_true(any(grepl("^KEYWORDS\\s+\\.", lines)))
  testthat::expect_true(any(grepl("^SOURCE\\s+Hierarchical Phage Test", lines)))
  testthat::expect_true(any(grepl("^\\s*ORGANISM\\s+Hierarchical Phage Test", lines)))
  testthat::expect_true(any(grepl("^FEATURES\\s+Location/Qualifiers", lines)))
  testthat::expect_true(any(grepl("^ORIGIN", lines)))
  testthat::expect_true(any(grepl("^//", lines)))

  # 2. Qualifier Formatting Validation
  testthat::expect_true(any(grepl("/transl_table=11", lines)))
  testthat::expect_true(any(grepl("/locus_tag=\"CDS_TIER1\"", lines)))
  testthat::expect_true(any(grepl("/translation=\"MKLLV\"", lines)))
  testthat::expect_true(any(grepl("complement\\(201\\.\\.450\\)", lines)))

  # 3. Evidence Prioritization Validation
  # CDS 1: Curated must win
  testthat::expect_true(any(grepl('/product="manually curated tail fiber"', lines)))
  testthat::expect_false(any(grepl('/product="automated pharokka call"', lines)))
  testthat::expect_true(any(grepl('/inference="COORDINATES:curated annotation"', lines)))

  # CDS 2: Phold must win over hypothetical protein
  testthat::expect_true(any(grepl('/product="structural baseplate wedge"', lines)))
  testthat::expect_true(any(grepl('/inference="protein motif:Phold:evalue:1e-08"', lines)))

  # CDS 3: Pharokka must win since not hypothetical
  testthat::expect_true(any(grepl('/product="major capsid protein"', lines)))
  testthat::expect_false(any(grepl('/product="structural capsid like protein"', lines)))
  testthat::expect_true(any(grepl('/inference="ab initio prediction:Pharokka:evalue:1e-15"', lines)))

  # CDS 4: Phynteny must win
  testthat::expect_true(any(grepl('/product="predicted endolysin"', lines)))
  testthat::expect_true(any(grepl('/inference="ab initio prediction:Phynteny:confidence:0.80"', lines)))

  # 4. Clean Round-Trip Parse Check with parse_genbank_record
  parsed <- parse_genbank_record(tmp_gbk, source_type = "genbank")
  testthat::expect_equal(parsed$phage$phage_id, "PH_HIER_01")
  testthat::expect_equal(parsed$phage$length_bp, 1000L)
  testthat::expect_equal(parsed$phage$topology, "circular")
  testthat::expect_equal(nrow(parsed$features), 4)
  testthat::expect_true(all(c("CDS_TIER1", "CDS_TIER2", "CDS_TIER3", "CDS_TIER4") %in% parsed$features$locus_tag))
})

testthat::test_that("stream_fasta_export filters by PHROG category, PHROG ID, and product across multiple phages", {
  tmp_db <- tempfile(fileext = ".sqlite")
  on.exit(unlink(tmp_db), add = TRUE)
  pool <- get_db_pool(db_path = tmp_db)
  on.exit(pool::poolClose(pool), add = TRUE)

  for (pid in c("pA", "pB")) {
    db_insert_phage_transaction(
      pool,
      phage_df = data.frame(
        phage_id = pid, accession = pid, organism = pid,
        length_bp = 1000L, gc_content = 0.5, topology = "linear",
        source_type = "phantom", stringsAsFactors = FALSE
      ),
      features_df = data.frame(
        phage_id = c(pid, pid),
        locus_tag = c(paste0(pid, "_1"), paste0(pid, "_2")),
        feature_type = c("CDS", "CDS"),
        start_pos = c(0L, 300L),
        end_pos = c(90L, 390L),
        strand = c(1L, 1L),
        nt_seq = c("ATGGCT", "ATGTGA"),
        aa_seq = c("MA", "MV"),
        stringsAsFactors = FALSE
      ),
      annotations_df = data.frame(
        locus_tag = c(paste0(pid, "_1"), paste0(pid, "_2")),
        tool_source = c("pharokka", "pharokka"),
        product = c("terminase large subunit", "holin"),
        phrog_id = c("phrog_1", "phrog_99"),
        phrog_category = c("head and packaging", "lysis"),
        is_primary = c(1L, 1L),
        stringsAsFactors = FALSE
      )
    )
  }

  out_cat <- tempfile(fileext = ".faa")
  on.exit(unlink(out_cat), add = TRUE)
  stream_fasta_export(pool, c("pA", "pB"), seq_type = "aa", output_file = out_cat, phrog_category = "lysis")
  lines_cat <- readLines(out_cat)
  testthat::expect_equal(length(lines_cat), 4L) # 2 headers + 2 seqs
  testthat::expect_true(all(grepl("holin", lines_cat[c(1, 3)])))

  out_prod <- tempfile(fileext = ".faa")
  on.exit(unlink(out_prod), add = TRUE)
  stream_fasta_export(pool, c("pA", "pB"), seq_type = "aa", output_file = out_prod, product_query = "terminase")
  lines_prod <- readLines(out_prod)
  testthat::expect_equal(length(lines_prod), 4L)
  testthat::expect_true(all(grepl("terminase", lines_prod[c(1, 3)])))
})

testthat::test_that("export_consensus_tsv, export_phage_to_gff3, export_excel_sheets, and nt/phrog_id FASTA exports work", {
  pool <- new_test_pool()
  feats <- data.frame(
    phage_id = "EXP_1",
    locus_tag = c("EXP_1_1", "EXP_1_2"),
    feature_type = "CDS",
    start_pos = c(1L, 400L),
    end_pos = c(300L, 700L),
    strand = c(1L, -1L),
    nt_seq = c("ATGGCTAGCTAA", "ATGCCCTTTTAG"),
    aa_seq = c("MAS", "MPF"),
    stringsAsFactors = FALSE
  )
  annots <- data.frame(
    locus_tag = c("EXP_1_1", "EXP_1_2"),
    tool_source = "pharokka",
    product = c("portal protein", "holin"),
    phrog_id = c("phrog_10", "phrog_20"),
    phrog_category = c("head and packaging", "lysis"),
    is_primary = c(1L, 1L),
    stringsAsFactors = FALSE
  )
  seed_test_phage(pool, phage_id = "EXP_1", length_bp = 1000L, features_df = feats, annotations_df = annots)

  # 1. NT FASTA filtered by phrog_id
  out_fna <- tempfile(fileext = ".fna")
  on.exit(unlink(out_fna), add = TRUE)
  stream_fasta_export(pool, "EXP_1", seq_type = "nt", output_file = out_fna, phrog_id = "phrog_20")
  fna_lines <- readLines(out_fna)
  testthat::expect_equal(length(fna_lines), 2L)
  testthat::expect_equal(fna_lines[2], "ATGCCCTTTTAG")

  # 2. GFF3 export
  out_gff <- tempfile(fileext = ".gff3")
  on.exit(unlink(out_gff), add = TRUE)
  export_phage_to_gff3(pool, "EXP_1", output_file = out_gff)
  gff_lines <- readLines(out_gff)
  testthat::expect_true(any(grepl("^##gff-version 3", gff_lines)))
  testthat::expect_true(any(grepl("EXP_1_1", gff_lines)))

  # 3. Consensus TSV export
  ev <- data.frame(
    genome_id = "EXP_1", locus_tag = "EXP_1_1", contig = "EXP_1",
    start = 1L, end = 300L, strand = "+",
    pk_annot = "portal protein", pk_category = "head and packaging",
    pk_phrog = "phrog_10", pk_evalue = 1e-20, pk_pident = 50, pk_qcov = 90,
    pk_card = NA_character_, pk_vfdb = NA_character_, pk_defensefinder = NA_character_, pk_acr = NA_character_,
    ph_product = NA_character_, ph_function = NA_character_, ph_phrog = NA_character_,
    ph_annotation_confidence = NA_character_, ph_prostt5_conf = NA_real_,
    ph_evalue = NA_real_, ph_qcov = NA_real_, ph_tcov = NA_real_,
    py_function = NA_character_, py_confidence = NA_real_, py_score = NA_real_,
    stringsAsFactors = FALSE
  )
  cons <- resolve_cds_consensus(ev)
  out_tsv <- tempfile(fileext = ".tsv")
  on.exit(unlink(out_tsv), add = TRUE)
  export_consensus_tsv(cons, out_tsv)
  tsv_df <- utils::read.delim(out_tsv, stringsAsFactors = FALSE)
  testthat::expect_equal(tsv_df$consensus_status[1], "SEQUENCE_ONLY")

  # 4. Excel export
  out_xlsx <- tempfile(fileext = ".xlsx")
  on.exit(unlink(out_xlsx), add = TRUE)
  export_excel_sheets(list(Phages = query_phage_catalog(pool), Consensus = cons), out_xlsx)
  testthat::expect_true(file.exists(out_xlsx) && file.info(out_xlsx)$size > 0)
})
