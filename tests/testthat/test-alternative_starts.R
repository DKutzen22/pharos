testthat::test_that("translate_dna and reverse_complement_dna function accurately", {
  # Reverse complement
  testthat::expect_equal(reverse_complement_dna("ATGAAATTT"), "AAATTTCAT")
  testthat::expect_equal(reverse_complement_dna("atgc"), "GCAT")
  testthat::expect_equal(reverse_complement_dna(""), "")

  # Translation (standard ATG)
  testthat::expect_equal(translate_dna("ATGAAATTTTAA"), "MKF*")
  testthat::expect_equal(translate_dna("ATGAAATTTTAG"), "MKF*")
  testthat::expect_equal(translate_dna("ATGAAATTTTGA"), "MKF*")

  # Table 11 Alternative starts (GTG, TTG) translated to Methionine at position 1
  testthat::expect_equal(translate_dna("GTGAAATTTTAA", start_is_methionine = TRUE), "MKF*")
  testthat::expect_equal(translate_dna("TTGAAATTTTAA", start_is_methionine = TRUE), "MKF*")
  testthat::expect_equal(translate_dna("GTGAAATTTTAA", start_is_methionine = FALSE), "VKF*")
})

testthat::test_that("find_rbs_motif detects canonical Shine-Dalgarno motifs and spacer distances", {
  # Strong motif AGGAGG with 7 bp spacer
  rbs1 <- find_rbs_motif("TTTAGGAGGAAAAAA", min_spacer = 3, max_spacer = 15)
  testthat::expect_equal(rbs1$motif, "AGGAGG")
  testthat::expect_equal(rbs1$quality, "Strong")
  testthat::expect_equal(rbs1$spacer, 6L) # 6 bp AAAAAA

  # Medium motif GAGG with 5 bp spacer
  rbs2 <- find_rbs_motif("CCCGAGGTTAAA", min_spacer = 3, max_spacer = 15)
  testthat::expect_equal(rbs2$motif, "GAGG")
  testthat::expect_equal(rbs2$quality, "Medium")
  testthat::expect_equal(rbs2$spacer, 5L)

  # Spacer outside window returns None
  rbs_none <- find_rbs_motif("CCCCCAAAAAA", min_spacer = 4, max_spacer = 15)
  testthat::expect_equal(rbs_none$motif, "-")
  testthat::expect_equal(rbs_none$quality, "None")
})

testthat::test_that("find_alternative_starts identifies in-frame start codons and calculates offsets", {
  # Forward strand test
  # Genomic sequence:
  # Upstream (30 bp) containing RBS: ...AGGAGGAAAAAA (RBS with spacer 6)
  # Followed by candidate GTG (-9 bp), followed by 2 codons, then current ATG (+0), then 4 codons, then downstream TTG (+15 bp), then stop TAA.
  upstream_rbs <- "CCCTTTTAGGAGGAAAAAA" # contains AGGAGG
  # Construct full sequence:
  # 0 to 19: upstream
  # candidate 1 at pos 20: GTG (+ 6 bp to next codon = GTG AAG CTC)
  # annotated start at pos 29: ATG GAC GAA ATT
  # candidate 2 at pos 41: TTG CCC TAA
  dna_lead <- "TTTAGGAGGAAAAAA" # 15 bp
  cand_upstream <- "GTGAAACCC"     # 9 bp (in-frame with next ATG)
  annotated_gene <- "ATGGACGAAATTTTGCCCTAA" # 21 bp: ATG (0), GAC, GAA, ATT, TTG (+12 bp), CCC, TAA
  full_genome <- paste0(dna_lead, cand_upstream, annotated_gene)

  curr_start <- nchar(dna_lead) + nchar(cand_upstream) # 15 + 9 = 24
  curr_end <- curr_start + nchar(annotated_gene) # 24 + 21 = 45

  starts_df <- find_alternative_starts(
    nt_seq = annotated_gene,
    current_start = curr_start,
    current_end = curr_end,
    strand = 1L,
    genome_seq = full_genome,
    window_bp = 60
  )

  testthat::expect_true(nrow(starts_df) >= 2)
  testthat::expect_true(any(starts_df$is_current))

  curr_row <- starts_df[starts_df$is_current, ]
  testthat::expect_equal(curr_row$codon, "ATG")
  testthat::expect_equal(curr_row$offset_bp, 0L)
  testthat::expect_equal(curr_row$pos, curr_start)

  # Upstream candidate GTG (-9 bp)
  up_row <- starts_df[starts_df$offset_bp == -9L, ]
  testthat::expect_equal(nrow(up_row), 1)
  testthat::expect_equal(up_row$codon, "GTG")
  testthat::expect_equal(up_row$rbs_motif, "AGGAGG")
  testthat::expect_equal(up_row$rbs_quality, "Strong")
  testthat::expect_equal(up_row$protein_len, curr_row$protein_len + 3L)

  # Downstream candidate TTG (+12 bp)
  down_row <- starts_df[starts_df$offset_bp == 12L, ]
  testthat::expect_equal(nrow(down_row), 1)
  testthat::expect_equal(down_row$codon, "TTG")
  testthat::expect_equal(down_row$protein_len, curr_row$protein_len - 4L)
})

testthat::test_that("find_alternative_starts handles reverse strand features properly", {
  # Reverse strand test:
  # On negative strand, feature transcription goes from right (larger coord) to left (smaller coord)
  # Let coding sequence on reverse strand be:
  # 5' ATG GAC GAC TTG TAA 3' (15 bp)
  # In top strand genomic DNA, this appears as reverse complement:
  # TTA CAA GTC GTC CAT
  # Let's add an in-frame candidate start GTG at 5' end of reverse strand (so right of current_end on top strand).
  rev_transcript <- "GTGAAATTTATGGACGACCCCTAA" # 24 bp: GTG (upstream -9 bp), AAA, TTT, ATG (annotated start), GAC, GAC, CCC, TAA
  genomic_top <- reverse_complement_dna(rev_transcript)

  # If annotated start is ATG:
  # ATG is at reverse transcript offset 9 to 11.
  # Stop codon is at reverse transcript offset 21 to 24.
  # In genomic top strand:
  # reverse transcript 0-based index 0 is at genomic coord nchar - 1.
  # So stop codon (end of transcript) is at genomic coord 0 to 3.
  # ATG start is at genomic coord 12 to 15.
  # Let's test with full_genome:
  flank_top <- "AAAAAAAAAA"
  full_gen <- paste0(flank_top, genomic_top, flank_top)
  # Coordinates of annotated CDS on genomic top strand:
  top_cds_start <- nchar(flank_top)
  top_cds_end <- top_cds_start + nchar(genomic_top) - 9 # exclude the 9 bp upstream GTG...

  starts_rev <- find_alternative_starts(
    nt_seq = NULL,
    current_start = top_cds_start,
    current_end = top_cds_end,
    strand = -1L,
    genome_seq = full_gen,
    window_bp = 60
  )

  testthat::expect_true(nrow(starts_rev) >= 1)
  testthat::expect_true(any(starts_rev$is_current))
  testthat::expect_equal(starts_rev$codon[starts_rev$is_current], "ATG")
})

testthat::test_that("curate_feature_start commits coordinate and sequence updates to SQLite", {
  tmp_db <- tempfile(fileext = ".sqlite")
  on.exit(unlink(tmp_db), add = TRUE)

  pool <- get_db_pool(db_path = tmp_db)
  on.exit(pool::poolClose(pool), add = TRUE)

  phage_df <- data.frame(
    phage_id = "phage_alt_01",
    run_id = NA_character_,
    accession = "NC_000002.1",
    organism = "Test Phage Beta",
    length_bp = 10000L,
    gc_content = 0.45,
    topology = "linear",
    source_type = "phantom",
    source_file = "beta.gbk",
    stringsAsFactors = FALSE
  )

  features_df <- data.frame(
    phage_id = "phage_alt_01",
    locus_tag = "BETA_0001",
    feature_type = "CDS",
    start_pos = 100L,
    end_pos = 400L,
    strand = 1L,
    is_partial = 0L,
    nt_seq = "ATGGACGAATAA",
    aa_seq = "MDE*",
    gene_symbol = "gp1",
    stringsAsFactors = FALSE
  )

  annotations_df <- data.frame(
    locus_tag = "BETA_0001",
    tool_source = "pharokka",
    product = "hypothetical protein",
    phrog_id = "phrog_999",
    phrog_category = "unknown function",
    evalue = NA_real_,
    bitscore = 125.5,
    confidence_score = 1.0,
    is_primary = 1L,
    stringsAsFactors = FALSE
  )

  db_insert_phage_transaction(
    pool,
    phage_df = phage_df,
    features_df = features_df,
    annotations_df = annotations_df
  )

  # Re-annotate start codon 30 bp upstream (start: 70 bp, new aa_seq: MMKKLMDE)
  curate_feature_start(
    pool = pool,
    locus_tag = "BETA_0001",
    new_start = 70L,
    new_end = 400L,
    new_aa_seq = "MMKKLMDE",
    new_nt_seq = "GTGAAAAAACTCATGGACGAATAA",
    notes = "Start codon re-annotated by user"
  )

  # Verify feature record
  feat_updated <- DBI::dbGetQuery(pool, "SELECT start_pos, end_pos, aa_seq, nt_seq FROM features WHERE locus_tag = 'BETA_0001'")
  testthat::expect_equal(feat_updated$start_pos[1], 70L)
  testthat::expect_equal(feat_updated$end_pos[1], 400L)
  testthat::expect_equal(feat_updated$aa_seq[1], "MMKKLMDE")
  testthat::expect_equal(feat_updated$nt_seq[1], "GTGAAAAAACTCATGGACGAATAA")

  # Verify notes in annotations table
  annot_updated <- DBI::dbGetQuery(pool, "SELECT notes FROM annotations WHERE feature_id = 1 AND is_primary = 1")
  testthat::expect_true(grepl("coords: 100-400 -> 70-400", annot_updated$notes[1]))
})
