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

  # Upstream candidate GTG (+9 bp added)
  up_row <- starts_df[starts_df$offset_bp == 9L, ]
  testthat::expect_equal(nrow(up_row), 1)
  testthat::expect_equal(up_row$codon, "GTG")
  testthat::expect_equal(up_row$rbs_motif, "AGGAGG")
  testthat::expect_equal(up_row$rbs_quality, "Strong")
  testthat::expect_equal(up_row$protein_len, curr_row$protein_len + 3L)

  # Downstream candidate TTG (-12 bp removed)
  down_row <- starts_df[starts_df$offset_bp == -12L, ]
  testthat::expect_equal(nrow(down_row), 1)
  testthat::expect_equal(down_row$codon, "TTG")
  testthat::expect_equal(down_row$protein_len, curr_row$protein_len - 4L)

  # RBS genomic coordinates on forward strand
  testthat::expect_equal(up_row$rbs_start, 3L)
  testthat::expect_equal(up_row$rbs_end, 9L)
  testthat::expect_equal(substr(full_genome, up_row$rbs_start + 1L, up_row$rbs_end), "AGGAGG")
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

testthat::test_that("find_alternative_starts performs stop-to-stop scanning beyond 90 bp on forward strand", {
  # Construct a sequence with:
  # - Blocked upstream ATG before a TAA stop codon (at -129 bp relative to curr_start)
  # - In-frame TAA stop codon at -120 bp
  # - Valid upstream GTG at -105 bp (> 90 bp) with no intervening stop
  # - Annotated ATG at curr_start
  # - Valid downstream TTG at +105 bp (> 90 bp)
  # - Stop codon TGA at +120 bp
  # - Post-stop ATG at +126 bp (must NOT be included)
  spacer_codons <- function(n) paste(rep("GCT", n), collapse = "")

  lead_blocked <- "ATGCCCTAA" # 9 bp: ATG at 0, CCC at 3, TAA at 6
  up_region <- paste0(spacer_codons(4), "GTG", spacer_codons(34)) # 4*3 + 3 + 34*3 = 117 bp; GTG is -105 bp from curr_start
  curr_cds <- paste0("ATG", spacer_codons(34), "TTG", spacer_codons(4), "TGA") # ATG at 0, TTG at +105, TGA at +120
  trail_after_stop <- "GCCATGGCC"

  full_genome <- paste0(lead_blocked, up_region, curr_cds, trail_after_stop)
  curr_start <- nchar(lead_blocked) + nchar(up_region) # 9 + 117 = 126
  curr_end <- curr_start + nchar(curr_cds)             # 126 + 123 = 249

  df <- find_alternative_starts(
    nt_seq = curr_cds,
    current_start = curr_start,
    current_end = curr_end,
    strand = 1L,
    genome_seq = full_genome
  )

  # Should include +105 (GTG, added), 0 (ATG), -105 (TTG, removed)
  testthat::expect_true(105L %in% df$offset_bp)
  testthat::expect_true(0L %in% df$offset_bp)
  testthat::expect_true(-105L %in% df$offset_bp)
  # Must NOT include blocked upstream ATG (+126) or post-stop ATG (-129)
  testthat::expect_false(126L %in% df$offset_bp)
  testthat::expect_false(-129L %in% df$offset_bp)

  # Finite window_bp should still restrict the scan
  df_win <- find_alternative_starts(
    nt_seq = curr_cds,
    current_start = curr_start,
    current_end = curr_end,
    strand = 1L,
    genome_seq = full_genome,
    window_bp = 90
  )
  testthat::expect_equal(df_win$offset_bp, 0L)
})

testthat::test_that("find_alternative_starts performs stop-to-stop scanning and RBS coords on reverse strand", {
  spacer_codons <- function(n) paste(rep("GCT", n), collapse = "")

  # Reverse transcript (5' -> 3'):
  # ATG (blocked by TAG) | TAG | 3xGCT | AGGAGGAAAAAA (12 bp, in-frame: AGG AGG AAA AAA) | GTG (-105 bp) | 34xGCT | ATG (0) | 34xGCT | TTG (+105 bp) | 4xGCT | TAA | ATG (post-stop)
  rev_blocked <- "ATGTAG"
  rev_rbs_lead <- paste0(spacer_codons(2), "AGGAGGAAAAAA") # 6 + 12 = 18 bp (in-frame)
  rev_up_gtg <- paste0("GTG", spacer_codons(34))            # 3 + 102 = 105 bp
  rev_curr_cds <- paste0("ATG", spacer_codons(34), "TTG", spacer_codons(4), "TAA")
  rev_post_stop <- "GCCATG"

  rev_full <- paste0(rev_blocked, rev_rbs_lead, rev_up_gtg, rev_curr_cds, rev_post_stop)
  genomic_top <- reverse_complement_dna(rev_full)

  # On genomic top strand:
  # rev_post_stop is at the left [0, 6)
  # rev_curr_cds is at [6, 6 + 123 = 129)
  curr_start <- nchar(rev_post_stop)
  curr_end <- curr_start + nchar(rev_curr_cds)

  df_rev <- find_alternative_starts(
    nt_seq = NULL,
    current_start = curr_start,
    current_end = curr_end,
    strand = -1L,
    genome_seq = genomic_top
  )

  testthat::expect_true(105L %in% df_rev$offset_bp)
  testthat::expect_true(0L %in% df_rev$offset_bp)
  testthat::expect_true(-105L %in% df_rev$offset_bp)
  # Blocked upstream ATG before TAG (+126) and post-stop ATG (-126) excluded
  testthat::expect_false(126L %in% df_rev$offset_bp)
  testthat::expect_false(-126L %in% df_rev$offset_bp)

  # Verify RBS genomic coordinates on reverse strand for GTG (+105 bp)
  up_row <- df_rev[df_rev$offset_bp == 105L, ]
  testthat::expect_equal(up_row$rbs_motif, "AGGAGG")
  testthat::expect_false(is.na(up_row$rbs_start))
  testthat::expect_false(is.na(up_row$rbs_end))
  rbs_extracted <- reverse_complement_dna(substr(genomic_top, up_row$rbs_start + 1L, up_row$rbs_end))
  testthat::expect_equal(rbs_extracted, "AGGAGG")
})

testthat::test_that("find_alternative_starts sets NA_integer_ for rbs_start/rbs_end when no RBS or no genome", {
  # Case B (CDS only, no genome_seq)
  cds <- paste0("ATG", paste(rep("GCT", 10), collapse = ""), "TTG", paste(rep("GCT", 5), collapse = ""), "TAA")
  df_cds <- find_alternative_starts(
    nt_seq = cds,
    current_start = 100L,
    current_end = 100L + nchar(cds),
    strand = 1L,
    genome_seq = NULL
  )
  testthat::expect_true(all(is.na(df_cds$rbs_start)))
  testthat::expect_true(all(is.na(df_cds$rbs_end)))
  testthat::expect_true(-33L %in% df_cds$offset_bp)
})

testthat::test_that("load_phage_genome_seq reads FASTA, GenBank, and PHANTOM directories", {
  tmp_db <- tempfile(fileext = ".sqlite")
  tmp_dir <- tempfile("phage_src_")
  dir.create(tmp_dir, recursive = TRUE)
  on.exit({
    unlink(tmp_db)
    unlink(tmp_dir, recursive = TRUE)
  }, add = TRUE)

  pool <- get_db_pool(db_path = tmp_db)
  on.exit(pool::poolClose(pool), add = TRUE)

  fa_path <- file.path(tmp_dir, "genome.fasta")
  writeLines(c(">contig1", "atgccc", "gggtaa", ">contig2", "cccccc"), fa_path)

  gbk_path <- file.path(tmp_dir, "genome.gbk")
  writeLines(c(
    "LOCUS       TEST_PHAGE            12 bp    DNA     linear   PHG",
    "ORIGIN",
    "        1 atgcccgggt aa",
    "//"
  ), gbk_path)

  phantom_dir <- file.path(tmp_dir, "iso_01")
  dir.create(phantom_dir)
  writeLines(c(
    "LOCUS       PHANTOM_ISO           12 bp    DNA     linear   PHG",
    "ORIGIN",
    "        1 tttaaacccg gg",
    "//"
  ), file.path(phantom_dir, "pharokka.gbk"))

  phages_df <- data.frame(
    phage_id = c("p_fa", "p_gbk", "p_dir", "p_missing"),
    run_id = NA_character_,
    accession = c("A1", "A2", "A3", "A4"),
    organism = "Test",
    length_bp = 12L,
    gc_content = 0.5,
    topology = "linear",
    source_type = c("phantom", "genbank", "phantom", "genbank"),
    source_file = c(fa_path, gbk_path, phantom_dir, file.path(tmp_dir, "does_not_exist.gbk")),
    stringsAsFactors = FALSE
  )
  DBI::dbAppendTable(pool, "phages", phages_df)

  testthat::expect_equal(load_phage_genome_seq(pool, "p_fa"), "ATGCCCGGGTAA")
  testthat::expect_equal(load_phage_genome_seq(pool, "p_gbk"), "ATGCCCGGGTAA")
  testthat::expect_equal(load_phage_genome_seq(pool, "p_dir"), "TTTAAACCCGGG")
  testthat::expect_null(load_phage_genome_seq(pool, "p_missing"))
  testthat::expect_null(load_phage_genome_seq(pool, "nonexistent_id"))
})

testthat::test_that("count_alternative_starts matches sum(!is_current) across forward, reverse, and Case B", {
  spacer_codons <- function(n) paste(rep("GCT", n), collapse = "")

  # Forward strand
  fwd_lead <- paste0("ATGCCCTAA", spacer_codons(4), "GTG", spacer_codons(34))
  fwd_cds <- paste0("ATG", spacer_codons(34), "TTG", spacer_codons(4), "TGA")
  fwd_genome <- paste0(fwd_lead, fwd_cds, "GCCATGGCC")
  fwd_start <- nchar(fwd_lead)
  fwd_end <- fwd_start + nchar(fwd_cds)

  df_fwd <- find_alternative_starts(fwd_cds, fwd_start, fwd_end, strand = 1L, genome_seq = fwd_genome)
  cnt_fwd <- count_alternative_starts(fwd_cds, fwd_start, fwd_end, strand = 1L, genome_seq = fwd_genome)
  testthat::expect_identical(cnt_fwd, as.integer(sum(!df_fwd$is_current)))
  testthat::expect_identical(cnt_fwd, 2L)

  # Finite window
  df_fwd_win <- find_alternative_starts(fwd_cds, fwd_start, fwd_end, strand = 1L, genome_seq = fwd_genome, window_bp = 90)
  cnt_fwd_win <- count_alternative_starts(fwd_cds, fwd_start, fwd_end, strand = 1L, genome_seq = fwd_genome, window_bp = 90)
  testthat::expect_identical(cnt_fwd_win, as.integer(sum(!df_fwd_win$is_current)))
  testthat::expect_identical(cnt_fwd_win, 0L)

  # Reverse strand
  rev_full <- paste0("ATGTAG", spacer_codons(4), "GTG", spacer_codons(34), fwd_cds, "GCCATG")
  genomic_top <- reverse_complement_dna(rev_full)
  rev_start <- nchar("GCCATG")
  rev_end <- rev_start + nchar(fwd_cds)

  df_rev <- find_alternative_starts(NULL, rev_start, rev_end, strand = -1L, genome_seq = genomic_top)
  cnt_rev <- count_alternative_starts(NULL, rev_start, rev_end, strand = -1L, genome_seq = genomic_top)
  testthat::expect_identical(cnt_rev, as.integer(sum(!df_rev$is_current)))
  testthat::expect_identical(cnt_rev, 2L)

  # Case B (CDS-only fallback)
  df_cds <- find_alternative_starts(fwd_cds, fwd_start, fwd_end, strand = 1L, genome_seq = NULL)
  cnt_cds <- count_alternative_starts(fwd_cds, fwd_start, fwd_end, strand = 1L, genome_seq = NULL)
  testthat::expect_identical(cnt_cds, as.integer(sum(!df_cds$is_current)))
  testthat::expect_identical(cnt_cds, 1L)

  # Invalid / empty inputs
  testthat::expect_identical(count_alternative_starts(NULL, 0L, 10L), 0L)
  testthat::expect_identical(count_alternative_starts("ATG", NA_integer_, 10L), 0L)
})

testthat::test_that("find_rbs_motif implements Prodigal 28-bin motif and spacer scoring", {
  # Bin 22: AGGAG in 5-10 bp window -> Strong
  r_aggag <- find_rbs_motif("TTTGGAGGAGAAAAAAA") # AGGAG followed by 7 A's
  testthat::expect_equal(r_aggag$motif, "AGGAG")
  testthat::expect_equal(r_aggag$quality, "Strong")
  testthat::expect_equal(r_aggag$rbs_bin, 22L)
  testthat::expect_equal(r_aggag$spacer_bin, "5-10bp")

  # Bin 16: GGAG in 5-10 bp window -> Medium
  r_ggag <- find_rbs_motif("CCCCGGAGTTTTTT") # GGAG + 6 T's
  testthat::expect_equal(r_ggag$motif, "GGAG")
  testthat::expect_equal(r_ggag$quality, "Medium")
  testthat::expect_equal(r_ggag$rbs_bin, 16L)

  # Bin 19: AGxAGG mismatch motif in 5-10 bp window -> Medium
  r_mismatch <- find_rbs_motif("TTAGCAGGAAAAAAA") # AGCAGG + 7 A's
  testthat::expect_equal(r_mismatch$motif, "AGCAGG")
  testthat::expect_equal(r_mismatch$quality, "Medium")
  testthat::expect_equal(r_mismatch$rbs_bin, 19L)

  # Non-SD A-rich fallback (Bacteroidetes / AT-rich phage)
  r_nonsd <- find_rbs_motif("CCCTAAAAACCCCCC") # TAAAAA + 6 C's
  testthat::expect_equal(r_nonsd$motif, "TAAAAA")
  testthat::expect_equal(r_nonsd$quality, "Non-SD")
  testthat::expect_true(isTRUE(r_nonsd$is_non_sd))
  testthat::expect_equal(r_nonsd$rbs_bin, 0L)
})

testthat::test_that("load_phage_genome_seq reads genome_seq stored in SQLite without disk file", {
  tmp_db <- tempfile(fileext = ".sqlite")
  on.exit(unlink(tmp_db), add = TRUE)
  pool <- get_db_pool(db_path = tmp_db)
  on.exit(pool::poolClose(pool), add = TRUE)

  seq_val <- paste0(paste(rep("ATG", 20), collapse = ""), "TAA")
  phage_df <- data.frame(
    phage_id = "db_seq_phage",
    accession = "DBSEQ01",
    organism = "Test phage",
    length_bp = nchar(seq_val),
    gc_content = 0.35,
    topology = "linear",
    source_type = "genbank",
    source_file = "/nonexistent/path/missing.gbk",
    genome_seq = seq_val,
    stringsAsFactors = FALSE
  )
  db_insert_phage_transaction(pool, phage_df)

  loaded <- load_phage_genome_seq(pool, "db_seq_phage")
  testthat::expect_equal(loaded, seq_val)
})
