testthat::test_that("Circular wrap-around coordinates normalize properly", {
  # Synthetic phage with 50,000 bp circular genome
  # Feature 1: normal feature 1,000 - 2,500
  # Feature 2: origin wrap-around join feature 49,000 - 500 (length 1,500 bp across origin)
  feats <- data.frame(
    phage_id = "test_circ",
    locus_tag = c("P1_001", "P1_wrap"),
    feature_type = c("CDS", "CDS"),
    start_pos = c(1000L, 49000L),
    end_pos = c(2500L, 500L),
    strand = c(1L, 1L),
    gene_symbol = c("orf1", "dnaA"),
    product = c("terminase", "replication initiator"),
    phrog_category = c("head and packaging", "DNA, RNA and nucleotide metabolism"),
    stringsAsFactors = FALSE
  )

  # Test split mode
  split_res <- normalize_circular_coordinates(feats, genome_length = 50000L, mode = "split")
  testthat::expect_equal(nrow(split_res), 3) # 1 normal + 2 split segments

  # Check normal feature unchanged
  f1 <- split_res[split_res$locus_tag == "P1_001", ]
  testthat::expect_equal(f1$start, 1000L)
  testthat::expect_equal(f1$end, 2500L)
  testthat::expect_false(f1$origin_wrapped)

  # Check segment 1 (from 49,000 to 50,000)
  seg1 <- split_res[split_res$locus_tag == "P1_wrap_part1", ]
  testthat::expect_equal(nrow(seg1), 1)
  testthat::expect_equal(seg1$start, 49000L)
  testthat::expect_equal(seg1$end, 50000L)
  testthat::expect_equal(seg1$is_partial, 1L)
  testthat::expect_true(seg1$origin_wrapped)

  # Check segment 2 (from 0 to 500)
  seg2 <- split_res[split_res$locus_tag == "P1_wrap_part2", ]
  testthat::expect_equal(nrow(seg2), 1)
  testthat::expect_equal(seg2$start, 0L)
  testthat::expect_equal(seg2$end, 500L)
  testthat::expect_equal(seg2$is_partial, 1L)
  testthat::expect_true(seg2$origin_wrapped)

  # Test virtual linear mode
  virt_res <- normalize_circular_coordinates(feats, genome_length = 50000L, mode = "virtual_linear")
  testthat::expect_equal(nrow(virt_res), 2)
  v_wrap <- virt_res[virt_res$locus_tag == "P1_wrap", ]
  testthat::expect_equal(v_wrap$start, 49000L)
  testthat::expect_equal(v_wrap$end, 50500L) # 50,000 + 500
  testthat::expect_true(v_wrap$origin_wrapped)
})

testthat::test_that("PHROG color map returns compliant design tokens", {
  cmap <- phrog_color_map()
  testthat::expect_type(cmap, "character")
  testthat::expect_true("connector" %in% names(cmap))
  testthat::expect_equal(cmap[["connector"]], "#2563eb")
  testthat::expect_equal(cmap[["lysis"]], "#b45309")
  testthat::expect_equal(cmap[["unknown function"]], "#334155")
  testthat::expect_equal(get_phrog_color_map()[["lysis"]], "#b45309")
})

testthat::test_that("build_gosling_phage_view generates a valid gosling object", {
  testthat::skip_if_not_installed("shiny.gosling")

  feats <- data.frame(
    phage_id = "test_phage",
    locus_tag = c("P1_001", "P1_002"),
    feature_type = c("CDS", "CDS"),
    start_pos = c(500L, 2000L),
    end_pos = c(1500L, 3500L),
    strand = c(1L, -1L),
    gene_symbol = c("orf1", "orf2"),
    product = c("terminase", "portal"),
    phrog_category = c("head and packaging", "connector"),
    flag_type = c("", "amr"),
    safety_severity = c("", "critical"),
    stringsAsFactors = FALSE
  )

  gc_df <- data.frame(
    window_start = c(0L, 2500L),
    window_end = c(2500L, 5000L),
    gc_pct = c(0.48, 0.52),
    gc_skew = c(-0.05, 0.05),
    stringsAsFactors = FALSE
  )

  g_view <- build_gosling_phage_view(
    features_df = feats,
    gc_tracks_df = gc_df,
    genome_length = 5000L,
    color_by = "phrog_category",
    show_gc = TRUE,
    show_skew = TRUE,
    component_id = "test_gos"
  )

  testthat::expect_s3_class(g_view, "gosling")
})

testthat::test_that("build_gosling_feature_micro_track includes RBS Motif markers and expands domain", {
  testthat::skip_if_not_installed("shiny.gosling")

  feature_row <- data.frame(
    phage_id = "test_phage",
    locus_tag = "P1_001",
    start_pos = 2000L,
    end_pos = 3000L,
    strand = 1L,
    gene_symbol = "orf1",
    product = "terminase",
    stringsAsFactors = FALSE
  )

  # Base flank_bp = 200 -> 1800..3200; alt_starts_df extends beyond both ends
  alt_starts_df <- data.frame(
    pos = c(1500L, 2000L, 3500L),
    codon = c("ATG", "GTG", "TTG"),
    is_current = c(FALSE, TRUE, FALSE),
    rbs_motif = c("AGGAGG", "-", "GAGG"),
    rbs_start = c(1485L, NA_integer_, 3488L),
    rbs_end = c(1490L, NA_integer_, 3491L),
    stringsAsFactors = FALSE
  )

  g_micro <- build_gosling_feature_micro_track(
    feature_row = feature_row,
    alt_starts_df = alt_starts_df,
    genome_length = 10000L,
    flank_bp = 200L,
    component_id = "test_micro_rbs"
  )

  testthat::expect_s3_class(g_micro, "gosling")

  html_str <- paste(as.character(g_micro), collapse = " ")

  testthat::expect_true(grepl("RBS Motif", html_str, fixed = TRUE))
  testthat::expect_true(grepl("1485..1490 (AGGAGG)", html_str, fixed = TRUE))
  testthat::expect_true(grepl("3488..3491 (GAGG)", html_str, fixed = TRUE))

  m <- regmatches(
    html_str,
    regexec("xDomain[^0-9]{1,40}([0-9]+)\\s*,\\s*([0-9]+)", html_str)
  )
  testthat::expect_equal(length(m[[1]]), 3)
  testthat::expect_lte(as.numeric(m[[1]][2]), 1485)
  testthat::expect_gte(as.numeric(m[[1]][3]), 3500)
})
