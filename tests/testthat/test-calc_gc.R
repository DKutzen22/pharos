testthat::test_that("Sliding window GC content and skew pre-computation behaves correctly", {
  # Poly-G should have 100% GC and skew = 1.0
  seq_g <- paste(rep("G", 1000), collapse = "")
  res_g <- calc_gc_sliding_window(phage_id = "p1", nt_seq = seq_g, window_size = 500, step_size = 500)

  testthat::expect_equal(nrow(res_g), 2)
  testthat::expect_equal(res_g$gc_pct, c(1.0, 1.0))
  testthat::expect_equal(res_g$gc_skew, c(1.0, 1.0))

  # Equal ATGC should have 50% GC and 0.0 skew
  seq_bal <- paste(rep("ATGC", 250), collapse = "")
  res_bal <- calc_gc_sliding_window(phage_id = "p2", nt_seq = seq_bal, window_size = 500, step_size = 500)

  testthat::expect_equal(res_bal$gc_pct, c(0.5, 0.5))
  testthat::expect_equal(res_bal$gc_skew, c(0.0, 0.0))
})
