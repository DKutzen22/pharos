testthat::test_that("parse_genemarks_gff normalizes coordinates, strands, frames, scores, and start codons", {
  gff_lines <- c(
    "##gff-version 3",
    "# GeneMark.hmm-2.0",
    "phage_1\tGeneMark.hmm2\tgene\t1\t900\t.\t+\t.\tID=gene_1",
    "phage_1\tGeneMark.hmm2\tCDS\t1\t900\t42.5\t+\t0\tID=cds_1;start_codon=ATG;gene_type=native",
    "phage_1\tGeneMark.hmm2\tCDS\t1050\t2000\t.\t-\t2\tID=cds_2;start_codon=gtg",
    "phage_1\tGeneMark.hmm2\tCDS\t3500\t3100\t15.25\t-\t.\tID=cds_3",
    "##FASTA",
    ">phage_1",
    "ATGGCCATTGTAATGGGCCGCTGAAAGGGTGCCCGATAG"
  )

  res <- parse_genemarks_gff(gff_lines, phage_id = "phage_1")

  testthat::expect_s3_class(res, "data.frame")
  testthat::expect_equal(nrow(res), 3L)
  testthat::expect_equal(res$phage_id, rep("phage_1", 3L))
  testthat::expect_equal(res$caller, rep("genemarks2", 3L))

  # 1-based inclusive -> 0-based half-open [start_pos, end_pos)
  testthat::expect_equal(res$start_pos, c(0L, 1049L, 3099L))
  testthat::expect_equal(res$end_pos, c(900L, 2000L, 3500L))
  testthat::expect_equal(res$strand, c(1L, -1L, -1L))
  testthat::expect_equal(res$score, c(42.5, NA_real_, 15.25))
  testthat::expect_equal(res$frame, c(0L, 2L, NA_integer_))
  testthat::expect_equal(res$start_codon, c("ATG", "GTG", NA_character_))
})

testthat::test_that("parse_genemarks_lst parses GeneMarkS .lst format including partial coordinates", {
  lst_lines <- c(
    "GeneMarkS-2.0",
    "FASTA definition line: >phage_2",
    "Predicted genes",
    "   Gene    Strand    LeftEnd    RightEnd       Gene     Class",
    "    #                                         Length",
    "    1        +           101        1000         900        1  ATG",
    "    2        -          <1050       2000         951        1"
  )

  res <- parse_genemarks_lst(lst_lines, phage_id = "phage_2")

  testthat::expect_equal(nrow(res), 2L)
  testthat::expect_equal(res$caller, c("genemarks2", "genemarks2"))
  testthat::expect_equal(res$start_pos, c(100L, 1049L))
  testthat::expect_equal(res$end_pos, c(1000L, 2000L))
  testthat::expect_equal(res$strand, c(1L, -1L))
  testthat::expect_equal(res$start_codon, c("ATG", NA_character_))
  testthat::expect_true(all(is.na(res$score)))
  testthat::expect_true(all(is.na(res$frame)))
})

testthat::test_that("parse_genemarks_file dispatches GFF and LST and returns typed 0-row data.frame when empty", {
  tmp_empty <- tempfile(fileext = ".gff")
  tmp_lst <- tempfile(fileext = ".lst")
  on.exit(unlink(c(tmp_empty, tmp_lst)), add = TRUE)

  writeLines(c("##gff-version 3", "# no genes"), tmp_empty)
  empty_res <- parse_genemarks_file(tmp_empty, phage_id = "phage_empty")
  testthat::expect_s3_class(empty_res, "data.frame")
  testthat::expect_equal(nrow(empty_res), 0L)
  testthat::expect_true(all(c("phage_id", "caller", "start_pos", "end_pos", "strand",
                              "score", "start_codon", "frame", "notes") %in% colnames(empty_res)))

  writeLines(c(
    "GeneMarkS",
    "    1        +           1          300          300        1"
  ), tmp_lst)
  lst_res <- parse_genemarks_file(tmp_lst, phage_id = "phage_lst", caller = "genemarks")
  testthat::expect_equal(nrow(lst_res), 1L)
  testthat::expect_equal(lst_res$caller, "genemarks")
  testthat::expect_equal(lst_res$start_pos, 0L)
  testthat::expect_equal(lst_res$end_pos, 300L)
})
