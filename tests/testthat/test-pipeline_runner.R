library(testthat)
library(pharos)

test_that("start_phantom_job creates valid job structure and staging", {
  tmp_fasta <- tempfile(fileext = ".fasta")
  writeLines(c(">test_phage_01", "ATGCGATCGATCGATC"), tmp_fasta)

  job <- start_phantom_job(
    isolate_id = "test_phage_01",
    input_file_path = tmp_fasta,
    phantom_root = here::here("..", "phantom"),
    cores = 2,
    executor = "local",
    program = "pharokka"
  )

  expect_true(is.list(job))
  expect_equal(job$isolate_id, "test_phage_01")
  expect_true(file.exists(file.path(job$run_dir, paste0(job$isolate_id, ".fasta"))))

  unlink(tmp_fasta)
  # Clean up staged test file and run directory
  if (!is.null(job$staged_fasta) && file.exists(job$staged_fasta)) unlink(job$staged_fasta)
  if (!is.null(job$run_dir) && dir.exists(job$run_dir)) unlink(job$run_dir, recursive = TRUE)
  staged_legacy <- file.path(job$phantom_root, "Input", "test_phage_01.fasta")
  if (file.exists(staged_legacy)) unlink(staged_legacy)
})

test_that("detect_pipeline_milestone parses milestone logs correctly", {
  logs_init <- character(0)
  m_init <- detect_pipeline_milestone(logs_init)
  expect_equal(m_init$stage, "Initializing")

  logs_pharokka <- c("[Phantom-Hook] START | pharokka | test | Starting pharokka...")
  m_pharokka <- detect_pipeline_milestone(logs_pharokka)
  expect_equal(m_pharokka$stage, "Running Pharokka")

  logs_phold <- c("Executing rule phold", "foldseek easy-search ...")
  m_phold <- detect_pipeline_milestone(logs_phold)
  expect_equal(m_phold$stage, "Running Phold")

  logs_phynteny <- c("phynteny_transformer running on gbk")
  m_phynteny <- detect_pipeline_milestone(logs_phynteny)
  expect_equal(m_phynteny$stage, "Running Phynteny")
})
