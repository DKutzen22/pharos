library(testthat)
library(pharos)

test_that("start_phantom_job creates valid job structure and staging", {
  tmp_fasta <- tempfile(fileext = ".fasta")
  tmp_root <- tempfile("mock_phantom_")
  tmp_out <- tempfile("mock_runs_")
  dir.create(tmp_root, recursive = TRUE)
  dir.create(tmp_out, recursive = TRUE)
  on.exit(unlink(c(tmp_fasta, tmp_root, tmp_out), recursive = TRUE), add = TRUE)
  writeLines(c(">test_phage_01", "ATGCGATCGATCGATC"), tmp_fasta)

  testthat::local_mocked_bindings(
    detect_phantom_installation = function(...) {
      list(installed = TRUE, executable = "echo", phantom_root = tmp_root, reason = NULL)
    },
    .package = "pharos"
  )

  job <- start_phantom_job(
    isolate_id = "test_phage_01",
    input_file_path = tmp_fasta,
    phantom_root = tmp_root,
    output_root = tmp_out,
    cores = 2,
    executor = "local",
    program = "pharokka"
  )

  expect_true(is.list(job))
  expect_equal(job$isolate_id, "test_phage_01")
  expect_true(file.exists(file.path(job$run_dir, paste0(job$isolate_id, ".fasta"))))
  expect_true(file.exists(file.path(job$run_dir, "pharos_job.json")))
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
