test_that("start_phantom_job creates valid job structure and staging", {
  tmp_fasta <- tempfile(fileext = ".fasta")
  tmp_root <- tempfile("mock_phantom_")
  tmp_out <- tempfile("mock_runs_")
  dir.create(tmp_root, recursive = TRUE)
  dir.create(tmp_out, recursive = TRUE)
  for (tool in c("pharokka", "phold", "phynteny")) {
    d <- file.path(tmp_root, "workflow", "databases", "v1.0.0", tool)
    dir.create(d, recursive = TRUE)
    writeLines("mock", file.path(d, "db.txt"))
  }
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

test_that("win_to_wsl_path converts Windows drive paths cleanly", {
  expect_equal(pharos:::win_to_wsl_path("C:\\Users\\dkutzen\\phage.fasta"), "/mnt/c/Users/dkutzen/phage.fasta")
  expect_equal(pharos:::win_to_wsl_path("D:/data/runs/phage_01"), "/mnt/d/data/runs/phage_01")
  expect_equal(pharos:::win_to_wsl_path("E:"), "/mnt/e")
  expect_equal(pharos:::win_to_wsl_path("/home/dkutzen/phage.fasta"), "/home/dkutzen/phage.fasta")
})

test_that("detect_phantom_installation validates ssh backend options", {
  ssh_bin <- Sys.which("ssh")
  res_missing_host <- detect_phantom_installation(backend = "ssh", backend_opts = list())
  expect_false(isTRUE(res_missing_host$installed))
  expect_equal(res_missing_host$backend, "ssh")
  expect_true(nzchar(res_missing_host$reason))

  if (nzchar(ssh_bin)) {
    res_ok <- detect_phantom_installation(backend = "ssh", backend_opts = list(ssh_host = "user@hpc.example.edu"))
    expect_true(isTRUE(res_ok$installed))
    expect_equal(res_ok$backend, "ssh")
    expect_null(res_ok$reason)
  }
})

test_that("check_phantom_databases detects missing, empty, and ready directories", {
  tmp_root <- tempfile("mock_db_root_")
  dir.create(tmp_root, recursive = TRUE)
  on.exit(unlink(tmp_root, recursive = TRUE), add = TRUE)

  res_missing <- check_phantom_databases(phantom_root = tmp_root, db_dir = "workflow/databases", db_version = "v1.0.0")
  expect_false(isTRUE(res_missing$ready))
  expect_equal(res_missing$missing, c("pharokka", "phold", "phynteny"))

  # Create empty pharokka dir and populated phold/phynteny dirs
  dir.create(file.path(tmp_root, "workflow", "databases", "v1.0.0", "pharokka"), recursive = TRUE)
  for (tool in c("phold", "phynteny")) {
    d <- file.path(tmp_root, "workflow", "databases", "v1.0.0", tool)
    dir.create(d, recursive = TRUE)
    writeLines("ok", file.path(d, "marker.txt"))
  }

  res_partial <- check_phantom_databases(phantom_root = tmp_root, db_dir = "workflow/databases", db_version = "v1.0.0")
  expect_false(isTRUE(res_partial$ready))
  expect_equal(res_partial$missing, "pharokka")

  writeLines("ok", file.path(tmp_root, "workflow", "databases", "v1.0.0", "pharokka", "marker.txt"))
  res_ready <- check_phantom_databases(phantom_root = tmp_root, db_dir = "workflow/databases", db_version = "v1.0.0")
  expect_true(isTRUE(res_ready$ready))
  expect_length(res_ready$missing, 0L)
})

test_that("start_phantom_job writes database block to run_config.json and enforces local preflight", {
  tmp_fasta <- tempfile(fileext = ".fasta")
  tmp_root <- tempfile("mock_phantom_cfg_")
  tmp_out <- tempfile("mock_runs_cfg_")
  dir.create(tmp_root, recursive = TRUE)
  dir.create(tmp_out, recursive = TRUE)
  on.exit(unlink(c(tmp_fasta, tmp_root, tmp_out), recursive = TRUE), add = TRUE)
  writeLines(c(">test_phage_02", "ATGCGATCGATCGATC"), tmp_fasta)

  testthat::local_mocked_bindings(
    detect_phantom_installation = function(...) {
      list(installed = TRUE, backend = "local", executable = "echo", phantom_root = tmp_root, reason = NULL)
    },
    .package = "pharos"
  )

  expect_error(
    start_phantom_job(
      isolate_id = "test_phage_02",
      input_file_path = tmp_fasta,
      phantom_root = tmp_root,
      output_root = tmp_out,
      backend = "local"
    ),
    class = "phantom_db_missing"
  )

  custom_db_dir <- file.path(tmp_root, "custom_dbs")
  for (tool in c("pharokka", "phold", "phynteny")) {
    d <- file.path(custom_db_dir, "v2.0.0", tool)
    dir.create(d, recursive = TRUE)
    writeLines("ok", file.path(d, "db.bin"))
  }

  job <- start_phantom_job(
    isolate_id = "test_phage_02",
    input_file_path = tmp_fasta,
    phantom_root = tmp_root,
    output_root = tmp_out,
    backend = "local",
    settings_override = list(
      database = list(
        db_dir = custom_db_dir,
        db_version = "v2.0.0",
        db_base_url = "https://example.org/phantom-db"
      )
    )
  )

  cfg_json <- jsonlite::fromJSON(file.path(job$run_dir, "run_config.json"))
  expect_true(is.list(cfg_json$database))
  expect_equal(cfg_json$database$db_dir, custom_db_dir)
  expect_equal(cfg_json$database$db_version, "v2.0.0")
  expect_equal(cfg_json$database$db_base_url, "https://example.org/phantom-db")
})

test_that("poll_phantom_job, discover_pending_phantom_jobs, mark_phantom_job_ingested, and summarize_phantom_failure handle re-attached runs", {
  root_dir <- tempfile("phantom_poll_")
  run_dir <- file.path(root_dir, "Output", "ISO_POLL")
  dir.create(file.path(run_dir, "logs", "phold"), recursive = TRUE)
  on.exit(unlink(root_dir, recursive = TRUE), add = TRUE)

  # 1. Re-attached job with dead PID and manifest status = completed
  manifest_path <- file.path(run_dir, "pharos_manifest.json")
  jsonlite::write_json(list(pipeline_status = "completed"), manifest_path, auto_unbox = TRUE)
  job_meta <- list(
    job_id = "job_poll_1",
    isolate_id = "ISO_POLL",
    pid = 999999L,
    run_dir = run_dir,
    log_file = file.path(run_dir, "phantom_execution.log"),
    events_file = file.path(run_dir, "events.jsonl"),
    manifest_file = manifest_path,
    backend = "local",
    status = "running",
    ingested = FALSE
  )
  meta_path <- file.path(run_dir, "pharos_job.json")
  jsonlite::write_json(job_meta, meta_path, auto_unbox = TRUE)

  polled <- poll_phantom_job(job_meta)
  expect_equal(polled$status, "completed")

  # 2. Re-attached job without manifest & error in log -> failed + failure summary
  unlink(manifest_path)
  writeLines(c("Building DAG...", "WorkflowError: At least one job failed"), job_meta$log_file)
  writeLines(c("Line 1", "ValueError: corrupted spiece.model"), file.path(run_dir, "logs", "phold", "ISO_POLL.log"))
  polled_err <- poll_phantom_job(job_meta)
  expect_equal(polled_err$status, "failed")

  fail_info <- summarize_phantom_failure(polled_err)
  expect_true(any(grepl("ValueError: corrupted spiece.model", unlist(fail_info))))

  # 3. discover_pending_phantom_jobs + mark_phantom_job_ingested
  pending <- discover_pending_phantom_jobs(phantom_root = root_dir)
  expect_equal(length(pending), 1L)
  expect_equal(pending[[1]]$isolate_id, "ISO_POLL")

  mark_phantom_job_ingested(pending[[1]])
  pending_after <- discover_pending_phantom_jobs(phantom_root = root_dir)
  expect_equal(length(pending_after), 0L)
})
