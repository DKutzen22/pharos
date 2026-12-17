test_that("read_phantom_config returns valid default settings structure", {
  tmp_empty <- tempfile(fileext = ".yaml")
  on.exit(unlink(tmp_empty), add = TRUE)
  writeLines("# empty config", tmp_empty)
  cfg <- read_phantom_config(config_path = tmp_empty)
  expect_true(is.list(cfg))
  expect_true(!is.null(cfg$settings))
  expect_true(!is.null(cfg$settings$pharokka))
  expect_true(!is.null(cfg$settings$phold))
  expect_true(!is.null(cfg$settings$phynteny))
  expect_true(!is.null(cfg$settings$qc_safety))

  # Test default biological values
  expect_equal(cfg$settings$pharokka$gene_predictor, "phanotate")
  expect_equal(cfg$settings$pharokka$genetic_code, 11)
  expect_equal(cfg$settings$phold$evalue, 0.001)
  expect_equal(cfg$settings$phynteny$confidence_threshold, 0.50)
})

test_that("write_phantom_config_settings persists updated settings to yaml", {
  tmp_yaml <- tempfile(fileext = ".yaml")
  on.exit(unlink(tmp_yaml), add = TRUE)

  defaults <- get_default_phantom_settings()
  updated_settings <- defaults$settings
  updated_settings$pharokka$gene_predictor <- "prodigal"
  updated_settings$pharokka$evalue <- 1e-08
  updated_settings$phold$evalue <- 1e-06
  updated_settings$phynteny$confidence_threshold <- 0.45

  write_phantom_config_settings(updated_settings, config_path = tmp_yaml)
  expect_true(file.exists(tmp_yaml))

  # Read back
  read_back <- read_phantom_config(config_path = tmp_yaml)
  expect_equal(read_back$settings$pharokka$gene_predictor, "prodigal")
  expect_equal(read_back$settings$pharokka$evalue, 1e-08)
  expect_equal(read_back$settings$phold$evalue, 1e-06)
  expect_equal(read_back$settings$phynteny$confidence_threshold, 0.45)
})
