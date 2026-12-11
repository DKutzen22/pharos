testthat::test_that("run_pharos_app exposes expected defaults for port and auto_shutdown", {
  fmls <- formals(run_pharos_app)
  testthat::expect_true(all(c("db_path", "host", "port", "launch.browser", "auto_shutdown") %in% names(fmls)))
  testthat::expect_equal(fmls$host, "127.0.0.1")
  testthat::expect_equal(fmls$port, 3838)
  testthat::expect_false(isTRUE(fmls$auto_shutdown))
})

testthat::test_that("run_pharos_app sets and restores pharos_auto_shutdown shinyOption", {
  testthat::skip_if_not_installed("shiny")
  testthat::skip_if_not_installed("httr")

  old_opt <- shiny::getShinyOption("pharos_auto_shutdown")
  on.exit(shiny::shinyOptions(pharos_auto_shutdown = old_opt), add = TRUE)
  shiny::shinyOptions(pharos_auto_shutdown = "sentinel")

  observed_opt <- NULL
  testthat::local_mocked_bindings(
    runApp = function(appDir, host, port, launch.browser) {
      observed_opt <<- shiny::getShinyOption("pharos_auto_shutdown")
      invisible(list(host = host, port = port, launch.browser = launch.browser))
    },
    .package = "shiny"
  )
  testthat::local_mocked_bindings(
    GET = function(...) stop("not running"),
    .package = "httr"
  )

  res <- run_pharos_app(port = 4123L, launch.browser = FALSE, auto_shutdown = TRUE)
  testthat::expect_true(isTRUE(observed_opt))
  testthat::expect_equal(res$port, 4123L)
  testthat::expect_identical(shiny::getShinyOption("pharos_auto_shutdown"), "sentinel")
})
