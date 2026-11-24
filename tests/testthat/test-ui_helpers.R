test_that("ui_empty_state renders valid HTML container with standard classes", {
  res <- ui_empty_state(
    title = "No Isolates Available",
    description = "Please upload a FASTA file or import an existing PHANTOM directory.",
    icon_name = "database"
  )

  html_str <- as.character(res)
  expect_true(grepl("empty-state-box", html_str))
  expect_true(grepl("empty-state-title", html_str))
  expect_true(grepl("No Isolates Available", html_str))
  expect_true(grepl("empty-state-desc", html_str))
  expect_true(grepl("Please upload a FASTA file", html_str))
  expect_true(grepl("empty-state-icon", html_str))
  expect_true(grepl("role=\"status\"", html_str))
})

test_that("ui_empty_state supports optional action button and handles null icon", {
  btn <- shiny::actionButton("btn_retry", "Retry Query", class = "btn-primary")
  res <- ui_empty_state(
    title = "Empty Result",
    description = "Try modifying your filter parameters.",
    icon_name = NULL,
    action_button = btn
  )

  html_str <- as.character(res)
  expect_true(grepl("empty-state-action", html_str))
  expect_true(grepl("btn_retry", html_str))
  expect_false(grepl("empty-state-icon", html_str))
})

test_that("ui_dismissible_alert renders semantic variants with dismiss button", {
  types <- c("danger", "warning", "success", "info")

  for (tp in types) {
    alert <- ui_dismissible_alert(
      message = paste("This is a", tp, "notification"),
      type = tp,
      id = paste0("alert_", tp)
    )

    html_str <- as.character(alert)
    expect_true(grepl(paste0("alert-", tp), html_str))
    expect_true(grepl("alert-dismissible", html_str))
    expect_true(grepl("btn-close", html_str))
    expect_true(grepl("data-bs-dismiss=\"alert\"", html_str))
    expect_true(grepl("role=\"alert\"", html_str))
    expect_true(grepl(paste0("id=\"alert_", tp, "\""), html_str))
    expect_true(grepl(paste("This is a", tp, "notification"), html_str))
  }
})

test_that("ui_dismissible_alert rejects invalid types", {
  expect_error(ui_dismissible_alert("Invalid test", type = "unsupported_type"))
})
