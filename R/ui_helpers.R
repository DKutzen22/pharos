#' Standardized UI Component Helpers for Pharos
#'
#' @description
#' Provides reusable, accessible UI component helpers adhering to `DESIGN.md`.
#' Includes empty state cards with dashed borders and dismissible semantic alerts.
#'
#' @name ui_helpers
NULL

#' Centered Empty State Card
#'
#' @description
#' Renders a centered empty state presentation card styled with dashed borders,
#' muted typography, and an optional action button.
#'
#' @param title Heading string summarizing the empty state.
#' @param description Explanatory text giving guidance to the user.
#' @param icon_name Name of the icon or NULL (default: "database").
#' @param action_button Optional Shiny actionButton or tag to trigger recovery action.
#' @return A `shiny.tag` HTML card element.
#' @export
ui_empty_state <- function(title, description, icon_name = "database", action_button = NULL) {
  icon_tag <- if (!is.null(icon_name) && nzchar(icon_name)) {
    shiny::div(
      class = "empty-state-icon",
      aria_hidden = "true",
      shiny::icon(icon_name)
    )
  } else {
    NULL
  }

  shiny::div(
    class = "empty-state-box",
    role = "status",
    icon_tag,
    shiny::tags$h5(class = "empty-state-title", title),
    shiny::tags$p(class = "empty-state-desc", description),
    if (!is.null(action_button)) {
      shiny::div(class = "empty-state-action mt-2", action_button)
    }
  )
}

#' Dismissible Semantic Alert Banner
#'
#' @description
#' Renders a Bootstrap 5 dismissible alert banner with semantic styling matching
#' `DESIGN.md` design tokens (danger, warning, success, info).
#'
#' @param message Text or HTML content of the alert.
#' @param type Semantic role: "danger", "warning", "success", or "info".
#' @param id Optional HTML element ID for the alert container.
#' @return A `shiny.tag` HTML div element.
#' @export
ui_dismissible_alert <- function(message, type = c("danger", "warning", "success", "info"), id = NULL) {
  type <- match.arg(type)

  icon_name <- switch(type,
    "danger" = "exclamation-triangle",
    "warning" = "exclamation-circle",
    "success" = "check-circle",
    "info" = "info-circle"
  )

  alert_attribs <- list(
    class = paste0("alert alert-", type, " alert-dismissible fade show d-flex align-items-center gap-2"),
    role = "alert"
  )

  if (!is.null(id) && nzchar(id)) {
    alert_attribs$id <- id
  }

  do.call(
    shiny::tags$div,
    c(
      alert_attribs,
      list(
        shiny::span(class = "alert-icon", shiny::icon(icon_name), aria_hidden = "true"),
        shiny::div(class = "alert-content flex-grow-1", message),
        shiny::tags$button(
          type = "button",
          class = "btn-close ms-auto",
          `data-bs-dismiss` = "alert",
          `aria-label` = "Close"
        )
      )
    )
  )
}
