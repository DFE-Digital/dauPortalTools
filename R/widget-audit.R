# ==============================================================================
# File: R/widget-audit.R
# Purpose: Record-level audit metadata banner and user display badge widgets
#
# Functions:
#   - widget_audit_banner()     : GOV.UK inset banner for Created / Last Edited audit info
#   - widget_audit_user_badge() : Resolve a user ID or email into a styled display badge
#
# Dependencies: htmltools, internal (db_users_get_by_id)
# ==============================================================================

#' Render Record Audit Metadata Banner
#'
#' Formats creation and modification audit fields into a standard GOV.UK-styled
#' inset metadata panel for record detail views.
#'
#' @param cuid Optional integer or character scalar. Creator `user_id` or email.
#' @param cdate Optional `Date`, `POSIXct`, or character scalar. Creation timestamp.
#' @param euid Optional integer or character scalar. Last editor `user_id` or email.
#' @param edate Optional `Date`, `POSIXct`, or character scalar. Last edit timestamp.
#' @param session Optional Shiny session object.
#'
#' @return An `htmltools::tags$div` element.
#' @seealso [widget_audit_user_badge()]
#' @export
widget_audit_banner <- function(
  cuid = NULL,
  cdate = NULL,
  euid = NULL,
  edate = NULL,
  session = NULL
) {
  format_dt <- function(dt) {
    if (
      is.null(dt) ||
        length(dt) == 0L ||
        is.na(dt[1]) ||
        identical(trimws(as.character(dt[1])), "")
    ) {
      return("N/A")
    }
    parsed <- suppressWarnings(as.POSIXct(dt[1]))
    if (is.na(parsed)) {
      return(as.character(dt[1]))
    }
    format(parsed, "%d %b %Y, %H:%M")
  }

  htmltools::tags$div(
    class = "govuk-inset-text audit-metadata-banner",
    style = paste(
      "margin-top: 10px;",
      "margin-bottom: 15px;",
      "padding: 10px 15px;",
      "border-left: 5px solid #1d70b8;",
      "background-color: #f8f9fa;",
      "font-size: 0.95rem;",
      "color: #0b0c0c;"
    ),
    htmltools::tags$table(
      style = "width: 100%; border-collapse: collapse;",
      htmltools::tags$tr(
        htmltools::tags$td(
          style = "width: 50%; vertical-align: top; padding-right: 10px;",
          htmltools::tags$strong("Created by: "),
          widget_audit_user_badge(cuid, session = session),
          htmltools::tags$br(),
          htmltools::tags$span(
            style = "color: #505a5f; font-size: 0.85rem;",
            htmltools::tags$strong("Created on: "),
            format_dt(cdate)
          )
        ),
        htmltools::tags$td(
          style = "width: 50%; vertical-align: top; padding-left: 10px; border-left: 1px solid #bfc1c3;",
          htmltools::tags$strong("Last edited by: "),
          widget_audit_user_badge(euid, session = session),
          htmltools::tags$br(),
          htmltools::tags$span(
            style = "color: #505a5f; font-size: 0.85rem;",
            htmltools::tags$strong("Last edited on: "),
            format_dt(edate)
          )
        )
      )
    )
  )
}

#' Resolve Audit User Display Badge
#'
#' Resolves a canonical integer `user_id` via [db_users_get_by_id()] (prioritising
#' email over username) or displays a supplied email string directly.
#'
#' @param user_id Integer or character scalar. Canonical `user_id` or email address.
#' @param session Optional Shiny session object.
#'
#' @return An `htmltools::tags$span` element.
#' @seealso [widget_audit_banner()], [db_users_get_by_id()]
#' @export
widget_audit_user_badge <- function(user_id, session = NULL) {
  if (
    is.null(user_id) ||
      length(user_id) == 0L ||
      is.na(user_id[1]) ||
      identical(trimws(as.character(user_id[1])), "")
  ) {
    return(htmltools::tags$span(class = "audit-user-empty", "N/A"))
  }

  raw_id <- user_id[1]

  if (is.character(raw_id) && grepl("@", raw_id, fixed = TRUE)) {
    display_name <- trimws(raw_id)
    uid <- NA_integer_
  } else {
    uid <- suppressWarnings(as.integer(raw_id))
    display_name <- paste0("User #", raw_id)

    if (!is.na(uid) && uid > 0L) {
      res <- tryCatch(
        db_users_get_by_id(uid),
        error = function(e) NULL
      )

      if (!is.null(res) && nrow(res) > 0L) {
        if (
          !is.null(res$email) &&
            !is.na(res$email[1]) &&
            nzchar(trimws(res$email[1]))
        ) {
          display_name <- trimws(res$email[1])
        } else if (
          !is.null(res$username) &&
            !is.na(res$username[1]) &&
            nzchar(trimws(res$username[1]))
        ) {
          display_name <- trimws(res$username[1])
        }
      }
    }
  }

  htmltools::tags$span(
    class = "audit-user-badge",
    `data-user-id` = if (!is.na(uid)) uid else NULL,
    style = "font-weight: 500; color: inherit;",
    display_name
  )
}
