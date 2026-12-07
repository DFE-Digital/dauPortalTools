# ==============================================================================
# File: R/ui-sc_bi.R
# Purpose: App-level Significant Change KPI summary cards
#
# Functions:
#   - ui_sc_summary() : 3-card Significant Change summary panel
#
# Dependencies: bslib, DBI, glue, shiny, shinyGovstyle, internal (sql_manager, utils_*, log_event)
# ==============================================================================

#' Render Significant Change Summary Panel
#'
#' Generates a 3-card GOV.UK-styled overview displaying live significant change
#' cases (`all_actions_completed <> 1`), records updated in the last 30 days,
#' and open quality issues (`quality_status = 0`).
#'
#' @param user Optional filter restricting results to cases owned by a user
#'   (integer `user_id` preferred, or legacy character username). Defaults to `NULL`.
#' @param app_id Integer scalar. Target application ID scope. Defaults to
#'   [utils_get_app_id()].
#' @param conn_name Character scalar. Database configuration alias passed to
#'   [sql_manager()]. Defaults to `"dit"`.
#'
#' @return A Shiny UI object containing 3 summary cards.
#' @export
#' @examples
#' \dontrun{
#' ui_sc_summary()
#' ui_sc_summary(user = 42L)
#' }
ui_sc_summary <- function(
  user = NULL,
  app_id = utils_get_app_id(),
  conn_name = "dit"
) {
  start_time <- Sys.time()
  log_event("Starting ui_sc_summary", debug = TRUE)
  on.exit(
    log_event(glue::glue(
      "Finished ui_sc_summary in {round(difftime(Sys.time(), start_time, units = 'secs'), 2)} seconds"
    )),
    add = TRUE
  )

  aid <- as.integer(app_id)
  schema_01a <- utils_resolve_schema("db_schema_01a")
  schema_01sc <- utils_resolve_schema("db_schema_01sc")

  summary_data <- tryCatch(
    {
      conn <- sql_manager(conn_name)
      on.exit(try(DBI::dbDisconnect(conn), silent = TRUE), add = TRUE)

      user_query <- if (!is.null(user)) {
        uid <- suppressWarnings(as.integer(user))
        if (!is.na(uid)) {
          glue::glue_sql(
            " AND (t.[delivery_lead_user_id] = {uid} OR t.[rsc_contact_user_id] = {uid})",
            .con = conn
          )
        } else {
          user_str <- as.character(user)
          glue::glue_sql(
            " AND (t.[delivery_lead] = {user_str} OR t.[RSCContact] = {user_str})",
            .con = conn
          )
        }
      } else {
        DBI::SQL("")
      }

      sql_command <- glue::glue_sql(
        "
        SELECT
          (SELECT COUNT(t.[sig_change_id])
           FROM {`schema_01sc`}.[tracker] t
           WHERE t.[all_actions_completed] <> 1 {user_query}) AS [total_live_records],
          (SELECT COUNT(t.[sig_change_id])
           FROM {`schema_01sc`}.[tracker] t
           WHERE t.[date_edited] >= DATEADD(DAY, -30, GETDATE()) {user_query}) AS [updated_records],
          (SELECT COUNT(l.[quality_id])
           FROM {`schema_01a`}.[quality_list] l
           INNER JOIN {`schema_01sc`}.[tracker] t
             ON l.[record_id] = t.[sig_change_id]
           WHERE l.[app_id] = {aid}
             AND l.[quality_status] = 0 {user_query}) AS [quality_issues];
        ",
        .con = conn
      )

      utils_db_get_query(conn, sql_command)
    },
    error = function(e) {
      log_event(paste0("ui_sc_summary failed: ", e$message), type = 2)
      data.frame(
        total_live_records = NA_integer_,
        updated_records = NA_integer_,
        quality_issues = NA_integer_
      )
    }
  )

  total_live <- suppressWarnings(as.integer(summary_data$total_live_records[1]))
  updated_30d <- suppressWarnings(as.integer(summary_data$updated_records[1]))
  qual_issues <- suppressWarnings(as.integer(summary_data$quality_issues[1]))

  fmt <- function(x) {
    ifelse(
      is.na(x),
      "\u2014",
      prettyNum(x, big.mark = ",", preserve.width = "none")
    )
  }

  shinyGovstyle::gov_main_layout(
    bslib::layout_column_wrap(
      width = 1 / 3,
      bslib::card(
        bslib::card_header("Total Live Records"),
        shiny::tags$h2(fmt(total_live), class = "govuk-heading-m")
      ),
      bslib::card(
        bslib::card_header("Updates This Month"),
        shiny::tags$h2(fmt(updated_30d), class = "govuk-heading-m")
      ),
      bslib::card(
        bslib::card_header("Quality Issues"),
        shiny::tags$h2(fmt(qual_issues), class = "govuk-heading-m")
      )
    )
  )
}
