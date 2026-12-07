# ==============================================================================
# File: R/widget-quality.R
# Purpose: Record-level Data Quality issues table widget
#
# Functions:
#   - widget_quality_record_ui()     : Single-record quality issues table UI
#   - widget_quality_record_server() : Single-record quality issues table server
#
# Dependencies: shiny, DT, internal (db_quality_get_data)
# ==============================================================================

#' Record Quality Issues Widget UI
#'
#' Renders a compact `DT` table slot displaying unresolved quality issues for a
#' single record inside a record detail page.
#'
#' @param id Character scalar. Shiny module namespace identifier.
#'
#' @return A `DT::DTOutput` UI element.
#' @seealso [widget_quality_record_server()]
#' @export
widget_quality_record_ui <- function(id) {
  ns <- shiny::NS(id)
  DT::DTOutput(ns("quality_table"))
}

#' Record Quality Issues Widget Server
#'
#' Server logic for [widget_quality_record_ui()]. Fetches unresolved issues for
#' `record_id` via [db_quality_get_data()], formats dates as `DD/MM/YYYY`, and
#' presents human-readable column headers.
#'
#' @param id Character scalar. Shiny module namespace identifier matching
#'   [widget_quality_record_ui()].
#' @param record_id Reactive expression or integer scalar identifying the
#'   record to filter by.
#'
#' @return A `shiny::moduleServer` instance.
#' @seealso [widget_quality_record_ui()], [db_quality_get_data()]
#' @export
widget_quality_record_server <- function(id, record_id) {
  shiny::moduleServer(id, function(input, output, session) {
    record_issues <- shiny::reactive({
      r_id <- if (shiny::is.reactive(record_id)) record_id() else record_id
      shiny::req(r_id)

      x <- db_quality_get_data(record = r_id)
      shiny::req(!is.null(x))

      for (col in c("date_identified", "last_reviewed")) {
        if (col %in% names(x)) {
          parsed <- tryCatch(as.Date(x[[col]]), error = function(e) NULL)
          if (!is.null(parsed)) {
            formatted <- format(parsed, "%d/%m/%Y")
            formatted[is.na(parsed)] <- ""
            x[[col]] <- formatted
          }
        }
      }

      col_labels <- c(
        quality_concern = "Quality Concern",
        description = "Steps to Fix",
        date_identified = "Date Identified",
        last_reviewed = "Last Reviewed"
      )
      matched <- names(x) %in% names(col_labels)
      names(x)[matched] <- unname(col_labels[names(x)[matched]])

      x
    })

    output$quality_table <- DT::renderDT({
      shiny::req(record_issues())

      DT::datatable(
        record_issues(),
        escape = FALSE,
        rownames = FALSE,
        options = list(
          pageLength = 5,
          dom = "t",
          autoWidth = TRUE
        )
      )
    })
  })
}
