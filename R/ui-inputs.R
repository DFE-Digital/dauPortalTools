# ==============================================================================
# File: R/ui-inputs.R
# Purpose: Reusable GOV.UK-styled Shiny input and download controls
#
# Functions:
#   - ui_inputs_date()         : GOV.UK split DD / MMM / YYYY date input
#   - ui_inputs_download_csv() : Self-wiring CSV download button with telemetry
#
# Dependencies: shiny, stats, utils, internal (to_date, db_analytics_record_download)
# ==============================================================================

#' GOV.UK Style Split Date Input (DD / MMM / YYYY)
#'
#' Renders three inline `<select>` controls for day, short month name, and year,
#' pre-populated from `value` via [to_date()]. Pair with [input_to_date()] on
#' the server.
#'
#' @param field Character scalar. Base Shiny input ID (creates `<field>_day`,
#'   `<field>_month`, and `<field>_year`).
#' @param label Character scalar. Field label text.
#' @param value A `Date` or value coercible by [to_date()]. Defaults to `NA`.
#'
#' @return A `shiny::div` UI element.
#' @seealso [input_to_date()], [to_date()]
#' @export
ui_inputs_date <- function(field, label, value = NA) {
  d <- to_date(value)

  day <- if (!is.na(d)) format(d, "%d") else ""
  month <- if (!is.na(d)) format(d, "%b") else ""
  year <- if (!is.na(d)) format(d, "%Y") else ""

  day_choices <- c(
    "DD" = "",
    stats::setNames(sprintf("%02d", 1:31), sprintf("%02d", 1:31))
  )
  month_choices <- c("MMM" = "", stats::setNames(month.abb, month.abb))
  year_choices <- c(
    "YYYY" = "",
    stats::setNames(as.character(2020:2040), 2020:2040)
  )

  shiny::div(
    class = "govuk-form-group",
    style = "margin-bottom: 15px;",
    shiny::tags$label(
      class = "govuk-label",
      style = "font-weight: bold; font-size: 0.9em; margin-bottom: 2px;",
      label
    ),
    shiny::div(
      style = "display: flex; align-items: center; height: 28px;",
      shiny::div(
        style = "border: 1px solid #b1b4b6; border-right: none; border-radius: 4px 0 0 4px; overflow: hidden; height: 100%;",
        shiny::selectInput(
          paste0(field, "_day"),
          NULL,
          choices = day_choices,
          selected = day,
          width = "55px",
          selectize = FALSE
        )
      ),
      shiny::div(
        style = "border: 1px solid #b1b4b6; border-right: none; overflow: hidden; height: 100%;",
        shiny::selectInput(
          paste0(field, "_month"),
          NULL,
          choices = month_choices,
          selected = month,
          width = "70px",
          selectize = FALSE
        )
      ),
      shiny::div(
        style = "border: 1px solid #b1b4b6; border-radius: 0 4px 4px 0; overflow: hidden; height: 100%;",
        shiny::selectInput(
          paste0(field, "_year"),
          NULL,
          choices = year_choices,
          selected = year,
          width = "80px",
          selectize = FALSE
        )
      )
    ),
    shiny::tags$style(shiny::HTML(
      "
      .govuk-form-group select {
        border: none !important;
        outline: none !important;
        height: 100% !important;
        padding: 2px 4px !important;
        font-size: 0.85em !important;
        background: transparent;
        appearance: none;
        -webkit-appearance: none;
        background-image: url('data:image/svg+xml;charset=US-ASCII,%3Csvg%20xmlns%3D%22http%3A%2F%2Fwww.w3.org%2F2000%2Fsvg%22%20width%3D%22292.4%22%20height%3D%22292.4%22%3E%3Cpath%20fill%3D%22%23000000%22%20d%3D%22M287%2069.4a17.6%2017.6%200%200%200-13-5.4H18.4c-5%200-9.3%201.8-12.9%205.4A17.6%2017.6%200%200%200%200%2082.2c0%205%201.8%209.3%205.4%2012.9l128%20127.9c3.6%203.6%207.8%205.4%2012.8%205.4s9.2-1.8%2012.8-5.4L287%2095c3.5-3.5%205.4-7.8%205.4-12.8%200-5-1.9-9.2-5.5-12.8z%22%2F%3E%3C%2Fxml%3E');
        background-repeat: no-repeat;
        background-position: right 0.4rem top 50%;
        background-size: 0.55rem auto;
        padding-right: 1.2rem !important;
      }
      "
    ))
  )
}

#' Create a Shiny CSV Download Button with Handler
#'
#' Generates a GOV.UK-styled download button and registers an associated
#' `shiny::downloadHandler()` in the active session, recording download
#' telemetry via [db_analytics_record_download()].
#'
#' @param df A `data.frame`, or a reactive expression/function returning a `data.frame`.
#' @param file_label1 Character scalar. Primary label used in the CSV filename.
#' @param file_label2 Optional character scalar. Secondary label appended to the filename.
#'
#' @return A `shiny::downloadButton` UI element.
#' @seealso [shiny::downloadHandler()], [db_analytics_record_download()]
#' @export
#' @examples
#' \dontrun{
#' ui_inputs_download_csv(df = my_data, file_label1 = "quality_data")
#' }
ui_inputs_download_csv <- function(
  df,
  file_label1,
  file_label2 = NULL
) {
  safe_label <- function(x) {
    if (is.null(x)) {
      return("")
    }
    x <- gsub("[^A-Za-z0-9]+", "_", x)
    x <- gsub("_+", "_", x)
    x <- tolower(x)
    trimws(x, which = "both", whitespace = "_")
  }

  infer_page_name <- function(session) {
    if (!is.null(session$input$`router$page`)) {
      return(session$input$`router$page`)
    }
    if (!is.null(session$input$tabs)) {
      return(session$input$tabs)
    }
    if (!is.null(session$input$tab)) {
      return(session$input$tab)
    }
    if (!is.null(session$userData$page_name)) {
      return(session$userData$page_name)
    }
    "Unknown Page"
  }

  build_filename <- function() {
    paste0(
      safe_label(file_label1),
      if (!is.null(file_label2)) paste0("_", safe_label(file_label2)),
      "_",
      format(Sys.Date(), "%Y%m%d"),
      ".csv"
    )
  }

  rand_id <- paste0(sample(c(letters, 0:9), 12L, replace = TRUE), collapse = "")
  dl_id <- paste0("auto_dl_", rand_id)

  session <- shiny::getDefaultReactiveDomain()

  if (!is.null(session)) {
    session$onFlushed(
      function() {
        session$output[[dl_id]] <- shiny::downloadHandler(
          filename = build_filename,
          content = function(file) {
            data_to_write <- shiny::isolate(
              if (shiny::is.reactive(df) || is.function(df)) df() else df
            )

            filename_final <- build_filename()

            page_name_auto <- try(infer_page_name(session), silent = TRUE)
            if (
              inherits(page_name_auto, "try-error") || is.null(page_name_auto)
            ) {
              page_name_auto <- "Unknown Page"
            }

            shiny::withProgress(
              message = "Preparing your download...",
              value = 0,
              {
                utils::write.csv(
                  data_to_write,
                  file,
                  row.names = FALSE,
                  na = ""
                )
                shiny::incProgress(1)
              }
            )

            db_analytics_record_download(
              page_name = page_name_auto,
              file_name = filename_final,
              user = session$user %||% "Guest"
            )
          },
          contentType = "text/csv"
        )
      },
      once = TRUE
    )
  }

  shiny::downloadButton(
    outputId = dl_id,
    label = "Download CSV",
    class = "govuk-button govuk-button--secondary"
  )
}
