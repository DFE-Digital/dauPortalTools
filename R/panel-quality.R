# ==============================================================================
# File: R/panel-quality.R
# Purpose: Reusable Shiny module panel for the Global Quality Issues Dashboard
#
# Functions:
#   - panel_quality_ui()     : Global quality issues dashboard panel UI
#   - panel_quality_server() : Global quality issues dashboard panel server
#
# Dependencies: shiny, DT, internal (db_quality_get_dashboard_records, wnp_wn_url, scp_sc_url)
# ==============================================================================

#' Global Quality Issues Panel UI
#'
#' Renders the Global Quality Issues Dashboard with Region and RCS status
#' filters and a DataTables output region. Designed to slot into a User Menu
#' or parent tabset.
#'
#' @param id Character scalar. Shiny module namespace identifier.
#'
#' @return A `shiny::tagList` containing the quality dashboard panel UI.
#' @seealso [panel_quality_server()]
#' @export
#' @examples
#' \dontrun{
#' dauPortalTools::panel_quality_ui(id = "quality_dashboard")
#' }
panel_quality_ui <- function(id) {
  ns <- shiny::NS(id)

  shiny::tagList(
    shiny::h3("Global Quality Issues Dashboard"),
    shiny::p(
      class = "govuk-body",
      "Monitor and resolve open quality data issues across all active application records."
    ),
    shiny::fluidRow(
      shiny::column(
        width = 4,
        shiny::selectInput(
          ns("region_filter"),
          "Filter by Region:",
          choices = c(
            "All",
            "East Midlands",
            "East of England",
            "London",
            "North East",
            "North West",
            "South East",
            "South West",
            "West Midlands",
            "Yorkshire and the Humber"
          ),
          selected = "All",
          width = "100%"
        )
      ),
      shiny::column(
        width = 4,
        shiny::selectInput(
          ns("with_rcs_filter"),
          "Filter by RCS Status:",
          choices = c("All", "With RCS" = 1, "Without RCS" = 0),
          selected = "All",
          width = "100%"
        )
      )
    ),
    shiny::br(),
    shiny::div(
      role = "region",
      `aria-label` = "Active Quality Issues Data Table",
      DT::DTOutput(ns("filtered_table"))
    )
  )
}

#' Global Quality Issues Panel Server
#'
#' Server logic for [panel_quality_ui()]. Loads active issues via
#' [db_quality_get_dashboard_records()], applies in-memory Region/RCS filters,
#' and builds cross-portal deep links with copy-to-clipboard buttons.
#'
#' @param id Character scalar. Shiny module namespace identifier matching
#'   [panel_quality_ui()].
#' @param app_id Optional integer scalar. Application ID scope passed to
#'   [db_quality_get_dashboard_records()]. Defaults to `NULL` (all apps).
#'
#' @return A `shiny::moduleServer` instance.
#' @seealso [panel_quality_ui()], [db_quality_get_dashboard_records()]
#' @export
#' @examples
#' \dontrun{
#' dauPortalTools::panel_quality_server(id = "quality_dashboard")
#' }
panel_quality_server <- function(id, app_id = NULL) {
  shiny::moduleServer(id, function(input, output, session) {
    df <- shiny::reactiveVal(NULL)

    shiny::observeEvent(
      TRUE,
      {
        issues_df <- db_quality_get_dashboard_records(app_id = app_id)
        df(issues_df %||% data.frame())
      },
      once = TRUE
    )

    filtered <- shiny::reactive({
      shiny::req(df())
      x <- df()

      if (
        !is.null(input$region_filter) &&
          input$region_filter != "All" &&
          "region" %in% names(x)
      ) {
        x <- x[x$region == input$region_filter, , drop = FALSE]
      }

      if (
        !is.null(input$with_rcs_filter) &&
          input$with_rcs_filter != "All" &&
          "with_rcs" %in% names(x)
      ) {
        x <- x[x$with_rcs == as.numeric(input$with_rcs_filter), , drop = FALSE]
      }

      shiny::req(nrow(x) > 0L)

      links <- vapply(
        seq_len(nrow(x)),
        function(i) {
          row_app <- x$app_id[i]
          row_rec <- x$record_id[i]

          if (is.na(row_app) || is.na(row_rec)) {
            return("#")
          }
          if (row_app == 1) {
            return(wnp_wn_url(row_rec) %||% "#")
          }
          if (row_app == 3) {
            return(scp_sc_url(row_rec) %||% "#")
          }
          "#"
        },
        character(1)
      )

      x$Actions <- sprintf(
        "<div class='govuk-button-group' style='margin:0; display:flex; gap:12px; align-items:center;'>
           <a href='%s' class='govuk-link' style='font-weight:700; white-space:nowrap;'>View Record</a>
           <button type='button' class='govuk-button govuk-button--secondary dt-copy-btn' data-copy-text='%s' style='margin:0; padding:4px 8px; font-size:13px; white-space:nowrap;'>Copy Link</button>
         </div>",
        links,
        links
      )

      data.frame(
        `URN` = x$urn,
        `Region` = x$region,
        `Quality Issue` = x$quality_issue,
        `Actions / Sharing` = x$Actions,
        check.names = FALSE,
        stringsAsFactors = FALSE
      )
    })

    output$filtered_table <- DT::renderDT({
      shiny::req(filtered())

      DT::datatable(
        filtered(),
        escape = FALSE,
        rownames = FALSE,
        options = list(
          pageLength = 15,
          autoWidth = TRUE,
          columnDefs = list(
            list(className = "dt-left", targets = "_all"),
            list(width = "240px", targets = 3)
          )
        ),
        callback = DT::JS(
          "table.on('click', '.dt-copy-btn', function(e) {
             e.preventDefault();
             e.stopPropagation();
             var text = $(this).attr('data-copy-text');
             var $btn = $(this);

             if (text && text !== '#') {
               navigator.clipboard.writeText(text).then(function() {
                 var originalText = $btn.text();
                 $btn.text('Copied!').css('background-color', '#00703c').css('color', '#ffffff');
                 setTimeout(function() {
                   $btn.text(originalText).css('background-color', '').css('color', '');
                 }, 1500);
               });
             }
           });"
        )
      )
    })
  })
}
