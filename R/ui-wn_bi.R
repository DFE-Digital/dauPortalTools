# ==============================================================================
# File: R/ui-wn_bi.R
# Purpose: App-level Warning Notice summary cards and status/type chart views
#
# Functions:
#   - ui_wn_summary()            : 3-card Warning Notice KPI summary
#   - ui_wn_status_type_charts() : Tabbed status/type charts, tables & CSV export
#
# Dependencies: bslib, DBI, dplyr, DT, forcats, ggplot2, glue, htmltools,
#               plotly, shiny, shinyGovstyle, stringr, utils,
#               internal (sql_manager, utils_*, ui_chrome_link, log_event)
# ==============================================================================

#' Render Warning Notice Summary Panel
#'
#' Generates a 3-card GOV.UK-styled summary displaying total live warning
#' notices (excluding status 7), records updated in the last 30 days, and open
#' quality issues.
#'
#' @param region Optional character scalar. Restricts counts to a single region.
#'   Defaults to `NULL` (all regions).
#' @param conn_name Character scalar. Database configuration alias passed to
#'   [sql_manager()]. Defaults to `"dit"`.
#'
#' @return A Shiny UI object containing 3 summary metric cards.
#' @seealso [ui_wn_status_type_charts()]
#' @export
#' @examples
#' \dontrun{
#' ui_wn_summary()
#' ui_wn_summary(region = "North West")
#' }
ui_wn_summary <- function(region = NULL, conn_name = "dit") {
  start_time <- Sys.time()
  log_event(
    glue::glue("Starting ui_wn_summary with region: {region %||% 'ALL'}"),
    debug = TRUE
  )
  on.exit(
    log_event(glue::glue(
      "Finished ui_wn_summary in {round(difftime(Sys.time(), start_time, units = 'secs'), 2)} seconds"
    )),
    add = TRUE
  )

  schema_01a <- utils_resolve_schema("db_schema_01a")

  summary_data <- tryCatch(
    {
      conn <- sql_manager(conn_name)
      on.exit(try(DBI::dbDisconnect(conn), silent = TRUE), add = TRUE)

      school_region <- if (!is.null(region)) {
        glue::glue_sql(" AND [school_region] = {region}", .con = conn)
      } else {
        DBI::SQL("")
      }
      region_filter <- if (!is.null(region)) {
        glue::glue_sql(" AND [region] = {region}", .con = conn)
      } else {
        DBI::SQL("")
      }

      sql_command <- glue::glue_sql(
        "
        SELECT
          (SELECT COUNT([twn_id])
           FROM {`schema_01a`}.[twn_all_notices]
           WHERE [twn_status_id] <> 7{school_region}) AS [total_live_records],
          (SELECT COUNT(t.[twn_date_id])
           FROM {`schema_01a`}.[twn_date_tracking] t
           LEFT JOIN {`schema_01a`}.[twn_all_notices] a ON t.[twn_id] = a.[twn_id]
           WHERE t.[updated_on] >= DATEADD(DAY, -30, GETDATE()){school_region}) AS [updated_records],
          (SELECT COUNT([quality_id])
           FROM {`schema_01a`}.[quality_list] l
           WHERE l.[app_id] > 0 AND l.[app_id] < 3 AND [quality_status] = 0{region_filter}) AS [quality_issues];
        ",
        .con = conn
      )

      utils_db_get_query(conn, sql_command)
    },
    error = function(e) {
      log_event(paste0("ui_wn_summary failed: ", e$message), type = 2)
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

#' Render Warning Notice Status and Type Charts
#'
#' Generates a tabbed GOV.UK-styled view showing interactive Plotly bar charts,
#' summary tables, underlying records, and CSV export for Warning Notices
#' (excluding status 7).
#'
#' @param region Optional character scalar. Restricts charts and tables to a
#'   single school region. Defaults to `NULL` (all regions, stacked).
#' @param conn_name Character scalar. Database configuration alias passed to
#'   [sql_manager()]. Defaults to `"dit"`.
#'
#' @return A Shiny UI object containing the tabbed charts and tables.
#' @seealso [ui_wn_summary()], [plotly::ggplotly()], [DT::datatable()]
#' @export
#' @examples
#' \dontrun{
#' ui_wn_status_type_charts()
#' ui_wn_status_type_charts(region = "North West")
#' }
ui_wn_status_type_charts <- function(region = NULL, conn_name = "dit") {
  start_time <- Sys.time()
  log_event(
    glue::glue(
      "Starting ui_wn_status_type_charts with region: {region %||% 'ALL'}"
    ),
    debug = TRUE
  )
  on.exit(
    log_event(glue::glue(
      "Finished ui_wn_status_type_charts in {round(difftime(Sys.time(), start_time, units = 'secs'), 2)} seconds"
    )),
    add = TRUE
  )

  schema_01a <- utils_resolve_schema("db_schema_01a")

  df <- tryCatch(
    {
      conn <- sql_manager(conn_name)
      on.exit(try(DBI::dbDisconnect(conn), silent = TRUE), add = TRUE)

      region_where <- if (!is.null(region)) {
        glue::glue_sql(" AND a.[school_region] = {region}", .con = conn)
      } else {
        DBI::SQL("")
      }

      sql_cmd <- glue::glue_sql(
        "
        SELECT
          a.[twn_id],
          a.[school_name],
          a.[school_region],
          a.[created_on],
          a.[updated_on],
          s.[twn_status_id],
          s.[twn_status_name],
          t.[twn_type_id],
          t.[twn_type_name]
        FROM {`schema_01a`}.[twn_all_notices] a
        LEFT JOIN {`schema_01a`}.[twn_type_config] t
          ON a.[type_of_notice_id] = t.[twn_type_id]
        LEFT JOIN {`schema_01a`}.[twn_status_config] s
          ON a.[twn_status_id] = s.[twn_status_id]
        WHERE a.[twn_status_id] <> 7
          {region_where};
        ",
        .con = conn
      )

      utils_db_get_query(conn, sql_cmd)
    },
    error = function(e) {
      log_event(
        paste0("ui_wn_status_type_charts failed: ", e$message),
        type = 2
      )
      NULL
    }
  )

  if (is.null(df) || nrow(df) == 0L) {
    heading <- if (is.null(region)) {
      "Warning Notice status & type"
    } else {
      glue::glue("Warning Notice status & type \u2014 {region}")
    }
    return(shinyGovstyle::gov_main_layout(
      size = "two-thirds",
      shinyGovstyle::heading_text(heading, size = "l"),
      shinyGovstyle::label_hint("wn_st_hint", "No data available to plot.")
    ))
  }

  df <- df |>
    dplyr::mutate(
      twn_status_name = dplyr::case_when(
        twn_status_name %in% c("Created", "Created 2RI case") ~
          "On portal \u2013 pending regional update",
        TRUE ~ twn_status_name
      ),
      school_region = dplyr::coalesce(school_region, "(Unknown)"),
      twn_status_name = dplyr::coalesce(twn_status_name, "(Unknown)"),
      twn_type_name = dplyr::coalesce(twn_type_name, "(Unknown)")
    )

  records_df <- df |>
    dplyr::transmute(
      twn_id,
      school_name,
      school_region,
      status = twn_status_name,
      type = twn_type_name,
      created_on,
      updated_on,
      link = vapply(
        wnp_wn_url(twn_id),
        function(x) as.character(ui_chrome_link(x, "Open") %||% ""),
        character(1)
      )
    ) |>
    dplyr::arrange(dplyr::desc(updated_on), dplyr::desc(created_on))

  rand_id <- paste0(sample(c(letters, 0:9), 6L, replace = TRUE), collapse = "")
  dl_records_id <- paste0("wn_dl_records_csv_", rand_id)

  session <- shiny::getDefaultReactiveDomain()
  if (!is.null(session)) {
    session$output[[dl_records_id]] <- shiny::downloadHandler(
      filename = function() {
        suffix <- if (is.null(region)) {
          "all_regions"
        } else {
          gsub("\\s+", "_", region)
        }
        paste0("wn_records_", suffix, "_", format(Sys.Date(), "%Y%m%d"), ".csv")
      },
      content = function(file) {
        utils::write.csv(records_df, file, row.names = FALSE, na = "")
      }
    )
  }

  if (is.null(region)) {
    status_counts <- df |>
      dplyr::count(twn_status_name, school_region, name = "count")
    type_counts <- df |>
      dplyr::count(twn_type_name, school_region, name = "count")
  } else {
    status_counts <- df |>
      dplyr::count(twn_status_name, name = "count") |>
      dplyr::arrange(dplyr::desc(count))
    type_counts <- df |>
      dplyr::count(twn_type_name, name = "count") |>
      dplyr::arrange(dplyr::desc(count))
  }

  status_summary_table <- DT::datatable(
    status_counts,
    rownames = FALSE,
    options = list(pageLength = 10)
  )
  type_summary_table <- DT::datatable(
    type_counts,
    rownames = FALSE,
    options = list(pageLength = 10)
  )
  table_widget <- DT::datatable(
    records_df,
    escape = FALSE,
    rownames = FALSE,
    options = list(
      pageLength = 10,
      autoWidth = TRUE,
      order = list(list(6, "desc"))
    )
  )

  status_per_region <- df |>
    dplyr::summarise(
      count = dplyr::n(),
      .by = c(twn_status_name, school_region)
    ) |>
    dplyr::mutate(status_total = sum(count), .by = twn_status_name)

  type_per_region <- df |>
    dplyr::summarise(
      count = dplyr::n(),
      .by = c(twn_type_name, school_region)
    ) |>
    dplyr::mutate(type_total = sum(count), .by = twn_type_name)

  govuk_region_names <- c(
    "East Midlands",
    "East of England",
    "London",
    "North East",
    "North West",
    "South East",
    "South West",
    "West Midlands",
    "Yorkshire and the Humber"
  )
  govuk_palette <- c(
    "#F0506B",
    "#F7921E",
    "#D446A1",
    "#00AAB9",
    "#73369B",
    "#0C9144",
    "#00468C",
    "#BF1E2E",
    "#8DC53E"
  )

  p_status <- ggplot2::ggplot(
    status_per_region,
    ggplot2::aes(
      forcats::fct_reorder(twn_status_name, status_total, .desc = TRUE),
      y = count,
      fill = school_region,
      text = glue::glue("Region: {school_region}\nSchools: {count}")
    )
  ) +
    ggplot2::geom_col() +
    ggplot2::scale_fill_manual(
      breaks = govuk_region_names,
      values = govuk_palette
    ) +
    ggplot2::labs(x = NULL, y = NULL, fill = NULL) +
    ggplot2::scale_x_discrete(
      expand = c(0.15, 0),
      labels = function(x) stringr::str_wrap(x, width = 10)
    ) +
    ggplot2::scale_y_continuous(expand = c(0, 0)) +
    ggplot2::theme_minimal()

  p_status <- plotly::ggplotly(p_status, tooltip = c("text")) |>
    plotly::layout(
      yaxis = list(fixedrange = TRUE),
      xaxis = list(fixedrange = TRUE),
      legend = list(
        x = 0.65,
        y = 0.95,
        itemclick = FALSE,
        itemdoubleclick = FALSE
      )
    ) |>
    plotly::config(displayModeBar = FALSE)

  p_type <- ggplot2::ggplot(
    type_per_region,
    ggplot2::aes(
      forcats::fct_reorder(twn_type_name, type_total),
      y = count,
      fill = school_region,
      text = glue::glue("Region: {school_region}\nSchools: {count}")
    )
  ) +
    ggplot2::geom_col() +
    ggplot2::scale_fill_manual(
      breaks = govuk_region_names,
      values = govuk_palette
    ) +
    ggplot2::labs(x = NULL, y = NULL, fill = NULL) +
    ggplot2::scale_x_discrete(
      expand = c(0, 0),
      labels = function(x) stringr::str_wrap(x, width = 30)
    ) +
    ggplot2::scale_y_continuous(expand = c(0, 0)) +
    ggplot2::theme_minimal() +
    ggplot2::coord_flip()

  p_type <- plotly::ggplotly(p_type, tooltip = c("text")) |>
    plotly::layout(
      yaxis = list(fixedrange = TRUE),
      xaxis = list(fixedrange = TRUE),
      legend = list(
        x = 0.5,
        y = 0.85,
        itemclick = FALSE,
        itemdoubleclick = FALSE
      )
    ) |>
    plotly::config(displayModeBar = FALSE)

  shinyGovstyle::gov_main_layout(
    shiny::tabsetPanel(
      id = paste0("wn_tabs_", rand_id),
      type = "tabs",
      shiny::tabPanel(
        "Status Chart",
        shiny::fluidRow(p_status),
        shiny::fluidRow(
          htmltools::div(
            style = "margin-top: 1rem; font-weight:600;",
            "Status Summary"
          ),
          status_summary_table
        )
      ),
      shiny::tabPanel(
        "Type Chart",
        shiny::fluidRow(p_type),
        shiny::fluidRow(
          htmltools::div(
            style = "margin-top: 1rem; font-weight:600;",
            "Type Summary"
          ),
          type_summary_table
        )
      ),
      shiny::tabPanel(
        "Underlying Data",
        shiny::fluidRow(
          htmltools::div(
            style = "margin: 0.5rem 0;",
            htmltools::tags$strong("Download all records: "),
            shiny::downloadButton(dl_records_id, "Records CSV")
          ),
          table_widget
        )
      )
    )
  )
}
