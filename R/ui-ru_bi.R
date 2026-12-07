# ==============================================================================
# File: R/ui-ru_bi.R
# Purpose: App-level RISE Universal summary cards, health value boxes, GOR
#   choropleth heatmap, and hub/event filter inputs.
#
# Functions:
#   - ui_ru_summary()                  : 3-card RISE Universal footprint summary
#   - ui_ru_health_ui()                : 4-box RISE U portal health UI
#   - ui_ru_health_server()            : 4-box RISE U portal health server
#   - ui_ru_gor_heatmap()              : England GOR choropleth heatmap
#   - ui_ru_filter_hub()               : Dynamic hub selectInput
#   - ui_ru_filter_event_type()        : Dynamic event type selectInput
#   - ui_ru_filter_event_sub_variety() : Cascading event sub-variety selectInput
#
# Dependencies: bslib, DBI, dplyr, glue, jsonlite, plotly, shiny, shinyGovstyle,
#               stats, internal (db_ru_hubs_get_all, db_ru_events_get_types, sql_manager, utils_*)
# ==============================================================================

#' Render RISE Universal Summary Metrics Panel
#'
#' Generates a 3-card GOV.UK-styled overview displaying all-time footprint,
#' active provisions/open events, and 30-day updates across RISE Universal.
#'
#' @param conn_name Character scalar. Database configuration alias passed to
#'   [sql_manager()]. Defaults to `"dit"`.
#'
#' @return A Shiny UI object containing 3 metric cards.
#' @export
ui_ru_summary <- function(conn_name = "dit") {
  start_time <- Sys.time()
  log_event("Starting ui_ru_summary", debug = TRUE)
  on.exit(
    log_event(glue::glue(
      "Finished ui_ru_summary in {round(difftime(Sys.time(), start_time, units = 'secs'), 2)} seconds"
    )),
    add = TRUE
  )

  schema <- utils_resolve_schema("db_schema_01r")

  summary_data <- tryCatch(
    {
      conn <- sql_manager(conn_name)
      on.exit(try(DBI::dbDisconnect(conn), silent = TRUE), add = TRUE)

      sql_command <- glue::glue_sql(
        "
        SELECT
          (
            SELECT (SELECT COUNT(*) FROM {`schema`}.[ru_events]) +
                   (SELECT COUNT(*) FROM {`schema`}.[ruh_support_records])
          ) AS [all_time_footprint],
          (
            SELECT (SELECT COUNT(*) FROM {`schema`}.[ruh_support_records] WHERE ISNULL([ruhsr_active], 0) = 1) +
                   (SELECT COUNT(*) FROM {`schema`}.[ru_events] WHERE ISNULL([ruev_completed], 0) <> 1)
          ) AS [active_live_footprint],
          (
            SELECT ISNULL(SUM(cnt), 0)
            FROM (
              SELECT COUNT(*) AS cnt FROM {`schema`}.[ru_events]
              WHERE [created_date] >= DATEADD(DAY, -30, GETDATE())
                 OR [modified_date] >= DATEADD(DAY, -30, GETDATE())
              UNION ALL
              SELECT COUNT(*) AS cnt FROM {`schema`}.[ruh_support_records]
              WHERE [created_date] >= DATEADD(DAY, -30, GETDATE())
                 OR [modified_date] >= DATEADD(DAY, -30, GETDATE())
              UNION ALL
              SELECT COUNT(*) AS cnt FROM {`schema`}.[ru_lead_schools]
              WHERE [created_date] >= DATEADD(DAY, -30, GETDATE())
                 OR [modified_date] >= DATEADD(DAY, -30, GETDATE())
              UNION ALL
              SELECT COUNT(*) AS cnt FROM {`schema`}.[ru_event_sub_varieties]
              WHERE [created_date] >= DATEADD(DAY, -30, GETDATE())
            ) transaction_union
          ) AS [updates_this_month];
        ",
        .con = conn
      )

      utils_db_get_query(conn, sql_command)
    },
    error = function(e) {
      log_event(paste0("ui_ru_summary failed: ", e$message), type = 2)
      data.frame(
        all_time_footprint = NA_integer_,
        active_live_footprint = NA_integer_,
        updates_this_month = NA_integer_
      )
    }
  )

  all_time <- suppressWarnings(as.integer(summary_data$all_time_footprint[1]))
  active_live <- suppressWarnings(as.integer(summary_data$active_live_footprint[
    1
  ]))
  updated_30d <- suppressWarnings(as.integer(summary_data$updates_this_month[
    1
  ]))

  fmt <- function(x) {
    if (is.na(x)) {
      "\u2014"
    } else {
      prettyNum(x, big.mark = ",", preserve.width = "none")
    }
  }

  shinyGovstyle::gov_main_layout(
    bslib::layout_column_wrap(
      width = 1 / 3,
      bslib::card(
        style = "border-top: 4px solid #1d70b8; min-height: 110px;",
        bslib::card_header(
          style = "font-weight: bold; background: none; border: none; padding-bottom: 0;",
          "All-Time Records (Hubs & Events)"
        ),
        shiny::tags$h2(
          fmt(all_time),
          class = "govuk-heading-l",
          style = "margin-top: 5px; padding-left: 15px; color: #0b0c0c;"
        )
      ),
      bslib::card(
        style = "border-top: 4px solid #00703c; min-height: 110px;",
        bslib::card_header(
          style = "font-weight: bold; background: none; border: none; padding-bottom: 0;",
          "Total Active Provisions"
        ),
        shiny::tags$h2(
          fmt(active_live),
          class = "govuk-heading-l",
          style = "margin-top: 5px; padding-left: 15px; color: #00703c;"
        )
      ),
      bslib::card(
        style = "border-top: 4px solid #f47738; min-height: 110px;",
        bslib::card_header(
          style = "font-weight: bold; background: none; border: none; padding-bottom: 0;",
          "Updates This Month"
        ),
        shiny::tags$h2(
          fmt(updated_30d),
          class = "govuk-heading-l",
          style = "margin-top: 5px; padding-left: 15px; color: #0b0c0c;"
        )
      )
    )
  )
}

#' RISE Universal Hubs Portal Health Value Boxes UI
#'
#' @param id Character scalar. Module namespace ID.
#' @return A `bslib::layout_columns` containing 4 value boxes.
#' @seealso [ui_ru_health_server()]
#' @export
ui_ru_health_ui <- function(id) {
  ns <- shiny::NS(id)

  bslib::layout_columns(
    col_widths = c(3, 3, 3, 3),
    gap = "1rem",
    bslib::value_box(
      title = "Designated Hubs",
      value = shiny::textOutput(ns("n_hubs")),
      shiny::textOutput(ns("n_hub_entities")),
      showcase = shiny::icon("building-columns"),
      theme = "primary"
    ),
    bslib::value_box(
      title = "Active Lead Entities",
      value = shiny::textOutput(ns("n_leads")),
      shiny::textOutput(ns("n_supported_schools")),
      showcase = shiny::icon("school"),
      theme = "info"
    ),
    bslib::value_box(
      title = "Recorded Engagements",
      value = shiny::textOutput(ns("n_events")),
      shiny::textOutput(ns("n_event_entities")),
      showcase = shiny::icon("calendar-check"),
      theme = "light"
    ),
    bslib::value_box(
      title = "Monthly Activity",
      value = shiny::textOutput(ns("n_month_updates")),
      shiny::textOutput(ns("n_unassigned_leads")),
      showcase = shiny::icon("clock-rotate-left"),
      theme = "warning"
    )
  )
}

#' RISE Universal Hubs Portal Health Value Boxes Server
#'
#' @param id Character scalar. Module namespace ID matching [ui_ru_health_ui()].
#' @param conn_name Character scalar. Database configuration alias passed to
#'   [sql_manager()]. Defaults to `"dit"`.
#' @return A `shiny::moduleServer` instance.
#' @seealso [ui_ru_health_ui()]
#' @export
ui_ru_health_server <- function(id, conn_name = "dit") {
  shiny::moduleServer(id, function(input, output, session) {
    health_metrics <- shiny::reactive({
      start_of_month <- format(Sys.Date(), "%Y-%m-01")
      schema <- utils_resolve_schema("db_schema_01r")

      tryCatch(
        {
          conn <- sql_manager(conn_name)
          on.exit(try(DBI::dbDisconnect(conn), silent = TRUE), add = TRUE)

          query <- glue::glue_sql(
            "
            SELECT
              (SELECT COUNT(DISTINCT [ruhb_id]) FROM {`schema`}.[ruh_hubs] WHERE [ruhb_id] > 0) AS [n_hubs],
              (SELECT COUNT(DISTINCT CONCAT([ruhsr_entity_type], '_', CAST([ruhsr_entity_id] AS NVARCHAR(30))))
               FROM {`schema`}.[ruh_support_records] WHERE [ruhsr_active] = 1) AS [n_hub_entities],
              (SELECT COUNT(DISTINCT [ruhl_id]) FROM {`schema`}.[ru_lead_schools] WHERE [ruhl_active] = 1) AS [n_leads],
              (SELECT COUNT(DISTINCT [ruhsr_entity_id]) FROM {`schema`}.[ruh_support_records]
               WHERE [ruhsr_entity_type] = 'School' AND [ruhsr_active] = 1) AS [n_supported_schools],
              (SELECT COUNT(DISTINCT [ruev_id]) FROM {`schema`}.[ru_events]) AS [n_events],
              (SELECT COUNT(DISTINCT CONCAT([ruev_entity_type], '_', CAST([ruev_entity_id] AS NVARCHAR(30))))
               FROM {`schema`}.[ru_events]) AS [n_event_entities],
              ((SELECT COUNT(*) FROM {`schema`}.[ruh_support_records]
                WHERE [created_date] >= {start_of_month} OR [modified_date] >= {start_of_month}) +
               (SELECT COUNT(*) FROM {`schema`}.[ru_events]
                WHERE [created_date] >= {start_of_month} OR [modified_date] >= {start_of_month})
              ) AS [n_month_updates],
              (SELECT COUNT(*) FROM {`schema`}.[ruh_support_records]
               WHERE [ruhsr_active] = 1 AND [ruhl_id] IS NULL) AS [n_unassigned_leads];
            ",
            .con = conn
          )

          utils_db_get_query(conn, query)
        },
        error = function(e) {
          log_event(paste0("ui_ru_health_server failed: ", e$message), type = 2)
          data.frame(
            n_hubs = 0L,
            n_hub_entities = 0L,
            n_leads = 0L,
            n_supported_schools = 0L,
            n_events = 0L,
            n_event_entities = 0L,
            n_month_updates = 0L,
            n_unassigned_leads = 0L
          )
        }
      )
    })

    output$n_hubs <- shiny::renderText({
      format(health_metrics()$n_hubs %||% 0L, big.mark = ",")
    })

    output$n_hub_entities <- shiny::renderText({
      paste(
        format(health_metrics()$n_hub_entities %||% 0L, big.mark = ","),
        "entities attached"
      )
    })

    output$n_leads <- shiny::renderText({
      format(health_metrics()$n_leads %||% 0L, big.mark = ",")
    })

    output$n_supported_schools <- shiny::renderText({
      paste(
        format(health_metrics()$n_supported_schools %||% 0L, big.mark = ","),
        "schools receiving support"
      )
    })

    output$n_events <- shiny::renderText({
      format(health_metrics()$n_events %||% 0L, big.mark = ",")
    })

    output$n_event_entities <- shiny::renderText({
      paste(
        format(health_metrics()$n_event_entities %||% 0L, big.mark = ","),
        "entities involved"
      )
    })

    output$n_month_updates <- shiny::renderText({
      format(health_metrics()$n_month_updates %||% 0L, big.mark = ",")
    })

    output$n_unassigned_leads <- shiny::renderText({
      unassigned <- health_metrics()$n_unassigned_leads %||% 0L
      paste(unassigned, "records without lead school")
    })
  })
}

#' Render Fast England GOR Choropleth Heatmap
#'
#' @param data `data.frame` with columns `gor_name`, `n_hubs`,
#'   `n_supported_entities`, `n_lead_entities`, `n_events`, `n_event_entities`
#'   (as returned by [db_ru_support_get_regional_summary()]).
#' @param geojson_source Pre-parsed GeoJSON list or file path. Defaults to
#'   `"data/england_regions.geojson"`.
#' @param height Canvas height in pixels. Defaults to `480`.
#'
#' @return An interactive `plotly` htmlwidget.
#' @seealso [db_ru_support_get_regional_summary()]
#' @export
ui_ru_gor_heatmap <- function(data, geojson_source = NULL, height = 480) {
  clean_data <- data |>
    dplyr::filter(
      !gor_name %in% c("Not Applicable", "Wales (pseudo)", "", NA)
    ) |>
    dplyr::mutate(
      total_activity = n_events + n_supported_entities,
      match_name = ifelse(
        tolower(gor_name) == "yorkshire and the humber",
        "Yorkshire and The Humber",
        gor_name
      ),
      hover_text = glue::glue(
        "<b>{gor_name}</b><br>",
        "<span style='color:#b1b4b6;'>\u2501\u2501\u2501\u2501\u2501\u2501\u2501\u2501\u2501\u2501\u2501\u2501\u2501\u2501\u2501\u2501\u2501\u2501\u2501\u2501</span><br>",
        "<b>Total Activity:</b> {format(total_activity, big.mark = ',')}<br>",
        "  \u2022 Supported Entities: {format(n_supported_entities, big.mark = ',')}<br>",
        "  \u2022 Events: {format(n_events, big.mark = ',')}<br>",
        "<b>Active Hubs:</b> {format(n_hubs, big.mark = ',')}<br>",
        "<b>Lead Entities:</b> {format(n_lead_entities, big.mark = ',')}<extra></extra>"
      )
    )

  gor_geojson <- if (is.list(geojson_source)) {
    geojson_source
  } else if (is.character(geojson_source) && file.exists(geojson_source)) {
    jsonlite::fromJSON(geojson_source, simplifyVector = FALSE)
  } else {
    jsonlite::fromJSON("data/england_regions.geojson", simplifyVector = FALSE)
  }

  plotly::plot_ly(height = height) |>
    plotly::add_trace(
      type = "choropleth",
      geojson = gor_geojson,
      locations = clean_data$match_name,
      z = clean_data$total_activity,
      text = clean_data$hover_text,
      hovertemplate = "%{text}",
      featureidkey = "properties.RGN23NM",
      colorscale = list(
        list(0, "#f3f2f1"),
        list(0.3, "#bdd7ee"),
        list(0.7, "#2b8cc4"),
        list(1, "#003078")
      ),
      marker = list(
        line = list(width = 1, color = "#0b0c0c")
      )
    ) |>
    plotly::colorbar(
      title = list(
        text = "Total Activity<br>(Events + Support)",
        font = list(size = 11)
      ),
      len = 0.7,
      thickness = 14
    ) |>
    plotly::layout(
      geo = list(
        scope = "europe",
        projection = list(type = "mercator"),
        center = list(lon = -1.5, lat = 52.8),
        lataxis = list(range = c(50.0, 55.8)),
        lonaxis = list(range = c(-6.0, 2.0)),
        visible = FALSE,
        showland = FALSE
      ),
      margin = list(l = 0, r = 0, t = 5, b = 0)
    ) |>
    plotly::config(
      displayModeBar = FALSE,
      responsive = TRUE
    )
}

#' Build a Dynamic Hub Selection Input
#'
#' Populates a `shiny::selectInput()` directly from [db_ru_hubs_get_all()].
#'
#' @param id Character scalar. Shiny input ID.
#' @param label Character scalar. Input label. Defaults to `"Select Hub Framework:"`.
#' @param include_all Logical scalar. Prepend an `"All Hub Regions"` option.
#'   Defaults to `TRUE`.
#'
#' @return A `shiny::selectInput` element.
#' @seealso [db_ru_hubs_get_all()], [ui_ru_filter_event_type()]
#' @export
ui_ru_filter_hub <- function(
  id,
  label = "Select Hub Framework:",
  include_all = TRUE
) {
  hubs_df <- db_ru_hubs_get_all()

  choices <- if (!is.null(hubs_df) && nrow(hubs_df) > 0L) {
    stats::setNames(hubs_df$ruhb_id, hubs_df$ruhb_name)
  } else {
    character(0)
  }

  if (isTRUE(include_all)) {
    choices <- c("All Hub Regions" = "", choices)
  }

  selected <- if (length(choices) > 0L) unname(choices[1]) else NULL
  shiny::selectInput(id, label, choices = choices, selected = selected)
}

#' Build a Dynamic Event Type Selection Input
#'
#' Populates a `shiny::selectInput()` directly from [db_ru_events_get_types()].
#'
#' @param id Character scalar. Shiny input ID.
#' @param label Character scalar. Input label. Defaults to
#'   `"Select Event Interaction Category:"`.
#'
#' @return A `shiny::selectInput` element.
#' @seealso [db_ru_events_get_types()], [ui_ru_filter_event_sub_variety()]
#' @export
ui_ru_filter_event_type <- function(
  id,
  label = "Select Event Interaction Category:"
) {
  evt_df <- db_ru_events_get_types()

  choices <- if (!is.null(evt_df) && nrow(evt_df) > 0L) {
    stats::setNames(evt_df$ruevt_id, evt_df$ruevt_name)
  } else {
    character(0)
  }

  selected <- if (length(choices) > 0L) unname(choices[1]) else NULL
  shiny::selectInput(id, label, choices = choices, selected = selected)
}

#' Build a Cascading Event Sub-Variety Selection Input
#'
#' @param id Character scalar. Shiny input ID.
#' @param label Character scalar. Input label. Defaults to `"Event Cohort / Sub-Variety:"`.
#'
#' @return A `shiny::selectInput` element initialised with empty choices.
#' @seealso [ui_ru_filter_event_type()]
#' @export
ui_ru_filter_event_sub_variety <- function(
  id,
  label = "Event Cohort / Sub-Variety:"
) {
  shiny::selectInput(id, label, choices = character(0))
}
