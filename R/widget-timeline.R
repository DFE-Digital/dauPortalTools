# ==============================================================================
# File: R/widget-timeline.R
# Purpose: Reusable entity activity & Ofsted inspection timeline widget
#
# Functions:
#   - widget_timeline_ui()          : Entity timeline bslib card wrapper UI
#   - widget_timeline_server()      : Self-contained entity timeline server
#   - widget_timeline_items()       : Render ordered timeline HTML cards
#   - widget_timeline_get_data()    : Orchestrate entity timeline query & sort
#   - widget_timeline_build_cards() : Format display titles and type badge colours
#   - widget_timeline_export()      : Write ordered timeline records to CSV
#
# Dependencies: bslib, dplyr, glue, rlang, shiny, utils,
#               internal (db_timeline_*, widget_ofsted_*_card)
# ==============================================================================

#' Orchestrate Entity Timeline Retrieval
#'
#' Evaluates `type`, queries the matching `db_timeline_get_*()` function, and
#' sorts records chronologically descending (latest first).
#'
#' @param type Character scalar. `'School'`, `'Trust'`, `'Diocese'`, or `'LA'`
#'   (case-insensitive).
#' @param id Scalar identifier for the entity (URN, `trust_ref`, diocese name,
#'   or LA name).
#'
#' @return A `data.frame` ordered by `record_date` descending, or an empty
#'   `data.frame` if no records exist or on error.
#' @seealso [db_timeline_get_school()], [db_timeline_get_trust()],
#'   [db_timeline_get_diocese()], [db_timeline_get_la()]
#' @export
widget_timeline_get_data <- function(type, id) {
  if (
    missing(type) || is.null(type) || !is.character(type) || length(type) != 1L
  ) {
    stop(
      "`type` must be a single string: 'School', 'Trust', 'Diocese', or 'LA'."
    )
  }
  if (missing(id) || is.null(id) || length(id) != 1L || is.na(id)) {
    stop("`id` must be provided as a non-null scalar value.")
  }

  normalized_type <- tolower(trimws(type))

  df <- switch(
    normalized_type,
    "school" = db_timeline_get_school(urn = id),
    "trust" = db_timeline_get_trust(trust_ref = as.character(id)),
    "diocese" = db_timeline_get_diocese(diocese = as.character(id)),
    "la" = db_timeline_get_la(la = as.character(id)),
    stop(glue::glue(
      "Unrecognized type: '{type}'. Expected 'School', 'Trust', 'Diocese', or 'LA'."
    ))
  )

  if (is.null(df) || nrow(df) == 0L) {
    return(data.frame())
  }

  if ("record_date" %in% names(df)) {
    df <- df[order(df$record_date, decreasing = TRUE), , drop = FALSE]
  }
  df
}

#' Format Timeline Card Content with Distinct Type Colours
#'
#' Enriches timeline records with `display_title` and `badge_colour` and orders
#' records chronologically descending (latest first).
#'
#' @param df `data.frame` returned by [widget_timeline_get_data()].
#'
#' @return Formatted `data.frame` ready for [widget_timeline_items()].
#' @seealso [widget_timeline_get_data()], [widget_timeline_items()]
#' @export
widget_timeline_build_cards <- function(df) {
  if (is.null(df) || nrow(df) == 0L) {
    return(data.frame())
  }

  has_school_name <- "school_name" %in% names(df)

  if (!"title" %in% names(df) && "category" %in% names(df)) {
    df$title <- df$category
  }

  df |>
    dplyr::mutate(
      display_title = if (has_school_name) {
        dplyr::case_when(
          !is.na(rlang::.data$school_name) &
            rlang::.data$school_name != "" ~ glue::glue(
            "{rlang::.data$school_name} - {dplyr::coalesce(rlang::.data$title, rlang::.data$type)}"
          ),
          TRUE ~ dplyr::coalesce(
            as.character(rlang::.data$title),
            as.character(rlang::.data$type)
          )
        )
      } else {
        dplyr::coalesce(
          as.character(rlang::.data$title),
          as.character(rlang::.data$type)
        )
      },
      badge_colour = dplyr::case_when(
        tolower(trimws(rlang::.data$type)) %in%
          c("rise universal hubs", "universal rise hubs") ~ "teal",
        tolower(trimws(rlang::.data$type)) == "significant change" ~ "blue",
        tolower(trimws(rlang::.data$type)) == "dao" ~ "purple",
        tolower(trimws(rlang::.data$type)) == "warning notice" ~ "red",
        tolower(trimws(rlang::.data$type)) %in%
          c(
            "inspection",
            "ofstedinspection",
            "ofsted shj",
            "ofsted sj"
          ) ~ "orange",
        tolower(trimws(rlang::.data$type)) %in%
          c("rise universal event", "universal rise event") ~ "green",
        tolower(trimws(rlang::.data$type)) %in%
          c("targeted rise", "rise targeted") ~ "plum",
        TRUE ~ "grey"
      )
    ) |>
    dplyr::arrange(dplyr::desc(rlang::.data$record_date))
}

#' Export Timeline Data to CSV
#'
#' @param df `data.frame` returned by [widget_timeline_get_data()] or
#'   [widget_timeline_build_cards()].
#' @param file Target file path where the CSV should be written.
#'
#' @return The file path invisibly.
#' @export
widget_timeline_export <- function(df, file) {
  if (is.null(df) || nrow(df) == 0L) {
    stop("No timeline records available to download.")
  }

  export_df <- df |>
    dplyr::select(-dplyr::any_of(c("badge_colour", "display_title", "rn")))

  if ("record_date" %in% names(export_df)) {
    export_df <- export_df[
      order(export_df$record_date, decreasing = TRUE),
      ,
      drop = FALSE
    ]
  }

  utils::write.csv(export_df, file = file, row.names = FALSE, na = "")
  invisible(file)
}

#' Entity Timeline Widget UI
#'
#' Renders a `bslib::card` container with a CSV download button and output slot
#' for ordered timeline activity cards.
#'
#' @param id Character scalar. Shiny module namespace identifier.
#'
#' @return A [bslib::card()] UI element.
#' @seealso [widget_timeline_server()]
#' @export
widget_timeline_ui <- function(id) {
  ns <- shiny::NS(id)

  bslib::card(
    bslib::card_header(
      class = "d-flex justify-content-between align-items-center",
      shiny::tags$h3(
        class = "govuk-heading-m mb-0",
        "Entity Activity & Inspection Timeline"
      ),
      shiny::downloadButton(
        outputId = ns("download_csv"),
        label = "Download CSV",
        class = "govuk-button govuk-button--secondary mb-0"
      )
    ),
    shiny::uiOutput(ns("timeline_items"))
  )
}

#' Generate Timeline Item HTML Elements
#'
#' Renders formatted timeline cards from [widget_timeline_build_cards()],
#' automatically swapping Ofsted inspection rows to [widget_ofsted_card()],
#' [widget_ofsted_shj_card()], or [widget_ofsted_sj_card()].
#'
#' @param cards `data.frame` returned by [widget_timeline_build_cards()].
#'
#' @return Shiny HTML tags representing ordered timeline entries.
#' @seealso [widget_timeline_build_cards()], [widget_ofsted_card()]
#' @export
widget_timeline_items <- function(cards) {
  if (is.null(cards) || nrow(cards) == 0L) {
    return(shiny::tags$p(
      class = "govuk-body",
      "No timeline activity records found for this entity."
    ))
  }

  get_tag_style <- function(colour_name) {
    switch(
      tolower(colour_name),
      "teal" = "background-color: #28a197; color: #ffffff;",
      "blue" = "background-color: #1d70b8; color: #ffffff;",
      "purple" = "background-color: #4c2c92; color: #ffffff;",
      "red" = "background-color: #d4351c; color: #ffffff;",
      "orange" = "background-color: #f47738; color: #ffffff;",
      "green" = "background-color: #00703c; color: #ffffff;",
      "plum" = "background-color: #6f42c1; color: #ffffff;",
      "background-color: #f3f2f1; color: #0b0c0c;"
    )
  }

  get_border_colour <- function(colour_name) {
    switch(
      tolower(colour_name),
      "teal" = "#28a197",
      "blue" = "#1d70b8",
      "purple" = "#4c2c92",
      "red" = "#d4351c",
      "orange" = "#f47738",
      "green" = "#00703c",
      "plum" = "#6f42c1",
      "#b1b4b6"
    )
  }

  shiny::tags$div(
    style = "display: flex; flex-direction: column; gap: 24px;",
    lapply(seq_len(nrow(cards)), function(i) {
      row <- cards[i, , drop = FALSE]
      has_urn <- !is.na(row$urn) && nzchar(trimws(as.character(row$urn)))
      norm_type <- tolower(trimws(as.character(row$type)))

      badge_col <- if (
        "badge_colour" %in% names(row) && !is.na(row$badge_colour)
      ) {
        row$badge_colour
      } else {
        "grey"
      }
      tag_css <- get_tag_style(badge_col)
      border_c <- get_border_colour(badge_col)

      is_inspection_type <- norm_type %in%
        c(
          "inspection",
          "ofstedinspection",
          "ofsted inspection",
          "ofsted shj",
          "ofsted_shj",
          "ofstedshj",
          "ofsted sj",
          "ofsted_sj",
          "ofstedsj"
        )

      if (has_urn && is_inspection_type) {
        pub_date_str <- format(as.Date(row$record_date), "%Y-%m-%d")

        ofsted_card <- if (
          norm_type %in%
            c("inspection", "ofstedinspection", "ofsted inspection")
        ) {
          widget_ofsted_card(urn = row$urn, publication_date = pub_date_str)
        } else if (norm_type %in% c("ofsted shj", "ofsted_shj", "ofstedshj")) {
          widget_ofsted_shj_card(urn = row$urn, publication_date = pub_date_str)
        } else if (norm_type %in% c("ofsted sj", "ofsted_sj", "ofstedsj")) {
          widget_ofsted_sj_card(urn = row$urn, publication_date = pub_date_str)
        } else {
          NULL
        }

        if (!is.null(ofsted_card)) {
          return(
            shiny::tags$div(
              class = "timeline-event-card timeline-ofsted-card",
              shiny::tags$div(
                style = "display: flex; align-items: center; gap: 10px; margin-bottom: 6px;",
                shiny::tags$span(
                  style = "font-size: 15px; font-weight: 500; color: #505a5f;",
                  format(as.Date(row$record_date), "%d %B %Y")
                ),
                shiny::tags$span(
                  style = paste0(
                    "display: inline-block; padding: 2px 8px; border-radius: 3px; ",
                    "font-size: 12px; font-weight: 700; text-transform: uppercase; ",
                    tag_css
                  ),
                  row$type
                ),
                shiny::tags$span(
                  style = "border: 1px solid #1d70b8; background: #f0f4f9; color: #1d70b8; padding: 2px 8px; font-size: 12px; font-weight: 600; border-radius: 2px;",
                  glue::glue("URN: {row$urn}")
                )
              ),
              ofsted_card
            )
          )
        }
      }

      report_url <- if (
        !is.na(row$uri) && nzchar(trimws(as.character(row$uri)))
      ) {
        trimws(as.character(row$uri))
      } else if (is_inspection_type && has_urn) {
        glue::glue("https://reports.ofsted.gov.uk/provider/21/{row$urn}")
      } else {
        NULL
      }

      item_title <- if (
        "title" %in%
          names(row) &&
          !is.na(row$title) &&
          nzchar(as.character(row$title))
      ) {
        as.character(row$title)
      } else if (
        "category" %in%
          names(row) &&
          !is.na(row$category) &&
          nzchar(as.character(row$category))
      ) {
        as.character(row$category)
      } else {
        as.character(row$type)
      }

      shiny::tags$div(
        class = "timeline-event-card",
        shiny::tags$div(
          style = "display: flex; align-items: center; flex-wrap: wrap; gap: 10px; margin-bottom: 8px;",
          shiny::tags$span(
            style = "font-size: 16px; font-weight: 500; color: #0b0c0c;",
            format(as.Date(row$record_date), "%d %B %Y")
          ),
          shiny::tags$span(
            style = paste0(
              "display: inline-block; padding: 4px 10px; border-radius: 3px; ",
              "font-size: 14px; font-weight: 700; text-transform: uppercase; letter-spacing: 0.5px; ",
              tag_css
            ),
            row$type
          ),
          if (has_urn) {
            shiny::tags$span(
              style = "border: 1px solid #1d70b8; background: #f0f4f9; color: #1d70b8; padding: 2px 8px; font-size: 13px; font-weight: 600; border-radius: 2px;",
              glue::glue("URN: {row$urn}")
            )
          },
          if (!is.na(row$lead) && nzchar(trimws(as.character(row$lead)))) {
            lead_label <- if (
              "lead_name" %in%
                names(row) &&
                !is.na(row$lead_name) &&
                nzchar(row$lead_name)
            ) {
              row$lead_name
            } else {
              glue::glue("Lead #{row$lead}")
            }
            shiny::tags$span(
              style = "border: 1px solid #b1b4b6; background: #ffffff; color: #0b0c0c; padding: 2px 8px; font-size: 13px; border-radius: 2px;",
              lead_label
            )
          },
          if (!is.na(row$status) && nzchar(trimws(as.character(row$status)))) {
            shiny::tags$span(
              style = "border: 1px solid #b1b4b6; background: #ffffff; color: #0b0c0c; padding: 2px 8px; font-size: 13px; border-radius: 2px;",
              row$status
            )
          }
        ),
        shiny::tags$div(
          style = paste0(
            "border: 1px solid #b1b4b6; border-left: 6px solid ",
            border_c,
            "; border-radius: 4px; padding: 16px; background-color: #ffffff;"
          ),
          shiny::tags$div(
            style = "font-size: 16px; font-weight: 600; margin-bottom: 12px;",
            item_title
          ),
          shiny::tags$div(
            style = "margin-bottom: 4px;",
            if (!is.null(report_url)) {
              shiny::tags$a(
                class = "govuk-link",
                href = report_url,
                target = "_blank",
                rel = "noopener noreferrer",
                style = "font-size: 14px; text-decoration: underline;",
                "View document / external reference"
              )
            } else {
              shiny::tags$span(
                style = "color: #505a5f; font-size: 14px;",
                "No external document reference"
              )
            }
          )
        )
      )
    })
  )
}

#' Entity Timeline Widget Server
#'
#' Server logic for [widget_timeline_ui()]. Reactively queries and renders
#' timeline cards for `target` and wires the CSV download button.
#'
#' @param id Character scalar. Shiny module namespace identifier matching
#'   [widget_timeline_ui()].
#' @param target Reactive expression returning `list(type = ..., id = ...)`.
#'
#' @return A `shiny::moduleServer` instance.
#' @seealso [widget_timeline_ui()], [widget_timeline_get_data()]
#' @export
widget_timeline_server <- function(id, target) {
  shiny::moduleServer(id, function(input, output, session) {
    r_raw <- shiny::reactive({
      t <- target()
      shiny::req(t$type, t$id)
      widget_timeline_get_data(type = t$type, id = t$id)
    })

    output$timeline_items <- shiny::renderUI({
      cards <- widget_timeline_build_cards(r_raw())
      widget_timeline_items(cards)
    })

    output$download_csv <- shiny::downloadHandler(
      filename = function() {
        t <- target()
        clean_id <- gsub("[^A-Za-z0-9_-]", "_", as.character(t$id))
        glue::glue(
          "{tolower(t$type)}_{clean_id}_timeline_{format(Sys.Date(), '%Y%m%d')}.csv"
        )
      },
      content = function(file) {
        widget_timeline_export(r_raw(), file = file)
      }
    )
  })
}
