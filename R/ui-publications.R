# ==============================================================================
# File: R/ui-publications.R
# Purpose: Reusable Shiny UI cards and spotlight grids for DAU Publications
#
# Functions:
#   - ui_pub_card()           : Single publication card from pub_id
#   - ui_pub_cards()          : Responsive grid of cards from df/vector
#   - ui_pub_random()         : Random spotlight publication cards
#   - ui_pub_random_by_type() : Random spotlight cards filtered by data_type
#
# Dependencies: shiny, bslib, bsicons, internal (db_pub_*)
# ==============================================================================

#' Render a Standardised DAU Publication Card
#'
#' Queries publication metadata, linked data group badges, and maintainer leads
#' for `pub_id` via [db_pub_get_card_details()] and renders a `bslib::card`
#' with an optional methodology/guidance modal.
#'
#' @param pub_id Integer scalar. Primary key of the publication in `publication_list`.
#' @param session Active Shiny session (used to wire the guidance modal).
#'   Defaults to `shiny::getDefaultReactiveDomain()`.
#'
#' @return A [bslib::card()] UI element.
#' @seealso [ui_pub_cards()], [ui_pub_random()], [ui_pub_random_by_type()]
#' @export
#' @examples
#' \dontrun{
#' dauPortalTools::ui_pub_card(pub_id = 4, session = session)
#' }
ui_pub_card <- function(
  pub_id,
  session = shiny::getDefaultReactiveDomain()
) {
  is_valid_str <- function(x) {
    !is.null(x) &&
      length(x) > 0L &&
      !is.na(x) &&
      is.character(x) &&
      nzchar(trimws(x))
  }

  pid <- suppressWarnings(as.integer(pub_id))
  if (length(pid) == 0L || is.na(pid)) {
    return(
      bslib::card(
        class = "border-danger-subtle p-3 text-muted small",
        "Invalid publication ID provided."
      )
    )
  }

  row <- db_pub_get_card_details(pub_id = pid)

  if (is.null(row) || nrow(row) == 0L) {
    return(
      bslib::card(
        class = "border-danger-subtle p-3 text-muted small",
        paste("Publication ID not found or inactive:", pid)
      )
    )
  }

  ns <- if (!is.null(session)) session$ns else identity
  guidance_btn_id <- paste0("btn_pub_guidance_", pid)
  has_guidance <- is_valid_str(row$pub_guidance[1])

  if (!is.null(session) && has_guidance) {
    guidance_text <- row$pub_guidance[1]
    pub_title <- row$pub_name[1]

    shiny::observeEvent(
      session$input[[guidance_btn_id]],
      {
        shiny::showModal(shiny::modalDialog(
          title = shiny::tags$div(
            class = "d-flex align-items-center gap-2",
            bsicons::bs_icon("info-circle-fill", class = "text-info"),
            paste("Methodology & Guidance:", pub_title)
          ),
          shiny::tags$div(
            class = "p-3 bg-light rounded border text-break",
            guidance_text
          ),
          easyClose = TRUE,
          size = "m",
          footer = shiny::modalButton("Close")
        ))
      },
      ignoreInit = TRUE
    )
  }

  pills <- NULL
  if (is_valid_str(row$type_names[1])) {
    names_vec <- strsplit(row$type_names[1], "\\|")[[1]]
    colours_vec <- strsplit(row$type_colours[1], "\\|")[[1]]

    pills <- lapply(seq_along(names_vec), function(idx) {
      bg_col <- if (idx <= length(colours_vec) && nzchar(colours_vec[idx])) {
        colours_vec[idx]
      } else {
        "#1d70b8"
      }
      shiny::tags$span(
        class = "badge rounded-pill me-1 mb-1",
        style = sprintf(
          "background-color: %s; color: #ffffff; font-weight: 500; font-size: 11px; padding: 4px 8px;",
          bg_col
        ),
        names_vec[idx]
      )
    })
  }

  maintainer_ui <- NULL
  if (is_valid_str(row$maintainers_str[1])) {
    m_entries <- strsplit(row$maintainers_str[1], "; ")[[1]]
    m_tags <- lapply(m_entries, function(entry) {
      parts <- strsplit(entry, "::")[[1]]
      email <- parts[1]
      is_prim <- length(parts) > 1L && parts[2] == "1"

      shiny::tags$span(
        class = "me-2",
        shiny::tags$a(
          href = paste0("mailto:", email),
          class = "text-decoration-none",
          email
        ),
        if (is_prim) {
          shiny::tags$span(
            class = "badge bg-primary-subtle text-primary border ms-1",
            style = "font-size: 10px;",
            "Primary"
          )
        }
      )
    })

    maintainer_ui <- shiny::tags$span(
      class = "text-secondary ms-2 ps-2 border-start",
      shiny::tags$strong("Leads: "),
      m_tags
    )
  }

  pub_date_str <- if (
    !is.null(row$published_date[1]) && !is.na(row$published_date[1])
  ) {
    format(as.Date(row$published_date[1]), "%d %b %Y")
  } else {
    NULL
  }

  bslib::card(
    class = "shadow-sm border-light-subtle h-100",
    bslib::card_header(
      class = "d-flex justify-content-between align-items-center bg-body-tertiary py-2",
      shiny::tags$span(
        class = "fw-semibold text-truncate me-2",
        title = row$pub_name[1],
        row$pub_name[1]
      ),
      shiny::tagList(
        shiny::tags$div(
          class = "d-flex align-items-center gap-1 flex-shrink-0",
          if (is_valid_str(row$publication_type[1])) {
            shiny::tags$span(
              class = "badge text-bg-secondary rounded-pill",
              row$publication_type[1]
            )
          },
          if (has_guidance) {
            shiny::actionLink(
              ns(guidance_btn_id),
              label = bsicons::bs_icon(
                "question-circle-fill",
                class = "text-primary fs-5"
              ),
              title = "View Methodology & Notes",
              style = "line-height: 1; padding: 0 2px;"
            )
          }
        )
      )
    ),
    bslib::card_body(
      class = "d-flex flex-column justify-content-between gap-3",
      shiny::tags$div(
        class = "d-flex flex-column gap-2",
        shiny::tags$div(
          class = "d-flex flex-wrap justify-content-between align-items-center gap-1",
          if (!is.null(pills)) {
            shiny::tags$div(
              class = "d-flex flex-wrap align-items-center",
              pills
            )
          } else {
            shiny::tags$div()
          },
          if (!is.null(pub_date_str)) {
            shiny::tags$span(
              class = "text-muted small",
              bsicons::bs_icon("calendar3", class = "me-1"),
              paste("Published:", pub_date_str)
            )
          }
        ),
        if (is_valid_str(row$pub_description[1])) {
          shiny::tags$p(class = "text-secondary mb-1", row$pub_description[1])
        }
      ),
      shiny::tags$div(
        class = "pt-2 border-top d-flex justify-content-between align-items-center mt-auto",
        shiny::tags$div(
          class = "d-flex align-items-center flex-wrap small",
          shiny::tags$span(
            class = "text-muted",
            shiny::tags$strong("Team: "),
            if (is_valid_str(row$team[1])) row$team[1] else "SSSR"
          ),
          maintainer_ui
        ),
        if (is_valid_str(row$pub_url[1])) {
          shiny::tags$a(
            href = row$pub_url[1],
            target = "_blank",
            rel = "noopener noreferrer",
            class = "btn btn-primary btn-sm d-inline-flex align-items-center gap-2",
            "View Release \u2197"
          )
        } else {
          shiny::tags$span(class = "text-muted small", "No URL provided")
        }
      )
    )
  )
}

#' Render Multiple DAU Publication Cards in a Responsive Grid
#'
#' @param pubs A `data.frame` containing a `pub_id` column, or an integer/numeric
#'   vector or list of `pub_id` values.
#' @param width Column width passed to [bslib::layout_column_wrap()]. Defaults to `1 / 2`.
#' @param session Active Shiny session. Defaults to `shiny::getDefaultReactiveDomain()`.
#'
#' @return A [bslib::layout_column_wrap()] UI element (or inset message if empty).
#' @seealso [ui_pub_card()], [ui_pub_random()]
#' @export
ui_pub_cards <- function(
  pubs,
  width = 1 / 2,
  session = shiny::getDefaultReactiveDomain()
) {
  pub_ids <- if (is.data.frame(pubs)) {
    if ("pub_id" %in% names(pubs)) {
      pubs$pub_id
    } else {
      stop("ui_pub_cards: Data frame must contain a 'pub_id' column.")
    }
  } else if (is.list(pubs)) {
    unlist(pubs)
  } else {
    pubs
  }

  pub_ids <- suppressWarnings(as.integer(pub_ids))
  pub_ids <- unique(pub_ids[!is.na(pub_ids)])

  if (length(pub_ids) == 0L) {
    return(shiny::tags$div(
      class = "govuk-inset-text",
      "No matching publications to display."
    ))
  }

  cards <- lapply(pub_ids, function(pid) {
    ui_pub_card(pub_id = pid, session = session)
  })

  do.call(bslib::layout_column_wrap, c(list(width = width), cards))
}

#' Render Random DAU Publication Spotlight Cards
#'
#' Selects up to `n` (default `2L`) active publications at random from the
#' publications catalogue and renders them side-by-side.
#'
#' @param n Integer scalar. Number of random cards to display. Defaults to `2L`.
#' @param session Active Shiny session. Defaults to `shiny::getDefaultReactiveDomain()`.
#'
#' @return A [bslib::layout_column_wrap()] containing randomly selected cards.
#' @seealso [ui_pub_cards()], [ui_pub_random_by_type()]
#' @export
ui_pub_random <- function(
  n = 2L,
  session = shiny::getDefaultReactiveDomain()
) {
  index_df <- db_pub_get_directory_index()

  if (is.null(index_df) || nrow(index_df) == 0L) {
    return(shiny::tags$div(
      class = "govuk-inset-text",
      "No publications are currently available."
    ))
  }

  all_ids <- unique(as.integer(index_df$pub_id))
  sample_size <- min(as.integer(n), length(all_ids))
  chosen_ids <- if (length(all_ids) == 1L) {
    all_ids
  } else {
    sample(all_ids, size = sample_size)
  }

  ui_pub_cards(pubs = chosen_ids, width = 1 / 2, session = session)
}

#' Render Random DAU Publication Cards Filtered by Data Type
#'
#' Filters active publications linked to `data_type` (integer `type_id` or
#' character `type_name`) and randomly selects up to `n` cards to display.
#'
#' @param data_type Integer `type_id` or character `type_name` from `[data_type]`.
#' @param n Integer scalar. Number of random cards to display. Defaults to `2L`.
#' @param session Active Shiny session. Defaults to `shiny::getDefaultReactiveDomain()`.
#'
#' @return A [bslib::layout_column_wrap()] containing up to `n` matching cards.
#' @seealso [ui_pub_random()], [ui_pub_cards()]
#' @export
ui_pub_random_by_type <- function(
  data_type,
  n = 2L,
  session = shiny::getDefaultReactiveDomain()
) {
  if (is.null(data_type) || length(data_type) == 0L || is.na(data_type)) {
    return(ui_pub_random(n = n, session = session))
  }

  target_type_id <- suppressWarnings(as.integer(data_type))

  if (is.na(target_type_id) && is.character(data_type)) {
    types_df <- db_pub_get_data_types()
    if (!is.null(types_df) && nrow(types_df) > 0L) {
      match_idx <- which(
        tolower(trimws(types_df$type_name)) == tolower(trimws(data_type))
      )
      if (length(match_idx) > 0L) {
        target_type_id <- as.integer(types_df$type_id[match_idx[1]])
      }
    }
  }

  if (is.na(target_type_id)) {
    return(shiny::tags$div(
      class = "govuk-inset-text",
      paste("No matching data type found for:", data_type)
    ))
  }

  index_df <- db_pub_get_directory_index()
  if (is.null(index_df) || nrow(index_df) == 0L) {
    return(shiny::tags$div(
      class = "govuk-inset-text",
      "No publications are currently available."
    ))
  }

  target_str <- as.character(target_type_id)
  matches <- vapply(
    index_df$type_ids,
    function(id_str) {
      if (is.null(id_str) || is.na(id_str) || !nzchar(id_str)) {
        return(FALSE)
      }
      target_str %in% strsplit(id_str, "\\|")[[1]]
    },
    logical(1)
  )

  filtered_df <- index_df[matches, , drop = FALSE]

  if (nrow(filtered_df) == 0L) {
    return(shiny::tags$div(
      class = "govuk-inset-text",
      "No publications found for the specified data type."
    ))
  }

  matching_ids <- unique(as.integer(filtered_df$pub_id))
  sample_size <- min(as.integer(n), length(matching_ids))
  chosen_ids <- if (length(matching_ids) == 1L) {
    matching_ids
  } else {
    sample(matching_ids, size = sample_size)
  }

  ui_pub_cards(pubs = chosen_ids, width = 1 / 2, session = session)
}
