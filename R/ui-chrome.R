# ==============================================================================
# File: R/ui-chrome.R
# Purpose: App-level UI chrome, environment indicators, news feed, and links
#
# Functions:
#   - ui_chrome_env_banner() : Render non-production environment alert banner
#   - ui_chrome_env_badge()  : Format styled environment status badge
#   - ui_chrome_news_feed()  : Render scrollable sidebar news & alerts card
#   - ui_chrome_link()       : Create an HTML anchor with "(external)" annotation
#   - ui_chrome_links()      : Create a named list of annotated HTML anchors
#
# Dependencies: bslib, htmltools, shiny, stats, tools, internal (db_messages_get_active)
# ==============================================================================

#' Render Environment Alert Banner
#'
#' Generates an alert banner on non-production environments (Test, Beta, Dev)
#' so users can immediately see they are not modifying live data. Returns `NULL`
#' on Live / Production / default environments.
#'
#' @param env Character scalar. Environment name. Defaults to
#'   `Sys.getenv("R_CONFIG_ACTIVE", "default")`.
#'
#' @return A `shiny::div` containing the banner HTML, or `NULL` when live.
#' @seealso [ui_chrome_env_badge()]
#' @export
ui_chrome_env_banner <- function(
  env = Sys.getenv("R_CONFIG_ACTIVE", "default")
) {
  clean_env <- tolower(trimws(env %||% "default"))

  if (clean_env %in% c("live", "production", "default")) {
    return(NULL)
  }

  cfg <- switch(
    clean_env,
    "test" = ,
    "staging" = list(
      tag_label = "TEST ENVIRONMENT",
      color = "#f47738",
      bg_color = "#fff7f2",
      description = "You are currently using the Test environment. Data entered here will not affect live production records."
    ),
    "beta" = ,
    "dev" = ,
    "development" = ,
    "local" = list(
      tag_label = "BETA / DEV ENVIRONMENT",
      color = "#d4351c",
      bg_color = "#fdf2f2",
      description = "This is an active development instance. Features and database schemas may change without notice."
    ),
    list(
      tag_label = toupper(clean_env),
      color = "#f47738",
      bg_color = "#fff7f2",
      description = paste0(
        "You are currently running in the '",
        clean_env,
        "' environment."
      )
    )
  )

  shiny::div(
    role = "region",
    `aria-label` = paste(cfg$tag_label, "Notice"),
    style = paste0(
      "background-color: ",
      cfg$bg_color,
      "; ",
      "border-left: 10px solid ",
      cfg$color,
      "; ",
      "padding: 12px 18px; ",
      "margin-bottom: 25px; ",
      "box-shadow: 0 1px 3px rgba(0,0,0,0.08);"
    ),
    shiny::div(
      style = "display: flex; align-items: center; gap: 15px; flex-wrap: wrap;",
      shiny::span(
        style = paste0(
          "background-color: ",
          cfg$color,
          "; ",
          "color: #ffffff; ",
          "font-weight: 700; ",
          "letter-spacing: 1px; ",
          "font-size: 0.85rem; ",
          "padding: 4px 8px; ",
          "display: inline-block; ",
          "text-transform: uppercase;"
        ),
        cfg$tag_label
      ),
      shiny::span(
        class = "govuk-body",
        style = "margin: 0; font-weight: 600; color: #0b0c0c;",
        cfg$description
      )
    )
  )
}

#' Format Environment Status Badge
#'
#' Evaluates the active environment token (e.g., from `R_CONFIG_ACTIVE`) and
#' returns a styled HTML span for footers and metadata headers.
#'
#' @param env Character scalar. Environment name (e.g., `"live"`, `"test"`, `"beta"`).
#'
#' @return A `shiny::span` HTML element.
#' @seealso [ui_chrome_env_banner()]
#' @export
ui_chrome_env_badge <- function(
  env = Sys.getenv("R_CONFIG_ACTIVE", "default")
) {
  clean_env <- tolower(trimws(env %||% "default"))

  status_config <- switch(
    clean_env,
    "live" = ,
    "production" = list(label = "Live", color = "#00703c"),
    "test" = ,
    "staging" = list(label = "Test", color = "#f47738"),
    "beta" = ,
    "dev" = ,
    "development" = list(label = "Beta", color = "#d4351c"),
    list(label = tools::toTitleCase(clean_env), color = "#505a5f")
  )

  shiny::span(
    style = paste0("color: ", status_config$color, "; font-weight: bold;"),
    status_config$label
  )
}

#' Render Portal News and Alerts Feed
#'
#' Displays a vertical feed of active portal news and alerts within a scrollable
#' `bslib::card`, fetched via [db_messages_get_active()].
#'
#' @param app_id Integer scalar. Target application ID scope. Defaults to
#'   [utils_get_app_id()].
#'
#' @return A [bslib::card()] containing expandable news items, or a fallback
#'   `shiny::tags$p` when no messages are available.
#' @seealso [db_messages_get_active()]
#' @export
#' @examples
#' \dontrun{
#' ui_chrome_news_feed()
#' }
ui_chrome_news_feed <- function(app_id = utils_get_app_id()) {
  df <- tryCatch(
    db_messages_get_active(app_id = app_id),
    error = function(e) NULL
  )

  if (is.null(df) || nrow(df) == 0L) {
    return(shiny::tags$p(
      "No news or alerts available.",
      style = "color: #505a5f;"
    ))
  }

  now_utc <- Sys.time()
  df$message_date <- as.POSIXct(df$message_date, tz = "UTC")
  df <- df[
    order(df$priority, df$message_date, decreasing = FALSE),
    ,
    drop = FALSE
  ]

  news_items <- lapply(seq_len(nrow(df)), function(i) {
    row <- df[i, , drop = FALSE]
    is_new <- !is.na(row$message_date) &&
      difftime(now_utc, row$message_date, units = "hours") <= 48

    bg_color <- switch(
      as.character(row$priority),
      "1" = "#fdecea",
      "2" = "#fff4e5",
      "#ffffff"
    )

    shiny::tags$details(
      style = paste0(
        "background-color:",
        bg_color,
        "; border: 1px solid #b1b4b6; padding: 10px; margin-bottom: 5px; border-radius: 4px;"
      ),
      shiny::tags$summary(
        style = "cursor: pointer; font-weight: bold; outline: none; display: flex; align-items: center;",
        if (is_new) {
          shiny::tags$span(
            "NEW",
            style = "background:#005ea5; color:white; padding:2px 6px; border-radius:3px; font-size:0.75em; margin-right:10px; flex-shrink: 0;"
          )
        },
        shiny::tags$span(
          paste0(
            substring(gsub("<[^>]+>", "", row$message_text), 1, 40),
            "..."
          ),
          style = "white-space: nowrap; overflow: hidden; text-overflow: ellipsis;"
        )
      ),
      shiny::tags$div(
        style = "padding: 15px 5px 5px 5px; border-top: 1px solid #dcdcdc; margin-top: 10px;",
        shiny::HTML(row$message_text),
        shiny::tags$p(
          style = "font-size: 0.8em; color: #505a5f; margin-top: 10px;",
          paste(
            "Posted by:",
            row$ad_username,
            "|",
            format(row$message_date, "%d %b %H:%M")
          )
        )
      )
    )
  })

  bslib::card(
    full_screen = TRUE,
    height = "fit-content",
    style = "max-height: 600px; display: flex; flex-direction: column;",
    bslib::card_header("System News & Alerts"),
    bslib::card_body(
      style = "overflow-y: auto; padding: 10px;",
      shiny::tagList(news_items)
    )
  )
}

#' Create a Shiny HTML Link
#'
#' Generates an HTML anchor tag for use in Shiny UI, automatically appending
#' `" (external)"` for links outside `.gov.uk` and internal Posit Connect paths.
#'
#' @param url Character scalar. Target URL. Returns `NULL` if missing or empty.
#' @param text Character scalar. Link display text.
#' @param target Character scalar. Anchor `target` attribute. Defaults to `"_blank"`.
#'
#' @return An `htmltools::tags$a` element, or `NULL` if `url` is invalid.
#' @seealso [ui_chrome_links()]
#' @export
#' @examples
#' ui_chrome_link("https://www.gov.uk", "GOV.UK")
ui_chrome_link <- function(url, text, target = "_blank") {
  if (is.null(url) || is.na(url) || !nzchar(trimws(url))) {
    return(NULL)
  }

  if (!grepl("^http[s]?://", url)) {
    url <- paste0("http://", url)
  }

  is_external <- !grepl("\\.gov\\.uk", url) &&
    !grepl("positconnect(-pp)?/rsc", url)

  external_note <- if (is_external) " (external)" else ""

  htmltools::tags$a(
    href = url,
    target = target,
    paste0(text, external_note)
  )
}

#' Create Multiple Shiny HTML Links
#'
#' Generates a named list of Shiny HTML anchor tags from a named character
#' vector of URLs via [ui_chrome_link()].
#'
#' @param urls Named character vector where names are display labels and values
#'   are URLs.
#'
#' @return A named `list` of `htmltools::tags$a` elements.
#' @seealso [ui_chrome_link()]
#' @export
#' @examples
#' ui_chrome_links(
#'   c("DfE" = "https://www.gov.uk/government/organisations/department-for-education")
#' )
ui_chrome_links <- function(urls) {
  stats::setNames(
    lapply(names(urls), function(nm) ui_chrome_link(urls[[nm]], text = nm)),
    names(urls)
  )
}
