# ==============================================================================
# File: R/utils-telemetry.R
# Purpose: High-level clickstream and page-view telemetry wrappers
#
# Functions:
#   - log_page_view()   : Record an internal page or tab navigation event
#   - log_user_action() : Record a targeted UI element interaction event
#
# Dependencies: shiny, internal (db_analytics_insert, utils_get_app_id, utils_resolve_env_id)
# ==============================================================================

#' Record a Page View Interaction
#'
#' High-level wrapper tracking internal page switches (tabs, menus) into
#' `[app_analytics]` via [db_analytics_insert()].
#'
#' @param user_id Integer scalar. The executing session profile key.
#' @param page_name Character scalar. Target display location context.
#' @return `NULL`, invisibly.
#' @seealso [log_user_action()], [db_analytics_insert()]
#' @export
log_page_view <- function(user_id, page_name) {
  log_event("Starting log_page_view orchestrator", debug = TRUE)
  on.exit(log_event("Finished log_page_view orchestrator"), add = TRUE)

  shiny::req(user_id, page_name)

  uid <- as.integer(user_id)
  app_id <- as.integer(utils_get_app_id())
  env_id <- as.integer(utils_resolve_env_id())

  log_event(
    sprintf(
      "Logging view event for user_id %d on page '%s' under app %d",
      uid,
      page_name,
      app_id
    ),
    debug = TRUE
  )

  db_analytics_insert(
    user_id = uid,
    page_name = page_name,
    action_type = "View",
    action_sub_type = "Tab Switch",
    app_id = app_id,
    env_id = env_id
  )

  invisible(NULL)
}

#' Record a Target User Event UI Click
#'
#' High-level wrapper tracking custom actions like download activations or
#' filter fires into `[app_analytics]` via [db_analytics_insert()].
#'
#' @param user_id Integer scalar. The executing session profile key.
#' @param page_name Character scalar. Source location visibility frame.
#' @param action_type Character scalar. Standard tracking verb (e.g., `"Click"`, `"Download"`).
#' @param element_id Character scalar. Specific element identifier token.
#' @return `NULL`, invisibly.
#' @seealso [log_page_view()], [db_analytics_insert()]
#' @export
log_user_action <- function(user_id, page_name, action_type, element_id) {
  log_event("Starting log_user_action orchestrator", debug = TRUE)
  on.exit(log_event("Finished log_user_action orchestrator"), add = TRUE)

  shiny::req(user_id, page_name, action_type, element_id)

  uid <- as.integer(user_id)
  app_id <- as.integer(utils_get_app_id())
  env_id <- as.integer(utils_resolve_env_id())

  log_event(
    sprintf(
      "Logging UI action [%s] on element '%s' (Page: '%s') for user_id %d",
      action_type,
      element_id,
      page_name,
      uid
    ),
    debug = TRUE
  )

  db_analytics_insert(
    user_id = uid,
    page_name = page_name,
    action_type = action_type,
    action_sub_type = element_id,
    app_id = app_id,
    env_id = env_id
  )

  invisible(NULL)
}
