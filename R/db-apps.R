# ==============================================================================
# File: R/db-apps.R
# Purpose: Centralised Admin & App Directory Database Helpers
# ==============================================================================

#' Retrieve All Registered Apps
#'
#' Queries `[app_list]` within `utils_resolve_schema("db_schema_01sr")`,
#' ordered alphabetically by `app_name`.
#'
#' @return A `data.frame` of registered applications.
#' @export
db_get_all_apps <- function() {
  conn <- sql_manager("dit")
  on.exit(try(DBI::dbDisconnect(conn), silent = TRUE), add = TRUE)

  query <- glue::glue_sql(
    "SELECT
        [app_id], [app_name], [app_url], [app_active],
        [version], [team], [update_cycle]
     FROM {utils_resolve_schema('db_schema_01sr')}.[app_list]
     ORDER BY [app_name];",
    .con = conn
  )
  utils_db_get_query(conn, query)
}

#' Upsert Application Details
#'
#' Inserts a new application row into `[app_list]` when `app_id` is `NULL`,
#' `NA`, or empty, or updates the existing row otherwise.
#'
#' @param app_id Optional integer scalar. Existing `app_id` to update, or `NULL`
#'   to insert a new application.
#' @param app_name Character scalar. Application display name.
#' @param app_url Character scalar. Application URL.
#' @param app_active Integer or logical scalar. Active status flag (`1`/`0`).
#' @param version Character scalar. Application version string.
#' @param team Character scalar. Owning team name.
#' @param division Optional character scalar. Retained for legacy callers.
#' @param update_cycle Character scalar. Update frequency description.
#' @param user_id Integer scalar. Canonical `user_id` of the acting user.
#'
#' @return Integer scalar count of rows affected.
#' @export
db_save_app <- function(
  app_id = NULL,
  app_name,
  app_url,
  app_active,
  version,
  team,
  division = NULL,
  update_cycle,
  user_id
) {
  conn <- sql_manager("dit")
  on.exit(try(DBI::dbDisconnect(conn), silent = TRUE), add = TRUE)

  if (is.null(app_id) || is.na(app_id) || identical(as.character(app_id), "")) {
    query <- glue::glue_sql(
      "INSERT INTO {utils_resolve_schema('db_schema_01sr')}.[app_list]
         ([app_name], [app_url], [app_active], [version], [team], [update_cycle], [created_by], [created_date])
       VALUES
         ({app_name}, {app_url}, {as.integer(app_active)}, {version}, {team}, {update_cycle}, {as.integer(user_id)}, SYSUTCDATETIME());",
      .con = conn
    )
  } else {
    query <- glue::glue_sql(
      "UPDATE {utils_resolve_schema('db_schema_01sr')}.[app_list]
       SET [app_name] = {app_name},
           [app_url] = {app_url},
           [app_active] = {as.integer(app_active)},
           [version] = {version},
           [team] = {team},
           [update_cycle] = {update_cycle},
           [modified_by] = {as.integer(user_id)},
           [modified_date] = SYSUTCDATETIME()
       WHERE [app_id] = {as.integer(app_id)};",
      .con = conn
    )
  }
  utils_db_execute(conn, query)
}

#' Retrieve Maintainers for an App
#'
#' @param app_id Integer scalar. Target application ID.
#' @return A `data.frame` of maintainers joined with `[users]`.
#' @export
db_get_app_maintainers <- function(app_id) {
  shiny::req(app_id)
  conn <- sql_manager("dit")
  on.exit(try(DBI::dbDisconnect(conn), silent = TRUE), add = TRUE)

  query <- glue::glue_sql(
    "SELECT
        m.[id], m.[app_id], m.[user_id], m.[is_primary],
        u.[username], u.[email]
     FROM {utils_resolve_schema('db_schema_01sr')}.[app_maintainers] m
     INNER JOIN {utils_resolve_schema('db_schema_01sr')}.[users] u ON m.[user_id] = u.[user_id]
     WHERE m.[app_id] = {as.integer(app_id)};",
    .con = conn
  )
  utils_db_get_query(conn, query)
}

#' Add App Maintainer
#'
#' @param app_id Integer scalar. Target application ID.
#' @param user_id Integer scalar. Canonical `user_id` of the maintainer.
#' @param is_primary Integer scalar. `1` for primary maintainer, `0` otherwise.
#' @param created_by Integer scalar. Canonical `user_id` of the creator.
#'
#' @return Integer scalar count of rows affected.
#' @export
db_add_app_maintainer <- function(
  app_id,
  user_id,
  is_primary = 1,
  created_by = 1
) {
  conn <- sql_manager("dit")
  on.exit(try(DBI::dbDisconnect(conn), silent = TRUE), add = TRUE)

  query <- glue::glue_sql(
    "INSERT INTO {utils_resolve_schema('db_schema_01sr')}.[app_maintainers]
       ([app_id], [user_id], [is_primary], [created_by], [created_date])
     VALUES
       ({as.integer(app_id)}, {as.integer(user_id)}, {as.integer(is_primary)}, {as.integer(created_by)}, SYSUTCDATETIME());",
    .con = conn
  )
  utils_db_execute(conn, query)
}

#' Remove App Maintainer
#'
#' @param maintainer_id Integer scalar. Primary key `id` of the `[app_maintainers]` row.
#' @return Integer scalar count of rows affected.
#' @export
db_delete_app_maintainer <- function(maintainer_id) {
  conn <- sql_manager("dit")
  on.exit(try(DBI::dbDisconnect(conn), silent = TRUE), add = TRUE)

  query <- glue::glue_sql(
    "DELETE FROM {utils_resolve_schema('db_schema_01sr')}.[app_maintainers]
     WHERE [id] = {as.integer(maintainer_id)};",
    .con = conn
  )
  utils_db_execute(conn, query)
}

#' Upsert Portal Message
#'
#' @param message_id Optional integer scalar. Existing `message_id` to update,
#'   or `NULL` to insert a new message.
#' @param app_id Integer scalar. Target application ID (`1` for global).
#' @param message_text Character scalar. Message body (HTML permitted).
#' @param priority Integer scalar. Display priority. Defaults to `2`.
#' @param is_active Integer or logical scalar. Visibility flag (`1`/`0`). Defaults to `1`.
#' @param user_id Integer scalar. Canonical `user_id` of the author. Defaults to `1`.
#'
#' @return Integer scalar count of rows affected.
#' @export
db_save_portal_message <- function(
  message_id = NULL,
  app_id,
  message_text,
  priority = 2,
  is_active = 1,
  user_id = 1
) {
  conn <- sql_manager("dit")
  on.exit(try(DBI::dbDisconnect(conn), silent = TRUE), add = TRUE)

  if (
    is.null(message_id) ||
      is.na(message_id) ||
      identical(as.character(message_id), "")
  ) {
    query <- glue::glue_sql(
      "INSERT INTO {utils_resolve_schema('db_schema_01sr')}.[portal_messages]
         ([app_id], [message_text], [priority], [is_active], [user_id], [message_date], [created_on])
       VALUES
         ({as.integer(app_id)}, {message_text}, {as.integer(priority)}, {as.integer(is_active)}, {as.integer(user_id)}, SYSUTCDATETIME(), SYSUTCDATETIME());",
      .con = conn
    )
  } else {
    query <- glue::glue_sql(
      "UPDATE {utils_resolve_schema('db_schema_01sr')}.[portal_messages]
       SET [app_id] = {as.integer(app_id)},
           [message_text] = {message_text},
           [priority] = {as.integer(priority)},
           [is_active] = {as.integer(is_active)}
       WHERE [message_id] = {as.integer(message_id)};",
      .con = conn
    )
  }
  utils_db_execute(conn, query)
}

#' Delete Portal Message
#'
#' @param message_id Integer scalar. Primary key `message_id` to delete.
#' @return Integer scalar count of rows affected.
#' @export
db_delete_portal_message <- function(message_id) {
  conn <- sql_manager("dit")
  on.exit(try(DBI::dbDisconnect(conn), silent = TRUE), add = TRUE)

  query <- glue::glue_sql(
    "DELETE FROM {utils_resolve_schema('db_schema_01sr')}.[portal_messages]
     WHERE [message_id] = {as.integer(message_id)};",
    .con = conn
  )
  utils_db_execute(conn, query)
}
