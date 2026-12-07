# ==============================================================================
# File: R/db-audit.R
# Purpose: Database query and mutation functions for Centralised Audit Logs
#
# Functions:
#   - db_audit_get_all() : Fetch system audit log entries (optionally filtered)
#   - db_audit_insert()  : Insert a centralised system audit log entry
#
# Dependencies: DBI, glue, internal
# ==============================================================================

#' Fetch centralised system audit log entries
#'
#' Retrieves data-mutation audit records from `[audit_logs]`, ordered most
#' recent first. Optionally filters to a specific `app_id` and/or
#' `target_table`.
#'
#' @details
#' Queries `[audit_logs]` within the schema resolved by
#' `utils_resolve_schema("db_schema_01sr")`.
#'
#' @section Side Effects:
#' \itemize{
#'   \item Opens and closes a database connection via [sql_manager()]
#'   \item Writes debug start/completion entries and error logs via [log_event()]
#' }
#'
#' @param app_id Optional integer scalar. Application identifier used to filter
#'   results. If `NULL` (default), returns audit logs across all applications.
#' @param target_table Optional character scalar. Physical database table name
#'   used to filter results. If `NULL` (default), returns logs for all tables.
#' @param conn_name Character scalar. Database configuration alias passed to
#'   [sql_manager()]. Defaults to `"dit"`.
#'
#' @return A `data.frame` ordered by `created_date` descending with 8 columns,
#'   or `NULL` on invalid input or database error:
#'   \describe{
#'     \item{`app_id`}{Integer. Originating application ID.}
#'     \item{`user_id`}{Integer. Canonical user ID who executed the action.}
#'     \item{`env_id`}{Integer. Hosting environment identifier (`1` = live, `2` = test, `3` = beta, `4` = dev).}
#'     \item{`action_type`}{Character. Action classification (e.g., `"INSERT"`, `"UPDATE"`, `"DELETE"`).}
#'     \item{`target_table`}{Character. Physical database table altered.}
#'     \item{`record_id`}{Character. Altered row primary key (`NA` if not record-scoped).}
#'     \item{`action_summary`}{Character. Narrative log detailing the change.}
#'     \item{`created_date`}{POSIXct. UTC timestamp when the audit entry was written.}
#'   }
#'
#' @family audit database functions
#' @seealso [db_audit_insert()], [sql_manager()], [utils_resolve_schema()]
#'
#' @export
#' @examples
#' \dontrun{
#' all_logs <- db_audit_get_all()
#' app_logs <- db_audit_get_all(app_id = 1L, target_table = "user_role_assignments")
#' }
db_audit_get_all <- function(
  app_id = NULL,
  target_table = NULL,
  conn_name = "dit"
) {
  fn_name <- as.character(match.call()[[1]])
  log_event(paste("Starting", fn_name), debug = TRUE)
  on.exit(log_event(paste("Finished", fn_name)), add = TRUE)

  aid <- NULL
  if (!is.null(app_id)) {
    aid <- suppressWarnings(as.integer(app_id))
    if (length(aid) != 1L || is.na(aid)) {
      log_event(paste0(fn_name, " failed: invalid app_id"), type = 2)
      return(NULL)
    }
  }

  tbl <- NULL
  if (!is.null(target_table)) {
    if (
      !is.character(target_table) ||
        length(target_table) != 1L ||
        is.na(target_table) ||
        !nzchar(trimws(target_table))
    ) {
      log_event(paste0(fn_name, " failed: invalid target_table"), type = 2)
      return(NULL)
    }
    tbl <- trimws(target_table)
  }

  schema <- utils_resolve_schema("db_schema_01sr")

  tryCatch(
    {
      conn <- sql_manager(conn_name)
      on.exit(try(DBI::dbDisconnect(conn), silent = TRUE), add = TRUE)

      conditions <- character()
      if (!is.null(aid)) {
        conditions <- c(
          conditions,
          glue::glue_sql("[app_id] = {aid}", .con = conn)
        )
      }
      if (!is.null(tbl)) {
        conditions <- c(
          conditions,
          glue::glue_sql("[target_table] = {tbl}", .con = conn)
        )
      }

      where_sql <- if (length(conditions) > 0L) {
        glue::glue_sql(
          "WHERE {DBI::SQL(paste(conditions, collapse = ' AND '))}",
          .con = conn
        )
      } else {
        DBI::SQL("")
      }

      query <- glue::glue_sql(
        "
        SELECT
          [app_id],
          [user_id],
          [env_id],
          [action_type],
          [target_table],
          [record_id],
          [action_summary],
          [created_date]
        FROM {`schema`}.[audit_logs]
        {where_sql}
        ORDER BY [created_date] DESC;
        ",
        .con = conn
      )

      utils_db_get_query(conn, query)
    },
    error = function(e) {
      log_event(paste0(fn_name, " failed: ", e$message), type = 2)
      NULL
    }
  )
}

#' Insert a centralised system audit log entry
#'
#' Records a data-mutation audit event into `[audit_logs]`, capturing the
#' originating application, environment, user, target table, optional record
#' identifier, and narrative summary.
#'
#' @details
#' Defaults `app_id` via [utils_get_app_id()] and `env_id` via
#' [utils_resolve_env_id()], then inserts into `[audit_logs]` within
#' `utils_resolve_schema("db_schema_01sr")` with `created_date = SYSUTCDATETIME()`.
#' Supports passing an existing `DBIConnection` via `conn`.
#'
#' @section Side Effects:
#' \itemize{
#'   \item Inserts a row into `[audit_logs]`
#'   \item Opens and closes a database connection via [sql_manager()] when `conn` is `NULL`
#'   \item Writes debug start/completion entries and error logs via [log_event()]
#' }
#'
#' @param user_id Integer scalar. Canonical user ID executing the action.
#' @param action_type Character scalar. Action classification (e.g.,
#'   `"INSERT"`, `"UPDATE"`, `"DELETE"`).
#' @param target_table Character scalar. Physical database table altered.
#' @param action_summary Character scalar. Narrative log detailing the change.
#' @param record_id Optional character or integer scalar. Primary key tracking
#'   the altered row. Defaults to `NULL` (stored as SQL `NULL`).
#' @param app_id Integer scalar. Application ID scope. Defaults to [utils_get_app_id()].
#' @param env_id Integer scalar. Hosting environment ID (`1` = live, `2` = test,
#'   `3` = beta, `4` = dev). Defaults to [utils_resolve_env_id()].
#' @param conn Optional `DBIConnection` object. If `NULL` (default), a new
#'   connection is opened via [sql_manager()] and closed on exit.
#' @param conn_name Character scalar. Database configuration alias passed to
#'   [sql_manager()] when `conn` is `NULL`. Defaults to `"dit"`.
#'
#' @return Integer scalar indicating the number of rows affected (`1L` on
#'   success, `0L` on validation failure or database error).
#'
#' @family audit database functions
#' @seealso [db_audit_get_all()], [utils_get_app_id()], [utils_resolve_env_id()]
#'
#' @export
#' @examples
#' \dontrun{
#' db_audit_insert(
#'   user_id = 42L,
#'   action_type = "UPDATE",
#'   target_table = "tracker",
#'   record_id = 105L,
#'   action_summary = "Updated decision status to Approved"
#' )
#' }
db_audit_insert <- function(
  user_id,
  action_type,
  target_table,
  action_summary,
  record_id = NULL,
  app_id = utils_get_app_id(),
  env_id = utils_resolve_env_id(),
  conn = NULL,
  conn_name = "dit"
) {
  fn_name <- as.character(match.call()[[1]])
  log_event(paste("Starting", fn_name), debug = TRUE)
  on.exit(log_event(paste("Finished", fn_name)), add = TRUE)

  uid <- suppressWarnings(as.integer(user_id))
  aid <- suppressWarnings(as.integer(app_id))
  eid <- suppressWarnings(as.integer(env_id))

  if (
    length(uid) != 1L ||
      is.na(uid) ||
      length(aid) != 1L ||
      is.na(aid) ||
      length(eid) != 1L ||
      is.na(eid) ||
      !is.character(action_type) ||
      length(action_type) != 1L ||
      is.na(action_type) ||
      !nzchar(trimws(action_type)) ||
      !is.character(target_table) ||
      length(target_table) != 1L ||
      is.na(target_table) ||
      !nzchar(trimws(target_table)) ||
      !is.character(action_summary) ||
      length(action_summary) != 1L ||
      is.na(action_summary) ||
      !nzchar(trimws(action_summary))
  ) {
    log_event(paste0(fn_name, " failed: invalid required parameters"), type = 2)
    return(0L)
  }

  schema <- utils_resolve_schema("db_schema_01sr")

  tryCatch(
    {
      if (is.null(conn)) {
        conn <- sql_manager(conn_name)
        on.exit(try(DBI::dbDisconnect(conn), silent = TRUE), add = TRUE)
      }

      safe_record_sql <- if (
        !is.null(record_id) && length(record_id) == 1L && !is.na(record_id)
      ) {
        as.character(record_id)
      } else {
        DBI::SQL("NULL")
      }

      query <- glue::glue_sql(
        "
        INSERT INTO {`schema`}.[audit_logs] (
          [app_id],
          [user_id],
          [env_id],
          [action_type],
          [target_table],
          [record_id],
          [action_summary],
          [created_date]
        )
        VALUES (
          {aid},
          {uid},
          {eid},
          {action_type},
          {target_table},
          {safe_record_sql},
          {action_summary},
          SYSUTCDATETIME()
        );
        ",
        .con = conn
      )

      as.integer(utils_db_execute(conn, query))
    },
    error = function(e) {
      log_event(paste0(fn_name, " failed: ", e$message), type = 2)
      0L
    }
  )
}
