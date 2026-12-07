# ==============================================================================
# File: R/utils-log.R
# Purpose: Application event logging and legacy database transaction logging
#
# Functions:
#   - log_event()       : Write timestamped log entries to file and console
#   - log_summary()     : Deprecated wrapper pointing to log_event()
#   - log_transaction() : Insert a record into [transaction_table]
#
# Dependencies: DBI, glue, utils, internal (get_config, sql_manager, utils_*)
# ==============================================================================

#' Log an Event Message
#'
#' Writes a timestamped log message to file and optionally to the console.
#'
#' @param message Character scalar. Message to log.
#' @param type Integer scalar. Default `0` = Info, `1` = Warning, `2` = Error.
#' @param debug Logical. If `TRUE`, message is only logged when `debug_toggle`
#'   is enabled.
#'
#' @details
#' Logging behaviour is controlled via the configuration returned by
#' [get_config()]. The following fields are used:
#' \itemize{
#'   \item \code{logging$enabled} – master switch for all logging
#'   \item \code{logging$debug_toggle} – enables debug-level messages
#'   \item \code{logging$log_path} – file path for log output
#'   \item \code{logging$log_to_console} – whether to also print to console
#' }
#'
#' If logging is disabled, the function exits silently.
#'
#' @section Side Effects:
#' \itemize{
#'   \item Writes log entries to a file
#'   \item Creates log directories if required
#'   \item Optionally writes to console output
#' }
#'
#' @return Invisibly returns `NULL`.
#'
#' @seealso [get_config()]
#'
#' @export
log_event <- function(message, type = 0, debug = FALSE) {
  cfg <- get_config()
  log_cfg <- cfg$logging %||% list(enabled = FALSE)

  # ---- master switch ----
  if (!isTRUE(log_cfg$enabled)) {
    return(invisible(NULL))
  }

  # ---- debug filter ----
  if (isTRUE(debug) && !isTRUE(log_cfg$debug_toggle)) {
    return(invisible(NULL))
  }

  log_path <- log_cfg$log_path %||% "logs/events.log"

  if (!dir.exists(dirname(log_path))) {
    dir.create(dirname(log_path), recursive = TRUE, showWarnings = FALSE)
  }

  timestamp <- format(Sys.time(), "%Y-%m-%d %H:%M:%S")

  # Plain text level for disk logs
  level_plain <- switch(
    as.character(type),
    "1" = "Warning",
    "2" = "Error",
    "Info"
  )

  # Colored level for Posit Connect / terminal output
  level_styled <- switch(
    as.character(type),
    "1" = "\033[33mWarning\033[0m",
    "2" = "\033[1;31mError\033[0m",
    "\033[36mInfo\033[0m"
  )

  # 1. Write clean plaintext to file
  file_line <- sprintf("[%s][%s] %s", timestamp, level_plain, message)
  write(file_line, file = log_path, append = TRUE)

  # 2. Write colorized output to console
  if (isTRUE(log_cfg$log_to_console)) {
    console_line <- sprintf(
      "[\033[90m%s\033[0m][%s] %s",
      timestamp,
      level_styled,
      message
    )
    cat(console_line, "\n")
    utils::flush.console()
  }

  invisible(NULL)
}

#' Deprecated Summary Logger
#'
#' This function is deprecated. Use [log_event()] instead.
#'
#' @param ... Ignored.
#'
#' @return Invisibly returns `NULL`.
#'
#' @export
log_summary <- function(...) {
  .Deprecated(
    new = "log_event",
    package = "dauPortalTools",
    msg = "log_summary() is deprecated; use log_event() instead."
  )
  invisible(NULL)
}

#' Log a Transaction to the Database
#'
#' Inserts a transaction record into `[transaction_table]` and logs a
#' corresponding event message via [log_event()].
#'
#' @param action Character scalar. Description of the action performed.
#' @param record_id Integer or `NULL`. Identifier of the affected record.
#' @param record_type Character scalar. Type of record affected.
#' @param performed_by Character or integer scalar. User performing the action.
#' @param status Character scalar. Outcome of the action (e.g., `"Success"` or `"Failure"`).
#' @param notes Character scalar. Additional context or details. Defaults to `""`.
#' @param conn_name Character scalar. Database configuration alias passed to
#'   [sql_manager()]. Defaults to `"dit"`.
#'
#' @details
#' Inserts into `[transaction_table]` within `utils_resolve_schema("db_schema_01a")`
#' using `SYSUTCDATETIME()` for `performed_on` and `created_on`.
#'
#' @section Side Effects:
#' \itemize{
#'   \item Inserts a row into `[transaction_table]`
#'   \item Opens and closes a database connection via [sql_manager()]
#'   \item Writes log entries via [log_event()]
#' }
#'
#' @return Logical scalar (invisibly). `TRUE` on success, `FALSE` on failure.
#'
#' @examples
#' \dontrun{
#' log_transaction(
#'   action = "Update Delivery Officer",
#'   record_id = 123L,
#'   record_type = "wn_records",
#'   performed_by = "bsmith7",
#'   status = "Success",
#'   notes = "Updated delivery officer"
#' )
#' }
#'
#' @seealso [log_event()], [db_audit_insert()]
#'
#' @export
log_transaction <- function(
  action,
  record_id = NULL,
  record_type,
  performed_by,
  status,
  notes = "",
  conn_name = "dit"
) {
  fn_name <- as.character(match.call()[[1]])
  log_event(paste("Starting", fn_name), debug = TRUE)
  on.exit(log_event(paste("Finished", fn_name)), add = TRUE)

  tryCatch(
    {
      app_id <- as.integer(utils_get_app_id())
      schema <- utils_resolve_schema("db_schema_01a")

      conn <- sql_manager(conn_name)
      on.exit(try(DBI::dbDisconnect(conn), silent = TRUE), add = TRUE)

      rec_sql <- if (
        is.null(record_id) || length(record_id) == 0L || is.na(record_id)
      ) {
        DBI::SQL("NULL")
      } else {
        record_id
      }

      query <- glue::glue_sql(
        "
        INSERT INTO {`schema`}.[transaction_table] (
          [app_id],
          [action],
          [record_id],
          [record_type],
          [performed_by],
          [performed_on],
          [status],
          [notes],
          [created_on]
        ) VALUES (
          {app_id},
          {action},
          {rec_sql},
          {record_type},
          {as.character(performed_by)},
          SYSUTCDATETIME(),
          {status},
          {notes},
          SYSUTCDATETIME()
        );
        ",
        .con = conn
      )

      utils_db_execute(conn, query)

      log_event(
        glue::glue(
          "[{status}] {action} on {record_type} (ID: {record_id %||% 'N/A'})"
        )
      )

      invisible(TRUE)
    },
    error = function(e) {
      log_event(
        glue::glue("Transaction logging failed: {e$message}"),
        type = 2
      )
      invisible(FALSE)
    }
  )
}
