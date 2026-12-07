# ==============================================================================
# File: R/db-ru-events.R
# Purpose: Database query and mutation functions for RISE U Events & Catalogs
#
# Functions:
#   - db_ru_events_get_all()                 : Fetch all polymorphic event records
#   - db_ru_events_get_filtered()            : Fetch event records filtered by ID, entity, or type
#   - db_ru_events_insert()                  : Insert a new point-in-time event record
#   - db_ru_events_update()                  : Update an existing operational event record
#   - db_ru_events_get_types()               : Fetch event types catalog
#   - db_ru_events_insert_type()             : Insert a new event type option
#   - db_ru_events_update_type()             : Update an existing event type catalog entry
#   - db_ru_events_get_master()              : Fetch metadata profile for an event type ID
#   - db_ru_events_get_sub_varieties()       : Fetch registered event sub-varieties
#   - db_ru_events_insert_sub_variety()      : Insert a new event sub-variety entry
#   - db_ru_events_get_actions()             : Fetch custom event action field blueprints
#   - db_ru_events_insert_action()           : Insert a custom event action field blueprint
#   - db_ru_events_get_action_responses()    : Fetch action blueprints paired with responses
#   - db_ru_events_upsert_action_response()  : Upsert an event action response value
#   - (Plus deprecation stubs for legacy function names)
#
# Dependencies: DBI, glue, shiny, internal
# ==============================================================================

#' Fetch all RISE U event records
#'
#' Retrieves all rows from `[ru_events]` joined with `[ru_event_types]` and
#' `[ru_event_sub_varieties]`, ordered by event date and creation date
#' descending.
#'
#' @details
#' Queries `[ru_events]`, `[ru_event_types]`, and `[ru_event_sub_varieties]`
#' within the schema resolved by `utils_resolve_schema("db_schema_01r")`.
#'
#' @section Side Effects:
#' \itemize{
#'   \item Opens and closes a database connection via [sql_manager()]
#'   \item Writes debug start/completion entries and error logs via [log_event()]
#' }
#'
#' @param conn_name Character scalar. Database configuration alias passed to
#'   [sql_manager()]. Defaults to `"dit"`.
#'
#' @return A `data.frame` (or `tibble`, depending on [utils_db_get_query()])
#'   of event records, or `NULL` if a database connection or query error occurs:
#'   \describe{
#'     \item{`ruev_id`}{Integer. Primary key event identifier.}
#'     \item{`ruevt_id`}{Integer. Event type identifier.}
#'     \item{`ruesv_id`}{Integer. Event sub-variety identifier.}
#'     \item{`ruev_entity_type`}{Character. Target entity category (e.g., `"Trust"`, `"School"`).}
#'     \item{`ruev_entity_id`}{Character. Target entity identifier.}
#'     \item{`ruev_date`}{Date. Scheduled or recorded event date.}
#'     \item{`ruev_completed`}{Integer or logical. Completion flag.}
#'     \item{`ruev_summary_notes`}{Character. Summary notes for the event.}
#'     \item{`created_date`}{POSIXct. Timestamp when created.}
#'     \item{`created_by`}{Character or integer. Creator identifier.}
#'     \item{`modified_date`}{POSIXct. Timestamp when last updated.}
#'     \item{`modified_by`}{Character or integer. Modifier identifier.}
#'     \item{`event_type_name`}{Character. Event type name from `[ru_event_types]`.}
#'     \item{`event_sub_variety_name`}{Character. Sub-variety name from `[ru_event_sub_varieties]`.}
#'   }
#'
#' @family ru_events database functions
#' @seealso [db_ru_events_get_filtered()], [db_ru_events_insert()],
#'   [db_ru_events_update()], [sql_manager()]
#'
#' @export
#' @examples
#' \dontrun{
#' all_events <- db_ru_events_get_all()
#' }
db_ru_events_get_all <- function(conn_name = "dit") {
  fn_name <- as.character(match.call()[[1]])
  log_event(paste("Starting", fn_name), debug = TRUE)
  on.exit(log_event(paste("Finished", fn_name)), add = TRUE)

  schema <- utils_resolve_schema("db_schema_01r")

  tryCatch(
    {
      conn <- sql_manager(conn_name)
      on.exit(try(DBI::dbDisconnect(conn), silent = TRUE), add = TRUE)

      query <- glue::glue_sql(
        "
        SELECT
          e.[ruev_id],
          e.[ruevt_id],
          e.[ruesv_id],
          e.[ruev_entity_type],
          e.[ruev_entity_id],
          e.[ruev_date],
          e.[ruev_completed],
          e.[ruev_summary_notes],
          e.[created_date],
          e.[created_by],
          e.[modified_date],
          e.[modified_by],
          t.[ruevt_name]  AS [event_type_name],
          sv.[ruesv_name] AS [event_sub_variety_name]
        FROM {`schema`}.[ru_events] e
        LEFT JOIN {`schema`}.[ru_event_types] t
          ON e.[ruevt_id] = t.[ruevt_id]
        LEFT JOIN {`schema`}.[ru_event_sub_varieties] sv
          ON e.[ruesv_id] = sv.[ruesv_id]
        ORDER BY e.[ruev_date] DESC, e.[created_date] DESC;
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

#' Fetch filtered RISE U event registry records
#'
#' Pulls event interaction rows from `[ru_events]` matching optional filters on
#' `ruev_id`, `entity_id`, and `entity_type`, joined with event type and
#' sub-variety names.
#'
#' @details
#' Queries `[ru_events]`, `[ru_event_types]`, and `[ru_event_sub_varieties]`
#' within `utils_resolve_schema("db_schema_01r")`. Casts `e.[ruev_entity_id]`
#' to `VARCHAR(50)` when filtering by `entity_id`.
#'
#' @section Side Effects:
#' \itemize{
#'   \item Opens and closes a database connection via [sql_manager()]
#'   \item Writes debug start/completion entries and error logs via [log_event()]
#' }
#'
#' @param ruev_id Optional integer scalar. Filters to a specific event ID.
#' @param entity_id Optional character or integer scalar. Filters to target entity ID.
#' @param entity_type Optional character scalar. Filters to entity type (e.g., `"Trust"`, `"School"`).
#' @param conn_name Character scalar. Database configuration alias passed to
#'   [sql_manager()]. Defaults to `"dit"`.
#'
#' @return A `data.frame` (or `tibble`, depending on [utils_db_get_query()])
#'   of matching event records, or `NULL` on invalid input or database error:
#'   \describe{
#'     \item{`ruev_id`}{Integer. Primary key event identifier.}
#'     \item{`ruevt_id`}{Integer. Event type identifier.}
#'     \item{`ruesv_id`}{Integer. Event sub-variety identifier.}
#'     \item{`ruev_entity_type`}{Character. Target entity category.}
#'     \item{`ruev_entity_id`}{Character. Target entity identifier.}
#'     \item{`ruev_date`}{Date. Event date.}
#'     \item{`ruev_completed`}{Integer or logical. Completion flag.}
#'     \item{`ruev_summary_notes`}{Character. Summary notes.}
#'     \item{`created_date`}{POSIXct. Timestamp when created.}
#'     \item{`created_by`}{Character or integer. Creator identifier.}
#'     \item{`modified_date`}{POSIXct. Timestamp when last updated.}
#'     \item{`modified_by`}{Character or integer. Modifier identifier.}
#'     \item{`event_type_name`}{Character. Event type name.}
#'     \item{`event_sub_variety_name`}{Character. Event sub-variety name.}
#'   }
#'
#' @family ru_events database functions
#' @seealso [db_ru_events_get_all()], [db_ru_events_insert()], [db_ru_events_update()]
#'
#' @export
#' @examples
#' \dontrun{
#' trust_events <- db_ru_events_get_filtered(entity_type = "Trust", entity_id = "1234")
#' }
db_ru_events_get_filtered <- function(
  ruev_id = NULL,
  entity_id = NULL,
  entity_type = NULL,
  conn_name = "dit"
) {
  fn_name <- as.character(match.call()[[1]])
  log_event(paste("Starting", fn_name), debug = TRUE)
  on.exit(log_event(paste("Finished", fn_name)), add = TRUE)

  ev_id <- NULL
  if (!is.null(ruev_id)) {
    ev_id <- suppressWarnings(as.integer(ruev_id))
    if (length(ev_id) != 1L || is.na(ev_id)) {
      log_event(paste0(fn_name, " failed: invalid ruev_id"), type = 2)
      return(NULL)
    }
  }

  eid <- NULL
  if (!is.null(entity_id)) {
    eid <- as.character(entity_id)
    if (length(eid) != 1L || is.na(eid) || !nzchar(trimws(eid))) {
      log_event(paste0(fn_name, " failed: invalid entity_id"), type = 2)
      return(NULL)
    }
  }

  etype <- NULL
  if (!is.null(entity_type)) {
    etype <- as.character(entity_type)
    if (length(etype) != 1L || is.na(etype) || !nzchar(trimws(etype))) {
      log_event(paste0(fn_name, " failed: invalid entity_type"), type = 2)
      return(NULL)
    }
  }

  schema <- utils_resolve_schema("db_schema_01r")

  tryCatch(
    {
      conn <- sql_manager(conn_name)
      on.exit(try(DBI::dbDisconnect(conn), silent = TRUE), add = TRUE)

      conditions <- character()
      if (!is.null(ev_id)) {
        conditions <- c(
          conditions,
          glue::glue_sql("e.[ruev_id] = {ev_id}", .con = conn)
        )
      }
      if (!is.null(eid)) {
        conditions <- c(
          conditions,
          glue::glue_sql(
            "CAST(e.[ruev_entity_id] AS VARCHAR(50)) = {eid}",
            .con = conn
          )
        )
      }
      if (!is.null(etype)) {
        conditions <- c(
          conditions,
          glue::glue_sql("e.[ruev_entity_type] = {etype}", .con = conn)
        )
      }

      where_clause <- if (length(conditions) > 0L) {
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
          e.[ruev_id],
          e.[ruevt_id],
          e.[ruesv_id],
          e.[ruev_entity_type],
          e.[ruev_entity_id],
          e.[ruev_date],
          e.[ruev_completed],
          e.[ruev_summary_notes],
          e.[created_date],
          e.[created_by],
          e.[modified_date],
          e.[modified_by],
          t.[ruevt_name]  AS [event_type_name],
          sv.[ruesv_name] AS [event_sub_variety_name]
        FROM {`schema`}.[ru_events] e
        LEFT JOIN {`schema`}.[ru_event_types] t
          ON e.[ruevt_id] = t.[ruevt_id]
        LEFT JOIN {`schema`}.[ru_event_sub_varieties] sv
          ON e.[ruesv_id] = sv.[ruesv_id]
        {where_clause}
        ORDER BY e.[ruev_date] DESC, e.[created_date] DESC;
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

#' Insert a new point-in-time RISE U event record
#'
#' Inserts a row into `[ru_events]` and returns the generated `ruev_id`.
#'
#' @details
#' Inserts into `[ru_events]` within `utils_resolve_schema("db_schema_01r")`
#' using `OUTPUT INSERTED.[ruev_id]`.
#'
#' @section Side Effects:
#' \itemize{
#'   \item Inserts a row into `[ru_events]`
#'   \item Opens and closes a database connection via [sql_manager()]
#'   \item Writes debug start/completion entries and error logs via [log_event()]
#' }
#'
#' @param event_type_id Integer scalar. Event type ID (`ruevt_id`).
#' @param event_sub_variety_id Integer scalar. Sub-variety ID (`ruesv_id`). Defaults to `0`.
#' @param entity_id Character or integer scalar. Target entity identifier.
#' @param entity_type Character scalar. Target entity category.
#' @param event_date Date or character scalar. Event date.
#' @param summary_notes Optional character scalar. Summary notes. Defaults to `NULL`.
#' @param user_id Optional character or integer scalar. Creator identifier. Defaults to `NULL`.
#' @param conn_name Character scalar. Database configuration alias passed to
#'   [sql_manager()]. Defaults to `"dit"`.
#'
#' @return Integer scalar `ruev_id` of the created event, or `NULL` on error.
#'
#' @family ru_events database functions
#' @seealso [db_ru_events_get_filtered()], [db_ru_events_update()]
#'
#' @export
#' @examples
#' \dontrun{
#' new_id <- db_ru_events_insert(
#'   event_type_id = 1L,
#'   entity_id = "100001",
#'   entity_type = "School",
#'   event_date = Sys.Date()
#' )
#' }
db_ru_events_insert <- function(
  event_type_id,
  event_sub_variety_id = 0,
  entity_id,
  entity_type,
  event_date,
  summary_notes = NULL,
  user_id = NULL,
  conn_name = "dit"
) {
  fn_name <- as.character(match.call()[[1]])
  log_event(paste("Starting", fn_name), debug = TRUE)
  on.exit(log_event(paste("Finished", fn_name)), add = TRUE)

  tid <- suppressWarnings(as.integer(event_type_id))
  svid <- suppressWarnings(as.integer(event_sub_variety_id))
  eid <- if (!missing(entity_id) && !is.null(entity_id)) {
    as.character(entity_id)
  } else {
    NA_character_
  }
  etype <- if (!missing(entity_type) && !is.null(entity_type)) {
    as.character(entity_type)
  } else {
    NA_character_
  }
  edate <- if (!missing(event_date) && !is.null(event_date)) {
    as.character(event_date)
  } else {
    NA_character_
  }

  if (
    length(tid) != 1L ||
      is.na(tid) ||
      length(svid) != 1L ||
      is.na(svid) ||
      length(eid) != 1L ||
      is.na(eid) ||
      !nzchar(trimws(eid)) ||
      length(etype) != 1L ||
      is.na(etype) ||
      !nzchar(trimws(etype)) ||
      length(edate) != 1L ||
      is.na(edate) ||
      !nzchar(trimws(edate))
  ) {
    log_event(paste0(fn_name, " failed: invalid required parameters"), type = 2)
    return(NULL)
  }

  notes_val <- if (
    !is.null(summary_notes) &&
      length(summary_notes) == 1L &&
      !is.na(summary_notes)
  ) {
    as.character(summary_notes)
  } else {
    NA_character_
  }
  uid_val <- if (
    !is.null(user_id) && length(user_id) == 1L && !is.na(user_id)
  ) {
    as.character(user_id)
  } else {
    NA_character_
  }

  schema <- utils_resolve_schema("db_schema_01r")

  tryCatch(
    {
      conn <- sql_manager(conn_name)
      on.exit(try(DBI::dbDisconnect(conn), silent = TRUE), add = TRUE)

      query <- glue::glue_sql(
        "
        INSERT INTO {`schema`}.[ru_events] (
          [ruevt_id],
          [ruesv_id],
          [ruev_entity_id],
          [ruev_entity_type],
          [ruev_date],
          [ruev_summary_notes],
          [created_by]
        )
        OUTPUT INSERTED.[ruev_id]
        VALUES ({tid}, {svid}, {eid}, {etype}, {edate}, {notes_val}, {uid_val});
        ",
        .con = conn
      )

      res <- utils_db_get_query(conn, query)
      if (is.null(res) || nrow(res) == 0L) {
        return(NULL)
      }
      as.integer(res$ruev_id[[1]])
    },
    error = function(e) {
      log_event(paste0(fn_name, " failed: ", e$message), type = 2)
      NULL
    }
  )
}

#' Update an operational RISE U event record
#'
#' Updates event date, completion flag, summary notes, and modification audit
#' fields for a given `ruev_id` in `[ru_events]`.
#'
#' @details
#' Updates `[ru_events]` within `utils_resolve_schema("db_schema_01r")` and sets
#' `[modified_date] = SYSUTCDATETIME()`.
#'
#' @section Side Effects:
#' \itemize{
#'   \item Updates a row in `[ru_events]`
#'   \item Opens and closes a database connection via [sql_manager()]
#'   \item Writes debug start/completion entries and error logs via [log_event()]
#' }
#'
#' @param ruev_id Integer scalar. Primary key event ID (`ruev_id`).
#' @param event_date Date or character scalar. Updated event date.
#' @param is_completed Integer or logical scalar. Completion status flag.
#' @param summary_notes Optional character scalar. Updated summary notes. Defaults to `NULL`.
#' @param user_id Character or integer scalar. Modifier identifier (`modified_by`).
#' @param conn_name Character scalar. Database configuration alias passed to
#'   [sql_manager()]. Defaults to `"dit"`.
#'
#' @return Integer scalar number of affected rows (`0L` on validation failure or error).
#'
#' @family ru_events database functions
#' @seealso [db_ru_events_get_filtered()], [db_ru_events_insert()]
#'
#' @export
#' @examples
#' \dontrun{
#' db_ru_events_update(
#'   ruev_id = 10L,
#'   event_date = Sys.Date(),
#'   is_completed = TRUE,
#'   user_id = "bsmith7"
#' )
#' }
db_ru_events_update <- function(
  ruev_id,
  event_date,
  is_completed,
  summary_notes = NULL,
  user_id,
  conn_name = "dit"
) {
  fn_name <- as.character(match.call()[[1]])
  log_event(paste("Starting", fn_name), debug = TRUE)
  on.exit(log_event(paste("Finished", fn_name)), add = TRUE)

  ev_id <- suppressWarnings(as.integer(ruev_id))
  comp_val <- suppressWarnings(as.integer(is_completed))
  edate <- if (!missing(event_date) && !is.null(event_date)) {
    as.character(event_date)
  } else {
    NA_character_
  }
  uid_val <- if (!missing(user_id) && !is.null(user_id)) {
    as.character(user_id)
  } else {
    NA_character_
  }

  if (
    length(ev_id) != 1L ||
      is.na(ev_id) ||
      length(comp_val) != 1L ||
      is.na(comp_val) ||
      length(edate) != 1L ||
      is.na(edate) ||
      !nzchar(trimws(edate)) ||
      length(uid_val) != 1L ||
      is.na(uid_val) ||
      !nzchar(trimws(uid_val))
  ) {
    log_event(paste0(fn_name, " failed: invalid required parameters"), type = 2)
    return(0L)
  }

  notes_val <- if (
    !is.null(summary_notes) &&
      length(summary_notes) == 1L &&
      !is.na(summary_notes) &&
      nzchar(trimws(as.character(summary_notes)))
  ) {
    as.character(summary_notes)
  } else {
    NA_character_
  }

  schema <- utils_resolve_schema("db_schema_01r")

  tryCatch(
    {
      conn <- sql_manager(conn_name)
      on.exit(try(DBI::dbDisconnect(conn), silent = TRUE), add = TRUE)

      query <- glue::glue_sql(
        "
        UPDATE {`schema`}.[ru_events]
        SET [ruev_date]          = {edate},
            [ruev_completed]     = {comp_val},
            [ruev_summary_notes] = {notes_val},
            [modified_date]      = SYSUTCDATETIME(),
            [modified_by]        = {uid_val}
        WHERE [ruev_id]          = {ev_id};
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

#' Retrieve event types catalog
#'
#' Fetches event type definitions from `[ru_event_types]`, optionally filtered
#' by `ruevt_id`.
#'
#' @details
#' Queries `[ru_event_types]` within `utils_resolve_schema("db_schema_01r")`,
#' ordered alphabetically by `ruevt_name`.
#'
#' @section Side Effects:
#' \itemize{
#'   \item Opens and closes a database connection via [sql_manager()]
#'   \item Writes debug start/completion entries and error logs via [log_event()]
#' }
#'
#' @param ruevt_id Optional integer scalar. Filters to a specific `ruevt_id`.
#' @param conn_name Character scalar. Database configuration alias passed to
#'   [sql_manager()]. Defaults to `"dit"`.
#'
#' @return A `data.frame` (or `tibble`, depending on [utils_db_get_query()])
#'   of event types, or `NULL` on invalid input or database error:
#'   \describe{
#'     \item{`ruevt_id`}{Integer. Primary key event type ID.}
#'     \item{`ruevt_name`}{Character. Event type name.}
#'     \item{`ruevt_description`}{Character. Event type description.}
#'     \item{`created_date`}{POSIXct. Timestamp when created.}
#'     \item{`created_by`}{Character or integer. Creator identifier.}
#'     \item{`modified_date`}{POSIXct. Timestamp when last updated.}
#'     \item{`modified_by`}{Character or integer. Modifier identifier.}
#'   }
#'
#' @family ru_events database functions
#' @seealso [db_ru_events_insert_type()], [db_ru_events_update_type()],
#'   [db_ru_events_get_sub_varieties()]
#'
#' @export
#' @examples
#' \dontrun{
#' event_types <- db_ru_events_get_types()
#' }
db_ru_events_get_types <- function(ruevt_id = NULL, conn_name = "dit") {
  fn_name <- as.character(match.call()[[1]])
  log_event(paste("Starting", fn_name), debug = TRUE)
  on.exit(log_event(paste("Finished", fn_name)), add = TRUE)

  tid <- NULL
  if (!is.null(ruevt_id)) {
    tid <- suppressWarnings(as.integer(ruevt_id))
    if (length(tid) != 1L || is.na(tid)) {
      log_event(paste0(fn_name, " failed: invalid ruevt_id"), type = 2)
      return(NULL)
    }
  }

  schema <- utils_resolve_schema("db_schema_01r")

  tryCatch(
    {
      conn <- sql_manager(conn_name)
      on.exit(try(DBI::dbDisconnect(conn), silent = TRUE), add = TRUE)

      filter_clause <- if (!is.null(tid)) {
        glue::glue_sql("WHERE [ruevt_id] = {tid}", .con = conn)
      } else {
        DBI::SQL("")
      }

      query <- glue::glue_sql(
        "
        SELECT
          [ruevt_id],
          [ruevt_name],
          [ruevt_description],
          [created_date],
          [created_by],
          [modified_date],
          [modified_by]
        FROM {`schema`}.[ru_event_types]
        {filter_clause}
        ORDER BY [ruevt_name] ASC;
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

#' Add a new event type configuration option
#'
#' Inserts a new row into `[ru_event_types]` and returns the generated `ruevt_id`.
#'
#' @details
#' Inserts into `[ru_event_types]` within `utils_resolve_schema("db_schema_01r")`
#' with `created_date = SYSUTCDATETIME()`.
#'
#' @section Side Effects:
#' \itemize{
#'   \item Inserts a row into `[ru_event_types]`
#'   \item Opens and closes a database connection via [sql_manager()]
#'   \item Writes debug start/completion entries and error logs via [log_event()]
#' }
#'
#' @param name Character scalar. Event type name.
#' @param description Optional character scalar. Event type description. Defaults to `NULL`.
#' @param user_id Character or integer scalar. Creator identifier (`created_by`).
#' @param conn_name Character scalar. Database configuration alias passed to
#'   [sql_manager()]. Defaults to `"dit"`.
#'
#' @return Integer scalar `ruevt_id` of the created event type, or `NULL` on error.
#'
#' @family ru_events database functions
#' @seealso [db_ru_events_get_types()], [db_ru_events_update_type()]
#'
#' @export
#' @examples
#' \dontrun{
#' db_ru_events_insert_type(name = "Visit", description = "On-site visit", user_id = "bsmith7")
#' }
db_ru_events_insert_type <- function(
  name,
  description = NULL,
  user_id,
  conn_name = "dit"
) {
  fn_name <- as.character(match.call()[[1]])
  log_event(paste("Starting", fn_name), debug = TRUE)
  on.exit(log_event(paste("Finished", fn_name)), add = TRUE)

  nm <- if (!missing(name) && !is.null(name)) {
    as.character(name)
  } else {
    NA_character_
  }
  uid_val <- if (!missing(user_id) && !is.null(user_id)) {
    as.character(user_id)
  } else {
    NA_character_
  }

  if (
    length(nm) != 1L ||
      is.na(nm) ||
      !nzchar(trimws(nm)) ||
      length(uid_val) != 1L ||
      is.na(uid_val) ||
      !nzchar(trimws(uid_val))
  ) {
    log_event(paste0(fn_name, " failed: invalid required parameters"), type = 2)
    return(NULL)
  }

  desc_val <- if (
    !is.null(description) &&
      length(description) == 1L &&
      !is.na(description) &&
      nzchar(trimws(as.character(description)))
  ) {
    as.character(description)
  } else {
    NA_character_
  }

  schema <- utils_resolve_schema("db_schema_01r")

  tryCatch(
    {
      conn <- sql_manager(conn_name)
      on.exit(try(DBI::dbDisconnect(conn), silent = TRUE), add = TRUE)

      query <- glue::glue_sql(
        "
        INSERT INTO {`schema`}.[ru_event_types] (
          [ruevt_name],
          [ruevt_description],
          [created_date],
          [created_by]
        )
        OUTPUT INSERTED.[ruevt_id]
        VALUES ({nm}, {desc_val}, SYSUTCDATETIME(), {uid_val});
        ",
        .con = conn
      )

      res <- utils_db_get_query(conn, query)
      if (is.null(res) || nrow(res) == 0L) {
        return(NULL)
      }
      as.integer(res$ruevt_id[[1]])
    },
    error = function(e) {
      log_event(paste0(fn_name, " failed: ", e$message), type = 2)
      NULL
    }
  )
}

#' Update an existing event type catalog entry
#'
#' Updates name, description, and modification audit fields for a given
#' `ruevt_id` in `[ru_event_types]`.
#'
#' @details
#' Updates `[ru_event_types]` within `utils_resolve_schema("db_schema_01r")`
#' and sets `[modified_date] = SYSUTCDATETIME()`.
#'
#' @section Side Effects:
#' \itemize{
#'   \item Updates a row in `[ru_event_types]`
#'   \item Opens and closes a database connection via [sql_manager()]
#'   \item Writes debug start/completion entries and error logs via [log_event()]
#' }
#'
#' @param ruevt_id Integer scalar. Primary key event type ID (`ruevt_id`).
#' @param name Character scalar. Updated event type name.
#' @param ruev_id Optional integer scalar. Deprecated alias for ruevt_id
#' @param description Character scalar. Updated description.
#' @param user_id Optional character or integer scalar. Modifier identifier. Defaults to `NULL`.
#' @param conn_name Character scalar. Database configuration alias passed to
#'   [sql_manager()]. Defaults to `"dit"`.
#'
#' @return Integer scalar number of affected rows (`0L` on validation failure or error).
#'
#' @family ru_events database functions
#' @seealso [db_ru_events_get_types()], [db_ru_events_insert_type()]
#'
#' @export
#' @examples
#' \dontrun{
#' db_ru_events_update_type(ruevt_id = 1L, name = "Visit", description = "Updated desc")
#' }
db_ru_events_update_type <- function(
  ruev_id = NULL,
  ruevt_id = NULL,
  name,
  description,
  user_id = NULL,
  conn_name = "dit"
) {
  fn_name <- as.character(match.call()[[1]])
  log_event(paste("Starting", fn_name), debug = TRUE)
  on.exit(log_event(paste("Finished", fn_name)), add = TRUE)

  raw_id <- if (!is.null(ruevt_id)) ruevt_id else ruev_id
  tid <- suppressWarnings(as.integer(raw_id))
  nm <- if (!missing(name) && !is.null(name)) {
    as.character(name)
  } else {
    NA_character_
  }

  if (
    length(tid) != 1L ||
      is.na(tid) ||
      length(nm) != 1L ||
      is.na(nm) ||
      !nzchar(trimws(nm))
  ) {
    log_event(paste0(fn_name, " failed: invalid required parameters"), type = 2)
    return(0L)
  }

  desc_val <- if (
    !missing(description) &&
      !is.null(description) &&
      length(description) == 1L &&
      !is.na(description)
  ) {
    as.character(description)
  } else {
    NA_character_
  }
  uid_val <- if (
    !is.null(user_id) && length(user_id) == 1L && !is.na(user_id)
  ) {
    as.character(user_id)
  } else {
    NA_character_
  }

  schema <- utils_resolve_schema("db_schema_01r")

  tryCatch(
    {
      conn <- sql_manager(conn_name)
      on.exit(try(DBI::dbDisconnect(conn), silent = TRUE), add = TRUE)

      query <- glue::glue_sql(
        "
        UPDATE {`schema`}.[ru_event_types]
        SET [ruevt_name]        = {nm},
            [ruevt_description] = {desc_val},
            [modified_date]     = SYSUTCDATETIME(),
            [modified_by]       = {uid_val}
        WHERE [ruevt_id]        = {tid};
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

#' Retrieve metadata profile for an event type configuration
#'
#' Pulls master profile fields from `[ru_event_types]` for a given event type
#' identifier.
#'
#' @details
#' Queries `[ru_event_types]` within `utils_resolve_schema("db_schema_01r")`.
#'
#' @section Side Effects:
#' \itemize{
#'   \item Opens and closes a database connection via [sql_manager()]
#'   \item Writes debug start/completion entries and error logs via [log_event()]
#' }
#'
#' @param event_master_id Integer scalar. Event type ID (`ruevt_id`).
#' @param conn_name Character scalar. Database configuration alias passed to
#'   [sql_manager()]. Defaults to `"dit"`.
#'
#' @return A `data.frame` (or `tibble`, depending on [utils_db_get_query()])
#'   with 3 columns, or `NULL` on invalid input or database error:
#'   \describe{
#'     \item{`ruevm_id`}{Integer. Mapped from `ruevt_id`.}
#'     \item{`ruevm_name`}{Character. Mapped from `ruevt_name`.}
#'     \item{`ruevm_active`}{Integer. Active status indicator (`1`).}
#'   }
#'
#' @family ru_events database functions
#' @seealso [db_ru_events_get_types()]
#'
#' @export
#' @examples
#' \dontrun{
#' master <- db_ru_events_get_master(event_master_id = 1L)
#' }
db_ru_events_get_master <- function(event_master_id, conn_name = "dit") {
  fn_name <- as.character(match.call()[[1]])
  log_event(paste("Starting", fn_name), debug = TRUE)
  on.exit(log_event(paste("Finished", fn_name)), add = TRUE)

  mid <- suppressWarnings(as.integer(event_master_id))
  if (length(mid) != 1L || is.na(mid)) {
    log_event(paste0(fn_name, " failed: invalid event_master_id"), type = 2)
    return(NULL)
  }

  schema <- utils_resolve_schema("db_schema_01r")

  tryCatch(
    {
      conn <- sql_manager(conn_name)
      on.exit(try(DBI::dbDisconnect(conn), silent = TRUE), add = TRUE)

      query <- glue::glue_sql(
        "
        SELECT
          [ruevt_id]   AS [ruevm_id],
          [ruevt_name] AS [ruevm_name],
          1            AS [ruevm_active]
        FROM {`schema`}.[ru_event_types]
        WHERE [ruevt_id] = {mid};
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

#' Fetch registered sub-varieties for an event type
#'
#' Retrieves sub-varieties from `[ru_event_sub_varieties]`, optionally filtered
#' to global (`0`) and matching `ruevt_id` entries.
#'
#' @details
#' Queries `[ru_event_sub_varieties]` within `utils_resolve_schema("db_schema_01r")`,
#' ordered alphabetically by `ruesv_name`.
#'
#' @section Side Effects:
#' \itemize{
#'   \item Opens and closes a database connection via [sql_manager()]
#'   \item Writes debug start/completion entries and error logs via [log_event()]
#' }
#'
#' @param ruevt_id Optional integer scalar. Filters to sub-varieties where
#'   `ruevt_id` is `0` or matches `ruevt_id`.
#' @param conn_name Character scalar. Database configuration alias passed to
#'   [sql_manager()]. Defaults to `"dit"`.
#'
#' @return A `data.frame` (or `tibble`, depending on [utils_db_get_query()])
#'   of sub-varieties, or `NULL` on invalid input or database error:
#'   \describe{
#'     \item{`ruesv_id`}{Integer. Primary key sub-variety ID.}
#'     \item{`ruevt_id`}{Integer. Parent event type ID.}
#'     \item{`ruesv_name`}{Character. Sub-variety name.}
#'     \item{`ruesv_description`}{Character. Sub-variety description.}
#'     \item{`created_date`}{POSIXct. Timestamp when created.}
#'     \item{`created_by`}{Character or integer. Creator identifier.}
#'   }
#'
#' @family ru_events database functions
#' @seealso [db_ru_events_insert_sub_variety()], [db_ru_events_get_types()]
#'
#' @export
#' @examples
#' \dontrun{
#' subs <- db_ru_events_get_sub_varieties(ruevt_id = 1L)
#' }
db_ru_events_get_sub_varieties <- function(ruevt_id = NULL, conn_name = "dit") {
  fn_name <- as.character(match.call()[[1]])
  log_event(paste("Starting", fn_name), debug = TRUE)
  on.exit(log_event(paste("Finished", fn_name)), add = TRUE)

  tid <- NULL
  if (!is.null(ruevt_id)) {
    tid <- suppressWarnings(as.integer(ruevt_id))
    if (length(tid) != 1L || is.na(tid)) {
      log_event(paste0(fn_name, " failed: invalid ruevt_id"), type = 2)
      return(NULL)
    }
  }

  schema <- utils_resolve_schema("db_schema_01r")

  tryCatch(
    {
      conn <- sql_manager(conn_name)
      on.exit(try(DBI::dbDisconnect(conn), silent = TRUE), add = TRUE)

      where_clause <- if (!is.null(tid)) {
        glue::glue_sql("WHERE [ruevt_id] IN (0, {tid})", .con = conn)
      } else {
        DBI::SQL("")
      }

      query <- glue::glue_sql(
        "
        SELECT
          [ruesv_id],
          [ruevt_id],
          [ruesv_name],
          [ruesv_description],
          [created_date],
          [created_by]
        FROM {`schema`}.[ru_event_sub_varieties]
        {where_clause}
        ORDER BY [ruesv_name] ASC;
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

#' Add a new event sub-variety entry
#'
#' Inserts a new sub-variety row into `[ru_event_sub_varieties]`.
#'
#' @details
#' Inserts into `[ru_event_sub_varieties]` within
#' `utils_resolve_schema("db_schema_01r")`.
#'
#' @section Side Effects:
#' \itemize{
#'   \item Inserts a row into `[ru_event_sub_varieties]`
#'   \item Opens and closes a database connection via [sql_manager()]
#'   \item Writes debug start/completion entries and error logs via [log_event()]
#' }
#'
#' @param ruevt_id Integer scalar. Parent event type ID (`ruevt_id`).
#' @param name Character scalar. Sub-variety name.
#' @param description Optional character scalar. Sub-variety description. Defaults to `NULL`.
#' @param user_id Optional character or integer scalar. Creator identifier. Defaults to `NULL`.
#' @param conn_name Character scalar. Database configuration alias passed to
#'   [sql_manager()]. Defaults to `"dit"`.
#'
#' @return Integer scalar number of affected rows (`0L` on validation failure or error).
#'
#' @family ru_events database functions
#' @seealso [db_ru_events_get_sub_varieties()]
#'
#' @export
#' @examples
#' \dontrun{
#' db_ru_events_insert_sub_variety(ruevt_id = 1L, name = "Follow-up", user_id = "bsmith7")
#' }
db_ru_events_insert_sub_variety <- function(
  ruevt_id,
  name,
  description = NULL,
  user_id = NULL,
  conn_name = "dit"
) {
  fn_name <- as.character(match.call()[[1]])
  log_event(paste("Starting", fn_name), debug = TRUE)
  on.exit(log_event(paste("Finished", fn_name)), add = TRUE)

  tid <- suppressWarnings(as.integer(ruevt_id))
  nm <- if (!missing(name) && !is.null(name)) {
    as.character(name)
  } else {
    NA_character_
  }

  if (
    length(tid) != 1L ||
      is.na(tid) ||
      length(nm) != 1L ||
      is.na(nm) ||
      !nzchar(trimws(nm))
  ) {
    log_event(paste0(fn_name, " failed: invalid required parameters"), type = 2)
    return(0L)
  }

  desc_val <- if (
    !is.null(description) && length(description) == 1L && !is.na(description)
  ) {
    as.character(description)
  } else {
    NA_character_
  }
  uid_val <- if (
    !is.null(user_id) && length(user_id) == 1L && !is.na(user_id)
  ) {
    as.character(user_id)
  } else {
    NA_character_
  }

  schema <- utils_resolve_schema("db_schema_01r")

  tryCatch(
    {
      conn <- sql_manager(conn_name)
      on.exit(try(DBI::dbDisconnect(conn), silent = TRUE), add = TRUE)

      query <- glue::glue_sql(
        "
        INSERT INTO {`schema`}.[ru_event_sub_varieties] (
          [ruevt_id],
          [ruesv_name],
          [ruesv_description],
          [created_by]
        )
        VALUES ({tid}, {nm}, {desc_val}, {uid_val});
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

#' Get pre-configured custom event field blueprint definitions
#'
#' Retrieves blueprint rows from `[ru_event_actions]` matching global (`0`)
#' or event-type/sub-variety-specific rules.
#'
#' @details
#' Queries `[ru_event_actions]` within `utils_resolve_schema("db_schema_01r")`.
#'
#' @section Side Effects:
#' \itemize{
#'   \item Opens and closes a database connection via [sql_manager()]
#'   \item Writes debug start/completion entries and error logs via [log_event()]
#' }
#'
#' @param ruevt_id Integer scalar. Event type ID. Defaults to `0`.
#' @param ruesv_id Integer scalar. Event sub-variety ID. Defaults to `0`.
#' @param conn_name Character scalar. Database configuration alias passed to
#'   [sql_manager()]. Defaults to `"dit"`.
#'
#' @return A `data.frame` (or `tibble`, depending on [utils_db_get_query()])
#'   of action blueprints, or `NULL` on invalid input or database error:
#'   \describe{
#'     \item{`rueva_id`}{Integer. Primary key action blueprint ID.}
#'     \item{`ruevt_id`}{Integer. Event type ID.}
#'     \item{`ruesv_id`}{Integer. Event sub-variety ID.}
#'     \item{`rueva_name`}{Character. Action field name.}
#'     \item{`rueva_description`}{Character. Action field description.}
#'     \item{`rueva_rule_type`}{Character. Validation type.}
#'     \item{`rueva_required`}{Integer or logical. Required indicator.}
#'   }
#'
#' @family ru_events database functions
#' @seealso [db_ru_events_insert_action()], [db_ru_events_get_action_responses()]
#'
#' @export
#' @examples
#' \dontrun{
#' actions <- db_ru_events_get_actions(ruevt_id = 1L, ruesv_id = 0L)
#' }
db_ru_events_get_actions <- function(
  ruevt_id = 0,
  ruesv_id = 0,
  conn_name = "dit"
) {
  fn_name <- as.character(match.call()[[1]])
  log_event(paste("Starting", fn_name), debug = TRUE)
  on.exit(log_event(paste("Finished", fn_name)), add = TRUE)

  tid <- suppressWarnings(as.integer(ruevt_id))
  svid <- suppressWarnings(as.integer(ruesv_id))
  if (length(tid) != 1L || is.na(tid) || length(svid) != 1L || is.na(svid)) {
    log_event(
      paste0(fn_name, " failed: invalid ruevt_id or ruesv_id"),
      type = 2
    )
    return(NULL)
  }

  schema <- utils_resolve_schema("db_schema_01r")

  tryCatch(
    {
      conn <- sql_manager(conn_name)
      on.exit(try(DBI::dbDisconnect(conn), silent = TRUE), add = TRUE)

      query <- glue::glue_sql(
        "
        SELECT *
        FROM {`schema`}.[ru_event_actions]
        WHERE ([ruevt_id] = {tid} AND [ruesv_id] = {svid})
           OR ([ruevt_id] = 0 AND [ruesv_id] = 0)
           OR ([ruevt_id] = {tid} AND [ruesv_id] = 0);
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

#' Add a pre-configured custom field rule blueprint definition
#'
#' Inserts a blueprint row into `[ru_event_actions]`.
#'
#' @details
#' Inserts into `[ru_event_actions]` within `utils_resolve_schema("db_schema_01r")`.
#'
#' @section Side Effects:
#' \itemize{
#'   \item Inserts a row into `[ru_event_actions]`
#'   \item Opens and closes a database connection via [sql_manager()]
#'   \item Writes debug start/completion entries and error logs via [log_event()]
#' }
#'
#' @param event_type_id Integer scalar. Event type ID (`ruevt_id`).
#' @param action_name Character scalar. Action field name.
#' @param description Character scalar. Action field description. Defaults to `""`.
#' @param rule_type Character scalar. Validation type. Defaults to `"Character"`.
#' @param is_required Integer or logical scalar. Required flag. Defaults to `0`.
#' @param ruesv_id Integer scalar. Sub-variety ID. Defaults to `0`.
#' @param user_id Optional character or integer scalar. Creator identifier. Defaults to `NULL`.
#' @param conn_name Character scalar. Database configuration alias passed to
#'   [sql_manager()]. Defaults to `"dit"`.
#'
#' @return Integer scalar number of affected rows (`0L` on validation failure or error).
#'
#' @family ru_events database functions
#' @seealso [db_ru_events_get_actions()]
#'
#' @export
#' @examples
#' \dontrun{
#' db_ru_events_insert_action(event_type_id = 1L, action_name = "Follow-up Date")
#' }
db_ru_events_insert_action <- function(
  event_type_id,
  action_name,
  description = "",
  rule_type = "Character",
  is_required = 0,
  ruesv_id = 0,
  user_id = NULL,
  conn_name = "dit"
) {
  fn_name <- as.character(match.call()[[1]])
  log_event(paste("Starting", fn_name), debug = TRUE)
  on.exit(log_event(paste("Finished", fn_name)), add = TRUE)

  tid <- suppressWarnings(as.integer(event_type_id))
  svid <- suppressWarnings(as.integer(ruesv_id))
  req_val <- suppressWarnings(as.integer(is_required))
  aname <- if (!missing(action_name) && !is.null(action_name)) {
    as.character(action_name)
  } else {
    NA_character_
  }

  if (
    length(tid) != 1L ||
      is.na(tid) ||
      length(svid) != 1L ||
      is.na(svid) ||
      length(req_val) != 1L ||
      is.na(req_val) ||
      length(aname) != 1L ||
      is.na(aname) ||
      !nzchar(trimws(aname))
  ) {
    log_event(paste0(fn_name, " failed: invalid required parameters"), type = 2)
    return(0L)
  }

  desc_val <- if (
    !is.null(description) && length(description) == 1L && !is.na(description)
  ) {
    as.character(description)
  } else {
    ""
  }
  rtype_val <- if (
    !is.null(rule_type) && length(rule_type) == 1L && !is.na(rule_type)
  ) {
    as.character(rule_type)
  } else {
    "Character"
  }
  uid_val <- if (
    !is.null(user_id) && length(user_id) == 1L && !is.na(user_id)
  ) {
    as.character(user_id)
  } else {
    NA_character_
  }

  schema <- utils_resolve_schema("db_schema_01r")

  tryCatch(
    {
      conn <- sql_manager(conn_name)
      on.exit(try(DBI::dbDisconnect(conn), silent = TRUE), add = TRUE)

      query <- glue::glue_sql(
        "
        INSERT INTO {`schema`}.[ru_event_actions] (
          [ruevt_id],
          [ruesv_id],
          [rueva_name],
          [rueva_description],
          [rueva_rule_type],
          [rueva_required],
          [created_by]
        )
        VALUES ({tid}, {svid}, {aname}, {desc_val}, {rtype_val}, {req_val}, {uid_val});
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

#' Get collected dynamic form action response records
#'
#' Pulls configured event action fields paired with existing response values
#' logged for a given `event_id`.
#'
#' @details
#' Joins `[ru_events]`, `[ru_event_actions]`, and `[ru_event_action_responses]`
#' within `utils_resolve_schema("db_schema_01r")`, ordered by `rueva_id`
#' ascending.
#'
#' @section Side Effects:
#' \itemize{
#'   \item Opens and closes a database connection via [sql_manager()]
#'   \item Writes debug start/completion entries and error logs via [log_event()]
#' }
#'
#' @param event_id Integer scalar. Event ID (`ruev_id`).
#' @param conn_name Character scalar. Database configuration alias passed to
#'   [sql_manager()]. Defaults to `"dit"`.
#'
#' @return A `data.frame` (or `tibble`, depending on [utils_db_get_query()])
#'   of action blueprints and response values, or `NULL` on invalid input or error:
#'   \describe{
#'     \item{`rueva_id`}{Integer. Action blueprint ID.}
#'     \item{`rueva_name`}{Character. Action field name.}
#'     \item{`rueva_description`}{Character. Action field description.}
#'     \item{`rueva_rule_type`}{Character. Validation type.}
#'     \item{`rueva_required`}{Integer or logical. Required indicator.}
#'     \item{`ruevar_id`}{Integer. Response record ID (`NA` if unrecorded).}
#'     \item{`ruev_id`}{Integer. Associated event ID (`NA` if unrecorded).}
#'     \item{`ruevar_value`}{Character. Recorded response value (`""` when `NULL`).}
#'   }
#'
#' @family ru_events database functions
#' @seealso [db_ru_events_upsert_action_response()], [db_ru_events_get_actions()]
#'
#' @export
#' @examples
#' \dontrun{
#' resps <- db_ru_events_get_action_responses(event_id = 10L)
#' }
db_ru_events_get_action_responses <- function(event_id, conn_name = "dit") {
  fn_name <- as.character(match.call()[[1]])
  log_event(paste("Starting", fn_name), debug = TRUE)
  on.exit(log_event(paste("Finished", fn_name)), add = TRUE)

  eid <- suppressWarnings(as.integer(event_id))
  if (length(eid) != 1L || is.na(eid)) {
    log_event(paste0(fn_name, " failed: invalid event_id"), type = 2)
    return(NULL)
  }

  schema <- utils_resolve_schema("db_schema_01r")

  tryCatch(
    {
      conn <- sql_manager(conn_name)
      on.exit(try(DBI::dbDisconnect(conn), silent = TRUE), add = TRUE)

      query <- glue::glue_sql(
        "
        SELECT
          a.[rueva_id],
          a.[rueva_name],
          a.[rueva_description],
          a.[rueva_rule_type],
          a.[rueva_required],
          r.[ruevar_id],
          r.[ruev_id],
          [ruevar_value] = ISNULL(r.[ruevar_value], '')
        FROM {`schema`}.[ru_events] e
        INNER JOIN {`schema`}.[ru_event_actions] a
          ON e.[ruevt_id] = a.[ruevt_id]
        LEFT JOIN {`schema`}.[ru_event_action_responses] r
          ON e.[ruev_id] = r.[ruev_id] AND a.[rueva_id] = r.[rueva_id]
        WHERE e.[ruev_id] = {eid}
        ORDER BY a.[rueva_id] ASC;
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

#' Upsert or commit an event action response value
#'
#' Updates an existing response row in `[ru_event_action_responses]` if present
#' for `(ruev_id, rueva_id)`, or inserts a new response row otherwise.
#'
#' @details
#' Queries and mutates `[ru_event_action_responses]` within
#' `utils_resolve_schema("db_schema_01r")`.
#'
#' @section Side Effects:
#' \itemize{
#'   \item Inserts or updates a row in `[ru_event_action_responses]`
#'   \item Opens and closes a database connection via [sql_manager()]
#'   \item Writes debug start/completion entries and error logs via [log_event()]
#' }
#'
#' @param event_id Integer scalar. Event ID (`ruev_id`).
#' @param rueva_id Integer scalar. Action blueprint ID (`rueva_id`).
#' @param response_value Character or scalar value to store.
#' @param user_id Character or integer scalar. Audit identifier (`created_by` or `modified_by`).
#' @param conn_name Character scalar. Database configuration alias passed to
#'   [sql_manager()]. Defaults to `"dit"`.
#'
#' @return Logical scalar (invisibly). `TRUE` on success, `FALSE` on validation
#'   failure or database error.
#'
#' @family ru_events database functions
#' @seealso [db_ru_events_get_action_responses()]
#'
#' @export
#' @examples
#' \dontrun{
#' db_ru_events_upsert_action_response(
#'   event_id = 10L,
#'   rueva_id = 2L,
#'   response_value = "Completed",
#'   user_id = "bsmith7"
#' )
#' }
db_ru_events_upsert_action_response <- function(
  event_id,
  rueva_id,
  response_value,
  user_id,
  conn_name = "dit"
) {
  fn_name <- as.character(match.call()[[1]])
  log_event(paste("Starting", fn_name), debug = TRUE)
  on.exit(log_event(paste("Finished", fn_name)), add = TRUE)

  eid <- suppressWarnings(as.integer(event_id))
  aid <- suppressWarnings(as.integer(rueva_id))
  uid_val <- if (!missing(user_id) && !is.null(user_id)) {
    as.character(user_id)
  } else {
    NA_character_
  }

  if (
    length(eid) != 1L ||
      is.na(eid) ||
      length(aid) != 1L ||
      is.na(aid) ||
      length(uid_val) != 1L ||
      is.na(uid_val) ||
      !nzchar(trimws(uid_val))
  ) {
    log_event(paste0(fn_name, " failed: invalid required parameters"), type = 2)
    return(invisible(FALSE))
  }

  val_string <- if (
    !is.null(response_value) &&
      length(response_value) == 1L &&
      !is.na(response_value) &&
      nzchar(trimws(as.character(response_value)))
  ) {
    as.character(response_value)
  } else {
    NA_character_
  }

  schema <- utils_resolve_schema("db_schema_01r")

  tryCatch(
    {
      conn <- sql_manager(conn_name)
      on.exit(try(DBI::dbDisconnect(conn), silent = TRUE), add = TRUE)

      check_query <- glue::glue_sql(
        "
        SELECT [ruevar_id]
        FROM {`schema`}.[ru_event_action_responses]
        WHERE [ruev_id] = {eid} AND [rueva_id] = {aid};
        ",
        .con = conn
      )
      existing <- utils_db_get_query(conn, check_query)

      if (!is.null(existing) && nrow(existing) > 0L) {
        existing_id <- as.integer(existing$ruevar_id[[1]])
        query <- glue::glue_sql(
          "
          UPDATE {`schema`}.[ru_event_action_responses]
          SET [ruevar_value] = {val_string},
              [modified_date] = SYSUTCDATETIME(),
              [modified_by]   = {uid_val}
          WHERE [ruevar_id]  = {existing_id};
          ",
          .con = conn
        )
      } else {
        query <- glue::glue_sql(
          "
          INSERT INTO {`schema`}.[ru_event_action_responses] (
            [ruev_id],
            [rueva_id],
            [ruevar_value],
            [created_date],
            [created_by]
          )
          VALUES ({eid}, {aid}, {val_string}, SYSUTCDATETIME(), {uid_val});
          ",
          .con = conn
        )
      }

      utils_db_execute(conn, query)
      invisible(TRUE)
    },
    error = function(e) {
      log_event(paste0(fn_name, " failed: ", e$message), type = 2)
      invisible(FALSE)
    }
  )
}
