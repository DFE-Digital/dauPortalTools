# ==============================================================================
# File: R/db-warning_notice.R
# Purpose: Database query and mutation functions for Warning Notices data
#
# Functions:
#   [wn]
#     - db_wn_get_all()                    : Fetch all enriched warning notice records
#     - db_wn_insert_notice()              : Insert a new warning notice record
#     - db_wn_update_notice()              : Update an existing warning notice record
#     - db_wn_change_notice_type()         : Change notice type and log milestone date ID 10
#     - db_wn_lookup_school_by_urn()       : Lookup school and trust metadata by URN
#     - db_wn_search_gias_schools()        : Search GIAS schools by URN or name
#     - db_wn_assign_delivery_officer()    : Assign a delivery officer and add to watchlist
#   [status]
#     - db_wn_get_status_config()          : Fetch warning notice status configurations
#     - db_wn_upsert_status_config()       : Insert or update a status configuration row
#   [type]
#     - db_wn_get_type_config()            : Fetch warning notice type configurations
#     - db_wn_upsert_type_config()         : Insert or update a type configuration row
#   [date]
#     - db_wn_get_date_config()            : Fetch warning notice date configurations
#     - db_wn_upsert_date_config()         : Insert or update a date configuration row
#     - db_wn_get_record_dates()           : Fetch milestone/tracking dates for a notice
#     - db_wn_save_record_date_and_status(): Insert/update a milestone date and derived status
#   [scraped]
#     - db_wn_get_scraped_posts()          : Fetch scraped post notices (optionally by notice ID)
#     - db_wn_insert_scraped_post()        : Insert a scraped post notice row
#     - db_wn_update_scraped_post()        : Update last_scraped_post on a scraped post row
#     - db_wn_link_post_to_master()        : Bind a master notice ID to a scraped post row
#     - db_wn_get_online_notices()         : Fetch scraped GOV.UK online notices
#     - db_wn_link_online_notice()         : Link an online notice row to a warning notice
#   [analytics]
#     - db_wn_count_user_removals_ay()     : Count removal dates logged by user in academic year
#     - db_wn_resolve_user_regions()       : Resolve managed regions for a regional admin
#   [follows]
#     - db_wn_get_user_watched_notices()   : Fetch warning notices followed by a user
#     - db_wn_get_record_watchers()        : Fetch watchlist users for a warning notice
#     - db_wn_add_watcher_by_email()       : Add a user to a notice watchlist by email
#     - db_wn_remove_watcher()             : Remove a user from a notice watchlist
#     - db_wn_bulk_add_la_watcher()        : Bulk-add a user to all notices in a LA
#
# Dependencies: DBI, glue, internal
# ==============================================================================

# ==============================================================================
# 1. WN (Core Warning Notices & School Lookup)
# ==============================================================================

#' Fetch all enriched Warning Notice records
#'
#' Retrieves warning notice records from `[wn_records]` joined with
#' `[wn_conf_type]`, `[wn_conf_status]`, `[users]`, latest `[Edubase]`, and
#' `[la_to_strategic_authority]`, ordered by `wn_id` descending.
#'
#' @details
#' Queries `[wn_records]`, `[wn_conf_type]`, `[wn_conf_status]`, and `[users]`
#' within `utils_resolve_schema("db_schema_01sr")`, and `[Edubase]` and
#' `[la_to_strategic_authority]` within `utils_resolve_schema("db_schema_00c")`.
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
#'   of enriched warning notice records, or `NULL` if a database connection or
#'   query error occurs:
#'   \describe{
#'     \item{`wn_id`}{Integer. Primary key warning notice ID.}
#'     \item{`urn`}{Integer. School URN.}
#'     \item{`school_name`}{Character. School name.}
#'     \item{`school_la`}{Character. Local authority name or `"Unassigned"`.}
#'     \item{`school_region`}{Character. GOR region name or `"Unassigned"`.}
#'     \item{`authority_name`}{Character. Strategic authority name or `"Non-Strategic Authority Area"`.}
#'     \item{`trust_ref`}{Character. Trust reference.}
#'     \item{`trust_name`}{Character. Trust name.}
#'     \item{`trust_relationship_manager`}{Character. Trust relationship manager.}
#'     \item{`first_published_date`}{Date or POSIXct. First published date.}
#'     \item{`wn_type_id`}{Integer. Notice type ID.}
#'     \item{`wn_type_name`}{Character. Notice type name or `"Unspecified"`.}
#'     \item{`wn_status_id`}{Integer. Notice status ID.}
#'     \item{`wn_status_name`}{Character. Notice status name or `"Unspecified"`.}
#'     \item{`delivery_officer_id`}{Integer. Assigned delivery officer user ID.}
#'     \item{`delivery_officer_name`}{Character. Delivery officer email or username.}
#'     \item{`created_by`}{Character or integer. Creator identifier.}
#'     \item{`created_on`}{POSIXct. Creation timestamp.}
#'     \item{`updated_by`}{Character or integer. Modifier identifier.}
#'     \item{`updated_on`}{POSIXct. Last update timestamp.}
#'   }
#'
#' @family wn database functions
#' @seealso [db_wn_insert_notice()], [db_wn_update_notice()], [sql_manager()]
#'
#' @export
#' @examples
#' \dontrun{
#' df <- db_wn_get_all()
#' }
db_wn_get_all <- function(conn_name = "dit") {
  fn_name <- as.character(match.call()[[1]])
  log_event(paste("Starting", fn_name), debug = TRUE)
  on.exit(log_event(paste("Finished", fn_name)), add = TRUE)

  schema_01sr <- utils_resolve_schema("db_schema_01sr")
  schema_00c <- utils_resolve_schema("db_schema_00c")

  tryCatch(
    {
      conn <- sql_manager(conn_name)
      on.exit(try(DBI::dbDisconnect(conn), silent = TRUE), add = TRUE)

      query <- glue::glue_sql(
        "
        WITH LatestEdubase AS (
          SELECT
            TRY_CAST([URN] AS INT) AS [urn_int],
            [LA (code)]            AS [la_code],
            [LA (name)]            AS [school_la],
            [GOR (name)]           AS [school_region]
          FROM {`schema_00c`}.[Edubase]
          WHERE [DateStamp] = (SELECT MAX([DateStamp]) FROM {`schema_00c`}.[Edubase])
        )
        SELECT
          n.[wn_id],
          n.[urn],
          n.[school_name],
          COALESCE(e.[school_la], 'Unassigned')     AS [school_la],
          COALESCE(e.[school_region], 'Unassigned') AS [school_region],
          COALESCE(sa.[combined_authority], 'Non-Strategic Authority Area') AS [authority_name],
          n.[trust_ref],
          n.[trust_name],
          n.[trust_relationship_manager],
          n.[first_published_date],
          n.[wn_type_id],
          COALESCE(t.[wn_type_name], 'Unspecified')   AS [wn_type_name],
          n.[wn_status_id],
          COALESCE(s.[wn_status_name], 'Unspecified') AS [wn_status_name],
          n.[delivery_officer_id],
          COALESCE(u.[email], u.[username])           AS [delivery_officer_name],
          n.[created_by],
          n.[created_on],
          n.[updated_by],
          n.[updated_on]
        FROM {`schema_01sr`}.[wn_records] n
        LEFT JOIN LatestEdubase e
          ON n.[urn] = e.[urn_int]
        LEFT JOIN {`schema_00c`}.[la_to_strategic_authority] sa
          ON e.[la_code] = sa.[la_code]
        LEFT JOIN {`schema_01sr`}.[wn_conf_type] t
          ON n.[wn_type_id] = t.[wn_type_id]
        LEFT JOIN {`schema_01sr`}.[wn_conf_status] s
          ON n.[wn_status_id] = s.[wn_status_id]
        LEFT JOIN {`schema_01sr`}.[users] u
          ON n.[delivery_officer_id] = u.[user_id]
        ORDER BY n.[wn_id] DESC;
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

#' Insert a manual Warning Notice record
#'
#' Inserts a new row into `[wn_records]` using school metadata and notice
#' attributes, with `GETDATE()` for `created_on` and `updated_on`.
#'
#' @details
#' Inserts into `[wn_records]` within `utils_resolve_schema("db_schema_01sr")`
#' inside a transaction and writes an audit record via [db_audit_insert()].
#'
#' @section Side Effects:
#' \itemize{
#'   \item Inserts a row into `[wn_records]` and logs to `[audit_logs]`
#'   \item Opens and closes a database connection via [sql_manager()]
#'   \item Writes debug start/completion entries and error logs via [log_event()]
#' }
#'
#' @param school_row Single-row `data.frame` from [db_wn_lookup_school_by_urn()].
#' @param wn_type_id Integer scalar. Warning notice type ID.
#' @param wn_status_id Integer scalar. Warning notice status ID.
#' @param delivery_officer_id Integer scalar or `NA`. Optional delivery officer user ID.
#'   Defaults to `NA_integer_`.
#' @param first_pub_date `Date` or character scalar or `NULL`. Optional first
#'   published date. Defaults to `NULL`.
#' @param user_id Integer scalar. Canonical user ID for `created_by` and `updated_by`.
#' @param conn_name Character scalar. Database configuration alias passed to
#'   [sql_manager()]. Defaults to `"dit"`.
#'
#' @return A `list` with `ok` (logical scalar) and `error` (character scalar or `NULL`).
#'
#' @family wn database functions
#' @seealso [db_wn_get_all()], [db_wn_update_notice()], [db_wn_lookup_school_by_urn()]
#'
#' @export
#' @examples
#' \dontrun{
#' db_wn_insert_notice(
#'   school_row = sch,
#'   wn_type_id = 1L,
#'   wn_status_id = 1L,
#'   user_id = 42L
#' )
#' }
db_wn_insert_notice <- function(
  school_row,
  wn_type_id,
  wn_status_id,
  delivery_officer_id = NA_integer_,
  first_pub_date = NULL,
  user_id,
  conn_name = "dit"
) {
  fn_name <- as.character(match.call()[[1]])
  log_event(paste("Starting", fn_name), debug = TRUE)
  on.exit(log_event(paste("Finished", fn_name)), add = TRUE)

  if (
    missing(school_row) ||
      is.null(school_row) ||
      !is.data.frame(school_row) ||
      nrow(school_row) < 1L ||
      missing(user_id) ||
      is.null(user_id) ||
      is.na(suppressWarnings(as.integer(user_id)))
  ) {
    log_event(paste0(fn_name, " failed: invalid required parameters"), type = 2)
    return(list(ok = FALSE, error = "Invalid required parameters"))
  }

  schema <- utils_resolve_schema("db_schema_01sr")
  uid_int <- as.integer(user_id)
  urn_int <- as.integer(school_row$urn[1])
  type_int <- suppressWarnings(as.integer(wn_type_id))
  stat_int <- suppressWarnings(as.integer(wn_status_id))
  off_int <- suppressWarnings(as.integer(delivery_officer_id))
  pub_val <- if (!is.null(first_pub_date) && !is.na(as.Date(first_pub_date))) {
    as.character(as.Date(first_pub_date))
  } else {
    NA_character_
  }

  tryCatch(
    {
      conn <- sql_manager(conn_name)
      on.exit(try(DBI::dbDisconnect(conn), silent = TRUE), add = TRUE)

      query <- glue::glue_sql(
        "
        INSERT INTO {`schema`}.[wn_records] (
          [urn],
          [school_name],
          [trust_ref],
          [trust_name],
          [first_published_date],
          [wn_type_id],
          [wn_status_id],
          [delivery_officer_id],
          [created_by],
          [created_on],
          [updated_by],
          [updated_on]
        ) VALUES (
          {urn_int},
          {as.character(school_row$school_name[1])},
          {as.character(school_row$trust_ref[1] %||% NA_character_)},
          {as.character(school_row$trust_name[1] %||% NA_character_)},
          {pub_val},
          {type_int},
          {stat_int},
          {off_int},
          {uid_int},
          GETDATE(),
          {uid_int},
          GETDATE()
        );
        ",
        .con = conn
      )

      DBI::dbBegin(conn)
      tryCatch(
        {
          utils_db_execute(conn, query)
          DBI::dbCommit(conn)
          try(
            db_audit_insert(
              user_id = uid_int,
              action_type = "INSERT",
              target_table = "wn_records",
              record_id = urn_int,
              action_summary = as.character(query),
              conn = conn
            ),
            silent = TRUE
          )
          list(ok = TRUE, error = NULL)
        },
        error = function(e) {
          try(DBI::dbRollback(conn), silent = TRUE)
          list(ok = FALSE, error = e$message)
        }
      )
    },
    error = function(e) {
      log_event(paste0(fn_name, " failed: ", e$message), type = 2)
      list(ok = FALSE, error = e$message)
    }
  )
}

#' Update an existing Warning Notice record
#'
#' Updates fields on `[wn_records]` for a specific `wn_id` using a named list
#' or data frame row `update_data`.
#'
#' @details
#' Updates `[wn_records]` within `utils_resolve_schema("db_schema_01sr")` and
#' sets `[updated_on] = GETDATE()`.
#'
#' @section Side Effects:
#' \itemize{
#'   \item Updates a row in `[wn_records]`
#'   \item Opens and closes a database connection via [sql_manager()]
#'   \item Writes debug start/completion entries and error logs via [log_event()]
#' }
#'
#' @param wn_id Integer scalar. Primary key warning notice ID (`wn_id`).
#' @param update_data Named list or single-row `data.frame` with updated fields.
#' @param conn_name Character scalar. Database configuration alias passed to
#'   [sql_manager()]. Defaults to `"dit"`.
#'
#' @return Integer scalar number of affected rows (`0L` on validation failure or error).
#'
#' @family wn database functions
#' @seealso [db_wn_get_all()], [db_wn_insert_notice()]
#'
#' @export
#' @examples
#' \dontrun{
#' db_wn_update_notice(wn_id = 10L, update_data = list(wn_status_id = 2L, updated_by = 42L))
#' }
db_wn_update_notice <- function(wn_id, update_data, conn_name = "dit") {
  fn_name <- as.character(match.call()[[1]])
  log_event(paste("Starting", fn_name), debug = TRUE)
  on.exit(log_event(paste("Finished", fn_name)), add = TRUE)

  wid <- suppressWarnings(as.integer(wn_id))
  if (
    length(wid) != 1L ||
      is.na(wid) ||
      missing(update_data) ||
      is.null(update_data)
  ) {
    log_event(
      paste0(fn_name, " failed: invalid wn_id or update_data"),
      type = 2
    )
    return(0L)
  }

  schema <- utils_resolve_schema("db_schema_01sr")

  tryCatch(
    {
      conn <- sql_manager(conn_name)
      on.exit(try(DBI::dbDisconnect(conn), silent = TRUE), add = TRUE)

      query <- glue::glue_sql(
        "
        UPDATE {`schema`}.[wn_records]
        SET
          [urn]                        = {update_data$urn %||% DBI::SQL('[urn]')},
          [school_name]                = {update_data$school_name %||% DBI::SQL('[school_name]')},
          [trust_ref]                  = {update_data$trust_ref %||% DBI::SQL('[trust_ref]')},
          [trust_name]                 = {update_data$trust_name %||% DBI::SQL('[trust_name]')},
          [trust_relationship_manager] = {update_data$trust_relationship_manager %||% DBI::SQL('[trust_relationship_manager]')},
          [first_published_date]       = {update_data$first_published_date %||% DBI::SQL('[first_published_date]')},
          [wn_type_id]                 = {update_data$wn_type_id %||% DBI::SQL('[wn_type_id]')},
          [wn_status_id]               = {update_data$wn_status_id %||% DBI::SQL('[wn_status_id]')},
          [delivery_officer_id]        = {update_data$delivery_officer_id %||% DBI::SQL('[delivery_officer_id]')},
          [updated_by]                 = {update_data$updated_by %||% DBI::SQL('[updated_by]')},
          [updated_on]                 = GETDATE()
        WHERE [wn_id] = {wid};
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

#' Change Warning Notice type and log milestone date ID 10
#'
#' Updates `[wn_type_id]` on `[wn_records]` and inserts a corresponding
#' milestone entry (`wn_date_id = 10`) into `[wn_date_tracking]` inside a
#' transaction, then records an audit entry via [db_audit_insert()].
#'
#' @details
#' Targets `[wn_records]` and `[wn_date_tracking]` within
#' `utils_resolve_schema("db_schema_01sr")`.
#'
#' @section Side Effects:
#' \itemize{
#'   \item Updates `[wn_records]`, inserts into `[wn_date_tracking]`, and logs to `[audit_logs]`
#'   \item Opens and closes a database connection via [sql_manager()]
#'   \item Writes debug start/completion entries and error logs via [log_event()]
#' }
#'
#' @param wn_id Integer scalar. Target warning notice ID (`wn_id`).
#' @param new_type_id Integer scalar. New warning notice type ID (`wn_type_id`).
#' @param reason Character scalar. Notes explaining the type change. Defaults to `""`.
#' @param user_id Integer scalar. Canonical user ID performing the change.
#' @param conn_name Character scalar. Database configuration alias passed to
#'   [sql_manager()]. Defaults to `"dit"`.
#'
#' @return A `list` with `ok` (logical scalar) and `error` (character scalar or `NULL`).
#'
#' @family wn database functions
#' @seealso [db_wn_update_notice()], [db_wn_get_type_config()], [db_audit_insert()]
#'
#' @export
#' @examples
#' \dontrun{
#' db_wn_change_notice_type(
#'   wn_id = 12L,
#'   new_type_id = 3L,
#'   reason = "Reclassified following regional review",
#'   user_id = 42L
#' )
#' }
db_wn_change_notice_type <- function(
  wn_id,
  new_type_id,
  reason = "",
  user_id,
  conn_name = "dit"
) {
  fn_name <- as.character(match.call()[[1]])
  log_event(paste("Starting", fn_name), debug = TRUE)
  on.exit(log_event(paste("Finished", fn_name)), add = TRUE)

  wn_int <- suppressWarnings(as.integer(wn_id))
  type_int <- suppressWarnings(as.integer(new_type_id))
  uid_int <- suppressWarnings(as.integer(user_id))

  if (
    length(wn_int) != 1L ||
      is.na(wn_int) ||
      length(type_int) != 1L ||
      is.na(type_int) ||
      length(uid_int) != 1L ||
      is.na(uid_int)
  ) {
    log_event(paste0(fn_name, " failed: invalid required parameters"), type = 2)
    return(list(ok = FALSE, error = "Invalid required parameters"))
  }

  schema <- utils_resolve_schema("db_schema_01sr")
  reason_str <- if (is.null(reason) || is.na(reason)) {
    ""
  } else {
    as.character(reason)
  }

  tryCatch(
    {
      conn <- sql_manager(conn_name)
      on.exit(try(DBI::dbDisconnect(conn), silent = TRUE), add = TRUE)

      q_upd <- glue::glue_sql(
        "
        UPDATE {`schema`}.[wn_records]
        SET [wn_type_id] = {type_int},
            [updated_by] = {uid_int},
            [updated_on] = GETDATE()
        WHERE [wn_id] = {wn_int};
        ",
        .con = conn
      )

      q_log_date <- glue::glue_sql(
        "
        INSERT INTO {`schema`}.[wn_date_tracking] (
          [wn_id], [wn_date_id], [wn_date], [wn_date_notes],
          [created_by], [created_on], [updated_by], [updated_on]
        ) VALUES (
          {wn_int}, 10, CAST(GETDATE() AS DATE), {reason_str},
          {uid_int}, GETDATE(), {uid_int}, GETDATE()
        );
        ",
        .con = conn
      )

      DBI::dbBegin(conn)
      tryCatch(
        {
          utils_db_execute(conn, q_upd)
          utils_db_execute(conn, q_log_date)
          DBI::dbCommit(conn)
          try(
            db_audit_insert(
              user_id = uid_int,
              action_type = "UPDATE",
              target_table = "wn_records",
              record_id = wn_int,
              action_summary = paste(
                as.character(q_upd),
                as.character(q_log_date),
                sep = "\n"
              ),
              conn = conn
            ),
            silent = TRUE
          )
          list(ok = TRUE, error = NULL)
        },
        error = function(e) {
          try(DBI::dbRollback(conn), silent = TRUE)
          list(ok = FALSE, error = e$message)
        }
      )
    },
    error = function(e) {
      log_event(paste0(fn_name, " failed: ", e$message), type = 2)
      list(ok = FALSE, error = e$message)
    }
  )
}

#' Lookup school and trust metadata by URN
#'
#' Retrieves school and trust details for a 6-digit URN from the latest
#' `DateStamp` snapshot of `[Edubase]`.
#'
#' @details
#' Queries `[Edubase]` within `utils_resolve_schema("db_schema_00c")`.
#'
#' @section Side Effects:
#' \itemize{
#'   \item Opens and closes a database connection via [sql_manager()]
#'   \item Writes debug start/completion entries and error logs via [log_event()]
#' }
#'
#' @param urn Character or integer scalar. 6-digit school URN.
#' @param conn_name Character scalar. Database configuration alias passed to
#'   [sql_manager()]. Defaults to `"dit"`.
#'
#' @return A single-row `data.frame` (or `tibble`, depending on
#'   [utils_db_get_query()]), or `NULL` on invalid input or error:
#'   \describe{
#'     \item{`urn`}{Integer. School URN.}
#'     \item{`school_name`}{Character. Establishment name.}
#'     \item{`school_la`}{Character. Local authority name.}
#'     \item{`school_region`}{Character. GOR region name.}
#'     \item{`trust_ref`}{Character. Trust code (`NULL` if `"0"`).}
#'     \item{`trust_name`}{Character. Trust name.}
#'   }
#'
#' @family wn database functions
#' @seealso [db_wn_search_gias_schools()], [db_wn_insert_notice()]
#'
#' @export
#' @examples
#' \dontrun{
#' sch <- db_wn_lookup_school_by_urn(100001L)
#' }
db_wn_lookup_school_by_urn <- function(urn, conn_name = "dit") {
  fn_name <- as.character(match.call()[[1]])
  log_event(paste("Starting", fn_name), debug = TRUE)
  on.exit(log_event(paste("Finished", fn_name)), add = TRUE)

  urn_int <- suppressWarnings(as.integer(urn))
  if (length(urn_int) != 1L || is.na(urn_int)) {
    log_event(paste0(fn_name, " failed: invalid urn"), type = 2)
    return(NULL)
  }

  schema_core <- utils_resolve_schema("db_schema_00c")

  tryCatch(
    {
      conn <- sql_manager(conn_name)
      on.exit(try(DBI::dbDisconnect(conn), silent = TRUE), add = TRUE)

      query <- glue::glue_sql(
        "
        SELECT TOP 1
          [URN]                        AS [urn],
          [EstablishmentName]          AS [school_name],
          [LA (name)]                  AS [school_la],
          [GOR (name)]                 AS [school_region],
          NULLIF([Trusts (code)], '0') AS [trust_ref],
          [Trusts (name)]              AS [trust_name]
        FROM {`schema_core`}.[Edubase]
        WHERE [URN] = {urn_int}
          AND [DateStamp] = (SELECT MAX([DateStamp]) FROM {`schema_core`}.[Edubase]);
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

#' Search GIAS schools by name or URN
#'
#' Searches the latest `DateStamp` snapshot of `[Edubase]` for matching URN or
#' establishment name, optionally filtered by region.
#'
#' @details
#' Queries `[Edubase]` within `utils_resolve_schema("db_schema_00c")` and
#' returns up to 100 rows ordered by `school_name`.
#'
#' @section Side Effects:
#' \itemize{
#'   \item Opens and closes a database connection via [sql_manager()]
#'   \item Writes debug start/completion entries and error logs via [log_event()]
#' }
#'
#' @param search_term Character scalar. URN or partial school name.
#' @param region Optional character scalar. Region name filter. Defaults to `NULL`.
#' @param conn_name Character scalar. Database configuration alias passed to
#'   [sql_manager()]. Defaults to `"dit"`.
#'
#' @return A `data.frame` (or `tibble`, depending on [utils_db_get_query()])
#'   of matching schools, or `NULL` on invalid input or error:
#'   \describe{
#'     \item{`urn`}{Character. School URN.}
#'     \item{`school_name`}{Character. Establishment name.}
#'     \item{`school_la`}{Character. Local authority name.}
#'     \item{`school_region`}{Character. GOR region name.}
#'   }
#'
#' @family wn database functions
#' @seealso [db_wn_lookup_school_by_urn()]
#'
#' @export
#' @examples
#' \dontrun{
#' hits <- db_wn_search_gias_schools("Bolton")
#' }
db_wn_search_gias_schools <- function(
  search_term,
  region = NULL,
  conn_name = "dit"
) {
  fn_name <- as.character(match.call()[[1]])
  log_event(paste("Starting", fn_name), debug = TRUE)
  on.exit(log_event(paste("Finished", fn_name)), add = TRUE)

  term <- if (!missing(search_term) && !is.null(search_term)) {
    trimws(as.character(search_term))
  } else {
    NA_character_
  }
  if (length(term) != 1L || is.na(term) || !nzchar(term)) {
    log_event(paste0(fn_name, " failed: invalid search_term"), type = 2)
    return(NULL)
  }

  schema_core <- utils_resolve_schema("db_schema_00c")
  like_pattern <- paste0("%", term, "%")

  tryCatch(
    {
      conn <- sql_manager(conn_name)
      on.exit(try(DBI::dbDisconnect(conn), silent = TRUE), add = TRUE)

      reg_clause <- if (
        !is.null(region) &&
          length(region) == 1L &&
          !is.na(region) &&
          nzchar(trimws(as.character(region)))
      ) {
        glue::glue_sql(
          "AND [GOR (name)] = {trimws(as.character(region))}",
          .con = conn
        )
      } else {
        DBI::SQL("")
      }

      query <- glue::glue_sql(
        "
        SELECT TOP 100
          CAST([URN] AS VARCHAR(20)) AS [urn],
          [EstablishmentName]         AS [school_name],
          [LA (name)]                 AS [school_la],
          [GOR (name)]                AS [school_region]
        FROM {`schema_core`}.[Edubase]
        WHERE [DateStamp] = (SELECT MAX([DateStamp]) FROM {`schema_core`}.[Edubase])
          AND (
            CAST([URN] AS VARCHAR(20)) LIKE {like_pattern}
            OR [EstablishmentName] LIKE {like_pattern}
          )
          {reg_clause}
        ORDER BY [EstablishmentName] ASC;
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

#' Assign a delivery officer ID and auto-add to record watchlist
#'
#' Updates `[delivery_officer_id]` on `[wn_records]` and inserts a
#' duplicate-safe row into `[wn_record_follow]` inside a transaction.
#'
#' @details
#' Targets `utils_resolve_schema("db_schema_01sr")` and logs executed SQL via
#' [db_audit_insert()].
#'
#' @section Side Effects:
#' \itemize{
#'   \item Updates `[wn_records]`, inserts into `[wn_record_follow]`, and logs to `[audit_logs]`
#'   \item Opens and closes a database connection via [sql_manager()]
#'   \item Writes debug start/completion entries and error logs via [log_event()]
#' }
#'
#' @param wn_id Integer scalar. Target warning notice ID (`wn_id`).
#' @param target_user_id Integer scalar. Canonical user ID of the delivery officer.
#' @param admin_uid Integer scalar. Canonical user ID of the administrator.
#' @param conn_name Character scalar. Database configuration alias passed to
#'   [sql_manager()]. Defaults to `"dit"`.
#'
#' @return A `list` with `ok` (logical scalar) and `error` (character scalar or `NULL`).
#'
#' @family wn database functions
#' @seealso [db_wn_add_watcher_by_email()], [db_wn_get_record_watchers()]
#'
#' @export
#' @examples
#' \dontrun{
#' db_wn_assign_delivery_officer(wn_id = 12L, target_user_id = 15L, admin_uid = 42L)
#' }
db_wn_assign_delivery_officer <- function(
  wn_id,
  target_user_id,
  admin_uid,
  conn_name = "dit"
) {
  fn_name <- as.character(match.call()[[1]])
  log_event(paste("Starting", fn_name), debug = TRUE)
  on.exit(log_event(paste("Finished", fn_name)), add = TRUE)

  wn_int <- suppressWarnings(as.integer(wn_id))
  targ_int <- suppressWarnings(as.integer(target_user_id))
  adm_int <- suppressWarnings(as.integer(admin_uid))

  if (
    length(wn_int) != 1L ||
      is.na(wn_int) ||
      length(targ_int) != 1L ||
      is.na(targ_int) ||
      length(adm_int) != 1L ||
      is.na(adm_int)
  ) {
    log_event(paste0(fn_name, " failed: invalid parameters"), type = 2)
    return(list(ok = FALSE, error = "Invalid parameters"))
  }

  schema <- utils_resolve_schema("db_schema_01sr")

  tryCatch(
    {
      conn <- sql_manager(conn_name)
      on.exit(try(DBI::dbDisconnect(conn), silent = TRUE), add = TRUE)

      q_assign <- glue::glue_sql(
        "
        UPDATE {`schema`}.[wn_records]
        SET [delivery_officer_id] = {targ_int},
            [updated_by]          = {adm_int},
            [updated_on]          = GETDATE()
        WHERE [wn_id] = {wn_int};
        ",
        .con = conn
      )

      q_watch <- glue::glue_sql(
        "
        INSERT INTO {`schema`}.[wn_record_follow] ([wn_id], [wn_follow_user_id], [created_by])
        SELECT {wn_int}, {targ_int}, {adm_int}
        WHERE NOT EXISTS (
          SELECT 1 FROM {`schema`}.[wn_record_follow]
          WHERE [wn_id] = {wn_int} AND [wn_follow_user_id] = {targ_int}
        );
        ",
        .con = conn
      )

      DBI::dbBegin(conn)
      tryCatch(
        {
          utils_db_execute(conn, q_assign)
          utils_db_execute(conn, q_watch)
          DBI::dbCommit(conn)

          try(
            db_audit_insert(
              user_id = adm_int,
              action_type = "UPDATE",
              target_table = "wn_records",
              record_id = wn_int,
              action_summary = paste(
                as.character(q_assign),
                as.character(q_watch),
                sep = "\n"
              ),
              conn = conn
            ),
            silent = TRUE
          )
          list(ok = TRUE, error = NULL)
        },
        error = function(e) {
          try(DBI::dbRollback(conn), silent = TRUE)
          list(ok = FALSE, error = e$message)
        }
      )
    },
    error = function(e) {
      log_event(paste0(fn_name, " failed: ", e$message), type = 2)
      list(ok = FALSE, error = e$message)
    }
  )
}

# ==============================================================================
# 2. STATUS (Warning Notice Status Config)
# ==============================================================================

#' Retrieve Warning Notice status configurations
#'
#' Fetches all rows from `[wn_conf_status]` within
#' `utils_resolve_schema("db_schema_01sr")`.
#'
#' @details
#' Queries `[wn_conf_status]` via [utils_db_get_query()].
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
#'   of status configuration rows, or `NULL` on error.
#'
#' @family wn database functions
#' @seealso [db_wn_upsert_status_config()], [db_wn_get_type_config()], [db_wn_get_date_config()]
#'
#' @export
#' @examples
#' \dontrun{
#' statuses <- db_wn_get_status_config()
#' }
db_wn_get_status_config <- function(conn_name = "dit") {
  fn_name <- as.character(match.call()[[1]])
  log_event(paste("Starting", fn_name), debug = TRUE)
  on.exit(log_event(paste("Finished", fn_name)), add = TRUE)

  schema <- utils_resolve_schema("db_schema_01sr")

  tryCatch(
    {
      conn <- sql_manager(conn_name)
      on.exit(try(DBI::dbDisconnect(conn), silent = TRUE), add = TRUE)

      query <- glue::glue_sql(
        "SELECT * FROM {`schema`}.[wn_conf_status];",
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

#' Insert or update a Warning Notice status configuration row
#'
#' Inserts a new row or updates an existing row in `[wn_conf_status]` inside a
#' transaction and logs the SQL via [db_audit_insert()].
#'
#' @details
#' Targets `[wn_conf_status]` within `utils_resolve_schema("db_schema_01sr")`.
#'
#' @section Side Effects:
#' \itemize{
#'   \item Inserts or updates `[wn_conf_status]` and logs to `[audit_logs]`
#'   \item Opens and closes a database connection via [sql_manager()]
#'   \item Writes debug start/completion entries and error logs via [log_event()]
#' }
#'
#' @param record_id Optional integer scalar. Existing `wn_status_id` to update,
#'   or `NULL` to insert a new row. Defaults to `NULL`.
#' @param name Character scalar. Status name.
#' @param desc Character scalar. Status description.
#' @param is_active Logical scalar. Active status flag. Defaults to `TRUE`.
#' @param user_id Integer scalar. Canonical user ID performing the change.
#' @param conn_name Character scalar. Database configuration alias passed to
#'   [sql_manager()]. Defaults to `"dit"`.
#'
#' @return A `list` with `ok` (logical scalar) and `error` (character scalar or `NULL`).
#'
#' @family wn database functions
#' @seealso [db_wn_get_status_config()]
#'
#' @export
#' @examples
#' \dontrun{
#' db_wn_upsert_status_config(name = "Active", desc = "Active notice", user_id = 42L)
#' }
db_wn_upsert_status_config <- function(
  record_id = NULL,
  name,
  desc,
  is_active = TRUE,
  user_id,
  conn_name = "dit"
) {
  fn_name <- as.character(match.call()[[1]])
  log_event(paste("Starting", fn_name), debug = TRUE)
  on.exit(log_event(paste("Finished", fn_name)), add = TRUE)

  if (
    missing(user_id) ||
      is.null(user_id) ||
      is.na(suppressWarnings(as.integer(user_id)))
  ) {
    log_event(paste0(fn_name, " failed: invalid user_id"), type = 2)
    return(list(ok = FALSE, error = "Invalid user_id"))
  }

  schema <- utils_resolve_schema("db_schema_01sr")
  act_int <- as.integer(isTRUE(is_active))
  uid_int <- as.integer(user_id)

  tryCatch(
    {
      conn <- sql_manager(conn_name)
      on.exit(try(DBI::dbDisconnect(conn), silent = TRUE), add = TRUE)

      if (is.null(record_id) || is.na(record_id)) {
        query <- glue::glue_sql(
          "
          INSERT INTO {`schema`}.[wn_conf_status] (
            [wn_status_name], [wn_status_desc], [wn_status_active],
            [created_by], [created_on], [updated_by], [updated_on]
          ) VALUES (
            {name}, {desc}, {act_int},
            {uid_int}, GETDATE(), {uid_int}, GETDATE()
          );
          ",
          .con = conn
        )
        action_lbl <- "INSERT"
        rec_audit <- NULL
      } else {
        rec_int <- as.integer(record_id)
        query <- glue::glue_sql(
          "
          UPDATE {`schema`}.[wn_conf_status]
          SET [wn_status_name]   = {name},
              [wn_status_desc]   = {desc},
              [wn_status_active] = {act_int},
              [updated_by]       = {uid_int},
              [updated_on]       = GETDATE()
          WHERE [wn_status_id] = {rec_int};
          ",
          .con = conn
        )
        action_lbl <- "UPDATE"
        rec_audit <- rec_int
      }

      DBI::dbBegin(conn)
      tryCatch(
        {
          utils_db_execute(conn, query)
          DBI::dbCommit(conn)
          try(
            db_audit_insert(
              user_id = uid_int,
              action_type = action_lbl,
              target_table = "wn_conf_status",
              record_id = rec_audit,
              action_summary = as.character(query),
              conn = conn
            ),
            silent = TRUE
          )
          list(ok = TRUE, error = NULL)
        },
        error = function(e) {
          try(DBI::dbRollback(conn), silent = TRUE)
          list(ok = FALSE, error = e$message)
        }
      )
    },
    error = function(e) {
      log_event(paste0(fn_name, " failed: ", e$message), type = 2)
      list(ok = FALSE, error = e$message)
    }
  )
}

# ==============================================================================
# 3. TYPE (Warning Notice Type Config)
# ==============================================================================

#' Retrieve Warning Notice type configurations
#'
#' Fetches all rows from `[wn_conf_type]` within
#' `utils_resolve_schema("db_schema_01sr")`.
#'
#' @details
#' Queries `[wn_conf_type]` via [utils_db_get_query()].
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
#'   of type configuration rows, or `NULL` on error.
#'
#' @family wn database functions
#' @seealso [db_wn_upsert_type_config()], [db_wn_get_status_config()], [db_wn_get_date_config()]
#'
#' @export
#' @examples
#' \dontrun{
#' types <- db_wn_get_type_config()
#' }
db_wn_get_type_config <- function(conn_name = "dit") {
  fn_name <- as.character(match.call()[[1]])
  log_event(paste("Starting", fn_name), debug = TRUE)
  on.exit(log_event(paste("Finished", fn_name)), add = TRUE)

  schema <- utils_resolve_schema("db_schema_01sr")

  tryCatch(
    {
      conn <- sql_manager(conn_name)
      on.exit(try(DBI::dbDisconnect(conn), silent = TRUE), add = TRUE)

      query <- glue::glue_sql(
        "SELECT * FROM {`schema`}.[wn_conf_type];",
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

#' Insert or update a Warning Notice type configuration row
#'
#' Inserts a new row or updates an existing row in `[wn_conf_type]` inside a
#' transaction and logs the SQL via [db_audit_insert()].
#'
#' @details
#' Targets `[wn_conf_type]` within `utils_resolve_schema("db_schema_01sr")`.
#'
#' @section Side Effects:
#' \itemize{
#'   \item Inserts or updates `[wn_conf_type]` and logs to `[audit_logs]`
#'   \item Opens and closes a database connection via [sql_manager()]
#'   \item Writes debug start/completion entries and error logs via [log_event()]
#' }
#'
#' @param record_id Optional integer scalar. Existing `wn_type_id` to update,
#'   or `NULL` to insert a new row. Defaults to `NULL`.
#' @param name Character scalar. Notice type name.
#' @param desc Character scalar. Notice type description.
#' @param web_header Optional character scalar. Web section header. Defaults to `NULL`.
#' @param is_active Logical scalar. Active status flag. Defaults to `TRUE`.
#' @param user_id Integer scalar. Canonical user ID performing the change.
#' @param conn_name Character scalar. Database configuration alias passed to
#'   [sql_manager()]. Defaults to `"dit"`.
#'
#' @return A `list` with `ok` (logical scalar) and `error` (character scalar or `NULL`).
#'
#' @family wn database functions
#' @seealso [db_wn_get_type_config()]
#'
#' @export
#' @examples
#' \dontrun{
#' db_wn_upsert_type_config(name = "Termination Warning", desc = "Notice", user_id = 42L)
#' }
db_wn_upsert_type_config <- function(
  record_id = NULL,
  name,
  desc,
  web_header = NULL,
  is_active = TRUE,
  user_id,
  conn_name = "dit"
) {
  fn_name <- as.character(match.call()[[1]])
  log_event(paste("Starting", fn_name), debug = TRUE)
  on.exit(log_event(paste("Finished", fn_name)), add = TRUE)

  if (
    missing(user_id) ||
      is.null(user_id) ||
      is.na(suppressWarnings(as.integer(user_id)))
  ) {
    log_event(paste0(fn_name, " failed: invalid user_id"), type = 2)
    return(list(ok = FALSE, error = "Invalid user_id"))
  }

  schema <- utils_resolve_schema("db_schema_01sr")
  act_int <- as.integer(isTRUE(is_active))
  uid_int <- as.integer(user_id)
  hdr_val <- if (
    !is.null(web_header) && nzchar(trimws(as.character(web_header)))
  ) {
    trimws(as.character(web_header))
  } else {
    NA_character_
  }

  tryCatch(
    {
      conn <- sql_manager(conn_name)
      on.exit(try(DBI::dbDisconnect(conn), silent = TRUE), add = TRUE)

      if (is.null(record_id) || is.na(record_id)) {
        query <- glue::glue_sql(
          "
          INSERT INTO {`schema`}.[wn_conf_type] (
            [wn_type_name], [wn_type_desc], [wn_web_header], [wn_type_active],
            [created_by], [created_on], [updated_by], [updated_on]
          ) VALUES (
            {name}, {desc}, {hdr_val}, {act_int},
            {uid_int}, GETDATE(), {uid_int}, GETDATE()
          );
          ",
          .con = conn
        )
        action_lbl <- "INSERT"
        rec_audit <- NULL
      } else {
        rec_int <- as.integer(record_id)
        query <- glue::glue_sql(
          "
          UPDATE {`schema`}.[wn_conf_type]
          SET [wn_type_name]   = {name},
              [wn_type_desc]   = {desc},
              [wn_web_header]  = {hdr_val},
              [wn_type_active] = {act_int},
              [updated_by]     = {uid_int},
              [updated_on]     = GETDATE()
          WHERE [wn_type_id] = {rec_int};
          ",
          .con = conn
        )
        action_lbl <- "UPDATE"
        rec_audit <- rec_int
      }

      DBI::dbBegin(conn)
      tryCatch(
        {
          utils_db_execute(conn, query)
          DBI::dbCommit(conn)
          try(
            db_audit_insert(
              user_id = uid_int,
              action_type = action_lbl,
              target_table = "wn_conf_type",
              record_id = rec_audit,
              action_summary = as.character(query),
              conn = conn
            ),
            silent = TRUE
          )
          list(ok = TRUE, error = NULL)
        },
        error = function(e) {
          try(DBI::dbRollback(conn), silent = TRUE)
          list(ok = FALSE, error = e$message)
        }
      )
    },
    error = function(e) {
      log_event(paste0(fn_name, " failed: ", e$message), type = 2)
      list(ok = FALSE, error = e$message)
    }
  )
}

# ==============================================================================
# 4. DATE (Milestone Date Config & Record Tracking)
# ==============================================================================

#' Retrieve Warning Notice date configurations
#'
#' Fetches all rows from `[wn_conf_date]` within
#' `utils_resolve_schema("db_schema_01sr")`.
#'
#' @details
#' Queries `[wn_conf_date]` via [utils_db_get_query()].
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
#'   of date configuration rows, or `NULL` on error.
#'
#' @family wn database functions
#' @seealso [db_wn_upsert_date_config()], [db_wn_get_record_dates()]
#'
#' @export
#' @examples
#' \dontrun{
#' dates_cfg <- db_wn_get_date_config()
#' }
db_wn_get_date_config <- function(conn_name = "dit") {
  fn_name <- as.character(match.call()[[1]])
  log_event(paste("Starting", fn_name), debug = TRUE)
  on.exit(log_event(paste("Finished", fn_name)), add = TRUE)

  schema <- utils_resolve_schema("db_schema_01sr")

  tryCatch(
    {
      conn <- sql_manager(conn_name)
      on.exit(try(DBI::dbDisconnect(conn), silent = TRUE), add = TRUE)

      query <- glue::glue_sql(
        "SELECT * FROM {`schema`}.[wn_conf_date];",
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

#' Insert or update a Warning Notice date configuration row
#'
#' Inserts a new row or updates an existing row in `[wn_conf_date]` inside a
#' transaction and logs the SQL via [db_audit_insert()].
#'
#' @details
#' Targets `[wn_conf_date]` within `utils_resolve_schema("db_schema_01sr")`.
#'
#' @section Side Effects:
#' \itemize{
#'   \item Inserts or updates `[wn_conf_date]` and logs to `[audit_logs]`
#'   \item Opens and closes a database connection via [sql_manager()]
#'   \item Writes debug start/completion entries and error logs via [log_event()]
#' }
#'
#' @param record_id Optional integer scalar. Existing `wn_date_id` to update,
#'   or `NULL` to insert a new row. Defaults to `NULL`.
#' @param name Character scalar. Date milestone name.
#' @param desc Character scalar. Date milestone description.
#' @param is_active Logical scalar. Active status flag. Defaults to `TRUE`.
#' @param user_id Integer scalar. Canonical user ID performing the change.
#' @param conn_name Character scalar. Database configuration alias passed to
#'   [sql_manager()]. Defaults to `"dit"`.
#'
#' @return A `list` with `ok` (logical scalar) and `error` (character scalar or `NULL`).
#'
#' @family wn database functions
#' @seealso [db_wn_get_date_config()]
#'
#' @export
#' @examples
#' \dontrun{
#' db_wn_upsert_date_config(name = "Issue Date", desc = "Notice issued", user_id = 42L)
#' }
db_wn_upsert_date_config <- function(
  record_id = NULL,
  name,
  desc,
  is_active = TRUE,
  user_id,
  conn_name = "dit"
) {
  fn_name <- as.character(match.call()[[1]])
  log_event(paste("Starting", fn_name), debug = TRUE)
  on.exit(log_event(paste("Finished", fn_name)), add = TRUE)

  if (
    missing(user_id) ||
      is.null(user_id) ||
      is.na(suppressWarnings(as.integer(user_id)))
  ) {
    log_event(paste0(fn_name, " failed: invalid user_id"), type = 2)
    return(list(ok = FALSE, error = "Invalid user_id"))
  }

  schema <- utils_resolve_schema("db_schema_01sr")
  act_int <- as.integer(isTRUE(is_active))
  uid_int <- as.integer(user_id)

  tryCatch(
    {
      conn <- sql_manager(conn_name)
      on.exit(try(DBI::dbDisconnect(conn), silent = TRUE), add = TRUE)

      if (is.null(record_id) || is.na(record_id)) {
        query <- glue::glue_sql(
          "
          INSERT INTO {`schema`}.[wn_conf_date] (
            [wn_date_name], [wn_date_desc], [wn_date_active],
            [created_by], [created_on], [updated_by], [updated_on]
          ) VALUES (
            {name}, {desc}, {act_int},
            {uid_int}, GETDATE(), {uid_int}, GETDATE()
          );
          ",
          .con = conn
        )
        action_lbl <- "INSERT"
        rec_audit <- NULL
      } else {
        rec_int <- as.integer(record_id)
        query <- glue::glue_sql(
          "
          UPDATE {`schema`}.[wn_conf_date]
          SET [wn_date_name]   = {name},
              [wn_date_desc]   = {desc},
              [wn_date_active] = {act_int},
              [updated_by]     = {uid_int},
              [updated_on]     = GETDATE()
          WHERE [wn_date_id] = {rec_int};
          ",
          .con = conn
        )
        action_lbl <- "UPDATE"
        rec_audit <- rec_int
      }

      DBI::dbBegin(conn)
      tryCatch(
        {
          utils_db_execute(conn, query)
          DBI::dbCommit(conn)
          try(
            db_audit_insert(
              user_id = uid_int,
              action_type = action_lbl,
              target_table = "wn_conf_date",
              record_id = rec_audit,
              action_summary = as.character(query),
              conn = conn
            ),
            silent = TRUE
          )
          list(ok = TRUE, error = NULL)
        },
        error = function(e) {
          try(DBI::dbRollback(conn), silent = TRUE)
          list(ok = FALSE, error = e$message)
        }
      )
    },
    error = function(e) {
      log_event(paste0(fn_name, " failed: ", e$message), type = 2)
      list(ok = FALSE, error = e$message)
    }
  )
}

#' Retrieve milestone dates for a Warning Notice
#'
#' Fetches tracking rows from `[wn_date_tracking]` left-joined with
#' `[wn_conf_date]` for `wn_id`, ordered by `wn_date` and `wn_date_tracking_id`.
#'
#' @details
#' Queries `[wn_date_tracking]` and `[wn_conf_date]` within
#' `utils_resolve_schema("db_schema_01sr")`.
#'
#' @section Side Effects:
#' \itemize{
#'   \item Opens and closes a database connection via [sql_manager()]
#'   \item Writes debug start/completion entries and error logs via [log_event()]
#' }
#'
#' @param wn_id Integer scalar. Primary key warning notice ID (`wn_id`).
#' @param conn_name Character scalar. Database configuration alias passed to
#'   [sql_manager()]. Defaults to `"dit"`.
#'
#' @return A `data.frame` (or `tibble`, depending on [utils_db_get_query()])
#'   of milestone dates, or `NULL` on invalid input or error.
#'
#' @family wn database functions
#' @seealso [db_wn_save_record_date_and_status()], [db_wn_count_user_removals_ay()]
#'
#' @export
#' @examples
#' \dontrun{
#' dates <- db_wn_get_record_dates(wn_id = 12L)
#' }
db_wn_get_record_dates <- function(wn_id, conn_name = "dit") {
  fn_name <- as.character(match.call()[[1]])
  log_event(paste("Starting", fn_name), debug = TRUE)
  on.exit(log_event(paste("Finished", fn_name)), add = TRUE)

  wid <- suppressWarnings(as.integer(wn_id))
  if (length(wid) != 1L || is.na(wid)) {
    log_event(paste0(fn_name, " failed: invalid wn_id"), type = 2)
    return(NULL)
  }

  schema <- utils_resolve_schema("db_schema_01sr")

  tryCatch(
    {
      conn <- sql_manager(conn_name)
      on.exit(try(DBI::dbDisconnect(conn), silent = TRUE), add = TRUE)

      query <- glue::glue_sql(
        "
        SELECT
          d.[wn_date_tracking_id],
          d.[wn_id],
          d.[wn_date_id],
          c.[wn_date_name],
          c.[wn_date_desc],
          d.[wn_date],
          d.[wn_date_notes],
          d.[created_by],
          d.[created_on],
          d.[updated_by],
          d.[updated_on]
        FROM {`schema`}.[wn_date_tracking] d
        LEFT JOIN {`schema`}.[wn_conf_date] c
          ON d.[wn_date_id] = c.[wn_date_id]
        WHERE d.[wn_id] = {wid}
        ORDER BY d.[wn_date] ASC, d.[wn_date_tracking_id] ASC;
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

#' Insert or update a milestone date and update derived WN status
#'
#' Inserts or updates a row in `[wn_date_tracking]` and updates `[wn_status_id]`
#' (and `[first_published_date]` when `wn_date_id == 4L`) on `[wn_records]`
#' inside a transaction.
#'
#' @details
#' Targets `utils_resolve_schema("db_schema_01sr")` and logs executed SQL via
#' [db_audit_insert()].
#'
#' @section Side Effects:
#' \itemize{
#'   \item Inserts/updates `[wn_date_tracking]`, updates `[wn_records]`, and logs to `[audit_logs]`
#'   \item Opens and closes a database connection via [sql_manager()]
#'   \item Writes debug start/completion entries and error logs via [log_event()]
#' }
#'
#' @param wn_id Integer scalar. Target warning notice ID (`wn_id`).
#' @param date_row_id Optional integer scalar. Existing `wn_date_tracking_id` to
#'   update, or `NULL` to insert. Defaults to `NULL`.
#' @param wn_date_id Integer scalar. Milestone date type ID (`wn_date_id`).
#' @param milestone_date `Date` or character scalar. Milestone date.
#' @param notes Character scalar. Milestone notes. Defaults to `""`.
#' @param derived_status_id Integer scalar. Resulting `wn_status_id`.
#' @param user_id Integer scalar. Canonical user ID performing the update.
#' @param conn_name Character scalar. Database configuration alias passed to
#'   [sql_manager()]. Defaults to `"dit"`.
#'
#' @return A `list` with `ok` (logical scalar) and `error` (character scalar or `NULL`).
#'
#' @family wn database functions
#' @seealso [db_wn_get_record_dates()], [db_audit_insert()]
#'
#' @export
#' @examples
#' \dontrun{
#' db_wn_save_record_date_and_status(
#'   wn_id = 12L,
#'   wn_date_id = 3L,
#'   milestone_date = Sys.Date(),
#'   derived_status_id = 4L,
#'   user_id = 42L
#' )
#' }
db_wn_save_record_date_and_status <- function(
  wn_id,
  date_row_id = NULL,
  wn_date_id,
  milestone_date,
  notes = "",
  derived_status_id,
  user_id,
  conn_name = "dit"
) {
  fn_name <- as.character(match.call()[[1]])
  log_event(paste("Starting", fn_name), debug = TRUE)
  on.exit(log_event(paste("Finished", fn_name)), add = TRUE)

  wn_int <- suppressWarnings(as.integer(wn_id))
  conf_id <- suppressWarnings(as.integer(wn_date_id))
  stat_int <- suppressWarnings(as.integer(derived_status_id))
  uid_int <- suppressWarnings(as.integer(user_id))
  dt_str <- if (
    !missing(milestone_date) &&
      !is.null(milestone_date) &&
      !is.na(as.Date(milestone_date))
  ) {
    as.character(as.Date(milestone_date))
  } else {
    NA_character_
  }

  if (
    length(wn_int) != 1L ||
      is.na(wn_int) ||
      length(conf_id) != 1L ||
      is.na(conf_id) ||
      length(stat_int) != 1L ||
      is.na(stat_int) ||
      length(uid_int) != 1L ||
      is.na(uid_int) ||
      is.na(dt_str)
  ) {
    log_event(paste0(fn_name, " failed: invalid required parameters"), type = 2)
    return(list(ok = FALSE, error = "Invalid required parameters"))
  }

  schema <- utils_resolve_schema("db_schema_01sr")

  tryCatch(
    {
      conn <- sql_manager(conn_name)
      on.exit(try(DBI::dbDisconnect(conn), silent = TRUE), add = TRUE)

      if (is.null(date_row_id) || is.na(date_row_id)) {
        action_lbl <- "INSERT"
        q_date <- glue::glue_sql(
          "
          INSERT INTO {`schema`}.[wn_date_tracking] (
            [wn_id], [wn_date_id], [wn_date], [wn_date_notes],
            [created_by], [created_on], [updated_by], [updated_on]
          ) VALUES (
            {wn_int}, {conf_id}, {dt_str}, {notes},
            {uid_int}, GETDATE(), {uid_int}, GETDATE()
          );
          ",
          .con = conn
        )
      } else {
        action_lbl <- "UPDATE"
        row_int <- as.integer(date_row_id)
        q_date <- glue::glue_sql(
          "
          UPDATE {`schema`}.[wn_date_tracking]
          SET [wn_date_id]    = {conf_id},
              [wn_date]       = {dt_str},
              [wn_date_notes] = {notes},
              [updated_by]    = {uid_int},
              [updated_on]    = GETDATE()
          WHERE [wn_date_tracking_id] = {row_int};
          ",
          .con = conn
        )
      }

      pub_col_sql <- if (conf_id == 4L) {
        glue::glue_sql(
          ", [first_published_date] = COALESCE([first_published_date], {dt_str})",
          .con = conn
        )
      } else {
        DBI::SQL("")
      }

      q_status <- glue::glue_sql(
        "
        UPDATE {`schema`}.[wn_records]
        SET [wn_status_id] = {stat_int},
            [updated_by]   = {uid_int},
            [updated_on]   = GETDATE()
            {pub_col_sql}
        WHERE [wn_id] = {wn_int};
        ",
        .con = conn
      )

      DBI::dbBegin(conn)
      tryCatch(
        {
          utils_db_execute(conn, q_date)
          utils_db_execute(conn, q_status)
          DBI::dbCommit(conn)

          try(
            db_audit_insert(
              user_id = uid_int,
              action_type = action_lbl,
              target_table = "wn_date_tracking",
              record_id = wn_int,
              action_summary = paste(
                as.character(q_date),
                as.character(q_status),
                sep = "\n"
              ),
              conn = conn
            ),
            silent = TRUE
          )
          list(ok = TRUE, error = NULL)
        },
        error = function(e) {
          try(DBI::dbRollback(conn), silent = TRUE)
          list(ok = FALSE, error = e$message)
        }
      )
    },
    error = function(e) {
      log_event(paste0(fn_name, " failed: ", e$message), type = 2)
      list(ok = FALSE, error = e$message)
    }
  )
}

#' Derive Warning Notice status on date add or amend
#'
#' Pure helper applying monotonic status precedence (`Issued [4] < Published [5] < Removed [7] < Exception Applied [8]`).
#'
#' @param wn_date_id Integer scalar of the saved `wn_date_id`.
#' @param current_status_id Integer scalar representing current `wn_status_id`.
#'   Defaults to `1L`.
#' @param is_edit Logical scalar (`TRUE` if amending an existing date row).
#'   Defaults to `FALSE`.
#' @param remaining_type_ids Integer vector of other `wn_date_id`s on the WN.
#' @return Integer scalar representing the resulting `wn_status_id`.
#' @noRd
.derive_wn_status_on_date_change <- function(
  wn_date_id,
  current_status_id = 1L,
  is_edit = FALSE,
  remaining_type_ids = integer(0)
) {
  rank_of_status <- function(st) {
    switch(
      as.character(st),
      "4" = 1L,
      "5" = 2L,
      "7" = 3L,
      "8" = 4L,
      0L
    )
  }

  date_to_status <- function(dt_id) {
    switch(
      as.character(dt_id),
      "3" = 4L,
      "4" = 5L,
      "5" = 7L,
      "6" = 8L,
      NA_integer_
    )
  }

  cur <- suppressWarnings(as.integer(current_status_id %||% 1L))
  mapped_status <- date_to_status(as.integer(wn_date_id))

  if (is.na(mapped_status)) {
    return(cur)
  }

  if (!isTRUE(is_edit)) {
    if (rank_of_status(mapped_status) > rank_of_status(cur)) {
      return(mapped_status)
    }
    return(cur)
  }

  all_candidates <- c(
    vapply(as.integer(remaining_type_ids), date_to_status, integer(1)),
    mapped_status
  )
  all_candidates <- all_candidates[!is.na(all_candidates)]

  if (length(all_candidates) == 0L) {
    return(mapped_status)
  }

  ranks <- vapply(all_candidates, rank_of_status, integer(1))
  all_candidates[[which.max(ranks)]]
}

# ==============================================================================
# 5. SCRAPED (Scraped Post Notices & GOV.UK Online Notices)
# ==============================================================================

#' Retrieve scraped post notices
#'
#' Returns rows from `[twn_post_notices]`, optionally filtered by `twn_id`,
#' ordered by `published_date` descending.
#'
#' @details
#' Queries `[twn_post_notices]` within `utils_resolve_schema("db_schema_01a")`.
#'
#' @section Side Effects:
#' \itemize{
#'   \item Opens and closes a database connection via [sql_manager()]
#'   \item Writes debug start/completion entries and error logs via [log_event()]
#' }
#'
#' @param twn_id Optional integer scalar. Filters to a specific notice ID.
#'   Defaults to `NULL`.
#' @param conn_name Character scalar. Database configuration alias passed to
#'   [sql_manager()]. Defaults to `"dit"`.
#'
#' @return A `data.frame` (or `tibble`, depending on [utils_db_get_query()])
#'   of scraped post notices, or `NULL` on invalid input or error:
#'   \describe{
#'     \item{`post_twn_id`}{Integer. Primary key scraped post ID.}
#'     \item{`urn`}{Integer or character. School URN.}
#'     \item{`twn_id`}{Integer. Linked warning notice ID.}
#'     \item{`school_name`}{Character. School name.}
#'     \item{`la`}{Character. Local authority name.}
#'     \item{`region`}{Character. Region name.}
#'     \item{`reason`}{Character. Notice reason.}
#'     \item{`last_scraped_post`}{Date or POSIXct. Last scraped date.}
#'     \item{`first_scraped_post`}{Date or POSIXct. First scraped date.}
#'     \item{`region_link`}{Character. Region URL.}
#'     \item{`school_link`}{Character. School URL.}
#'     \item{`published_date`}{Date or POSIXct. Publication date.}
#'   }
#'
#' @family wn database functions
#' @seealso [db_wn_insert_scraped_post()], [db_wn_update_scraped_post()],
#'   [db_wn_link_post_to_master()]
#'
#' @export
#' @examples
#' \dontrun{
#' posts <- db_wn_get_scraped_posts()
#' }
db_wn_get_scraped_posts <- function(twn_id = NULL, conn_name = "dit") {
  fn_name <- as.character(match.call()[[1]])
  log_event(paste("Starting", fn_name), debug = TRUE)
  on.exit(log_event(paste("Finished", fn_name)), add = TRUE)

  tid <- NULL
  if (!is.null(twn_id)) {
    tid <- suppressWarnings(as.integer(twn_id))
    if (length(tid) != 1L || is.na(tid)) {
      log_event(paste0(fn_name, " failed: invalid twn_id"), type = 2)
      return(NULL)
    }
  }

  schema <- utils_resolve_schema("db_schema_01a")

  tryCatch(
    {
      conn <- sql_manager(conn_name)
      on.exit(try(DBI::dbDisconnect(conn), silent = TRUE), add = TRUE)

      twn_id_check <- if (!is.null(tid)) {
        glue::glue_sql("WHERE [twn_id] = {tid}", .con = conn)
      } else {
        DBI::SQL("")
      }

      query <- glue::glue_sql(
        "
        SELECT
          [post_twn_id],
          [urn],
          [twn_id],
          [school_name],
          [la],
          [region],
          [reason],
          [last_scraped_post],
          [first_scraped_post],
          [region_link],
          [school_link],
          [published_date]
        FROM {`schema`}.[twn_post_notices]
        {twn_id_check}
        ORDER BY [published_date] DESC;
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

#' Insert a scraped post notice row
#'
#' Writes a newly scraped notice entry into `[twn_post_notices]`.
#'
#' @details
#' Inserts into `[twn_post_notices]` within `utils_resolve_schema("db_schema_01a")`.
#'
#' @section Side Effects:
#' \itemize{
#'   \item Inserts a row into `[twn_post_notices]`
#'   \item Opens and closes a database connection via [sql_manager()]
#'   \item Writes debug start/completion entries and error logs via [log_event()]
#' }
#'
#' @param post_data Named list or row containing columns for `[twn_post_notices]`.
#' @param conn_name Character scalar. Database configuration alias passed to
#'   [sql_manager()]. Defaults to `"dit"`.
#'
#' @return Integer scalar number of affected rows (`0L` on validation failure or error).
#'
#' @family wn database functions
#' @seealso [db_wn_get_scraped_posts()], [db_wn_update_scraped_post()]
#'
#' @export
#' @examples
#' \dontrun{
#' db_wn_insert_scraped_post(post_data)
#' }
db_wn_insert_scraped_post <- function(post_data, conn_name = "dit") {
  fn_name <- as.character(match.call()[[1]])
  log_event(paste("Starting", fn_name), debug = TRUE)
  on.exit(log_event(paste("Finished", fn_name)), add = TRUE)

  if (missing(post_data) || is.null(post_data)) {
    log_event(paste0(fn_name, " failed: invalid post_data"), type = 2)
    return(0L)
  }

  schema <- utils_resolve_schema("db_schema_01a")

  tryCatch(
    {
      conn <- sql_manager(conn_name)
      on.exit(try(DBI::dbDisconnect(conn), silent = TRUE), add = TRUE)

      query <- glue::glue_sql(
        "
        INSERT INTO {`schema`}.[twn_post_notices] (
          [urn],
          [twn_id],
          [school_name],
          [la],
          [region],
          [reason],
          [last_scraped_post],
          [first_scraped_post],
          [region_link],
          [school_link],
          [published_date]
        ) VALUES (
          {post_data$urn},
          {post_data$twn_id},
          {post_data$school_name},
          {post_data$la},
          {post_data$region},
          {post_data$reason},
          {post_data$last_scraped_post},
          {post_data$first_scraped_post},
          {post_data$region_link},
          {post_data$school_link},
          {post_data$published_date}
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

#' Update an existing scraped post notice
#'
#' Updates `[last_scraped_post]` for a scraped post row identified by `post_twn_id`.
#'
#' @details
#' Updates `[twn_post_notices]` within `utils_resolve_schema("db_schema_01a")`.
#'
#' @section Side Effects:
#' \itemize{
#'   \item Updates a row in `[twn_post_notices]`
#'   \item Opens and closes a database connection via [sql_manager()]
#'   \item Writes debug start/completion entries and error logs via [log_event()]
#' }
#'
#' @param post_twn_id Integer scalar. Primary key `post_twn_id`.
#' @param update_data Named list or row containing `last_scraped_post`.
#' @param conn_name Character scalar. Database configuration alias passed to
#'   [sql_manager()]. Defaults to `"dit"`.
#'
#' @return Integer scalar number of affected rows (`0L` on validation failure or error).
#'
#' @family wn database functions
#' @seealso [db_wn_get_scraped_posts()], [db_wn_link_post_to_master()]
#'
#' @export
#' @examples
#' \dontrun{
#' db_wn_update_scraped_post(1L, list(last_scraped_post = Sys.Date()))
#' }
db_wn_update_scraped_post <- function(
  post_twn_id,
  update_data,
  conn_name = "dit"
) {
  fn_name <- as.character(match.call()[[1]])
  log_event(paste("Starting", fn_name), debug = TRUE)
  on.exit(log_event(paste("Finished", fn_name)), add = TRUE)

  pid <- suppressWarnings(as.integer(post_twn_id))
  if (
    length(pid) != 1L ||
      is.na(pid) ||
      missing(update_data) ||
      is.null(update_data)
  ) {
    log_event(
      paste0(fn_name, " failed: invalid post_twn_id or update_data"),
      type = 2
    )
    return(0L)
  }

  schema <- utils_resolve_schema("db_schema_01a")

  tryCatch(
    {
      conn <- sql_manager(conn_name)
      on.exit(try(DBI::dbDisconnect(conn), silent = TRUE), add = TRUE)

      query <- glue::glue_sql(
        "
        UPDATE {`schema`}.[twn_post_notices]
        SET [last_scraped_post] = {update_data$last_scraped_post}
        WHERE [post_twn_id] = {pid};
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

#' Bind a master ID to a scraped staging record
#'
#' Updates `[twn_id]` on `[twn_post_notices]` for `post_twn_id`.
#'
#' @details
#' Updates `[twn_post_notices]` within `utils_resolve_schema("db_schema_01a")`.
#'
#' @section Side Effects:
#' \itemize{
#'   \item Updates a row in `[twn_post_notices]`
#'   \item Opens and closes a database connection via [sql_manager()]
#'   \item Writes debug start/completion entries and error logs via [log_event()]
#' }
#'
#' @param post_twn_id Integer scalar. Primary key `post_twn_id`.
#' @param twn_id Integer scalar. Master warning notice ID (`twn_id`).
#' @param conn_name Character scalar. Database configuration alias passed to
#'   [sql_manager()]. Defaults to `"dit"`.
#'
#' @return Integer scalar number of affected rows (`0L` on validation failure or error).
#'
#' @family wn database functions
#' @seealso [db_wn_get_scraped_posts()], [db_wn_update_scraped_post()]
#'
#' @export
#' @examples
#' \dontrun{
#' db_wn_link_post_to_master(post_twn_id = 1L, twn_id = 50L)
#' }
db_wn_link_post_to_master <- function(post_twn_id, twn_id, conn_name = "dit") {
  fn_name <- as.character(match.call()[[1]])
  log_event(paste("Starting", fn_name), debug = TRUE)
  on.exit(log_event(paste("Finished", fn_name)), add = TRUE)

  pid <- suppressWarnings(as.integer(post_twn_id))
  tid <- suppressWarnings(as.integer(twn_id))
  if (length(pid) != 1L || is.na(pid) || length(tid) != 1L || is.na(tid)) {
    log_event(
      paste0(fn_name, " failed: invalid post_twn_id or twn_id"),
      type = 2
    )
    return(0L)
  }

  schema <- utils_resolve_schema("db_schema_01a")

  tryCatch(
    {
      conn <- sql_manager(conn_name)
      on.exit(try(DBI::dbDisconnect(conn), silent = TRUE), add = TRUE)

      query <- glue::glue_sql(
        "
        UPDATE {`schema`}.[twn_post_notices]
        SET [twn_id] = {tid}
        WHERE [post_twn_id] = {pid};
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

#' Fetch scraped GOV.UK online notices
#'
#' Retrieves all rows from `[wn_online_notices]`.
#'
#' @details
#' Queries `[wn_online_notices]` within `utils_resolve_schema("db_schema_01sr")`.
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
#'   of scraped GOV.UK online notice rows, or `NULL` on error.
#'
#' @family wn database functions
#' @seealso [db_wn_link_online_notice()]
#'
#' @export
#' @examples
#' \dontrun{
#' online <- db_wn_get_online_notices()
#' }
db_wn_get_online_notices <- function(conn_name = "dit") {
  fn_name <- as.character(match.call()[[1]])
  log_event(paste("Starting", fn_name), debug = TRUE)
  on.exit(log_event(paste("Finished", fn_name)), add = TRUE)

  schema_01sr <- utils_resolve_schema("db_schema_01sr")

  tryCatch(
    {
      conn <- sql_manager(conn_name)
      on.exit(try(DBI::dbDisconnect(conn), silent = TRUE), add = TRUE)

      query <- glue::glue_sql(
        "SELECT * FROM {`schema_01sr`}.[wn_online_notices];",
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

#' Link a scraped GOV.UK online notice to a Warning Notice
#'
#' Sets `[wn_id]` on `[wn_online_notices]` for `online_post_id` inside a
#' transaction and records an audit entry via [db_audit_insert()].
#'
#' @details
#' Updates `[wn_online_notices]` within `utils_resolve_schema("db_schema_01sr")`
#' and calls [db_audit_insert()].
#'
#' @section Side Effects:
#' \itemize{
#'   \item Updates a row in `[wn_online_notices]` and logs to `[audit_logs]`
#'   \item Opens and closes a database connection via [sql_manager()]
#'   \item Writes debug start/completion entries and error logs via [log_event()]
#' }
#'
#' @param online_post_id Integer scalar. Primary key `wn_online_notice_id`.
#' @param wn_id Integer scalar. Target warning notice ID (`wn_id`).
#' @param user_id Integer scalar. Canonical user ID performing the link.
#' @param conn_name Character scalar. Database configuration alias passed to
#'   [sql_manager()]. Defaults to `"dit"`.
#'
#' @return A `list` with `ok` (logical scalar) and `error` (character scalar or `NULL`).
#'
#' @family wn database functions
#' @seealso [db_wn_get_online_notices()]
#'
#' @export
#' @examples
#' \dontrun{
#' db_wn_link_online_notice(online_post_id = 5L, wn_id = 12L, user_id = 42L)
#' }
db_wn_link_online_notice <- function(
  online_post_id,
  wn_id,
  user_id,
  conn_name = "dit"
) {
  fn_name <- as.character(match.call()[[1]])
  log_event(paste("Starting", fn_name), debug = TRUE)
  on.exit(log_event(paste("Finished", fn_name)), add = TRUE)

  oid <- suppressWarnings(as.integer(online_post_id))
  wid <- suppressWarnings(as.integer(wn_id))
  uid_int <- suppressWarnings(as.integer(user_id))

  if (
    length(oid) != 1L ||
      is.na(oid) ||
      length(wid) != 1L ||
      is.na(wid) ||
      length(uid_int) != 1L ||
      is.na(uid_int)
  ) {
    log_event(paste0(fn_name, " failed: invalid parameters"), type = 2)
    return(list(ok = FALSE, error = "Invalid parameters"))
  }

  schema <- utils_resolve_schema("db_schema_01sr")

  tryCatch(
    {
      conn <- sql_manager(conn_name)
      on.exit(try(DBI::dbDisconnect(conn), silent = TRUE), add = TRUE)

      query <- glue::glue_sql(
        "
        UPDATE {`schema`}.[wn_online_notices]
        SET [wn_id] = {wid}
        WHERE [wn_online_notice_id] = {oid};
        ",
        .con = conn
      )

      DBI::dbBegin(conn)
      tryCatch(
        {
          utils_db_execute(conn, query)
          DBI::dbCommit(conn)
          try(
            db_audit_insert(
              user_id = uid_int,
              action_type = "UPDATE",
              target_table = "wn_online_notices",
              record_id = oid,
              action_summary = as.character(query),
              conn = conn
            ),
            silent = TRUE
          )
          list(ok = TRUE, error = NULL)
        },
        error = function(e) {
          try(DBI::dbRollback(conn), silent = TRUE)
          list(ok = FALSE, error = e$message)
        }
      )
    },
    error = function(e) {
      log_event(paste0(fn_name, " failed: ", e$message), type = 2)
      list(ok = FALSE, error = e$message)
    }
  )
}

# ==============================================================================
# 6. ANALYTICS (Counts & Regional Admin Scope)
# ==============================================================================

#' Count removal dates logged by user in current academic year
#'
#' Counts distinct warning notices with `wn_date_id = 5` (Removal Date) and
#' `wn_date >= ay_start` attributed to `user_id` via
#' `COALESCE(updated_by, created_by)`.
#'
#' @details
#' Queries `[wn_date_tracking]` within `utils_resolve_schema("db_schema_01sr")`.
#' When `ay_start` is `NULL` (default), computes the start of the current UK
#' academic year (1 September).
#'
#' @section Side Effects:
#' \itemize{
#'   \item Opens and closes a database connection via [sql_manager()]
#'   \item Writes debug start/completion entries and error logs via [log_event()]
#' }
#'
#' @param user_id Integer scalar. Canonical user ID.
#' @param ay_start Optional `Date` or character scalar (`"YYYY-MM-DD"`). Academic
#'   year start date. If `NULL` (default), defaults to 1 September of the
#'   current UK academic year.
#' @param conn_name Character scalar. Database configuration alias passed to
#'   [sql_manager()]. Defaults to `"dit"`.
#'
#' @return Integer scalar count (`0L` on invalid input or error).
#'
#' @family wn database functions
#' @seealso [db_wn_get_record_dates()]
#'
#' @export
#' @examples
#' \dontrun{
#' db_wn_count_user_removals_ay(user_id = 42L)
#' }
db_wn_count_user_removals_ay <- function(
  user_id,
  ay_start = NULL,
  conn_name = "dit"
) {
  fn_name <- as.character(match.call()[[1]])
  log_event(paste("Starting", fn_name), debug = TRUE)
  on.exit(log_event(paste("Finished", fn_name)), add = TRUE)

  uid <- suppressWarnings(as.integer(user_id))
  if (length(uid) != 1L || is.na(uid)) {
    log_event(paste0(fn_name, " failed: invalid user_id"), type = 2)
    return(0L)
  }

  ay_date <- if (is.null(ay_start)) {
    today <- Sys.Date()
    yr <- as.integer(format(today, "%Y"))
    mo <- as.integer(format(today, "%m"))
    as.Date(sprintf("%04d-09-01", if (mo >= 9L) yr else yr - 1L))
  } else {
    suppressWarnings(as.Date(ay_start))
  }

  if (length(ay_date) != 1L || is.na(ay_date)) {
    log_event(paste0(fn_name, " failed: invalid ay_start"), type = 2)
    return(0L)
  }

  schema <- utils_resolve_schema("db_schema_01sr")

  tryCatch(
    {
      conn <- sql_manager(conn_name)
      on.exit(try(DBI::dbDisconnect(conn), silent = TRUE), add = TRUE)

      query <- glue::glue_sql(
        "
        SELECT COUNT(DISTINCT [wn_id]) AS [n]
        FROM {`schema`}.[wn_date_tracking]
        WHERE [wn_date_id] = 5
          AND [wn_date] >= {as.character(ay_date)}
          AND COALESCE([updated_by], [created_by]) = {uid};
        ",
        .con = conn
      )

      res <- utils_db_get_query(conn, query)
      if (is.null(res) || nrow(res) == 0L) 0L else as.integer(res$n[1])
    },
    error = function(e) {
      log_event(paste0(fn_name, " failed: ", e$message), type = 2)
      0L
    }
  )
}

#' Resolve all managed regions for a regional admin
#'
#' Fetches active role assignments where `role_id > 3` for `user_id` and
#' `app_id`, stripping trailing `" Admin"` suffixes to return unique region names.
#'
#' @details
#' Joins `[user_role_assignments]` and `[roles_config]` within
#' `utils_resolve_schema("db_schema_01sr")`.
#'
#' @section Side Effects:
#' \itemize{
#'   \item Opens and closes a database connection via [sql_manager()]
#'   \item Writes debug start/completion entries and error logs via [log_event()]
#' }
#'
#' @param user_id Integer scalar. Canonical user ID.
#' @param app_id Integer scalar. Application ID. Defaults to `utils_get_app_id()`.
#' @param conn_name Character scalar. Database configuration alias passed to
#'   [sql_manager()]. Defaults to `"dit"`.
#'
#' @return Character vector of unique region names (`character(0)` if none or on error).
#'
#' @family wn database functions
#' @export
#' @examples
#' \dontrun{
#' db_wn_resolve_user_regions(user_id = 42L)
#' }
db_wn_resolve_user_regions <- function(
  user_id,
  app_id = utils_get_app_id(),
  conn_name = "dit"
) {
  fn_name <- as.character(match.call()[[1]])
  log_event(paste("Starting", fn_name), debug = TRUE)
  on.exit(log_event(paste("Finished", fn_name)), add = TRUE)

  uid <- suppressWarnings(as.integer(user_id))
  aid <- suppressWarnings(as.integer(app_id))
  if (length(uid) != 1L || is.na(uid) || length(aid) != 1L || is.na(aid)) {
    log_event(paste0(fn_name, " failed: invalid user_id or app_id"), type = 2)
    return(character(0))
  }

  schema <- utils_resolve_schema("db_schema_01sr")

  tryCatch(
    {
      conn <- sql_manager(conn_name)
      on.exit(try(DBI::dbDisconnect(conn), silent = TRUE), add = TRUE)

      query <- glue::glue_sql(
        "
        SELECT r.[friendly_name]
        FROM {`schema`}.[user_role_assignments] ura
        INNER JOIN {`schema`}.[roles_config] r
          ON ura.[role_id] = r.[role_id]
        WHERE ura.[user_id] = {uid}
          AND ura.[app_id] = {aid}
          AND ura.[is_active] = 1
          AND r.[role_id] > 3
        ORDER BY r.[friendly_name] ASC;
        ",
        .con = conn
      )

      res <- utils_db_get_query(conn, query)
      if (is.null(res) || nrow(res) == 0L) {
        return(character(0))
      }

      regions <- trimws(sub(
        "\\s+Admin$",
        "",
        as.character(res$friendly_name),
        ignore.case = TRUE
      ))
      unique(regions[nzchar(regions)])
    },
    error = function(e) {
      log_event(paste0(fn_name, " failed: ", e$message), type = 2)
      character(0)
    }
  )
}

# ==============================================================================
# 7. FOLLOWS (Watchlists & Followed Warning Notices)
# ==============================================================================

#' Retrieve warning notice records followed by a user
#'
#' Queries `[wn_record_follow]` joined with `[wn_records]` and
#' `[wn_conf_status]` for a given `user_id`.
#'
#' @details
#' Queries `[wn_record_follow]`, `[wn_records]`, and `[wn_conf_status]`
#' within `utils_resolve_schema("db_schema_01sr")`.
#'
#' @section Side Effects:
#' \itemize{
#'   \item Opens and closes a database connection via [sql_manager()]
#'   \item Writes debug start/completion entries and error logs via [log_event()]
#' }
#'
#' @param user_id Integer scalar. Canonical user ID (`wn_follow_user_id`).
#' @param conn_name Character scalar. Database configuration alias passed to
#'   [sql_manager()]. Defaults to `"dit"`.
#'
#' @return A `data.frame` (or `tibble`, depending on [utils_db_get_query()])
#'   of followed warning notice records, or `NULL` on invalid input or error:
#'   \describe{
#'     \item{`wn_follow_id`}{Integer. Follow record ID.}
#'     \item{`wn_id`}{Integer. Warning notice ID.}
#'     \item{`urn`}{Integer. School URN.}
#'     \item{`school_name`}{Character. School name.}
#'     \item{`first_published_date`}{Date or POSIXct. First published date.}
#'     \item{`wn_status_id`}{Integer. Notice status ID.}
#'     \item{`wn_status_name`}{Character. Notice status name.}
#'     \item{`updated_on`}{POSIXct. Last update timestamp.}
#'   }
#'
#' @family wn database functions
#' @seealso [db_wn_get_record_watchers()], [db_wn_add_watcher_by_email()]
#'
#' @export
#' @examples
#' \dontrun{
#' watched <- db_wn_get_user_watched_notices(user_id = 42L)
#' }
db_wn_get_user_watched_notices <- function(user_id, conn_name = "dit") {
  fn_name <- as.character(match.call()[[1]])
  log_event(paste("Starting", fn_name), debug = TRUE)
  on.exit(log_event(paste("Finished", fn_name)), add = TRUE)

  uid <- suppressWarnings(as.integer(user_id))
  if (length(uid) != 1L || is.na(uid)) {
    log_event(paste0(fn_name, " failed: invalid user_id"), type = 2)
    return(NULL)
  }

  schema <- utils_resolve_schema("db_schema_01sr")

  tryCatch(
    {
      conn <- sql_manager(conn_name)
      on.exit(try(DBI::dbDisconnect(conn), silent = TRUE), add = TRUE)

      query <- glue::glue_sql(
        "
        SELECT
          f.[wn_follow_id],
          f.[wn_id],
          r.[urn],
          r.[school_name],
          r.[first_published_date],
          r.[wn_status_id],
          s.[wn_status_name],
          r.[updated_on]
        FROM {`schema`}.[wn_record_follow] f
        INNER JOIN {`schema`}.[wn_records] r
          ON f.[wn_id] = r.[wn_id]
        LEFT JOIN {`schema`}.[wn_conf_status] s
          ON r.[wn_status_id] = s.[wn_status_id]
        WHERE f.[wn_follow_user_id] = {uid};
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

#' Retrieve watchlist users for a Warning Notice
#'
#' Fetches follower rows from `[wn_record_follow]` left-joined with `[users]`
#' for `wn_id`, ordered by `email` ascending.
#'
#' @details
#' Queries `[wn_record_follow]` and `[users]` within
#' `utils_resolve_schema("db_schema_01sr")`.
#'
#' @section Side Effects:
#' \itemize{
#'   \item Opens and closes a database connection via [sql_manager()]
#'   \item Writes debug start/completion entries and error logs via [log_event()]
#' }
#'
#' @param wn_id Integer scalar. Primary key warning notice ID (`wn_id`).
#' @param conn_name Character scalar. Database configuration alias passed to
#'   [sql_manager()]. Defaults to `"dit"`.
#'
#' @return A `data.frame` (or `tibble`, depending on [utils_db_get_query()])
#'   of watchlist users, or `NULL` on invalid input or error:
#'   \describe{
#'     \item{`wn_follow_id`}{Integer. Follow record ID.}
#'     \item{`wn_follow_user_id`}{Integer. Following user ID.}
#'     \item{`username`}{Character. Username.}
#'     \item{`email`}{Character. User email.}
#'   }
#'
#' @family wn database functions
#' @seealso [db_wn_add_watcher_by_email()], [db_wn_remove_watcher()]
#'
#' @export
#' @examples
#' \dontrun{
#' watchers <- db_wn_get_record_watchers(wn_id = 12L)
#' }
db_wn_get_record_watchers <- function(wn_id, conn_name = "dit") {
  fn_name <- as.character(match.call()[[1]])
  log_event(paste("Starting", fn_name), debug = TRUE)
  on.exit(log_event(paste("Finished", fn_name)), add = TRUE)

  wid <- suppressWarnings(as.integer(wn_id))
  if (length(wid) != 1L || is.na(wid)) {
    log_event(paste0(fn_name, " failed: invalid wn_id"), type = 2)
    return(NULL)
  }

  schema <- utils_resolve_schema("db_schema_01sr")

  tryCatch(
    {
      conn <- sql_manager(conn_name)
      on.exit(try(DBI::dbDisconnect(conn), silent = TRUE), add = TRUE)

      query <- glue::glue_sql(
        "
        SELECT
          f.[wn_follow_id],
          f.[wn_follow_user_id],
          u.[username],
          u.[email]
        FROM {`schema`}.[wn_record_follow] f
        LEFT JOIN {`schema`}.[users] u
          ON f.[wn_follow_user_id] = u.[user_id]
        WHERE f.[wn_id] = {wid}
        ORDER BY u.[email] ASC;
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

#' Add a user to a Warning Notice watchlist by email
#'
#' Looks up `target_email` via [db_users_get_by_email()] and inserts a
#' duplicate-safe row into `[wn_record_follow]` inside a transaction.
#'
#' @details
#' Targets `[wn_record_follow]` within `utils_resolve_schema("db_schema_01sr")`
#' and logs the SQL via [db_audit_insert()].
#'
#' @section Side Effects:
#' \itemize{
#'   \item Inserts a row into `[wn_record_follow]` and logs to `[audit_logs]`
#'   \item Opens and closes a database connection via [sql_manager()]
#'   \item Writes debug start/completion entries and error logs via [log_event()]
#' }
#'
#' @param wn_id Integer scalar. Target warning notice ID (`wn_id`).
#' @param target_email Character scalar. Email address of the user to add.
#' @param admin_uid Integer scalar. Canonical user ID of the administrator.
#' @param conn_name Character scalar. Database configuration alias passed to
#'   [sql_manager()]. Defaults to `"dit"`.
#'
#' @return A `list` with `ok` (logical scalar) and `error` (character scalar or `NULL`).
#'
#' @family wn database functions
#' @seealso [db_wn_remove_watcher()], [db_wn_bulk_add_la_watcher()],
#'   [db_wn_get_record_watchers()]
#'
#' @export
#' @examples
#' \dontrun{
#' db_wn_add_watcher_by_email(wn_id = 12L, target_email = "user@education.gov.uk", admin_uid = 42L)
#' }
db_wn_add_watcher_by_email <- function(
  wn_id,
  target_email,
  admin_uid,
  conn_name = "dit"
) {
  fn_name <- as.character(match.call()[[1]])
  log_event(paste("Starting", fn_name), debug = TRUE)
  on.exit(log_event(paste("Finished", fn_name)), add = TRUE)

  email_clean <- if (!missing(target_email) && !is.null(target_email)) {
    trimws(as.character(target_email))
  } else {
    ""
  }
  wn_int <- suppressWarnings(as.integer(wn_id))
  adm_int <- suppressWarnings(as.integer(admin_uid))

  if (
    !nzchar(email_clean) ||
      length(wn_int) != 1L ||
      is.na(wn_int) ||
      length(adm_int) != 1L ||
      is.na(adm_int)
  ) {
    log_event(paste0(fn_name, " failed: invalid parameters"), type = 2)
    return(list(ok = FALSE, error = "Invalid parameters"))
  }

  user_row <- tryCatch(
    db_users_get_by_email(email_clean),
    error = function(e) NULL
  )
  if (is.null(user_row) || nrow(user_row) == 0L) {
    return(list(
      ok = FALSE,
      error = paste0(
        "No registered portal user found for email: ",
        target_email
      )
    ))
  }

  target_uid <- as.integer(user_row$user_id[1])
  schema <- utils_resolve_schema("db_schema_01sr")

  tryCatch(
    {
      conn <- sql_manager(conn_name)
      on.exit(try(DBI::dbDisconnect(conn), silent = TRUE), add = TRUE)

      query <- glue::glue_sql(
        "
        INSERT INTO {`schema`}.[wn_record_follow] ([wn_id], [wn_follow_user_id], [created_by])
        SELECT {wn_int}, {target_uid}, {adm_int}
        WHERE NOT EXISTS (
          SELECT 1 FROM {`schema`}.[wn_record_follow]
          WHERE [wn_id] = {wn_int} AND [wn_follow_user_id] = {target_uid}
        );
        ",
        .con = conn
      )

      DBI::dbBegin(conn)
      tryCatch(
        {
          utils_db_execute(conn, query)
          DBI::dbCommit(conn)
          try(
            db_audit_insert(
              user_id = adm_int,
              action_type = "INSERT",
              target_table = "wn_record_follow",
              record_id = wn_int,
              action_summary = as.character(query),
              conn = conn
            ),
            silent = TRUE
          )
          list(ok = TRUE, error = NULL)
        },
        error = function(e) {
          try(DBI::dbRollback(conn), silent = TRUE)
          list(ok = FALSE, error = e$message)
        }
      )
    },
    error = function(e) {
      log_event(paste0(fn_name, " failed: ", e$message), type = 2)
      list(ok = FALSE, error = e$message)
    }
  )
}

#' Remove a user from a Warning Notice watchlist
#'
#' Deletes a row from `[wn_record_follow]` by `wn_follow_id` inside a
#' transaction and records an audit entry via [db_audit_insert()].
#'
#' @details
#' Deletes from `[wn_record_follow]` within `utils_resolve_schema("db_schema_01sr")`
#' and calls [db_audit_insert()].
#'
#' @section Side Effects:
#' \itemize{
#'   \item Deletes a row from `[wn_record_follow]` and logs to `[audit_logs]`
#'   \item Opens and closes a database connection via [sql_manager()]
#'   \item Writes debug start/completion entries and error logs via [log_event()]
#' }
#'
#' @param wn_follow_id Integer scalar. Primary key follow ID (`wn_follow_id`).
#' @param admin_uid Integer scalar. Canonical user ID of the administrator.
#' @param conn_name Character scalar. Database configuration alias passed to
#'   [sql_manager()]. Defaults to `"dit"`.
#'
#' @return A `list` with `ok` (logical scalar) and `error` (character scalar or `NULL`).
#'
#' @family wn database functions
#' @seealso [db_wn_add_watcher_by_email()], [db_wn_get_record_watchers()]
#'
#' @export
#' @examples
#' \dontrun{
#' db_wn_remove_watcher(wn_follow_id = 10L, admin_uid = 42L)
#' }
db_wn_remove_watcher <- function(wn_follow_id, admin_uid, conn_name = "dit") {
  fn_name <- as.character(match.call()[[1]])
  log_event(paste("Starting", fn_name), debug = TRUE)
  on.exit(log_event(paste("Finished", fn_name)), add = TRUE)

  fid <- suppressWarnings(as.integer(wn_follow_id))
  adm_int <- suppressWarnings(as.integer(admin_uid))
  if (
    length(fid) != 1L || is.na(fid) || length(adm_int) != 1L || is.na(adm_int)
  ) {
    log_event(
      paste0(fn_name, " failed: invalid wn_follow_id or admin_uid"),
      type = 2
    )
    return(list(ok = FALSE, error = "Invalid wn_follow_id or admin_uid"))
  }

  schema <- utils_resolve_schema("db_schema_01sr")

  tryCatch(
    {
      conn <- sql_manager(conn_name)
      on.exit(try(DBI::dbDisconnect(conn), silent = TRUE), add = TRUE)

      query <- glue::glue_sql(
        "
        DELETE FROM {`schema`}.[wn_record_follow]
        WHERE [wn_follow_id] = {fid};
        ",
        .con = conn
      )

      DBI::dbBegin(conn)
      tryCatch(
        {
          utils_db_execute(conn, query)
          DBI::dbCommit(conn)
          try(
            db_audit_insert(
              user_id = adm_int,
              action_type = "DELETE",
              target_table = "wn_record_follow",
              record_id = fid,
              action_summary = as.character(query),
              conn = conn
            ),
            silent = TRUE
          )
          list(ok = TRUE, error = NULL)
        },
        error = function(e) {
          try(DBI::dbRollback(conn), silent = TRUE)
          list(ok = FALSE, error = e$message)
        }
      )
    },
    error = function(e) {
      log_event(paste0(fn_name, " failed: ", e$message), type = 2)
      list(ok = FALSE, error = e$message)
    }
  )
}

#' Bulk-add a user to all Warning Notices in a Local Authority
#'
#' Looks up `target_email` via [db_users_get_by_email()] and inserts
#' duplicate-safe follow rows into `[wn_record_follow]` across `wn_ids` inside a
#' transaction.
#'
#' @details
#' Targets `[wn_record_follow]` within `utils_resolve_schema("db_schema_01sr")`
#' and logs executed SQL via [db_audit_insert()].
#'
#' @section Side Effects:
#' \itemize{
#'   \item Inserts rows into `[wn_record_follow]` and logs to `[audit_logs]`
#'   \item Opens and closes a database connection via [sql_manager()]
#'   \item Writes debug start/completion entries and error logs via [log_event()]
#' }
#'
#' @param wn_ids Integer vector of `wn_id` values in the target Local Authority.
#' @param target_email Character scalar. Email address of the user to add.
#' @param la_name Character scalar. Local authority name for logging context.
#' @param admin_uid Integer scalar. Canonical user ID of the administrator.
#' @param conn_name Character scalar. Database configuration alias passed to
#'   [sql_manager()]. Defaults to `"dit"`.
#'
#' @return A `list` with `ok` (logical scalar), `added_count` (integer scalar),
#'   and `error` (character scalar or `NULL`).
#'
#' @family wn database functions
#' @seealso [db_wn_add_watcher_by_email()], [db_wn_remove_watcher()]
#'
#' @export
#' @examples
#' \dontrun{
#' db_wn_bulk_add_la_watcher(c(1L, 2L), "user@education.gov.uk", "Bolton", 42L)
#' }
db_wn_bulk_add_la_watcher <- function(
  wn_ids,
  target_email,
  la_name,
  admin_uid,
  conn_name = "dit"
) {
  fn_name <- as.character(match.call()[[1]])
  log_event(paste("Starting", fn_name), debug = TRUE)
  on.exit(log_event(paste("Finished", fn_name)), add = TRUE)

  email_clean <- if (!missing(target_email) && !is.null(target_email)) {
    trimws(as.character(target_email))
  } else {
    ""
  }
  adm_int <- suppressWarnings(as.integer(admin_uid))
  if (!nzchar(email_clean) || length(adm_int) != 1L || is.na(adm_int)) {
    log_event(
      paste0(fn_name, " failed: invalid target_email or admin_uid"),
      type = 2
    )
    return(list(
      ok = FALSE,
      added_count = 0L,
      error = "Invalid target_email or admin_uid"
    ))
  }

  user_row <- tryCatch(
    db_users_get_by_email(email_clean),
    error = function(e) NULL
  )
  if (is.null(user_row) || nrow(user_row) == 0L) {
    return(list(
      ok = FALSE,
      added_count = 0L,
      error = paste0(
        "No registered portal user found for email: ",
        target_email
      )
    ))
  }

  target_uid <- as.integer(user_row$user_id[1])
  clean_ids <- unique(as.integer(wn_ids[
    !is.na(suppressWarnings(as.integer(wn_ids)))
  ]))
  schema <- utils_resolve_schema("db_schema_01sr")

  tryCatch(
    {
      conn <- sql_manager(conn_name)
      on.exit(try(DBI::dbDisconnect(conn), silent = TRUE), add = TRUE)

      DBI::dbBegin(conn)
      tryCatch(
        {
          added <- 0L
          executed_sql <- character(0)

          for (wid in clean_ids) {
            query <- glue::glue_sql(
              "
              INSERT INTO {`schema`}.[wn_record_follow] ([wn_id], [wn_follow_user_id], [created_by])
              SELECT {wid}, {target_uid}, {adm_int}
              WHERE NOT EXISTS (
                SELECT 1 FROM {`schema`}.[wn_record_follow]
                WHERE [wn_id] = {wid} AND [wn_follow_user_id] = {target_uid}
              );
              ",
              .con = conn
            )
            rows_aff <- utils_db_execute(conn, query)
            if (!is.null(rows_aff) && rows_aff > 0L) {
              added <- added + as.integer(rows_aff)
              executed_sql <- c(executed_sql, as.character(query))
            }
          }

          DBI::dbCommit(conn)

          if (length(executed_sql) > 0L) {
            try(
              db_audit_insert(
                user_id = adm_int,
                action_type = "INSERT",
                target_table = "wn_record_follow",
                record_id = if (!missing(la_name) && !is.null(la_name)) {
                  as.character(la_name)
                } else {
                  NULL
                },
                action_summary = paste(executed_sql, collapse = "\n"),
                conn = conn
              ),
              silent = TRUE
            )
          }

          list(ok = TRUE, added_count = added, error = NULL)
        },
        error = function(e) {
          try(DBI::dbRollback(conn), silent = TRUE)
          list(ok = FALSE, added_count = 0L, error = e$message)
        }
      )
    },
    error = function(e) {
      log_event(paste0(fn_name, " failed: ", e$message), type = 2)
      list(ok = FALSE, added_count = 0L, error = e$message)
    }
  )
}
