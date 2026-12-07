# ==============================================================================
# File: R/db-ru-hubs.R
# Purpose: Database query and mutation functions for RISE U Hubs, Support & Leads
#
# Functions:
#   - db_ru_hubs_get_all()                         : Fetch all hub master records
#   - db_ru_hubs_get_filtered()                    : Fetch hub records filtered by hub_id
#   - db_ru_hubs_insert()                          : Insert a new primary hub record
#   - db_ru_hubs_update()                          : Update an existing hub record
#   - db_ru_hubs_get_summary()                     : Fetch aggregated hub performance summary
#   - db_ru_hubs_get_support_types()               : Fetch support framework provisioning types
#   - db_ru_hubs_insert_support_type()             : Insert a new support type
#   - db_ru_hubs_update_support_type()           : Update an existing support type
#   - db_ru_hubs_get_actions()                     : Fetch hub action catalog definitions
#   - db_ru_hubs_insert_action()                   : Insert a hub action catalog definition
#   - db_ru_hubs_update_action()                   : Update a hub action catalog definition
#   - db_ru_hubs_insert_blueprint_field()          : Insert a hub blueprint input field rule
#   - db_ru_hubs_get_support_records()             : Fetch polymorphic support records with lookups
#   - db_ru_hubs_insert_support_record()           : Insert a new polymorphic support record
#   - db_ru_hubs_update_support_record()           : Update an existing polymorphic support record
#   - db_ru_hubs_get_engaged_entity_ids()          : Fetch distinct engaged entity IDs by type
#   - db_ru_hubs_get_lead_schools()                : Fetch lead school records
#   - db_ru_hubs_get_lead_schools_with_metrics()   : Fetch hub lead schools with caseload counts
#   - db_ru_hubs_get_lead_schools_with_hub()       : Fetch lead schools joined with hub names
#   - db_ru_hubs_insert_lead_school()              : Insert a new lead school record
#   - db_ru_hubs_update_lead_school()              : Update an existing lead school record
#   - db_ru_hubs_deactivate_lead_school()          : Soft-delete / deactivate a lead school
#   - db_ru_hubs_delete_lead_school()              : Hard-delete a lead school record
#   - db_ru_hubs_get_lead_allocations()            : Fetch lead allocation records
#   - db_ru_hubs_get_lead_allocations_with_school() : Fetch lead allocations joined with lead school
#   - db_ru_hubs_get_lead_allocations_with_targets() : Fetch lead allocations joined with hub/support metadata
#   - db_ru_hubs_get_event_lead_providers()        : Fetch lead providers allocated to an event type
#   - db_ru_hubs_insert_lead_allocation()          : Insert a new lead allocation record
#   - db_ru_hubs_update_lead_allocation()          : Update an existing lead allocation record
#   - db_ru_hubs_deactivate_lead_allocation()      : Soft-delete / deactivate a lead allocation
#   - db_ru_hubs_delete_lead_allocation()          : Hard-delete a lead allocation record
#
# Dependencies: DBI, glue, tibble, shiny, internal
# ==============================================================================

# --- Hub Master Catalog -------------------------------------------------------

#' Fetch all RISE U hub master records
#'
#' Retrieves all hub records from `[ruh_hubs]`, ordered alphabetically by
#' hub name.
#'
#' @details
#' Queries `[ruh_hubs]` within the schema resolved by
#' `utils_resolve_schema("db_schema_01r")`.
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
#'   of hub records, or `NULL` if a database connection or query error occurs:
#'   \describe{
#'     \item{`ruhb_id`}{Integer. Primary key hub identifier.}
#'     \item{`ruhb_name`}{Character. Hub name.}
#'     \item{`created_date`}{POSIXct. Timestamp when created.}
#'     \item{`created_by`}{Character or integer. Creator identifier.}
#'     \item{`modified_date`}{POSIXct. Timestamp when last updated.}
#'     \item{`modified_by`}{Character or integer. Modifier identifier.}
#'   }
#'
#' @family ru_hubs database functions
#' @seealso [db_ru_hubs_get_filtered()], [db_ru_hubs_insert()],
#'   [db_ru_hubs_update()], [sql_manager()]
#'
#' @export
#' @examples
#' \dontrun{
#' hubs <- db_ru_hubs_get_all()
#' }
db_ru_hubs_get_all <- function(conn_name = "dit") {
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
          [ruhb_id],
          [ruhb_name],
          [created_date],
          [created_by],
          [modified_date],
          [modified_by]
        FROM {`schema`}.[ruh_hubs]
        ORDER BY [ruhb_name] ASC;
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

#' Fetch filtered RISE U hub master records
#'
#' Retrieves hub records from `[ruh_hubs]`, optionally filtered to a specific
#' `hub_id`.
#'
#' @details
#' Queries `[ruh_hubs]` within `utils_resolve_schema("db_schema_01r")`,
#' ordered alphabetically by `ruhb_name`.
#'
#' @section Side Effects:
#' \itemize{
#'   \item Opens and closes a database connection via [sql_manager()]
#'   \item Writes debug start/completion entries and error logs via [log_event()]
#' }
#'
#' @param hub_id Optional integer scalar. Filters to a specific `ruhb_id`.
#' @param conn_name Character scalar. Database configuration alias passed to
#'   [sql_manager()]. Defaults to `"dit"`.
#'
#' @return A `data.frame` (or `tibble`, depending on [utils_db_get_query()])
#'   of hub records, or `NULL` on invalid input or database error:
#'   \describe{
#'     \item{`ruhb_id`}{Integer. Primary key hub identifier.}
#'     \item{`ruhb_name`}{Character. Hub name.}
#'     \item{`created_date`}{POSIXct. Timestamp when created.}
#'     \item{`created_by`}{Character or integer. Creator identifier.}
#'     \item{`modified_date`}{POSIXct. Timestamp when last updated.}
#'     \item{`modified_by`}{Character or integer. Modifier identifier.}
#'   }
#'
#' @family ru_hubs database functions
#' @seealso [db_ru_hubs_get_all()], [db_ru_hubs_insert()], [db_ru_hubs_update()]
#'
#' @export
#' @examples
#' \dontrun{
#' hub_1 <- db_ru_hubs_get_filtered(hub_id = 1L)
#' }
db_ru_hubs_get_filtered <- function(hub_id = NULL, conn_name = "dit") {
  fn_name <- as.character(match.call()[[1]])
  log_event(paste("Starting", fn_name), debug = TRUE)
  on.exit(log_event(paste("Finished", fn_name)), add = TRUE)

  hid <- NULL
  if (!is.null(hub_id)) {
    hid <- suppressWarnings(as.integer(hub_id))
    if (length(hid) != 1L || is.na(hid)) {
      log_event(paste0(fn_name, " failed: invalid hub_id"), type = 2)
      return(NULL)
    }
  }

  schema <- utils_resolve_schema("db_schema_01r")

  tryCatch(
    {
      conn <- sql_manager(conn_name)
      on.exit(try(DBI::dbDisconnect(conn), silent = TRUE), add = TRUE)

      hub_filter <- if (!is.null(hid)) {
        glue::glue_sql("WHERE [ruhb_id] = {hid}", .con = conn)
      } else {
        DBI::SQL("")
      }

      query <- glue::glue_sql(
        "
        SELECT
          [ruhb_id],
          [ruhb_name],
          [created_date],
          [created_by],
          [modified_date],
          [modified_by]
        FROM {`schema`}.[ruh_hubs]
        {hub_filter}
        ORDER BY [ruhb_name] ASC;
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

#' Add a primary hub container profile record
#'
#' Inserts a new hub row into `[ruh_hubs]` with `created_date = SYSUTCDATETIME()`
#' and returns the generated `ruhb_id`.
#'
#' @details
#' Inserts into `[ruh_hubs]` within `utils_resolve_schema("db_schema_01r")`.
#'
#' @section Side Effects:
#' \itemize{
#'   \item Inserts a row into `[ruh_hubs]`
#'   \item Opens and closes a database connection via [sql_manager()]
#'   \item Writes debug start/completion entries and error logs via [log_event()]
#' }
#'
#' @param hub_name Character scalar. Name of the hub.
#' @param user_id Character or integer scalar. Creator identifier (`created_by`).
#' @param conn_name Character scalar. Database configuration alias passed to
#'   [sql_manager()]. Defaults to `"dit"`.
#'
#' @return Integer scalar `ruhb_id` of the newly created hub, or `NULL` on error.
#'
#' @family ru_hubs database functions
#' @seealso [db_ru_hubs_get_all()], [db_ru_hubs_update()]
#'
#' @export
#' @examples
#' \dontrun{
#' new_hub_id <- db_ru_hubs_insert(hub_name = "North West Hub", user_id = "bsmith7")
#' }
db_ru_hubs_insert <- function(hub_name, user_id, conn_name = "dit") {
  fn_name <- as.character(match.call()[[1]])
  log_event(paste("Starting", fn_name), debug = TRUE)
  on.exit(log_event(paste("Finished", fn_name)), add = TRUE)

  hname <- if (!missing(hub_name) && !is.null(hub_name)) {
    as.character(hub_name)
  } else {
    NA_character_
  }
  uid_val <- if (!missing(user_id) && !is.null(user_id)) {
    as.character(user_id)
  } else {
    NA_character_
  }

  if (
    length(hname) != 1L ||
      is.na(hname) ||
      !nzchar(trimws(hname)) ||
      length(uid_val) != 1L ||
      is.na(uid_val) ||
      !nzchar(trimws(uid_val))
  ) {
    log_event(paste0(fn_name, " failed: invalid required parameters"), type = 2)
    return(NULL)
  }

  schema <- utils_resolve_schema("db_schema_01r")

  tryCatch(
    {
      conn <- sql_manager(conn_name)
      on.exit(try(DBI::dbDisconnect(conn), silent = TRUE), add = TRUE)

      query <- glue::glue_sql(
        "
        INSERT INTO {`schema`}.[ruh_hubs] (
          [ruhb_name],
          [created_by],
          [created_date]
        )
        OUTPUT INSERTED.[ruhb_id]
        VALUES ({hname}, {uid_val}, SYSUTCDATETIME());
        ",
        .con = conn
      )

      res <- utils_db_get_query(conn, query)
      if (is.null(res) || nrow(res) == 0L) {
        return(NULL)
      }
      as.integer(res$ruhb_id[[1]])
    },
    error = function(e) {
      log_event(paste0(fn_name, " failed: ", e$message), type = 2)
      NULL
    }
  )
}

#' Update an existing hub container name attribute
#'
#' Updates `[ruhb_name]`, `[modified_date]`, and `[modified_by]` for a given
#' `ruhb_id` in `[ruh_hubs]`.
#'
#' @details
#' Updates `[ruh_hubs]` within `utils_resolve_schema("db_schema_01r")`.
#'
#' @section Side Effects:
#' \itemize{
#'   \item Updates a row in `[ruh_hubs]`
#'   \item Opens and closes a database connection via [sql_manager()]
#'   \item Writes debug start/completion entries and error logs via [log_event()]
#' }
#'
#' @param hub_id Integer scalar. Primary key hub ID (`ruhb_id`).
#' @param hub_name Character scalar. Updated hub name.
#' @param user_id Character or integer scalar. Modifier identifier (`modified_by`).
#' @param conn_name Character scalar. Database configuration alias passed to
#'   [sql_manager()]. Defaults to `"dit"`.
#'
#' @return Integer scalar number of affected rows (`0L` on validation failure or error).
#'
#' @family ru_hubs database functions
#' @seealso [db_ru_hubs_get_all()], [db_ru_hubs_insert()]
#'
#' @export
#' @examples
#' \dontrun{
#' db_ru_hubs_update(hub_id = 1L, hub_name = "North West Hub", user_id = "bsmith7")
#' }
db_ru_hubs_update <- function(hub_id, hub_name, user_id, conn_name = "dit") {
  fn_name <- as.character(match.call()[[1]])
  log_event(paste("Starting", fn_name), debug = TRUE)
  on.exit(log_event(paste("Finished", fn_name)), add = TRUE)

  hid <- suppressWarnings(as.integer(hub_id))
  hname <- if (!missing(hub_name) && !is.null(hub_name)) {
    as.character(hub_name)
  } else {
    NA_character_
  }
  uid_val <- if (!missing(user_id) && !is.null(user_id)) {
    as.character(user_id)
  } else {
    NA_character_
  }

  if (
    length(hid) != 1L ||
      is.na(hid) ||
      length(hname) != 1L ||
      is.na(hname) ||
      !nzchar(trimws(hname)) ||
      length(uid_val) != 1L ||
      is.na(uid_val) ||
      !nzchar(trimws(uid_val))
  ) {
    log_event(paste0(fn_name, " failed: invalid required parameters"), type = 2)
    return(0L)
  }

  schema <- utils_resolve_schema("db_schema_01r")

  tryCatch(
    {
      conn <- sql_manager(conn_name)
      on.exit(try(DBI::dbDisconnect(conn), silent = TRUE), add = TRUE)

      query <- glue::glue_sql(
        "
        UPDATE {`schema`}.[ruh_hubs]
        SET [ruhb_name]     = {hname},
            [modified_date] = SYSUTCDATETIME(),
            [modified_by]   = {uid_val}
        WHERE [ruhb_id]     = {hid};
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

#' Retrieve hub performance summary metrics
#'
#' Returns aggregated counts mapping active support allocations, lead centres,
#' and support categories across each hub in `[ruh_hubs]`.
#'
#' @details
#' Left-joins `[ruh_hubs]` to `[ruh_support_records]`, `[ru_lead_schools]`, and
#' `[ruh_support_types]` within `utils_resolve_schema("db_schema_01r")`.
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
#'   of hub summary metrics, or `NULL` on database error:
#'   \describe{
#'     \item{`id`}{Integer. Hub identifier (`ruhb_id`).}
#'     \item{`hub_name`}{Character. Hub name (`ruhb_name`).}
#'     \item{`active_schools_tracked`}{Integer. Distinct active followed/supported schools.}
#'     \item{`active_trusts_tracked`}{Integer. Distinct active trusts.}
#'     \item{`active_las_tracked`}{Integer. Distinct active local authorities.}
#'     \item{`active_lead_centers`}{Integer. Active lead school/centre records.}
#'     \item{`total_active_categories`}{Integer. Distinct support categories.}
#'   }
#'
#' @family ru_hubs database functions
#' @seealso [db_ru_hubs_get_all()], [db_ru_hubs_get_support_records()]
#'
#' @export
#' @examples
#' \dontrun{
#' summary_df <- db_ru_hubs_get_summary()
#' }
db_ru_hubs_get_summary <- function(conn_name = "dit") {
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
          h.[ruhb_id] AS [id],
          h.[ruhb_name] AS [hub_name],
          COUNT(DISTINCT CASE WHEN sr.[ruhsr_active] = 1 AND sr.[ruhsr_entity_type] = 'School' THEN sr.[ruhsr_entity_id] END) AS [active_schools_tracked],
          COUNT(DISTINCT CASE WHEN sr.[ruhsr_active] = 1 AND sr.[ruhsr_entity_type] = 'Trust' THEN sr.[ruhsr_entity_id] END) AS [active_trusts_tracked],
          COUNT(DISTINCT CASE WHEN sr.[ruhsr_active] = 1 AND sr.[ruhsr_entity_type] = 'LA' THEN sr.[ruhsr_entity_id] END) AS [active_las_tracked],
          COUNT(DISTINCT CASE WHEN ls.[ruhl_active] = 1 THEN ls.[ruhl_id] END) AS [active_lead_centers],
          COUNT(DISTINCT st.[ruht_id]) AS [total_active_categories]
        FROM {`schema`}.[ruh_hubs] h
        LEFT JOIN {`schema`}.[ruh_support_records] sr
          ON h.[ruhb_id] = sr.[ruhb_id]
        LEFT JOIN {`schema`}.[ru_lead_schools] ls
          ON h.[ruhb_id] = ls.[ruhb_id]
        LEFT JOIN {`schema`}.[ruh_support_types] st
          ON h.[ruhb_id] = st.[ruhb_id]
        GROUP BY h.[ruhb_id], h.[ruhb_name]
        ORDER BY h.[ruhb_name] ASC;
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

# --- Support Types, Actions & Blueprints --------------------------------------

#' Retrieve active support framework provisioning types
#'
#' Fetches support type rows from `[ruh_support_types]`, optionally filtered to
#' global (`0`) and hub-specific records.
#'
#' @details
#' Queries `[ruh_support_types]` within `utils_resolve_schema("db_schema_01r")`.
#'
#' @section Side Effects:
#' \itemize{
#'   \item Opens and closes a database connection via [sql_manager()]
#'   \item Writes debug start/completion entries and error logs via [log_event()]
#' }
#'
#' @param hub_id Optional integer scalar. Filters to `ruhb_id` in `(0, hub_id)`.
#' @param conn_name Character scalar. Database configuration alias passed to
#'   [sql_manager()]. Defaults to `"dit"`.
#'
#' @return A `data.frame` (or `tibble`, depending on [utils_db_get_query()])
#'   of support types, or `NULL` on invalid input or database error:
#'   \describe{
#'     \item{`ruht_id`}{Integer. Primary key support type ID.}
#'     \item{`ruhb_id`}{Integer. Parent hub ID (`0` for global).}
#'     \item{`ruht_name`}{Character. Support type name.}
#'     \item{`ruht_description`}{Character. Support type description.}
#'     \item{`created_date`}{POSIXct. Timestamp when created.}
#'     \item{`created_by`}{Character or integer. Creator identifier.}
#'     \item{`modified_date`}{POSIXct. Timestamp when last updated.}
#'     \item{`modified_by`}{Character or integer. Modifier identifier.}
#'   }
#'
#' @family ru_hubs database functions
#' @seealso [db_ru_hubs_insert_support_type()], [db_ru_hubs_update_support_type()]
#'
#' @export
#' @examples
#' \dontrun{
#' stypes <- db_ru_hubs_get_support_types(hub_id = 1L)
#' }
db_ru_hubs_get_support_types <- function(hub_id = NULL, conn_name = "dit") {
  fn_name <- as.character(match.call()[[1]])
  log_event(paste("Starting", fn_name), debug = TRUE)
  on.exit(log_event(paste("Finished", fn_name)), add = TRUE)

  hid <- NULL
  if (!is.null(hub_id)) {
    hid <- suppressWarnings(as.integer(hub_id))
    if (length(hid) != 1L || is.na(hid)) {
      log_event(paste0(fn_name, " failed: invalid hub_id"), type = 2)
      return(NULL)
    }
  }

  schema <- utils_resolve_schema("db_schema_01r")

  tryCatch(
    {
      conn <- sql_manager(conn_name)
      on.exit(try(DBI::dbDisconnect(conn), silent = TRUE), add = TRUE)

      where_clause <- if (!is.null(hid)) {
        glue::glue_sql("WHERE [ruhb_id] IN (0, {hid})", .con = conn)
      } else {
        DBI::SQL("")
      }

      query <- glue::glue_sql(
        "
        SELECT
          [ruht_id],
          [ruhb_id],
          [ruht_name],
          [ruht_description],
          [created_date],
          [created_by],
          [modified_date],
          [modified_by]
        FROM {`schema`}.[ruh_support_types]
        {where_clause}
        ORDER BY [ruhb_id] ASC, [ruht_name] ASC;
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

#' Add a new support framework tracking track
#'
#' Inserts a row into `[ruh_support_types]` and returns the generated `ruht_id`.
#'
#' @details
#' Inserts into `[ruh_support_types]` within `utils_resolve_schema("db_schema_01r")`.
#'
#' @section Side Effects:
#' \itemize{
#'   \item Inserts a row into `[ruh_support_types]`
#'   \item Opens and closes a database connection via [sql_manager()]
#'   \item Writes debug start/completion entries and error logs via [log_event()]
#' }
#'
#' @param hub_id Integer scalar. Parent hub ID (`0` for global).
#' @param name Character scalar. Support type name.
#' @param description Optional character scalar. Description. Defaults to `NULL`.
#' @param user_id Character or integer scalar. Creator identifier (`created_by`).
#' @param conn_name Character scalar. Database configuration alias passed to
#'   [sql_manager()]. Defaults to `"dit"`.
#'
#' @return Integer scalar `ruht_id` of the created record, or `NULL` on error.
#'
#' @family ru_hubs database functions
#' @seealso [db_ru_hubs_get_support_types()], [db_ru_hubs_update_support_type()]
#'
#' @export
#' @examples
#' \dontrun{
#' db_ru_hubs_insert_support_type(hub_id = 0L, name = "Coaching", user_id = "bsmith7")
#' }
db_ru_hubs_insert_support_type <- function(
  hub_id,
  name,
  description = NULL,
  user_id,
  conn_name = "dit"
) {
  fn_name <- as.character(match.call()[[1]])
  log_event(paste("Starting", fn_name), debug = TRUE)
  on.exit(log_event(paste("Finished", fn_name)), add = TRUE)

  hid <- suppressWarnings(as.integer(hub_id))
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
    length(hid) != 1L ||
      is.na(hid) ||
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
        INSERT INTO {`schema`}.[ruh_support_types] (
          [ruhb_id],
          [ruht_name],
          [ruht_description],
          [created_date],
          [created_by]
        )
        OUTPUT INSERTED.[ruht_id]
        VALUES ({hid}, {nm}, {desc_val}, SYSUTCDATETIME(), {uid_val});
        ",
        .con = conn
      )

      res <- utils_db_get_query(conn, query)
      if (is.null(res) || nrow(res) == 0L) {
        return(NULL)
      }
      as.integer(res$ruht_id[[1]])
    },
    error = function(e) {
      log_event(paste0(fn_name, " failed: ", e$message), type = 2)
      NULL
    }
  )
}

#' Update an existing support track configuration blueprint
#'
#' Updates `[ruht_name]`, `[ruht_description]`, `[modified_date]`, and
#' `[modified_by]` for a given `ruht_id` in `[ruh_support_types]`.
#'
#' @details
#' Updates `[ruh_support_types]` within `utils_resolve_schema("db_schema_01r")`.
#'
#' @section Side Effects:
#' \itemize{
#'   \item Updates a row in `[ruh_support_types]`
#'   \item Opens and closes a database connection via [sql_manager()]
#'   \item Writes debug start/completion entries and error logs via [log_event()]
#' }
#'
#' @param ruht_id Integer scalar. Primary key support type ID (`ruht_id`).
#' @param name Character scalar. Updated support type name.
#' @param description Optional character scalar. Updated description. Defaults to `NULL`.
#' @param user_id Character or integer scalar. Modifier identifier (`modified_by`).
#' @param conn_name Character scalar. Database configuration alias passed to
#'   [sql_manager()]. Defaults to `"dit"`.
#'
#' @return Integer scalar number of affected rows (`0L` on validation failure or error).
#'
#' @family ru_hubs database functions
#' @seealso [db_ru_hubs_get_support_types()], [db_ru_hubs_insert_support_type()]
#'
#' @export
#' @examples
#' \dontrun{
#' db_ru_hubs_update_support_type(ruht_id = 1L, name = "Coaching", user_id = "bsmith7")
#' }
db_ru_hubs_update_support_type <- function(
  ruht_id,
  name,
  description = NULL,
  user_id,
  conn_name = "dit"
) {
  fn_name <- as.character(match.call()[[1]])
  log_event(paste("Starting", fn_name), debug = TRUE)
  on.exit(log_event(paste("Finished", fn_name)), add = TRUE)

  tid <- suppressWarnings(as.integer(ruht_id))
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
    length(tid) != 1L ||
      is.na(tid) ||
      length(nm) != 1L ||
      is.na(nm) ||
      !nzchar(trimws(nm)) ||
      length(uid_val) != 1L ||
      is.na(uid_val) ||
      !nzchar(trimws(uid_val))
  ) {
    log_event(paste0(fn_name, " failed: invalid required parameters"), type = 2)
    return(0L)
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
        UPDATE {`schema`}.[ruh_support_types]
        SET [ruht_name]        = {nm},
            [ruht_description] = {desc_val},
            [modified_date]    = SYSUTCDATETIME(),
            [modified_by]      = {uid_val}
        WHERE [ruht_id]        = {tid};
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

#' Retrieve hub action configuration catalog definitions
#'
#' Fetches action catalog items from `[ruh_actions]` joined with `[ruh_hubs]`
#' and `[ruh_support_types]`.
#'
#' @details
#' Queries `[ruh_actions]`, `[ruh_hubs]`, and `[ruh_support_types]` within
#' `utils_resolve_schema("db_schema_01r")`.
#'
#' @section Side Effects:
#' \itemize{
#'   \item Opens and closes a database connection via [sql_manager()]
#'   \item Writes debug start/completion entries and error logs via [log_event()]
#' }
#'
#' @param ruha_id Optional integer scalar. Filters to a specific `ruha_id`.
#' @param conn_name Character scalar. Database configuration alias passed to
#'   [sql_manager()]. Defaults to `"dit"`.
#'
#' @return A `data.frame` (or `tibble`, depending on [utils_db_get_query()])
#'   of hub action definitions, or `NULL` on invalid input or database error:
#'   \describe{
#'     \item{`ruha_id`}{Integer. Primary key action ID.}
#'     \item{`ruhb_id`}{Integer. Hub ID.}
#'     \item{`ruht_id`}{Integer. Support type ID.}
#'     \item{`hub_name`}{Character. Hub name or `"Global Framework Scope"`.}
#'     \item{`support_type_name`}{Character. Support type name or `"Unassigned / General"`.}
#'     \item{`ruha_name`}{Character. Action name.}
#'     \item{`ruha_description`}{Character. Action description.}
#'   }
#'
#' @family ru_hubs database functions
#' @seealso [db_ru_hubs_insert_action()], [db_ru_hubs_update_action()]
#'
#' @export
#' @examples
#' \dontrun{
#' actions <- db_ru_hubs_get_actions()
#' }
db_ru_hubs_get_actions <- function(ruha_id = NULL, conn_name = "dit") {
  fn_name <- as.character(match.call()[[1]])
  log_event(paste("Starting", fn_name), debug = TRUE)
  on.exit(log_event(paste("Finished", fn_name)), add = TRUE)

  aid <- NULL
  if (!is.null(ruha_id)) {
    aid <- suppressWarnings(as.integer(ruha_id))
    if (length(aid) != 1L || is.na(aid)) {
      log_event(paste0(fn_name, " failed: invalid ruha_id"), type = 2)
      return(NULL)
    }
  }

  schema <- utils_resolve_schema("db_schema_01r")

  tryCatch(
    {
      conn <- sql_manager(conn_name)
      on.exit(try(DBI::dbDisconnect(conn), silent = TRUE), add = TRUE)

      action_filter <- if (!is.null(aid)) {
        glue::glue_sql("WHERE a.[ruha_id] = {aid}", .con = conn)
      } else {
        DBI::SQL("")
      }

      query <- glue::glue_sql(
        "
        SELECT
          a.[ruha_id],
          a.[ruhb_id],
          a.[ruht_id],
          ISNULL(h.[ruhb_name], 'Global Framework Scope') AS [hub_name],
          ISNULL(t.[ruht_name], 'Unassigned / General') AS [support_type_name],
          a.[ruha_name],
          a.[ruha_description],
          a.[created_date],
          a.[created_by],
          a.[modified_date],
          a.[modified_by]
        FROM {`schema`}.[ruh_actions] a
        LEFT JOIN {`schema`}.[ruh_hubs] h ON a.[ruhb_id] = h.[ruhb_id]
        LEFT JOIN {`schema`}.[ruh_support_types] t ON a.[ruht_id] = t.[ruht_id]
        {action_filter};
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

#' Add a pre-configured hub action definition
#'
#' Inserts a row into `[ruh_actions]` and returns the generated `ruha_id`.
#'
#' @details
#' Inserts into `[ruh_actions]` within `utils_resolve_schema("db_schema_01r")`.
#'
#' @section Side Effects:
#' \itemize{
#'   \item Inserts a row into `[ruh_actions]`
#'   \item Opens and closes a database connection via [sql_manager()]
#'   \item Writes debug start/completion entries and error logs via [log_event()]
#' }
#'
#' @param hub_id Integer scalar. Parent hub ID (`ruhb_id`).
#' @param ruht_id Integer scalar. Support type ID (`ruht_id`).
#' @param action_name Character scalar. Action name.
#' @param description Character scalar. Action description.
#' @param user_id Character or integer scalar. Creator identifier (`created_by`).
#' @param conn_name Character scalar. Database configuration alias passed to
#'   [sql_manager()]. Defaults to `"dit"`.
#'
#' @return Integer scalar `ruha_id` of the inserted action, or `NULL` on error.
#'
#' @family ru_hubs database functions
#' @seealso [db_ru_hubs_get_actions()], [db_ru_hubs_update_action()]
#'
#' @export
#' @examples
#' \dontrun{
#' db_ru_hubs_insert_action(1L, 2L, "Review", "Initial review", "bsmith7")
#' }
db_ru_hubs_insert_action <- function(
  hub_id,
  ruht_id,
  action_name,
  description,
  user_id,
  conn_name = "dit"
) {
  fn_name <- as.character(match.call()[[1]])
  log_event(paste("Starting", fn_name), debug = TRUE)
  on.exit(log_event(paste("Finished", fn_name)), add = TRUE)

  hid <- suppressWarnings(as.integer(hub_id))
  tid <- suppressWarnings(as.integer(ruht_id))
  aname <- if (!missing(action_name) && !is.null(action_name)) {
    as.character(action_name)
  } else {
    NA_character_
  }
  desc_val <- if (!missing(description) && !is.null(description)) {
    as.character(description)
  } else {
    NA_character_
  }
  uid_val <- if (!missing(user_id) && !is.null(user_id)) {
    as.character(user_id)
  } else {
    NA_character_
  }

  if (
    length(hid) != 1L ||
      is.na(hid) ||
      length(tid) != 1L ||
      is.na(tid) ||
      length(aname) != 1L ||
      is.na(aname) ||
      !nzchar(trimws(aname)) ||
      length(uid_val) != 1L ||
      is.na(uid_val) ||
      !nzchar(trimws(uid_val))
  ) {
    log_event(paste0(fn_name, " failed: invalid required parameters"), type = 2)
    return(NULL)
  }

  schema <- utils_resolve_schema("db_schema_01r")

  tryCatch(
    {
      conn <- sql_manager(conn_name)
      on.exit(try(DBI::dbDisconnect(conn), silent = TRUE), add = TRUE)

      query <- glue::glue_sql(
        "
        INSERT INTO {`schema`}.[ruh_actions] (
          [ruhb_id],
          [ruht_id],
          [ruha_name],
          [ruha_description],
          [created_date],
          [created_by]
        )
        OUTPUT INSERTED.[ruha_id]
        VALUES ({hid}, {tid}, {aname}, {desc_val}, SYSUTCDATETIME(), {uid_val});
        ",
        .con = conn
      )

      res <- utils_db_get_query(conn, query)
      if (is.null(res) || nrow(res) == 0L) {
        return(NULL)
      }
      as.integer(res$ruha_id[[1]])
    },
    error = function(e) {
      log_event(paste0(fn_name, " failed: ", e$message), type = 2)
      NULL
    }
  )
}

#' Update an existing hub action catalog item
#'
#' Updates `[ruhb_id]`, `[ruht_id]`, `[ruha_name]`, `[ruha_description]`,
#' `[modified_date]`, and `[modified_by]` for a given `ruha_id` in `[ruh_actions]`.
#'
#' @details
#' Updates `[ruh_actions]` within `utils_resolve_schema("db_schema_01r")`.
#'
#' @section Side Effects:
#' \itemize{
#'   \item Updates a row in `[ruh_actions]`
#'   \item Opens and closes a database connection via [sql_manager()]
#'   \item Writes debug start/completion entries and error logs via [log_event()]
#' }
#'
#' @param ruha_id Integer scalar. Primary key action ID (`ruha_id`).
#' @param hub_id Integer scalar. Parent hub ID (`ruhb_id`).
#' @param ruht_id Integer scalar. Support type ID (`ruht_id`).
#' @param action_name Character scalar. Updated action name.
#' @param description Character scalar. Updated action description.
#' @param user_id Character or integer scalar. Modifier identifier (`modified_by`).
#' @param conn_name Character scalar. Database configuration alias passed to
#'   [sql_manager()]. Defaults to `"dit"`.
#'
#' @return Integer scalar number of affected rows (`0L` on validation failure or error).
#'
#' @family ru_hubs database functions
#' @seealso [db_ru_hubs_get_actions()], [db_ru_hubs_insert_action()]
#'
#' @export
#' @examples
#' \dontrun{
#' db_ru_hubs_update_action(1L, 1L, 2L, "Review", "Updated review", "bsmith7")
#' }
db_ru_hubs_update_action <- function(
  ruha_id,
  hub_id,
  ruht_id,
  action_name,
  description,
  user_id,
  conn_name = "dit"
) {
  fn_name <- as.character(match.call()[[1]])
  log_event(paste("Starting", fn_name), debug = TRUE)
  on.exit(log_event(paste("Finished", fn_name)), add = TRUE)

  aid <- suppressWarnings(as.integer(ruha_id))
  hid <- suppressWarnings(as.integer(hub_id))
  tid <- suppressWarnings(as.integer(ruht_id))
  aname <- if (!missing(action_name) && !is.null(action_name)) {
    as.character(action_name)
  } else {
    NA_character_
  }
  desc_val <- if (!missing(description) && !is.null(description)) {
    as.character(description)
  } else {
    NA_character_
  }
  uid_val <- if (!missing(user_id) && !is.null(user_id)) {
    as.character(user_id)
  } else {
    NA_character_
  }

  if (
    length(aid) != 1L ||
      is.na(aid) ||
      length(hid) != 1L ||
      is.na(hid) ||
      length(tid) != 1L ||
      is.na(tid) ||
      length(aname) != 1L ||
      is.na(aname) ||
      !nzchar(trimws(aname)) ||
      length(uid_val) != 1L ||
      is.na(uid_val) ||
      !nzchar(trimws(uid_val))
  ) {
    log_event(paste0(fn_name, " failed: invalid required parameters"), type = 2)
    return(0L)
  }

  schema <- utils_resolve_schema("db_schema_01r")

  tryCatch(
    {
      conn <- sql_manager(conn_name)
      on.exit(try(DBI::dbDisconnect(conn), silent = TRUE), add = TRUE)

      query <- glue::glue_sql(
        "
        UPDATE {`schema`}.[ruh_actions]
        SET [ruhb_id]          = {hid},
            [ruht_id]          = {tid},
            [ruha_name]        = {aname},
            [ruha_description] = {desc_val},
            [modified_date]    = SYSUTCDATETIME(),
            [modified_by]      = {uid_val}
        WHERE [ruha_id]        = {aid};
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

#' Register a new hub blueprint input field configuration
#'
#' Validates `rule_type` against `"Character"`, `"Integer"`, `"Date"`, and
#' `"Boolean"`, then inserts a blueprint row into `[ruh_blueprint_fields]`.
#'
#' @details
#' Inserts into `[ruh_blueprint_fields]` within `utils_resolve_schema("db_schema_01r")`.
#'
#' @section Side Effects:
#' \itemize{
#'   \item Inserts a row into `[ruh_blueprint_fields]`
#'   \item Opens and closes a database connection via [sql_manager()]
#'   \item Writes debug start/completion entries and error logs via [log_event()]
#' }
#'
#' @param ruht_id Integer scalar. Support type ID (`ruht_id`).
#' @param ruhsc_id Integer scalar. Support sub-category ID (`ruhsc_id`).
#' @param field_name Character scalar. Blueprint field name.
#' @param description Character scalar. Blueprint field description.
#' @param rule_type Character scalar. Must be one of `"Character"`, `"Integer"`,
#'   `"Date"`, or `"Boolean"`.
#' @param is_required Integer or logical scalar. Required flag.
#' @param user_id Character or integer scalar. Creator identifier (`created_by`).
#' @param conn_name Character scalar. Database configuration alias passed to
#'   [sql_manager()]. Defaults to `"dit"`.
#'
#' @return Integer scalar number of affected rows (`0L` on validation failure or error).
#'
#' @family ru_hubs database functions
#' @export
#' @examples
#' \dontrun{
#' db_ru_hubs_insert_blueprint_field(
#'   ruht_id = 1L,
#'   ruhsc_id = 1L,
#'   field_name = "Start Date",
#'   description = "Provision start date",
#'   rule_type = "Date",
#'   is_required = 1L,
#'   user_id = "bsmith7"
#' )
#' }
db_ru_hubs_insert_blueprint_field <- function(
  ruht_id,
  ruhsc_id,
  field_name,
  description,
  rule_type,
  is_required,
  user_id,
  conn_name = "dit"
) {
  fn_name <- as.character(match.call()[[1]])
  log_event(paste("Starting", fn_name), debug = TRUE)
  on.exit(log_event(paste("Finished", fn_name)), add = TRUE)

  tid <- suppressWarnings(as.integer(ruht_id))
  scid <- suppressWarnings(as.integer(ruhsc_id))
  req_val <- suppressWarnings(as.integer(is_required))
  fname <- if (!missing(field_name) && !is.null(field_name)) {
    as.character(field_name)
  } else {
    NA_character_
  }
  desc_val <- if (!missing(description) && !is.null(description)) {
    trimws(as.character(description))
  } else {
    NA_character_
  }
  rtype <- if (!missing(rule_type) && !is.null(rule_type)) {
    as.character(rule_type)
  } else {
    NA_character_
  }
  uid_val <- if (!missing(user_id) && !is.null(user_id)) {
    as.character(user_id)
  } else {
    NA_character_
  }

  valid_types <- c("Character", "Integer", "Date", "Boolean")
  if (
    length(tid) != 1L ||
      is.na(tid) ||
      length(scid) != 1L ||
      is.na(scid) ||
      length(req_val) != 1L ||
      is.na(req_val) ||
      length(fname) != 1L ||
      is.na(fname) ||
      !nzchar(trimws(fname)) ||
      length(rtype) != 1L ||
      is.na(rtype) ||
      !rtype %in% valid_types ||
      length(uid_val) != 1L ||
      is.na(uid_val) ||
      !nzchar(trimws(uid_val))
  ) {
    log_event(
      paste0(fn_name, " failed: invalid required parameters or rule_type"),
      type = 2
    )
    return(0L)
  }

  schema <- utils_resolve_schema("db_schema_01r")

  tryCatch(
    {
      conn <- sql_manager(conn_name)
      on.exit(try(DBI::dbDisconnect(conn), silent = TRUE), add = TRUE)

      query <- glue::glue_sql(
        "
        INSERT INTO {`schema`}.[ruh_blueprint_fields] (
          [ruht_id],
          [ruhsc_id],
          [ruhbf_name],
          [ruhbf_description],
          [ruhbf_rule_type],
          [ruhbf_required],
          [created_by]
        )
        VALUES ({tid}, {scid}, {fname}, {desc_val}, {rtype}, {req_val}, {uid_val});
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

# --- Polymorphic Support Records ----------------------------------------------

#' Get support records with polymorphic lookups
#'
#' Retrieves rows from `[ruh_support_records]` joined with `[ruh_hubs]` and
#' `[ruh_support_types]`, optionally filtered by `ruhsr_id`, `hub_id`,
#' `entity_id`, and `entity_type`.
#'
#' @details
#' Queries `[ruh_support_records]`, `[ruh_hubs]`, and `[ruh_support_types]`
#' within `utils_resolve_schema("db_schema_01r")`.
#'
#' @section Side Effects:
#' \itemize{
#'   \item Opens and closes a database connection via [sql_manager()]
#'   \item Writes debug start/completion entries and error logs via [log_event()]
#' }
#'
#' @param ruhsr_id Optional integer scalar. Filters to a specific support record ID.
#' @param hub_id Optional integer scalar. Filters to a specific parent hub ID.
#' @param entity_id Optional character or integer scalar. Filters to target entity ID.
#' @param entity_type Optional character scalar. Filters to entity type (e.g., `"School"`, `"Trust"`).
#' @param conn_name Character scalar. Database configuration alias passed to
#'   [sql_manager()]. Defaults to `"dit"`.
#'
#' @return A `data.frame` (or `tibble`, depending on [utils_db_get_query()])
#'   of support records with hub and support type names, or `NULL` on error:
#'   \describe{
#'     \item{`ruhsr_id`}{Integer. Primary key support record ID.}
#'     \item{`ruhl_id`}{Integer. Oversight lead school ID.}
#'     \item{`ruhb_id`}{Integer. Parent hub ID.}
#'     \item{`ruht_id`}{Integer. Support type ID.}
#'     \item{`ruhsr_entity_type`}{Character. Target entity type.}
#'     \item{`ruhsr_entity_id`}{Character. Target entity identifier.}
#'     \item{`ruhsr_dateactive`}{Date. Start date.}
#'     \item{`ruhsr_dateended`}{Date. End date.}
#'     \item{`ruhsr_active`}{Integer or logical. Active flag.}
#'     \item{`ruhsr_comment`}{Character. Comment or notes.}
#'     \item{`ruhb_name`}{Character. Hub name.}
#'     \item{`support_type_name`}{Character. Support type name.}
#'   }
#'
#' @family ru_hubs database functions
#' @seealso [db_ru_hubs_insert_support_record()], [db_ru_hubs_update_support_record()],
#'   [db_ru_hubs_get_engaged_entity_ids()]
#'
#' @export
#' @examples
#' \dontrun{
#' recs <- db_ru_hubs_get_support_records(hub_id = 1L)
#' }
db_ru_hubs_get_support_records <- function(
  ruhsr_id = NULL,
  hub_id = NULL,
  entity_id = NULL,
  entity_type = NULL,
  conn_name = "dit"
) {
  fn_name <- as.character(match.call()[[1]])
  log_event(paste("Starting", fn_name), debug = TRUE)
  on.exit(log_event(paste("Finished", fn_name)), add = TRUE)

  srid <- NULL
  if (!is.null(ruhsr_id)) {
    srid <- suppressWarnings(as.integer(ruhsr_id))
    if (length(srid) != 1L || is.na(srid)) {
      log_event(paste0(fn_name, " failed: invalid ruhsr_id"), type = 2)
      return(NULL)
    }
  }

  hid <- NULL
  if (!is.null(hub_id)) {
    hid <- suppressWarnings(as.integer(hub_id))
    if (length(hid) != 1L || is.na(hid)) {
      log_event(paste0(fn_name, " failed: invalid hub_id"), type = 2)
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
      if (!is.null(srid)) {
        conditions <- c(
          conditions,
          glue::glue_sql("s.[ruhsr_id] = {srid}", .con = conn)
        )
      }
      if (!is.null(hid)) {
        conditions <- c(
          conditions,
          glue::glue_sql("s.[ruhb_id] = {hid}", .con = conn)
        )
      }
      if (!is.null(eid)) {
        conditions <- c(
          conditions,
          glue::glue_sql(
            "CAST(s.[ruhsr_entity_id] AS VARCHAR(50)) = {eid}",
            .con = conn
          )
        )
      }
      if (!is.null(etype)) {
        conditions <- c(
          conditions,
          glue::glue_sql("s.[ruhsr_entity_type] = {etype}", .con = conn)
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
          s.[ruhsr_id],
          s.[ruhl_id],
          s.[ruhb_id],
          s.[ruht_id],
          s.[ruhsr_entity_type],
          s.[ruhsr_entity_id],
          s.[ruhsr_dateactive],
          s.[ruhsr_dateended],
          s.[ruhsr_active],
          s.[ruhsr_comment],
          s.[created_date],
          s.[created_by],
          s.[modified_date],
          s.[modified_by],
          h.[ruhb_name],
          t.[ruht_name] AS [support_type_name]
        FROM {`schema`}.[ruh_support_records] s
        LEFT JOIN {`schema`}.[ruh_hubs] h
          ON s.[ruhb_id] = h.[ruhb_id]
        LEFT JOIN {`schema`}.[ruh_support_types] t
          ON s.[ruht_id] = t.[ruht_id]
        {where_clause};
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

#' Add a polymorphic support record link
#'
#' Inserts an active row into `[ruh_support_records]` and returns the generated
#' `ruhsr_id`.
#'
#' @details
#' Inserts into `[ruh_support_records]` within `utils_resolve_schema("db_schema_01r")`.
#'
#' @section Side Effects:
#' \itemize{
#'   \item Inserts a row into `[ruh_support_records]`
#'   \item Opens and closes a database connection via [sql_manager()]
#'   \item Writes debug start/completion entries and error logs via [log_event()]
#' }
#'
#' @param hub_id Integer scalar. Structural parent hub ID (`ruhb_id`).
#' @param ruht_id Integer scalar. Support type ID (`ruht_id`).
#' @param entity_id Integer or character scalar. Target entity identifier.
#' @param entity_type Character scalar. Entity category (`"School"`, `"Trust"`, `"LA"`, `"Diocese"`).
#' @param lead_school_id Optional integer scalar. Oversight lead school ID (`ruhl_id`). Defaults to `NULL`.
#' @param user_id Character or integer scalar. Creator identifier (`created_by`).
#' @param date_start Date or character (`"YYYY-MM-DD"`). Start date.
#' @param comment Optional character scalar. Notes or context. Defaults to `NULL`.
#' @param conn_name Character scalar. Database configuration alias passed to
#'   [sql_manager()]. Defaults to `"dit"`.
#'
#' @return Integer scalar `ruhsr_id` of the created support record, or `NULL` on error.
#'
#' @family ru_hubs database functions
#' @seealso [db_ru_hubs_get_support_records()], [db_ru_hubs_update_support_record()]
#'
#' @export
#' @examples
#' \dontrun{
#' db_ru_hubs_insert_support_record(
#'   hub_id = 1L,
#'   ruht_id = 2L,
#'   entity_id = 100001L,
#'   entity_type = "School",
#'   user_id = "bsmith7",
#'   date_start = Sys.Date()
#' )
#' }
db_ru_hubs_insert_support_record <- function(
  hub_id,
  ruht_id,
  entity_id,
  entity_type,
  lead_school_id = NULL,
  user_id,
  date_start,
  comment = NULL,
  conn_name = "dit"
) {
  fn_name <- as.character(match.call()[[1]])
  log_event(paste("Starting", fn_name), debug = TRUE)
  on.exit(log_event(paste("Finished", fn_name)), add = TRUE)

  hid <- suppressWarnings(as.integer(hub_id))
  tid <- suppressWarnings(as.integer(ruht_id))
  eid <- suppressWarnings(as.integer(entity_id))
  etype <- if (!missing(entity_type) && !is.null(entity_type)) {
    as.character(entity_type)
  } else {
    NA_character_
  }
  uid_val <- if (!missing(user_id) && !is.null(user_id)) {
    as.character(user_id)
  } else {
    NA_character_
  }
  dstart <- if (!missing(date_start) && !is.null(date_start)) {
    as.character(date_start)
  } else {
    NA_character_
  }

  if (
    length(hid) != 1L ||
      is.na(hid) ||
      length(tid) != 1L ||
      is.na(tid) ||
      length(eid) != 1L ||
      is.na(eid) ||
      length(etype) != 1L ||
      is.na(etype) ||
      !nzchar(trimws(etype)) ||
      length(uid_val) != 1L ||
      is.na(uid_val) ||
      !nzchar(trimws(uid_val)) ||
      length(dstart) != 1L ||
      is.na(dstart) ||
      !nzchar(trimws(dstart))
  ) {
    log_event(paste0(fn_name, " failed: invalid required parameters"), type = 2)
    return(NULL)
  }

  lead_val <- if (
    !is.null(lead_school_id) &&
      length(lead_school_id) == 1L &&
      !is.na(lead_school_id)
  ) {
    suppressWarnings(as.integer(lead_school_id))
  } else {
    NA_integer_
  }
  comm_val <- if (
    !is.null(comment) &&
      length(comment) == 1L &&
      !is.na(comment) &&
      nzchar(trimws(as.character(comment)))
  ) {
    as.character(comment)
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
        INSERT INTO {`schema`}.[ruh_support_records] (
          [ruhl_id],
          [ruhb_id],
          [ruht_id],
          [ruhsr_entity_type],
          [ruhsr_entity_id],
          [ruhsr_dateactive],
          [ruhsr_active],
          [ruhsr_comment],
          [created_date],
          [created_by]
        )
        OUTPUT INSERTED.[ruhsr_id]
        VALUES ({lead_val}, {hid}, {tid}, {etype}, {eid}, {dstart}, 1, {comm_val}, SYSUTCDATETIME(), {uid_val});
        ",
        .con = conn
      )

      res <- utils_db_get_query(conn, query)
      if (is.null(res) || nrow(res) == 0L) {
        return(NULL)
      }
      as.integer(res$ruhsr_id[[1]])
    },
    error = function(e) {
      log_event(paste0(fn_name, " failed: ", e$message), type = 2)
      NULL
    }
  )
}

#' Update an existing polymorphic support record
#'
#' Updates fields on an existing row in `[ruh_support_records]` by `ruhsr_id`.
#'
#' @details
#' Updates `[ruh_support_records]` within `utils_resolve_schema("db_schema_01r")`
#' and sets `[modified_date] = SYSUTCDATETIME()`.
#'
#' @section Side Effects:
#' \itemize{
#'   \item Updates a row in `[ruh_support_records]`
#'   \item Opens and closes a database connection via [sql_manager()]
#'   \item Writes debug start/completion entries and error logs via [log_event()]
#' }
#'
#' @param ruhsr_id Integer scalar. Primary key support record ID (`ruhsr_id`).
#' @param hub_id Integer scalar. Parent hub ID (`ruhb_id`).
#' @param ruht_id Integer scalar. Support type ID (`ruht_id`).
#' @param lead_school_id Optional integer scalar. Oversight lead school ID. Defaults to `NULL`.
#' @param date_active Date or character scalar. Active start date.
#' @param date_ended Optional date or character scalar. End date. Defaults to `NULL`.
#' @param is_active Integer or logical scalar. Active status flag.
#' @param comment Optional character scalar. Notes or context. Defaults to `NULL`.
#' @param user_id Character or integer scalar. Modifier identifier (`modified_by`).
#' @param conn_name Character scalar. Database configuration alias passed to
#'   [sql_manager()]. Defaults to `"dit"`.
#'
#' @return Integer scalar number of affected rows (`0L` on validation failure or error).
#'
#' @family ru_hubs database functions
#' @seealso [db_ru_hubs_get_support_records()], [db_ru_hubs_insert_support_record()]
#'
#' @export
#' @examples
#' \dontrun{
#' db_ru_hubs_update_support_record(
#'   ruhsr_id = 1L,
#'   hub_id = 1L,
#'   ruht_id = 2L,
#'   date_active = Sys.Date(),
#'   is_active = 1L,
#'   user_id = "bsmith7"
#' )
#' }
db_ru_hubs_update_support_record <- function(
  ruhsr_id,
  hub_id,
  ruht_id,
  lead_school_id = NULL,
  date_active,
  date_ended = NULL,
  is_active,
  comment = NULL,
  user_id,
  conn_name = "dit"
) {
  fn_name <- as.character(match.call()[[1]])
  log_event(paste("Starting", fn_name), debug = TRUE)
  on.exit(log_event(paste("Finished", fn_name)), add = TRUE)

  srid <- suppressWarnings(as.integer(ruhsr_id))
  hid <- suppressWarnings(as.integer(hub_id))
  tid <- suppressWarnings(as.integer(ruht_id))
  act_val <- suppressWarnings(as.integer(is_active))
  dact <- if (!missing(date_active) && !is.null(date_active)) {
    as.character(date_active)
  } else {
    NA_character_
  }
  uid_val <- if (!missing(user_id) && !is.null(user_id)) {
    as.character(user_id)
  } else {
    NA_character_
  }

  if (
    length(srid) != 1L ||
      is.na(srid) ||
      length(hid) != 1L ||
      is.na(hid) ||
      length(tid) != 1L ||
      is.na(tid) ||
      length(act_val) != 1L ||
      is.na(act_val) ||
      length(dact) != 1L ||
      is.na(dact) ||
      !nzchar(trimws(dact)) ||
      length(uid_val) != 1L ||
      is.na(uid_val) ||
      !nzchar(trimws(uid_val))
  ) {
    log_event(paste0(fn_name, " failed: invalid required parameters"), type = 2)
    return(0L)
  }

  lead_val <- if (
    !is.null(lead_school_id) &&
      length(lead_school_id) == 1L &&
      !is.na(lead_school_id)
  ) {
    suppressWarnings(as.integer(lead_school_id))
  } else {
    NA_integer_
  }
  ended_val <- if (
    !is.null(date_ended) &&
      length(date_ended) == 1L &&
      !is.na(date_ended) &&
      nzchar(trimws(as.character(date_ended)))
  ) {
    as.character(date_ended)
  } else {
    NA_character_
  }
  comm_val <- if (
    !is.null(comment) &&
      length(comment) == 1L &&
      !is.na(comment) &&
      nzchar(trimws(as.character(comment)))
  ) {
    as.character(comment)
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
        UPDATE {`schema`}.[ruh_support_records]
        SET
          [ruhl_id]          = {lead_val},
          [ruhb_id]          = {hid},
          [ruht_id]          = {tid},
          [ruhsr_dateactive] = {dact},
          [ruhsr_dateended]  = {ended_val},
          [ruhsr_active]     = {act_val},
          [ruhsr_comment]    = {comm_val},
          [modified_date]    = SYSUTCDATETIME(),
          [modified_by]      = {uid_val}
        WHERE [ruhsr_id]     = {srid};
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

#' Get unique target entity IDs currently engaged in support records
#'
#' Fetches distinct `ruhsr_entity_id` values from `[ruh_support_records]` for a
#' given `entity_type`.
#'
#' @details
#' Queries `[ruh_support_records]` within `utils_resolve_schema("db_schema_01r")`.
#'
#' @section Side Effects:
#' \itemize{
#'   \item Opens and closes a database connection via [sql_manager()]
#'   \item Writes debug start/completion entries and error logs via [log_event()]
#' }
#'
#' @param entity_type Character scalar. Entity category filter (e.g., `"School"`, `"Trust"`).
#' @param conn_name Character scalar. Database configuration alias passed to
#'   [sql_manager()]. Defaults to `"dit"`.
#'
#' @return A `data.frame` (or `tibble`, depending on [utils_db_get_query()])
#'   with column `ID`, or `NULL` on invalid input or database error:
#'   \describe{
#'     \item{`ID`}{Character or integer. Distinct entity identifier (`ruhsr_entity_id`).}
#'   }
#'
#' @family ru_hubs database functions
#' @seealso [db_ru_hubs_get_support_records()]
#'
#' @export
#' @examples
#' \dontrun{
#' school_ids <- db_ru_hubs_get_engaged_entity_ids(entity_type = "School")
#' }
db_ru_hubs_get_engaged_entity_ids <- function(entity_type, conn_name = "dit") {
  fn_name <- as.character(match.call()[[1]])
  log_event(paste("Starting", fn_name), debug = TRUE)
  on.exit(log_event(paste("Finished", fn_name)), add = TRUE)

  etype <- if (!missing(entity_type) && !is.null(entity_type)) {
    as.character(entity_type)
  } else {
    NA_character_
  }
  if (length(etype) != 1L || is.na(etype) || !nzchar(trimws(etype))) {
    log_event(paste0(fn_name, " failed: invalid entity_type"), type = 2)
    return(NULL)
  }

  schema <- utils_resolve_schema("db_schema_01r")

  tryCatch(
    {
      conn <- sql_manager(conn_name)
      on.exit(try(DBI::dbDisconnect(conn), silent = TRUE), add = TRUE)

      query <- glue::glue_sql(
        "
        SELECT DISTINCT [ruhsr_entity_id] AS [ID]
        FROM {`schema`}.[ruh_support_records]
        WHERE [ruhsr_entity_type] = {etype};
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

# --- Lead Schools -------------------------------------------------------------

#' Retrieve lead school records
#'
#' Fetches rows from `[ru_lead_schools]`, optionally filtered by `ruhl_id`,
#' `entity_type`, `entity_id`, and `ruhb_id`.
#'
#' @details
#' Queries `[ru_lead_schools]` within `utils_resolve_schema("db_schema_01r")`.
#'
#' @section Side Effects:
#' \itemize{
#'   \item Opens and closes a database connection via [sql_manager()]
#'   \item Writes debug start/completion entries and error logs via [log_event()]
#' }
#'
#' @param ruhl_id Optional integer scalar. Filters to a specific lead school ID.
#' @param entity_type Optional character scalar. Filters by entity type.
#' @param entity_id Optional character or numeric scalar. Filters by entity ID.
#' @param ruhb_id Optional integer scalar. Filters by hub ID.
#' @param conn_name Character scalar. Database configuration alias passed to
#'   [sql_manager()]. Defaults to `"dit"`.
#'
#' @return A `data.frame` (or `tibble`, depending on [utils_db_get_query()])
#'   of lead school records, or `NULL` on error.
#'
#' @family ru_hubs database functions
#' @seealso [db_ru_hubs_insert_lead_school()], [db_ru_hubs_update_lead_school()],
#'   [db_ru_hubs_deactivate_lead_school()], [db_ru_hubs_delete_lead_school()]
#'
#' @export
#' @examples
#' \dontrun{
#' leads <- db_ru_hubs_get_lead_schools(ruhb_id = 1L)
#' }
db_ru_hubs_get_lead_schools <- function(
  ruhl_id = NULL,
  entity_type = NULL,
  entity_id = NULL,
  ruhb_id = NULL,
  conn_name = "dit"
) {
  fn_name <- as.character(match.call()[[1]])
  log_event(paste("Starting", fn_name), debug = TRUE)
  on.exit(log_event(paste("Finished", fn_name)), add = TRUE)

  schema <- utils_resolve_schema("db_schema_01r")

  tryCatch(
    {
      conn <- sql_manager(conn_name)
      on.exit(try(DBI::dbDisconnect(conn), silent = TRUE), add = TRUE)

      conditions <- character()
      if (!is.null(ruhl_id)) {
        conditions <- c(
          conditions,
          glue::glue_sql("[ruhl_id] = {as.integer(ruhl_id)}", .con = conn)
        )
      }
      if (!is.null(entity_type)) {
        conditions <- c(
          conditions,
          glue::glue_sql(
            "[ruhl_entity_type] = {as.character(entity_type)}",
            .con = conn
          )
        )
      }
      if (!is.null(entity_id)) {
        conditions <- c(
          conditions,
          glue::glue_sql(
            "[ruhl_entity_id] = {as.character(entity_id)}",
            .con = conn
          )
        )
      }
      if (!is.null(ruhb_id)) {
        conditions <- c(
          conditions,
          glue::glue_sql("[ruhb_id] = {as.integer(ruhb_id)}", .con = conn)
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
        SELECT *
        FROM {`schema`}.[ru_lead_schools]
        {where_sql};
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

#' Select lead schools associated with a hub including active caseload metrics
#'
#' Retrieves lead schools for `hub_id` left-joined to `[ru_lead_allocations]`
#' with active and total caseload counts.
#'
#' @details
#' Queries `[ru_lead_schools]` and `[ru_lead_allocations]` within
#' `utils_resolve_schema("db_schema_01r")`.
#'
#' @section Side Effects:
#' \itemize{
#'   \item Opens and closes a database connection via [sql_manager()]
#'   \item Writes debug start/completion entries and error logs via [log_event()]
#' }
#'
#' @param hub_id Integer scalar. Primary key of the hub (`ruhb_id`).
#' @param conn_name Character scalar. Database configuration alias passed to
#'   [sql_manager()]. Defaults to `"dit"`.
#'
#' @return A `data.frame` (or `tibble`, depending on [utils_db_get_query()])
#'   of lead schools with caseload metrics, or `NULL` on error:
#'   \describe{
#'     \item{`ruhl_id`}{Integer. Lead school ID.}
#'     \item{`ruhb_id`}{Integer. Hub ID.}
#'     \item{`ruhl_entity_type`}{Character. Entity type.}
#'     \item{`ruhl_entity_id`}{Character. Entity ID.}
#'     \item{`active_caseload`}{Integer. Count of active allocations.}
#'     \item{`total_caseload`}{Integer. Total count of allocations.}
#'   }
#'
#' @family ru_hubs database functions
#' @seealso [db_ru_hubs_get_lead_schools()], [db_ru_hubs_get_lead_schools_with_hub()]
#'
#' @export
#' @examples
#' \dontrun{
#' metrics <- db_ru_hubs_get_lead_schools_with_metrics(hub_id = 1L)
#' }
db_ru_hubs_get_lead_schools_with_metrics <- function(
  hub_id,
  conn_name = "dit"
) {
  fn_name <- as.character(match.call()[[1]])
  log_event(paste("Starting", fn_name), debug = TRUE)
  on.exit(log_event(paste("Finished", fn_name)), add = TRUE)

  hid <- suppressWarnings(as.integer(hub_id))
  if (length(hid) != 1L || is.na(hid)) {
    log_event(paste0(fn_name, " failed: invalid hub_id"), type = 2)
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
          ls.[ruhl_id],
          ls.[ruhb_id],
          ls.[ruhl_entity_type],
          ls.[ruhl_entity_id],
          ls.[ruhl_dateactive],
          ls.[ruhl_dateended],
          ls.[ruhl_active],
          ls.[ruhl_comment],
          COUNT(CASE WHEN la.[rula_active] = 1 THEN 1 END) AS [active_caseload],
          COUNT(la.[rula_id]) AS [total_caseload]
        FROM {`schema`}.[ru_lead_schools] ls
        LEFT JOIN {`schema`}.[ru_lead_allocations] la
          ON ls.[ruhl_id] = la.[ruhl_id]
        WHERE ls.[ruhb_id] = {hid}
        GROUP BY
          ls.[ruhl_id],
          ls.[ruhb_id],
          ls.[ruhl_entity_type],
          ls.[ruhl_entity_id],
          ls.[ruhl_dateactive],
          ls.[ruhl_dateended],
          ls.[ruhl_active],
          ls.[ruhl_comment]
        ORDER BY ls.[ruhl_active] DESC, ls.[ruhl_dateactive] DESC;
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

#' Select lead school records by entity type and ID with hub names
#'
#' Retrieves lead school records for `(entity_type, entity_id)` left-joined
#' to `[ruh_hubs]`.
#'
#' @details
#' Queries `[ru_lead_schools]` and `[ruh_hubs]` within
#' `utils_resolve_schema("db_schema_01r")`.
#'
#' @section Side Effects:
#' \itemize{
#'   \item Opens and closes a database connection via [sql_manager()]
#'   \item Writes debug start/completion entries and error logs via [log_event()]
#' }
#'
#' @param entity_type Character scalar. Entity type (e.g., `"school"`, `"trust"`, `"la"`).
#' @param entity_id Character or numeric scalar. Entity ID or URN.
#' @param conn_name Character scalar. Database configuration alias passed to
#'   [sql_manager()]. Defaults to `"dit"`.
#'
#' @return A `data.frame` (or `tibble`, depending on [utils_db_get_query()])
#'   of matching lead records joined with hub names, or `NULL` on error.
#'
#' @family ru_hubs database functions
#' @seealso [db_ru_hubs_get_lead_schools()], [db_ru_hubs_get_lead_schools_with_metrics()]
#'
#' @export
#' @examples
#' \dontrun{
#' db_ru_hubs_get_lead_schools_with_hub("School", "100001")
#' }
db_ru_hubs_get_lead_schools_with_hub <- function(
  entity_type,
  entity_id,
  conn_name = "dit"
) {
  fn_name <- as.character(match.call()[[1]])
  log_event(paste("Starting", fn_name), debug = TRUE)
  on.exit(log_event(paste("Finished", fn_name)), add = TRUE)

  etype <- if (!missing(entity_type) && !is.null(entity_type)) {
    as.character(entity_type)
  } else {
    NA_character_
  }
  eid <- if (!missing(entity_id) && !is.null(entity_id)) {
    as.character(entity_id)
  } else {
    NA_character_
  }

  if (
    length(etype) != 1L ||
      is.na(etype) ||
      !nzchar(trimws(etype)) ||
      length(eid) != 1L ||
      is.na(eid) ||
      !nzchar(trimws(eid))
  ) {
    log_event(
      paste0(fn_name, " failed: invalid entity_type or entity_id"),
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
        SELECT
          ls.[ruhl_id],
          ls.[ruhl_entity_type],
          ls.[ruhl_entity_id],
          ls.[ruhb_id],
          COALESCE(hb.[ruhb_name], 'Global / Unassigned') AS [hub_name],
          ls.[ruhl_dateactive],
          ls.[ruhl_dateended],
          ls.[ruhl_active],
          ls.[ruhl_comment]
        FROM {`schema`}.[ru_lead_schools] ls
        LEFT JOIN {`schema`}.[ruh_hubs] hb
          ON ls.[ruhb_id] = hb.[ruhb_id]
        WHERE ls.[ruhl_entity_type] = {etype}
          AND ls.[ruhl_entity_id] = {eid}
        ORDER BY ls.[ruhl_active] DESC, ls.[ruhl_dateactive] DESC;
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

#' Insert a new lead school record
#'
#' Inserts a row into `[ru_lead_schools]` and returns the generated `ruhl_id`.
#'
#' @details
#' Inserts into `[ru_lead_schools]` within `utils_resolve_schema("db_schema_01r")`
#' with `created_date = SYSUTCDATETIME()`.
#'
#' @section Side Effects:
#' \itemize{
#'   \item Inserts a row into `[ru_lead_schools]`
#'   \item Opens and closes a database connection via [sql_manager()]
#'   \item Writes debug start/completion entries and error logs via [log_event()]
#' }
#'
#' @param ruhl_entity_type Character scalar. Entity type (e.g., `"URN"`, `"LAESTAB"`, `"MAT"`).
#' @param ruhl_entity_id Character or numeric scalar. Entity identifier code.
#' @param ruhb_id Optional integer scalar. Hub ID association. Defaults to `NULL`.
#' @param ruhl_dateactive Date or character (`"YYYY-MM-DD"`). Defaults to `Sys.Date()`.
#' @param ruhl_dateended Optional date or character (`"YYYY-MM-DD"`). Defaults to `NULL`.
#' @param ruhl_active Logical scalar. Defaults to `TRUE`.
#' @param ruhl_comment Optional character scalar. Notes or context. Defaults to `NULL`.
#' @param created_by Character or integer scalar. Creator identifier. Defaults to `1L`.
#' @param conn_name Character scalar. Database configuration alias passed to
#'   [sql_manager()]. Defaults to `"dit"`.
#'
#' @return Integer scalar `ruhl_id` of the inserted record, or `NULL` on error.
#'
#' @family ru_hubs database functions
#' @seealso [db_ru_hubs_get_lead_schools()], [db_ru_hubs_update_lead_school()]
#'
#' @export
#' @examples
#' \dontrun{
#' db_ru_hubs_insert_lead_school(ruhl_entity_type = "URN", ruhl_entity_id = "100001")
#' }
db_ru_hubs_insert_lead_school <- function(
  ruhl_entity_type,
  ruhl_entity_id,
  ruhb_id = NULL,
  ruhl_dateactive = Sys.Date(),
  ruhl_dateended = NULL,
  ruhl_active = TRUE,
  ruhl_comment = NULL,
  created_by = 1L,
  conn_name = "dit"
) {
  fn_name <- as.character(match.call()[[1]])
  log_event(paste("Starting", fn_name), debug = TRUE)
  on.exit(log_event(paste("Finished", fn_name)), add = TRUE)

  etype <- if (!missing(ruhl_entity_type) && !is.null(ruhl_entity_type)) {
    trimws(as.character(ruhl_entity_type))
  } else {
    NA_character_
  }
  eid <- if (!missing(ruhl_entity_id) && !is.null(ruhl_entity_id)) {
    trimws(as.character(ruhl_entity_id))
  } else {
    NA_character_
  }

  if (
    length(etype) != 1L ||
      is.na(etype) ||
      !nzchar(etype) ||
      length(eid) != 1L ||
      is.na(eid) ||
      !nzchar(eid)
  ) {
    log_event(
      paste0(fn_name, " failed: invalid ruhl_entity_type or ruhl_entity_id"),
      type = 2
    )
    return(NULL)
  }

  hid_val <- if (
    !is.null(ruhb_id) && length(ruhb_id) == 1L && !is.na(ruhb_id)
  ) {
    suppressWarnings(as.integer(ruhb_id))
  } else {
    NA_integer_
  }
  dact_val <- if (
    !is.null(ruhl_dateactive) &&
      length(ruhl_dateactive) == 1L &&
      !is.na(ruhl_dateactive)
  ) {
    as.character(ruhl_dateactive)
  } else {
    NA_character_
  }
  dend_val <- if (
    !is.null(ruhl_dateended) &&
      length(ruhl_dateended) == 1L &&
      !is.na(ruhl_dateended)
  ) {
    as.character(ruhl_dateended)
  } else {
    NA_character_
  }
  act_val <- suppressWarnings(as.integer(ruhl_active))
  comm_val <- if (
    !is.null(ruhl_comment) && length(ruhl_comment) == 1L && !is.na(ruhl_comment)
  ) {
    as.character(ruhl_comment)
  } else {
    NA_character_
  }
  cby_val <- as.character(created_by)

  schema <- utils_resolve_schema("db_schema_01r")

  tryCatch(
    {
      conn <- sql_manager(conn_name)
      on.exit(try(DBI::dbDisconnect(conn), silent = TRUE), add = TRUE)

      query <- glue::glue_sql(
        "
        INSERT INTO {`schema`}.[ru_lead_schools] (
          [ruhb_id],
          [ruhl_entity_type],
          [ruhl_entity_id],
          [ruhl_dateactive],
          [ruhl_dateended],
          [ruhl_active],
          [ruhl_comment],
          [created_date],
          [created_by]
        )
        OUTPUT INSERTED.[ruhl_id]
        VALUES ({hid_val}, {etype}, {eid}, {dact_val}, {dend_val}, {act_val}, {comm_val}, SYSUTCDATETIME(), {cby_val});
        ",
        .con = conn
      )

      res <- utils_db_get_query(conn, query)
      if (is.null(res) || nrow(res) == 0L) {
        return(NULL)
      }
      as.integer(res$ruhl_id[[1]])
    },
    error = function(e) {
      log_event(paste0(fn_name, " failed: ", e$message), type = 2)
      NULL
    }
  )
}

#' Update fields on an existing lead school record
#'
#' Dynamically updates supplied fields on `[ru_lead_schools]` for a given
#' `ruhl_id`.
#'
#' @details
#' Updates `[ru_lead_schools]` within `utils_resolve_schema("db_schema_01r")`
#' and sets `[modified_date] = SYSUTCDATETIME()`.
#'
#' @section Side Effects:
#' \itemize{
#'   \item Updates a row in `[ru_lead_schools]`
#'   \item Opens and closes a database connection via [sql_manager()]
#'   \item Writes debug start/completion entries and error logs via [log_event()]
#' }
#'
#' @param ruhl_id Integer scalar. Primary key lead school ID (`ruhl_id`).
#' @param ruhl_entity_type Optional character scalar. Updated entity type.
#' @param ruhl_entity_id Optional character scalar. Updated entity ID.
#' @param ruhb_id Optional integer scalar. Updated hub ID.
#' @param ruhl_dateactive Optional date or character (`"YYYY-MM-DD"`).
#' @param ruhl_dateended Optional date or character (`"YYYY-MM-DD"`).
#' @param ruhl_active Optional logical scalar.
#' @param ruhl_comment Optional character scalar.
#' @param modified_by Character scalar. Modifier identifier (`modified_by`).
#' @param conn_name Character scalar. Database configuration alias passed to
#'   [sql_manager()]. Defaults to `"dit"`.
#'
#' @return Integer scalar number of affected rows (`0L` when no fields supplied
#'   or on validation/database error).
#'
#' @family ru_hubs database functions
#' @seealso [db_ru_hubs_get_lead_schools()], [db_ru_hubs_deactivate_lead_school()]
#'
#' @export
#' @examples
#' \dontrun{
#' db_ru_hubs_update_lead_school(ruhl_id = 1L, ruhl_comment = "Updated", modified_by = "bsmith7")
#' }
db_ru_hubs_update_lead_school <- function(
  ruhl_id,
  ruhl_entity_type = NULL,
  ruhl_entity_id = NULL,
  ruhb_id = NULL,
  ruhl_dateactive = NULL,
  ruhl_dateended = NULL,
  ruhl_active = NULL,
  ruhl_comment = NULL,
  modified_by = Sys.getenv("USERNAME", "SYSTEM"),
  conn_name = "dit"
) {
  fn_name <- as.character(match.call()[[1]])
  log_event(paste("Starting", fn_name), debug = TRUE)
  on.exit(log_event(paste("Finished", fn_name)), add = TRUE)

  lid <- suppressWarnings(as.integer(ruhl_id))
  if (length(lid) != 1L || is.na(lid)) {
    log_event(paste0(fn_name, " failed: invalid ruhl_id"), type = 2)
    return(0L)
  }

  schema <- utils_resolve_schema("db_schema_01r")

  tryCatch(
    {
      conn <- sql_manager(conn_name)
      on.exit(try(DBI::dbDisconnect(conn), silent = TRUE), add = TRUE)

      set_clauses <- character()

      if (!is.null(ruhl_entity_type)) {
        etype <- trimws(as.character(ruhl_entity_type))
        set_clauses <- c(
          set_clauses,
          glue::glue_sql("[ruhl_entity_type] = {etype}", .con = conn)
        )
      }
      if (!is.null(ruhl_entity_id)) {
        eid <- trimws(as.character(ruhl_entity_id))
        set_clauses <- c(
          set_clauses,
          glue::glue_sql("[ruhl_entity_id] = {eid}", .con = conn)
        )
      }
      if (!missing(ruhb_id)) {
        hid_val <- if (!is.null(ruhb_id) && !is.na(ruhb_id)) {
          suppressWarnings(as.integer(ruhb_id))
        } else {
          NA_integer_
        }
        set_clauses <- c(
          set_clauses,
          glue::glue_sql("[ruhb_id] = {hid_val}", .con = conn)
        )
      }
      if (!missing(ruhl_dateactive)) {
        dact_val <- if (!is.null(ruhl_dateactive) && !is.na(ruhl_dateactive)) {
          as.character(ruhl_dateactive)
        } else {
          NA_character_
        }
        set_clauses <- c(
          set_clauses,
          glue::glue_sql("[ruhl_dateactive] = {dact_val}", .con = conn)
        )
      }
      if (!missing(ruhl_dateended)) {
        dend_val <- if (!is.null(ruhl_dateended) && !is.na(ruhl_dateended)) {
          as.character(ruhl_dateended)
        } else {
          NA_character_
        }
        set_clauses <- c(
          set_clauses,
          glue::glue_sql("[ruhl_dateended] = {dend_val}", .con = conn)
        )
      }
      if (!is.null(ruhl_active)) {
        act_val <- suppressWarnings(as.integer(ruhl_active))
        set_clauses <- c(
          set_clauses,
          glue::glue_sql("[ruhl_active] = {act_val}", .con = conn)
        )
      }
      if (!missing(ruhl_comment)) {
        comm_val <- if (!is.null(ruhl_comment) && !is.na(ruhl_comment)) {
          as.character(ruhl_comment)
        } else {
          NA_character_
        }
        set_clauses <- c(
          set_clauses,
          glue::glue_sql("[ruhl_comment] = {comm_val}", .con = conn)
        )
      }

      if (length(set_clauses) == 0L) {
        return(0L)
      }

      mby_val <- as.character(modified_by)
      set_clauses <- c(
        set_clauses,
        DBI::SQL("[modified_date] = SYSUTCDATETIME()"),
        glue::glue_sql("[modified_by] = {mby_val}", .con = conn)
      )

      query <- glue::glue_sql(
        "
        UPDATE {`schema`}.[ru_lead_schools]
        SET {DBI::SQL(paste(set_clauses, collapse = ', '))}
        WHERE [ruhl_id] = {lid};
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

#' Soft delete / deactivate a lead school record
#'
#' Marks a lead school record as inactive (`ruhl_active = FALSE`) and sets
#' `ruhl_dateended = Sys.Date()`.
#'
#' @details
#' Delegates to [db_ru_hubs_update_lead_school()].
#'
#' @section Side Effects:
#' \itemize{
#'   \item Updates a row in `[ru_lead_schools]` via [db_ru_hubs_update_lead_school()]
#' }
#'
#' @param ruhl_id Integer scalar. Primary key lead school ID (`ruhl_id`).
#' @param modified_by Character scalar. Modifier identifier (`modified_by`).
#' @param conn_name Character scalar. Database configuration alias passed to
#'   [sql_manager()]. Defaults to `"dit"`.
#'
#' @return Integer scalar number of affected rows (`0L` on error).
#'
#' @family ru_hubs database functions
#' @seealso [db_ru_hubs_update_lead_school()], [db_ru_hubs_delete_lead_school()]
#'
#' @export
#' @examples
#' \dontrun{
#' db_ru_hubs_deactivate_lead_school(ruhl_id = 1L, modified_by = "bsmith7")
#' }
db_ru_hubs_deactivate_lead_school <- function(
  ruhl_id,
  modified_by = Sys.getenv("USERNAME", "SYSTEM"),
  conn_name = "dit"
) {
  db_ru_hubs_update_lead_school(
    ruhl_id = ruhl_id,
    ruhl_active = FALSE,
    ruhl_dateended = Sys.Date(),
    modified_by = modified_by,
    conn_name = conn_name
  )
}

#' Hard delete a lead school record
#'
#' Permanently removes a row from `[ru_lead_schools]` by `ruhl_id`.
#'
#' @details
#' Deletes from `[ru_lead_schools]` within `utils_resolve_schema("db_schema_01r")`.
#'
#' @section Side Effects:
#' \itemize{
#'   \item Deletes a row from `[ru_lead_schools]`
#'   \item Opens and closes a database connection via [sql_manager()]
#'   \item Writes debug start/completion entries and error logs via [log_event()]
#' }
#'
#' @param ruhl_id Integer scalar. Primary key lead school ID (`ruhl_id`).
#' @param conn_name Character scalar. Database configuration alias passed to
#'   [sql_manager()]. Defaults to `"dit"`.
#'
#' @return Integer scalar number of affected rows (`0L` on validation failure or error).
#'
#' @family ru_hubs database functions
#' @seealso [db_ru_hubs_deactivate_lead_school()]
#'
#' @export
#' @examples
#' \dontrun{
#' db_ru_hubs_delete_lead_school(ruhl_id = 1L)
#' }
db_ru_hubs_delete_lead_school <- function(ruhl_id, conn_name = "dit") {
  fn_name <- as.character(match.call()[[1]])
  log_event(paste("Starting", fn_name), debug = TRUE)
  on.exit(log_event(paste("Finished", fn_name)), add = TRUE)

  lid <- suppressWarnings(as.integer(ruhl_id))
  if (length(lid) != 1L || is.na(lid)) {
    log_event(paste0(fn_name, " failed: invalid ruhl_id"), type = 2)
    return(0L)
  }

  schema <- utils_resolve_schema("db_schema_01r")

  tryCatch(
    {
      conn <- sql_manager(conn_name)
      on.exit(try(DBI::dbDisconnect(conn), silent = TRUE), add = TRUE)

      query <- glue::glue_sql(
        "
        DELETE FROM {`schema`}.[ru_lead_schools]
        WHERE [ruhl_id] = {lid};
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

# --- Lead Allocations ---------------------------------------------------------

#' Retrieve lead allocation records
#'
#' Fetches rows from `[ru_lead_allocations]`, optionally filtered by `rula_id`,
#' `ruhl_id`, `source_type`, and `source_id`.
#'
#' @details
#' Queries `[ru_lead_allocations]` within `utils_resolve_schema("db_schema_01r")`.
#'
#' @section Side Effects:
#' \itemize{
#'   \item Opens and closes a database connection via [sql_manager()]
#'   \item Writes debug start/completion entries and error logs via [log_event()]
#' }
#'
#' @param rula_id Optional integer scalar. Filters to a specific allocation ID.
#' @param ruhl_id Optional integer scalar. Filters to a specific lead school ID.
#' @param source_type Optional character scalar (`"HUB"` or `"EVENT"`).
#' @param source_id Optional integer scalar. Hub or event ID.
#' @param conn_name Character scalar. Database configuration alias passed to
#'   [sql_manager()]. Defaults to `"dit"`.
#'
#' @return A `data.frame` (or `tibble`, depending on [utils_db_get_query()])
#'   of allocation records, or `NULL` on invalid input or error.
#'
#' @family ru_hubs database functions
#' @seealso [db_ru_hubs_insert_lead_allocation()], [db_ru_hubs_update_lead_allocation()],
#'   [db_ru_hubs_deactivate_lead_allocation()], [db_ru_hubs_delete_lead_allocation()]
#'
#' @export
#' @examples
#' \dontrun{
#' allocs <- db_ru_hubs_get_lead_allocations(ruhl_id = 1L)
#' }
db_ru_hubs_get_lead_allocations <- function(
  rula_id = NULL,
  ruhl_id = NULL,
  source_type = NULL,
  source_id = NULL,
  conn_name = "dit"
) {
  fn_name <- as.character(match.call()[[1]])
  log_event(paste("Starting", fn_name), debug = TRUE)
  on.exit(log_event(paste("Finished", fn_name)), add = TRUE)

  clean_source_type <- NULL
  if (!is.null(source_type)) {
    clean_source_type <- toupper(trimws(as.character(source_type)))
    if (!clean_source_type %in% c("HUB", "EVENT")) {
      log_event(paste0(fn_name, " failed: invalid source_type"), type = 2)
      return(NULL)
    }
  }

  schema <- utils_resolve_schema("db_schema_01r")

  tryCatch(
    {
      conn <- sql_manager(conn_name)
      on.exit(try(DBI::dbDisconnect(conn), silent = TRUE), add = TRUE)

      conditions <- character()
      if (!is.null(rula_id)) {
        conditions <- c(
          conditions,
          glue::glue_sql("[rula_id] = {as.integer(rula_id)}", .con = conn)
        )
      }
      if (!is.null(ruhl_id)) {
        conditions <- c(
          conditions,
          glue::glue_sql("[ruhl_id] = {as.integer(ruhl_id)}", .con = conn)
        )
      }
      if (!is.null(clean_source_type)) {
        conditions <- c(
          conditions,
          glue::glue_sql(
            "[support_source_type] = {clean_source_type}",
            .con = conn
          )
        )
      }
      if (!is.null(source_id)) {
        conditions <- c(
          conditions,
          glue::glue_sql(
            "[support_source_id] = {as.integer(source_id)}",
            .con = conn
          )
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
        SELECT *
        FROM {`schema`}.[ru_lead_allocations]
        {where_sql};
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

#' Select lead allocations joined with lead school metadata by support source
#'
#' Retrieves allocations for `(source_type, source_id)` inner-joined to
#' `[ru_lead_schools]`.
#'
#' @details
#' Queries `[ru_lead_allocations]` and `[ru_lead_schools]` within
#' `utils_resolve_schema("db_schema_01r")`.
#'
#' @section Side Effects:
#' \itemize{
#'   \item Opens and closes a database connection via [sql_manager()]
#'   \item Writes debug start/completion entries and error logs via [log_event()]
#' }
#'
#' @param source_type Character scalar (`"HUB"` or `"EVENT"`).
#' @param source_id Integer scalar. Support record ID or event ID.
#' @param conn_name Character scalar. Database configuration alias passed to
#'   [sql_manager()]. Defaults to `"dit"`.
#'
#' @return A `data.frame` (or `tibble`, depending on [utils_db_get_query()])
#'   of matching records, or `NULL` on invalid input or error.
#'
#' @family ru_hubs database functions
#' @seealso [db_ru_hubs_get_lead_allocations()], [db_ru_hubs_get_lead_allocations_with_targets()]
#'
#' @export
#' @examples
#' \dontrun{
#' db_ru_hubs_get_lead_allocations_with_school("HUB", 10L)
#' }
db_ru_hubs_get_lead_allocations_with_school <- function(
  source_type,
  source_id,
  conn_name = "dit"
) {
  fn_name <- as.character(match.call()[[1]])
  log_event(paste("Starting", fn_name), debug = TRUE)
  on.exit(log_event(paste("Finished", fn_name)), add = TRUE)

  clean_source_type <- if (!missing(source_type) && !is.null(source_type)) {
    toupper(trimws(as.character(source_type)))
  } else {
    ""
  }
  sid <- suppressWarnings(as.integer(source_id))

  if (
    !clean_source_type %in% c("HUB", "EVENT") || length(sid) != 1L || is.na(sid)
  ) {
    log_event(
      paste0(fn_name, " failed: invalid source_type or source_id"),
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
        SELECT
          la.[rula_id],
          la.[ruhl_id],
          ls.[ruhl_entity_type],
          ls.[ruhl_entity_id],
          la.[support_source_type],
          la.[support_source_id],
          la.[rula_dateactive],
          la.[rula_dateended],
          la.[rula_active],
          la.[rula_comment],
          la.[created_date],
          la.[created_by],
          la.[modified_date],
          la.[modified_by]
        FROM {`schema`}.[ru_lead_allocations] la
        INNER JOIN {`schema`}.[ru_lead_schools] ls
          ON la.[ruhl_id] = ls.[ruhl_id]
        WHERE la.[support_source_type] = {clean_source_type}
          AND la.[support_source_id] = {sid}
        ORDER BY la.[rula_active] DESC, la.[rula_dateactive] DESC;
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

#' Select all active/historical support allocations linked to a lead school
#'
#' Retrieves allocations for `ruhl_id` left-joined to `[ruh_support_records]`,
#' `[ruh_support_types]`, and `[ruh_hubs]`.
#'
#' @details
#' Queries `[ru_lead_allocations]`, `[ruh_support_records]`,
#' `[ruh_support_types]`, and `[ruh_hubs]` within
#' `utils_resolve_schema("db_schema_01r")`.
#'
#' @section Side Effects:
#' \itemize{
#'   \item Opens and closes a database connection via [sql_manager()]
#'   \item Writes debug start/completion entries and error logs via [log_event()]
#' }
#'
#' @param ruhl_id Integer scalar. Lead school primary key (`ruhl_id`).
#' @param conn_name Character scalar. Database configuration alias passed to
#'   [sql_manager()]. Defaults to `"dit"`.
#'
#' @return A `data.frame` (or `tibble`, depending on [utils_db_get_query()])
#'   of allocations joined with support type and hub metadata, or `NULL` on error.
#'
#' @family ru_hubs database functions
#' @seealso [db_ru_hubs_get_lead_allocations()], [db_ru_hubs_get_lead_allocations_with_school()]
#'
#' @export
#' @examples
#' \dontrun{
#' db_ru_hubs_get_lead_allocations_with_targets(ruhl_id = 1L)
#' }
db_ru_hubs_get_lead_allocations_with_targets <- function(
  ruhl_id,
  conn_name = "dit"
) {
  fn_name <- as.character(match.call()[[1]])
  log_event(paste("Starting", fn_name), debug = TRUE)
  on.exit(log_event(paste("Finished", fn_name)), add = TRUE)

  lid <- suppressWarnings(as.integer(ruhl_id))
  if (length(lid) != 1L || is.na(lid)) {
    log_event(paste0(fn_name, " failed: invalid ruhl_id"), type = 2)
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
          la.[rula_id],
          la.[ruhl_id],
          la.[support_source_type],
          la.[support_source_id],
          sr.[ruhsr_entity_type],
          sr.[ruhsr_entity_id],
          st.[ruht_name] AS [support_type_name],
          hb.[ruhb_name],
          la.[rula_dateactive],
          la.[rula_dateended],
          la.[rula_active],
          la.[rula_comment],
          la.[created_date],
          la.[created_by],
          la.[modified_date],
          la.[modified_by]
        FROM {`schema`}.[ru_lead_allocations] la
        LEFT JOIN {`schema`}.[ruh_support_records] sr
          ON la.[support_source_id] = sr.[ruhsr_id] AND la.[support_source_type] = 'HUB'
        LEFT JOIN {`schema`}.[ruh_support_types] st
          ON sr.[ruht_id] = st.[ruht_id]
        LEFT JOIN {`schema`}.[ruh_hubs] hb
          ON sr.[ruhb_id] = hb.[ruhb_id]
        WHERE la.[ruhl_id] = {lid}
        ORDER BY la.[rula_active] DESC, la.[rula_dateactive] DESC;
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

#' Select lead providers allocated to a specific event type
#'
#' Retrieves distinct lead schools allocated to events of type `ruevt_id` along
#' with their event allocation counts.
#'
#' @details
#' Joins `[ru_lead_allocations]`, `[ru_lead_schools]`, and `[ru_events]`
#' within `utils_resolve_schema("db_schema_01r")`.
#'
#' @section Side Effects:
#' \itemize{
#'   \item Opens and closes a database connection via [sql_manager()]
#'   \item Writes debug start/completion entries and error logs via [log_event()]
#' }
#'
#' @param ruevt_id Integer scalar. Event type ID (`ruevt_id`).
#' @param conn_name Character scalar. Database configuration alias passed to
#'   [sql_manager()]. Defaults to `"dit"`.
#'
#' @return A `data.frame` (or `tibble`, depending on [utils_db_get_query()])
#'   of lead providers for the event type, or `NULL` on error.
#'
#' @family ru_hubs database functions
#' @seealso [db_ru_hubs_get_lead_allocations_with_school()]
#'
#' @export
#' @examples
#' \dontrun{
#' db_ru_hubs_get_event_lead_providers(ruevt_id = 1L)
#' }
db_ru_hubs_get_event_lead_providers <- function(ruevt_id, conn_name = "dit") {
  fn_name <- as.character(match.call()[[1]])
  log_event(paste("Starting", fn_name), debug = TRUE)
  on.exit(log_event(paste("Finished", fn_name)), add = TRUE)

  tid <- suppressWarnings(as.integer(ruevt_id))
  if (length(tid) != 1L || is.na(tid)) {
    log_event(paste0(fn_name, " failed: invalid ruevt_id"), type = 2)
    return(NULL)
  }

  schema <- utils_resolve_schema("db_schema_01r")

  tryCatch(
    {
      conn <- sql_manager(conn_name)
      on.exit(try(DBI::dbDisconnect(conn), silent = TRUE), add = TRUE)

      query <- glue::glue_sql(
        "
        SELECT DISTINCT
          ls.[ruhl_id],
          ls.[ruhl_entity_type],
          ls.[ruhl_entity_id],
          ls.[ruhl_dateactive],
          ls.[ruhl_active],
          COUNT(la.[rula_id]) AS [event_allocations_count]
        FROM {`schema`}.[ru_lead_allocations] la
        INNER JOIN {`schema`}.[ru_lead_schools] ls
          ON la.[ruhl_id] = ls.[ruhl_id]
        INNER JOIN {`schema`}.[ru_events] e
          ON la.[support_source_id] = e.[ruev_id] AND la.[support_source_type] = 'EVENT'
        WHERE e.[ruevt_id] = {tid}
        GROUP BY
          ls.[ruhl_id],
          ls.[ruhl_entity_type],
          ls.[ruhl_entity_id],
          ls.[ruhl_dateactive],
          ls.[ruhl_active]
        ORDER BY ls.[ruhl_active] DESC;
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

#' Insert a new lead allocation record
#'
#' Inserts a row into `[ru_lead_allocations]` and returns the generated `rula_id`.
#'
#' @details
#' Inserts into `[ru_lead_allocations]` within `utils_resolve_schema("db_schema_01r")`
#' with `created_date = SYSUTCDATETIME()`.
#'
#' @section Side Effects:
#' \itemize{
#'   \item Inserts a row into `[ru_lead_allocations]`
#'   \item Opens and closes a database connection via [sql_manager()]
#'   \item Writes debug start/completion entries and error logs via [log_event()]
#' }
#'
#' @param ruhl_id Integer scalar. Lead school ID (`ruhl_id`).
#' @param support_source_type Character scalar (`"HUB"` or `"EVENT"`).
#' @param support_source_id Integer scalar. Hub or event ID.
#' @param rula_dateactive Date or character (`"YYYY-MM-DD"`). Defaults to `Sys.Date()`.
#' @param rula_dateended Optional date or character (`"YYYY-MM-DD"`). Defaults to `NULL`.
#' @param rula_active Logical scalar. Defaults to `TRUE`.
#' @param rula_comment Optional character scalar. Notes or context. Defaults to `NULL`.
#' @param created_by Optional character or integer scalar. Creator identifier. Defaults to `NULL`.
#' @param conn_name Character scalar. Database configuration alias passed to
#'   [sql_manager()]. Defaults to `"dit"`.
#'
#' @return Integer scalar `rula_id` of the inserted record, or `NULL` on error.
#'
#' @family ru_hubs database functions
#' @seealso [db_ru_hubs_get_lead_allocations()], [db_ru_hubs_update_lead_allocation()]
#'
#' @export
#' @examples
#' \dontrun{
#' db_ru_hubs_insert_lead_allocation(ruhl_id = 1L, support_source_type = "HUB", support_source_id = 5L)
#' }
db_ru_hubs_insert_lead_allocation <- function(
  ruhl_id,
  support_source_type,
  support_source_id,
  rula_dateactive = Sys.Date(),
  rula_dateended = NULL,
  rula_active = TRUE,
  rula_comment = NULL,
  created_by = NULL,
  conn_name = "dit"
) {
  fn_name <- as.character(match.call()[[1]])
  log_event(paste("Starting", fn_name), debug = TRUE)
  on.exit(log_event(paste("Finished", fn_name)), add = TRUE)

  lid <- suppressWarnings(as.integer(ruhl_id))
  clean_source_type <- if (
    !missing(support_source_type) && !is.null(support_source_type)
  ) {
    toupper(trimws(as.character(support_source_type)))
  } else {
    ""
  }
  sid <- suppressWarnings(as.integer(support_source_id))

  if (
    length(lid) != 1L ||
      is.na(lid) ||
      !clean_source_type %in% c("HUB", "EVENT") ||
      length(sid) != 1L ||
      is.na(sid)
  ) {
    log_event(paste0(fn_name, " failed: invalid required parameters"), type = 2)
    return(NULL)
  }

  dact_val <- if (
    !is.null(rula_dateactive) &&
      length(rula_dateactive) == 1L &&
      !is.na(rula_dateactive)
  ) {
    as.character(rula_dateactive)
  } else {
    NA_character_
  }
  dend_val <- if (
    !is.null(rula_dateended) &&
      length(rula_dateended) == 1L &&
      !is.na(rula_dateended)
  ) {
    as.character(rula_dateended)
  } else {
    NA_character_
  }
  act_val <- suppressWarnings(as.integer(rula_active))
  comm_val <- if (
    !is.null(rula_comment) && length(rula_comment) == 1L && !is.na(rula_comment)
  ) {
    as.character(rula_comment)
  } else {
    NA_character_
  }
  cby_val <- if (
    !is.null(created_by) && length(created_by) == 1L && !is.na(created_by)
  ) {
    as.character(created_by)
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
        INSERT INTO {`schema`}.[ru_lead_allocations] (
          [ruhl_id],
          [support_source_type],
          [support_source_id],
          [rula_dateactive],
          [rula_dateended],
          [rula_active],
          [rula_comment],
          [created_date],
          [created_by]
        )
        OUTPUT INSERTED.[rula_id]
        VALUES ({lid}, {clean_source_type}, {sid}, {dact_val}, {dend_val}, {act_val}, {comm_val}, SYSUTCDATETIME(), {cby_val});
        ",
        .con = conn
      )

      res <- utils_db_get_query(conn, query)
      if (is.null(res) || nrow(res) == 0L) {
        return(NULL)
      }
      as.integer(res$rula_id[[1]])
    },
    error = function(e) {
      log_event(paste0(fn_name, " failed: ", e$message), type = 2)
      NULL
    }
  )
}

#' Update fields on an existing lead allocation record
#'
#' Dynamically updates supplied fields on `[ru_lead_allocations]` for a given
#' `rula_id`.
#'
#' @details
#' Updates `[ru_lead_allocations]` within `utils_resolve_schema("db_schema_01r")`
#' and sets `[modified_date] = SYSUTCDATETIME()`.
#'
#' @section Side Effects:
#' \itemize{
#'   \item Updates a row in `[ru_lead_allocations]`
#'   \item Opens and closes a database connection via [sql_manager()]
#'   \item Writes debug start/completion entries and error logs via [log_event()]
#' }
#'
#' @param rula_id Integer scalar. Primary key allocation ID (`rula_id`).
#' @param ruhl_id Optional integer scalar. Updated lead school ID.
#' @param support_source_type Optional character scalar (`"HUB"` or `"EVENT"`).
#' @param support_source_id Optional integer scalar. Updated source ID.
#' @param rula_dateactive Optional date or character (`"YYYY-MM-DD"`).
#' @param rula_dateended Optional date or character (`"YYYY-MM-DD"`).
#' @param rula_active Optional logical scalar.
#' @param rula_comment Optional character scalar.
#' @param modified_by Optional character or integer scalar. Modifier identifier.
#' @param conn_name Character scalar. Database configuration alias passed to
#'   [sql_manager()]. Defaults to `"dit"`.
#'
#' @return Integer scalar number of affected rows (`0L` when no fields supplied
#'   or on validation/database error).
#'
#' @family ru_hubs database functions
#' @seealso [db_ru_hubs_get_lead_allocations()], [db_ru_hubs_deactivate_lead_allocation()]
#'
#' @export
#' @examples
#' \dontrun{
#' db_ru_hubs_update_lead_allocation(rula_id = 1L, rula_comment = "Updated", modified_by = "bsmith7")
#' }
db_ru_hubs_update_lead_allocation <- function(
  rula_id,
  ruhl_id = NULL,
  support_source_type = NULL,
  support_source_id = NULL,
  rula_dateactive = NULL,
  rula_dateended = NULL,
  rula_active = NULL,
  rula_comment = NULL,
  modified_by = NULL,
  conn_name = "dit"
) {
  fn_name <- as.character(match.call()[[1]])
  log_event(paste("Starting", fn_name), debug = TRUE)
  on.exit(log_event(paste("Finished", fn_name)), add = TRUE)

  aid <- suppressWarnings(as.integer(rula_id))
  if (length(aid) != 1L || is.na(aid)) {
    log_event(paste0(fn_name, " failed: invalid rula_id"), type = 2)
    return(0L)
  }

  schema <- utils_resolve_schema("db_schema_01r")

  tryCatch(
    {
      conn <- sql_manager(conn_name)
      on.exit(try(DBI::dbDisconnect(conn), silent = TRUE), add = TRUE)

      set_clauses <- character()

      if (!is.null(ruhl_id)) {
        lid_val <- suppressWarnings(as.integer(ruhl_id))
        set_clauses <- c(
          set_clauses,
          glue::glue_sql("[ruhl_id] = {lid_val}", .con = conn)
        )
      }
      if (!is.null(support_source_type)) {
        clean_source_type <- toupper(trimws(as.character(support_source_type)))
        if (!clean_source_type %in% c("HUB", "EVENT")) {
          log_event(
            paste0(fn_name, " failed: invalid support_source_type"),
            type = 2
          )
          return(0L)
        }
        set_clauses <- c(
          set_clauses,
          glue::glue_sql(
            "[support_source_type] = {clean_source_type}",
            .con = conn
          )
        )
      }
      if (!is.null(support_source_id)) {
        sid_val <- suppressWarnings(as.integer(support_source_id))
        set_clauses <- c(
          set_clauses,
          glue::glue_sql("[support_source_id] = {sid_val}", .con = conn)
        )
      }
      if (!missing(rula_dateactive)) {
        dact_val <- if (!is.null(rula_dateactive) && !is.na(rula_dateactive)) {
          as.character(rula_dateactive)
        } else {
          NA_character_
        }
        set_clauses <- c(
          set_clauses,
          glue::glue_sql("[rula_dateactive] = {dact_val}", .con = conn)
        )
      }
      if (!missing(rula_dateended)) {
        dend_val <- if (!is.null(rula_dateended) && !is.na(rula_dateended)) {
          as.character(rula_dateended)
        } else {
          NA_character_
        }
        set_clauses <- c(
          set_clauses,
          glue::glue_sql("[rula_dateended] = {dend_val}", .con = conn)
        )
      }
      if (!is.null(rula_active)) {
        act_val <- suppressWarnings(as.integer(rula_active))
        set_clauses <- c(
          set_clauses,
          glue::glue_sql("[rula_active] = {act_val}", .con = conn)
        )
      }
      if (!missing(rula_comment)) {
        comm_val <- if (!is.null(rula_comment) && !is.na(rula_comment)) {
          as.character(rula_comment)
        } else {
          NA_character_
        }
        set_clauses <- c(
          set_clauses,
          glue::glue_sql("[rula_comment] = {comm_val}", .con = conn)
        )
      }

      if (length(set_clauses) == 0L) {
        return(0L)
      }

      mby_val <- if (
        !is.null(modified_by) &&
          length(modified_by) == 1L &&
          !is.na(modified_by)
      ) {
        as.character(modified_by)
      } else {
        NA_character_
      }
      set_clauses <- c(
        set_clauses,
        DBI::SQL("[modified_date] = SYSUTCDATETIME()"),
        glue::glue_sql("[modified_by] = {mby_val}", .con = conn)
      )

      query <- glue::glue_sql(
        "
        UPDATE {`schema`}.[ru_lead_allocations]
        SET {DBI::SQL(paste(set_clauses, collapse = ', '))}
        WHERE [rula_id] = {aid};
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

#' Soft delete / deactivate a lead allocation record
#'
#' Marks an allocation record as inactive (`rula_active = FALSE`) and sets
#' `rula_dateended = Sys.Date()`.
#'
#' @details
#' Delegates to [db_ru_hubs_update_lead_allocation()].
#'
#' @section Side Effects:
#' \itemize{
#'   \item Updates a row in `[ru_lead_allocations]` via [db_ru_hubs_update_lead_allocation()]
#' }
#'
#' @param rula_id Integer scalar. Primary key allocation ID (`rula_id`).
#' @param modified_by Character or integer scalar. Modifier identifier (`modified_by`).
#' @param conn_name Character scalar. Database configuration alias passed to
#'   [sql_manager()]. Defaults to `"dit"`.
#'
#' @return Integer scalar number of affected rows (`0L` on error).
#'
#' @family ru_hubs database functions
#' @seealso [db_ru_hubs_update_lead_allocation()], [db_ru_hubs_delete_lead_allocation()]
#'
#' @export
#' @examples
#' \dontrun{
#' db_ru_hubs_deactivate_lead_allocation(rula_id = 1L, modified_by = "bsmith7")
#' }
db_ru_hubs_deactivate_lead_allocation <- function(
  rula_id,
  modified_by,
  conn_name = "dit"
) {
  db_ru_hubs_update_lead_allocation(
    rula_id = rula_id,
    rula_active = FALSE,
    rula_dateended = Sys.Date(),
    modified_by = modified_by,
    conn_name = conn_name
  )
}

#' Hard delete a lead allocation record
#'
#' Permanently removes a row from `[ru_lead_allocations]` by `rula_id`.
#'
#' @details
#' Deletes from `[ru_lead_allocations]` within `utils_resolve_schema("db_schema_01r")`.
#'
#' @section Side Effects:
#' \itemize{
#'   \item Deletes a row from `[ru_lead_allocations]`
#'   \item Opens and closes a database connection via [sql_manager()]
#'   \item Writes debug start/completion entries and error logs via [log_event()]
#' }
#'
#' @param rula_id Integer scalar. Primary key allocation ID (`rula_id`).
#' @param conn_name Character scalar. Database configuration alias passed to
#'   [sql_manager()]. Defaults to `"dit"`.
#'
#' @return Integer scalar number of affected rows (`0L` on validation failure or error).
#'
#' @family ru_hubs database functions
#' @seealso [db_ru_hubs_deactivate_lead_allocation()]
#'
#' @export
#' @examples
#' \dontrun{
#' db_ru_hubs_delete_lead_allocation(rula_id = 1L)
#' }
db_ru_hubs_delete_lead_allocation <- function(rula_id, conn_name = "dit") {
  fn_name <- as.character(match.call()[[1]])
  log_event(paste("Starting", fn_name), debug = TRUE)
  on.exit(log_event(paste("Finished", fn_name)), add = TRUE)

  aid <- suppressWarnings(as.integer(rula_id))
  if (length(aid) != 1L || is.na(aid)) {
    log_event(paste0(fn_name, " failed: invalid rula_id"), type = 2)
    return(0L)
  }

  schema <- utils_resolve_schema("db_schema_01r")

  tryCatch(
    {
      conn <- sql_manager(conn_name)
      on.exit(try(DBI::dbDisconnect(conn), silent = TRUE), add = TRUE)

      query <- glue::glue_sql(
        "
        DELETE FROM {`schema`}.[ru_lead_allocations]
        WHERE [rula_id] = {aid};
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
