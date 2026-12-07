# ==============================================================================
# File: R/db-ru-support.R
# Purpose: Database query and mutation functions for RISE U support & follows
#
# Functions:
#   - db_ru_support_get_all()                 : Fetch all configured search entities for default/selected type
#   - db_ru_support_get_search_entities()     : Dynamically query search entities for a tier
#   - db_ru_support_resolve_key_label()       : Resolve friendly key column label for an entity tier
#   - db_ru_support_get_regional_summary()    : Fetch regional GOR rollup across active RISE records
#   - db_ru_support_insert_follow()           : Follow a Hub or Event record for a user
#   - db_ru_support_delete_follow()           : Unfollow / remove a user follow record
#   - db_ru_support_get_user_follows()        : Fetch a user's followed records joined with Hub/Event details
#   - db_ru_support_get_record_follows()      : Fetch followers for a specific Hub or Event record
#   - db_ru_support_is_following()            : Check whether a user follows a Hub or Event record
#
# Dependencies: DBI, glue, tibble, internal
# ==============================================================================

#' Fetch all RISE U search entities for a selected type
#'
#' Retrieves configured search entity rows from the source table/view defined in
#' `[ru_entity_types]` using friendly column aliases defined in
#' `[ru_entity_columns]`.
#'
#' @details
#' Queries `[ru_entity_types]` and `[ru_entity_columns]` within
#' `utils_resolve_schema("db_schema_01r")`, then selects aliased columns
#' from the configured source table/view.
#'
#' @section Side Effects:
#' \itemize{
#'   \item Opens and closes a database connection via [sql_manager()]
#'   \item Writes debug start/completion entries and error logs via [log_event()]
#' }
#'
#' @param selected_type Character scalar. Entity category (e.g., `"School"`,
#'   `"Trust"`, `"LA"`, `"Diocese"`). Defaults to `"School"`.
#' @param conn_name Character scalar. Database configuration alias passed to
#'   [sql_manager()]. Defaults to `"dit"`.
#'
#' @return A `data.frame` (or `tibble`, depending on [utils_db_get_query()])
#'   with friendly header columns, an empty `data.frame` if unconfigured, or
#'   `NULL` on invalid input or database error.
#'
#' @family ru_support database functions
#' @seealso [db_ru_support_get_search_entities()], [db_ru_support_resolve_key_label()],
#'   [db_ru_support_get_regional_summary()]
#'
#' @export
#' @examples
#' \dontrun{
#' df <- db_ru_support_get_all()
#' trusts <- db_ru_support_get_all(selected_type = "Trust")
#' }
db_ru_support_get_all <- function(selected_type = "School", conn_name = "dit") {
  fn_name <- as.character(match.call()[[1]])
  log_event(paste("Starting", fn_name), debug = TRUE)
  on.exit(log_event(paste("Finished", fn_name)), add = TRUE)

  etype <- if (!missing(selected_type) && !is.null(selected_type)) {
    as.character(selected_type)
  } else {
    NA_character_
  }
  if (length(etype) != 1L || is.na(etype) || !nzchar(trimws(etype))) {
    log_event(paste0(fn_name, " failed: invalid selected_type"), type = 2)
    return(NULL)
  }

  schema <- utils_resolve_schema("db_schema_01r")

  tryCatch(
    {
      conn <- sql_manager(conn_name)
      on.exit(try(DBI::dbDisconnect(conn), silent = TRUE), add = TRUE)

      meta_query <- glue::glue_sql(
        "
        SELECT [ruet_source_table]
        FROM {`schema`}.[ru_entity_types]
        WHERE [ruet_type] = {etype};
        ",
        .con = conn
      )
      meta <- utils_db_get_query(conn, meta_query)
      if (is.null(meta) || nrow(meta) == 0L) {
        return(data.frame())
      }

      cols_query <- glue::glue_sql(
        "
        SELECT [ruec_db_column], [ruec_friendly_name]
        FROM {`schema`}.[ru_entity_columns]
        WHERE [ruec_entity_type] = {etype}
        ORDER BY [ruec_column_id] ASC;
        ",
        .con = conn
      )
      cols_df <- utils_db_get_query(conn, cols_query)
      if (is.null(cols_df) || nrow(cols_df) == 0L) {
        return(data.frame())
      }

      select_clause <- paste(
        glue::glue(
          "[{cols_df$ruec_db_column}] AS [{cols_df$ruec_friendly_name}]"
        ),
        collapse = ", "
      )
      source_table <- as.character(meta$ruet_source_table[[1]])

      query <- glue::glue_sql(
        "
        SELECT {DBI::SQL(select_clause)}
        FROM {`schema`}.[{DBI::SQL(source_table)}];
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

#' Get dynamic entity data for search tables
#'
#' Queries `[ru_entity_types]` and `[ru_entity_columns]` to dynamically assemble
#' a `data.frame` of search entities with friendly column aliases for
#' `selected_type`.
#'
#' @details
#' Delegates to [db_ru_support_get_all()] within `utils_resolve_schema("db_schema_01r")`.
#'
#' @section Side Effects:
#' \itemize{
#'   \item Opens and closes a database connection via [sql_manager()]
#'   \item Writes debug start/completion entries and error logs via [log_event()]
#' }
#'
#' @param selected_type Character scalar (e.g., `"School"`, `"Trust"`, `"LA"`, `"Diocese"`).
#' @param conn_name Character scalar. Database configuration alias passed to
#'   [sql_manager()]. Defaults to `"dit"`.
#'
#' @return A `data.frame` (or `tibble`, depending on [utils_db_get_query()])
#'   with friendly header columns, an empty `data.frame` if unconfigured, or
#'   `NULL` on invalid input or database error.
#'
#' @family ru_support database functions
#' @seealso [db_ru_support_get_all()], [db_ru_support_resolve_key_label()]
#'
#' @export
#' @examples
#' \dontrun{
#' schools <- db_ru_support_get_search_entities("School")
#' }
db_ru_support_get_search_entities <- function(
  selected_type,
  conn_name = "dit"
) {
  fn_name <- as.character(match.call()[[1]])
  log_event(paste("Starting", fn_name), debug = TRUE)
  on.exit(log_event(paste("Finished", fn_name)), add = TRUE)

  db_ru_support_get_all(selected_type = selected_type, conn_name = conn_name)
}

#' Resolve the unique primary identifier label for a selection
#'
#' Looks up the friendly header column name flagged with `ruec_is_key = 1` for
#' `selected_type` (e.g., `"URN"` for `"School"`).
#'
#' @details
#' Queries `[ru_entity_columns]` within `utils_resolve_schema("db_schema_01r")`.
#'
#' @section Side Effects:
#' \itemize{
#'   \item Opens and closes a database connection via [sql_manager()]
#'   \item Writes debug start/completion entries and error logs via [log_event()]
#' }
#'
#' @param selected_type Character scalar (e.g., `"School"`, `"Trust"`).
#' @param conn_name Character scalar. Database configuration alias passed to
#'   [sql_manager()]. Defaults to `"dit"`.
#'
#' @return Character scalar representing the key column header, or `NULL` if not
#'   found or on error.
#'
#' @family ru_support database functions
#' @seealso [db_ru_support_get_search_entities()]
#'
#' @export
#' @examples
#' \dontrun{
#' key_col <- db_ru_support_resolve_key_label("School")
#' }
db_ru_support_resolve_key_label <- function(selected_type, conn_name = "dit") {
  fn_name <- as.character(match.call()[[1]])
  log_event(paste("Starting", fn_name), debug = TRUE)
  on.exit(log_event(paste("Finished", fn_name)), add = TRUE)

  etype <- if (!missing(selected_type) && !is.null(selected_type)) {
    as.character(selected_type)
  } else {
    NA_character_
  }
  if (length(etype) != 1L || is.na(etype) || !nzchar(trimws(etype))) {
    log_event(paste0(fn_name, " failed: invalid selected_type"), type = 2)
    return(NULL)
  }

  schema <- utils_resolve_schema("db_schema_01r")

  tryCatch(
    {
      conn <- sql_manager(conn_name)
      on.exit(try(DBI::dbDisconnect(conn), silent = TRUE), add = TRUE)

      query <- glue::glue_sql(
        "
        SELECT [ruec_friendly_name]
        FROM {`schema`}.[ru_entity_columns]
        WHERE [ruec_entity_type] = {etype} AND [ruec_is_key] = 1;
        ",
        .con = conn
      )
      res <- utils_db_get_query(conn, query)

      if (is.null(res) || nrow(res) == 0L) {
        return(NULL)
      }
      as.character(res$ruec_friendly_name[[1]])
    },
    error = function(e) {
      log_event(paste0(fn_name, " failed: ", e$message), type = 2)
      NULL
    }
  )
}

#' Retrieve RISE Universal Hubs regional summary by GOR
#'
#' Executes an entity-level regional aggregation across the 9 English Government
#' Office Regions (GORs) using active events, lead schools, support records,
#' and search views.
#'
#' @details
#' Queries `[ru_events]`, `[ru_lead_schools]`, `[ruh_support_records]`,
#' `[vw_ru_search_schools]`, `[vw_ru_search_trusts]`, and `[vw_ru_search_la]`
#' within the schema resolved by `utils_resolve_schema("db_schema_01r")` (or
#' a supplied `schema` override).
#'
#' @section Side Effects:
#' \itemize{
#'   \item Opens and closes a database connection via [sql_manager()]
#'   \item Writes debug start/completion entries and error logs via [log_event()]
#' }
#'
#' @param schema Optional character scalar. Target RISE schema name. Defaults to
#'   `utils_resolve_schema("db_schema_01r")`.
#' @param conn_name Character scalar. Database configuration alias passed to
#'   [sql_manager()]. Defaults to `"dit"`.
#'
#' @return A `data.frame` (or `tibble`, depending on [utils_db_get_query()])
#'   containing regional aggregates per GOR, or `NULL` on error:
#'   \describe{
#'     \item{`gor_name`}{Character. Government Office Region name.}
#'     \item{`n_hubs`}{Integer. Count of serving hubs.}
#'     \item{`n_supported_entities`}{Integer. Distinct supported entities.}
#'     \item{`n_lead_entities`}{Integer. Distinct lead school/entity records.}
#'     \item{`n_events`}{Integer. Count of events in scope.}
#'     \item{`n_event_entities`}{Integer. Distinct entities with events.}
#'   }
#'
#' @family ru_support database functions
#' @seealso [db_ru_support_get_search_entities()], [sql_manager()]
#'
#' @export
#' @examples
#' \dontrun{
#' gor_summary <- db_ru_support_get_regional_summary()
#' }
db_ru_support_get_regional_summary <- function(
  schema = utils_resolve_schema("db_schema_01r"),
  conn_name = "dit"
) {
  fn_name <- as.character(match.call()[[1]])
  log_event(paste("Starting", fn_name), debug = TRUE)
  on.exit(log_event(paste("Finished", fn_name)), add = TRUE)

  if (
    is.null(schema) ||
      length(schema) != 1L ||
      is.na(schema) ||
      !nzchar(trimws(as.character(schema)))
  ) {
    log_event(paste0(fn_name, " failed: invalid schema"), type = 2)
    return(NULL)
  }

  tryCatch(
    {
      conn <- sql_manager(conn_name)
      on.exit(try(DBI::dbDisconnect(conn), silent = TRUE), add = TRUE)

      query <- glue::glue_sql(
        "
        DECLARE @RollingWindowStart DATE = DATEADD(YEAR, -1, CAST(GETDATE() AS DATE));

        WITH
        ActiveTransactions AS (
            SELECT
                ruev_entity_type AS entity_type,
                LTRIM(RTRIM(
                    CASE
                        WHEN CHARINDEX('.', CAST(ruev_entity_id AS NVARCHAR(50))) > 0
                        THEN LEFT(CAST(ruev_entity_id AS NVARCHAR(50)), CHARINDEX('.', CAST(ruev_entity_id AS NVARCHAR(50))) - 1)
                        ELSE CAST(ruev_entity_id AS NVARCHAR(50))
                    END
                )) AS clean_entity_id,
                ruev_id AS event_id,
                NULL AS lead_id,
                NULL AS hub_id,
                NULL AS is_supported
            FROM {`schema`}.[ru_events]
            WHERE (ruev_completed = 0 OR (ruev_completed = 1 AND ruev_date >= @RollingWindowStart))
              AND ruev_entity_type IN ('School', 'Trust', 'LA')

            UNION ALL

            SELECT
                ISNULL(ruhl_entity_type, 'School') AS entity_type,
                LTRIM(RTRIM(
                    CASE
                        WHEN CHARINDEX('.', CAST(ruhl_entity_id AS NVARCHAR(50))) > 0
                        THEN LEFT(CAST(ruhl_entity_id AS NVARCHAR(50)), CHARINDEX('.', CAST(ruhl_entity_id AS NVARCHAR(50))) - 1)
                        ELSE CAST(ruhl_entity_id AS NVARCHAR(50))
                    END
                )) AS clean_entity_id,
                NULL AS event_id,
                ruhl_id AS lead_id,
                NULL AS hub_id,
                NULL AS is_supported
            FROM {`schema`}.[ru_lead_schools]
            WHERE ruhl_active = 1
              AND ISNULL(ruhl_entity_type, 'School') IN ('School', 'Trust', 'LA')

            UNION ALL

            SELECT
                ruhsr_entity_type AS entity_type,
                LTRIM(RTRIM(
                    CASE
                        WHEN CHARINDEX('.', CAST(ruhsr_entity_id AS NVARCHAR(50))) > 0
                        THEN LEFT(CAST(ruhsr_entity_id AS NVARCHAR(50)), CHARINDEX('.', CAST(ruhsr_entity_id AS NVARCHAR(50))) - 1)
                        ELSE CAST(ruhsr_entity_id AS NVARCHAR(50))
                    END
                )) AS clean_entity_id,
                NULL AS event_id,
                NULL AS lead_id,
                ruhb_id AS hub_id,
                1 AS is_supported
            FROM {`schema`}.[ruh_support_records]
            WHERE ruhsr_active = 1
              AND ruhb_id > 0
              AND ruhsr_entity_type IN ('School', 'Trust', 'LA')
        ),
        EntityMetrics AS (
            SELECT
                entity_type,
                clean_entity_id,
                TRY_CAST(clean_entity_id AS INT) AS clean_entity_id_int,
                COUNT(DISTINCT event_id) AS n_events,
                COUNT(DISTINCT lead_id) AS n_lead_schools,
                COUNT(DISTINCT hub_id) AS n_hubs_serving,
                MAX(is_supported) AS is_supported
            FROM ActiveTransactions
            GROUP BY entity_type, clean_entity_id
        ),
        EntityWithRegion AS (
            SELECT
                COALESCE(s.region, t.lead_region, la.region) AS gor_name,
                em.entity_type,
                em.clean_entity_id,
                em.n_events,
                em.n_lead_schools,
                em.n_hubs_serving,
                em.is_supported
            FROM EntityMetrics em
            LEFT JOIN {`schema`}.[vw_ru_search_schools] s
                ON em.entity_type = 'School' AND em.clean_entity_id_int = s.urn
            LEFT JOIN {`schema`}.[vw_ru_search_trusts] t
                ON em.entity_type = 'Trust' AND em.clean_entity_id = CAST(t.trust_id AS NVARCHAR(50))
            LEFT JOIN {`schema`}.[vw_ru_search_la] la
                ON em.entity_type = 'LA' AND em.clean_entity_id = CAST(la.la_code AS NVARCHAR(50))
        ),
        EnglishRegions AS (
            SELECT DISTINCT region AS gor_name
            FROM {`schema`}.[vw_ru_search_schools]
            WHERE region IS NOT NULL
              AND region NOT IN ('', 'Not Applicable', 'Wales (pseudo)')
        )
        SELECT
            r.gor_name,
            ISNULL(MAX(ewr.n_hubs_serving), 0) AS n_hubs,
            COUNT(DISTINCT CASE WHEN ewr.is_supported = 1
                                THEN CONCAT(ewr.entity_type, '_', ewr.clean_entity_id)
                           END) AS n_supported_entities,
            COUNT(DISTINCT CASE WHEN ewr.n_lead_schools > 0
                                THEN CONCAT(ewr.entity_type, '_', ewr.clean_entity_id)
                           END) AS n_lead_entities,
            ISNULL(SUM(ewr.n_events), 0) AS n_events,
            COUNT(DISTINCT CASE WHEN ewr.n_events > 0
                                THEN CONCAT(ewr.entity_type, '_', ewr.clean_entity_id)
                           END) AS n_event_entities
        FROM EnglishRegions r
        LEFT JOIN EntityWithRegion ewr
            ON r.gor_name = ewr.gor_name
        GROUP BY r.gor_name
        ORDER BY r.gor_name;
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

# --- Record Follows (Hub & Event) -------------------------------------------

#' Follow a Hub or Event record for a user
#'
#' Inserts a follow row into `[ru_record_follow]` for a user against either a
#' Hub (`"HUB"`) or Event (`"EVENT"`) record. If the user already follows the
#' record, returns the existing `ru_follow_id` without raising a duplicate error.
#'
#' @details
#' Targets `[ru_record_follow]` within `utils_resolve_schema("db_schema_01r")`
#' and normalises `ru_type` to uppercase (`"HUB"` or `"EVENT"`).
#'
#' @section Side Effects:
#' \itemize{
#'   \item Inserts a row into `[ru_record_follow]` when not already present
#'   \item Opens and closes a database connection via [sql_manager()]
#'   \item Writes debug start/completion entries and error logs via [log_event()]
#' }
#'
#' @param ru_type Character scalar. Target record type (`"HUB"` or `"EVENT"`).
#' @param ru_id Integer scalar. Primary key of the target Hub (`ruhb_id`) or
#'   Event (`ruev_id`) record.
#' @param user_id Integer scalar. Canonical user ID (`ru_follow_user_id` and
#'   `created_by`).
#' @param conn_name Character scalar. Database configuration alias passed to
#'   [sql_manager()]. Defaults to `"dit"`.
#'
#' @return Integer scalar `ru_follow_id` on success, or `NULL` on invalid input
#'   or database error.
#'
#' @family ru_support database functions
#' @seealso [db_ru_support_delete_follow()], [db_ru_support_get_user_follows()],
#'   [db_ru_support_get_record_follows()], [db_ru_support_is_following()]
#'
#' @export
#' @examples
#' \dontrun{
#' fid <- db_ru_support_insert_follow(ru_type = "HUB", ru_id = 12L, user_id = 42L)
#' }
db_ru_support_insert_follow <- function(
  ru_type,
  ru_id,
  user_id,
  conn_name = "dit"
) {
  fn_name <- as.character(match.call()[[1]])
  log_event(paste("Starting", fn_name), debug = TRUE)
  on.exit(log_event(paste("Finished", fn_name)), add = TRUE)

  clean_type <- if (
    !missing(ru_type) && is.character(ru_type) && length(ru_type) == 1L
  ) {
    toupper(trimws(ru_type))
  } else {
    ""
  }
  rid <- suppressWarnings(as.integer(ru_id))
  uid <- suppressWarnings(as.integer(user_id))

  if (
    !clean_type %in% c("HUB", "EVENT") ||
      length(rid) != 1L ||
      is.na(rid) ||
      length(uid) != 1L ||
      is.na(uid)
  ) {
    log_event(
      paste0(fn_name, " failed: invalid ru_type, ru_id, or user_id"),
      type = 2
    )
    return(NULL)
  }

  schema <- utils_resolve_schema("db_schema_01r")

  tryCatch(
    {
      conn <- sql_manager(conn_name)
      on.exit(try(DBI::dbDisconnect(conn), silent = TRUE), add = TRUE)

      existing_query <- glue::glue_sql(
        "
        SELECT [ru_follow_id]
        FROM {`schema`}.[ru_record_follow]
        WHERE [ru_type] = {clean_type}
          AND [ru_id] = {rid}
          AND [ru_follow_user_id] = {uid};
        ",
        .con = conn
      )
      existing <- utils_db_get_query(conn, existing_query)
      if (!is.null(existing) && nrow(existing) > 0L) {
        return(as.integer(existing$ru_follow_id[[1]]))
      }

      insert_query <- glue::glue_sql(
        "
        INSERT INTO {`schema`}.[ru_record_follow] (
          [ru_type],
          [ru_id],
          [ru_follow_user_id],
          [created_by],
          [created_on]
        )
        OUTPUT INSERTED.[ru_follow_id]
        VALUES (
          {clean_type},
          {rid},
          {uid},
          {uid},
          GETDATE()
        );
        ",
        .con = conn
      )

      res <- utils_db_get_query(conn, insert_query)
      if (is.null(res) || nrow(res) == 0L) {
        return(NULL)
      }
      as.integer(res$ru_follow_id[[1]])
    },
    error = function(e) {
      log_event(paste0(fn_name, " failed: ", e$message), type = 2)
      NULL
    }
  )
}

#' Unfollow / remove a Hub or Event follow record
#'
#' Deletes a follow entry from `[ru_record_follow]` either by `ru_follow_id`
#' or by the `(ru_type, ru_id, user_id)` tuple.
#'
#' @details
#' Deletes from `[ru_record_follow]` within `utils_resolve_schema("db_schema_01r")`.
#'
#' @section Side Effects:
#' \itemize{
#'   \item Deletes matching row(s) from `[ru_record_follow]`
#'   \item Opens and closes a database connection via [sql_manager()]
#'   \item Writes debug start/completion entries and error logs via [log_event()]
#' }
#'
#' @param ru_type Optional character scalar (`"HUB"` or `"EVENT"`). Required
#'   when removing by target record and user rather than `ru_follow_id`.
#' @param ru_id Optional integer scalar. Target Hub or Event ID.
#' @param user_id Optional integer scalar. Canonical user ID (`ru_follow_user_id`).
#' @param ru_follow_id Optional integer scalar. Explicit primary key of the follow
#'   row to remove. If provided, takes precedence over `ru_type`/`ru_id`/`user_id`.
#' @param conn_name Character scalar. Database configuration alias passed to
#'   [sql_manager()]. Defaults to `"dit"`.
#'
#' @return Integer scalar number of rows deleted (`0L` if none matched), or
#'   `NULL` on invalid input or database error.
#'
#' @family ru_support database functions
#' @seealso [db_ru_support_insert_follow()], [db_ru_support_get_user_follows()]
#'
#' @export
#' @examples
#' \dontrun{
#' db_ru_support_delete_follow(ru_type = "HUB", ru_id = 12L, user_id = 42L)
#' db_ru_support_delete_follow(ru_follow_id = 99L)
#' }
db_ru_support_delete_follow <- function(
  ru_type = NULL,
  ru_id = NULL,
  user_id = NULL,
  ru_follow_id = NULL,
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

      if (!is.null(ru_follow_id)) {
        fid <- suppressWarnings(as.integer(ru_follow_id))
        if (length(fid) != 1L || is.na(fid)) {
          log_event(paste0(fn_name, " failed: invalid ru_follow_id"), type = 2)
          return(NULL)
        }
        query <- glue::glue_sql(
          "
          DELETE FROM {`schema`}.[ru_record_follow]
          WHERE [ru_follow_id] = {fid};
          ",
          .con = conn
        )
      } else {
        clean_type <- if (
          !is.null(ru_type) && is.character(ru_type) && length(ru_type) == 1L
        ) {
          toupper(trimws(ru_type))
        } else {
          ""
        }
        rid <- suppressWarnings(as.integer(ru_id))
        uid <- suppressWarnings(as.integer(user_id))

        if (
          !clean_type %in% c("HUB", "EVENT") ||
            length(rid) != 1L ||
            is.na(rid) ||
            length(uid) != 1L ||
            is.na(uid)
        ) {
          log_event(
            paste0(fn_name, " failed: invalid follow identifiers"),
            type = 2
          )
          return(NULL)
        }

        query <- glue::glue_sql(
          "
          DELETE FROM {`schema`}.[ru_record_follow]
          WHERE [ru_type] = {clean_type}
            AND [ru_id] = {rid}
            AND [ru_follow_user_id] = {uid};
          ",
          .con = conn
        )
      }

      as.integer(utils_db_execute(conn, query))
    },
    error = function(e) {
      log_event(paste0(fn_name, " failed: ", e$message), type = 2)
      NULL
    }
  )
}

#' Fetch a user's followed Hub and Event records with joined details
#'
#' Retrieves follow records for `user_id` left-joined to `[ruh_hubs]` (when
#' `ru_type = "HUB"`) and `[ru_events]` / `[ru_event_types]` (when
#' `ru_type = "EVENT"`).
#'
#' @details
#' Queries `[ru_record_follow]`, `[ruh_hubs]`, `[ru_events]`, and
#' `[ru_event_types]` within `utils_resolve_schema("db_schema_01r")`.
#'
#' @section Side Effects:
#' \itemize{
#'   \item Opens and closes a database connection via [sql_manager()]
#'   \item Writes debug start/completion entries and error logs via [log_event()]
#' }
#'
#' @param user_id Integer scalar. Canonical user ID (`ru_follow_user_id`).
#' @param ru_type Optional character scalar (`"HUB"` or `"EVENT"`). If `NULL`
#'   (default), returns both followed hubs and followed events.
#' @param conn_name Character scalar. Database configuration alias passed to
#'   [sql_manager()]. Defaults to `"dit"`.
#'
#' @return A `data.frame` (or `tibble`, depending on [utils_db_get_query()])
#'   ordered by `created_on` descending, or `NULL` on invalid input or error:
#'   \describe{
#'     \item{`ru_follow_id`}{Integer. Primary key follow ID.}
#'     \item{`ru_type`}{Character. Target record type (`"HUB"` or `"EVENT"`).}
#'     \item{`ru_id`}{Integer. Target hub or event ID.}
#'     \item{`ru_follow_user_id`}{Integer. Following user ID.}
#'     \item{`created_on`}{POSIXct. Timestamp when follow was created.}
#'     \item{`record_title`}{Character. Display label for the followed hub or event.}
#'     \item{`hub_name`}{Character. Hub name when `ru_type = "HUB"`.}
#'     \item{`event_entity_type`}{Character. Event entity type when `ru_type = "EVENT"`.}
#'     \item{`event_entity_id`}{Character. Event entity ID when `ru_type = "EVENT"`.}
#'     \item{`event_date`}{Date. Event date when `ru_type = "EVENT"`.}
#'     \item{`event_completed`}{Integer or logical. Event completion status.}
#'     \item{`event_type_name`}{Character. Event type name when `ru_type = "EVENT"`.}
#'   }
#'
#' @family ru_support database functions
#' @seealso [db_ru_support_insert_follow()], [db_ru_support_delete_follow()],
#'   [db_ru_support_get_record_follows()]
#'
#' @export
#' @examples
#' \dontrun{
#' my_follows <- db_ru_support_get_user_follows(user_id = 42L)
#' }
db_ru_support_get_user_follows <- function(
  user_id,
  ru_type = NULL,
  conn_name = "dit"
) {
  fn_name <- as.character(match.call()[[1]])
  log_event(paste("Starting", fn_name), debug = TRUE)
  on.exit(log_event(paste("Finished", fn_name)), add = TRUE)

  uid <- suppressWarnings(as.integer(user_id))
  if (length(uid) != 1L || is.na(uid)) {
    log_event(paste0(fn_name, " failed: invalid user_id"), type = 2)
    return(NULL)
  }

  clean_type <- NULL
  if (!is.null(ru_type)) {
    clean_type <- if (is.character(ru_type) && length(ru_type) == 1L) {
      toupper(trimws(ru_type))
    } else {
      ""
    }
    if (!clean_type %in% c("HUB", "EVENT")) {
      log_event(paste0(fn_name, " failed: invalid ru_type"), type = 2)
      return(NULL)
    }
  }

  schema <- utils_resolve_schema("db_schema_01r")

  tryCatch(
    {
      conn <- sql_manager(conn_name)
      on.exit(try(DBI::dbDisconnect(conn), silent = TRUE), add = TRUE)

      type_sql <- if (!is.null(clean_type)) {
        glue::glue_sql("AND f.[ru_type] = {clean_type}", .con = conn)
      } else {
        DBI::SQL("")
      }

      query <- glue::glue_sql(
        "
        SELECT
          f.[ru_follow_id],
          f.[ru_type],
          f.[ru_id],
          f.[ru_follow_user_id],
          f.[created_on],
          CASE
            WHEN f.[ru_type] = 'HUB' THEN h.[ruhb_name]
            WHEN f.[ru_type] = 'EVENT' THEN COALESCE(
              CONCAT(et.[ruevt_name], ' - ', e.[ruev_entity_type], ' ', e.[ruev_entity_id]),
              CONCAT(e.[ruev_entity_type], ' ', e.[ruev_entity_id])
            )
          END AS [record_title],
          h.[ruhb_name]        AS [hub_name],
          e.[ruev_entity_type] AS [event_entity_type],
          e.[ruev_entity_id]   AS [event_entity_id],
          e.[ruev_date]        AS [event_date],
          e.[ruev_completed]   AS [event_completed],
          et.[ruevt_name]      AS [event_type_name]
        FROM {`schema`}.[ru_record_follow] f
        LEFT JOIN {`schema`}.[ruh_hubs] h
          ON f.[ru_type] = 'HUB' AND f.[ru_id] = h.[ruhb_id]
        LEFT JOIN {`schema`}.[ru_events] e
          ON f.[ru_type] = 'EVENT' AND f.[ru_id] = e.[ruev_id]
        LEFT JOIN {`schema`}.[ru_event_types] et
          ON e.[ruevt_id] = et.[ruevt_id]
        WHERE f.[ru_follow_user_id] = {uid}
          {type_sql}
        ORDER BY f.[created_on] DESC, f.[ru_follow_id] DESC;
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

#' Fetch followers for a specific Hub or Event record
#'
#' Retrieves follow records for a single Hub or Event record, joined to the
#' target Hub or Event metadata.
#'
#' @details
#' Queries `[ru_record_follow]` left-joined with `[ruh_hubs]` and `[ru_events]`
#' within `utils_resolve_schema("db_schema_01r")`.
#'
#' @section Side Effects:
#' \itemize{
#'   \item Opens and closes a database connection via [sql_manager()]
#'   \item Writes debug start/completion entries and error logs via [log_event()]
#' }
#'
#' @param ru_type Character scalar. Target record type (`"HUB"` or `"EVENT"`).
#' @param ru_id Integer scalar. Primary key of the target Hub (`ruhb_id`) or
#'   Event (`ruev_id`) record.
#' @param conn_name Character scalar. Database configuration alias passed to
#'   [sql_manager()]. Defaults to `"dit"`.
#'
#' @return A `data.frame` (or `tibble`, depending on [utils_db_get_query()])
#'   of follower rows, or `NULL` on invalid input or error:
#'   \describe{
#'     \item{`ru_follow_id`}{Integer. Primary key follow ID.}
#'     \item{`ru_type`}{Character. Target record type (`"HUB"` or `"EVENT"`).}
#'     \item{`ru_id`}{Integer. Target hub or event ID.}
#'     \item{`ru_follow_user_id`}{Integer. Following user ID.}
#'     \item{`created_on`}{POSIXct. Timestamp when follow was created.}
#'     \item{`hub_name`}{Character. Hub name when `ru_type = "HUB"`.}
#'     \item{`event_entity_type`}{Character. Event entity type when `ru_type = "EVENT"`.}
#'     \item{`event_entity_id`}{Character. Event entity ID when `ru_type = "EVENT"`.}
#'     \item{`event_date`}{Date. Event date when `ru_type = "EVENT"`.}
#'   }
#'
#' @family ru_support database functions
#' @seealso [db_ru_support_insert_follow()], [db_ru_support_get_user_follows()]
#'
#' @export
#' @examples
#' \dontrun{
#' followers <- db_ru_support_get_record_follows(ru_type = "HUB", ru_id = 12L)
#' }
db_ru_support_get_record_follows <- function(
  ru_type,
  ru_id,
  conn_name = "dit"
) {
  fn_name <- as.character(match.call()[[1]])
  log_event(paste("Starting", fn_name), debug = TRUE)
  on.exit(log_event(paste("Finished", fn_name)), add = TRUE)

  clean_type <- if (
    !missing(ru_type) && is.character(ru_type) && length(ru_type) == 1L
  ) {
    toupper(trimws(ru_type))
  } else {
    ""
  }
  rid <- suppressWarnings(as.integer(ru_id))

  if (!clean_type %in% c("HUB", "EVENT") || length(rid) != 1L || is.na(rid)) {
    log_event(paste0(fn_name, " failed: invalid ru_type or ru_id"), type = 2)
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
          f.[ru_follow_id],
          f.[ru_type],
          f.[ru_id],
          f.[ru_follow_user_id],
          f.[created_on],
          h.[ruhb_name]        AS [hub_name],
          e.[ruev_entity_type] AS [event_entity_type],
          e.[ruev_entity_id]   AS [event_entity_id],
          e.[ruev_date]        AS [event_date]
        FROM {`schema`}.[ru_record_follow] f
        LEFT JOIN {`schema`}.[ruh_hubs] h
          ON f.[ru_type] = 'HUB' AND f.[ru_id] = h.[ruhb_id]
        LEFT JOIN {`schema`}.[ru_events] e
          ON f.[ru_type] = 'EVENT' AND f.[ru_id] = e.[ruev_id]
        WHERE f.[ru_type] = {clean_type}
          AND f.[ru_id] = {rid}
        ORDER BY f.[created_on] DESC;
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

#' Check whether a user is following a Hub or Event record
#'
#' Checks `[ru_record_follow]` for a matching `(ru_type, ru_id, user_id)` row.
#'
#' @details
#' Queries `[ru_record_follow]` within `utils_resolve_schema("db_schema_01r")`.
#'
#' @section Side Effects:
#' \itemize{
#'   \item Opens and closes a database connection via [sql_manager()]
#'   \item Writes debug start/completion entries and error logs via [log_event()]
#' }
#'
#' @param ru_type Character scalar (`"HUB"` or `"EVENT"`).
#' @param ru_id Integer scalar. Target Hub or Event ID.
#' @param user_id Integer scalar. Canonical user ID (`ru_follow_user_id`).
#' @param conn_name Character scalar. Database configuration alias passed to
#'   [sql_manager()]. Defaults to `"dit"`.
#'
#' @return Logical scalar (`TRUE` if following, `FALSE` otherwise or on error).
#'
#' @family ru_support database functions
#' @seealso [db_ru_support_insert_follow()], [db_ru_support_delete_follow()]
#'
#' @export
#' @examples
#' \dontrun{
#' db_ru_support_is_following(ru_type = "HUB", ru_id = 12L, user_id = 42L)
#' }
db_ru_support_is_following <- function(
  ru_type,
  ru_id,
  user_id,
  conn_name = "dit"
) {
  fn_name <- as.character(match.call()[[1]])
  log_event(paste("Starting", fn_name), debug = TRUE)
  on.exit(log_event(paste("Finished", fn_name)), add = TRUE)

  clean_type <- if (
    !missing(ru_type) && is.character(ru_type) && length(ru_type) == 1L
  ) {
    toupper(trimws(ru_type))
  } else {
    ""
  }
  rid <- suppressWarnings(as.integer(ru_id))
  uid <- suppressWarnings(as.integer(user_id))

  if (
    !clean_type %in% c("HUB", "EVENT") ||
      length(rid) != 1L ||
      is.na(rid) ||
      length(uid) != 1L ||
      is.na(uid)
  ) {
    return(FALSE)
  }

  schema <- utils_resolve_schema("db_schema_01r")

  tryCatch(
    {
      conn <- sql_manager(conn_name)
      on.exit(try(DBI::dbDisconnect(conn), silent = TRUE), add = TRUE)

      query <- glue::glue_sql(
        "
        SELECT COUNT(*) AS [n]
        FROM {`schema`}.[ru_record_follow]
        WHERE [ru_type] = {clean_type}
          AND [ru_id] = {rid}
          AND [ru_follow_user_id] = {uid};
        ",
        .con = conn
      )

      res <- utils_db_get_query(conn, query)
      !is.null(res) && nrow(res) > 0L && as.integer(res$n[[1]]) > 0L
    },
    error = function(e) {
      log_event(paste0(fn_name, " failed: ", e$message), type = 2)
      FALSE
    }
  )
}
