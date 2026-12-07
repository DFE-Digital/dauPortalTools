# ==============================================================================
# File: R/db-timeline.R
# Purpose: Database query functions for Entity Timeline data
#
# Functions:
#   - db_timeline_get_all()     : Fetch all aggregate timeline records
#   - db_timeline_get_school()  : Fetch timeline records for a school URN (optionally joined with Ofsted)
#   - db_timeline_get_trust()   : Fetch timeline records for a trust reference
#   - db_timeline_get_diocese() : Fetch timeline records for a diocese
#   - db_timeline_get_la()      : Fetch timeline records for a local authority
#
# Dependencies: DBI, dplyr, glue, internal
# ==============================================================================

#' Internal Helper: Query Aggregate Timeline Records by Filter Column
#'
#' @param filter_col Character scalar column name (`"urn"`, `"trust_ref"`, `"diocese"`, or `"la"`).
#' @param filter_val Scalar filter value.
#' @param log_label Character scalar label for logging.
#' @param conn_name Character scalar database configuration alias.
#' @return A `data.frame` with converted `Date` columns, or `NULL` on error.
#' @noRd
.db_timeline_query_by_filter <- function(
  filter_col,
  filter_val,
  log_label,
  conn_name = "dit"
) {
  schema <- utils_resolve_schema("db_schema_01sr")

  tryCatch(
    {
      conn <- sql_manager(conn_name)
      on.exit(try(DBI::dbDisconnect(conn), silent = TRUE), add = TRUE)

      sql_agg <- glue::glue_sql(
        "
        SELECT
          ar.[urn],
          ar.[title],
          ar.[status],
          ar.[lead],
          u.[username] AS [lead_name],
          ar.[record_date],
          ar.[end_date],
          ar.[uri],
          ar.[type],
          ar.[trust_ref],
          ar.[region],
          ar.[la],
          ar.[diocese],
          ar.[quality_issue_count]
        FROM {`schema`}.[aggregate_records] ar
        LEFT JOIN {`schema`}.[users] u
          ON ar.[lead] = u.[user_id]
        WHERE ar.{`filter_col`} = {filter_val}
        ORDER BY ar.[record_date] DESC;
        ",
        .con = conn
      )

      df_agg <- utils_db_get_query(conn, sql_agg)
      if (is.null(df_agg) || nrow(df_agg) == 0L) {
        return(df_agg)
      }

      if ("record_date" %in% names(df_agg)) {
        df_agg$record_date <- as.Date(
          as.POSIXct(df_agg$record_date, tz = "UTC"),
          tz = "Europe/London"
        )
      }
      if ("end_date" %in% names(df_agg) && !all(is.na(df_agg$end_date))) {
        df_agg$end_date <- as.Date(
          as.POSIXct(df_agg$end_date, tz = "UTC"),
          tz = "Europe/London"
        )
      }

      df_agg
    },
    error = function(e) {
      log_event(
        glue::glue(
          "Error fetching aggregate_records for {log_label} {filter_val}: {e$message}"
        ),
        type = 2
      )
      NULL
    }
  )
}

#' Fetch all aggregate timeline records
#'
#' Retrieves all records from `[aggregate_records]` left-joined to `[users]`
#' for `lead_name`, ordered by `record_date` descending and converting
#' UTC timestamps to `Europe/London` `Date` values.
#'
#' @details
#' Queries `[aggregate_records]` and `[users]` within the schema resolved by
#' `utils_resolve_schema("db_schema_01sr")`.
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
#'   of timeline records, or `NULL` if a database connection or query error occurs:
#'   \describe{
#'     \item{`urn`}{Integer. School URN.}
#'     \item{`title`}{Character. Timeline record title.}
#'     \item{`status`}{Character. Record status.}
#'     \item{`lead`}{Integer. Lead user identifier.}
#'     \item{`lead_name`}{Character. Lead username from `[users]`.}
#'     \item{`record_date`}{Date. Record date converted to `Europe/London`.}
#'     \item{`end_date`}{Date. End date converted to `Europe/London`.}
#'     \item{`uri`}{Character. Record URI or link.}
#'     \item{`type`}{Character. Timeline record type.}
#'     \item{`trust_ref`}{Character. Trust reference code.}
#'     \item{`region`}{Character. Region name.}
#'     \item{`la`}{Character. Local authority name or code.}
#'     \item{`diocese`}{Character. Diocese name.}
#'     \item{`quality_issue_count`}{Integer. Associated quality issue count.}
#'   }
#'
#' @family timeline database functions
#' @seealso [db_timeline_get_school()], [db_timeline_get_trust()],
#'   [db_timeline_get_diocese()], [db_timeline_get_la()], [sql_manager()]
#'
#' @export
#' @examples
#' \dontrun{
#' df <- db_timeline_get_all()
#' }
db_timeline_get_all <- function(conn_name = "dit") {
  fn_name <- as.character(match.call()[[1]])
  log_event(paste("Starting", fn_name), debug = TRUE)
  on.exit(log_event(paste("Finished", fn_name)), add = TRUE)

  schema <- utils_resolve_schema("db_schema_01sr")

  tryCatch(
    {
      conn <- sql_manager(conn_name)
      on.exit(try(DBI::dbDisconnect(conn), silent = TRUE), add = TRUE)

      query <- glue::glue_sql(
        "
        SELECT
          ar.[urn],
          ar.[title],
          ar.[status],
          ar.[lead],
          u.[username] AS [lead_name],
          ar.[record_date],
          ar.[end_date],
          ar.[uri],
          ar.[type],
          ar.[trust_ref],
          ar.[region],
          ar.[la],
          ar.[diocese],
          ar.[quality_issue_count]
        FROM {`schema`}.[aggregate_records] ar
        LEFT JOIN {`schema`}.[users] u
          ON ar.[lead] = u.[user_id]
        ORDER BY ar.[record_date] DESC;
        ",
        .con = conn
      )

      df_agg <- utils_db_get_query(conn, query)
      if (is.null(df_agg) || nrow(df_agg) == 0L) {
        return(df_agg)
      }

      if ("record_date" %in% names(df_agg)) {
        df_agg$record_date <- as.Date(
          as.POSIXct(df_agg$record_date, tz = "UTC"),
          tz = "Europe/London"
        )
      }
      if ("end_date" %in% names(df_agg) && !all(is.na(df_agg$end_date))) {
        df_agg$end_date <- as.Date(
          as.POSIXct(df_agg$end_date, tz = "UTC"),
          tz = "Europe/London"
        )
      }

      df_agg
    },
    error = function(e) {
      log_event(paste0(fn_name, " failed: ", e$message), type = 2)
      NULL
    }
  )
}

#' Fetch timeline records for a school URN
#'
#' Retrieves timeline records from `[aggregate_records]` for `urn`, with an
#' option (`include_ofsted = TRUE`) to join graded inspection details from
#' `[ofsted_weekly_graded]` within a 2-day publication date window.
#'
#' @details
#' Queries `[aggregate_records]` and `[users]` within
#' `utils_resolve_schema("db_schema_01sr")`. When `include_ofsted = TRUE`,
#' queries `[ofsted_weekly_graded]` within `utils_resolve_schema("db_schema_01a")`
#' and matches Ofsted rows within 2 days of `publication_date`.
#'
#' @section Side Effects:
#' \itemize{
#'   \item Opens and closes a database connection via [sql_manager()]
#'   \item Writes debug start/completion entries and error logs via [log_event()]
#' }
#'
#' @param urn Numeric or character scalar. School URN.
#' @param include_ofsted Logical scalar. If `TRUE`, left-joins matching
#'   `[ofsted_weekly_graded]` rows for Ofsted-led records. Defaults to `FALSE`.
#' @param conn_name Character scalar. Database configuration alias passed to
#'   [sql_manager()]. Defaults to `"dit"`.
#'
#' @return A `data.frame` (or `tibble`, depending on [utils_db_get_query()])
#'   of timeline records for the school, or `NULL` on invalid input or error.
#'
#' @family timeline database functions
#' @seealso [db_timeline_get_all()], [db_timeline_get_trust()],
#'   [db_timeline_get_diocese()], [db_timeline_get_la()]
#'
#' @export
#' @examples
#' \dontrun{
#' school_tl <- db_timeline_get_school(urn = 100384L)
#' school_tl_ofsted <- db_timeline_get_school(urn = 100384L, include_ofsted = TRUE)
#' }
db_timeline_get_school <- function(
  urn,
  include_ofsted = FALSE,
  conn_name = "dit"
) {
  fn_name <- as.character(match.call()[[1]])
  log_event(paste("Starting", fn_name), debug = TRUE)
  on.exit(log_event(paste("Finished", fn_name)), add = TRUE)

  urn_int <- if (!missing(urn) && !is.null(urn)) {
    suppressWarnings(as.integer(as.character(urn)))
  } else {
    NA_integer_
  }
  if (length(urn_int) != 1L || is.na(urn_int)) {
    log_event(paste0(fn_name, " failed: invalid urn"), type = 2)
    return(NULL)
  }

  df_agg <- .db_timeline_query_by_filter(
    filter_col = "urn",
    filter_val = urn_int,
    log_label = "URN",
    conn_name = conn_name
  )
  if (is.null(df_agg) || nrow(df_agg) == 0L || !isTRUE(include_ofsted)) {
    return(df_agg)
  }

  if (!"lead" %in% names(df_agg)) {
    return(df_agg)
  }

  df_agg$lead <- gsub("(?i)ofsed", "Ofsted", df_agg$lead, perl = TRUE)
  has_ofsted <- any(tolower(trimws(df_agg$lead)) == "ofsted", na.rm = TRUE)
  if (!has_ofsted) {
    return(df_agg)
  }

  schema_01a <- utils_resolve_schema("db_schema_01a")

  tryCatch(
    {
      conn <- sql_manager(conn_name)
      on.exit(try(DBI::dbDisconnect(conn), silent = TRUE), add = TRUE)

      sql_ofsted <- glue::glue_sql(
        "
        SELECT TOP (1000)
          [urn],
          [school_name],
          [inspection_date],
          [inclusion],
          [curriculum_and_teaching],
          [achievement],
          [attendance_and_behaviour],
          [personal_development_and_wellbeing],
          [leadership_and_governance],
          [safeguarding_standards],
          [ay],
          [extract_date],
          [date_created],
          [coc],
          [publication_date]
        FROM {`schema_01a`}.[ofsted_weekly_graded]
        WHERE [urn] = {urn_int};
        ",
        .con = conn
      )

      df_ofsted <- utils_db_get_query(conn, sql_ofsted)
      if (is.null(df_ofsted) || nrow(df_ofsted) == 0L) {
        return(df_agg)
      }

      df_ofsted$publication_date <- as.Date(df_ofsted$publication_date)
      df_ofsted$inspection_date <- as.Date(df_ofsted$inspection_date)

      ofsted_rows <- df_agg |>
        dplyr::filter(tolower(trimws(lead)) == "ofsted")
      other_rows <- df_agg |>
        dplyr::filter(tolower(trimws(lead)) != "ofsted" | is.na(lead))

      if (nrow(ofsted_rows) == 0L) {
        return(df_agg)
      }

      matched_ofsted <- ofsted_rows |>
        dplyr::left_join(df_ofsted, by = "urn") |>
        dplyr::mutate(
          date_diff = abs(as.numeric(difftime(
            record_date,
            publication_date,
            units = "days"
          )))
        ) |>
        dplyr::filter(is.na(date_diff) | date_diff <= 2) |>
        dplyr::group_by(urn, record_date) |>
        dplyr::slice_min(order_by = date_diff, n = 1, with_ties = FALSE) |>
        dplyr::ungroup() |>
        dplyr::select(-date_diff)

      dplyr::bind_rows(matched_ofsted, other_rows) |>
        dplyr::arrange(record_date)
    },
    error = function(e) {
      log_event(paste0(fn_name, " Ofsted join failed: ", e$message), type = 2)
      df_agg
    }
  )
}

#' Fetch timeline records for a trust reference
#'
#' Retrieves timeline records from `[aggregate_records]` matching `trust_ref`.
#'
#' @details
#' Queries `[aggregate_records]` and `[users]` within
#' `utils_resolve_schema("db_schema_01sr")`.
#'
#' @section Side Effects:
#' \itemize{
#'   \item Opens and closes a database connection via [sql_manager()]
#'   \item Writes debug start/completion entries and error logs via [log_event()]
#' }
#'
#' @param trust_ref Character scalar. Trust reference code (e.g., `"TR00123"`).
#' @param conn_name Character scalar. Database configuration alias passed to
#'   [sql_manager()]. Defaults to `"dit"`.
#'
#' @return A `data.frame` (or `tibble`, depending on [utils_db_get_query()])
#'   of timeline records for the trust, or `NULL` on invalid input or error.
#'
#' @family timeline database functions
#' @seealso [db_timeline_get_all()], [db_timeline_get_school()],
#'   [db_timeline_get_diocese()], [db_timeline_get_la()]
#'
#' @export
#' @examples
#' \dontrun{
#' trust_tl <- db_timeline_get_trust("TR00123")
#' }
db_timeline_get_trust <- function(trust_ref, conn_name = "dit") {
  fn_name <- as.character(match.call()[[1]])
  log_event(paste("Starting", fn_name), debug = TRUE)
  on.exit(log_event(paste("Finished", fn_name)), add = TRUE)

  tref <- if (!missing(trust_ref) && !is.null(trust_ref)) {
    as.character(trust_ref)
  } else {
    NA_character_
  }
  if (length(tref) != 1L || is.na(tref) || !nzchar(trimws(tref))) {
    log_event(paste0(fn_name, " failed: invalid trust_ref"), type = 2)
    return(NULL)
  }

  .db_timeline_query_by_filter(
    filter_col = "trust_ref",
    filter_val = tref,
    log_label = "Trust",
    conn_name = conn_name
  )
}

#' Fetch timeline records for a diocese
#'
#' Retrieves timeline records from `[aggregate_records]` matching `diocese`.
#'
#' @details
#' Queries `[aggregate_records]` and `[users]` within
#' `utils_resolve_schema("db_schema_01sr")`.
#'
#' @section Side Effects:
#' \itemize{
#'   \item Opens and closes a database connection via [sql_manager()]
#'   \item Writes debug start/completion entries and error logs via [log_event()]
#' }
#'
#' @param diocese Character scalar. Diocese name (e.g., `"Diocese of London"`).
#' @param conn_name Character scalar. Database configuration alias passed to
#'   [sql_manager()]. Defaults to `"dit"`.
#'
#' @return A `data.frame` (or `tibble`, depending on [utils_db_get_query()])
#'   of timeline records for the diocese, or `NULL` on invalid input or error.
#'
#' @family timeline database functions
#' @seealso [db_timeline_get_all()], [db_timeline_get_school()],
#'   [db_timeline_get_trust()], [db_timeline_get_la()]
#'
#' @export
#' @examples
#' \dontrun{
#' dio_tl <- db_timeline_get_diocese("Diocese of London")
#' }
db_timeline_get_diocese <- function(diocese, conn_name = "dit") {
  fn_name <- as.character(match.call()[[1]])
  log_event(paste("Starting", fn_name), debug = TRUE)
  on.exit(log_event(paste("Finished", fn_name)), add = TRUE)

  dio <- if (!missing(diocese) && !is.null(diocese)) {
    as.character(diocese)
  } else {
    NA_character_
  }
  if (length(dio) != 1L || is.na(dio) || !nzchar(trimws(dio))) {
    log_event(paste0(fn_name, " failed: invalid diocese"), type = 2)
    return(NULL)
  }

  .db_timeline_query_by_filter(
    filter_col = "diocese",
    filter_val = dio,
    log_label = "Diocese",
    conn_name = conn_name
  )
}

#' Fetch timeline records for a local authority
#'
#' Retrieves timeline records from `[aggregate_records]` matching `la`.
#'
#' @details
#' Queries `[aggregate_records]` and `[users]` within
#' `utils_resolve_schema("db_schema_01sr")`.
#'
#' @section Side Effects:
#' \itemize{
#'   \item Opens and closes a database connection via [sql_manager()]
#'   \item Writes debug start/completion entries and error logs via [log_event()]
#' }
#'
#' @param la Character scalar. Local authority name or code (e.g., `"Camden"`).
#' @param conn_name Character scalar. Database configuration alias passed to
#'   [sql_manager()]. Defaults to `"dit"`.
#'
#' @return A `data.frame` (or `tibble`, depending on [utils_db_get_query()])
#'   of timeline records for the local authority, or `NULL` on invalid input or error.
#'
#' @family timeline database functions
#' @seealso [db_timeline_get_all()], [db_timeline_get_school()],
#'   [db_timeline_get_trust()], [db_timeline_get_diocese()]
#'
#' @export
#' @examples
#' \dontrun{
#' la_tl <- db_timeline_get_la("Camden")
#' }
db_timeline_get_la <- function(la, conn_name = "dit") {
  fn_name <- as.character(match.call()[[1]])
  log_event(paste("Starting", fn_name), debug = TRUE)
  on.exit(log_event(paste("Finished", fn_name)), add = TRUE)

  la_val <- if (!missing(la) && !is.null(la)) {
    as.character(la)
  } else {
    NA_character_
  }
  if (length(la_val) != 1L || is.na(la_val) || !nzchar(trimws(la_val))) {
    log_event(paste0(fn_name, " failed: invalid la"), type = 2)
    return(NULL)
  }

  .db_timeline_query_by_filter(
    filter_col = "la",
    filter_val = la_val,
    log_label = "Local Authority",
    conn_name = conn_name
  )
}
