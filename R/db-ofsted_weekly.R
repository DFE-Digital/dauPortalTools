# ==============================================================================
# File: R/db-ofsted-weekly.R
# Purpose: Database query functions for Ofsted Weekly inspection data
#
# Functions:
#   - db_ofsted_weekly_get_all() : Fetch all graded Ofsted weekly inspection records
#   - db_ofsted_weekly_get_record() : Fetch latest/anchored graded inspection for a URN
#   - db_ofsted_weekly_get_shj_inspection() : Fetch Single Headline Judgement record for a URN
#   - db_ofsted_weekly_get_sj_inspection() : Fetch pre-09/25 Sub-Judgements record for a URN
#
# Dependencies: DBI, glue, internal
# ==============================================================================

#' Fetch all Ofsted weekly graded inspection records
#'
#' Retrieves rows from `[ofsted_weekly_graded]` within the schema resolved by
#' `utils_resolve_schema("db_schema_01sr")`, ordered by `first_publication_date`
#' and `inspection_date` descending.
#'
#' @details
#' Queries `[ofsted_weekly_graded]` within `utils_resolve_schema("db_schema_01sr")`.
#' Casts `urn` as integer via `TRY_CAST()`.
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
#'   of graded inspection records, or `NULL` if a database connection or query
#'   error occurs:
#'   \describe{
#'     \item{`urn`}{Integer. School URN.}
#'     \item{`school_name`}{Character. School name.}
#'     \item{`inspection_date`}{Date or POSIXct. Inspection date.}
#'     \item{`publication_date`}{Date or POSIXct. Publication date.}
#'     \item{`first_publication_date`}{Date or POSIXct. First publication date.}
#'     \item{`inclusion`}{Character. Inclusion judgement.}
#'     \item{`curriculum_and_teaching`}{Character. Curriculum and teaching judgement.}
#'     \item{`achievement`}{Character. Achievement judgement.}
#'     \item{`attendance_and_behaviour`}{Character. Attendance and behaviour judgement.}
#'     \item{`personal_development_and_wellbeing`}{Character. Personal development and well-being judgement.}
#'     \item{`leadership_and_governance`}{Character. Leadership and governance judgement.}
#'     \item{`safeguarding_standards`}{Character. Safeguarding standards judgement.}
#'     \item{`coc`}{Character. Category of concern.}
#'     \item{`extract_date`}{Date or POSIXct. Extract date.}
#'     \item{`created_by`}{Character or integer. Creator identifier.}
#'     \item{`created_on`}{POSIXct. Timestamp when created.}
#'     \item{`updated_by`}{Character or integer. Updater identifier.}
#'     \item{`updated_on`}{POSIXct. Timestamp when last updated.}
#'   }
#'
#' @family ofsted_weekly database functions
#' @seealso [db_ofsted_weekly_get_record()], [db_ofsted_weekly_get_shj_inspection()],
#'   [db_ofsted_weekly_get_sj_inspection()], [sql_manager()]
#'
#' @export
#' @examples
#' \dontrun{
#' df <- db_ofsted_weekly_get_all()
#' }
db_ofsted_weekly_get_all <- function(conn_name = "dit") {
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
          TRY_CAST([urn] AS INT) AS [urn],
          [school_name],
          [inspection_date],
          [publication_date],
          [first_publication_date],
          [inclusion],
          [curriculum_and_teaching],
          [achievement],
          [attendance_and_behaviour],
          [personal_development_and_wellbeing],
          [leadership_and_governance],
          [safeguarding_standards],
          [coc],
          [extract_date],
          [created_by],
          [created_on],
          [updated_by],
          [updated_on]
        FROM {`schema`}.[ofsted_weekly_graded]
        ORDER BY [first_publication_date] DESC, [inspection_date] DESC;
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

#' Fetch latest or publication-anchored graded Ofsted inspection for a URN
#'
#' Retrieves a single graded inspection row from `[ofsted_weekly_graded]` for
#' `urn`, either returning the most recent record (`publication_date = NULL`)
#' or matching within 2 days of `publication_date`.
#'
#' @details
#' Queries `[ofsted_weekly_graded]` within `utils_resolve_schema("db_schema_01sr")`.
#' When `publication_date` is supplied, filters to rows where the absolute day
#' difference against `[first_publication_date]` is 2 days or less and orders by
#' closest match ascending.
#'
#' @section Side Effects:
#' \itemize{
#'   \item Opens and closes a database connection via [sql_manager()]
#'   \item Writes debug start/completion entries and error logs via [log_event()]
#' }
#'
#' @param urn Numeric or character scalar. School URN.
#' @param publication_date Optional `Date` or character scalar (`"YYYY-MM-DD"`).
#'   Anchors lookup to a specific inspection publication date. Defaults to `NULL`.
#' @param conn_name Character scalar. Database configuration alias passed to
#'   [sql_manager()]. Defaults to `"dit"`.
#'
#' @return A single-row `data.frame` (or `tibble`, depending on
#'   [utils_db_get_query()]), or `NULL` on invalid input or database error:
#'   \describe{
#'     \item{`urn`}{Integer. School URN.}
#'     \item{`school_name`}{Character. School name.}
#'     \item{`inspection_date`}{Date or POSIXct. Inspection date.}
#'     \item{`publication_date`}{Date or POSIXct. Publication date.}
#'     \item{`first_publication_date`}{Date or POSIXct. First publication date.}
#'     \item{`inclusion`}{Character. Inclusion judgement.}
#'     \item{`curriculum_and_teaching`}{Character. Curriculum and teaching judgement.}
#'     \item{`achievement`}{Character. Achievement judgement.}
#'     \item{`attendance_and_behaviour`}{Character. Attendance and behaviour judgement.}
#'     \item{`personal_development_and_wellbeing`}{Character. Personal development and well-being judgement.}
#'     \item{`leadership_and_governance`}{Character. Leadership and governance judgement.}
#'     \item{`safeguarding_standards`}{Character. Safeguarding standards judgement.}
#'     \item{`coc`}{Character. Category of concern.}
#'     \item{`extract_date`}{Date or POSIXct. Extract date.}
#'     \item{`created_by`}{Character or integer. Creator identifier.}
#'     \item{`created_on`}{POSIXct. Timestamp when created.}
#'     \item{`updated_by`}{Character or integer. Updater identifier.}
#'     \item{`updated_on`}{POSIXct. Timestamp when last updated.}
#'   }
#'
#' @family ofsted_weekly database functions
#' @seealso [db_ofsted_weekly_get_all()], [db_ofsted_weekly_get_shj_inspection()],
#'   [db_ofsted_weekly_get_sj_inspection()]
#'
#' @export
#' @examples
#' \dontrun{
#' rec <- db_ofsted_weekly_get_record(urn = 100001L)
#' }
db_ofsted_weekly_get_record <- function(
  urn,
  publication_date = NULL,
  conn_name = "dit"
) {
  fn_name <- as.character(match.call()[[1]])
  log_event(paste("Starting", fn_name), debug = TRUE)
  on.exit(log_event(paste("Finished", fn_name)), add = TRUE)

  urn_val <- if (!missing(urn) && !is.null(urn)) {
    suppressWarnings(as.integer(as.character(urn)))
  } else {
    NA_integer_
  }
  if (length(urn_val) != 1L || is.na(urn_val)) {
    log_event(paste0(fn_name, " failed: invalid urn"), type = 2)
    return(NULL)
  }

  pub_date <- if (
    !is.null(publication_date) &&
      length(publication_date) == 1L &&
      !is.na(publication_date)
  ) {
    as.character(publication_date)
  } else {
    NULL
  }

  schema <- utils_resolve_schema("db_schema_01sr")

  tryCatch(
    {
      conn <- sql_manager(conn_name)
      on.exit(try(DBI::dbDisconnect(conn), silent = TRUE), add = TRUE)

      query <- if (is.null(pub_date)) {
        glue::glue_sql(
          "
          SELECT TOP (1)
            TRY_CAST([urn] AS INT) AS [urn],
            [school_name],
            [inspection_date],
            [publication_date],
            [first_publication_date],
            [inclusion],
            [curriculum_and_teaching],
            [achievement],
            [attendance_and_behaviour],
            [personal_development_and_wellbeing],
            [leadership_and_governance],
            [safeguarding_standards],
            [coc],
            [extract_date],
            [created_by],
            [created_on],
            [updated_by],
            [updated_on]
          FROM {`schema`}.[ofsted_weekly_graded]
          WHERE [urn] = {urn_val}
          ORDER BY [first_publication_date] DESC, [inspection_date] DESC;
          ",
          .con = conn
        )
      } else {
        glue::glue_sql(
          "
          SELECT TOP (1)
            TRY_CAST([urn] AS INT) AS [urn],
            [school_name],
            [inspection_date],
            [publication_date],
            [first_publication_date],
            [inclusion],
            [curriculum_and_teaching],
            [achievement],
            [attendance_and_behaviour],
            [personal_development_and_wellbeing],
            [leadership_and_governance],
            [safeguarding_standards],
            [coc],
            [extract_date],
            [created_by],
            [created_on],
            [updated_by],
            [updated_on]
          FROM {`schema`}.[ofsted_weekly_graded]
          WHERE [urn] = {urn_val}
            AND ABS(DATEDIFF(day, [first_publication_date], {pub_date})) <= 2
          ORDER BY ABS(DATEDIFF(day, [first_publication_date], {pub_date})) ASC;
          ",
          .con = conn
        )
      }

      utils_db_get_query(conn, query)
    },
    error = function(e) {
      log_event(paste0(fn_name, " failed: ", e$message), type = 2)
      NULL
    }
  )
}

#' Fetch Ofsted Single Headline Judgement (SHJ) record for a URN
#'
#' Retrieves a single row from `[ofsted_weekly_published]` for `urn`, either
#' returning the most recent published record or matching within 5 days of
#' `publication_date`.
#'
#' @details
#' Queries `[ofsted_weekly_published]` within `utils_resolve_schema("db_schema_01a")`
#' and converts `inspection_date` and `published_date` to `Date` when rows are
#' returned.
#'
#' @section Side Effects:
#' \itemize{
#'   \item Opens and closes a database connection via [sql_manager()]
#'   \item Writes debug start/completion entries and error logs via [log_event()]
#' }
#'
#' @param urn Numeric or character scalar. School URN.
#' @param publication_date Optional `Date` or character scalar. Anchors lookup to
#'   a publication date within 5 days. Defaults to `NULL`.
#' @param conn_name Character scalar. Database configuration alias passed to
#'   [sql_manager()]. Defaults to `"dit"`.
#'
#' @return A single-row `data.frame` (or `tibble`, depending on
#'   [utils_db_get_query()]), or `NULL` on invalid input or database error:
#'   \describe{
#'     \item{`inspection_id`}{Integer or character. Inspection identifier.}
#'     \item{`urn`}{Integer. School URN.}
#'     \item{`school_name`}{Character. School name.}
#'     \item{`la`}{Character. Local authority name.}
#'     \item{`region`}{Character. Region name.}
#'     \item{`inspection_date`}{Date. Inspection date.}
#'     \item{`overall_effectiveness`}{Character. Overall effectiveness judgement.}
#'     \item{`category_of_concern`}{Character. Category of concern.}
#'     \item{`safeguarding_effective`}{Character. Safeguarding effectiveness status.}
#'     \item{`event_type`}{Character. Inspection event type.}
#'     \item{`school_ofsted_link`}{Character. Ofsted report URL.}
#'     \item{`school_type`}{Character. School type.}
#'     \item{`phase`}{Character. Education phase.}
#'     \item{`published_date`}{Date. Publication date.}
#'   }
#'
#' @family ofsted_weekly database functions
#' @seealso [db_ofsted_weekly_get_all()], [db_ofsted_weekly_get_record()],
#'   [db_ofsted_weekly_get_sj_inspection()]
#'
#' @export
#' @examples
#' \dontrun{
#' shj <- db_ofsted_weekly_get_shj_inspection(urn = 100001L)
#' }
db_ofsted_weekly_get_shj_inspection <- function(
  urn,
  publication_date = NULL,
  conn_name = "dit"
) {
  fn_name <- as.character(match.call()[[1]])
  log_event(paste("Starting", fn_name), debug = TRUE)
  on.exit(log_event(paste("Finished", fn_name)), add = TRUE)

  urn_val <- if (!missing(urn) && !is.null(urn)) {
    suppressWarnings(as.integer(as.character(urn)))
  } else {
    NA_integer_
  }
  if (length(urn_val) != 1L || is.na(urn_val)) {
    log_event(paste0(fn_name, " failed: invalid urn"), type = 2)
    return(NULL)
  }

  pub_date <- if (
    !is.null(publication_date) &&
      length(publication_date) == 1L &&
      !is.na(publication_date)
  ) {
    as.character(publication_date)
  } else {
    NULL
  }

  schema <- utils_resolve_schema("db_schema_01a")

  tryCatch(
    {
      conn <- sql_manager(conn_name)
      on.exit(try(DBI::dbDisconnect(conn), silent = TRUE), add = TRUE)

      query <- if (is.null(pub_date)) {
        glue::glue_sql(
          "
          SELECT TOP (1)
            [inspection_id],
            TRY_CAST([urn] AS INT) AS [urn],
            [school_name],
            [la],
            [region],
            [inspection_date],
            [overall_effectiveness],
            [category_of_concern],
            [safeguarding_effective],
            [event_type],
            [school_ofsted_link],
            [school_type],
            [phase],
            [published_date]
          FROM {`schema`}.[ofsted_weekly_published]
          WHERE [urn] = {urn_val}
          ORDER BY [published_date] DESC, [inspection_date] DESC;
          ",
          .con = conn
        )
      } else {
        glue::glue_sql(
          "
          SELECT TOP (1)
            [inspection_id],
            TRY_CAST([urn] AS INT) AS [urn],
            [school_name],
            [la],
            [region],
            [inspection_date],
            [overall_effectiveness],
            [category_of_concern],
            [safeguarding_effective],
            [event_type],
            [school_ofsted_link],
            [school_type],
            [phase],
            [published_date]
          FROM {`schema`}.[ofsted_weekly_published]
          WHERE [urn] = {urn_val}
            AND ABS(DATEDIFF(day, [published_date], {pub_date})) <= 5
          ORDER BY ABS(DATEDIFF(day, [published_date], {pub_date})) ASC;
          ",
          .con = conn
        )
      }

      df <- utils_db_get_query(conn, query)
      if (!is.null(df) && nrow(df) > 0L) {
        if ("inspection_date" %in% names(df)) {
          df$inspection_date <- as.Date(df$inspection_date)
        }
        if ("published_date" %in% names(df)) {
          df$published_date <- as.Date(df$published_date)
        }
      }
      df
    },
    error = function(e) {
      log_event(paste0(fn_name, " failed: ", e$message), type = 2)
      NULL
    }
  )
}

#' Fetch Ofsted Sub-Judgements (SJ) record (pre-09/25 interim format) for a URN
#'
#' Retrieves a single row from `[ofsted_weekly_graded_pre0925]` for `urn`,
#' either returning the most recent published record or matching within 5 days
#' of `publication_date`.
#'
#' @details
#' Queries `[ofsted_weekly_graded_pre0925]` within
#' `utils_resolve_schema("db_schema_01a")` and converts `inspection_date` and
#' `published_date` to `Date` when rows are returned.
#'
#' @section Side Effects:
#' \itemize{
#'   \item Opens and closes a database connection via [sql_manager()]
#'   \item Writes debug start/completion entries and error logs via [log_event()]
#' }
#'
#' @param urn Numeric or character scalar. School URN.
#' @param publication_date Optional `Date` or character scalar. Anchors lookup to
#'   a publication date within 5 days. Defaults to `NULL`.
#' @param conn_name Character scalar. Database configuration alias passed to
#'   [sql_manager()]. Defaults to `"dit"`.
#'
#' @return A single-row `data.frame` (or `tibble`, depending on
#'   [utils_db_get_query()]), or `NULL` on invalid input or database error:
#'   \describe{
#'     \item{`inspection_id`}{Integer or character. Inspection identifier.}
#'     \item{`urn`}{Integer. School URN.}
#'     \item{`school_name`}{Character. School name.}
#'     \item{`la`}{Character. Local authority name.}
#'     \item{`region`}{Character. Region name.}
#'     \item{`inspection_date`}{Date. Inspection date.}
#'     \item{`quality_of_education`}{Character. Quality of education judgement.}
#'     \item{`behaviour_and_attitudes`}{Character. Behaviour and attitudes judgement.}
#'     \item{`personal_development`}{Character. Personal development judgement.}
#'     \item{`effectiveness_of_leadership_and_management`}{Character. Leadership and management judgement.}
#'     \item{`category_of_concern`}{Character. Category of concern.}
#'     \item{`safeguarding_effective`}{Character. Safeguarding effectiveness status.}
#'     \item{`event_type`}{Character. Inspection event type.}
#'     \item{`school_ofsted_link`}{Character. Ofsted report URL.}
#'     \item{`published_date`}{Date. Publication date.}
#'   }
#'
#' @family ofsted_weekly database functions
#' @seealso [db_ofsted_weekly_get_all()], [db_ofsted_weekly_get_record()],
#'   [db_ofsted_weekly_get_shj_inspection()]
#'
#' @export
#' @examples
#' \dontrun{
#' sj <- db_ofsted_weekly_get_sj_inspection(urn = 100001L)
#' }
db_ofsted_weekly_get_sj_inspection <- function(
  urn,
  publication_date = NULL,
  conn_name = "dit"
) {
  fn_name <- as.character(match.call()[[1]])
  log_event(paste("Starting", fn_name), debug = TRUE)
  on.exit(log_event(paste("Finished", fn_name)), add = TRUE)

  urn_val <- if (!missing(urn) && !is.null(urn)) {
    suppressWarnings(as.integer(as.character(urn)))
  } else {
    NA_integer_
  }
  if (length(urn_val) != 1L || is.na(urn_val)) {
    log_event(paste0(fn_name, " failed: invalid urn"), type = 2)
    return(NULL)
  }

  pub_date <- if (
    !is.null(publication_date) &&
      length(publication_date) == 1L &&
      !is.na(publication_date)
  ) {
    as.character(publication_date)
  } else {
    NULL
  }

  schema <- utils_resolve_schema("db_schema_01a")

  tryCatch(
    {
      conn <- sql_manager(conn_name)
      on.exit(try(DBI::dbDisconnect(conn), silent = TRUE), add = TRUE)

      query <- if (is.null(pub_date)) {
        glue::glue_sql(
          "
          SELECT TOP (1)
            [inspection_id],
            TRY_CAST([urn] AS INT) AS [urn],
            [school_name],
            [la],
            [region],
            [inspection_date],
            [quality_of_education],
            [behaviour_and_attitudes],
            [personal_development],
            [effectiveness_of_leadership_and_management],
            [category_of_concern],
            [safeguarding_effective],
            [event_type],
            [school_ofsted_link],
            [published_date]
          FROM {`schema`}.[ofsted_weekly_graded_pre0925]
          WHERE [urn] = {urn_val}
          ORDER BY [published_date] DESC, [inspection_date] DESC;
          ",
          .con = conn
        )
      } else {
        glue::glue_sql(
          "
          SELECT TOP (1)
            [inspection_id],
            TRY_CAST([urn] AS INT) AS [urn],
            [school_name],
            [la],
            [region],
            [inspection_date],
            [quality_of_education],
            [behaviour_and_attitudes],
            [personal_development],
            [effectiveness_of_leadership_and_management],
            [category_of_concern],
            [safeguarding_effective],
            [event_type],
            [school_ofsted_link],
            [published_date]
          FROM {`schema`}.[ofsted_weekly_graded_pre0925]
          WHERE [urn] = {urn_val}
            AND ABS(DATEDIFF(day, [published_date], {pub_date})) <= 5
          ORDER BY ABS(DATEDIFF(day, [published_date], {pub_date})) ASC;
          ",
          .con = conn
        )
      }

      df <- utils_db_get_query(conn, query)
      if (!is.null(df) && nrow(df) > 0L) {
        if ("inspection_date" %in% names(df)) {
          df$inspection_date <- as.Date(df$inspection_date)
        }
        if ("published_date" %in% names(df)) {
          df$published_date <- as.Date(df$published_date)
        }
      }
      df
    },
    error = function(e) {
      log_event(paste0(fn_name, " failed: ", e$message), type = 2)
      NULL
    }
  )
}
