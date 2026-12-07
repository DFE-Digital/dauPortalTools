# ==============================================================================
# File: R/db-quality.R
# Purpose: Database query, ETL reconciliation, and logging functions for Data
#          Quality checks
#
# Query & Dashboard Functions:
#   - db_quality_get_all()               : Fetch all active quality issues
#   - db_quality_get_data()              : Fetch quality issues for an app
#   - db_quality_get_dashboard_records() : Fetch active issues for dashboard
#   - db_quality_get_live_issues()       : Fetch live issues with check metadata
#   - db_quality_get_checks_with_logs()  : Fetch active checks with latest log
#
# ETL & Logging Functions:
#   - db_quality_pull_existing()         : Pull existing quality_list records
#   - db_quality_update_existing()       : Refresh last_checked for still-open IDs
#   - db_quality_insert_new()            : Insert new failing records
#   - db_quality_close_resolved()        : Close resolved quality_list records
#   - db_quality_insert_log()            : Record a quality check execution summary
#   - db_quality_run_check()             : Run SQL check, reconcile, and log
#
# Dependencies: DBI, dplyr, glue, internal
# ==============================================================================

# --- Query & Dashboard Functions ----------------------------------------------

#' Fetch all unresolved quality issue records
#'
#' Retrieves all active, unresolved quality issue records (`quality_status = 0`)
#' across all applications from `[quality_list]`, joined to `[quality_check]`
#' for issue definitions.
#'
#' @param conn_name Character scalar. Database configuration alias passed to
#'   [sql_manager()]. Defaults to `"dit"`.
#'
#' @return A `data.frame` of active quality issues, or `NULL` on error.
#' @family quality database functions
#' @export
db_quality_get_all <- function(conn_name = "dit") {
  fn_name <- "db_quality_get_all"
  log_event(paste("Starting", fn_name), debug = TRUE)
  on.exit(log_event(paste("Finished", fn_name)), add = TRUE)

  schema <- utils_resolve_schema("db_schema_01a")

  tryCatch(
    {
      conn <- sql_manager(conn_name)
      on.exit(try(DBI::dbDisconnect(conn), silent = TRUE), add = TRUE)

      query <- glue::glue_sql(
        "
        SELECT
          l.[record_id],
          l.[app_id],
          l.[urn],
          l.[region],
          l.[with_rcs],
          c.[quality_name]        AS [quality_concern],
          c.[quality_description] AS [description],
          l.[date_created]        AS [date_identified],
          l.[last_checked]        AS [last_reviewed]
        FROM {`schema`}.[quality_list] l
        LEFT JOIN {`schema`}.[quality_check] c
          ON c.[quality_check_id] = l.[error_id]
        WHERE l.[quality_status] = 0;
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

#' Fetch quality issue records for an application
#'
#' Returns quality issues for the target application, optionally filtered by
#' `record_id` and/or `open_only` (`quality_status = 0`).
#'
#' @param record Optional integer scalar. Record ID filter.
#' @param app_id Integer scalar. Application ID scope. Defaults to
#'   [utils_get_app_id()].
#' @param open_only Logical scalar. If `TRUE` (default), returns only unresolved
#'   records (`quality_status = 0`). If `FALSE`, returns closed records
#'   (`quality_status = 1`).
#' @param conn_name Character scalar. Database alias passed to [sql_manager()].
#'   Defaults to `"dit"`.
#'
#' @return A `data.frame` of quality issue records, or `NULL` on error.
#' @family quality database functions
#' @export
db_quality_get_data <- function(
  record = NULL,
  app_id = utils_get_app_id(),
  open_only = TRUE,
  conn_name = "dit"
) {
  fn_name <- "db_quality_get_data"
  log_event(paste("Starting", fn_name), debug = TRUE)
  on.exit(log_event(paste("Finished", fn_name)), add = TRUE)

  aid <- suppressWarnings(as.integer(app_id))
  if (length(aid) != 1L || is.na(aid)) {
    log_event(paste0(fn_name, " failed: invalid app_id"), type = 2)
    return(NULL)
  }

  rec_id <- NULL
  if (!is.null(record)) {
    rec_id <- suppressWarnings(as.integer(record))
    if (length(rec_id) != 1L || is.na(rec_id)) {
      log_event(paste0(fn_name, " failed: invalid record"), type = 2)
      return(NULL)
    }
  }

  status_val <- if (isTRUE(open_only)) 0L else 1L
  schema <- utils_resolve_schema("db_schema_01a")

  tryCatch(
    {
      conn <- sql_manager(conn_name)
      on.exit(try(DBI::dbDisconnect(conn), silent = TRUE), add = TRUE)

      record_filter <- if (!is.null(rec_id)) {
        glue::glue_sql("AND l.[record_id] = {rec_id}", .con = conn)
      } else {
        DBI::SQL("")
      }

      query <- glue::glue_sql(
        "
        SELECT
          c.[quality_name]        AS [quality_concern],
          c.[quality_description] AS [description],
          l.[date_created]        AS [date_identified],
          l.[last_checked]        AS [last_reviewed]
        FROM {`schema`}.[quality_list] l
        LEFT JOIN {`schema`}.[quality_check] c
          ON c.[quality_check_id] = l.[error_id]
        WHERE l.[app_id] = {aid}
          AND l.[quality_status] = {status_val}
          {record_filter};
        ",
        .con = conn
      )

      res <- utils_db_get_query(conn, query)
      log_event(
        glue::glue("{fn_name} retrieved {nrow(res)} row(s) (app_id = {aid})"),
        debug = TRUE
      )
      res
    },
    error = function(e) {
      log_event(paste0(fn_name, " failed: ", e$message), type = 2)
      NULL
    }
  )
}

#' Fetch quality issues for dashboard display
#'
#' Fetches active, unresolved quality issues (`quality_status = 0`) including
#' URN, geographic region, and application/record identifiers.
#'
#' @param app_id Optional integer scalar. Application identifier filter. If
#'   `NULL` (default), returns active issues across all apps.
#' @param conn_name Character scalar. Database alias passed to [sql_manager()].
#'   Defaults to `"dit"`.
#'
#' @return A `data.frame` with 6 columns, or `NULL` on error.
#' @family quality database functions
#' @export
db_quality_get_dashboard_records <- function(app_id = NULL, conn_name = "dit") {
  fn_name <- "db_quality_get_dashboard_records"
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

  schema <- utils_resolve_schema("db_schema_01a")

  tryCatch(
    {
      conn <- sql_manager(conn_name)
      on.exit(try(DBI::dbDisconnect(conn), silent = TRUE), add = TRUE)

      app_filter <- if (!is.null(aid)) {
        glue::glue_sql("AND l.[app_id] = {aid}", .con = conn)
      } else {
        DBI::SQL("")
      }

      query <- glue::glue_sql(
        "
        SELECT
          l.[urn]                 AS [urn],
          l.[region]              AS [region],
          c.[quality_description] AS [quality_issue],
          l.[app_id]              AS [app_id],
          l.[record_id]           AS [record_id],
          l.[with_rcs]            AS [with_rcs]
        FROM {`schema`}.[quality_list] l
        LEFT JOIN {`schema`}.[quality_check] c
          ON c.[quality_check_id] = l.[error_id]
        WHERE l.[quality_status] = 0
          {app_filter};
        ",
        .con = conn
      )

      res <- utils_db_get_query(conn, query)
      log_event(
        glue::glue("{fn_name} retrieved {nrow(res)} row(s)"),
        debug = TRUE
      )
      res
    },
    error = function(e) {
      log_event(paste0(fn_name, " failed: ", e$message), type = 2)
      NULL
    }
  )
}

#' Fetch Live Quality Issues Joined with Check Metadata
#'
#' Queries `[quality_list]` where `quality_status = 0 OR NULL` for the target
#' `app_id`, left-joined to `[quality_check]` for `quality_name`.
#'
#' @param app_id Integer scalar. Defaults to [utils_get_app_id()].
#' @param conn_name Character scalar. Database alias passed to [sql_manager()].
#'   Defaults to `"dit"`.
#'
#' @return A `data.frame` of unresolved quality issue records, or `NULL` on error.
#' @family quality database functions
#' @export
db_quality_get_live_issues <- function(
  app_id = utils_get_app_id(),
  conn_name = "dit"
) {
  fn_name <- "db_quality_get_live_issues"
  log_event(paste("Starting", fn_name), debug = TRUE)
  on.exit(log_event(paste("Finished", fn_name)), add = TRUE)

  aid_int <- suppressWarnings(as.integer(app_id))
  if (length(aid_int) != 1L || is.na(aid_int)) {
    log_event(paste0(fn_name, " failed: invalid app_id"), type = 2)
    return(NULL)
  }

  schema_aidt <- utils_resolve_schema("db_schema_01a")

  tryCatch(
    {
      conn <- sql_manager(conn_name)
      on.exit(try(DBI::dbDisconnect(conn), silent = TRUE), add = TRUE)

      query <- glue::glue_sql(
        "
        SELECT
          ql.[quality_id],
          ql.[app_id],
          ql.[record_id],
          ql.[error_id],
          qc.[quality_name],
          qc.[quality_name] AS [quality_issue],
          ql.[region],
          ql.[quality_status],
          ql.[date_created],
          ql.[last_checked],
          ql.[username],
          ql.[with_rcs],
          ql.[urn]
        FROM {`schema_aidt`}.[quality_list] ql
        LEFT JOIN {`schema_aidt`}.[quality_check] qc
          ON ql.[error_id] = qc.[quality_check_id]
        WHERE ql.[app_id] = {aid_int}
          AND (ql.[quality_status] = 0 OR ql.[quality_status] IS NULL)
        ORDER BY ql.[date_created] DESC;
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

#' Fetch Active Quality Check Definitions Joined with Latest Run Log
#'
#' Retrieves all active rules from `[quality_check]` for `app_id` alongside
#' their most recent execution entry in `[quality_check_log]`.
#'
#' @param app_id Integer scalar. Defaults to [utils_get_app_id()].
#' @param conn_name Character scalar. Database alias passed to [sql_manager()].
#'   Defaults to `"dit"`.
#'
#' @return A `data.frame` of check definitions and latest run telemetry, or
#'   `NULL` on error.
#' @family quality database functions
#' @export
db_quality_get_checks_with_logs <- function(
  app_id = utils_get_app_id(),
  conn_name = "dit"
) {
  fn_name <- "db_quality_get_checks_with_logs"
  log_event(paste("Starting", fn_name), debug = TRUE)
  on.exit(log_event(paste("Finished", fn_name)), add = TRUE)

  aid_int <- suppressWarnings(as.integer(app_id))
  if (length(aid_int) != 1L || is.na(aid_int)) {
    log_event(paste0(fn_name, " failed: invalid app_id"), type = 2)
    return(NULL)
  }

  schema_aidt <- utils_resolve_schema("db_schema_01a")

  tryCatch(
    {
      conn <- sql_manager(conn_name)
      on.exit(try(DBI::dbDisconnect(conn), silent = TRUE), add = TRUE)

      query <- glue::glue_sql(
        "
        WITH LatestLog AS (
          SELECT
            [quality_check_id],
            [last_run],
            [new_issues],
            [closed_issues],
            [live_issues],
            ROW_NUMBER() OVER (
              PARTITION BY [quality_check_id]
              ORDER BY [last_run] DESC, [quality_check_log_id] DESC
            ) AS [rn]
          FROM {`schema_aidt`}.[quality_check_log]
        )
        SELECT
          qc.[quality_check_id],
          qc.[quality_name],
          CAST(qc.[quality_description] AS NVARCHAR(MAX))        AS [quality_description],
          CAST(qc.[quality_check_steps] AS NVARCHAR(MAX))        AS [quality_check_steps],
          CAST(qc.[quality_check_justification] AS NVARCHAR(MAX)) AS [quality_check_justification],
          qc.[app_id],
          qc.[check_active],
          qc.[github_file],
          ll.[last_run],
          ll.[new_issues],
          ll.[closed_issues],
          ll.[live_issues]
        FROM {`schema_aidt`}.[quality_check] qc
        LEFT JOIN LatestLog ll
          ON qc.[quality_check_id] = ll.[quality_check_id]
         AND ll.[rn] = 1
        WHERE qc.[app_id] = {aid_int}
          AND qc.[check_active] = 1
        ORDER BY qc.[quality_check_id] ASC;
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

# --- ETL Reconciliation & Logging Functions -----------------------------------

#' Pull Existing Quality List Records for Reconciliation
#'
#' Retrieves records from `[quality_list]` for a given `app_id` and optional
#' `error_id` (`quality_check_id`), filtering to open issues (`quality_status = 0`)
#' by default.
#'
#' @param app_id Integer scalar. Target application ID. Defaults to
#'   [utils_get_app_id()].
#' @param error_id Optional integer scalar. Quality check ID (`error_id`) to
#'   filter by. If `NULL`, returns records across all checks for `app_id`.
#' @param open_only Logical scalar. If `TRUE` (default), returns only open issues
#'   (`quality_status = 0 OR quality_status IS NULL`). If `FALSE`, returns all
#'   rows matching the scope.
#' @param conn_name Character scalar. Database alias passed to [sql_manager()].
#'   Defaults to `"dit"`.
#'
#' @return A `data.frame` of existing `quality_list` rows, or `NULL` on error.
#' @family quality database functions
#' @export
db_quality_pull_existing <- function(
  app_id = utils_get_app_id(),
  error_id = NULL,
  open_only = TRUE,
  conn_name = "dit"
) {
  fn_name <- "db_quality_pull_existing"
  log_event(paste("Starting", fn_name), debug = TRUE)
  on.exit(log_event(paste("Finished", fn_name)), add = TRUE)

  aid <- suppressWarnings(as.integer(app_id))
  if (length(aid) != 1L || is.na(aid)) {
    log_event(paste0(fn_name, " failed: invalid app_id"), type = 2)
    return(NULL)
  }

  eid <- NULL
  if (!is.null(error_id)) {
    eid <- suppressWarnings(as.integer(error_id))
    if (length(eid) != 1L || is.na(eid)) {
      log_event(paste0(fn_name, " failed: invalid error_id"), type = 2)
      return(NULL)
    }
  }

  schema <- utils_resolve_schema("db_schema_01a")

  tryCatch(
    {
      conn <- sql_manager(conn_name)
      on.exit(try(DBI::dbDisconnect(conn), silent = TRUE), add = TRUE)

      error_filter <- if (!is.null(eid)) {
        glue::glue_sql("AND [error_id] = {eid}", .con = conn)
      } else {
        DBI::SQL("")
      }

      status_filter <- if (isTRUE(open_only)) {
        DBI::SQL("AND ([quality_status] = 0 OR [quality_status] IS NULL)")
      } else {
        DBI::SQL("")
      }

      query <- glue::glue_sql(
        "
        SELECT
          [quality_id],
          [app_id],
          [record_id],
          [error_id],
          [urn],
          [region],
          [with_rcs],
          [quality_status],
          [date_created],
          [last_checked],
          [username]
        FROM {`schema`}.[quality_list]
        WHERE [app_id] = {aid}
          {error_filter}
          {status_filter};
        ",
        .con = conn
      )

      res <- utils_db_get_query(conn, query)
      log_event(
        glue::glue("{fn_name} pulled {nrow(res)} existing row(s)"),
        debug = TRUE
      )
      res
    },
    error = function(e) {
      log_event(paste0(fn_name, " failed: ", e$message), type = 2)
      NULL
    }
  )
}

#' Update Still-Active Quality Records (`last_checked` & `quality_status = 0`)
#'
#' Updates `last_checked = SYSUTCDATETIME()` and ensures `quality_status = 0`
#' for `quality_id`s that are still failing in the current check run.
#'
#' @param quality_ids Integer/numeric vector of `quality_id` primary keys to
#'   refresh.
#' @param conn_name Character scalar. Database alias passed to [sql_manager()].
#'   Defaults to `"dit"`.
#'
#' @return Integer scalar (invisibly) indicating updated row count, or `NULL`
#'   on error.
#' @family quality database functions
#' @export
db_quality_update_existing <- function(quality_ids, conn_name = "dit") {
  fn_name <- "db_quality_update_existing"
  log_event(paste("Starting", fn_name), debug = TRUE)
  on.exit(log_event(paste("Finished", fn_name)), add = TRUE)

  ids <- if (is.null(quality_ids) || length(quality_ids) == 0L) {
    integer(0)
  } else {
    cleaned <- suppressWarnings(as.integer(unlist(
      quality_ids,
      use.names = FALSE
    )))
    unique(cleaned[!is.na(cleaned)])
  }

  if (length(ids) == 0L) {
    log_event(paste0(fn_name, ": no quality_ids to update"), debug = TRUE)
    return(invisible(0L))
  }

  schema <- utils_resolve_schema("db_schema_01a")

  tryCatch(
    {
      conn <- sql_manager(conn_name)
      on.exit(try(DBI::dbDisconnect(conn), silent = TRUE), add = TRUE)

      DBI::dbBegin(conn)
      rows <- tryCatch(
        {
          query <- glue::glue_sql(
            "
            UPDATE {`schema`}.[quality_list]
            SET
              [last_checked]   = SYSUTCDATETIME(),
              [quality_status] = 0
            WHERE [quality_id] IN ({ids*});
            ",
            .con = conn
          )
          updated <- as.integer(utils_db_execute(conn, query))
          DBI::dbCommit(conn)
          updated
        },
        error = function(e) {
          DBI::dbRollback(conn)
          stop(e)
        }
      )

      log_event(
        glue::glue("{fn_name} updated {rows} row(s)"),
        debug = TRUE
      )
      invisible(rows)
    },
    error = function(e) {
      log_event(paste0(fn_name, " failed: ", e$message), type = 2)
      NULL
    }
  )
}

#' Insert New Quality Issue Records into `[quality_list]`
#'
#' Inserts newly identified failing records into `[quality_list]` with
#' `quality_status = 0`, `date_created = SYSUTCDATETIME()`, and
#' `last_checked = SYSUTCDATETIME()`.
#'
#' @param df A `data.frame` containing at least `app_id`, `record_id`, and
#'   `error_id`. Optional columns `urn`, `region`, `with_rcs`, and `username`
#'   are included if present and filled with `NA` otherwise.
#' @param conn_name Character scalar. Database alias passed to [sql_manager()].
#'   Defaults to `"dit"`.
#'
#' @return Integer scalar (invisibly) indicating inserted row count, or `NULL`
#'   on error.
#' @family quality database functions
#' @export
db_quality_insert_new <- function(df, conn_name = "dit") {
  fn_name <- "db_quality_insert_new"
  log_event(paste("Starting", fn_name), debug = TRUE)
  on.exit(log_event(paste("Finished", fn_name)), add = TRUE)

  if (is.null(df) || nrow(df) == 0L) {
    log_event(paste0(fn_name, ": no new rows to insert"), debug = TRUE)
    return(invisible(0L))
  }

  required_cols <- c("app_id", "record_id", "error_id")
  missing_cols <- setdiff(required_cols, names(df))
  if (length(missing_cols) > 0L) {
    msg <- paste(
      "Missing required columns:",
      paste(missing_cols, collapse = ", ")
    )
    log_event(paste0(fn_name, " failed: ", msg), type = 2)
    return(NULL)
  }

  schema <- utils_resolve_schema("db_schema_01a")

  tryCatch(
    {
      n_rows <- nrow(df)
      payload <- data.frame(
        app_id = as.integer(df$app_id),
        record_id = as.character(df$record_id),
        error_id = as.integer(df$error_id),
        urn = if ("urn" %in% names(df)) {
          as.character(df$urn)
        } else {
          rep(NA_character_, n_rows)
        },
        region = if ("region" %in% names(df)) {
          as.character(df$region)
        } else {
          rep(NA_character_, n_rows)
        },
        with_rcs = if ("with_rcs" %in% names(df)) {
          as.integer(df$with_rcs)
        } else {
          rep(0L, n_rows)
        },
        quality_status = rep(0L, n_rows),
        username = if ("username" %in% names(df)) {
          as.character(df$username)
        } else {
          rep(NA_character_, n_rows)
        },
        stringsAsFactors = FALSE
      )

      conn <- sql_manager(conn_name)
      on.exit(try(DBI::dbDisconnect(conn), silent = TRUE), add = TRUE)

      DBI::dbBegin(conn)
      inserted <- tryCatch(
        {
          temp_tbl <- glue::glue(
            "#tmp_quality_insert_{as.integer(Sys.time())}_{sample.int(10000L, 1L)}"
          )
          DBI::dbWriteTable(
            conn = conn,
            name = temp_tbl,
            value = payload,
            temporary = TRUE,
            row.names = FALSE
          )

          insert_sql <- glue::glue_sql(
            "
            INSERT INTO {`schema`}.[quality_list] (
              [app_id],
              [record_id],
              [error_id],
              [urn],
              [region],
              [with_rcs],
              [quality_status],
              [date_created],
              [last_checked],
              [username]
            )
            SELECT
              CAST([app_id] AS INT),
              CAST([record_id] AS NVARCHAR(100)),
              CAST([error_id] AS INT),
              CAST([urn] AS NVARCHAR(50)),
              CAST([region] AS NVARCHAR(100)),
              CAST([with_rcs] AS INT),
              CAST([quality_status] AS INT),
              SYSUTCDATETIME(),
              SYSUTCDATETIME(),
              CAST([username] AS NVARCHAR(100))
            FROM {DBI::SQL(temp_tbl)};
            ",
            .con = conn
          )

          cnt <- as.integer(utils_db_execute(conn, insert_sql))
          DBI::dbCommit(conn)
          cnt
        },
        error = function(e) {
          DBI::dbRollback(conn)
          stop(e)
        }
      )

      log_event(
        glue::glue("{fn_name} inserted {inserted} row(s)"),
        debug = TRUE
      )
      invisible(inserted)
    },
    error = function(e) {
      log_event(paste0(fn_name, " failed: ", e$message), type = 2)
      NULL
    }
  )
}

#' Close Resolved Quality Records (`quality_status = 1`)
#'
#' Marks resolved issues as closed (`quality_status = 1`) and updates
#' `last_checked = SYSUTCDATETIME()` for the supplied `quality_id`s.
#'
#' @param quality_ids Integer/numeric vector of `quality_id` primary keys to
#'   close.
#' @param conn_name Character scalar. Database alias passed to [sql_manager()].
#'   Defaults to `"dit"`.
#'
#' @return Integer scalar (invisibly) indicating closed row count, or `NULL`
#'   on error.
#' @family quality database functions
#' @export
db_quality_close_resolved <- function(quality_ids, conn_name = "dit") {
  fn_name <- "db_quality_close_resolved"
  log_event(paste("Starting", fn_name), debug = TRUE)
  on.exit(log_event(paste("Finished", fn_name)), add = TRUE)

  ids <- if (is.null(quality_ids) || length(quality_ids) == 0L) {
    integer(0)
  } else {
    cleaned <- suppressWarnings(as.integer(unlist(
      quality_ids,
      use.names = FALSE
    )))
    unique(cleaned[!is.na(cleaned)])
  }

  if (length(ids) == 0L) {
    log_event(paste0(fn_name, ": no quality_ids to close"), debug = TRUE)
    return(invisible(0L))
  }

  schema <- utils_resolve_schema("db_schema_01a")

  tryCatch(
    {
      conn <- sql_manager(conn_name)
      on.exit(try(DBI::dbDisconnect(conn), silent = TRUE), add = TRUE)

      DBI::dbBegin(conn)
      rows <- tryCatch(
        {
          query <- glue::glue_sql(
            "
            UPDATE {`schema`}.[quality_list]
            SET
              [quality_status] = 1,
              [last_checked]   = SYSUTCDATETIME()
            WHERE [quality_id] IN ({ids*});
            ",
            .con = conn
          )
          closed <- as.integer(utils_db_execute(conn, query))
          DBI::dbCommit(conn)
          closed
        },
        error = function(e) {
          DBI::dbRollback(conn)
          stop(e)
        }
      )

      log_event(
        glue::glue("{fn_name} closed {rows} row(s)"),
        debug = TRUE
      )
      invisible(rows)
    },
    error = function(e) {
      log_event(paste0(fn_name, " failed: ", e$message), type = 2)
      NULL
    }
  )
}

#' Insert a quality check execution log entry
#'
#' Records the execution of a quality check by inserting a new row into
#' `[quality_check_log]`, capturing live, new, and closed issue counts at the
#' current UTC database timestamp (`SYSUTCDATETIME()`).
#'
#' @param quality_check_id Integer scalar. Identifier for the quality check.
#' @param live_issues Integer scalar or `NA`. Number of currently active issues.
#'   Defaults to `0L`.
#' @param new_issues Integer scalar or `NA`. Number of newly identified issues.
#'   Defaults to `0L`.
#' @param closed_issues Integer scalar or `NA`. Number of issues closed since
#'   the previous run. Defaults to `0L`.
#' @param conn_name Character scalar. Database alias passed to [sql_manager()].
#'   Defaults to `"dit"`.
#'
#' @return Integer scalar (invisibly) indicating rows affected (`1L` on success,
#'   `0L` on failure).
#' @family quality database functions
#' @export
db_quality_insert_log <- function(
  quality_check_id,
  live_issues = 0L,
  new_issues = 0L,
  closed_issues = 0L,
  conn_name = "dit"
) {
  fn_name <- "db_quality_insert_log"
  log_event(paste("Starting", fn_name), debug = TRUE)
  on.exit(log_event(paste("Finished", fn_name)), add = TRUE)

  qcid <- suppressWarnings(as.integer(quality_check_id))
  if (length(qcid) != 1L || is.na(qcid)) {
    log_event(paste0(fn_name, " failed: invalid quality_check_id"), type = 2)
    return(invisible(0L))
  }

  to_count <- function(x) {
    if (is.null(x) || length(x) == 0L) {
      return(0L)
    }
    val <- suppressWarnings(as.integer(x[[1L]]))
    if (is.na(val) || val < 0L) 0L else val
  }

  live_n <- to_count(live_issues)
  new_n <- to_count(new_issues)
  closed_n <- to_count(closed_issues)

  schema <- utils_resolve_schema("db_schema_01a")

  tryCatch(
    {
      conn <- sql_manager(conn_name)
      on.exit(try(DBI::dbDisconnect(conn), silent = TRUE), add = TRUE)

      query <- glue::glue_sql(
        "
        INSERT INTO {`schema`}.[quality_check_log] (
          [quality_check_id],
          [last_run],
          [live_issues],
          [new_issues],
          [closed_issues]
        ) VALUES (
          {qcid},
          SYSUTCDATETIME(),
          {live_n},
          {new_n},
          {closed_n}
        );
        ",
        .con = conn
      )

      rows <- as.integer(utils_db_execute(conn, query))
      invisible(rows)
    },
    error = function(e) {
      log_event(paste0(fn_name, " failed: ", e$message), type = 2)
      invisible(0L)
    }
  )
}

#' Execute a Quality Check Query, Reconcile `[quality_list]`, and Log Run
#'
#' Runs a SQL query returning currently failing records (must include `record_id`),
#' compares them against open rows in `[quality_list]` for `app_id` and
#' `error_id`, updates still-failing records, inserts new fails, closes resolved
#' records, and writes an execution summary to `[quality_check_log]`.
#'
#' @param error_id Integer scalar. Quality check ID (`quality_check_id`).
#' @param sql Character scalar. SQL `SELECT` query returning failing rows
#'   (must contain `record_id`; may optionally return `urn`, `region`,
#'   `with_rcs`, `username`).
#' @param app_id Integer scalar. Application ID scope. Defaults to
#'   [utils_get_app_id()].
#' @param conn_name Character scalar. Database alias passed to [sql_manager()].
#'   Defaults to `"dit"`.
#'
#' @return A list summarizing `live`, `updated`, `opened`, `closed`, and
#'   `timestamp`, or `NULL` on failure.
#' @family quality database functions
#' @export
db_quality_run_check <- function(
  error_id,
  sql,
  app_id = utils_get_app_id(),
  conn_name = "dit"
) {
  fn_name <- "db_quality_run_check"
  log_event(
    paste("Starting", fn_name, "for error_id =", error_id),
    debug = TRUE
  )
  on.exit(
    log_event(paste("Finished", fn_name, "for error_id =", error_id)),
    add = TRUE
  )

  aid <- suppressWarnings(as.integer(app_id))
  eid <- suppressWarnings(as.integer(error_id))

  if (length(aid) != 1L || is.na(aid) || length(eid) != 1L || is.na(eid)) {
    log_event(paste0(fn_name, " failed: invalid app_id or error_id"), type = 2)
    return(NULL)
  }

  tryCatch(
    {
      conn <- sql_manager(conn_name)
      on.exit(try(DBI::dbDisconnect(conn), silent = TRUE), add = TRUE)

      current_fails <- utils_db_get_query(conn, sql)
      if (
        !is.data.frame(current_fails) || !"record_id" %in% names(current_fails)
      ) {
        stop(
          "Check SQL query must return a data.frame containing column 'record_id'."
        )
      }

      current_fails <- dplyr::mutate(
        current_fails,
        app_id = aid,
        error_id = eid,
        record_id = as.character(.data$record_id)
      ) |>
        dplyr::distinct(.data$record_id, .keep_all = TRUE)

      existing_open <- db_quality_pull_existing(
        app_id = aid,
        error_id = eid,
        open_only = TRUE,
        conn_name = conn_name
      )
      if (is.null(existing_open)) {
        stop("Failed to pull existing open quality records.")
      }

      existing_open <- dplyr::mutate(
        existing_open,
        record_id = as.character(.data$record_id)
      )

      still_failing <- dplyr::inner_join(
        existing_open,
        dplyr::select(current_fails, "record_id"),
        by = "record_id"
      )
      new_fails <- dplyr::anti_join(
        current_fails,
        existing_open,
        by = "record_id"
      )
      resolved_rows <- dplyr::anti_join(
        existing_open,
        current_fails,
        by = "record_id"
      )

      updated_n <- if (nrow(still_failing) > 0L) {
        res_upd <- db_quality_update_existing(
          still_failing$quality_id,
          conn_name = conn_name
        )
        if (is.null(res_upd)) {
          stop("Failed updating existing quality records.")
        }
        nrow(still_failing)
      } else {
        0L
      }

      opened_n <- if (nrow(new_fails) > 0L) {
        res_ins <- db_quality_insert_new(new_fails, conn_name = conn_name)
        if (is.null(res_ins)) {
          stop("Failed inserting new quality records.")
        }
        as.integer(res_ins)
      } else {
        0L
      }

      closed_n <- if (nrow(resolved_rows) > 0L) {
        res_cls <- db_quality_close_resolved(
          resolved_rows$quality_id,
          conn_name = conn_name
        )
        if (is.null(res_cls)) {
          stop("Failed closing resolved quality records.")
        }
        as.integer(res_cls)
      } else {
        0L
      }

      live_n <- nrow(still_failing) + opened_n

      db_quality_insert_log(
        quality_check_id = eid,
        live_issues = live_n,
        new_issues = opened_n,
        closed_issues = closed_n,
        conn_name = conn_name
      )

      list(
        status = "success",
        app_id = aid,
        error_id = eid,
        live = live_n,
        updated = updated_n,
        opened = opened_n,
        closed = closed_n,
        timestamp = format(Sys.time(), "%Y-%m-%d %H:%M:%S")
      )
    },
    error = function(e) {
      log_event(paste0(fn_name, " failed: ", e$message), type = 2)
      NULL
    }
  )
}
