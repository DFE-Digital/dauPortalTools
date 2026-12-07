#' Create a SQL Server Connection
#'
#' Creates a database connection using configuration values stored in a
#' YAML configuration file.
#'
#' @param service Character scalar. Name of the configuration section to use
#'   (e.g. `"prod"`, `"dev"`).
#' @param config_file Character scalar. Path to the configuration file.
#'   Defaults to `"./config.yml"`.
#'
#' @details
#' The function reads connection details using [config::get()] and validates
#' that the required fields are present before creating the connection.
#'
#' Required fields:
#' \itemize{
#'   \item \code{driver}
#'   \item \code{server}
#'   \item \code{database}
#'   \item \code{uid}
#'   \item \code{pwd}
#'   \item \code{trusted}
#' }
#'
#' An error is thrown if any required configuration values are missing.
#'
#' @section Side Effects:
#' \itemize{
#'   \item Reads configuration from disk via [config::get()]
#'   \item Establishes a live database connection via [DBI::dbConnect()]
#' }
#'
#' @return A `DBIConnection` object.
#'
#' @seealso [DBI::dbConnect()], [config::get()]
#'
#' @export

sql_manager <- function(service, config_file = "./config.yml") {
  conf <- config::get(service, file = config_file)

  required <- c("driver", "server", "database", "uid", "pwd", "trusted")
  missing <- setdiff(required, names(conf))

  if (length(missing) > 0) {
    stop(
      "Missing required DB config fields: ",
      paste(missing, collapse = ", "),
      call. = FALSE
    )
  }

  DBI::dbConnect(
    odbc::odbc(),
    Driver = conf$driver,
    Server = conf$server,
    Database = conf$database,
    UID = conf$uid,
    PWD = conf$pwd,
    Trusted_Connection = conf$trusted
  )
}


#' Execute a Database Query#' Execute a#'
#' Thin wrapper around [DBI::dbGetQuery()], used to execute a SQL query
#' and return the results as a data frame.
#'
#' @param conn A `DBIConnection` object.
#' @param query A character string or SQL object representing the query
#'   to execute.
#'
#' @details
#' This wrapper provides a consistent interface for executing read queries
#' within the package and enables safe mocking during unit testing.
#'
#' @return A `data.frame` containing the query results.
#'
#' @seealso [DBI::dbGetQuery()]
#'
#' @export
utils_db_get_query <- function(conn, query) {
  DBI::dbGetQuery(conn, query)
}


#' Execute a Database Command#' Execute a#'
#' Thin wrapper around [DBI::dbExecute()], used to execute SQL statements
#' that modify data (e.g. `INSERT`, `UPDATE`, `DELETE`).
#'
#' @param conn A `DBIConnection` object.
#' @param query A character string or SQL object representing the command
#'   to execute.
#'
#' @details
#' This wrapper standardises write operations across the package and enables
#' safe mocking during unit testing without requiring changes to function
#' signatures.
#'
#' @return Numeric scalar indicating the number of rows affected.
#'
#' @seealso [DBI::dbExecute()]
#'
#' @export
utils_db_execute <- function(conn, query) {
  DBI::dbExecute(conn, query)
}

#' Resolve Schema Key to SQL Identifier
#'
#' Converts a logical schema key into a SQL-safe identifier using the
#' configuration-defined schema mapping.
#'
#' @param key Character scalar. Schema key used to look up the configured
#'   schema name (e.g. `"db_schema_01a"`).
#'
#' @details
#' The function retrieves schema mappings from the configuration returned
#' by [get_config()] and returns a `DBI::SQL` object suitable for use in
#' [glue::glue_sql()].
#'
#' An error is thrown if:
#' \itemize{
#'   \item \code{key} is not a valid character scalar
#'   \item The configuration is missing a \code{schemas} section
#'   \item The supplied key is not present in the configuration
#' }
#'
#' This function should be used whenever schema identifiers are inserted
#' into SQL queries to ensure consistency and safety.
#'
#' @section Side Effects:
#' \itemize{
#'   \item Reads configuration via [get_config()]
#'   \item Writes log entries via [log_event()]
#' }
#'
#' @return A `DBI::SQL` object representing the resolved schema name.
#'
#' @seealso [get_config()], [glue::glue_sql()]
#'
#' @export

utils_resolve_schema <- function(key) {
  log_event("Starting utils_resolve_schema")

  if (length(key) != 1 || !is.character(key) || is.na(key)) {
    log_event("utils_resolve_schema error: invalid schema key input")
    stop("Schema key must be a non-NA character scalar", call. = FALSE)
  }

  cfg <- get_config()

  if (is.null(cfg$schemas) || !is.list(cfg$schemas)) {
    log_event("utils_resolve_schema error: schemas section missing from config")
    stop("Configuration is missing 'schemas' section", call. = FALSE)
  }

  value <- cfg$schemas[[key]]

  if (is.null(value)) {
    log_event(paste0(
      "utils_resolve_schema error: unknown schema key '",
      key,
      "'"
    ))
    stop(sprintf("Unknown schema key '%s'", key), call. = FALSE)
  }

  log_event(paste0(
    "utils_resolve_schema resolved schema key '",
    key,
    "'"
  ))

  DBI::SQL(value)
}

#' Validate Active Connection Status Health
#'
#' Verifies an existing database connection object is valid and responsive.
#'
#' @param conn A DBI database connection object.
#' @return Logical scalar. TRUE if connection successfully responds, FALSE otherwise.
#' @export
utils_db_validate <- function(conn) {
  log_event("Starting utils_db_validate health check")

  if (is.null(conn)) {
    log_event("Connection object is NULL. Health check failed.")
    return(FALSE)
  }

  res <- tryCatch(
    utils_db_get_query(conn, "SELECT 1 AS health_check;"),
    error = function(e) {
      log_event(paste0("Database health query threw an error: ", e$message))
      NULL
    }
  )

  if (!is.null(res) && nrow(res) > 0 && res$health_check[1] == 1) {
    log_event("Database connection verified active and responsive.")
    return(TRUE)
  }

  log_event(
    "Database health response invalid or unparseable. Health check failed."
  )
  return(FALSE)
}

#' Execute Code Block under Database Connection Retries
#'
#' Safe transactional wrapper that catches dropped database connections and executes
#' up to 3 automatic re-evaluations before failure.
#'
#' @param expr Expression block. The sequence of database operations to run.
#' @return Output context generated by the evaluation expression block.
#' @export
with_db_retry <- function(expr) {
  log_event("Starting with_db_retry block evaluation")

  max_attempts <- 3
  attempt <- 1

  while (attempt <= max_attempts) {
    res <- tryCatch(
      {
        eval(expr)
      },
      error = function(e) {
        if (
          grepl(
            "connection|timeout|communication link failure",
            tolower(e$message)
          )
        ) {
          log_event(
            sprintf(
              "DB Connection issue caught: '%s'. Attempt %d of %d. Retrying...",
              e$message,
              attempt,
              max_attempts
            )
          )
          return(structure(list(message = e$message), class = "db_retry_error"))
        }
        log_event(paste0(
          "Non-connection structural bug encountered: ",
          e$message
        ))
        stop(e) # rethrow structural logic bugs immediately
      }
    )

    if (!inherits(res, "db_retry_error")) {
      log_event("Expression successfully evaluated without connection errors.")
      return(res)
    }

    attempt <- attempt + 1
    if (attempt <= max_attempts) {
      backoff_delay <- 0.5 * attempt
      log_event(sprintf(
        "Backing off for %0.2f seconds before execution re-attempt.",
        backoff_delay
      ))
      Sys.sleep(backoff_delay)
    }
  }

  log_event(
    "Database operations failed. Connection retry registry threshold exhausted."
  )
  stop("Database connection attempts exhausted after 3 attempts.")
}
