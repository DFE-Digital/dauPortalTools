#' Load application configuration from YAML
#'
#' Reads a YAML configuration file, resolves the active environment, and
#' returns a validated configuration list.
#'
#' @param path Character scalar. Path to the configuration YAML file.
#'
#' @details
#' The function reads the configuration using [config::get()] to handle
#' environment resolution (e.g., default, staging, production) and
#' performs basic validation checks.
#'
#' The following fields must be present in the resolved configuration:
#' \itemize{
#'   \item \code{app_details$app_id}
#'   \item \code{logging}
#' }
#'
#' An error is thrown if:
#' \itemize{
#'   \item The file does not exist
#'   \item Required configuration fields are missing
#' }
#'
#' @return A list containing structured, environment-specific configuration values.
#'
#' @seealso \code{\link{utils_get_app_id}}
#'
#' @export
get_config <- function(path = "./config.yml") {
  if (!file.exists(path)) {
    stop("Config file not found: ", path, call. = FALSE)
  }

  active_env <- Sys.getenv("R_CONFIG_ACTIVE", "default")

  global_layer <- config::get(
    file = path,
    config = "global",
    use_parent = FALSE
  )
  env_layer <- config::get(file = path, config = active_env, use_parent = FALSE)

  conf <- config::merge(global_layer, env_layer)

  if (is.null(conf$app_details$app_id)) {
    stop("Configuration is missing: app_details$app_id", call. = FALSE)
  }
  if (is.null(conf$logging)) {
    stop("Configuration is missing: logging section", call. = FALSE)
  }

  conf
}

#' Retrieve Application ID from Configuration
#'
#' Returns the application identifier (`app_id`) from the loaded configuration.
#'
#' @details
#' The value is read from `app_details$app_id` within the configuration object
#' returned by [get_config()]. An error is thrown if the value is missing.
#'
#' @return Integer scalar representing the application ID.
#'
#' @section Side Effects:
#' \itemize{
#'   \item Reads configuration via [get_config()]
#'   \item Writes log entries via [log_event()]
#' }
#'
#' @examples
#' \dontrun{
#' utils_get_app_id()
#' }
#'
#' @seealso [get_config()]
#'
#' @export

utils_get_app_id <- function() {
  log_event("Starting utils_get_app_id")

  cfg <- get_config()

  if (is.null(cfg$app_details$app_id)) {
    log_event("utils_get_app_id error: app_id missing")
    stop("app_details$app_id is missing from configuration", call. = FALSE)
  }

  log_event(
    paste0(
      "Finished utils_get_app_id (app_id = ",
      cfg$app_details$app_id,
      ")"
    )
  )

  cfg$app_details$app_id
}


#' Resolve Environment Context Name to Integer Key
#'
#' Evaluates the application host URL strings to determine the active running environment.
#'
#' @return Integer scalar matching environments_config map (1 = live, 2 = test, 3 = beta, 4 = dev)
#' @keywords internal
#' @export
utils_resolve_env_id <- function() {
  log_event("Starting utils_resolve_env_id")

  active_env <- Sys.getenv("R_CONFIG_ACTIVE", "default")

  host_url <- tryCatch(
    shiny::getShinyOption("app_url"),
    error = function(e) {
      NULL
    }
  )

  if (grepl("test", active_env)) {
    log_event("Environment resolved to Test (2L).", 2, TRUE)
    return(2L)
  } else if (grepl("beta", active_env)) {
    log_event("Environment resolved to beta (3L).", 2, TRUE)
    return(3L)
  } else if (grepl("live", active_env)) {
    log_event("Environment resolved to Live (1L).", debug = TRUE)
    return(1L)
  } else {
    log_event("Environment resolved to Local Development (4L).", 2, TRUE)
    return(4L)
  }
}
