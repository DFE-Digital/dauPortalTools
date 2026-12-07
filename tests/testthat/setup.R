# Capture logging (accepts type = ... and debug = ...)
assignInNamespace(
  "log_event",
  function(msg, ...) {
    assign(".last_log_event", msg, envir = .GlobalEnv)
    invisible(NULL)
  },
  ns = "dauPortalTools"
)

# Config stub — includes all canonical schema keys
assignInNamespace(
  "get_config",
  function(...) {
    list(
      app_details = list(app_id = 7L),
      schemas = list(
        db_schema_00c = "[TEST_00c]",
        db_schema_01a = "[TEST_01a]",
        db_schema_01r = "[TEST_01r]",
        db_schema_01sc = "[TEST_01sc]",
        db_schema_01sr = "[TEST_01sr]",
        db_schema_02s = "[TEST_02s]"
      ),
      logging = list(
        enabled = TRUE,
        log_to_console = FALSE,
        log_path = tempfile(),
        debug_toggle = FALSE
      )
    )
  },
  ns = "dauPortalTools"
)

# Fake connection
assignInNamespace(
  "sql_manager",
  function(...) {
    DBI::ANSI()
  },
  ns = "dauPortalTools"
)

assignInNamespace(
  "utils_db_get_query",
  function(conn, query) {
    data.frame(
      user_id = c(1L, 2L),
      username = c("alice", "bob"),
      email = c("alice@example.com", "bob@example.com"),
      role_name = c("Admin", "User"),
      role_id = c(1L, 2L),
      stringsAsFactors = FALSE
    )
  },
  ns = "dauPortalTools"
)
