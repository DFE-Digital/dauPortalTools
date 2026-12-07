test_that("db_analytics_record_login executes analytics insert and returns user_id", {
  executed <- FALSE

  testthat::local_mocked_bindings(
    utils_get_app_id = function() 7L,
    utils_resolve_env_id = function() 4L,
    utils_resolve_user = function(user) 42L,
    utils_resolve_schema = function(...) DBI::SQL("dbo"),
    utils_db_execute = function(conn, query) {
      executed <<- TRUE
      1L
    },
    sql_manager = function(...) DBI::ANSI()
  )

  uid <- db_analytics_record_login(user = "ben.smith")

  expect_true(executed)
  expect_equal(uid, 42L)
  expect_match(.last_log_event, "Finished db_analytics_record_login")
})
