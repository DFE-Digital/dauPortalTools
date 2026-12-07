test_that("db_roles_get_app_users returns user-role data", {
  fake_df <- data.frame(
    user_id = c(1L, 2L),
    username = c("alice", "bob"),
    email = c("a@test", "b@test"),
    role_name = c("Admin", "User"),
    role_id = c(1L, NA_integer_),
    stringsAsFactors = FALSE
  )

  testthat::local_mocked_bindings(
    utils_db_get_query = function(conn, query) fake_df,
    utils_get_app_id = function() 7L,
    utils_resolve_schema = function(...) DBI::SQL("dbo"),
    sql_manager = function(...) DBI::ANSI()
  )

  out <- db_roles_get_app_users()

  expect_equal(nrow(out), 2L)
  expect_equal(out$username[1], "alice")
  expect_equal(out$role_name[2], "User")
})

test_that("db_roles_get_all returns roles", {
  fake_df <- data.frame(
    role_id = c(1L, 2L),
    role_name = c("Admin", "User"),
    friendly_name = c("Administrator", "User"),
    stringsAsFactors = FALSE
  )

  testthat::local_mocked_bindings(
    utils_db_get_query = function(conn, query) fake_df,
    utils_resolve_schema = function(...) DBI::SQL("dbo"),
    sql_manager = function(...) DBI::ANSI()
  )

  out <- db_roles_get_all()

  expect_equal(nrow(out), 2L)
  expect_equal(out$role_name[2], "User")
})

test_that("db_roles_update_user_role executes update", {
  executed <- FALSE

  testthat::local_mocked_bindings(
    utils_db_execute = function(conn, query) {
      executed <<- TRUE
      1L
    },
    utils_resolve_schema = function(...) DBI::SQL("dbo"),
    sql_manager = function(...) DBI::ANSI()
  )

  rows <- db_roles_update_user_role(
    user_id = 1L,
    role_id = 2L,
    app_id = 7L,
    assigned_by = 3L
  )

  expect_true(executed)
  expect_equal(rows, 1L)
})
