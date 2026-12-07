test_that("db_messages_insert inserts app-scoped message", {
  captured_sql <- NULL

  testthat::local_mocked_bindings(
    utils_get_app_id = function() 7L,
    utils_resolve_schema = function(...) DBI::SQL("dbo"),
    sql_manager = function(...) DBI::ANSI(),
    utils_db_execute = function(conn, query) {
      captured_sql <<- as.character(query)
      1L
    }
  )

  ok <- db_messages_insert(
    message_text = "<strong>Hello</strong>",
    user_id = 42L,
    priority = 2L
  )

  expect_true(ok)
  expect_match(captured_sql, "INSERT INTO")
  expect_match(captured_sql, "7")
})

test_that("db_messages_insert inserts global message when forced", {
  captured_sql <- NULL

  testthat::local_mocked_bindings(
    utils_get_app_id = function() 7L,
    utils_resolve_schema = function(...) DBI::SQL("dbo"),
    sql_manager = function(...) DBI::ANSI(),
    utils_db_execute = function(conn, query) {
      captured_sql <<- as.character(query)
      1L
    }
  )

  ok <- db_messages_insert(
    message_text = "Global message",
    user_id = 42L,
    priority = 1L,
    force_catch_all = TRUE
  )

  expect_true(ok)
  expect_match(captured_sql, "Global message")
  expect_match(captured_sql, "VALUES \\(\\s*'Global message',\\s*1,")
})

test_that("db_messages_get_active returns a data frame", {
  fake_df <- data.frame(
    message_id = 1L,
    message_date = Sys.time(),
    message_text = "Test",
    app_id = 7L,
    priority = 1L,
    ad_username = "alice",
    stringsAsFactors = FALSE
  )

  testthat::local_mocked_bindings(
    utils_get_app_id = function() 7L,
    utils_resolve_schema = function(...) DBI::SQL("dbo"),
    sql_manager = function(...) DBI::ANSI(),
    utils_db_get_query = function(conn, query) fake_df
  )

  out <- db_messages_get_active()
  expect_s3_class(out, "data.frame")
  expect_equal(nrow(out), 1L)
})

test_that("db_messages_get_active returns NULL cleanly on SQL failure", {
  testthat::local_mocked_bindings(
    utils_get_app_id = function() 7L,
    utils_resolve_schema = function(...) DBI::SQL("dbo"),
    sql_manager = function(...) DBI::ANSI(),
    utils_db_get_query = function(conn, query) stop("SQL error", call. = FALSE)
  )

  out <- db_messages_get_active()
  expect_null(out)
})
