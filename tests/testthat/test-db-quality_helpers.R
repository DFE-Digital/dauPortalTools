test_that("db_quality_insert_log accepts NULL / NA inputs without error", {
  captured_sql <- NULL

  testthat::local_mocked_bindings(
    utils_resolve_schema = function(...) DBI::SQL("dbo"),
    sql_manager = function(...) DBI::ANSI(),
    utils_db_execute = function(conn, query) {
      captured_sql <<- as.character(query)
      1L
    }
  )

  rows <- expect_silent(
    db_quality_insert_log(
      quality_check_id = 10L,
      live_issues = NULL,
      new_issues = NA,
      closed_issues = NULL
    )
  )

  expect_equal(rows, 1L)
  expect_match(captured_sql, "INSERT INTO")
})

test_that("db_quality_get_data returns all unresolved issues when no record filter", {
  captured_sql <- NULL
  fake_df <- data.frame(
    quality_concern = "Missing URN",
    description = "Fix URN",
    date_identified = Sys.time(),
    last_reviewed = Sys.time(),
    stringsAsFactors = FALSE
  )

  testthat::local_mocked_bindings(
    utils_get_app_id = function() 7L,
    utils_resolve_schema = function(...) DBI::SQL("dbo"),
    sql_manager = function(...) DBI::ANSI(),
    utils_db_get_query = function(conn, query) {
      captured_sql <<- as.character(query)
      fake_df
    }
  )

  out <- db_quality_get_data()
  expect_equal(nrow(out), 1L)
  expect_no_match(captured_sql, "record_id")
})

test_that("db_quality_get_data applies record filter when provided", {
  captured_sql <- NULL

  testthat::local_mocked_bindings(
    utils_get_app_id = function() 7L,
    utils_resolve_schema = function(...) DBI::SQL("dbo"),
    sql_manager = function(...) DBI::ANSI(),
    utils_db_get_query = function(conn, query) {
      captured_sql <<- as.character(query)
      data.frame()
    }
  )

  db_quality_get_data(record = 123L)
  expect_match(captured_sql, "record_id\\]\\s*=\\s*123")
})
