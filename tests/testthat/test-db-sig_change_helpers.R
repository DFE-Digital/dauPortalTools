test_that("db_sigchange_get_all returns query results", {
  fake_df <- data.frame(
    sig_change_id = 1L,
    urn = 100001L,
    gor_name = "North West",
    stringsAsFactors = FALSE
  )

  testthat::local_mocked_bindings(
    utils_resolve_schema = function(...) DBI::SQL("dbo"),
    sql_manager = function(...) DBI::ANSI(),
    utils_db_get_query = function(conn, query) fake_df
  )

  out <- db_sigchange_get_all()
  expect_equal(out, fake_df)
})
