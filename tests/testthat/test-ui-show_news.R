test_that("ui_chrome_news_feed returns a bslib card with news items", {
  fake_df <- data.frame(
    message_id = 1L,
    message_date = Sys.time(),
    message_text = "Important update for all portal users.",
    app_id = 7L,
    priority = 1L,
    ad_username = "alice",
    stringsAsFactors = FALSE
  )

  testthat::local_mocked_bindings(
    utils_get_app_id = function() 7L,
    db_messages_get_active = function(app_id = 7L, ...) fake_df
  )

  out <- ui_chrome_news_feed()
  out_char <- as.character(out)

  expect_match(out_char, "System News.*Alerts")
  expect_match(out_char, "NEW")
  expect_match(out_char, "Important")
  expect_match(out_char, "background-color:#fdecea")
})

test_that("ui_chrome_news_feed returns fallback HTML on failure", {
  testthat::local_mocked_bindings(
    utils_get_app_id = function() 7L,
    db_messages_get_active = function(...) stop("DB error")
  )

  out <- ui_chrome_news_feed()
  expect_match(as.character(out), "No news or alerts available")
})
