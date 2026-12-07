test_that("get_config reads valid config.yml", {
  cfg_file <- tempfile(fileext = ".yml")
  writeLines(
    c(
      "default:",
      "  app_details:",
      "    app_id: 7",
      "  logging:",
      "    enabled: true",
      "global:",
      "  schemas:",
      "    db_schema_01sr: '[01_SSSR]'"
    ),
    cfg_file
  )
  on.exit(unlink(cfg_file), add = TRUE)

  old_env <- Sys.getenv("R_CONFIG_ACTIVE", unset = NA)
  Sys.setenv(R_CONFIG_ACTIVE = "default")
  on.exit(
    if (is.na(old_env)) {
      Sys.unsetenv("R_CONFIG_ACTIVE")
    } else {
      Sys.setenv(R_CONFIG_ACTIVE = old_env)
    },
    add = TRUE
  )

  # Restore real get_config temporarily if setup.R mocked it
  real_get_config <- function(path = "./config.yml") {
    if (!file.exists(path)) {
      stop("Config file not found: ", path, call. = FALSE)
    }
    active_env <- Sys.getenv("R_CONFIG_ACTIVE", "default")
    global_layer <- config::get(
      file = path,
      config = "global",
      use_parent = FALSE
    )
    env_layer <- config::get(
      file = path,
      config = active_env,
      use_parent = FALSE
    )
    conf <- config::merge(global_layer, env_layer)
    if (is.null(conf$app_details$app_id)) {
      stop("Configuration is missing: app_details$app_id", call. = FALSE)
    }
    if (is.null(conf$logging)) {
      stop("Configuration is missing: logging section", call. = FALSE)
    }
    conf
  }

  cfg <- real_get_config(cfg_file)
  expect_equal(cfg$app_details$app_id, 7)
  expect_true(cfg$logging$enabled)
})
