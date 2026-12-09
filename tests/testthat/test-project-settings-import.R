test_that("project selection query preserves literal path characters", {
  project_path <- "C:/projects/project + %20 & survey/project.yaml"
  query <- paste0(
    "?projectSettingsFile=",
    utils::URLencode(project_path, reserved = TRUE, repeated = TRUE)
  )

  expect_equal(project_settings_file_from_query(query), project_path)
  expect_null(project_settings_file_from_query())
  expect_null(project_settings_file_from_query(""))
  expect_null(project_settings_file_from_query("?other=value"))
  expect_null(project_settings_file_from_query("?projectSettingsFile="))
})


test_that("project load query accepts YAML extensions and preserves other parameters", {
  project_dir <- tempfile("selected project + %20 & ")
  dir.create(project_dir)
  config <- default_app_config(project_dir)

  for (extension in c("yaml", "yml")) {
    project_path <- file.path(project_dir, paste0("project.", extension))
    configr::write.config(config, project_path, write.type = "yaml")
    original_yaml <- readBin(project_path, "raw", n = file.info(project_path)$size)

    query <- project_settings_load_query(
      project_path,
      "?other=keep%20%2B%20%26&projectSettingsFile=old.yml&projectSettingsFile=older.yaml"
    )
    parsed_query <- shiny::parseQueryString(query)

    expect_equal(parsed_query$other, "keep + &")
    expect_equal(
      project_settings_file_from_query(query),
      normalizePath(project_path, winslash = "/", mustWork = TRUE)
    )
    expect_equal(sum(names(parsed_query) == "projectSettingsFile"), 1L)
    expect_equal(
      readBin(project_path, "raw", n = file.info(project_path)$size),
      original_yaml
    )
  }
})


test_that("GUI selected project survives reload with stale launch options", {
  project_dir <- tempfile("reload-project-")
  dir.create(project_dir)
  launch_path <- file.path(project_dir, "launch.yml")
  selected_path <- file.path(project_dir, "selected.yaml")
  launch_config <- default_app_config(project_dir)
  launch_config$appTheme <- "flatly"
  selected_config <- launch_config
  selected_config$appTheme <- "journal"
  selected_config$settingsPlacement <- "drawer"
  selected_config$settingsDrawerPosition <- "left"
  selected_config$lookup2Enabled <- TRUE
  configr::write.config(launch_config, launch_path, write.type = "yaml")
  configr::write.config(selected_config, selected_path, write.type = "yaml")
  launch_context <- build_runtime_context(launch_path, initialize = FALSE)
  launch_options <- list(
    projectSettingsFile = launch_path,
    runtime_context = launch_context
  )
  query <- project_settings_load_query(selected_path)

  reloaded_context <- current_runtime_context(
    initialize = FALSE,
    golem_options = launch_options,
    query_string = query
  )
  startup_context <- build_runtime_context(selected_path, initialize = FALSE)

  expect_equal(reloaded_context$config, startup_context$config)
  expect_equal(reloaded_context$config_path, startup_context$config_path)
  expect_equal(reloaded_context$data_dir, startup_context$data_dir)
  expect_equal(reloaded_context$source, "project")
  expect_equal(reloaded_context$config$appTheme, "journal")
  expect_equal(reloaded_context$config$settingsPlacement, "drawer")
  expect_equal(reloaded_context$config$settingsDrawerPosition, "left")
  expect_true(reloaded_context$config$lookup2Enabled)

  explicit_context <- current_runtime_context(
    initialize = FALSE,
    projectSettingsFile = launch_path,
    golem_options = launch_options,
    query_string = query
  )
  expect_equal(explicit_context$config$appTheme, "flatly")

  fallback_context <- current_runtime_context(
    initialize = FALSE,
    golem_options = launch_options,
    query_string = "?other=value"
  )
  expect_equal(fallback_context$config_path, launch_context$config_path)
})


test_that("project load rejects invalid files without rewriting the active project", {
  project_dir <- tempfile("invalid-project-")
  dir.create(project_dir)
  active_path <- file.path(project_dir, "active.yml")
  configr::write.config(
    default_app_config(project_dir), active_path, write.type = "yaml"
  )
  original_yaml <- readBin(active_path, "raw", n = file.info(active_path)$size)
  invalid_path <- file.path(project_dir, "invalid.yaml")

  for (invalid_yaml in c("", "plain text", "- first\n- second", "appTheme: [")) {
    writeLines(invalid_yaml, invalid_path)
    expect_error(project_settings_load_query(invalid_path))
    expect_equal(
      readBin(active_path, "raw", n = file.info(active_path)$size),
      original_yaml
    )
  }

  expect_error(project_settings_load_query(file.path(project_dir, "missing.yaml")))
  text_path <- file.path(project_dir, "project.txt")
  writeLines("appTheme: journal", text_path)
  expect_error(project_settings_load_query(text_path))
  directory_path <- file.path(project_dir, "directory.yaml")
  dir.create(directory_path)
  expect_error(project_settings_load_query(directory_path))
})


test_that("project load rejects missing and nonscalar path arguments", {
  for (invalid_path in list(NULL, character(), NA_character_, "", c("one.yml", "two.yml"), 1)) {
    expect_error(project_settings_load_query(invalid_path), "Select a project")
  }
})


test_that("settings project section exposes one load project YAML button", {
  html <- htmltools::renderTags(
    settings_project_settings_section_ui(shiny::NS("settings"))
  )$html

  expect_match(html, "Load Project YAML", fixed = TRUE)
  expect_match(html, 'id="settings-load_project_settings"', fixed = TRUE)
  expect_equal(
    length(regmatches(html, gregexpr('id="settings-load_project_settings"', html, fixed = TRUE))[[1]]),
    1L
  )
  expect_match(html, "Export All Project Files", fixed = TRUE)
})


test_that("settings file selection reloads the selected project and reports bad files", {
  project_dir <- tempfile("gui-project-")
  dir.create(project_dir)
  project_path <- file.path(project_dir, "project.yaml")
  configr::write.config(
    default_app_config(project_dir), project_path, write.type = "yaml"
  )
  testthat::local_mocked_bindings(safe_shiny_roots = function() c(Project = project_dir))
  app_state <- create_app_state(build_runtime_context(initialize = TRUE))
  original_config <- shiny::isolate(app_state$config)
  mock_session <- shiny::MockShinySession$new()
  reload_requested <- FALSE
  selected_query <- NULL
  mock_session$reload <- function() reload_requested <<- TRUE
  mock_session$updateQueryString <- function(queryString, mode) {
    selected_query <<- queryString
    expect_equal(mode, "replace")
  }

  shiny::testServer(mod_settings_server, args = list(r = app_state), session = mock_session, {
    session$setInputs(load_project_settings = 0L)
    session$setInputs(load_project_settings = list(root = "Project", files = list("project.yaml")))

    expect_true(reload_requested)
    expect_equal(
      project_settings_file_from_query(selected_query),
      normalizePath(project_path, winslash = "/", mustWork = TRUE)
    )
    expect_equal(r$config, original_config)

    reload_requested <- FALSE
    selected_query <- NULL
    writeLines("appTheme: [", file.path(project_dir, "invalid.yaml"))
    session$setInputs(load_project_settings = list(root = "Project", files = list("invalid.yaml")))

    expect_false(reload_requested)
    expect_null(selected_query)
    expect_equal(r$settings_panel_notice$title, "Project Load Failed")
    expect_equal(r$settings_panel_notice$type, "danger")
    expect_equal(r$config, original_config)
  })
})
