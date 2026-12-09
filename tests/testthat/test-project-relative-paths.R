test_that("project folders resolve against the YAML directory rather than the working directory", {
  fixture_dir <- tempfile("relative-project-")
  project_dir <- file.path(fixture_dir, "project")
  other_dir <- file.path(fixture_dir, "elsewhere")
  dir.create(project_dir, recursive = TRUE)
  dir.create(other_dir)
  dir.create(file.path(project_dir, "nested"))
  dir.create(file.path(fixture_dir, "shared"))
  yaml_path <- file.path(project_dir, "project.yml")
  old_dir <- getwd()
  on.exit(setwd(old_dir), add = TRUE)
  setwd(other_dir)

  for (folder in c(".", "nested", "../shared")) {
    configr::write.config(default_app_config(folder), yaml_path, write.type = "yaml")
    original_yaml <- readBin(yaml_path, "raw", n = file.info(yaml_path)$size)
    context <- build_runtime_context(yaml_path, initialize = FALSE, golem_options = list())
    expected_dir <- normalizePath(file.path(project_dir, folder), mustWork = TRUE)

    expect_equal(context$data_dir, expected_dir)
    expect_equal(context$config$projectFolder, expected_dir)
    expect_equal(read_runtime_config(yaml_path)$projectFolder, expected_dir)

    query <- project_settings_load_query(yaml_path)
    gui_context <- current_runtime_context(
      initialize = FALSE, golem_options = list(), query_string = query
    )
    expect_equal(gui_context$config, context$config)
    expect_equal(gui_context$data_dir, expected_dir)
    expect_equal(readBin(yaml_path, "raw", n = file.info(yaml_path)$size), original_yaml)
  }
})


test_that("absolute project folders are honored without being appended to the YAML directory", {
  fixture_dir <- tempfile("absolute-project-")
  project_dir <- file.path(fixture_dir, "config")
  data_dir <- file.path(fixture_dir, "data")
  dir.create(project_dir, recursive = TRUE)
  dir.create(data_dir)
  yaml_path <- file.path(project_dir, "project.yaml")
  configr::write.config(
    default_app_config(normalizePath(data_dir)), yaml_path, write.type = "yaml"
  )

  context <- build_runtime_context(yaml_path, initialize = FALSE, golem_options = list())

  expect_equal(context$data_dir, normalizePath(data_dir))
  expect_equal(context$config$projectFolder, normalizePath(data_dir))
})


test_that("project path resolution honors absolute paths and home expansion", {
  for (path in c("C:/shared/table.csv", "//server/share/table.csv", "/shared/table.csv", "~")) {
    expect_equal(
      resolve_project_path(path, base_dir = tempdir()),
      normalizePath(path.expand(path), mustWork = FALSE)
    )
  }
})


test_that("lookups and settings editors open relative and absolute CSV paths", {
  fixture_dir <- tempfile("project-csv-")
  project_dir <- file.path(fixture_dir, "project")
  shared_dir <- file.path(fixture_dir, "shared")
  dir.create(file.path(project_dir, "tables"), recursive = TRUE)
  dir.create(shared_dir)
  table <- data.frame(display = "Tree", value = "tree", stringsAsFactors = FALSE)
  local_csv <- file.path(project_dir, "tables", "lookup.csv")
  shared_csv <- file.path(shared_dir, "lookup.csv")
  utils::write.csv(table, local_csv, row.names = FALSE)
  utils::write.csv(table, shared_csv, row.names = FALSE)
  config <- default_app_config(project_dir)

  for (path in c("tables/lookup.csv", "../shared/lookup.csv", normalizePath(shared_csv))) {
    config$lookup1CsvFile <- path
    spec <- settings_csv_editor_specs(config)$lookup1

    expect_equal(
      load_lookup(path, "display", "value", data_dir = project_dir),
      list(Tree = "tree")
    )
    expect_equal(read_settings_csv_editor_data(spec, config, data_dir = project_dir), table)
    expect_equal(
      settings_csv_editor_path(spec, config, data_dir = project_dir),
      resolve_project_path(path, project_dir)
    )
  }
})


test_that("help files outside the project folder are cached and served by runtime URLs", {
  fixture_dir <- tempfile("project-help-")
  project_dir <- file.path(fixture_dir, "project")
  shared_dir <- file.path(fixture_dir, "shared")
  dir.create(project_dir, recursive = TRUE)
  dir.create(shared_dir)
  relative_help <- file.path(shared_dir, "relative help.pdf")
  absolute_help <- file.path(shared_dir, "absolute help.pdf")
  writeBin(charToRaw("relative help content"), relative_help)
  writeBin(charToRaw("absolute help content"), absolute_help)
  config <- default_app_config(".")
  config$lookup1HelpFile <- "../shared/relative help.pdf"
  config$lookup2HelpFile <- normalizePath(absolute_help)
  config$lookup2Enabled <- TRUE
  yaml_path <- file.path(project_dir, "project.yml")
  configr::write.config(config, yaml_path, write.type = "yaml")
  context <- build_runtime_context(yaml_path, initialize = FALSE, golem_options = list())
  runtime <- create_app_state(context)
  prepare_runtime_help_files(context)

  expect_equal(readLines(file.path(context$runtime_temp_dir, "help1.pdf"), warn = FALSE), "relative help content")
  expect_equal(readLines(file.path(context$runtime_temp_dir, "help2.pdf"), warn = FALSE), "absolute help content")
  html <- htmltools::renderTags(
    build_lookup_help_buttons_ui(shiny::NS("control_form"), context$config, runtime = runtime)
  )$html
  expect_match(html, runtime_resource_url(file.path(context$runtime_temp_dir, "help1.pdf"), runtime), fixed = TRUE)
  expect_match(html, runtime_resource_url(file.path(context$runtime_temp_dir, "help2.pdf"), runtime), fixed = TRUE)

  file.remove(relative_help)
  prepare_runtime_help_files(context)
  expect_false(file.exists(file.path(context$runtime_temp_dir, "help1.pdf")))
  expect_true(file.exists(file.path(context$runtime_temp_dir, "help2.pdf")))
})


test_that("annotation loading accepts absolute and relative paths outside the project folder", {
  fixture_dir <- tempfile("project-annotations-")
  project_dir <- file.path(fixture_dir, "project")
  shared_dir <- file.path(fixture_dir, "shared")
  dir.create(project_dir, recursive = TRUE)
  dir.create(shared_dir)
  annotations_path <- file.path(shared_dir, "annotations.rds")
  annotation_data <- normalize_annotation_dataframe(data.frame(
    user = "Alice", id = 1, sourcekmz = "survey.kmz", imagefile = "tree.jpg",
    feature_type = "Point-map", radius = NA_real_, geometry = "",
    dd1 = "tree", dd2 = "", dd3 = "", dd4 = "", stringsAsFactors = FALSE
  ))
  saveRDS(annotation_data, annotations_path)
  yaml_path <- file.path(project_dir, "project.yml")

  for (path in c("../shared/annotations.rds", normalizePath(annotations_path))) {
    config <- default_app_config(".")
    config$annotationsFile <- path
    configr::write.config(config, yaml_path, write.type = "yaml")
    runtime <- create_app_state(
      build_runtime_context(yaml_path, initialize = FALSE, golem_options = list())
    )

    shiny::testServer(mod_control_form_server, args = list(r = runtime), {
      session$setInputs(user_name = "Alice")
      expect_equal(r$user_annotations_file_name, normalizePath(annotations_path))
      expect_equal(r$user_annotations_data, annotation_data)
    })
  }
})


test_that("saving settings preserves a portable relative project folder in YAML", {
  project_dir <- tempfile("save-relative-project-")
  dir.create(project_dir)
  yaml_path <- file.path(project_dir, "project.yml")
  configr::write.config(default_app_config("."), yaml_path, write.type = "yaml")
  context <- build_runtime_context(yaml_path, initialize = FALSE, golem_options = list())
  runtime <- create_app_state(context)
  shiny::isolate(runtime$config$appTheme <- "flatly")

  shiny::isolate(save_user_config("appTheme", runtime = runtime))
  saved_config <- configr::read.config(yaml_path)

  expect_equal(saved_config$projectFolder, ".")
  expect_equal(saved_config$appTheme, "flatly")
  expect_equal(shiny::isolate(runtime$config$projectFolder), normalizePath(project_dir))
  expect_equal(
    build_runtime_context(yaml_path, initialize = FALSE, golem_options = list())$data_dir,
    normalizePath(project_dir)
  )
})
