panorama_test_project <- function() {
  directory <- tempfile("pannotator-panorama-project-")
  dir.create(directory)
  filename <- file.path(directory, "project.yml")
  writeLines(c('projectFolder: "."', "askGuidedTourOnStartup: false"), filename)
  list(directory = directory, filename = filename)
}


panorama_test_restore_resource_paths <- function() {
  original <- shiny::resourcePaths()
  function() {
    for (prefix in setdiff(names(shiny::resourcePaths()), names(original))) {
      shiny::removeResourcePath(prefix)
    }
    for (prefix in names(original)) {
      shiny::addResourcePath(prefix, original[[prefix]])
    }
  }
}


panorama_test_http_get <- function(port, path) {
  connection <- socketConnection(
    host = "127.0.0.1", port = port, blocking = TRUE,
    open = "a+b", timeout = 5
  )
  on.exit(close(connection), add = TRUE)
  request <- paste0(
    "GET ", path, " HTTP/1.1\r\n",
    "Host: 127.0.0.1\r\n",
    "Accept-Encoding: identity\r\n",
    "Connection: close\r\n\r\n"
  )
  writeBin(charToRaw(request), connection)
  flush(connection)

  response <- raw()
  repeat {
    chunk <- readBin(connection, "raw", n = 65536L)
    if (!length(chunk)) break
    response <- c(response, chunk)
  }

  separator <- as.raw(c(13, 10, 13, 10))
  candidates <- seq_len(max(0L, length(response) - 3L))
  header_end <- candidates[vapply(candidates, function(position) {
    identical(response[position + 0:3], separator)
  }, logical(1))][1L]
  if (is.na(header_end)) {
    stop("The static file server did not return complete HTTP headers.")
  }
  lines <- strsplit(rawToChar(response[seq_len(header_end - 1L)]), "\r\n", fixed = TRUE)[[1L]]
  header_lines <- lines[-1L]
  headers <- as.list(stats::setNames(
    trimws(sub("^[^:]+:", "", header_lines)),
    tolower(sub(":.*$", "", header_lines))
  ))
  body_start <- header_end + length(separator)
  body <- if (body_start <= length(response)) response[body_start:length(response)] else raw()
  list(status = lines[[1L]], headers = headers, body = body)
}


test_that("run_app preserves app options and callbacks while configuring temporary resources", {
  # The explicit project supplies the config; avoid writing default user files.
  testthat::local_mocked_bindings(initialize_config = function() invisible(NULL))
  project <- panorama_test_project()
  on.exit(unlink(c(project$filename, project$directory)), add = TRUE)
  restore_paths <- panorama_test_restore_resource_paths()
  on.exit(restore_paths(), add = TRUE)

  started <- FALSE
  on_start <- function() started <<- TRUE
  app_options <- list(port = 43210L, launch.browser = FALSE)
  app <- run_app(
    projectSettingsFile = project$filename,
    onStart = on_start,
    options = app_options,
    enableBookmarking = "disable",
    uiPattern = "/viewer",
    custom_option = "preserved"
  )

  expect_s3_class(app, "shiny.appobj")
  expect_identical(app$onStart, on_start)
  expect_false(started)
  expect_identical(app$options, app_options)
  expect_identical(app$serverFuncSource(), app_server)
  expect_identical(app$appOptions$golem_options$custom_option, "preserved")
  expect_identical(app$appOptions$golem_options$projectSettingsFile, project$filename)
  expect_null(app$httpHandler(list(PATH_INFO = "/another-route", REQUEST_METHOD = "GET")))

  expect_named(app$staticPaths, "temp_dir")
  temporary_path <- app$staticPaths$temp_dir
  expect_s3_class(temporary_path, "staticPath")
  expect_equal(temporary_path$path, normalizePath(tempdir(), winslash = "/", mustWork = TRUE))
  expect_equal(unname(temporary_path$options$headers["Cache-Control"]), "no-store")
  expect_equal(unname(temporary_path$options$headers["X-Content-Type-Options"]), "nosniff")
})


test_that("UI rendering and project reloads retain the app-owned temporary resource mapping", {
  testthat::local_mocked_bindings(initialize_config = function() invisible(NULL))
  restore_paths <- panorama_test_restore_resource_paths()
  on.exit(restore_paths(), add = TRUE)
  projects <- list(panorama_test_project(), panorama_test_project())
  on.exit({
    for (project in projects) unlink(c(project$filename, project$directory))
  }, add = TRUE)

  # Simulate an older package version already used in this R process.
  shiny::addResourcePath("temp_dir", tempdir())
  expect_true("temp_dir" %in% names(shiny::resourcePaths()))
  app <- run_app(projectSettingsFile = projects[[1L]]$filename)
  expect_false("temp_dir" %in% names(shiny::resourcePaths()))
  temporary_path <- app$staticPaths$temp_dir

  runtime_directories <- character()
  for (project in projects) {
    query <- project_settings_load_query(project$filename)
    ui <- app_ui(list(QUERY_STRING = query))
    golem::expect_shinytaglist(ui)
    expect_false("temp_dir" %in% names(shiny::resourcePaths()))
    expect_equal(
      unname(shiny::resourcePaths()["app_data"]),
      normalizePath(project$directory, winslash = "/", mustWork = TRUE)
    )

    context <- current_runtime_context(initialize = FALSE, query_string = query)
    runtime_directories <- c(runtime_directories, context$runtime_temp_dir)
    runtime <- create_app_state(context)
    image_path <- file.path(context$runtime_temp_dir, "kmz", "files", "image.jpg")
    expect_match(runtime_resource_url(image_path, runtime), "^/temp_dir/")
    expect_identical(app$staticPaths$temp_dir, temporary_path)
  }
  expect_false(identical(runtime_directories[[1L]], runtime_directories[[2L]]))
})


test_that("temporary panorama responses disable caching and preserve bytes without changing public resources", {
  testthat::local_mocked_bindings(initialize_config = function() invisible(NULL))
  restore_paths <- panorama_test_restore_resource_paths()
  on.exit(restore_paths(), add = TRUE)
  project <- panorama_test_project()
  on.exit(unlink(c(project$filename, project$directory)), add = TRUE)
  app <- run_app(projectSettingsFile = project$filename)

  temporary_file <- tempfile("pannotator-panorama-", fileext = ".jpg")
  public_directory <- tempfile("pannotator-public-")
  dir.create(public_directory)
  public_file <- file.path(public_directory, "image.jpg")
  on.exit(unlink(c(temporary_file, public_file, public_directory)), add = TRUE)
  payload <- as.raw(c(0, 1, 10, 13, 127, 128, 255))
  writeBin(payload, temporary_file)
  writeBin(payload, public_file)

  port <- httpuv::randomPort(min = 30000L, max = 60000L)
  server <- httpuv::startServer("127.0.0.1", port, list(
    staticPaths = c(app$staticPaths, list(public = httpuv::staticPath(public_directory))),
    call = function(request) list(status = 404L, headers = list(), body = "Not found")
  ))
  on.exit(server$stop(), add = TRUE, after = FALSE)

  # httpuv serves static files on its background thread, so no R event loop or
  # external HTTP client is needed while this blocking socket reads the reply.
  temporary <- panorama_test_http_get(port, paste0("/temp_dir/", basename(temporary_file)))
  public <- panorama_test_http_get(port, "/public/image.jpg")

  expect_match(temporary$status, "^HTTP/[0-9.]+ 200")
  expect_identical(temporary$headers[["cache-control"]], "no-store")
  expect_identical(temporary$headers[["x-content-type-options"]], "nosniff")
  expect_match(temporary$headers[["content-type"]], "^image/jpeg")
  expect_identical(temporary$body, payload)
  expect_match(public$status, "^HTTP/[0-9.]+ 200")
  expect_false(identical(public$headers[["cache-control"]], "no-store"))
  expect_identical(public$body, payload)
})
