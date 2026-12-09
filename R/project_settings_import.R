#' @noRd
project_settings_file_from_query <- function(query_string = NULL) {
  project_file <- shiny::parseQueryString(query_string)$projectSettingsFile

  if (!is.character(project_file) || length(project_file) != 1L ||
      is.na(project_file) || !nzchar(project_file)) {
    return(NULL)
  }

  project_file
}


#' @noRd
project_settings_load_query <- function(file_path, query_string = NULL) {
  if (!is.character(file_path) || length(file_path) != 1L ||
      is.na(file_path) || !nzchar(file_path) ||
      !tolower(tools::file_ext(file_path)) %in% c("yaml", "yml")) {
    stop("Select a project .yaml or .yml file.", call. = FALSE)
  }
  if (!file.exists(file_path) || dir.exists(file_path)) {
    stop("Project settings file not found: ", file_path, call. = FALSE)
  }

  config <- configr::read.config(file_path, file.type = "yaml")
  if (!is.list(config) || length(config) == 0L || is.null(names(config)) ||
      any(!nzchar(names(config)))) {
    stop("Project YAML must contain named settings.", call. = FALSE)
  }

  # Validate with the startup loader before changing the active project.
  context <- build_runtime_context(
    projectSettingsFile = file_path,
    initialize = FALSE,
    golem_options = list()
  )
  query <- shiny::parseQueryString(query_string)
  query <- query[names(query) != "projectSettingsFile"]
  query$projectSettingsFile <- normalizePath(
    context$config_path,
    winslash = "/",
    mustWork = TRUE
  )
  encode <- function(value) utils::URLencode(value, reserved = TRUE, repeated = TRUE)

  paste0(
    "?",
    paste0(
      vapply(names(query), encode, character(1)), "=",
      vapply(query, encode, character(1)),
      collapse = "&"
    )
  )
}
