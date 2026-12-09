#' Run the Shiny Application
#'
#' `run_app()` starts the Shiny application contained in this package, with an option to load settings from a YAML file using `projectSettingsFile = "pathToYamlFile"`.
#'
#' @details This function initializes and runs the Shiny app developed with the golem framework.
#' It optionally loads application-specific settings from a YAML file, which can be useful for project-specific configurations.
#' Project YAML files can be exported from the Settings panel inside the app.
#' To load a project after launch, choose Settings > Project Settings > Load Project YAML
#' and select a .yaml or .yml file. The app reloads with that project's settings and
#' supporting files. Reopen your KMZ to continue annotating.
#' A relative projectFolder is resolved from the YAML file's directory; use "."
#' for files beside the YAML. Lookup CSV, help PDF, and annotation paths are
#' resolved from projectFolder. Absolute paths are also supported. Saving Settings
#' preserves a relative projectFolder.
#' The project file dialogs offer Home and detected drive locations. On Windows,
#' local and mapped drive letters are available to the R session.
#'
#' @param projectSettingsFile Optional path to a project YAML file to load at startup.
#' @param ... Additional arguments to pass to `golem_opts`. See `?golem::get_golem_options` for more details.
#' @inheritParams shiny::shinyApp
#'
#' @return No return value, called for side effects. Launches the Shiny app.
#' @export
#' @importFrom shiny shinyApp
#' @importFrom golem with_golem_options
#'
#' @examples
#' if (interactive()) {
#'   # Example: Run the application with default settings
#'
#'   options(shiny.maxRequestSize = 9000 * 1024^2)
#'
#'   run_app()
#'
#'   # Example: Run the application with a project YAML exported from Settings
#'   run_app(projectSettingsFile = "C:/test-project.yml")
#' }
run_app <- function(
  onStart = NULL,
  options = list(),
  enableBookmarking = NULL,
  uiPattern = "/",
  projectSettingsFile = NULL,
  ...
) {
  runtime_context <- build_runtime_context(
    projectSettingsFile = projectSettingsFile,
    initialize = TRUE
  )
  golem_opts <- list(...)
  golem_opts$projectSettingsFile <- NULL
  golem_opts$runtime_context <- NULL
  golem_opts <- c(
    golem_opts,
    list(
      projectSettingsFile = projectSettingsFile,
      runtime_context = runtime_context
    )
  )

  app <- shinyApp(
    ui = app_ui,
    server = app_server,
    onStart = onStart,
    options = options,
    enableBookmarking = enableBookmarking,
    uiPattern = uiPattern
  )

  # An older app in this R session may have registered the same prefix without
  # headers. Keep one mapping so it cannot replace the no-store static path.
  if ("temp_dir" %in% names(shiny::resourcePaths())) {
    shiny::removeResourcePath("temp_dir")
  }
  # Large panoramas can fail in Chromium's HTTP disk cache before the viewer
  # receives them. Bypass storage only for temporary runtime files; keep native
  # static-file serving and normal caching for the rest of the app.
  app$staticPaths$temp_dir <- httpuv::staticPath(
    tempdir(),
    headers = list(
      `Cache-Control` = "no-store",
      `X-Content-Type-Options` = "nosniff"
    )
  )

  with_golem_options(
    app = app,
    golem_opts = golem_opts
  )
}
