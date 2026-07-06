# Launch the built-in Shiny app for leafareaR
#
# This file provides a simple launcher for the package Shiny app.
#' Launch the built-in Shiny application
#'
#' Opens the interactive `leafareaR` Shiny app, which provides a graphical
#' interface for loading example data or uploading user data, exploratory
#' analysis, model fitting, evaluation, ranking, and prediction.
#'
#' @param ... Additional arguments passed to `shiny::runApp()`.
#'
#' @return Launches the application.
#'
#' @examples
#' app_dir <- system.file("shiny", "leafareaR-app", package = "leafareaR")
#' dir.exists(app_dir)
#' if (interactive()) {
#'   run_leafareaR_app()
#' }
#' @export
run_leafareaR_app <- function(...) {
  if (!requireNamespace("shiny", quietly = TRUE)) {
    stop(
      "Package 'shiny' must be installed to run the leafareaR app.",
      call. = FALSE
    )
  }

  app_dir <- system.file("shiny", "leafareaR-app", package = "leafareaR")

  if (identical(app_dir, "") || !dir.exists(app_dir)) {
    stop(
      "The Shiny app directory was not found inside the package.",
      call. = FALSE
    )
  }

  shiny::runApp(appDir = app_dir, ...)
}
