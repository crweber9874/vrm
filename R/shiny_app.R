#' Run Shiny App for Ordered Regression Models
#'
#' Launches an interactive Shiny application for exploring ordered logit and probit models.
#'
#' @param ... Additional arguments passed to shiny::runApp()
#'
#' @return No return value, launches Shiny app
#' @section Deprecated:
#' Use [run_pipeline()] instead.
#' @export
#'
#' @examples
#' \dontrun{
#' run_shiny_app()
#' }
run_shiny_app <- function(...) {
  .Deprecated("run_pipeline", package = "vrm")
  return(run_pipeline(...))
  if (!requireNamespace("shiny", quietly = TRUE)) {
    stop("Package 'shiny' is required. Please install it with: install.packages('shiny')")
  }

  app_dir <- system.file("shiny-examples", "ordinal_models", package = "vrm")

  if (app_dir == "") {
    stop("Could not find Shiny app directory. Try re-installing the package.")
  }

  shiny::runApp(app_dir, ...)
}
