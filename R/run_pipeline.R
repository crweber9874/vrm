#' Launch the VRM Pipeline app
#'
#' A guided Shiny app for the full workflow: load data, choose variables,
#' recode, fit a model (`lm` or `brms`, with priors), diagnose and test
#' sensitivity, and visualize. Every step is written to an R script that you
#' can download, so the analysis can be reproduced and checked.
#'
#' @param ... Passed to `shiny::runApp()`, e.g. `launch.browser = TRUE`.
#' @return Called for its side effect of running the app.
#' @export
#' @examples
#' if (interactive()) run_pipeline()
run_pipeline <- function(...) {
  pkgs <- c("shiny", "bslib", "DT", "patchwork")
  miss <- pkgs[!vapply(pkgs, requireNamespace, logical(1), quietly = TRUE)]
  if (length(miss))
    stop("The pipeline needs: ", paste(miss, collapse = ", "),
         ". Install with install.packages().", call. = FALSE)
  app <- system.file("shiny", "pipeline", package = "vrm")
  if (app == "") stop("Could not find the app. Try reinstalling vrm.", call. = FALSE)
  shiny::runApp(app, ...)
}
