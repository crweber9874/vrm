#' Launch the VRM Simulator app
#'
#' A menu-driven Shiny app for frequentist simulation studies, built on
#' [sim_dgp()], [sim_study()], [sim_summary()] and [plot_sim()]. Pick a
#' scenario (omitted confounder, clustering, heteroskedasticity, measurement
#' error, overdispersion, non-collapsibility, false positives, interaction
#' power, ordinal outcomes), adjust the data-generating process, run the
#' Monte Carlo study, and build any figure from menus, static or interactive
#' (plotly). The Code tab writes the whole study as an R script.
#'
#' @param ... Passed to `shiny::runApp()`, e.g. `launch.browser = TRUE`.
#' @return Called for its side effect of running the app.
#' @seealso [run_pipeline()] for fitting models to data.
#' @export
#' @examples
#' if (interactive()) run_simulator()
run_simulator <- function(...) {
  pkgs <- c("shiny", "bslib", "DT", "plotly", "sandwich")
  miss <- pkgs[!vapply(pkgs, requireNamespace, logical(1), quietly = TRUE)]
  if (length(miss))
    stop("The simulator needs: ", paste(miss, collapse = ", "),
         ". Install with install.packages().", call. = FALSE)
  app <- system.file("shiny", "simulator", package = "vrm")
  if (app == "") stop("Could not find the app. Try reinstalling vrm.", call. = FALSE)
  shiny::runApp(app, ...)
}
