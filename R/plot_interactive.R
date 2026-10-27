#' Make any vrm plot interactive
#'
#' Converts a ggplot into a \pkg{plotly} widget: hover to read exact
#' estimates and intervals, drag to zoom, click legend entries to hide
#' groups. Works for [plot_predictions()], [plot_contrasts()],
#' [plot_sunflower()], [plot_categories()], [plot_compare()], [gg_coef()],
#' [plot_trajectories()], [plot_missing()] and [plot_draws()] with
#' `type = "density"` or `"histogram"`. Plots combined with \pkg{patchwork}
#' and \pkg{ggdist} layers are not supported by plotly.
#'
#' When the plot's data has `estimate`, `lower` and `upper` columns, the
#' tooltip shows the cell (e.g. `Infl: High`), the estimate and its interval.
#' Otherwise plotly's default tooltip is used.
#'
#' @param p A ggplot.
#' @param digits Digits shown in tooltips. Default `3`.
#' @return A plotly htmlwidget. In Quarto or R Markdown HTML output it
#'   renders inline.
#' @export
#' @examples
#' \dontrun{
#' fit <- fit_model(mtcars, "mpg", treatment = "wt", moderator = "am", quiet = TRUE)
#' plot_interactive(plot_predictions(predict_at(fit, list(wt = 2:5, am = 0:1))))
#' }
plot_interactive <- function(p, digits = 3) {
  if (!requireNamespace("plotly", quietly = TRUE))
    stop("Package 'plotly' is required for interactive plots.", call. = FALSE)
  if (inherits(p, "patchwork"))
    stop("plotly cannot convert patchwork layouts; pass one panel at a time.", call. = FALSE)
  if (!inherits(p, "ggplot")) stop("`p` must be a ggplot.", call. = FALSE)
  if (any(vapply(p$layers, function(l) inherits(l$geom, "GeomSlabinterval"), logical(1))))
    stop("plotly cannot draw ggdist layers; use plot_draws(type = \"density\").", call. = FALSE)

  tooltip <- "all"
  # A per-row text aesthetic splits stat layers (histograms, densities) into
  # one group per row, so the custom tooltip is only used for identity layers.
  identity_only <- all(vapply(p$layers, function(l) inherits(l$stat, "StatIdentity"), logical(1)))
  if (identity_only && is.data.frame(p$data) && all(c("estimate", "lower", "upper") %in% names(p$data))) {
    p$data$.tooltip <- .tooltip_text(p$data, digits)
    p <- p + ggplot2::aes(text = .data$.tooltip)
    tooltip <- "text"
  }
  plotly::ggplotly(p, tooltip = tooltip) |>
    plotly::config(displaylogo = FALSE)
}

.tooltip_text <- function(d, digits) {
  stats <- c("estimate", "lower", "upper", "se", "p", "pr_positive", "n_obs", "n_miss", "std")
  keys <- setdiff(names(d), c(stats, ".tooltip"))
  keys <- keys[!startsWith(keys, ".") | keys %in% c(".category", ".model")]
  f <- function(v) formatC(v, digits = digits, format = "f")
  lines <- lapply(keys, function(k) paste0(sub("^\\.", "", k), ": ", d[[k]]))
  est <- paste0("Estimate: ", f(d$estimate), " [", f(d$lower), ", ", f(d$upper), "]")
  out <- do.call(paste, c(lines, list(est, sep = "<br>")))
  if ("pr_positive" %in% names(d)) out <- paste0(out, "<br>Pr(> 0): ", f(d$pr_positive))
  out
}
