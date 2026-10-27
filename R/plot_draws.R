#' Plot the full distribution of predictions or effects
#'
#' [plot_predictions()] and [plot_contrasts()] reduce each estimate to a point
#' and an interval. This plot shows every draw behind those numbers, so you
#' can see skew, long tails, and how much of the distribution falls on each
#' side of zero. For [contrast_at()] output, the share of draws above zero is
#' printed next to each distribution. Treat it as a description of the
#' posterior (or of the simulated sampling distribution for `engine = "ml"`),
#' not as a p-value.
#'
#' @param x Output of [predict_at()] or [contrast_at()].
#' @param y,color,facet Column names. Defaults: `y` is `.category` if present,
#'   otherwise the first `at` variable; `color` and `facet` take the next
#'   ones.
#' @param type `"halfeye"` (density plus median and 66%/95% intervals; needs
#'   \pkg{ggdist}), `"density"` or `"histogram"` (one row per `y` value;
#'   these two work with [plot_interactive()]).
#' @param labs Passed to `ggplot2::labs()`.
#' @return A ggplot.
#' @seealso [predict_at()], [contrast_at()], [gg_posterior_ridges()]
#' @export
#' @examples
#' fit <- fit_model(mtcars, "mpg", treatment = "wt", moderator = "am", quiet = TRUE)
#' plot_draws(contrast_at(fit, "wt", c(2, 3), at = list(am = 0:1)), type = "density")
plot_draws <- function(x, y = NULL, color = NULL, facet = NULL,
                       type = c("halfeye", "density", "histogram"), labs = list()) {
  type <- match.arg(type)
  draws <- attr(x, "draws")
  if (is.null(draws)) stop("`x` must come from predict_at() or contrast_at().", call. = FALSE)
  if (type == "halfeye" && !requireNamespace("ggdist", quietly = TRUE)) {
    message("Package 'ggdist' not installed; using type = \"density\".")
    type <- "density"
  }
  ct <- attr(x, "contrast")
  keys <- .plot_keys(x, c("estimate", "lower", "upper", "pr_positive", "n_obs", "n_miss"))
  draws <- dplyr::filter(draws, .data$.draw > 0)

  if (!length(keys)) {
    draws$.term <- "Effect"
    x$.term <- "Effect"
    roles <- list(x = ".term", color = NULL, facet = NULL)
  } else {
    roles <- .assign_roles(keys, y, color, facet)
  }
  draws <- .as_discrete(draws, roles$x, roles$color, roles$facet)
  for (v in c(roles$x, roles$color, roles$facet)) draws[[v]] <- .rev_levels(draws[[v]])
  col <- if (is.null(roles$color)) NULL else rlang::sym(roles$color)

  p <- ggplot2::ggplot(draws, ggplot2::aes(.data$.epred, .data[[roles$x]],
                                           fill = !!col, colour = !!col))
  if (!is.null(ct)) p <- p + ggplot2::geom_vline(xintercept = 0, linetype = "dashed", colour = "grey50")
  p <- p + switch(type,
    halfeye = ggdist::stat_halfeye(alpha = 0.6, position = ggplot2::position_dodge(width = 0.6),
                                   .width = c(0.66, 0.95)),
    density = ggplot2::geom_density(ggplot2::aes(y = ggplot2::after_stat(density)), alpha = 0.4),
    histogram = ggplot2::geom_histogram(ggplot2::aes(y = ggplot2::after_stat(density)),
                                        bins = 40, alpha = 0.5, position = "identity"))
  if (type != "halfeye") p <- p + ggplot2::facet_grid(rows = ggplot2::vars(.data[[roles$x]]))

  if (!is.null(ct) && is.null(roles$color)) {
    lab <- dplyr::mutate(.as_discrete(x, roles$x, roles$facet),
                         .lab = sprintf("Pr(> 0) = %.2f", .data$pr_positive))
    lab[[roles$x]] <- factor(lab[[roles$x]], levels = levels(draws[[roles$x]]))
    if (type == "halfeye")
      p <- p + ggplot2::geom_text(data = lab, ggplot2::aes(x = Inf, y = .data[[roles$x]], label = .data$.lab),
                                  inherit.aes = FALSE, hjust = 1.05, vjust = -0.6, size = 3)
  }
  xlab <- if (is.null(ct)) "Predicted outcome" else
    paste0("Change in outcome: ", ct$treatment, " from ", ct$values[1], " to ", ct$values[2])
  ylab <- if (roles$x == ".term" || type != "halfeye") NULL else roles$x
  .finish_plot(p, roles$facet, utils::modifyList(list(x = xlab, y = ylab), labs), x)
}

#' Plot predicted shares of each response category
#'
#' For ordinal and nominal models: one stacked bar per cell of `at`, split
#' into the predicted probability of each response. Bars sum to 1, so shifts
#' between categories are easy to see. Intervals are not shown; use
#' [plot_predictions()] or [plot_draws()] for those.
#'
#' @param pred Output of [predict_at()] for an ordinal or nominal model.
#' @param x,facet Column names. Defaults: the first and second `at`
#'   variables.
#' @param type `"stacked"` (default) or `"dodged"` bars.
#' @param labels Print the percentage inside each segment? Default `TRUE`.
#' @param labs Passed to `ggplot2::labs()`.
#' @return A ggplot.
#' @seealso [predict_at()], [plot_predictions()]
#' @export
#' @examples
#' housing <- tidyr::uncount(MASS::housing, Freq)
#' fit <- fit_model(housing, "Sat", treatment = "Infl", family = "ordinal", quiet = TRUE)
#' plot_categories(predict_at(fit, list(Infl = c("Low", "Medium", "High"))))
plot_categories <- function(pred, x = NULL, facet = NULL, type = c("stacked", "dodged"),
                            labels = TRUE, labs = list()) {
  type <- match.arg(type)
  keys <- .plot_keys(pred, c("estimate", "lower", "upper", "n_obs", "n_miss"))
  if (!".category" %in% keys)
    stop("`pred` has no `.category` column; use an ordinal or nominal model.", call. = FALSE)
  roles <- .assign_roles(setdiff(keys, ".category"), x, NULL, facet)
  if (is.null(roles$x)) {
    pred$.cell <- "All"
    roles$x <- ".cell"
  }
  roles$facet <- roles$color
  d <- .as_discrete(pred, roles$x, roles$facet)
  d$.category <- .rev_levels(factor(d$.category))
  dark <- as.integer(d$.category) <= nlevels(d$.category) / 2
  d$.ink <- if (type == "stacked") ifelse(dark, "white", "grey10") else "grey20"

  pos <- if (type == "stacked") ggplot2::position_stack() else ggplot2::position_dodge(width = 0.9)
  p <- ggplot2::ggplot(d, ggplot2::aes(.data[[roles$x]], .data$estimate, fill = .data$.category)) +
    ggplot2::geom_col(position = pos, width = 0.75, colour = "white") +
    ggplot2::scale_fill_brewer(palette = "Blues", direction = -1,
                               guide = ggplot2::guide_legend(reverse = TRUE)) +
    ggplot2::scale_y_continuous(labels = function(v) paste0(round(100 * v), "%"))
  if (labels) {
    lpos <- if (type == "stacked") ggplot2::position_stack(vjust = 0.5) else ggplot2::position_dodge(width = 0.9)
    p <- p + ggplot2::geom_text(ggplot2::aes(label = ifelse(.data$estimate >= 0.05,
                                                            sprintf("%.0f%%", 100 * .data$estimate), ""),
                                colour = .data$.ink), position = lpos, size = 3,
                            vjust = if (type == "stacked") 0.5 else -0.3) +
      ggplot2::scale_colour_identity()
  }
  xlab <- if (roles$x == ".cell") NULL else roles$x
  .finish_plot(p, roles$facet, utils::modifyList(
    list(x = xlab, y = "Predicted share", fill = "Response"), labs), pred)
}
