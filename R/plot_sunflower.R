#' Sunflower plot: predictions drawn over the respondents behind them
#'
#' Plots predictions from [predict_at()] and surrounds each one with a cluster
#' of dots, one per observed respondent in that cell of the analysis sample
#' (and, for ordinal and nominal models, who gave that response). The
#' estimate shows what the model implies; the size of the flower shows how
#' much data supports it. Dots are placed with
#' `vayr::position_sunflowerdodge()`.
#'
#' Respondents are matched to cells by their observed values of the `at`
#' variables, so the plot is most useful when those variables are discrete.
#' Respondents whose values are not in `at` are left out, and a message says
#' how many.
#'
#' @param pred Output of [predict_at()].
#' @param x,color,facet Column names. Defaults: `x` is `.category` if present,
#'   otherwise the first `at` variable; `color` and `facet` take the next
#'   ones.
#' @param style `"interval"` (default) draws the estimate with an error bar;
#'   `"lollipop"` draws a stem from zero to the estimate.
#' @param line Connect estimates across `x` within each color? Default
#'   `FALSE`.
#' @param flip Flip the axes? Default `FALSE`.
#' @param colors Optional vector of colors for the `color` groups. Defaults to
#'   a grey scale that prints well.
#' @param labs Passed to `ggplot2::labs()`.
#' @param dodge Dodge width shared by flowers and estimates. Default `0.5`.
#' @param density,aspect_ratio Passed to `vayr::position_sunflowerdodge()`.
#' @param flower_size,flower_alpha Size and transparency of respondent dots.
#'
#' @return A ggplot.
#' @seealso [predict_at()], [plot_predictions()]
#' @export
#' @examples
#' \dontrun{
#' housing <- tidyr::uncount(MASS::housing, Freq)
#' fit <- fit_model(housing, "Sat", treatment = "Infl", moderator = "Cont",
#'                  family = "ordinal")
#' pred <- predict_at(fit, list(Infl = c("Low", "High"), Cont = c("Low", "High")))
#' plot_sunflower(pred)
#' plot_sunflower(pred, style = "lollipop", flip = TRUE)
#' }
plot_sunflower <- function(pred, x = NULL, color = NULL, facet = NULL,
                           style = c("interval", "lollipop"), line = FALSE,
                           flip = FALSE, colors = NULL, labs = list(),
                           dodge = 0.5, density = 50, aspect_ratio = 5,
                           flower_size = 0.2, flower_alpha = 0.25) {
  style <- match.arg(style)
  if (!requireNamespace("vayr", quietly = TRUE))
    stop("Package 'vayr' is required for sunflower plots.", call. = FALSE)
  src <- attr(pred, "source")
  if (is.null(src)) stop("`pred` must come from predict_at().", call. = FALSE)

  keys <- .plot_keys(pred, c("estimate", "lower", "upper", "n_obs", "n_miss"))
  roles <- .assign_roles(keys, x, color, facet)
  flowers <- .flower_data(pred, src, keys)
  pd <- .as_discrete(pred, roles$x, roles$color, roles$facet)
  flowers <- .as_discrete(flowers, roles$x, roles$color, roles$facet)
  for (v in c(roles$x, roles$color, roles$facet))
    flowers[[v]] <- factor(as.character(flowers[[v]]), levels = levels(pd[[v]]))

  col <- if (is.null(roles$color)) NULL else rlang::sym(roles$color)
  dodge_pos <- ggplot2::position_dodge(width = dodge)

  p <- ggplot2::ggplot(pd, ggplot2::aes(.data[[roles$x]], .data$estimate,
                                        colour = !!col, group = !!col)) +
    ggplot2::geom_point(
      data = flowers, ggplot2::aes(.data[[roles$x]], .data$estimate, colour = !!col),
      position = .position_sunflowerdodge(dodge, density, aspect_ratio),
      size = flower_size, alpha = flower_alpha, inherit.aes = FALSE)

  p <- if (style == "interval") {
    p + ggplot2::geom_errorbar(ggplot2::aes(ymin = .data$lower, ymax = .data$upper),
                               position = dodge_pos, width = 0.1, linewidth = 0.8)
  } else {
    p + ggplot2::geom_linerange(ggplot2::aes(ymin = 0, ymax = .data$estimate),
                                position = dodge_pos, linewidth = 0.5, alpha = 0.6)
  }
  p <- p + ggplot2::geom_point(position = dodge_pos, size = 2.5)
  if (line) p <- p + ggplot2::geom_line(position = dodge_pos)

  p <- p + if (is.null(colors)) ggplot2::scale_colour_grey(start = 0.65, end = 0)
           else ggplot2::scale_colour_manual(values = colors)
  if (flip) p <- p + ggplot2::coord_flip()
  .finish_plot(p, roles$facet,
               utils::modifyList(list(x = roles$x, y = "Predicted outcome"), labs), pred)
}

# vayr 1.0.0's PositionSunflowerDodge calls an unqualified `PositionDodge`, so
# it fails unless ggplot2 is attached. This child fixes the lookup and keeps
# vayr's own sunflower layout.
.position_sunflowerdodge <- function(width, density, aspect_ratio) {
  sunflower <- utils::getFromNamespace("sunflower", "vayr")
  ggplot2::ggproto(NULL, utils::getFromNamespace("PositionSunflowerDodge", "vayr"),
    width = width, density = density, aspect_ratio = aspect_ratio,
    setup_params = function(self, data) {
      ggplot2::ggproto_parent(ggplot2::PositionDodge, self)$setup_params(data)
    },
    compute_panel = function(self, data, params, scales) {
      data <- ggplot2::ggproto_parent(ggplot2::PositionDodge, self)$compute_panel(data, params, scales)
      flowers <- split(data, interaction(data$x, data$y, data$group, drop = TRUE))
      do.call(rbind, lapply(flowers, function(f) {
        f$x <- sunflower(x = f$x, density = self$density, aspect_ratio = self$aspect_ratio)
        f$y <- sunflower(y = f$y, density = self$density, aspect_ratio = self$aspect_ratio)
        f
      }))
    })
}

# One row per plotted respondent: their cell's keys and estimate.
.flower_data <- function(pred, src, keys) {
  d <- src$data
  at_vars <- setdiff(keys, ".category")
  obs <- tibble::as_tibble(lapply(d[at_vars], as.character))
  if (".category" %in% keys) obs$.category <- as.character(d[[src$outcome]])
  cells <- dplyr::mutate(pred[c(keys, "estimate")],
                         dplyr::across(dplyr::all_of(keys), as.character))
  flowers <- dplyr::inner_join(obs, cells, by = keys)
  dropped <- nrow(obs) - nrow(flowers)
  if (dropped > 0)
    message(dropped, " respondent(s) not plotted: their values of ",
            paste(at_vars, collapse = ", "), " are not in `at`.")
  flowers
}
