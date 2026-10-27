#' Lollipop plot of group means by period, with marginal effects alongside
#'
#' Left panel: one lollipop per item, group and period, with the estimate as
#' a point (hollow for the first period, filled for the second), its interval
#' as a bar, and a stem from `stem_from`. Right panel (when `effects` is
#' given): the marginal effects for the same items, on the same rows. Both
#' panels share one numeric y scale, so items line up exactly.
#'
#' `style = "dumbbell"` puts both periods of a group on one row, joined by a
#' line, which makes the change within a group easier to read than its level.
#'
#' Both data frames are already-summarised estimates, from any model or
#' engine: for example [predict_at()] / [contrast_at()] output, or posterior
#' summaries computed elsewhere.
#'
#' @param means A [lollipop_effects()] result, or a data frame with one row
#'   per item, group and period, and
#'   columns `estimate`, `lower`, `upper` (or the names given below).
#' @param effects Optional data frame of marginal effects with one row per
#'   item (and per group, if it has the `group` column).
#' @param item,group,period Column names. `period` must have two levels in
#'   `means`; its factor order sets which is drawn hollow (first) and filled
#'   (second). Item order follows factor levels or first appearance, top to
#'   bottom.
#' @param estimate,lower,upper Column names of the estimate and its interval,
#'   shared by `means` and `effects`.
#' @param style `"lollipop"` (default) or `"dumbbell"`.
#' @param colors Named vector of colours for the groups. Default: Okabe-Ito.
#' @param effect_color Colour for effects when `effects` has no group column.
#' @param stem_from Where stems start. Default: the lower end of `x_limits`,
#'   else the smallest interval bound.
#' @param x_limits,x_breaks,x_labels Scale of the left panel, e.g.
#'   `x_limits = c(1, 5)`, `x_breaks = 1:5`, `x_labels = c("Oppose", ...)`.
#' @param titles Panel titles (left, right).
#' @param x_titles Axis titles (left, right).
#' @param widths Relative panel widths.
#' @param band Share of each item row used by its lollipops, in (0, 1).
#' @param base_size Base font size.
#' @return A \pkg{patchwork} object, or a ggplot when `effects` is `NULL`.
#' @seealso [plot_sunflower()], [plot_contrasts()]
#' @export
#' @examples
#' means <- expand.grid(item = c("March", "Recount", "Court"),
#'                      group = c("Trump voter", "Harris voter"),
#'                      period = c("Pre", "Post"))
#' means$estimate <- c(2.1, 2.6, 2.4, 2.3, 2.2, 2.5, 2.9, 3.4, 3.1, 2.2, 2.0, 2.4)
#' means$lower <- means$estimate - 0.15
#' means$upper <- means$estimate + 0.15
#' effects <- data.frame(item = rep(c("March", "Recount", "Court"), 2),
#'                       group = rep(c("Trump voter", "Harris voter"), each = 3),
#'                       estimate = c(0.8, 0.8, 0.7, -0.1, -0.2, -0.1))
#' effects$lower <- effects$estimate - 0.2
#' effects$upper <- effects$estimate + 0.2
#' plot_lollipop(means, effects, x_limits = c(1, 5))
#' plot_lollipop(means, effects, style = "dumbbell", x_limits = c(1, 5))
plot_lollipop <- function(means, effects = NULL, item = "item", group = "group",
                          period = "period", estimate = "estimate", lower = "lower",
                          upper = "upper", style = c("lollipop", "dumbbell"),
                          colors = NULL, effect_color = "grey20", stem_from = NULL,
                          x_limits = NULL, x_breaks = ggplot2::waiver(),
                          x_labels = ggplot2::waiver(),
                          titles = c("Means", "Marginal effects"),
                          x_titles = c("Estimate", "Change"),
                          widths = c(3, 2), band = 0.7, base_size = 11) {
  style <- match.arg(style)
  if (inherits(means, "vrm_lollipop")) {
    if (missing(x_titles))
      x_titles <- c("Estimate", sprintf("Change (%s − %s)", means$periods[2], means$periods[1]))
    effects <- effects %||% means$effects
    means <- means$means
  }
  .check_cols(means, c(item, group, period, estimate, lower, upper))
  if (!is.null(effects)) .check_cols(effects, c(item, estimate, lower, upper))
  if (band <= 0 || band >= 1) stop("`band` must be between 0 and 1.", call. = FALSE)

  lv_of <- function(x) if (is.factor(x)) levels(droplevels(x)) else unique(as.character(x))
  items <- lv_of(means[[item]])
  groups <- lv_of(means[[group]])
  periods <- lv_of(means[[period]])
  if (length(periods) != 2L) stop("`period` must have exactly two levels in `means`.", call. = FALSE)
  if (anyDuplicated(means[c(item, group, period)]))
    stop("`means` must have one row per item, group and period.", call. = FALSE)
  row_y <- stats::setNames(rev(seq_along(items)), items)

  colors <- colors %||% stats::setNames(
    rep_len(c("#0072B2", "#D55E00", "#009E73", "#CC79A7", "#E69F00", "#56B4E9"), length(groups)),
    groups)
  if (!all(groups %in% names(colors)))
    stop("`colors` must be named for every group: ", paste(groups, collapse = ", "), call. = FALSE)
  offsets <- function(k) if (k == 1L) 0 else seq(band / 2, -band / 2, length.out = k)

  m <- tibble::tibble(item = as.character(means[[item]]), group = as.character(means[[group]]),
                      period = factor(as.character(means[[period]]), levels = periods),
                      estimate = means[[estimate]], lower = means[[lower]], upper = means[[upper]])
  m$group <- factor(m$group, levels = groups)
  m$row <- if (style == "lollipop")
    as.integer(m$group) * 2L - 2L + as.integer(m$period) else as.integer(m$group)
  m$y <- unname(row_y[m$item]) + offsets(max(m$row, length(groups) * (1 + (style == "lollipop"))))[m$row]

  stem_from <- stem_from %||% if (!is.null(x_limits)) x_limits[1] else min(m$lower, na.rm = TRUE)
  y_scale <- ggplot2::scale_y_continuous(breaks = unname(row_y), labels = names(row_y),
                                         limits = c(0.5, length(items) + 0.5), expand = c(0, 0))
  theme <- theme_vrm(base_size = base_size) +
    ggplot2::theme(panel.grid.major.y = ggplot2::element_blank(),
                   plot.title = ggplot2::element_text(size = base_size, face = "bold"))

  left <- ggplot2::ggplot(m, ggplot2::aes(y = .data$y, colour = .data$group))
  left <- if (style == "lollipop") {
    left + ggplot2::geom_segment(ggplot2::aes(x = stem_from, xend = .data$estimate, yend = .data$y),
                                 linewidth = 0.4, alpha = 0.45)
  } else {
    left + ggplot2::geom_line(ggplot2::aes(x = .data$estimate, group = .data$y),
                              linewidth = 0.7, alpha = 0.6)
  }
  left <- left +
    ggplot2::geom_linerange(ggplot2::aes(xmin = .data$lower, xmax = .data$upper),
                            linewidth = 1.6, alpha = 0.3) +
    ggplot2::geom_point(ggplot2::aes(x = .data$estimate, shape = .data$period),
                        fill = "white", size = 2.6, stroke = 1) +
    ggplot2::scale_shape_manual(values = stats::setNames(c(21, 19), periods)) +
    ggplot2::scale_colour_manual(values = colors, breaks = groups) +
    ggplot2::scale_x_continuous(breaks = x_breaks, labels = x_labels) +
    ggplot2::coord_cartesian(xlim = x_limits) +
    y_scale + theme +
    ggplot2::labs(x = x_titles[1], y = NULL, colour = NULL, shape = NULL, title = titles[1])
  if (is.null(effects)) return(left)

  has_group <- group %in% names(effects)
  e <- tibble::tibble(item = as.character(effects[[item]]), estimate = effects[[estimate]],
                      lower = effects[[lower]], upper = effects[[upper]],
                      group = if (has_group) factor(as.character(effects[[group]]), levels = groups))
  missing_items <- setdiff(e$item, items)
  if (length(missing_items))
    stop("Items in `effects` but not in `means`: ", paste(missing_items, collapse = ", "), call. = FALSE)
  k <- if (has_group) length(groups) else 1L
  e$y <- unname(row_y[e$item]) + if (has_group) offsets(k)[as.integer(e$group)] * 0.6 else 0

  right <- ggplot2::ggplot(e, ggplot2::aes(y = .data$y)) +
    ggplot2::geom_vline(xintercept = 0, linetype = "dashed", colour = "grey55") +
    if (has_group) {
      list(ggplot2::geom_linerange(ggplot2::aes(xmin = .data$lower, xmax = .data$upper, colour = .data$group),
                                   linewidth = 0.8),
           ggplot2::geom_point(ggplot2::aes(x = .data$estimate, colour = .data$group), size = 2.6),
           ggplot2::scale_colour_manual(values = colors, breaks = groups, guide = "none"))
    } else {
      list(ggplot2::geom_linerange(ggplot2::aes(xmin = .data$lower, xmax = .data$upper),
                                   colour = effect_color, linewidth = 0.8),
           ggplot2::geom_point(ggplot2::aes(x = .data$estimate), colour = effect_color, size = 2.6))
    }
  right <- right + y_scale + theme +
    ggplot2::theme(axis.text.y = ggplot2::element_blank()) +
    ggplot2::labs(x = x_titles[2], y = NULL, title = titles[2])

  if (!requireNamespace("patchwork", quietly = TRUE))
    stop("Package 'patchwork' is needed to combine the panels.", call. = FALSE)
  patchwork::wrap_plots(left, right, widths = widths, guides = "collect") &
    ggplot2::theme(legend.position = "bottom")
}
