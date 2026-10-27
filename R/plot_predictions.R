#' Plot predictions from predict_at()
#'
#' Picks a sensible default layout: a line with a ribbon for a numeric `x`
#' with many values, otherwise points with intervals. For ordinal and nominal
#' models, response categories go on the x-axis unless you choose otherwise.
#'
#' @param pred Output of [predict_at()].
#' @param x,color,facet Column names. Defaults: `x` is `.category` if present,
#'   otherwise the first `at` variable; `color` and `facet` take the next
#'   ones.
#' @param labs Passed to `ggplot2::labs()`, e.g. `list(y = "Pr(vote)")`.
#' @param dodge Dodge width for points. Default `0.4`.
#' @return A ggplot.
#' @seealso [predict_at()], [plot_contrasts()]
#' @export
#' @examples
#' fit <- fit_model(mtcars, "mpg", treatment = "wt", moderator = "am", quiet = TRUE)
#' plot_predictions(predict_at(fit, list(wt = seq(2, 5, 0.25), am = 0:1)))
plot_predictions <- function(pred, x = NULL, color = NULL, facet = NULL,
                             labs = list(), dodge = 0.4) {
  keys <- .plot_keys(pred, c("estimate", "lower", "upper", "n_obs", "n_miss"))
  roles <- .assign_roles(keys, x, color, facet)
  d <- .as_discrete(pred, roles$color, roles$facet)

  continuous <- is.numeric(d[[roles$x]]) && length(unique(d[[roles$x]])) > 5
  aes_col <- if (is.null(roles$color)) NULL else rlang::sym(roles$color)
  p <- ggplot2::ggplot(d, ggplot2::aes(.data[[roles$x]], .data$estimate,
                                       ymin = .data$lower, ymax = .data$upper,
                                       colour = !!aes_col, fill = !!aes_col))
  p <- if (continuous) {
    p + ggplot2::geom_ribbon(alpha = 0.2, colour = NA) + ggplot2::geom_line()
  } else {
    pos <- ggplot2::position_dodge(width = if (is.null(roles$color)) 0 else dodge)
    p + ggplot2::geom_pointrange(position = pos)
  }
  .finish_plot(p, roles$facet, utils::modifyList(list(x = roles$x, y = "Predicted outcome"), labs), pred)
}

#' Plot contrasts from contrast_at()
#'
#' A dot-and-whisker plot of effects with a reference line at zero, built on
#' [gg_coef()]. When `y` is a numeric moderator with more than five values,
#' the effect is drawn as a line with a ribbon across the moderator instead,
#' so you can see where the interval crosses zero.
#'
#' @param con Output of [contrast_at()].
#' @param y,color,facet Column names. Defaults: `y` is `.category` if present,
#'   otherwise the first `at` variable; `color` and `facet` take the next
#'   ones.
#' @param labs Passed to `ggplot2::labs()`.
#' @return A ggplot.
#' @seealso [contrast_at()], [gg_coef()]
#' @export
#' @examples
#' fit <- fit_model(mtcars, "mpg", treatment = "wt", moderator = "am", quiet = TRUE)
#' plot_contrasts(contrast_at(fit, "wt", c(2, 3), at = list(am = 0:1)))
plot_contrasts <- function(con, y = NULL, color = NULL, facet = NULL, labs = list()) {
  keys <- .plot_keys(con, c("estimate", "lower", "upper", "pr_positive", "n_obs", "n_miss"))
  ct <- attr(con, "contrast")
  d <- con
  if (!length(keys)) {
    d$term <- "Effect"
    roles <- list(x = "term", color = NULL, facet = NULL)
  } else {
    roles <- .assign_roles(keys, y, color, facet)
    d <- .as_discrete(d, roles$x, roles$color, roles$facet)
    d$term <- d[[roles$x]]
  }
  xlab <- if (is.null(ct)) "Effect" else
    paste0("Change in outcome: ", ct$treatment, " from ", ct$values[1], " to ", ct$values[2])
  if (length(keys) && is.numeric(con[[roles$x]]) && length(unique(con[[roles$x]])) > 5) {
    col <- if (is.null(roles$color)) NULL else rlang::sym(roles$color)
    d <- .as_discrete(con, roles$color, roles$facet)
    p <- ggplot2::ggplot(d, ggplot2::aes(.data[[roles$x]], .data$estimate, ymin = .data$lower,
                                         ymax = .data$upper, colour = !!col, fill = !!col)) +
      ggplot2::geom_hline(yintercept = 0, linetype = "dashed", colour = "grey50") +
      ggplot2::geom_ribbon(alpha = 0.2, colour = NA) + ggplot2::geom_line()
    return(.finish_plot(p, roles$facet, utils::modifyList(list(x = roles$x, y = xlab), labs), con))
  }
  p <- gg_coef(d, term = "term", estimate = "estimate", lower = "lower", upper = "upper",
               color = roles$color, facet = roles$facet, drop_intercept = FALSE, xlab = xlab)
  .finish_plot(p, NULL, utils::modifyList(list(x = if (roles$x == "term") NULL else roles$x), labs), con)
}

.plot_keys <- function(d, stat_cols) {
  if (!all(c("estimate", "lower", "upper") %in% names(d)))
    stop("Input must come from predict_at() or contrast_at().", call. = FALSE)
  setdiff(names(d), stat_cols)
}

.assign_roles <- function(keys, x, color, facet) {
  chosen <- c(x, color, facet)
  bad <- setdiff(chosen, keys)
  if (length(bad)) stop("Not a column of the input: ", paste(bad, collapse = ", "), call. = FALSE)
  pool <- setdiff(c(intersect(".category", keys), setdiff(keys, ".category")), chosen)
  take <- function(v) if (!is.null(v)) v else { h <- pool[1]; pool <<- pool[-1]; if (is.na(h)) NULL else h }
  x <- take(x); color <- take(color); facet <- take(facet)
  list(x = x, color = color, facet = facet)
}

.as_discrete <- function(d, ...) {
  for (v in c(...)) if (!is.null(v) && !is.factor(d[[v]]))
    d[[v]] <- if (is.numeric(d[[v]])) factor(d[[v]]) else factor(d[[v]], levels = unique(d[[v]]))
  d
}

.finish_plot <- function(p, facet, labs, src) {
  labs <- lapply(labs, function(l) if (identical(l, ".category")) "Response category" else l)
  names(labs)[names(labs) == "color"] <- "colour"
  for (a in c("x", "y", "colour", "fill"))
    if (is.null(labs[[a]]) && identical(rlang::as_label(p$mapping[[a]]), ".category"))
      labs[[a]] <- "Response category"
  if (!is.null(labs$colour) && is.null(labs$fill)) labs$fill <- labs$colour
  if (!is.null(facet)) p <- p + ggplot2::facet_wrap(facet, labeller = ggplot2::label_both)
  x <- p$data[[rlang::as_label(p$mapping$x)]]
  if (is.factor(x) || is.character(x))
    p <- p + ggplot2::scale_x_discrete(labels = function(l)
      vapply(l, function(s) paste(strwrap(s, 12), collapse = "\n"), ""))
  rng <- function(v) {
    v <- range(v, na.rm = TRUE)
    if (v[1] == v[2]) format(v[1]) else paste0(v[1], "–", v[2])
  }
  cap <- if ("n_obs" %in% names(src))
    paste0("n_obs = ", rng(src$n_obs),
           if ("n_miss" %in% names(src) && !all(is.na(src$n_miss))) paste0(", n_miss = ", rng(src$n_miss)))
  p + do.call(ggplot2::labs, utils::modifyList(list(caption = cap), labs)) + theme_vrm()
}
