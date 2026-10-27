#' Plot individual trajectories and the average across panel waves
#'
#' Grey lines are a random sample of units, one line per unit, so you can see
#' how much people move between waves. The colored line is the wave mean
#' with a 95% interval (mean +/- t * SE). A flat mean with a lot of
#' individual movement indicates within-person change that cancels out in
#' the aggregate, which cross-sectional comparisons miss.
#'
#' @param data Long panel data, one row per unit and wave (see
#'   [panel_longer()]).
#' @param var Name of the variable to plot.
#' @param id,wave Names of the unit and wave columns. Defaults `"id"` and
#'   `"wave"`.
#' @param group Optional name of a time-invariant grouping column; each group
#'   gets its own mean line.
#' @param n_units Number of individual trajectories to draw. `0` hides them.
#'   Default `50`.
#' @param jitter Vertical jitter for individual lines, useful for discrete
#'   scales. Default `0`.
#' @param seed Seed for the sample of units. Default `1`.
#' @param labs Passed to `ggplot2::labs()`.
#' @return A ggplot. The caption gives `n_obs` (unit-waves with `var`
#'   observed), `n_miss`, and the number of units.
#' @seealso [panel_longer()], [plot_panel_sem()]
#' @export
#' @examples
#' wide <- data.frame(id = 1:200, x_1 = rnorm(200), x_2 = rnorm(200), x_3 = rnorm(200))
#' long <- panel_longer(wide, cols = x_1:x_3, id = "id")
#' plot_trajectories(long, "x")
plot_trajectories <- function(data, var, id = "id", wave = "wave", group = NULL,
                              n_units = 50, jitter = 0, seed = 1, labs = list()) {
  .check_cols(data, c(var, id, wave, group))
  if (!is.numeric(data[[var]])) stop("`var` must be numeric.", call. = FALSE)
  d <- tibble::as_tibble(data)
  n_miss <- sum(is.na(d[[var]]))
  d <- d[!is.na(d[[var]]), ]
  if (!is.null(group)) d[[group]] <- factor(d[[group]])
  ids <- unique(d[[id]])

  means <- d |>
    dplyr::group_by(dplyr::across(dplyr::all_of(c(wave, group)))) |>
    dplyr::summarise(estimate = mean(.data[[var]]), n = dplyr::n(),
                     se = stats::sd(.data[[var]]) / sqrt(.data$n), .groups = "drop") |>
    dplyr::mutate(lower = .data$estimate - stats::qt(0.975, pmax(.data$n - 1, 1)) * .data$se,
                  upper = .data$estimate + stats::qt(0.975, pmax(.data$n - 1, 1)) * .data$se)

  col <- if (is.null(group)) NULL else rlang::sym(group)
  p <- ggplot2::ggplot(means, ggplot2::aes(.data[[wave]], .data$estimate, ymin = .data$lower,
                                           ymax = .data$upper, colour = !!col, fill = !!col,
                                           group = !!(if (is.null(group)) 1 else col)))
  if (n_units > 0) {
    set.seed(seed)
    keep <- sample(ids, min(n_units, length(ids)))
    spag <- d[d[[id]] %in% keep, ]
    spag$.y <- spag[[var]] + stats::runif(nrow(spag), -jitter, jitter)
    p <- p + ggplot2::geom_line(data = spag, ggplot2::aes(.data[[wave]], .data$.y, group = .data[[id]]),
                                inherit.aes = FALSE, colour = "grey60", alpha = 0.35, linewidth = 0.3)
  }
  p <- p + ggplot2::geom_ribbon(alpha = 0.2, colour = NA) +
    ggplot2::geom_line(linewidth = 1) + ggplot2::geom_point(size = 2)
  cap <- paste0("n_obs = ", nrow(d), ", n_miss = ", n_miss, ", units = ", length(ids),
                if (n_units > 0) paste0(" (", min(n_units, length(ids)), " drawn)"))
  p + do.call(ggplot2::labs, utils::modifyList(list(x = wave, y = var, caption = cap), labs)) +
    theme_vrm()
}

#' Plot where data are missing
#'
#' One row per observation, one column per variable; dark cells are missing.
#' Rows are sorted by their missingness pattern, so common patterns form
#' blocks. Variable labels give the percent missing. A model fit with
#' [fit_model()] keeps only rows that are complete on all model variables,
#' so this shows how many rows each variable costs you.
#'
#' @param data A data frame.
#' @param vars Optional character vector of columns. Default: all.
#' @param sort Sort rows by missingness pattern? Default `TRUE`.
#' @return A ggplot. The caption gives the number of complete rows.
#' @seealso [summarize_missingness()], [impute_mice()]
#' @export
#' @examples
#' plot_missing(airquality)
plot_missing <- function(data, vars = NULL, sort = TRUE) {
  if (!is.data.frame(data)) stop("`data` must be a data frame.", call. = FALSE)
  vars <- if (is.null(vars)) names(data) else vars
  .check_cols(data, vars)
  m <- is.na(as.data.frame(data)[vars])
  ord <- if (sort) do.call(order, c(list(rowSums(m)), as.data.frame(-m))) else seq_len(nrow(m))
  pct <- colMeans(m)
  vlab <- sprintf("%s (%.0f%%)", vars, 100 * pct)
  d <- tibble::tibble(.row = rep(seq_len(nrow(m)), times = length(vars)),
                      variable = factor(rep(vlab, each = nrow(m)), levels = vlab),
                      missing = as.vector(m[ord, , drop = FALSE]))
  ggplot2::ggplot(d, ggplot2::aes(.data$variable, .data$.row, fill = .data$missing)) +
    ggplot2::geom_raster() +
    ggplot2::scale_fill_manual(values = c(`FALSE` = "grey92", `TRUE` = "grey15"),
                               labels = c("Observed", "Missing"), name = NULL) +
    ggplot2::scale_y_reverse(expand = c(0, 0)) +
    ggplot2::labs(x = NULL, y = "Observation",
                  caption = paste0("Complete rows: ", sum(rowSums(m) == 0), " of ", nrow(m))) +
    theme_vrm() +
    ggplot2::theme(axis.text.x = ggplot2::element_text(angle = 45, hjust = 1),
                   panel.grid = ggplot2::element_blank())
}
