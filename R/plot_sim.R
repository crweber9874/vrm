#' Plot a simulation study
#'
#' One function for every view of [sim_study()] output. `plot` picks the
#' figure; the remaining arguments control its look. All layers are plain
#' ggplot2, so every combination works with [plot_interactive()].
#'
#' | `plot`         | Shows                                                         |
#' |----------------|---------------------------------------------------------------|
#' | `distribution` | Sampling distribution of `stat`, drawn with `geom`             |
#' | `intervals`    | The first `n_intervals` intervals, coloured by whether they cover the truth |
#' | `performance`  | A [sim_summary()] `metric` with Monte Carlo error bars          |
#' | `power`        | Rejection rate against sample size                              |
#' | `pvalues`      | Histogram of p-values (uniform when the truth is 0)             |
#' | `funnel`       | Estimate against its standard error                             |
#'
#' `stat = "z"` is `(estimate - truth) / se`; when standard errors are right
#' it is close to standard normal, so `geom = "qq"` or `"density"` (with the
#' N(0, 1) reference) checks SE calibration directly.
#'
#' @param x Output of [sim_study()].
#' @param plot Which figure (see table).
#' @param term Coefficient to show. Default `"x"`.
#' @param stat For `plot = "distribution"`: `"estimate"`, `"error"`
#'   (estimate - truth), `"z"`, `"se"` or `"p"`.
#' @param geom For `plot = "distribution"`: `"histogram"`, `"density"`,
#'   `"freqpoly"`, `"violin"`, `"boxplot"`, `"strip"` (jittered points),
#'   `"ecdf"` or `"qq"`.
#' @param metric For `plot = "performance"`: `"bias"`, `"rmse"`,
#'   `"coverage"`, `"se_ratio"`, `"emp_se"`, `"mean_se"`, `"reject_rate"` or
#'   `"mean_estimate"`.
#' @param color,facet_row,facet_col Grouping columns: any of `"spec"`,
#'   `"se_type"`, `"n"`, `"term"`, or `NULL`. `color` defaults to the column
#'   that varies (specification first, then SE type).
#' @param palette `"okabe_ito"` (colour-blind safe), `"viridis"`, `"set2"`,
#'   `"dark2"`, `"paired"` or `"grey"`.
#' @param theme `"vrm"`, `"minimal"`, `"classic"`, `"bw"`, `"light"` or
#'   `"dark"`.
#' @param base_size Base font size.
#' @param alpha Transparency of fills and points.
#' @param bins Histogram bins.
#' @param n_intervals Intervals per panel for `plot = "intervals"`.
#' @param reference Draw reference lines (truth, nominal coverage, alpha,
#'   N(0, 1), uniform p-values)?
#' @param mcse Draw Monte Carlo error bars (+/- 1.96 MCSE) on summaries?
#' @param power_target Target power line for `plot = "power"`; `NULL` for none.
#' @param flip Swap the axes?
#' @param free_scales Let facet scales vary?
#' @param legend Legend position: `"bottom"`, `"right"`, `"top"`, `"left"`
#'   or `"none"`.
#' @param labs Named list passed to `ggplot2::labs()`, e.g.
#'   `list(title = "Coverage")`.
#' @return A ggplot.
#' @seealso [sim_study()], [sim_summary()], [plot_interactive()]
#' @export
#' @examples
#' st <- sim_study(sim_dgp(b_z = 0.5, rho_xz = 0.5), n = 200, reps = 100,
#'                 specs = c("full", "omit_z"), seed = 1)
#' plot_sim(st, "distribution", geom = "density")
#' plot_sim(st, "intervals", n_intervals = 40)
#' plot_sim(st, "performance", metric = "coverage")
plot_sim <- function(x, plot = c("distribution", "intervals", "performance", "power",
                                 "pvalues", "funnel"),
                     term = "x",
                     stat = c("estimate", "error", "z", "se", "p"),
                     geom = c("histogram", "density", "freqpoly", "violin", "boxplot",
                              "strip", "ecdf", "qq"),
                     metric = c("bias", "rmse", "coverage", "se_ratio", "emp_se", "mean_se",
                                "reject_rate", "mean_estimate"),
                     color = .sim_default_color(x), facet_row = NULL, facet_col = NULL,
                     palette = c("okabe_ito", "viridis", "set2", "dark2", "paired", "grey"),
                     theme = c("vrm", "minimal", "classic", "bw", "light", "dark"),
                     base_size = 12, alpha = 0.5, bins = 40, n_intervals = 50,
                     reference = TRUE, mcse = TRUE, power_target = 0.8,
                     flip = FALSE, free_scales = FALSE,
                     legend = c("bottom", "right", "top", "left", "none"), labs = list()) {
  if (!inherits(x, "vrm_sim") && !all(c("estimate", "se_type", "spec") %in% names(x)))
    stop("`x` must come from sim_study().", call. = FALSE)
  plot <- match.arg(plot); stat <- match.arg(stat); geom <- match.arg(geom)
  metric <- match.arg(metric); palette <- match.arg(palette)
  theme <- match.arg(theme); legend <- match.arg(legend)
  groups <- c("spec", "se_type", "n", "term")
  for (g in list(color, facet_row, facet_col))
    if (!is.null(g) && !g %in% groups)
      stop("Grouping columns must be one of: ", paste(groups, collapse = ", "), call. = FALSE)
  if (!term %in% x$term)
    stop("`term` must be one of: ", paste(unique(x$term), collapse = ", "), call. = FALSE)
  level <- attr(x, "vrm_settings")$level %||% 0.95

  # Plain tibble: plotly reads attr(data, "set") with partial matching.
  d <- tibble::as_tibble(x[x$term == term & !is.na(x$estimate), , drop = FALSE])
  attr(d, "vrm_settings") <- NULL
  many_n <- length(unique(d$n)) > 1
  # n on the x-axis already separates sample sizes; faceting by it too would
  # leave one point per panel.
  if (plot %in% c("performance", "power") && many_n) {
    if (identical(facet_row, "n")) facet_row <- NULL
    if (identical(facet_col, "n")) facet_col <- NULL
  }
  axis <- switch(plot,
    performance = , power = c(if (many_n) "n", if (is.null(color) && !many_n) "spec"),
    character(0))
  uses_color <- !plot %in% c("intervals", "funnel")
  held <- .sim_hold(d, c(if (uses_color) color, facet_row, facet_col, axis, "term"))
  d <- held$data
  for (g in c("spec", "se_type", "n")) d[[g]] <- factor(d[[g]], levels = unique(sort(d[[g]])))
  if (is.factor(x$spec)) d$spec <- factor(d$spec, levels = intersect(levels(x$spec), d$spec))
  if (is.factor(x$se_type)) d$se_type <- factor(d$se_type, levels = intersect(levels(x$se_type), d$se_type))
  truth <- unique(d$truth)[1]

  p <- switch(plot,
    distribution = .sim_distribution(d, stat, geom, color, alpha, bins, reference, truth),
    intervals    = .sim_intervals(d, n_intervals, reference, truth, level),
    performance  = .sim_performance(d, metric, color, mcse, reference, level),
    power        = .sim_power(d, color, mcse, reference, level, power_target),
    pvalues      = .sim_pvalues(d, color, alpha, bins, reference, level),
    funnel       = .sim_funnel(d, alpha, reference, truth))
  if (length(held$note)) p <- p + ggplot2::labs(caption = paste("Showing", held$note))

  if (!is.null(facet_row) || !is.null(facet_col))
    p <- p + ggplot2::facet_grid(
      rows = if (!is.null(facet_row)) ggplot2::vars(.data[[facet_row]]),
      cols = if (!is.null(facet_col)) ggplot2::vars(.data[[facet_col]]),
      scales = if (free_scales) "free" else "fixed", labeller = ggplot2::label_both)
  if (flip) p <- p + ggplot2::coord_flip()
  p <- p + .sim_palette(palette) + .sim_theme(theme, base_size) +
    ggplot2::theme(legend.position = legend)
  if (length(labs)) p <- p + do.call(ggplot2::labs, labs)
  p
}

`%||%` <- function(a, b) if (is.null(a)) b else a

# Groups that vary but are not shown (colour, facet or axis) would overlap;
# keep their first level and say so in the caption.
.sim_hold <- function(d, shown) {
  note <- character(0)
  labels <- c(spec = "specification", se_type = "SE", n = "n")
  for (g in names(labels)) {
    lv <- if (is.factor(d[[g]])) intersect(levels(d[[g]]), as.character(unique(d[[g]])))
          else sort(unique(d[[g]]))
    if (length(lv) > 1 && !g %in% shown) {
      d <- d[as.character(d[[g]]) == as.character(lv[1]), , drop = FALSE]
      note <- c(note, paste(labels[[g]], "=", lv[1]))
    }
  }
  list(data = d, note = if (length(note)) paste(note, collapse = "; "))
}

# aes() with colour, fill and group mapped to `color` when it is set.
.sim_map <- function(color, ...) {
  m <- rlang::enquos(...)
  if (!is.null(color))
    m <- c(m, rlang::quos(colour = .data[[!!color]], fill = .data[[!!color]], group = .data[[!!color]]))
  ggplot2::aes(!!!m)
}

# Call a geom, adding a constant fill when nothing is mapped to colour.
.sim_geom <- function(fun, color, ..., fill = TRUE) {
  args <- list(...)
  if (is.null(color) && fill) args$fill <- "#1D3557"
  do.call(fun, args)
}

.sim_default_color <- function(x) {
  if (length(unique(x$spec)) > 1) "spec"
  else if (length(unique(x$se_type)) > 1) "se_type"
  else NULL
}

.sim_stat_label <- c(estimate = "Estimate", error = "Estimate - truth",
                     z = "(Estimate - truth) / SE", se = "Reported standard error",
                     p = "p-value")

.sim_distribution <- function(d, stat, geom, color, alpha, bins, reference, truth) {
  d$value <- switch(stat, estimate = d$estimate, error = d$estimate - d$truth,
                    z = (d$estimate - d$truth) / d$se, se = d$se, p = d$p)
  ref <- switch(stat, estimate = truth, error = 0, z = 0, NULL)
  lab <- .sim_stat_label[[stat]]
  vertical <- geom %in% c("violin", "boxplot", "strip")
  map <- if (geom == "qq") .sim_map(color, sample = .data$value)
         else if (vertical && is.null(color)) .sim_map(color, x = "", y = .data$value)
         else if (vertical) .sim_map(color, x = .data[[color]], y = .data$value)
         else .sim_map(color, x = .data$value)
  dens <- ggplot2::aes(y = ggplot2::after_stat(density))

  p <- ggplot2::ggplot(d, map) + switch(geom,
    histogram = .sim_geom(ggplot2::geom_histogram, color, dens, bins = bins, alpha = alpha,
                          position = "identity"),
    density   = .sim_geom(ggplot2::geom_density, color, alpha = alpha),
    freqpoly  = ggplot2::geom_freqpoly(dens, bins = bins, linewidth = 0.8),
    violin    = list(.sim_geom(ggplot2::geom_violin, color, alpha = alpha),
                     ggplot2::stat_summary(fun = mean, geom = "point", size = 2.5, colour = "black")),
    boxplot   = .sim_geom(ggplot2::geom_boxplot, color, alpha = alpha, outlier.alpha = 0.3),
    strip     = list(ggplot2::geom_jitter(width = 0.25, height = 0, alpha = alpha, size = 1),
                     ggplot2::stat_summary(fun = mean, geom = "crossbar", width = 0.5, colour = "black")),
    ecdf      = ggplot2::stat_ecdf(linewidth = 0.8),
    qq        = ggplot2::stat_qq(alpha = alpha, size = 1))

  if (geom == "qq") {
    if (reference && stat == "z")
      p <- p + ggplot2::geom_abline(intercept = 0, slope = 1, linetype = "dashed", colour = "grey30")
    else if (reference) {
      # Quartile line as in stats::qqline(), per group so it follows colour and facets
      # (plotly cannot convert stat_qq_line()).
      z <- stats::qnorm(c(0.25, 0.75))
      lines <- d |>
        dplyr::summarise(slope = diff(stats::quantile(.data$value, c(0.25, 0.75))) / diff(z),
                         intercept = stats::quantile(.data$value, 0.25) - .data$slope * z[1],
                         .by = dplyr::any_of(c("spec", "se_type", "n")))
      p <- p + ggplot2::geom_abline(
        data = lines, linetype = "dashed",
        mapping = if (is.null(color)) ggplot2::aes(intercept = .data$intercept, slope = .data$slope)
                  else ggplot2::aes(intercept = .data$intercept, slope = .data$slope,
                                    colour = .data[[color]]))
    }
    return(p + ggplot2::labs(x = "Standard normal quantiles", y = lab,
                             subtitle = if (reference && stat == "z") "Dashed line: N(0, 1), the target when SEs are right"))
  }
  if (reference && !is.null(ref))
    p <- p + if (vertical) ggplot2::geom_hline(yintercept = ref, linetype = "dashed", colour = "grey30")
             else ggplot2::geom_vline(xintercept = ref, linetype = "dashed", colour = "grey30")
  if (reference && stat == "z" && geom %in% c("histogram", "density", "freqpoly", "ecdf"))
    p <- p + ggplot2::stat_function(fun = if (geom == "ecdf") stats::pnorm else stats::dnorm,
                                    linetype = "dotted", linewidth = 0.8, colour = "grey20",
                                    inherit.aes = FALSE)
  sub <- if (reference) switch(stat, estimate = "Dashed line: true value",
                               error = "Dashed line: zero error",
                               z = "Dashed: zero; dotted: N(0, 1)", NULL)
  if (vertical) p + ggplot2::labs(x = color, y = lab, subtitle = sub)
  else p + ggplot2::labs(x = lab, y = if (geom == "ecdf") "Cumulative share" else "Density",
                         subtitle = sub)
}

.sim_intervals <- function(d, n_intervals, reference, truth, level) {
  keys <- c("n", "spec", "se_type")
  d <- d |>
    dplyr::group_by(dplyr::across(dplyr::all_of(keys))) |>
    dplyr::mutate(cov_rate = mean(.data$covered)) |>
    dplyr::filter(.data$rep %in% sort(unique(.data$rep))[seq_len(n_intervals)]) |>
    dplyr::ungroup() |>
    dplyr::mutate(covers = factor(ifelse(.data$covered, "Covers truth", "Misses truth"),
                                  levels = c("Covers truth", "Misses truth")))
  p <- ggplot2::ggplot(d, ggplot2::aes(y = .data$rep, colour = .data$covers)) +
    ggplot2::geom_linerange(ggplot2::aes(xmin = .data$lower, xmax = .data$upper), linewidth = 0.6) +
    ggplot2::geom_point(ggplot2::aes(x = .data$estimate), size = 0.9)
  if (reference) p <- p + ggplot2::geom_vline(xintercept = truth, linetype = "dashed", colour = "grey30")
  p + ggplot2::labs(x = "Estimate and interval", y = "Replication", colour = NULL,
                    subtitle = sprintf("Dashed line: true value. Nominal coverage %g%%; all-replication coverage by panel: %s",
                                       100 * level,
                                       paste(sprintf("%.1f%%", 100 * unique(d$cov_rate)), collapse = ", ")))
}

.sim_metric_label <- c(bias = "Bias", rmse = "RMSE", coverage = "Coverage",
                       se_ratio = "Mean reported SE / empirical SE", emp_se = "Empirical SE",
                       mean_se = "Mean reported SE", reject_rate = "Rejection rate",
                       mean_estimate = "Mean estimate")

.sim_metric_ref <- function(metric, s, level) {
  switch(metric, bias = 0, coverage = level, se_ratio = 1,
         mean_estimate = unique(s$truth)[1],
         reject_rate = if (all(s$truth == 0)) 1 - level, NULL)
}

.sim_performance <- function(d, metric, color, mcse, reference, level) {
  s <- sim_summary(d)
  s$value <- s[[metric]]
  m_col <- c(bias = "bias_mcse", coverage = "coverage_mcse", emp_se = "emp_se_mcse",
             reject_rate = "reject_mcse", mean_estimate = "bias_mcse")[metric]
  s$mc <- if (!is.na(m_col)) s[[m_col]] else NA_real_
  ref <- .sim_metric_ref(metric, s, level)
  many_n <- length(unique(s$n)) > 1
  if (many_n) s$n <- as.numeric(as.character(s$n))
  if (many_n && identical(color, "n")) color <- NULL
  show_mc <- mcse && any(!is.na(s$mc))
  dodge <- ggplot2::position_dodge(width = if (many_n) 0 else 0.5)

  p <- if (many_n) {
    ggplot2::ggplot(s, .sim_map(color, x = .data$n, y = .data$value)) +
      ggplot2::geom_line(linewidth = 0.8) + ggplot2::geom_point(size = 2.2)
  } else {
    xv <- color %||% "spec"
    ggplot2::ggplot(s, .sim_map(color, x = .data[[xv]], y = .data$value)) +
      ggplot2::geom_point(size = 3, position = dodge)
  }
  if (show_mc)
    p <- p + ggplot2::geom_errorbar(ggplot2::aes(ymin = .data$value - 1.96 * .data$mc,
                                                 ymax = .data$value + 1.96 * .data$mc),
                                    width = 0, position = dodge)
  if (reference && !is.null(ref))
    p <- p + ggplot2::geom_hline(yintercept = ref, linetype = "dashed", colour = "grey30")
  if (metric %in% c("coverage", "reject_rate"))
    p <- p + ggplot2::scale_y_continuous(labels = function(v) paste0(round(100 * v), "%"))
  p + ggplot2::labs(x = if (many_n) "Sample size" else NULL, y = .sim_metric_label[[metric]],
                    subtitle = if (show_mc) "Bars: +/- 1.96 Monte Carlo SE")
}

.sim_power <- function(d, color, mcse, reference, level, power_target) {
  p <- .sim_performance(d, "reject_rate", color, mcse, FALSE, level)
  null <- isTRUE(unique(d$truth)[1] == 0)
  line <- if (null) 1 - level else power_target
  if (reference && !is.null(line))
    p <- p + ggplot2::geom_hline(yintercept = line, linetype = "dashed", colour = "grey30")
  p + ggplot2::labs(y = if (null) "False-positive rate" else "Power",
                    subtitle = if (!reference || is.null(line)) NULL
                               else if (null) sprintf("Dashed line: alpha = %g", 1 - level)
                               else sprintf("Dashed line: target power %g", power_target))
}

.sim_pvalues <- function(d, color, alpha, bins, reference, level) {
  p <- ggplot2::ggplot(d, .sim_map(color, x = .data$p)) +
    .sim_geom(ggplot2::geom_histogram, color, ggplot2::aes(y = ggplot2::after_stat(density)),
              bins = bins, boundary = 0, alpha = alpha, position = "identity") +
    ggplot2::coord_cartesian(xlim = c(0, 1))
  if (reference)
    p <- p + ggplot2::geom_hline(yintercept = 1, linetype = "dashed", colour = "grey30") +
      ggplot2::geom_vline(xintercept = 1 - level, linetype = "dotted", colour = "grey30")
  p + ggplot2::labs(x = "p-value", y = "Density",
                    subtitle = if (reference) sprintf("Dashed: uniform (expected when the truth is 0); dotted: alpha = %g", 1 - level))
}

.sim_funnel <- function(d, alpha, reference, truth) {
  d$covers <- factor(ifelse(d$covered, "Covers truth", "Misses truth"),
                     levels = c("Covers truth", "Misses truth"))
  p <- ggplot2::ggplot(d, ggplot2::aes(.data$se, .data$estimate, colour = .data$covers)) +
    ggplot2::geom_point(alpha = alpha, size = 1.2)
  if (reference) p <- p + ggplot2::geom_hline(yintercept = truth, linetype = "dashed", colour = "grey30")
  p + ggplot2::labs(x = "Reported standard error", y = "Estimate", colour = NULL)
}

.sim_palette <- function(palette) {
  aes2 <- c("colour", "fill")
  switch(palette,
    okabe_ito = ggplot2::scale_colour_manual(
      values = c("#0072B2", "#D55E00", "#009E73", "#CC79A7", "#E69F00", "#56B4E9", "#F0E442", "#000000"),
      aesthetics = aes2),
    viridis = ggplot2::scale_colour_viridis_d(end = 0.85, aesthetics = aes2),
    set2    = ggplot2::scale_colour_brewer(palette = "Set2", aesthetics = aes2),
    dark2   = ggplot2::scale_colour_brewer(palette = "Dark2", aesthetics = aes2),
    paired  = ggplot2::scale_colour_brewer(palette = "Paired", aesthetics = aes2),
    grey    = ggplot2::scale_colour_grey(start = 0.15, end = 0.65, aesthetics = aes2))
}

.sim_theme <- function(theme, base_size) {
  switch(theme,
    vrm     = theme_vrm(base_size = base_size),
    minimal = ggplot2::theme_minimal(base_size = base_size),
    classic = ggplot2::theme_classic(base_size = base_size),
    bw      = ggplot2::theme_bw(base_size = base_size),
    light   = ggplot2::theme_light(base_size = base_size),
    dark    = ggplot2::theme_dark(base_size = base_size))
}
