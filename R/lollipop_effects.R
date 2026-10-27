#' Means by group and period, and the period effect, from one or more models
#'
#' For each model (one per item), predicts the outcome at both values of
#' `period` for every value of `group` with [predict_at()], and takes the
#' change from the first to the second period within each group from the
#' same draws, so means and effects share one set of draws and their
#' intervals are consistent. This is the computation behind a
#' before/after-by-group design, e.g. pre/post election by vote choice.
#'
#' Ordinal models (`cumulative()` / `polr`) give category probabilities;
#' these are collapsed to the expected response, \eqn{\sum_k k \Pr(y = k)},
#' per draw (category labels are used as scores when numeric, otherwise
#' 1, 2, ...), so means and effects are on the response scale.
#'
#' @param models A [brms::brm()] or [fit_model()] fit, or a named list of
#'   them (names become items).
#' @param period,group Names of the period and group variables in the models.
#' @param period_values,group_values Values to compare. Default: the sorted
#'   unique values in the model data. `period_values` must have length 2;
#'   the effect is `period_values[2]` minus `period_values[1]`.
#' @param period_labels,group_labels,item_labels Optional display labels:
#'   unnamed in the order of the values, or named by value.
#' @param average,level,ndraws Passed to [predict_at()].
#' @return An object of class `vrm_lollipop`: a list with `means` (item,
#'   period, group, estimate, lower, upper, n_obs, n_miss) and `effects`
#'   (item, group, estimate, lower, upper, pr_positive, n_obs, n_miss). Plot
#'   it with `plot()` or [plot_lollipop()].
#' @seealso [plot_lollipop()], [predict_at()], [contrast_at()]
#' @export
#' @examples
#' d <- ces_sample[ces_sample$year %in% c(2016, 2020), ]
#' d$period <- as.integer(d$year == 2020)
#' d$rep <- as.integer(d$party_id7 >= 5)
#' fit <- fit_model(d, "econ_retro", treatment = "period", moderator = "rep",
#'                  controls = "age", quiet = TRUE)
#' le <- lollipop_effects(fit, period = "period", group = "rep",
#'                        period_labels = c("2016", "2020"),
#'                        group_labels = c("Not Republican", "Republican"),
#'                        ndraws = 200)
#' le
#' plot(le, x_limits = c(1, 5))
lollipop_effects <- function(models, period, group, period_values = NULL, group_values = NULL,
                             period_labels = NULL, group_labels = NULL, item_labels = NULL,
                             average = TRUE, level = 0.95, ndraws = 1000) {
  if (inherits(models, c("brmsfit", "lm", "polr", "multinom")) || !is.null(attr(models, "vrm"))) {
    models <- list(models)
    names(models) <- all.vars(.vrm_info(models[[1]])$formula)[1]
  }
  if (!is.list(models) || is.null(names(models)) || any(names(models) == ""))
    stop("`models` must be a fitted model or a named list of fitted models.", call. = FALSE)

  res <- lapply(names(models), function(nm) {
    out <- .lollipop_one(models[[nm]], period, group, period_values, group_values,
                         average, level, ndraws)
    out$means$item <- nm
    out$effects$item <- nm
    out
  })
  means <- dplyr::bind_rows(lapply(res, `[[`, "means"))
  effects <- dplyr::bind_rows(lapply(res, `[[`, "effects"))

  relabel <- function(x, labels) {
    vals <- unique(x)
    if (is.null(labels)) return(factor(x, levels = vals))
    if (is.null(names(labels))) {
      if (length(labels) != length(vals))
        stop("Give one label per value: ", paste(vals, collapse = ", "), call. = FALSE)
      names(labels) <- vals
    }
    miss <- setdiff(vals, names(labels))
    if (length(miss)) stop("No label for: ", paste(miss, collapse = ", "), call. = FALSE)
    # Named labels set the order (legend and rows); unnamed ones follow the values.
    factor(unname(labels[x]), levels = unique(unname(labels[intersect(names(labels), vals)])))
  }
  means$item <- relabel(means$item, item_labels)
  effects$item <- factor(as.character(relabel(effects$item, item_labels)), levels = levels(means$item))
  means$period <- relabel(means$period, period_labels)
  g_means <- relabel(means$group, group_labels)
  effects$group <- factor(as.character(relabel(effects$group, group_labels)), levels = levels(g_means))
  means$group <- g_means

  keep_m <- c("item", "period", "group", "estimate", "lower", "upper", "n_obs", "n_miss")
  keep_e <- c("item", "group", "estimate", "lower", "upper", "pr_positive", "n_obs", "n_miss")
  structure(list(means = means[keep_m], effects = effects[keep_e],
                 periods = levels(means$period)),
            class = "vrm_lollipop")
}

.lollipop_one <- function(fit, period, group, period_values, group_values, average, level, ndraws) {
  d <- .vrm_info(fit)$data
  .check_cols(d, c(period, group))
  pv <- period_values %||% sort(unique(d[[period]]))
  gv <- group_values %||% sort(unique(d[[group]]))
  if (length(pv) != 2L)
    stop("`period` must have exactly two values to compare; set `period_values`.", call. = FALSE)

  pred <- predict_at(fit, at = stats::setNames(list(pv, gv), c(period, group)),
                     average = average, level = level, ndraws = ndraws)
  dr <- attr(pred, "draws")
  dr[[period]] <- as.character(dr[[period]])
  dr[[group]] <- as.character(dr[[group]])
  if (".category" %in% names(dr)) {
    score <- suppressWarnings(as.numeric(as.character(dr$.category)))
    if (anyNA(score)) score <- as.integer(dr$.category)
    dr$.epred <- dr$.epred * score
    dr <- dplyr::summarise(dr, .epred = sum(.data$.epred),
                           .by = dplyr::all_of(c(period, group, ".draw")))
  }

  means <- .summarise_draws(dr, c(period, group), level)
  means$pr_positive <- NULL
  lo <- dr[dr[[period]] == as.character(pv[1]), c(group, ".draw", ".epred")]
  hi <- dr[dr[[period]] == as.character(pv[2]), c(group, ".draw", ".epred")]
  diffs <- dplyr::inner_join(lo, hi, by = c(group, ".draw"), suffix = c("_lo", "_hi"))
  diffs$.epred <- diffs$.epred_hi - diffs$.epred_lo
  effects <- .summarise_draws(diffs, group, level)

  smp <- pred[1, c("n_obs", "n_miss")]
  means <- dplyr::rename(means, period = dplyr::all_of(period), group = dplyr::all_of(group))
  effects <- dplyr::rename(effects, group = dplyr::all_of(group))
  list(means = dplyr::bind_cols(means, smp[rep(1, nrow(means)), ]),
       effects = dplyr::bind_cols(effects, smp[rep(1, nrow(effects)), ]))
}

#' @export
print.vrm_lollipop <- function(x, ...) {
  n <- unique(x$means[c("item", "n_obs", "n_miss")])
  cat("Means by period and group, and the change from ", x$periods[1], " to ",
      x$periods[2], "\n\n", sep = "")
  print(as.data.frame(n), row.names = FALSE)
  cat("\nEffects:\n")
  e <- x$effects
  e[c("estimate", "lower", "upper", "pr_positive")] <- lapply(e[c("estimate", "lower", "upper", "pr_positive")], round, 3)
  print(as.data.frame(e[c("item", "group", "estimate", "lower", "upper", "pr_positive")]), row.names = FALSE)
  invisible(x)
}

#' @export
plot.vrm_lollipop <- function(x, ...) plot_lollipop(x, ...)
