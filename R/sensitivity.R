#' Specification curve: the treatment effect under every set of controls
#'
#' Refits the model for every subset of `controls` and records the effect of
#' `treatment` on the outcome scale (via [contrast_at()]), so specifications
#' are comparable even for logit or probit models. By default every
#' specification uses the same rows (complete cases on all candidate
#' controls), so differences between estimates reflect the controls, not a
#' changing sample.
#'
#' @param data A data frame.
#' @param outcome,treatment Outcome and focal predictor (one column each).
#' @param controls Candidate controls. Every subset is fitted.
#' @param always Controls included in every specification.
#' @param values Length-two treatment contrast. Defaults to `c(0, 1)` for a
#'   0/1 treatment. Otherwise it is required.
#' @param family,engine,link,weights Passed to [fit_model()].
#' @param common_sample Use the same rows for every specification? Default
#'   `TRUE`.
#' @param max_specs Stop if there would be more specifications than this.
#'   Default `256` (8 controls).
#' @param level Interval width.
#' @param ... Passed to [fit_model()].
#'
#' @return A tibble with one row per specification: `spec`, `controls`,
#'   `n_controls`, `estimate`, `lower`, `upper`, `n_obs`, `n_miss`, and one
#'   logical column per candidate control. Plot it with [plot_spec_curve()].
#' @references Simonsohn, U., Simmons, J. P., & Nelson, L. D. (2020).
#'   Specification curve analysis. *Nature Human Behaviour*, 4, 1208-1214.
#' @seealso [plot_spec_curve()], [sensitivity_ovb()]
#' @export
#' @examples
#' sc <- spec_curve(mtcars, "mpg", "am", controls = c("wt", "hp", "cyl"))
#' plot_spec_curve(sc)
spec_curve <- function(data, outcome, treatment, controls, always = NULL,
                       values = NULL, family = c("linear", "binary", "count"),
                       engine = c("ml", "bayes", "lm", "brms"), link = "logit", weights = NULL,
                       common_sample = TRUE, max_specs = 256, level = 0.95, ...) {
  family <- match.arg(family)
  engine <- .vrm_engine(match.arg(engine))
  if (length(treatment) != 1L) stop("Use one `treatment`.", call. = FALSE)
  .check_cols(data, c(outcome, treatment, controls, always, weights))
  if (is.null(values)) {
    if (!all(stats::na.omit(data[[treatment]]) %in% c(0, 1)))
      stop("Supply `values` for a non 0/1 treatment.", call. = FALSE)
    values <- c(0, 1)
  }
  n_specs <- 2^length(controls)
  if (n_specs > max_specs)
    stop(n_specs, " specifications exceed `max_specs` (", max_specs, ").", call. = FALSE)
  if (engine == "bayes") message("Fitting ", n_specs, " brms models; this will be slow.")

  n_total <- nrow(data)
  if (common_sample)
    data <- data[stats::complete.cases(data[c(outcome, treatment, controls, always, weights)]), ]

  sets <- unlist(lapply(0:length(controls), function(k)
    utils::combn(controls, k, simplify = FALSE)), recursive = FALSE)

  out <- purrr::map_dfr(seq_along(sets), function(i) {
    fit <- fit_model(data, outcome, treatment, controls = c(always, sets[[i]]),
                     family = family, engine = engine, link = link,
                     weights = weights, quiet = TRUE, ...)
    est <- contrast_at(fit, treatment, values, level = level)
    tibble::tibble(spec = i,
                   controls = if (length(sets[[i]])) paste(sets[[i]], collapse = " + ") else "(none)",
                   n_controls = length(sets[[i]]),
                   estimate = est$estimate, lower = est$lower, upper = est$upper,
                   n_obs = est$n_obs, n_miss = n_total - est$n_obs)
  })
  for (cn in controls)
    out[[cn]] <- vapply(sets, function(s) cn %in% s, logical(1))
  attr(out, "spec") <- list(treatment = treatment, values = values, controls = controls)
  out
}

#' Plot a specification curve
#'
#' Top: estimates ranked from smallest to largest, with intervals. Bottom:
#' which controls each specification includes.
#'
#' @param sc Output of [spec_curve()].
#' @param ref Reference line. Default `0`.
#' @return A ggplot (two panels if \pkg{patchwork} is installed).
#' @export
plot_spec_curve <- function(sc, ref = 0) {
  sp <- attr(sc, "spec")
  sc <- dplyr::arrange(sc, .data$estimate) |> dplyr::mutate(rank = dplyr::row_number())
  top <- ggplot2::ggplot(sc, ggplot2::aes(.data$rank, .data$estimate,
                                          ymin = .data$lower, ymax = .data$upper)) +
    ggplot2::geom_hline(yintercept = ref, linetype = "dashed", colour = "grey50") +
    ggplot2::geom_pointrange(size = 0.2) +
    ggplot2::labs(x = NULL, y = paste0("Effect of ", sp$treatment, " (",
                                      sp$values[1], " to ", sp$values[2], ")")) +
    theme_vrm()
  if (!length(sp$controls) || !requireNamespace("patchwork", quietly = TRUE)) return(top)
  grid <- tidyr::pivot_longer(sc, dplyr::all_of(sp$controls), names_to = "control",
                              values_to = "included")
  bottom <- ggplot2::ggplot(grid, ggplot2::aes(.data$rank, .data$control, fill = .data$included)) +
    ggplot2::geom_tile(colour = "white") +
    ggplot2::scale_fill_manual(values = c(`TRUE` = "grey20", `FALSE` = "grey92"), guide = "none") +
    ggplot2::labs(x = "Specification (ranked by estimate)", y = NULL) +
    theme_vrm()
  patchwork::wrap_plots(top, bottom, ncol = 1, heights = c(2, 1))
}

#' How strong would an omitted confounder need to be?
#'
#' Omitted-variable-bias sensitivity for a linear model (Cinelli & Hazlett
#' 2020). Reports the partial \eqn{R^2} of the treatment and the
#' *robustness value* (RV). The RV is the share of residual variance of both
#' treatment and outcome that an unobserved confounder would need to explain
#' to bring the estimate to zero (`rv`), or to make it statistically
#' indistinguishable from zero at `alpha` (`rv_alpha`). Small values mean that
#' weak confounding would overturn the result.
#'
#' Benchmarks: `benchmark` names an observed covariate. The function reports
#' how much residual variance it explains in the treatment and the outcome,
#' so you can judge whether a confounder as strong as it is plausible. This
#' is a comparison, not a bound (see Cinelli & Hazlett 2020, sec. 6).
#'
#' @param fit A linear model from [fit_model()] (`engine = "ml"`).
#' @param treatment Name of the coefficient to test (a numeric or 0/1
#'   column).
#' @param benchmark Optional character vector of observed covariates for
#'   comparison.
#' @param q Fraction of the estimate to explain away. Default `1` (all of it).
#' @param alpha Significance level for `rv_alpha`. Default `0.05`.
#'
#' @return A tibble with `term`, `estimate`, `t`, `df`, `partial_r2`, `rv`,
#'   `rv_alpha`, `n_obs` and `n_miss`. With `benchmark`, the attribute
#'   `"benchmarks"` holds each covariate's partial \eqn{R^2} with the
#'   treatment and with the outcome.
#' @references Cinelli, C., & Hazlett, C. (2020). Making sense of sensitivity:
#'   Extending omitted variable bias. *Journal of the Royal Statistical
#'   Society: Series B*, 82(1), 39-67.
#' @seealso [spec_curve()]
#' @export
#' @examples
#' fit <- fit_model(mtcars, "mpg", treatment = "am", controls = c("wt", "hp"), quiet = TRUE)
#' sensitivity_ovb(fit, "am", benchmark = "wt")
sensitivity_ovb <- function(fit, treatment, benchmark = NULL, q = 1, alpha = 0.05) {
  info <- .vrm_info(fit)
  if (.vrm_engine(info$engine) != "ml" || info$family != "linear")
    stop("sensitivity_ovb() needs a linear model with engine = \"ml\".", call. = FALSE)
  co <- summary(fit)$coefficients
  if (!treatment %in% rownames(co))
    stop("`", treatment, "` is not a coefficient. Coefficients: ",
         paste(rownames(co), collapse = ", "), call. = FALSE)
  t <- co[treatment, "t value"]
  df <- stats::df.residual(fit)

  out <- tibble::tibble(term = treatment, estimate = co[treatment, "Estimate"],
                        t = t, df = df, partial_r2 = t^2 / (t^2 + df),
                        rv = .rv(t, df, q, alpha = 1), rv_alpha = .rv(t, df, q, alpha))
  out <- dplyr::bind_cols(out, info$sample)

  if (!is.null(benchmark)) {
    d <- info$data
    rhs <- attr(stats::terms(fit), "term.labels")
    bad <- setdiff(benchmark, rownames(co))
    if (length(bad)) stop("Benchmark(s) not coefficients: ", paste(bad, collapse = ", "), call. = FALSE)
    trt_fit <- stats::lm(stats::reformulate(setdiff(rhs, treatment), treatment), d)
    tc <- summary(trt_fit)$coefficients
    attr(out, "benchmarks") <- tibble::tibble(
      covariate = benchmark,
      r2_with_treatment = tc[benchmark, "t value"]^2 /
        (tc[benchmark, "t value"]^2 + stats::df.residual(trt_fit)),
      r2_with_outcome = co[benchmark, "t value"]^2 / (co[benchmark, "t value"]^2 + df))
  }
  out
}

# Robustness value; follows sensemakr::robustness_value (v0.1.6). alpha = 1 gives the point RV.
.rv <- function(t, df, q, alpha) {
  fq <- q * abs(t / sqrt(df))
  fcrit <- abs(stats::qt(alpha / 2, df - 1)) / sqrt(df - 1)
  fqa <- fq - fcrit
  if (fqa < 0) return(0)
  if (fcrit > 0 && fq > 1 / fcrit) return((fq^2 - fcrit^2) / (1 + fq^2))
  2 / (1 + sqrt(1 + 4 / fqa^2))
}

#' Refit a Bayesian model under alternative priors
#'
#' Prior sensitivity: refits a brms model from [fit_model()] under each prior
#' in `priors` and stacks the coefficient tables, so you can see whether
#' conclusions depend on the prior. Pass the result to
#' `gg_coef(x, color = "prior")`.
#'
#' @param fit A model from [fit_model()] with `engine = "bayes"`.
#' @param priors Named list of `brms::prior()` specifications.
#' @param level Interval width.
#' @param ... Passed to `update()`, e.g. `chains`, `iter`.
#'
#' @return A tibble from [tidy_model()] with a `prior` column; the original
#'   fit is labelled `"original"`.
#' @export
#' @examples
#' \dontrun{
#' fit <- fit_model(d, "y", "x", engine = "bayes")
#' sp <- sensitivity_prior(fit, list(
#'   tight = brms::prior(normal(0, 0.5), class = "b"),
#'   wide  = brms::prior(normal(0, 10),  class = "b")))
#' gg_coef(sp, color = "prior")
#' }
sensitivity_prior <- function(fit, priors, level = 0.95, ...) {
  info <- .vrm_info(fit)
  if (.vrm_engine(info$engine) != "bayes") stop("sensitivity_prior() needs engine = \"bayes\".", call. = FALSE)
  if (!is.list(priors) || is.null(names(priors)) || any(names(priors) == ""))
    stop("`priors` must be a named list of brms priors.", call. = FALSE)
  refits <- lapply(priors, function(p) {
    f <- stats::update(fit, prior = p, refresh = 0, ...)
    attr(f, "vrm") <- info
    tidy_model(f, level)
  })
  dplyr::bind_rows(c(list(original = tidy_model(fit, level)), refits), .id = "prior")
}
