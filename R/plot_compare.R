#' Compare estimates across models side by side
#'
#' Stacks estimates from several models into one dot-and-whisker plot, one
#' color per model. Use it to compare specifications (with and without
#' controls), estimators (`engine = "ml"` vs `"bayes"`), or subsamples. The
#' legend shows each model's `n_obs`, because listwise deletion can give
#' models different samples, and then differences between them mix the
#' change in specification with the change in sample.
#'
#' Coefficients from different nonlinear models (logit, probit, ordinal) are
#' not on a common scale; compare [contrast_at()] results instead.
#'
#' @param models A named list. Each element is a [fit_model()] result (its
#'   coefficients from [tidy_model()] are used), or a data frame with
#'   `estimate`, `lower` and `upper`, such as [contrast_at()] output.
#' @param terms Optional character vector of terms to keep.
#' @param xlab Axis label. Default `"Estimate"`.
#' @param ... Passed to [gg_coef()], for example `labels` or `ref`.
#' @return A ggplot.
#' @seealso [gg_coef()], [tidy_model()], [spec_curve()]
#' @export
#' @examples
#' plot_compare(list(
#'   Bivariate = fit_model(mtcars, "mpg", treatment = "wt", quiet = TRUE),
#'   Controls  = fit_model(mtcars, "mpg", treatment = "wt", controls = c("hp", "am"), quiet = TRUE)
#' ), terms = "wt")
plot_compare <- function(models, terms = NULL, xlab = "Estimate", ...) {
  if (!is.list(models) || inherits(models, "data.frame") || is.null(names(models)) ||
      any(names(models) == ""))
    stop("`models` must be a named list, e.g. list(OLS = fit1, Bayes = fit2).", call. = FALSE)

  d <- purrr::imap_dfr(models, function(m, nm) {
    est <- if (!is.null(attr(m, "vrm"))) tidy_model(m) else if (is.data.frame(m)) m else
      stop("Model '", nm, "' is neither a fit_model() result nor a data frame.", call. = FALSE)
    if (!"term" %in% names(est)) {
      keys <- setdiff(names(est), c("estimate", "lower", "upper", "pr_positive", "n_obs", "n_miss"))
      est$term <- if (length(keys)) do.call(paste, c(lapply(keys, function(k) paste0(k, " = ", est[[k]])),
                                                     sep = ", ")) else "Effect"
    }
    n <- if ("n_obs" %in% names(est)) paste0(" (n = ", est$n_obs[1], ")") else ""
    tibble::tibble(term = as.character(est$term), estimate = est$estimate,
                   lower = est$lower, upper = est$upper, .model = paste0(nm, n))
  })
  d$.model <- factor(d$.model, levels = rev(unique(d$.model)))
  if (!is.null(terms)) {
    miss <- setdiff(terms, d$term)
    if (length(miss)) stop("Term(s) not found: ", paste(miss, collapse = ", "), call. = FALSE)
    d <- d[d$term %in% terms, ]
    d$term <- factor(d$term, levels = terms)
  }
  gg_coef(d, color = ".model", xlab = xlab, ...) +
    ggplot2::guides(colour = ggplot2::guide_legend(reverse = TRUE))
}
