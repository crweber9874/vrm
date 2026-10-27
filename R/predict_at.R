#' Predicted outcomes at chosen values of the predictors
#'
#' Sets the variables in `at` to each combination of the values you supply and
#' returns the expected outcome with an uncertainty interval: a mean for
#' linear models, a probability for binary models, one probability per
#' category for ordinal and nominal models, and an expected count for count
#' models.
#'
#' **`average = TRUE` (default)** sets every respondent in the analysis
#' sample to the `at` values, predicts, and averages: the *average
#' prediction*, also called g-computation. Other covariates keep their
#' observed values. **`average = FALSE`** predicts for one *typical* case,
#' with numeric covariates at their mean and categorical covariates at their
#' most common value. The two differ in nonlinear models, so report which
#' one you used.
#'
#' Uncertainty: for `engine = "bayes"` the draws are posterior draws. For
#' `engine = "ml"`, `method = "simulation"` draws coefficients from their
#' asymptotic sampling distribution, \eqn{\tilde\beta \sim N(\hat\beta, \hat V)}
#' (King, Tomz & Wittenberg 2000), and `method = "bootstrap"` refits the model
#' on `ndraws` resamples of the rows (Efron & Tibshirani 1993). See
#' [sim_coefs()] to inspect the coefficient draws directly.
#'
#' @param fit A model from [fit_model()], or a model fit directly with
#'   [brms::brm()] (gaussian, bernoulli, cumulative, categorical or poisson
#'   family; `n_miss` is then unknown).
#' @param at Named list of values, for example `list(x = c(0, 1), m = 1:3)`.
#' @param average Average over the sample (`TRUE`) or use a typical case
#'   (`FALSE`)?
#' @param level Interval width. Default `0.95`.
#' @param ndraws Number of draws. Default `1000`.
#' @param method For `engine = "ml"`: `"simulation"` (default) or
#'   `"bootstrap"`. Ignored for `engine = "bayes"`.
#'
#' @return A tibble with one row per combination of `at` (and per `.category`
#'   for ordinal and nominal models) and the columns `estimate`, `lower`,
#'   `upper`, `n_obs` and `n_miss`. For `engine = "ml"`, `estimate` is the
#'   maximum-likelihood prediction and the interval comes from the simulated
#'   draws. For `engine = "bayes"`, `estimate` is the posterior mean. Long-format
#'   draws (`.draw`, `.epred`; `.draw == 0` is the MLE) are in
#'   `attr(x, "draws")`, for use with [gg_posterior_ridges()].
#' @references King, G., Tomz, M., & Wittenberg, J. (2000). Making the most of
#'   statistical analyses. *American Journal of Political Science*, 44(2),
#'   347-361.
#'
#'   Efron, B., & Tibshirani, R. J. (1993). *An Introduction to the Bootstrap*.
#'   Chapman & Hall.
#' @seealso [contrast_at()], [plot_predictions()], [sim_coefs()]
#' @export
#' @examples
#' fit <- fit_model(mtcars, "am", treatment = "wt", controls = "hp",
#'                  family = "binary", quiet = TRUE)
#' predict_at(fit, at = list(wt = c(2, 3, 4)))
predict_at <- function(fit, at, average = TRUE, level = 0.95, ndraws = 1000,
                       method = c("simulation", "bootstrap")) {
  info <- .vrm_info(fit)
  draws <- .draws_at(fit, info, at, average, .sampler(fit, info, ndraws, match.arg(method)))
  out <- .summarise_draws(draws, setdiff(names(draws), c(".draw", ".epred")), level)
  out$pr_positive <- NULL
  out <- dplyr::bind_cols(out, info$sample[rep(1, nrow(out)), ])
  attr(out, "draws") <- draws
  attr(out, "source") <- list(data = info$data, outcome = all.vars(info$formula)[1],
                              family = info$family)
  out
}

#' Effect of changing one predictor, with uncertainty
#'
#' The difference in predicted outcome when `treatment` moves from
#' `values[1]` to `values[2]`, optionally at each level of other variables in
#' `at`, for example a moderator. Both predictions use the same draws, so the
#' interval accounts for their covariance. With `average = TRUE` this is the
#' average marginal effect (AME) of a discrete change. On the outcome scale it
#' can be compared across model families and specifications, which logit or
#' probit coefficients cannot (they are non-collapsible).
#'
#' @inheritParams predict_at
#' @param treatment Name of the variable to change.
#' @param values Length-two vector: from, to.
#' @param at Optional named list of other variables to condition on.
#'
#' @return A tibble with the `at` variables, `.category` if the model has
#'   categories, `estimate`, `lower`, `upper`, `pr_positive` (the share of
#'   draws above zero), `n_obs` and `n_miss`. Draws are in
#'   `attr(x, "draws")`.
#' @seealso [predict_at()], [plot_contrasts()]
#' @export
#' @examples
#' fit <- fit_model(mtcars, "mpg", treatment = "wt", moderator = "am", quiet = TRUE)
#' contrast_at(fit, "wt", values = c(2, 3), at = list(am = c(0, 1)))
contrast_at <- function(fit, treatment, values, at = list(), average = TRUE,
                        level = 0.95, ndraws = 1000,
                        method = c("simulation", "bootstrap")) {
  info <- .vrm_info(fit)
  if (length(values) != 2L) stop("`values` must have length 2 (from, to).", call. = FALSE)
  if (treatment %in% names(at)) stop("`treatment` should not also appear in `at`.", call. = FALSE)

  grid_at <- c(stats::setNames(list(values), treatment), at)
  draws <- .draws_at(fit, info, grid_at, average, .sampler(fit, info, ndraws, match.arg(method)))
  keys <- setdiff(names(draws), c(".draw", ".epred", treatment))

  lo <- draws[as.character(draws[[treatment]]) == as.character(values[1]), ]
  hi <- draws[as.character(draws[[treatment]]) == as.character(values[2]), ]
  diffs <- dplyr::inner_join(lo[c(keys, ".draw", ".epred")], hi[c(keys, ".draw", ".epred")],
                             by = c(keys, ".draw"), suffix = c("_lo", "_hi")) |>
    dplyr::transmute(dplyr::across(dplyr::all_of(c(keys, ".draw"))),
                     .epred = .data$.epred_hi - .data$.epred_lo)

  out <- .summarise_draws(diffs, keys, level)
  out <- dplyr::bind_cols(out, info$sample[rep(1, nrow(out)), ])
  attr(out, "draws") <- diffs
  attr(out, "contrast") <- list(treatment = treatment, values = values)
  out
}

# Draw 0, when present, is the plug-in (maximum likelihood) prediction and
# serves as the point estimate; the interval uses the simulated draws only.
.summarise_draws <- function(draws, keys, level) {
  a <- (1 - level) / 2
  draws |>
    dplyr::group_by(dplyr::across(dplyr::all_of(keys))) |>
    dplyr::summarise(
      estimate = if (any(.data$.draw == 0)) .data$.epred[.data$.draw == 0]
                 else mean(.data$.epred),
      lower = unname(stats::quantile(.data$.epred[.data$.draw > 0], a)),
      upper = unname(stats::quantile(.data$.epred[.data$.draw > 0], 1 - a)),
      pr_positive = mean(.data$.epred[.data$.draw > 0] > 0),
      .groups = "drop")
}

# Long draws for every row of the `at` grid: grid cols, [.category], .draw, .epred.
.draws_at <- function(fit, info, at, average, sampler) {
  if (!is.list(at) || is.null(names(at)) || any(names(at) == ""))
    stop("`at` must be a named list, e.g. list(x = c(0, 1)).", call. = FALSE)
  d <- info$data
  .check_cols(d, names(at))
  grid <- tidyr::expand_grid(!!!at)
  for (v in names(grid))
    if (is.factor(d[[v]]) || is.character(d[[v]]))
      grid[[v]] <- factor(as.character(grid[[v]]), levels = unique(as.character(at[[v]])))
  base <- if (average) d else .typical(d)

  purrr::map_dfr(seq_len(nrow(grid)), function(g) {
    nd <- base
    for (v in names(grid)) nd[[v]] <- .match_type(grid[[v]][g], d[[v]])
    arr <- sampler(nd)
    vals <- apply(arr, c(1, 3), mean)
    cats <- dimnames(arr)[[3]]
    first <- if (.vrm_engine(info$engine) == "ml") 0L else 1L
    res <- tibble::tibble(.draw = rep(seq_len(nrow(vals)) - 1L + first, ncol(vals)),
                          .epred = as.vector(vals))
    if (!is.null(cats)) res$.category <- factor(rep(cats, each = nrow(vals)), levels = cats)
    dplyr::bind_cols(grid[rep(g, nrow(res)), ], res)
  })
}

.typical <- function(d) {
  tibble::as_tibble(lapply(d, function(x) {
    if (is.numeric(x)) return(mean(x))
    tab <- table(x)
    v <- names(tab)[which.max(tab)]
    if (is.factor(x)) factor(v, levels = levels(x), ordered = is.ordered(x))
    else if (is.logical(x)) as.logical(v) else v
  }))
}

.match_type <- function(value, template) {
  if (is.factor(template)) {
    if (!as.character(value) %in% levels(template))
      stop("'", value, "' is not a level of this factor. Levels: ",
           paste(levels(template), collapse = ", "), call. = FALSE)
    return(factor(as.character(value), levels = levels(template), ordered = is.ordered(template)))
  }
  if (is.character(template)) return(as.character(value))
  value
}

# Coefficient vector in the order the sampler uses: polr = (beta, cutpoints),
# multinom = row-wise (category x term), lm/glm = non-aliased coefficients.
.coef_vec <- function(fit) {
  switch(class(fit)[1],
    polr = c(stats::coef(fit), fit$zeta),
    multinom = {
      b <- stats::coef(fit)
      stats::setNames(as.vector(t(b)), paste(rep(rownames(b), each = ncol(b)), colnames(b), sep = ":"))
    },
    { b <- stats::coef(fit); b[!is.na(b)] })
}

# Matrix of coefficient draws; row 1 is the MLE, rows 2..ndraws+1 are draws.
.coef_draws <- function(fit, info, ndraws, method = c("simulation", "bootstrap")) {
  method <- match.arg(method)
  b <- .coef_vec(fit)
  if (method == "simulation") {
    V <- stats::vcov(fit)
    if (!inherits(fit, c("polr", "multinom"))) V <- V[names(b), names(b), drop = FALSE]
    return(rbind(b, MASS::mvrnorm(ndraws, b, V)))
  }
  d <- info$data
  boot <- t(vapply(seq_len(ndraws), function(i) {
    bi <- tryCatch(suppressWarnings(.coef_vec(
      .fit_ml(info$formula, d[sample.int(nrow(d), replace = TRUE), ], info$family,
              info$link, info$weights))), error = function(e) NULL)
    if (is.null(bi) || !identical(names(bi), names(b))) rep(NA_real_, length(b)) else bi
  }, numeric(length(b))))
  bad <- !stats::complete.cases(boot)
  if (all(bad)) stop("Every bootstrap refit failed.", call. = FALSE)
  if (any(bad))
    warning(sum(bad), " of ", ndraws, " bootstrap refits failed (for example a ",
            "category or factor level absent from the resample) and were dropped.",
            call. = FALSE)
  rbind(b, boot[!bad, , drop = FALSE])
}

# Returns function(newdata) -> array [draws, rows, categories]. Parameter draws
# are fixed once so every call shares them; for ml engines row 1 is the MLE.
.sampler <- function(fit, info, ndraws, method = "simulation") {
  if (.vrm_engine(info$engine) == "bayes") {
    ids <- sample(brms::ndraws(fit), min(ndraws, brms::ndraws(fit)))
    return(function(nd) {
      e <- brms::posterior_epred(fit, newdata = nd, draw_ids = ids)
      if (length(dim(e)) == 2L) dim(e) <- c(dim(e), 1L)
      e
    })
  }

  tt <- stats::delete.response(stats::terms(fit))
  xmat <- function(nd) {
    mf <- stats::model.frame(tt, nd, xlev = fit$xlevels, na.action = stats::na.pass)
    stats::model.matrix(tt, mf, contrasts.arg = fit$contrasts)
  }
  as3 <- function(m) array(m, c(dim(m), 1L))
  B <- .coef_draws(fit, info, ndraws, method)

  switch(class(fit)[1],
    polr = {
      p <- length(stats::coef(fit))
      cdf <- if (fit$method == "probit") stats::pnorm else stats::plogis
      function(nd) {
        X <- xmat(nd)[, names(stats::coef(fit)), drop = FALSE]
        eta <- B[, seq_len(p), drop = FALSE] %*% t(X)
        cum <- vapply(seq_along(fit$zeta), function(k) cdf(B[, p + k] - eta), eta)
        cum <- array(c(cum, rep(1, length(eta))), c(dim(eta), length(fit$zeta) + 1L))
        probs <- cum
        probs[, , -1] <- cum[, , -1, drop = FALSE] - cum[, , -dim(cum)[3], drop = FALSE]
        dimnames(probs) <- list(NULL, NULL, fit$lev)
        probs
      }
    },
    multinom = {
      b <- stats::coef(fit)
      function(nd) {
        X <- xmat(nd)
        eta <- lapply(seq_len(nrow(b)), function(k)
          B[, (k - 1) * ncol(b) + seq_len(ncol(b)), drop = FALSE] %*% t(X))
        ex <- exp(array(c(0 * eta[[1]], unlist(eta)), c(dim(eta[[1]]), nrow(b) + 1L)))
        probs <- ex / as.vector(apply(ex, c(1, 2), sum))
        dimnames(probs) <- list(NULL, NULL, fit$lev)
        probs
      }
    },
    {
      ok <- !is.na(stats::coef(fit))
      inv <- if (inherits(fit, "glm")) stats::family(fit)$linkinv else identity
      function(nd) as3(inv(B %*% t(xmat(nd)[, ok, drop = FALSE])))
    })
}

#' Draw coefficients by simulation or bootstrap
#'
#' Makes the uncertainty behind [predict_at()] and [contrast_at()] visible.
#' `method = "simulation"` draws each coefficient vector from the
#' multivariate normal approximation to the sampling distribution,
#' \eqn{\tilde\beta \sim N(\hat\beta, \hat V)}, using `vcov(fit)`
#' (King, Tomz & Wittenberg 2000; Gelman & Hill 2007, ch. 7).
#' `method = "bootstrap"` resamples rows with replacement and refits the
#' model each time (Efron & Tibshirani 1993); it makes no normality
#' assumption, but takes `ndraws` refits.
#'
#' Any quantity computed from the draws (a prediction, a difference, a ratio
#' of coefficients) inherits their uncertainty: compute it once per draw and
#' take quantiles.
#'
#' `arm::sim()` (Gelman & Hill 2007) also draws the residual standard
#' deviation for linear models. `sim_coefs()` draws coefficients only, which
#' is all that predictions of the expected outcome need.
#'
#' @param fit A model from [fit_model()] with `engine = "ml"`.
#' @param ndraws Number of draws. Default `1000`.
#' @param method `"simulation"` (default) or `"bootstrap"`.
#'
#' @return A tibble with `.draw` (0 is the maximum likelihood estimate) and one
#'   column per parameter. Ordinal cutpoints are prefixed `cut:`; nominal
#'   coefficients are `category:term`. `n_obs` and `n_miss` are in
#'   `attr(x, "sample")`.
#' @references
#' Efron, B., & Tibshirani, R. J. (1993). *An Introduction to the Bootstrap*.
#' Chapman & Hall.
#'
#' Gelman, A., & Hill, J. (2007). *Data Analysis Using Regression and
#' Multilevel/Hierarchical Models*. Cambridge University Press.
#'
#' King, G., Tomz, M., & Wittenberg, J. (2000). Making the most of statistical
#' analyses. *American Journal of Political Science*, 44(2), 347-361.
#' @seealso [predict_at()], [contrast_at()]
#' @export
#' @examples
#' fit <- fit_model(mtcars, "mpg", treatment = "wt", controls = "hp", quiet = TRUE)
#' sims <- sim_coefs(fit, ndraws = 500)
#' quantile(sims$wt[-1], c(0.025, 0.975))   # compare confint(fit)
sim_coefs <- function(fit, ndraws = 1000, method = c("simulation", "bootstrap")) {
  info <- .vrm_info(fit)
  if (.vrm_engine(info$engine) != "ml")
    stop("sim_coefs() is for engine = \"ml\"; a Bayesian fit already has posterior draws ",
         "(brms::as_draws_df()).", call. = FALSE)
  B <- .coef_draws(fit, info, ndraws, match.arg(method))
  if (inherits(fit, "polr"))
    colnames(B) <- c(names(stats::coef(fit)), paste0("cut:", names(fit$zeta)))
  out <- tibble::as_tibble(as.data.frame(B, check.names = FALSE))
  out <- tibble::add_column(out, .draw = seq_len(nrow(B)) - 1L, .before = 1)
  attr(out, "sample") <- info$sample
  out
}
