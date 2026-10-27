#' Fit a regression model by maximum likelihood or Bayesian estimation
#'
#' Builds the formula from its parts, drops rows with missing values on the
#' model variables (listwise), fits the model with the chosen engine, and
#' reports `n_obs` and `n_miss`. The returned object is the engine's own model
#' (`lm`, `glm`, `polr`, `multinom` or `brmsfit`), so `summary()`, `plot()`
#' and other packages work on it as usual.
#'
#' | `family`   | `engine = "ml"`        | `engine = "bayes"` (brms) |
#' |------------|------------------------|---------------------------|
#' | linear     | `stats::lm()`          | `gaussian()`       |
#' | binary     | `stats::glm(binomial)` | `bernoulli()`      |
#' | count      | `stats::glm(poisson)`  | `poisson()`        |
#' | ordinal    | `MASS::polr()`         | `cumulative()`     |
#' | nominal    | `nnet::multinom()`     | `categorical()`    |
#'
#' @param data A data frame.
#' @param outcome Name of the outcome column.
#' @param treatment Character vector of focal predictor(s).
#' @param moderator Optional name of one moderator. It is interacted with
#'   every treatment.
#' @param controls Optional character vector of control variables.
#' @param formula Optional formula. If supplied, `outcome`, `treatment`,
#'   `moderator` and `controls` are ignored.
#' @param family One of `"linear"`, `"binary"`, `"ordinal"`, `"nominal"` or
#'   `"count"`.
#' @param engine `"ml"` (maximum likelihood; OLS for the linear model, which
#'   gives the same coefficients) or `"bayes"` (Bayesian estimation with
#'   brms). `"lm"` and `"brms"` are accepted as aliases.
#' @param link Link for binary and ordinal models: `"logit"` (default) or
#'   `"probit"`.
#' @param weights Optional name of a column of observation weights. With
#'   `engine = "ml"` they enter `lm()`/`glm()` as case weights, so point
#'   estimates are weighted but standard errors are not design-based or
#'   robust; for survey or inverse-probability weights, use the bootstrap
#'   ([sim_coefs()] with `method = "bootstrap"`) or the survey package.
#' @param seed Seed passed to `brms::brm()`. Ignored for `engine = "ml"`.
#' @param quiet If `FALSE` (default), print the formula and sample counts.
#' @param ... Passed to the fitting function, for example `prior`, `chains`
#'   or `iter` for brms.
#'
#' @return The fitted model. The attribute `"vrm"` holds the specification,
#'   the analysis data, and `sample` (a tibble with `n_obs` and `n_miss`).
#' @seealso [tidy_model()], [predict_at()], [contrast_at()], [diagnose_model()]
#' @references
#' Bürkner, P.-C. (2017). brms: An R package for Bayesian multilevel models
#' using Stan. *Journal of Statistical Software*, 80(1), 1-28.
#' \doi{10.18637/jss.v080.i01}
#'
#' Bürkner, P.-C., & Vuorre, M. (2019). Ordinal regression models in
#' psychology: A tutorial. *Advances in Methods and Practices in Psychological
#' Science*, 2(1), 77-101. \doi{10.1177/2515245918823199}
#'
#' McCullagh, P. (1980). Regression models for ordinal data. *Journal of the
#' Royal Statistical Society: Series B*, 42(2), 109-142.
#'
#' Nelder, J. A., & Wedderburn, R. W. M. (1972). Generalized linear models.
#' *Journal of the Royal Statistical Society: Series A*, 135(3), 370-384.
#' \doi{10.2307/2344614}
#'
#' R Core Team. R: A language and environment for statistical computing
#' (`stats::lm()`, `stats::glm()`). R Foundation for Statistical Computing.
#'
#' Venables, W. N., & Ripley, B. D. (2002). *Modern Applied Statistics with S*
#' (4th ed.). Springer (`MASS::polr()`, `nnet::multinom()`).
#' \doi{10.1007/978-0-387-21706-2}
#' @export
#' @examples
#' fit <- fit_model(mtcars, "mpg", treatment = "wt", controls = "hp")
#' tidy_model(fit)
#'
#' fit_b <- fit_model(mtcars, "am", treatment = "wt", family = "binary")
#' \dontrun{
#' fit_bayes <- fit_model(mtcars, "mpg", treatment = "wt", engine = "bayes")
#' }
fit_model <- function(data, outcome = NULL, treatment = NULL, moderator = NULL,
                      controls = NULL, formula = NULL,
                      family = c("linear", "binary", "ordinal", "nominal", "count"),
                      engine = c("ml", "bayes", "lm", "brms"), link = c("logit", "probit"),
                      weights = NULL, seed = 1234, quiet = FALSE, ...) {
  family <- match.arg(family)
  engine <- .vrm_engine(match.arg(engine))
  link   <- match.arg(link)
  if (!is.data.frame(data)) stop("`data` must be a data frame.", call. = FALSE)

  if (is.null(formula)) formula <- vrm_formula(outcome, treatment, moderator, controls)
  formula <- stats::as.formula(formula)
  outcome <- all.vars(formula)[1]

  vars <- unique(c(all.vars(formula), weights))
  .check_cols(data, vars)
  keep <- stats::complete.cases(data[vars])
  sample <- tibble::tibble(n_obs = sum(keep), n_miss = sum(!keep))
  d <- tibble::as_tibble(data[keep, , drop = FALSE])
  if (!nrow(d)) stop("No complete rows on the model variables.", call. = FALSE)

  d[[outcome]] <- .prepare_outcome(d[[outcome]], family, engine, outcome)
  if (!is.null(weights)) d$.vrm_w <- d[[weights]]

  fit <- if (engine == "ml") .fit_ml(formula, d, family, link, weights, ...)
         else .fit_brms(formula, d, family, link, weights, seed, ...)

  attr(fit, "vrm") <- list(formula = formula, family = family, engine = engine,
                           link = link, treatment = treatment,
                           moderator = moderator, weights = weights,
                           data = d, sample = sample)
  if (!quiet)
    message(family, " model (", engine, "): ", deparse1(formula),
            "\n  n_obs = ", sample$n_obs, ", n_miss = ", sample$n_miss)
  fit
}

#' Build a model formula from its parts
#'
#' `outcome ~ treatment * moderator + controls`. With several treatments and a
#' moderator, each treatment is interacted with the moderator.
#'
#' @inheritParams fit_model
#' @return A formula.
#' @export
#' @examples
#' vrm_formula("y", "x", moderator = "m", controls = c("age", "female"))
vrm_formula <- function(outcome, treatment, moderator = NULL, controls = NULL) {
  if (!is.character(outcome) || length(outcome) != 1L)
    stop("`outcome` must be one column name.", call. = FALSE)
  if (!is.character(treatment) || !length(treatment))
    stop("`treatment` must name at least one column.", call. = FALSE)
  if (length(moderator) > 1L) stop("Use at most one `moderator`.", call. = FALSE)
  core <- paste(treatment, collapse = " + ")
  if (!is.null(moderator))
    core <- paste0(if (length(treatment) > 1L) paste0("(", core, ")") else core,
                   " * ", moderator)
  stats::as.formula(paste(outcome, "~", paste(c(core, controls), collapse = " + ")))
}

.prepare_outcome <- function(y, family, engine, name) {
  switch(family,
    linear = , count = {
      if (!is.numeric(y)) stop("`", name, "` must be numeric for a ", family,
                               " model.", call. = FALSE)
      y
    },
    binary = {
      lv <- sort(unique(y))
      if (length(lv) != 2L)
        stop("`", name, "` must have exactly two values for a binary model.", call. = FALSE)
      if (is.numeric(y) && all(lv == c(0, 1))) return(y)
      message("Coding `", name, "` as 1 = '", lv[2], "', 0 = '", lv[1], "'.")
      as.integer(y == lv[2])
    },
    ordinal = {
      if (is.ordered(y)) return(droplevels(y))
      message("Treating `", name, "` as ordered with levels: ",
              paste(sort(unique(y)), collapse = " < "))
      factor(y, levels = sort(unique(y)), ordered = TRUE)
    },
    nominal = {
      y <- droplevels(factor(y))
      if (nlevels(y) < 3L)
        stop("A nominal model needs 3+ categories; use family = \"binary\".", call. = FALSE)
      y
    })
}

.fit_ml <- function(formula, d, family, link, weights, ...) {
  w <- !is.null(weights)
  fit <- switch(family,
    linear  = if (w) stats::lm(formula, d, weights = .vrm_w, ...)
              else stats::lm(formula, d, ...),
    binary  = if (w) withCallingHandlers(
                stats::glm(formula, stats::binomial(link), d, weights = .vrm_w, ...),
                warning = function(cnd) if (grepl("non-integer #successes", conditionMessage(cnd)))
                  invokeRestart("muffleWarning"))
              else stats::glm(formula, stats::binomial(link), d, ...),
    count   = if (w) stats::glm(formula, stats::poisson(), d, weights = .vrm_w, ...)
              else stats::glm(formula, stats::poisson(), d, ...),
    ordinal = {
      method <- if (link == "logit") "logistic" else "probit"
      if (w) MASS::polr(formula, d, weights = .vrm_w, method = method, Hess = TRUE, ...)
      else MASS::polr(formula, d, method = method, Hess = TRUE, ...)
    },
    nominal = {
      if (!requireNamespace("nnet", quietly = TRUE))
        stop("Package 'nnet' is required for nominal models with engine = \"ml\".",
             call. = FALSE)
      if (w) nnet::multinom(formula, d, weights = .vrm_w, Hess = TRUE, trace = FALSE, ...)
      else nnet::multinom(formula, d, Hess = TRUE, trace = FALSE, ...)
    })
  fit$call$formula <- formula
  fit
}

.fit_brms <- function(formula, d, family, link, weights, seed, ...) {
  if (!requireNamespace("brms", quietly = TRUE))
    stop("Package 'brms' is required for engine = \"bayes\".", call. = FALSE)
  fam <- switch(family,
    linear  = stats::gaussian(),
    binary  = brms::bernoulli(link),
    count   = stats::poisson(),
    ordinal = brms::cumulative(link),
    nominal = brms::categorical())
  if (!is.null(weights)) {
    rhs <- deparse1(formula[[3]])
    formula <- stats::as.formula(paste(all.vars(formula)[1], "| weights(.vrm_w) ~", rhs))
  }
  brms::brm(formula, data = d, family = fam, seed = seed, ...)
}

.vrm_engine <- function(engine) {
  c(ml = "ml", lm = "ml", bayes = "bayes", brms = "bayes")[[engine]]
}

.vrm_info <- function(fit) {
  info <- attr(fit, "vrm")
  if (!is.null(info)) return(info)
  if (inherits(fit, "brmsfit")) return(.brms_info(fit))
  stop("`fit` must come from fit_model() or brms::brm().", call. = FALSE)
}

# Specification for a model fit with brms::brm() directly. The analysis data
# is fit$data (complete cases only), so n_miss is unknown.
.brms_info <- function(fit) {
  fams <- c(gaussian = "linear", bernoulli = "binary", cumulative = "ordinal",
            categorical = "nominal", poisson = "count")
  family <- fams[fit$family$family]
  if (is.na(family))
    stop("brms family '", fit$family$family, "' is not supported.", call. = FALSE)
  list(formula = stats::formula(fit$formula), family = unname(family), engine = "bayes",
       link = fit$family$link, treatment = NULL, moderator = NULL, weights = NULL,
       data = tibble::as_tibble(fit$data, .name_repair = "minimal"),
       sample = tibble::tibble(n_obs = nrow(fit$data), n_miss = NA_integer_))
}

#' Tidy coefficient table for any fit_model() result
#'
#' The same columns for every engine and family, so frequentist and Bayesian
#' results can be stacked and plotted together with [gg_coef()].
#'
#' For `engine = "ml"`, intervals are Wald intervals: t-based for the linear
#' model, normal-based otherwise. For `engine = "bayes"`, `estimate` is the posterior
#' mean, `se` is the posterior SD, the interval is an equal-tailed credible
#' interval, and `p` is `NA`.
#'
#' @param fit A model from [fit_model()], or a brmsfit from [brms::brm()].
#' @param level Interval width. Default `0.95`.
#'
#' @return A tibble with `term`, `estimate`, `se`, `lower`, `upper`, `p`,
#'   `n_obs` and `n_miss`. Term labels follow the fitting function. For
#'   `engine = "ml"`, ordinal cutpoints are labelled `cut:<lower>|<upper>` and
#'   nominal terms `<category>:<term>`; for `engine = "bayes"` they are brms
#'   names (`Intercept[1]`, `mu<category>_<term>`).
#' @export
#' @examples
#' tidy_model(fit_model(mtcars, "mpg", treatment = "wt", quiet = TRUE))
tidy_model <- function(fit, level = 0.95) {
  info <- .vrm_info(fit)
  a <- (1 - level) / 2

  out <- if (.vrm_engine(info$engine) == "bayes") {
    fx <- brms::fixef(fit, probs = c(a, 1 - a))
    tibble::tibble(term = rownames(fx), estimate = fx[, 1], se = fx[, 2],
                   lower = fx[, 3], upper = fx[, 4], p = NA_real_)
  } else {
    est <- switch(class(fit)[1],
      polr     = c(stats::coef(fit), stats::setNames(fit$zeta, paste0("cut:", names(fit$zeta)))),
      multinom = { b <- stats::coef(fit); stats::setNames(as.vector(t(b)),
                   paste0(rep(rownames(b), each = ncol(b)), ":", colnames(b))) },
      stats::coef(fit))
    est <- est[!is.na(est)]
    se <- sqrt(diag(stats::vcov(fit)))[seq_along(est)]
    df <- if (inherits(fit, "lm") && !inherits(fit, "glm")) stats::df.residual(fit) else Inf
    crit <- stats::qt(1 - a, df)
    term <- names(est)
    est <- unname(est)
    se <- unname(se)
    tibble::tibble(term = term, estimate = est, se = se,
                   lower = est - crit * se, upper = est + crit * se,
                   p = 2 * stats::pt(-abs(est / se), df))
  }
  dplyr::bind_cols(out, info$sample)
}
