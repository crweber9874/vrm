#' Specify a data-generating process for a simulation study
#'
#' Describes how simulated data are generated: a focal predictor `x`, an
#' optional confounder `z`, an optional binary moderator `m`, and an outcome
#' drawn from a linear, binary, ordinal or count model with linear predictor
#'
#' \deqn{\eta = \beta_0 + \beta_x x + \beta_z z + \beta_m m + \beta_{xm} x m + u_g}
#'
#' Each complication is one argument, so a study can switch it on and off:
#' confounding (`rho_xz`, `b_z`), heteroskedasticity (`hetero`), measurement
#' error in `x` (`x_error`), clustering (`clusters`, `cluster_sd`,
#' `x_cluster_share`) and overdispersion (`overdispersion`). Print the object
#' to see the model it implies.
#'
#' `x` and `z` start as standard normal with correlation `rho_xz`. For
#' `x_dist = "binary"` the latent `x` is split at 0 and for `"uniform"` it is
#' mapped through the normal CDF, so the realised correlation is smaller than
#' `rho_xz`. With clusters, a share `x_cluster_share` of the variance of `x`
#' is between clusters; naive standard errors understate uncertainty only when
#' both `x` and the outcome vary by cluster (Moulton 1990).
#'
#' @param family `"linear"`, `"binary"`, `"ordinal"` or `"count"` (Poisson
#'   or, with `overdispersion > 0`, negative binomial).
#' @param link `"logit"` or `"probit"`, for binary and ordinal outcomes.
#' @param intercept \eqn{\beta_0}. Ignored for ordinal outcomes, where the
#'   cutpoints play its role.
#' @param b_x,b_z,b_m,b_xm True coefficients of `x`, `z`, `m` and `x:m`.
#' @param x_dist Distribution of `x`: `"normal"`, `"binary"` or `"uniform"`.
#' @param rho_xz Correlation between latent `x` and `z`, in (-1, 1).
#' @param sigma Residual standard deviation (linear outcomes).
#' @param hetero Heteroskedasticity: the residual SD is
#'   `sigma * exp(hetero * x)` on the standardized latent `x`. `0` is
#'   homoskedastic. Linear outcomes only.
#' @param x_error SD of classical measurement error added to `x`; the model
#'   is fit to the error-prone `x`. Not available for binary `x`.
#' @param clusters Number of clusters (`0` for none).
#' @param cluster_sd SD of the cluster random intercept \eqn{u_g}.
#' @param x_cluster_share Share of the variance of `x` that lies between
#'   clusters, in \[0, 1).
#' @param overdispersion For count outcomes, \eqn{\alpha} in
#'   \eqn{Var(y) = \mu + \alpha\mu^2}. `0` is Poisson.
#' @param cutpoints Increasing thresholds on the latent scale for ordinal
#'   outcomes; `k` cutpoints give `k + 1` categories.
#' @param moderator Include `m` and `x:m`? Defaults to `TRUE` when `b_m` or
#'   `b_xm` is non-zero.
#' @return An object of class `vrm_dgp`.
#' @references Moulton, B. R. (1990). An illustration of a pitfall in
#'   estimating the effects of aggregate variables on micro units. *Review of
#'   Economics and Statistics*, 72(2), 334-338.
#' @seealso [sim_data()], [sim_study()]
#' @export
#' @examples
#' sim_dgp(b_x = 0.3, b_z = 0.5, rho_xz = 0.4)
sim_dgp <- function(family = c("linear", "binary", "ordinal", "count"),
                    link = c("logit", "probit"),
                    intercept = 0, b_x = 0.5, b_z = 0, b_m = 0, b_xm = 0,
                    x_dist = c("normal", "binary", "uniform"),
                    rho_xz = 0, sigma = 1, hetero = 0, x_error = 0,
                    clusters = 0, cluster_sd = 0, x_cluster_share = 0,
                    overdispersion = 0, cutpoints = c(-1, 0, 1),
                    moderator = b_m != 0 || b_xm != 0) {
  family <- match.arg(family)
  link <- match.arg(link)
  x_dist <- match.arg(x_dist)
  num1 <- function(v, nm) if (!is.numeric(v) || length(v) != 1L || !is.finite(v))
    stop("`", nm, "` must be one finite number.", call. = FALSE)
  for (nm in c("intercept", "b_x", "b_z", "b_m", "b_xm", "rho_xz", "sigma", "hetero",
               "x_error", "clusters", "cluster_sd", "x_cluster_share", "overdispersion"))
    num1(get(nm), nm)
  if (abs(rho_xz) >= 1) stop("`rho_xz` must be between -1 and 1.", call. = FALSE)
  if (sigma <= 0) stop("`sigma` must be positive.", call. = FALSE)
  if (x_error < 0 || cluster_sd < 0 || overdispersion < 0)
    stop("`x_error`, `cluster_sd` and `overdispersion` cannot be negative.", call. = FALSE)
  if (x_cluster_share < 0 || x_cluster_share >= 1)
    stop("`x_cluster_share` must be in [0, 1).", call. = FALSE)
  if (clusters != round(clusters) || clusters < 0 || clusters == 1)
    stop("`clusters` must be 0 (none) or a whole number of at least 2.", call. = FALSE)
  if (clusters == 0 && (cluster_sd > 0 || x_cluster_share > 0))
    stop("`cluster_sd` and `x_cluster_share` need `clusters` >= 2.", call. = FALSE)
  if (x_dist == "binary" && x_error > 0)
    stop("Measurement error applies to continuous `x`; use x_dist = \"normal\" or \"uniform\".",
         call. = FALSE)
  if (family != "linear" && hetero != 0)
    stop("`hetero` applies to linear outcomes only.", call. = FALSE)
  if (family != "count" && overdispersion > 0)
    stop("`overdispersion` applies to count outcomes only.", call. = FALSE)
  if (family == "ordinal" && (!is.numeric(cutpoints) || !length(cutpoints) ||
                              is.unsorted(cutpoints, strictly = TRUE)))
    stop("`cutpoints` must be strictly increasing numbers.", call. = FALSE)
  if (!moderator && (b_m != 0 || b_xm != 0))
    stop("`b_m` and `b_xm` need `moderator = TRUE`.", call. = FALSE)

  structure(list(family = family, link = link, intercept = intercept,
                 b_x = b_x, b_z = b_z, b_m = b_m, b_xm = b_xm, x_dist = x_dist,
                 rho_xz = rho_xz, sigma = sigma, hetero = hetero, x_error = x_error,
                 clusters = as.integer(clusters), cluster_sd = cluster_sd,
                 x_cluster_share = x_cluster_share, overdispersion = overdispersion,
                 cutpoints = cutpoints, moderator = isTRUE(moderator)),
            class = "vrm_dgp")
}

#' @export
print.vrm_dgp <- function(x, ...) {
  f <- function(v) trimws(formatC(v, digits = 3, format = "g"))
  eta <- c(if (x$family != "ordinal") f(x$intercept), paste(f(x$b_x), "* x"),
           paste(f(x$b_z), "* z"),
           if (x$moderator) c(paste(f(x$b_m), "* m"), paste(f(x$b_xm), "* x*m")),
           if (x$clusters) "u[g]")
  out <- switch(x$family,
    linear  = sprintf("y = eta + e,  e ~ N(0, %s)", if (x$hetero) sprintf("(%s * exp(%s * x))^2", f(x$sigma), f(x$hetero)) else paste0(f(x$sigma), "^2")),
    binary  = sprintf("Pr(y = 1) = %s(eta)", if (x$link == "logit") "logistic" else "Phi"),
    count   = if (x$overdispersion) sprintf("y ~ NegBin(mean = exp(eta), Var = mu + %s * mu^2)", f(x$overdispersion))
              else "y ~ Poisson(exp(eta))",
    ordinal = sprintf("y* = eta + %s error;  y = category of y* at cutpoints %s",
                      x$link, paste(f(x$cutpoints), collapse = ", ")))
  cat("Data-generating process (", x$family, ")\n", sep = "")
  cat("  eta = ", paste(eta, collapse = " + "), "\n  ", out, "\n", sep = "")
  cat("  x: ", x$x_dist, ", cor(x, z) = ", f(x$rho_xz),
      if (x$x_error) paste0(", measured with error SD ", f(x$x_error)), "\n", sep = "")
  if (x$moderator) cat("  m ~ Bernoulli(0.5)\n")
  if (x$clusters) cat("  ", x$clusters, " clusters, u[g] ~ N(0, ", f(x$cluster_sd), "^2); ",
                      round(100 * x$x_cluster_share), "% of Var(x) between clusters\n", sep = "")
  invisible(x)
}

#' Simulate one dataset from a data-generating process
#'
#' @param dgp A [sim_dgp()] object.
#' @param n Number of observations.
#' @return A tibble with `y`, `x` (as observed, including any measurement
#'   error), `x_true`, `z`, and `m` and `cluster` when the process has them.
#' @seealso [sim_dgp()], [sim_study()]
#' @export
#' @examples
#' d <- sim_data(sim_dgp(b_z = 0.5, rho_xz = 0.5), n = 500)
#' cor(d$x, d$z)
sim_data <- function(dgp, n) {
  if (!inherits(dgp, "vrm_dgp")) stop("`dgp` must come from sim_dgp().", call. = FALSE)
  if (!is.numeric(n) || length(n) != 1L || n < 10 || n != round(n))
    stop("`n` must be a whole number of at least 10.", call. = FALSE)
  G <- dgp$clusters
  if (G && n < 2 * G) stop("`n` must be at least twice the number of clusters.", call. = FALSE)

  g <- if (G) sort(rep_len(seq_len(G), n))
  s <- dgp$x_cluster_share
  e <- sqrt(1 - s) * stats::rnorm(n) + if (G) sqrt(s) * stats::rnorm(G)[g] else 0
  z <- stats::rnorm(n)
  xs <- dgp$rho_xz * z + sqrt(1 - dgp$rho_xz^2) * e
  x <- switch(dgp$x_dist, normal = xs, binary = as.integer(xs > 0), uniform = stats::pnorm(xs))

  eta <- dgp$intercept * (dgp$family != "ordinal") + dgp$b_x * x + dgp$b_z * z
  if (dgp$moderator) {
    m <- stats::rbinom(n, 1, 0.5)
    eta <- eta + dgp$b_m * m + dgp$b_xm * x * m
  }
  if (G && dgp$cluster_sd > 0) eta <- eta + stats::rnorm(G, 0, dgp$cluster_sd)[g]

  inv <- if (dgp$link == "logit") stats::plogis else stats::pnorm
  y <- switch(dgp$family,
    linear  = eta + stats::rnorm(n, 0, dgp$sigma * exp(dgp$hetero * xs)),
    binary  = stats::rbinom(n, 1, inv(eta)),
    count   = {
      a <- dgp$overdispersion
      mu <- exp(eta) * if (a > 0) stats::rgamma(n, shape = 1 / a, rate = 1 / a) else 1
      stats::rpois(n, mu)
    },
    ordinal = {
      ystar <- eta + if (dgp$link == "logit") stats::rlogis(n) else stats::rnorm(n)
      k <- length(dgp$cutpoints) + 1L
      factor(findInterval(ystar, dgp$cutpoints) + 1L, levels = seq_len(k), ordered = TRUE)
    })

  # tibble() evaluates columns in order, so `x_true` must not refer to `x`.
  x_lat <- x
  out <- tibble::tibble(y = y, x = x_lat + stats::rnorm(n, 0, dgp$x_error), x_true = x_lat, z = z)
  if (dgp$moderator) out$m <- m
  if (G) out$cluster <- g
  out
}

#' Run a Monte Carlo simulation study of frequentist estimators
#'
#' Repeatedly simulates data from `dgp`, fits each model specification by
#' maximum likelihood, and records each coefficient's estimate, standard
#' error, interval and test under each type of standard error. Summarise with
#' [sim_summary()] and plot with [plot_sim()]. The design follows the ADEMP
#' framework of Morris, White & Crowther (2019).
#'
#' **Specifications.** `"full"` fits `y ~ x + z` (plus `m + x:m` when the
#' process has a moderator); `"omit_z"` drops the confounder. Or pass a named
#' list of formulas using `y`, `x`, `z`, `m` and `x_true`.
#'
#' **Standard errors.** `"model"` is the usual model-based SE; `"robust"` is
#' the heteroskedasticity-consistent sandwich (HC1); `"cluster"` is the
#' cluster-robust sandwich by `cluster` (Cameron & Miller 2015). Robust and
#' cluster SEs need the \pkg{sandwich} package. Intervals use the t
#' distribution with residual df for linear models, G - 1 df for cluster SEs,
#' and the normal distribution otherwise.
#'
#' **Truth.** The target is the coefficient in the data-generating process.
#' For logit and probit models that omit a predictor, the estimate targets a
#' different (marginal) quantity even when the omitted predictor is
#' independent of `x`, so "bias" there reflects non-collapsibility as well as
#' confounding.
#'
#' @param dgp A [sim_dgp()] object.
#' @param n One or more sample sizes.
#' @param reps Replications per sample size.
#' @param specs `"full"`, `"omit_z"`, both, or a named list of formulas.
#' @param se Any of `"model"`, `"robust"`, `"cluster"`.
#' @param level Interval level; tests use `alpha = 1 - level`.
#' @param seed Optional seed. The global random-number state is restored
#'   afterwards.
#' @param progress Optional function called as `progress(done, total)` after
#'   each replication.
#' @return A tibble with one row per sample size, replication, specification,
#'   SE type and term: `n`, `rep`, `spec`, `se_type`, `term`, `truth`,
#'   `estimate`, `se`, `lower`, `upper`, `p`, `covered` and `reject`. Failed
#'   fits have `NA` estimates. Settings are in `attr(x, "vrm_settings")`.
#' @references
#' Cameron, A. C., & Miller, D. L. (2015). A practitioner's guide to
#' cluster-robust inference. *Journal of Human Resources*, 50(2), 317-372.
#'
#' Morris, T. P., White, I. R., & Crowther, M. J. (2019). Using simulation
#' studies to evaluate statistical methods. *Statistics in Medicine*, 38(11),
#' 2074-2102. \doi{10.1002/sim.8086}
#' @seealso [sim_summary()], [plot_sim()], [run_simulator()]
#' @export
#' @examples
#' dgp <- sim_dgp(b_z = 0.5, rho_xz = 0.5)
#' st <- sim_study(dgp, n = 200, reps = 50, specs = c("full", "omit_z"), seed = 1)
#' sim_summary(st)
sim_study <- function(dgp, n = 200, reps = 500, specs = "full", se = "model",
                      level = 0.95, seed = NULL, progress = NULL) {
  if (!inherits(dgp, "vrm_dgp")) stop("`dgp` must come from sim_dgp().", call. = FALSE)
  se <- unique(match.arg(se, c("model", "robust", "cluster"), several.ok = TRUE))
  if (!is.numeric(reps) || length(reps) != 1L || reps < 2) stop("`reps` must be at least 2.", call. = FALSE)
  if (!is.numeric(level) || level <= 0 || level >= 1) stop("`level` must be in (0, 1).", call. = FALSE)
  if ("cluster" %in% se && !dgp$clusters)
    stop("Cluster standard errors need a process with clusters (sim_dgp(clusters = ...)).", call. = FALSE)
  if (any(se != "model") && !requireNamespace("sandwich", quietly = TRUE))
    stop("Robust and cluster standard errors need the 'sandwich' package.", call. = FALSE)
  forms <- .sim_specs(specs, dgp)
  n <- sort(unique(n))
  truth <- c(x = dgp$b_x, z = dgp$b_z, m = dgp$b_m, `x:m` = dgp$b_xm, x_true = dgp$b_x)

  if (!is.null(seed)) {
    if (exists(".Random.seed", globalenv(), inherits = FALSE)) {
      old <- get(".Random.seed", globalenv(), inherits = FALSE)
      on.exit(assign(".Random.seed", old, globalenv()), add = TRUE)
    }
    set.seed(seed)
  }

  total <- length(n) * reps
  done <- 0L
  rows <- vector("list", total)
  for (nn in n) for (r in seq_len(reps)) {
    d <- sim_data(dgp, nn)
    done <- done + 1L
    rows[[done]] <- purrr::map_dfr(names(forms), function(sp) {
      res <- .sim_fit_one(forms[[sp]], d, dgp, se, level, truth)
      if (nrow(res)) res <- tibble::add_column(res, n = nn, rep = r, spec = sp, .before = 1)
      res
    })
    if (is.function(progress)) progress(done, total)
  }
  out <- dplyr::bind_rows(rows)
  out$spec <- factor(out$spec, levels = names(forms))
  out$se_type <- factor(out$se_type, levels = se)
  attr(out, "vrm_settings") <- list(dgp = dgp, n = n, reps = reps, specs = forms, se = se,
                                level = level, seed = seed)
  class(out) <- c("vrm_sim", class(out))
  out
}

.sim_specs <- function(specs, dgp) {
  if (is.list(specs)) {
    if (is.null(names(specs)) || any(names(specs) == ""))
      stop("A list of `specs` must be named.", call. = FALSE)
    return(lapply(specs, stats::as.formula))
  }
  specs <- unique(match.arg(specs, c("full", "omit_z"), several.ok = TRUE))
  mod <- if (dgp$moderator) " + m + x:m" else ""
  all <- list(full = paste0("y ~ x + z", mod), omit_z = paste0("y ~ x", mod))
  lapply(all[specs], stats::as.formula)
}

.sim_fit_one <- function(formula, d, dgp, se, level, truth) {
  fam <- dgp$family
  fit <- tryCatch(suppressWarnings(.fit_ml(formula, d, fam, dgp$link, NULL)),
                  error = function(e) NULL)
  terms <- intersect(attr(stats::terms(formula), "term.labels"), names(truth))
  empty <- tibble::tibble(se_type = rep(se, each = length(terms)),
                          term = rep(terms, length(se)), truth = unname(truth[term]))
  na_cols <- c("estimate", "se", "lower", "upper", "p")
  if (is.null(fit) || (inherits(fit, "polr") && fit$convergence != 0) ||
      (inherits(fit, "glm") && !fit$converged)) {
    empty[na_cols] <- NA_real_
    empty$covered <- NA
    empty$reject <- NA
    return(empty)
  }
  b <- stats::coef(fit)[terms]
  a <- (1 - level) / 2
  purrr::map_dfr(se, function(type) {
    V <- switch(type,
      model   = stats::vcov(fit),
      robust  = sandwich::vcovCL(fit, cluster = seq_len(nrow(d)), type = "HC1"),
      cluster = sandwich::vcovCL(fit, cluster = d$cluster, type = "HC1"))
    s <- suppressWarnings(sqrt(diag(V)))[terms]
    if (any(!is.finite(s)) || any(!is.finite(b))) s[] <- NA_real_
    df <- if (type == "cluster") dgp$clusters - 1L
          else if (fam == "linear") stats::df.residual(fit) else Inf
    crit <- stats::qt(1 - a, df)
    tibble::tibble(se_type = type, term = terms, truth = unname(truth[terms]),
                   estimate = unname(b), se = unname(s),
                   lower = unname(b - crit * s), upper = unname(b + crit * s),
                   p = unname(2 * stats::pt(-abs(b / s), df))) |>
      dplyr::mutate(estimate = dplyr::if_else(is.na(.data$se), NA_real_, .data$estimate)) |>
      dplyr::mutate(covered = .data$lower <= .data$truth & .data$upper >= .data$truth,
                    reject = .data$p < 2 * a)
  })
}

#' Performance measures for a simulation study
#'
#' Summarises [sim_study()] output with the performance measures of Morris,
#' White & Crowther (2019), each with its Monte Carlo standard error (MCSE):
#' how much the measure itself would vary if the study were rerun.
#'
#' @param x Output of [sim_study()].
#' @param by Grouping columns. Default: `n`, `spec`, `se_type`, `term`.
#' @return A tibble with `reps` (successful fits), `failed`, `truth`,
#'   `mean_estimate`, `bias`, `bias_mcse`, `emp_se` (SD of the estimates),
#'   `emp_se_mcse`, `mean_se` (average reported SE), `se_ratio`
#'   (`mean_se / emp_se`; below 1 means reported SEs are too small), `rmse`,
#'   `coverage`, `coverage_mcse`, `reject_rate` and `reject_mcse`. When
#'   `truth` is 0, `reject_rate` is the false-positive (type I error) rate;
#'   otherwise it is power.
#' @references Morris, T. P., White, I. R., & Crowther, M. J. (2019). Using
#'   simulation studies to evaluate statistical methods. *Statistics in
#'   Medicine*, 38(11), 2074-2102. \doi{10.1002/sim.8086}
#' @seealso [sim_study()], [plot_sim()]
#' @export
#' @examples
#' st <- sim_study(sim_dgp(), n = 100, reps = 50, seed = 1)
#' sim_summary(st)
sim_summary <- function(x, by = c("n", "spec", "se_type", "term")) {
  .check_cols(x, by)
  x |>
    dplyr::group_by(dplyr::across(dplyr::all_of(by))) |>
    dplyr::summarise(
      reps = sum(!is.na(.data$estimate)),
      failed = sum(is.na(.data$estimate)),
      truth = dplyr::first(.data$truth),
      mean_estimate = mean(.data$estimate, na.rm = TRUE),
      emp_se = stats::sd(.data$estimate, na.rm = TRUE),
      mean_se = mean(.data$se, na.rm = TRUE),
      rmse = sqrt(mean((.data$estimate - .data$truth)^2, na.rm = TRUE)),
      coverage = mean(.data$covered, na.rm = TRUE),
      reject_rate = mean(.data$reject, na.rm = TRUE),
      .groups = "drop") |>
    dplyr::mutate(
      bias = .data$mean_estimate - .data$truth,
      bias_mcse = .data$emp_se / sqrt(.data$reps),
      emp_se_mcse = .data$emp_se / sqrt(2 * (.data$reps - 1)),
      se_ratio = .data$mean_se / .data$emp_se,
      coverage_mcse = sqrt(.data$coverage * (1 - .data$coverage) / .data$reps),
      reject_mcse = sqrt(.data$reject_rate * (1 - .data$reject_rate) / .data$reps)) |>
    dplyr::relocate("bias", "bias_mcse", .after = "mean_estimate") |>
    dplyr::relocate("emp_se_mcse", .after = "emp_se") |>
    dplyr::relocate("se_ratio", .after = "mean_se") |>
    dplyr::relocate("coverage_mcse", .after = "coverage") |>
    dplyr::relocate("reject_mcse", .after = "reject_rate")
}
