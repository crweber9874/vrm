#' Diagnostic checks and plots for a fit_model() result
#'
#' Computes the standard checks for the engine and family and draws the
#' matching plots. Each check reports its value, the rule of thumb it is
#' compared against, and a source for that rule. A flag is a prompt to look
#' closer, not a verdict. The plots carry the real information, and you need
#' to decide (and write down) whether a problem matters for your question.
#'
#' Checks for `engine = "ml"`: convergence, maximum Cook's distance
#' (\eqn{> 4/n}), maximum variance inflation factor (\eqn{> 10}), complete
#' separation (binary), and overdispersion (count). Plots: residuals vs.
#' fitted, a normal QQ plot (linear), binned residuals (binary), Cook's
#' distance, simulated vs. observed outcome distributions, and predicted vs.
#' observed category shares within levels (or quintiles) of the focal
#' predictor (ordinal and nominal). Overall shares are not compared because
#' fitted cutpoints reproduce them by construction.
#'
#' Checks for `engine = "bayes"`: maximum R-hat (\eqn{> 1.01}), minimum bulk
#' and tail ESS (\eqn{< 400}), and divergent transitions (\eqn{> 0}). Plots: a
#' posterior predictive check and trace plots of the regression coefficients.
#'
#' @param fit A model from [fit_model()].
#'
#' @return An object of class `vrm_diagnosis`: `checks` (a tibble), `plots` (a
#'   named list of ggplots) and `sample` (`n_obs`, `n_miss`). Use `print()` and
#'   `plot()`.
#' @references
#' Bollen, K. A., & Jackman, R. W. (1990). Regression diagnostics. In Fox & Long
#'   (Eds.), *Modern Methods of Data Analysis*. Sage.
#'
#' Fox, J. (2016). *Applied Regression Analysis and Generalized Linear Models*
#'   (3rd ed.). Sage.
#'
#' Gelman, A., & Hill, J. (2007). *Data Analysis Using Regression and
#'   Multilevel/Hierarchical Models*, sec. 5.6. Cambridge.
#'
#' Vehtari, A., Gelman, A., Simpson, D., Carpenter, B., & Bürkner, P.-C.
#'   (2021). Rank-normalization, folding, and localization: An improved R-hat.
#'   *Bayesian Analysis*, 16(2), 667-718.
#'
#' Betancourt, M. (2017). A conceptual introduction to Hamiltonian Monte
#'   Carlo. arXiv:1701.02434.
#' @seealso [fit_model()], [sensitivity_ovb()], [spec_curve()]
#' @export
#' @examples
#' d <- diagnose_model(fit_model(mtcars, "mpg", treatment = "wt", quiet = TRUE))
#' d
#' plot(d)
diagnose_model <- function(fit) {
  info <- .vrm_info(fit)
  res <- if (.vrm_engine(info$engine) == "bayes") .diagnose_brms(fit, info) else .diagnose_lm(fit, info)
  structure(c(res, list(sample = info$sample)), class = "vrm_diagnosis")
}

.check_row <- function(check, value, rule, flag, source) {
  tibble::tibble(check = check, value = signif(value, 3), rule = rule,
                 flag = flag, source = source)
}

.diagnose_lm <- function(fit, info) {
  n <- info$sample$n_obs
  d <- info$data
  checks <- list()
  plots <- list()

  converged <- switch(class(fit)[1],
    polr = fit$convergence == 0, multinom = fit$convergence == 0,
    glm = fit$converged, TRUE)
  checks$conv <- .check_row("Converged", as.numeric(converged), "must be 1",
                            !converged, "optimizer report")

  X <- stats::model.matrix(stats::delete.response(stats::terms(fit)),
                           stats::model.frame(stats::delete.response(stats::terms(fit)), d,
                                              xlev = fit$xlevels))
  X <- X[, colnames(X) != "(Intercept)", drop = FALSE]
  if (ncol(X) > 1L) {
    vif <- tryCatch(max(diag(solve(stats::cor(X)))), error = function(e) Inf)
    rule <- if (any(grepl(":", colnames(X)))) "> 10 (inflated by interactions by construction)" else "> 10"
    checks$vif <- .check_row("Max VIF", vif, rule, vif > 10, "Fox (2016), ch. 13")
  }

  if (inherits(fit, "lm")) {
    cd <- stats::cooks.distance(fit)
    checks$cook <- .check_row("Max Cook's distance", max(cd, na.rm = TRUE),
                              paste0("> 4/n = ", signif(4 / n, 2)),
                              any(cd > 4 / n, na.rm = TRUE), "Bollen & Jackman (1990)")
    plots$cooks <- ggplot2::ggplot(tibble::tibble(i = seq_along(cd), cd = cd),
                                   ggplot2::aes(.data$i, .data$cd)) +
      ggplot2::geom_segment(ggplot2::aes(xend = .data$i, yend = 0), alpha = 0.6) +
      ggplot2::geom_hline(yintercept = 4 / n, linetype = "dashed") +
      ggplot2::labs(x = "Observation", y = "Cook's distance", title = "Influence") +
      theme_vrm()
  }

  fam <- info$family
  if (fam %in% c("linear", "count")) {
    r <- tibble::tibble(fitted = stats::fitted(fit),
                        resid = stats::residuals(fit, type = if (fam == "count") "pearson" else "response"))
    plots$resid <- ggplot2::ggplot(r, ggplot2::aes(.data$fitted, .data$resid)) +
      ggplot2::geom_point(alpha = 0.4) +
      ggplot2::geom_hline(yintercept = 0, linetype = "dashed") +
      ggplot2::geom_smooth(method = "loess", formula = y ~ x, se = FALSE) +
      ggplot2::labs(x = "Fitted", y = "Residual", title = "Residuals vs. fitted") +
      theme_vrm()
    sims <- stats::simulate(fit, nsim = 50)
    sim_long <- tidyr::pivot_longer(sims, dplyr::everything(), names_to = "sim", values_to = "y")
    plots$sim <- ggplot2::ggplot() +
      ggplot2::geom_density(data = sim_long, ggplot2::aes(.data$y, group = .data$sim),
                            colour = "grey70", linewidth = 0.3) +
      ggplot2::geom_density(data = tibble::tibble(y = d[[all.vars(info$formula)[1]]]),
                            ggplot2::aes(.data$y), linewidth = 1) +
      ggplot2::labs(x = "Outcome", y = "Density",
                    title = "Observed (black) vs. simulated from model (grey)") +
      theme_vrm()
  }
  if (fam == "linear") {
    plots$qq <- ggplot2::ggplot(tibble::tibble(s = stats::rstandard(fit)), ggplot2::aes(sample = .data$s)) +
      ggplot2::stat_qq(alpha = 0.4) + ggplot2::stat_qq_line() +
      ggplot2::labs(x = "Theoretical", y = "Standardized residual", title = "Normal QQ") +
      theme_vrm()
  }
  if (fam == "count") {
    disp <- sum(stats::residuals(fit, type = "pearson")^2) / stats::df.residual(fit)
    checks$disp <- .check_row("Pearson dispersion", disp, "> 1.5", disp > 1.5,
                              "Gelman & Hill (2007), sec. 6.2")
  }
  if (fam == "binary") {
    p <- stats::fitted(fit)
    sep <- any(p < 1e-8 | p > 1 - 1e-8)
    checks$sep <- .check_row("Fitted probabilities at 0 or 1", sum(p < 1e-8 | p > 1 - 1e-8),
                             "> 0 suggests separation", sep, "Gelman & Hill (2007), sec. 5.8")
    y <- d[[all.vars(info$formula)[1]]]
    nb <- max(5L, floor(sqrt(length(p))))
    bins <- tibble::tibble(p = p, r = y - p, bin = dplyr::ntile(p, nb)) |>
      dplyr::summarise(p = mean(.data$p), r = mean(.data$r), n = dplyr::n(), .by = "bin") |>
      dplyr::mutate(se = 2 * sqrt(.data$p * (1 - .data$p) / .data$n))
    plots$binned <- ggplot2::ggplot(bins, ggplot2::aes(.data$p, .data$r)) +
      ggplot2::geom_line(ggplot2::aes(y = .data$se), linetype = "dashed", colour = "grey50") +
      ggplot2::geom_line(ggplot2::aes(y = -.data$se), linetype = "dashed", colour = "grey50") +
      ggplot2::geom_hline(yintercept = 0) +
      ggplot2::geom_point() +
      ggplot2::labs(x = "Mean fitted probability", y = "Mean residual",
                    title = "Binned residuals",
                    subtitle = "About 95% of points should fall inside the dashed band") +
      theme_vrm()
  }
  if (fam %in% c("ordinal", "nominal")) {
    # Overall shares are reproduced by construction (the cutpoints/intercepts
    # are fitted), so compare shares within groups of the focal predictor.
    y <- d[[all.vars(info$formula)[1]]]
    probs <- stats::predict(fit, type = "probs")
    focal <- (info$treatment %||% all.vars(info$formula)[2])[1]
    x <- d[[focal]]
    grp <- if (is.numeric(x) && length(unique(x)) > 7)
      factor(dplyr::ntile(x, 5), labels = paste0("Q", 1:5)) else factor(x)
    cats <- colnames(probs)
    shares <- dplyr::bind_rows(lapply(levels(grp), function(g) {
      i <- grp == g
      tibble::tibble(group = g, category = factor(cats, levels = cats),
                     predicted = unname(colMeans(probs[i, , drop = FALSE])),
                     observed = as.vector(prop.table(table(factor(y[i], levels = cats)))))
    })) |>
      dplyr::mutate(group = factor(.data$group, levels = levels(grp))) |>
      tidyr::pivot_longer(c("predicted", "observed"), names_to = "source", values_to = "share")
    plots$shares <- ggplot2::ggplot(shares, ggplot2::aes(.data$category, .data$share, fill = .data$source)) +
      ggplot2::geom_col(position = "dodge") +
      ggplot2::facet_wrap(ggplot2::vars(.data$group), labeller = ggplot2::as_labeller(function(v) paste(focal, "=", v))) +
      ggplot2::scale_fill_manual(values = c(observed = "grey30", predicted = "grey70")) +
      ggplot2::labs(x = NULL, y = "Share", fill = NULL,
                    title = paste("Observed vs. predicted category shares, by", focal)) +
      theme_vrm()
  }

  list(checks = dplyr::bind_rows(checks), plots = plots)
}

.diagnose_brms <- function(fit, info) {
  s <- posterior::summarise_draws(posterior::as_draws_df(fit), "rhat", "ess_bulk", "ess_tail")
  s <- s[grepl("^(b_|Intercept|sigma|sd_|cor_|disc|shape|phi)", s$variable), ]
  np <- brms::nuts_params(fit)
  div <- sum(np$Value[np$Parameter == "divergent__"])
  src <- "Vehtari et al. (2021)"
  checks <- dplyr::bind_rows(
    .check_row("Max R-hat", max(s$rhat, na.rm = TRUE), "> 1.01",
               max(s$rhat, na.rm = TRUE) > 1.01, src),
    .check_row("Min bulk ESS", min(s$ess_bulk, na.rm = TRUE), "< 400",
               min(s$ess_bulk, na.rm = TRUE) < 400, src),
    .check_row("Min tail ESS", min(s$ess_tail, na.rm = TRUE), "< 400",
               min(s$ess_tail, na.rm = TRUE) < 400, src),
    .check_row("Divergent transitions", div, "> 0", div > 0, "Betancourt (2017)")
  )
  ppc_type <- if (info$family %in% c("ordinal", "nominal", "binary")) "bars" else "dens_overlay"
  plots <- list(
    ppc   = brms::pp_check(fit, type = ppc_type, ndraws = 50) +
      ggplot2::labs(title = "Posterior predictive check"),
    trace = brms::mcmc_plot(fit, type = "trace", variable = "^b_", regex = TRUE)
  )
  list(checks = checks, plots = plots)
}

#' @export
print.vrm_diagnosis <- function(x, ...) {
  cat("n_obs =", x$sample$n_obs, " n_miss =", x$sample$n_miss, "\n\n")
  print(as.data.frame(x$checks), row.names = FALSE, right = FALSE)
  cat("\nFlags are rules of thumb, not verdicts. Look at plot(x), decide whether",
      "\neach issue matters for your question, and write down why.\n")
  invisible(x)
}

#' @export
plot.vrm_diagnosis <- function(x, ...) {
  if (!length(x$plots)) {
    message("No plots for this model.")
    return(invisible(x))
  }
  if (requireNamespace("patchwork", quietly = TRUE))
    return(patchwork::wrap_plots(x$plots))
  for (p in x$plots) print(p)
  invisible(x)
}
