#' Plot autoregressive and cross-lagged paths from a panel SEM
#'
#' One row per path (`predictor -> outcome`), with autoregressive (stability)
#' and cross-lagged paths in separate panels. With unconstrained paths, each
#' wave gets its own color, so you can see whether effects are stable over
#' time; if they look stable, `constrain = "lagged"` in [fit_panel_sem()] is
#' a defensible simplification (test it with a likelihood-ratio test).
#'
#' In an RI-CLPM these are within-person effects: how a unit's deviation from
#' its own mean predicts its deviation at the next wave (Hamaker, Kuiper &
#' Grasman 2015).
#'
#' @param x A model from [fit_panel_sem()] or the output of
#'   [panel_sem_effects()].
#' @param level Interval width, used when `x` is a model. Default `0.95`.
#' @return A ggplot.
#' @references Hamaker, E. L., Kuiper, R. M., & Grasman, R. P. P. P. (2015).
#'   A critique of the cross-lagged panel model. *Psychological Methods*,
#'   20(1), 102-116.
#' @seealso [fit_panel_sem()], [panel_sem_effects()], [plot_trajectories()]
#' @export
plot_panel_sem <- function(x, level = 0.95) {
  eff <- if (inherits(x, "lavaan")) panel_sem_effects(x, level) else x
  .check_cols(eff, c("outcome", "predictor", "wave", "effect", "estimate", "lower", "upper"))
  eff$term <- paste(eff$predictor, "→", eff$outcome)
  by_wave <- any(!is.na(eff$wave))
  if (by_wave) eff$wave <- factor(eff$wave, levels = unique(eff$wave))
  p <- gg_coef(eff, color = if (by_wave) "wave" else NULL, facet = "effect",
               xlab = "Lagged effect (unstandardized)")
  cap <- if ("n_obs" %in% names(eff)) paste0("n_obs = ", eff$n_obs[1], ", n_miss = ", eff$n_miss[1])
  p + ggplot2::labs(colour = if (by_wave) "Outcome wave" else NULL, caption = cap)
}
