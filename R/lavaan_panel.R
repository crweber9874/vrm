#' @title panel_sem_model
#' @description Write \pkg{lavaan} syntax for a cross-lagged panel model on
#'   wide data. \code{type = "riclpm"} gives the random-intercept cross-lagged
#'   panel model (Hamaker, Kuiper & Grasman 2015; syntax follows Mulder &
#'   Hamaker 2021): each observed score is split into a stable, person-level
#'   random intercept and a wave-specific within-person deviation, and the
#'   autoregressive and cross-lagged paths are estimated among the deviations.
#'   \code{type = "clpm"} drops the random intercepts, giving the traditional
#'   CLPM, which mixes between- and within-person variance in its lagged paths.
#'
#'   Lagged paths are labelled \code{b_<outcome>_<predictor>} (for example,
#'   \code{b_y_x} is x at t-1 predicting y at t), with suffix \code{_t<wave>}
#'   unless they are constrained equal across waves.
#'
#' @param vars Character vector of variable stems, of length one or more.
#' @param waves Wave suffixes, in temporal order. These are also used as
#'   lag order, so unequal spacing between waves is not modelled.
#' @param type \code{"riclpm"} (default) or \code{"clpm"}.
#' @param constrain \code{"none"} (default) estimates wave-specific lagged
#'   paths. \code{"lagged"} holds them equal across waves.
#' @param sep Separator between stem and wave in column names. Default
#'   \code{"_"}.
#'
#' @return A length-one character string of lavaan model syntax.
#' @references Hamaker, E. L., Kuiper, R. M., & Grasman, R. P. P. P. (2015).
#'   A critique of the cross-lagged panel model. *Psychological Methods*,
#'   20(1), 102-116.
#'
#'   Mulder, J. D., & Hamaker, E. L. (2021). Three extensions of the random
#'   intercept cross-lagged panel model. *Structural Equation Modeling*,
#'   28(4), 638-648.
#' @seealso [fit_panel_sem()], [panel_sem_effects()]
#' @examples
#' cat(panel_sem_model(c("x", "y"), waves = 1:3))
#' @export
panel_sem_model <- function(vars, waves, type = c("riclpm", "clpm"),
                            constrain = c("none", "lagged"), sep = "_") {
  type <- match.arg(type)
  constrain <- match.arg(constrain)
  if (!is.character(vars) || !length(vars) || anyDuplicated(vars))
    stop("`vars` must be a character vector of unique variable stems.", call. = FALSE)
  min_waves <- if (type == "riclpm") 3L else 2L
  if (length(waves) < min_waves || anyDuplicated(waves))
    stop("`type = \"", type, "\"` needs at least ", min_waves,
         " unique waves.", call. = FALSE)

  nt  <- length(waves)
  obs <- function(v, t) paste0(v, sep, waves[t])
  w   <- function(v, t) paste0("w_", v, "_", t)
  pairs <- if (length(vars) > 1L) utils::combn(vars, 2L, simplify = FALSE) else list()
  cov_lines <- function(f) vapply(pairs, function(p) paste(f(p[1]), "~~", f(p[2])), "")

  ri <- if (type == "riclpm") c(
    vapply(vars, function(v)
      paste0("RI_", v, " =~ ", paste0("1*", obs(v, seq_len(nt)), collapse = " + ")), ""),
    paste0("RI_", vars, " ~~ RI_", vars),
    cov_lines(function(v) paste0("RI_", v))
  )

  within <- unlist(lapply(vars, function(v) c(
    paste0(w(v, seq_len(nt)), " =~ 1*", obs(v, seq_len(nt))),
    paste0(obs(v, seq_len(nt)), " ~~ 0*", obs(v, seq_len(nt))),
    paste0(w(v, seq_len(nt)), " ~~ ", w(v, seq_len(nt)))
  )))

  lagged <- unlist(lapply(2:nt, function(t) vapply(vars, function(v) {
    lab <- paste0("b_", v, "_", vars, if (constrain == "none") paste0("_t", waves[t]))
    paste0(w(v, t), " ~ ", paste0(lab, "*", w(vars, t - 1L), collapse = " + "))
  }, "")))

  covs <- unlist(lapply(seq_len(nt), function(t) cov_lines(function(v) w(v, t))))

  paste(c(ri, within, lagged, covs), collapse = "\n")
}

#' @title fit_panel_sem
#' @description Build (via [panel_sem_model()]) and fit a RI-CLPM or CLPM with
#'   \code{lavaan::lavaan()}, then screen the solution with [check_heywood()].
#'   Missing data are handled by FIML by default. The sample counts are stored
#'   on the fit.
#'
#' @param data Wide data frame with columns \code{"<var><sep><wave>"}.
#' @param vars,waves,type,constrain,sep As in [panel_sem_model()].
#' @param missing lavaan missing-data handling. Default \code{"fiml"}.
#' @param estimator lavaan estimator. Default \code{"MLR"}.
#' @param warn_heywood Emit a warning when a Heywood case is detected? Default
#'   \code{TRUE}.
#' @param ... Additional arguments passed to \code{lavaan::lavaan}.
#'
#' @return The fitted \code{lavaan} object, with attributes \code{"heywood"}
#'   (from [check_heywood()]) and \code{"sample"}, a one-row tibble with
#'   \code{n_obs} (rows used), \code{n_miss} (rows that have at least one
#'   missing modelled value) and \code{n_complete}.
#' @seealso [panel_sem_model()], [panel_sem_effects()]
#' @export
fit_panel_sem <- function(data, vars, waves, type = c("riclpm", "clpm"),
                          constrain = c("none", "lagged"), sep = "_",
                          missing = "fiml", estimator = "MLR",
                          warn_heywood = TRUE, ...) {
  if (!requireNamespace("lavaan", quietly = TRUE))
    stop("Package 'lavaan' is required to fit panel SEMs.", call. = FALSE)
  type <- match.arg(type)
  constrain <- match.arg(constrain)
  model <- panel_sem_model(vars, waves, type, constrain, sep)

  cols <- as.vector(outer(vars, waves, paste, sep = sep))
  absent <- setdiff(cols, names(data))
  if (length(absent))
    stop("Column(s) not found in `data`: ", paste(absent, collapse = ", "),
         "\nExpected names of the form <var>", sep, "<wave>.", call. = FALSE)

  fit <- tryCatch(
    lavaan::lavaan(model, data = data, meanstructure = TRUE,
                   int.ov.free = TRUE, missing = missing,
                   estimator = estimator, ...),
    error = function(e) stop("lavaan could not fit the model: ",
                             conditionMessage(e), call. = FALSE)
  )

  any_na <- !stats::complete.cases(data[cols])
  attr(fit, "sample") <- tibble::tibble(
    n_obs      = as.integer(lavaan::lavInspect(fit, "nobs")),
    n_miss     = sum(any_na),
    n_complete = sum(!any_na)
  )
  attr(fit, "panel") <- list(vars = vars, waves = waves, type = type,
                             constrain = constrain)
  attr(fit, "heywood") <- check_heywood(fit, warn = warn_heywood)
  fit
}

#' @title panel_sem_effects
#' @description Tidy the autoregressive and cross-lagged paths from a
#'   [fit_panel_sem()] fit, with unstandardized and standardized estimates.
#'
#' @param fit A fitted object from [fit_panel_sem()].
#' @param level Confidence level. Default \code{0.95}.
#'
#' @return A tibble with one row per lagged path: \code{outcome},
#'   \code{predictor}, \code{wave} (the outcome wave, \code{NA} when paths
#'   are constrained), \code{effect} (\code{"autoregressive"} or
#'   \code{"cross-lagged"}), \code{estimate}, \code{se}, \code{lower},
#'   \code{upper}, \code{p}, \code{std}, \code{n_obs} and \code{n_miss}.
#'   Constrained paths have one row each, and \code{std} is then the mean
#'   across waves, because standardized values still differ by wave.
#' @seealso [fit_panel_sem()]
#' @export
panel_sem_effects <- function(fit, level = 0.95) {
  if (!inherits(fit, "lavaan"))
    stop("`fit` must be a fitted lavaan object.", call. = FALSE)
  pe <- lavaan::parameterEstimates(fit, level = level, standardized = TRUE)
  pe <- pe[pe$op == "~" & grepl("^b_", pe$label), , drop = FALSE]
  smp <- attr(fit, "sample")
  design <- attr(fit, "panel")
  if (is.null(design))
    stop("`fit` must come from fit_panel_sem().", call. = FALSE)

  tibble::as_tibble(pe) |>
    dplyr::group_by(.data$label) |>
    dplyr::summarise(
      estimate = dplyr::first(.data$est), se = dplyr::first(.data$se),
      lower = dplyr::first(.data$ci.lower), upper = dplyr::first(.data$ci.upper),
      p = dplyr::first(.data$pvalue), std = mean(.data$std.all),
      outcome_lv = dplyr::first(.data$lhs), predictor_lv = dplyr::first(.data$rhs),
      .groups = "drop"
    ) |>
    dplyr::mutate(
      wave = if (design$constrain == "none")
        as.character(design$waves)[as.integer(sub("^.*_", "", .data$outcome_lv))]
        else NA_character_,
      outcome   = sub("^w_(.*)_[0-9]+$", "\\1", .data$outcome_lv),
      predictor = sub("^w_(.*)_[0-9]+$", "\\1", .data$predictor_lv),
      effect = dplyr::if_else(.data$outcome == .data$predictor,
                              "autoregressive", "cross-lagged"),
      n_obs  = smp$n_obs,
      n_miss = smp$n_miss
    ) |>
    dplyr::select("outcome", "predictor", "wave", "effect", "estimate", "se",
                  "lower", "upper", "p", "std", "n_obs", "n_miss") |>
    dplyr::arrange(.data$effect, .data$outcome, .data$predictor, .data$wave)
}
