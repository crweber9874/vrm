`%||%` <- function(a, b) if (is.null(a) || !length(a) || identical(a, "")) b else a

# Menu choices -------------------------------------------------------------------
# Numeric menus are selectize inputs that also accept a typed value.
num_menu <- function(id, label, values, selected) {
  selectizeInput(id, label, choices = values, selected = selected,
                 options = list(create = TRUE, createOnBlur = TRUE))
}

coef_values <- c(-2, -1.5, -1, -0.8, -0.5, -0.3, -0.2, -0.1, 0, 0.1, 0.2, 0.25, 0.3, 0.5, 0.8, 1, 1.5, 2)

choices <- list(
  family  = c("Linear (continuous)" = "linear", "Binary" = "binary",
              "Ordinal" = "ordinal", "Count" = "count"),
  link    = c("Logit" = "logit", "Probit" = "probit"),
  x_dist  = c("Normal" = "normal", "Binary (treatment / control)" = "binary", "Uniform (0-1)" = "uniform"),
  moderator = c("None" = "no", "Binary moderator m (x interacts with m)" = "yes"),
  cutpoints = c("3 categories: -0.5, 0.5" = "-0.5, 0.5",
                "4 categories: -1, 0, 1" = "-1, 0, 1",
                "5 categories: -1.5, -0.5, 0.5, 1.5" = "-1.5, -0.5, 0.5, 1.5",
                "7 categories: -2, -1.2, -0.4, 0.4, 1.2, 2" = "-2, -1.2, -0.4, 0.4, 1.2, 2",
                "Skewed, 4 categories: 0, 1, 2" = "0, 1, 2"),
  n       = c(30, 50, 100, 200, 400, 800, 1600, 3200, 6400),
  reps    = c(100, 250, 500, 1000, 2000, 5000),
  specs   = c("Full model (y ~ x + z)" = "full", "Omit confounder z (y ~ x)" = "omit_z"),
  se      = c("Model-based" = "model", "Robust (HC1)" = "robust", "Cluster-robust" = "cluster"),
  level   = c("90%" = 0.90, "95%" = 0.95, "99%" = 0.99),
  plot    = c("Sampling distribution" = "distribution", "Confidence intervals (first k)" = "intervals",
              "Performance measure" = "performance", "Power / false-positive rate by n" = "power",
              "p-value histogram" = "pvalues", "Funnel: estimate vs SE" = "funnel"),
  stat    = c("Estimate" = "estimate", "Error (estimate - truth)" = "error",
              "Standardized error (z)" = "z", "Reported SE" = "se", "p-value" = "p"),
  geom    = c("Histogram" = "histogram", "Density" = "density", "Frequency polygon" = "freqpoly",
              "Violin" = "violin", "Box plot" = "boxplot", "Jittered points" = "strip",
              "ECDF" = "ecdf", "Q-Q plot" = "qq"),
  metric  = c("Bias" = "bias", "RMSE" = "rmse", "Coverage" = "coverage",
              "SE ratio (reported / empirical)" = "se_ratio", "Empirical SE" = "emp_se",
              "Mean reported SE" = "mean_se", "Rejection rate" = "reject_rate",
              "Mean estimate" = "mean_estimate"),
  group   = c("None" = "", "Specification" = "spec", "SE type" = "se_type",
              "Sample size" = "n"),
  palette = c("Okabe-Ito (colour-blind safe)" = "okabe_ito", "Viridis" = "viridis",
              "Brewer Set2" = "set2", "Brewer Dark2" = "dark2", "Brewer Paired" = "paired",
              "Greyscale" = "grey"),
  theme   = c("vrm" = "vrm", "Minimal" = "minimal", "Classic" = "classic", "Black & white" = "bw",
              "Light" = "light", "Dark" = "dark"),
  legend  = c("Bottom" = "bottom", "Right" = "right", "Top" = "top", "Left" = "left", "Hidden" = "none"),
  size    = c(9, 10, 11, 12, 13, 14, 16, 18, 20),
  alpha   = c(0.2, 0.3, 0.4, 0.5, 0.6, 0.7, 0.8, 1),
  bins    = c(15, 20, 30, 40, 50, 60, 80, 100),
  n_int   = c(20, 30, 50, 75, 100, 150, 200),
  target  = c("None" = "", "0.80" = 0.8, "0.90" = 0.9, "0.95" = 0.95),
  format  = c("PNG" = "png", "PDF" = "pdf", if (requireNamespace("svglite", quietly = TRUE)) c("SVG" = "svg")),
  dims    = c("Slide 10 x 5.6 in" = "10x5.6", "Report 7 x 4.5 in" = "7x4.5",
              "Square 6 x 6 in" = "6x6", "Poster 14 x 9 in" = "14x9")
)

# Scenarios ----------------------------------------------------------------------
# Notes describe what each scenario changes and where to look; drafted with AI
# assistance (flagged in the app).
dgp_defaults <- list(family = "linear", link = "logit", x_dist = "normal", moderator = "no",
                     intercept = 0, b_x = 0.5, b_z = 0, b_m = 0, b_xm = 0, rho_xz = 0,
                     sigma = 1, hetero = 0, x_error = 0, clusters = 0, cluster_sd = 0,
                     x_cluster_share = 0, overdispersion = 0, cutpoints = "-1, 0, 1")
run_defaults <- list(n = c(100, 400), reps = 500, specs = "full", se = "model", level = 0.95)
plot_defaults <- list(plot = "distribution", term = "x", stat = "estimate", geom = "density",
                      metric = "bias", color = "", facet_row = "", facet_col = "")

preset <- function(label, note, dgp = list(), run = list(), plot = list())
  list(label = label, note = note, dgp = utils::modifyList(dgp_defaults, dgp),
       run = utils::modifyList(run_defaults, run), plot = utils::modifyList(plot_defaults, plot))

presets <- list(
  custom = preset("Custom (keep current settings)", "Set every option yourself."),
  baseline = preset("Baseline: a correctly specified linear model",
    "Nothing is wrong here. Estimates should centre on the truth, and coverage should sit near the nominal level. Use it as the reference for every other scenario.",
    plot = list(color = "n")),
  confounder = preset("Omitted confounder",
    "z raises y and is correlated with x. Compare the full model with the one that omits z: the omitted-z estimates shift away from the truth by about b_z x cor(x, z).",
    dgp = list(b_z = 0.5, rho_xz = 0.5), run = list(n = c(100, 400, 1600), specs = c("full", "omit_z")),
    plot = list(color = "spec", facet_col = "n")),
  clustering = preset("Clustered data: naive vs cluster-robust SEs",
    "Observations share a cluster effect and half of x varies between clusters. Point estimates stay unbiased; compare coverage and the SE ratio across SE types.",
    dgp = list(clusters = 30, cluster_sd = 1, x_cluster_share = 0.5),
    run = list(n = c(300, 1200), se = c("model", "robust", "cluster")),
    plot = list(plot = "performance", metric = "coverage", color = "se_type")),
  hetero = preset("Heteroskedasticity",
    "The error variance grows with x. Model-based SEs are miscalibrated; robust SEs adjust. The standardized error (z) should look standard normal when SEs are right.",
    dgp = list(hetero = 0.75), run = list(n = c(100, 800), se = c("model", "robust")),
    plot = list(stat = "z", geom = "qq", color = "se_type", facet_col = "n")),
  meas_error = preset("Measurement error in x (attenuation)",
    "x is observed with noise. Estimates shrink toward zero by the reliability, Var(x) / (Var(x) + error variance), and more data does not fix it.",
    dgp = list(x_error = 0.75), run = list(n = c(100, 400, 1600)),
    plot = list(color = "n")),
  overdispersion = preset("Overdispersed counts",
    "Counts vary more than a Poisson model allows. Compare model-based and robust SEs with the SE ratio and coverage.",
    dgp = list(family = "count", intercept = 1, b_x = 0.3, overdispersion = 1),
    run = list(n = c(100, 400), se = c("model", "robust")),
    plot = list(plot = "performance", metric = "se_ratio", color = "se_type")),
  noncollapse = preset("Logit: dropping an independent predictor",
    "z is unrelated to x, yet omitting it moves the logit coefficient on x toward zero (non-collapsibility). Average effects on the probability scale are unaffected.",
    dgp = list(family = "binary", b_x = 1, b_z = 2), run = list(n = c(400, 1600), specs = c("full", "omit_z")),
    plot = list(color = "spec", facet_col = "n")),
  null = preset("Null effect: false-positive rate",
    "x has no effect. p-values should be uniform and about alpha of tests should reject at every sample size.",
    dgp = list(b_x = 0), run = list(n = c(50, 200, 800), reps = 1000),
    plot = list(plot = "pvalues", facet_col = "n")),
  interaction = preset("Power for an interaction",
    "A binary moderator changes the slope of x by b_xm. Interactions need far larger samples than main effects; read the sample size where power crosses the target.",
    dgp = list(moderator = "yes", b_m = 0.2, b_xm = 0.25),
    run = list(n = c(100, 200, 400, 800, 1600, 3200), reps = 500),
    plot = list(plot = "power", term = "x:m")),
  treatment = preset("Randomized binary treatment, binary outcome",
    "x is a 0/1 treatment assigned independently of z. A logit with and without the covariate z: compare precision (empirical SE) and the estimate itself.",
    dgp = list(family = "binary", x_dist = "binary", b_x = 0.5, b_z = 1),
    run = list(n = c(200, 800), specs = c("full", "omit_z")),
    plot = list(plot = "performance", metric = "emp_se", color = "spec")),
  ordinal = preset("Ordinal outcome",
    "An ordered logit with four categories. Check bias and the interval plot; with small n, empty categories can make fits fail (counted in the summary).",
    dgp = list(family = "ordinal"), run = list(n = c(100, 400)),
    plot = list(plot = "intervals", facet_col = "n"))
)
preset_choices <- stats::setNames(names(presets), vapply(presets, `[[`, "", "label"))

# Code ---------------------------------------------------------------------------
# A call with only the arguments that differ from the function's defaults.
# `nulls`: arguments to print as `= NULL` (their default is not NULL).
call_code <- function(name, args, fun, first = NULL, nulls = character(0), prefix = "") {
  f <- formals(fun)
  keep <- vapply(names(args), function(nm) {
    v <- args[[nm]]
    if (is.null(v)) return(nm %in% nulls)
    d <- f[[nm]]
    if (is.symbol(d)) return(TRUE)
    # Defaults that depend on other arguments cannot be evaluated: always print.
    d <- tryCatch(eval(d, baseenv()), error = function(e) quote(.unknown))
    if (identical(d, quote(.unknown))) return(TRUE)
    if (is.character(d) && length(d) > 1) d <- d[1]
    !isTRUE(all.equal(v, d, check.attributes = FALSE))
  }, logical(1))
  args <- args[keep]
  vals <- vapply(args, function(v) if (is.null(v)) "NULL" else deparse1(v), "")
  parts <- c(first, if (length(args)) sprintf("%s = %s", names(args), vals))
  one <- sprintf("%s%s(%s)", prefix, name, paste(parts, collapse = ", "))
  if (nchar(one) <= 80) return(one)
  pad <- strrep(" ", nchar(prefix) + nchar(name) + 1)
  sprintf("%s%s(%s)", prefix, name, paste(parts, collapse = paste0(",\n", pad)))
}

parse_cutpoints <- function(txt) {
  v <- suppressWarnings(as.numeric(trimws(strsplit(txt %||% "", ",")[[1]])))
  if (!length(v) || anyNA(v)) stop("Cutpoints must be numbers separated by commas.", call. = FALSE)
  v
}

# plot_sim() arguments that matter for each figure type.
plot_arg_sets <- list(
  common       = c("plot", "term", "color", "facet_row", "facet_col", "palette", "theme",
                   "base_size", "alpha", "reference", "flip", "free_scales", "legend", "labs"),
  distribution = c("stat", "geom", "bins"),
  intervals    = "n_intervals",
  performance  = c("metric", "mcse"),
  power        = c("mcse", "power_target"),
  pvalues      = "bins",
  funnel       = character(0))
