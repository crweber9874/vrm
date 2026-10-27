# vrm: Visualization, Regression, and Marginal Effects Toolkit

`vrm` gives students a short path from a data frame to a fitted model, interpretable predictions, and publication-ready plots, using one interface for frequentist (`lm`/`glm`/`polr`/`multinom`) and Bayesian (`brms`) estimation.

What `vrm` automates is the R code. The judgement stays with you: the diagnostic and sensitivity functions show the evidence, cite the rule of thumb they apply, and leave the decision to the analyst.

## Installation

```r
# install.packages("remotes")
remotes::install_github("crweber9874/vrm")
```

## The core workflow

```r
library(vrm)

# 1. Fit: outcome ~ treatment * moderator + controls. Prints n_obs / n_miss.
fit <- fit_model(mtcars, outcome = "mpg", treatment = "wt",
                 moderator = "am", controls = "hp")
# Same call, Bayesian:  fit_model(..., engine = "bayes")
# Other outcomes:       family = "binary" | "ordinal" | "nominal" | "count"

# 2. Coefficients (identical columns for every engine)
tidy_model(fit)
gg_coef(fit)

# 3. Predictions and effects on the outcome scale
pred <- predict_at(fit, at = list(wt = seq(2, 5, 0.25), am = c(0, 1)))
plot_predictions(pred)

eff <- contrast_at(fit, treatment = "wt", values = c(2, 3), at = list(am = c(0, 1)))
plot_contrasts(eff)

# 4. Check the model: you interpret, the function shows
dx <- diagnose_model(fit)
dx          # checks, thresholds, sources
plot(dx)    # residuals, influence, simulated vs. observed (or R-hat, ESS, PPC)

# 5. Sensitivity: would the conclusion survive other reasonable choices?
sc <- spec_curve(mtcars, "mpg", treatment = "am", controls = c("wt", "hp", "cyl"))
plot_spec_curve(sc)                                   # every set of controls
sensitivity_ovb(fit_model(mtcars, "mpg", "am", controls = c("wt", "hp")),
                treatment = "am", benchmark = "wt")   # omitted confounding
# sensitivity_prior(bayes_fit, list(tight = ..., wide = ...))  # brms priors
```

`predict_at()` and `contrast_at()` average over the sample by default (g-computation). Set `average = FALSE` for a "typical case" instead. Report which one you used, because the two differ in nonlinear models.

## Function reference

| Step | Functions |
|---|---|
| Fit | `fit_model()`, `vrm_formula()` |
| Summarize | `tidy_model()` |
| Predict | `predict_at()`, `contrast_at()` |
| Plot | `plot_predictions()`, `plot_sunflower()`, `plot_contrasts()`, `gg_coef()`, `gg_posterior_ridges()`, `theme_vrm()` |
| Diagnose | `diagnose_model()` |
| Sensitivity | `spec_curve()`, `plot_spec_curve()`, `sensitivity_ovb()`, `sensitivity_prior()` |
| Measurement | `fit_cfa()`, `fit_test_retest()`, `check_heywood()`, `brms_irt()` |
| Panel | `panel_longer()`, `panel_lag()`, `panel_center()`, `fit_panel_sem()`, `panel_sem_effects()` |
| Data | `zero_one()`, `row_mean()`, `recodeColumn()`, `recodeList()`, `codebook()`, `summarize_missingness()`, `cor_table()` |
| Weighting | `ps_weight()` |
| App | `run_pipeline()`: guided point-and-click workflow that exports an R script |

## Deprecated functions

These still work but warn, and will be removed in a future version.

| Deprecated | Use instead |
|---|---|
| `brms_fit()`, `brms.linear/binary/ordinal/nominal()`, `fit_ordered_logit/probit()` | `fit_model()` |
| `posterior_means()`, `posterior_draws_grid()`, `predict_ordered()`, `predict_ordinal_probs()`, `predict_logit_probs()` | `predict_at()` |
| `posterior_pme()`, `posterior_pred_diff()`, `calculate_marginal_effect()`, `calculate_individual_effects()`, `generate_counterfactual_data()`, `summarize_treatment_effects()` | `contrast_at()` |
| `tidy_fixed_effects()`, `summary_ordered()` | `tidy_model()` |
| `plotMarginalEffects()`, `ggMargins_categories()`, `gg_pred_diff()` | `plot_contrasts()` |
| `plotSunflower()`, `plotConnectedSunflower()`, `plotSunflowerDots()`, `create_combined_plot()`, `create_combined_dot_plot()`, `create_combined_sunflower_plot()`, `prepare_prediction_data()` | `plot_sunflower()` (with `plot_contrasts()` via patchwork for panels) |
| `plotDots()` | `plot_predictions()` |
| `summarize_predictions()` | `predict_at()` |
| `mytheme()` | `theme_vrm()` |
| `zero.one()` | `zero_one()` |
| `run_brms_app()`, `run_shiny_app()` | `run_pipeline()` |
| `spreadDraw()` | none |

## License

MIT
