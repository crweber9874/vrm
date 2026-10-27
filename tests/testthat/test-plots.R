housing <- tidyr::uncount(MASS::housing, Freq)
fit_o <- fit_model(housing, "Sat", treatment = "Infl", moderator = "Cont",
                   family = "ordinal", quiet = TRUE)
pred_o <- predict_at(fit_o, list(Infl = c("Low", "High"), Cont = c("Low", "High")))
fit_l <- fit_model(mtcars, "mpg", treatment = "wt", moderator = "hp", quiet = TRUE)

builds <- function(p) {
  expect_s3_class(p, "ggplot")
  expect_no_error(ggplot2::ggplot_build(p))
}

test_that("plot_draws shows draws, excludes the MLE row, and labels Pr(> 0)", {
  con <- contrast_at(fit_l, "wt", c(2, 3), at = list(hp = c(100, 250)))
  for (type in c("density", "histogram")) builds(plot_draws(con, type = type))
  skip_if_not_installed("ggdist")
  p <- plot_draws(con)
  builds(p)
  expect_false(any(p$data$.draw == 0))
  lab <- ggplot2::layer_data(p, 3)$label
  expect_equal(sort(lab), sort(sprintf("Pr(> 0) = %.2f", con$pr_positive)))
  expect_error(plot_draws(mtcars), "predict_at")
})

test_that("plot_categories stacks shares that sum to one", {
  p <- plot_categories(pred_o)
  builds(p)
  sums <- tapply(p$data$estimate, interaction(p$data$Infl, p$data$Cont), sum)
  expect_equal(as.vector(sums), rep(1, 4), tolerance = 1e-8)
  builds(plot_categories(pred_o, type = "dodged", labels = FALSE))
  fit_lin <- fit_model(mtcars, "mpg", treatment = "wt", quiet = TRUE)
  expect_error(plot_categories(predict_at(fit_lin, list(wt = 2:3))), "ordinal or nominal")
})

test_that("plot_contrasts draws a ribbon over a continuous moderator", {
  p <- plot_contrasts(contrast_at(fit_l, "wt", c(2, 3), at = list(hp = seq(60, 330, 30))))
  builds(p)
  expect_true(any(vapply(p$layers, function(l) inherits(l$geom, "GeomRibbon"), logical(1))))
  p2 <- plot_contrasts(contrast_at(fit_l, "wt", c(2, 3), at = list(hp = c(100, 200))))
  expect_false(any(vapply(p2$layers, function(l) inherits(l$geom, "GeomRibbon"), logical(1))))
})

test_that("plot_compare stacks models and reports each n_obs", {
  m1 <- fit_model(mtcars, "mpg", treatment = "wt", quiet = TRUE)
  m2 <- fit_model(transform(mtcars, hp = replace(hp, 1:4, NA)), "mpg",
                  treatment = "wt", controls = "hp", quiet = TRUE)
  p <- plot_compare(list(A = m1, B = m2), terms = "wt")
  builds(p)
  expect_setequal(levels(p$data$.model), c("A (n = 32)", "B (n = 28)"))
  expect_equal(nrow(p$data), 2)
  builds(plot_compare(list(A = contrast_at(m1, "wt", c(2, 3)))))
  expect_error(plot_compare(list(m1)), "named list")
  expect_error(plot_compare(list(A = m1), terms = "zz"), "not found")
})

test_that("plot_trajectories computes wave means and reports the sample", {
  set.seed(2)
  long <- data.frame(id = rep(1:40, each = 3), wave = rep(1:3, 40), x = rnorm(120))
  long$x[1:5] <- NA
  p <- plot_trajectories(long, "x", n_units = 10)
  builds(p)
  m <- dplyr::summarise(dplyr::group_by(long[!is.na(long$x), ], wave), m = mean(x))
  expect_equal(p$data$estimate, m$m)
  expect_match(p$labels$caption, "n_obs = 115, n_miss = 5")
  expect_error(plot_trajectories(long, "zz"), "zz")
})

test_that("plot_missing counts complete rows", {
  p <- plot_missing(airquality)
  builds(p)
  expect_match(p$labels$caption, paste0(sum(stats::complete.cases(airquality)), " of 153"))
  expect_equal(sum(p$data$missing), sum(is.na(airquality)))
})

test_that("plot_panel_sem plots one row per path", {
  skip_if_not_installed("lavaan")
  set.seed(1)
  n <- 400
  d <- data.frame(matrix(rnorm(n * 6), n))
  names(d) <- c(paste0("x_", 1:3), paste0("y_", 1:3))
  fit <- suppressWarnings(fit_panel_sem(d, c("x", "y"), 1:3, constrain = "lagged"))
  p <- plot_panel_sem(fit)
  builds(p)
  expect_equal(nrow(p$data), 4)
  expect_setequal(p$data$effect, c("autoregressive", "cross-lagged"))
})

test_that("plot_interactive returns plotly widgets with estimate tooltips", {
  skip_if_not_installed("plotly")
  w <- plot_interactive(plot_predictions(pred_o))
  expect_s3_class(w, "plotly")
  txt <- unlist(lapply(plotly::plotly_build(w)$x$data, `[[`, "text"))
  expect_true(any(grepl("Estimate: .*\\[", txt)))
  expect_s3_class(plot_interactive(plot_missing(airquality)), "plotly")
  expect_error(plot_interactive(mtcars), "ggplot")
  skip_if_not_installed("ggdist")
  expect_error(plot_interactive(plot_draws(contrast_at(fit_l, "wt", c(2, 3)))), "ggdist")
})
