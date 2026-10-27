lolli_data <- function() {
  means <- expand.grid(item = c("March", "Recount", "Court"),
                       group = c("Trump", "Harris"), period = c("Pre", "Post"),
                       stringsAsFactors = FALSE)
  means$estimate <- seq(2, 3.1, length.out = 12)
  means$lower <- means$estimate - 0.2
  means$upper <- means$estimate + 0.2
  effects <- data.frame(item = rep(c("March", "Recount", "Court"), 2),
                        group = rep(c("Trump", "Harris"), each = 3), estimate = 0.3)
  effects$lower <- effects$estimate - 0.1
  effects$upper <- effects$estimate + 0.1
  list(means = means, effects = effects)
}

test_that("plot_lollipop aligns items across the two panels", {
  d <- lolli_data()
  p <- plot_lollipop(d$means, d$effects, x_limits = c(1, 5))
  expect_s3_class(p, "patchwork")
  left <- ggplot2::ggplot_build(p[[1]])
  right <- ggplot2::ggplot_build(p[[2]])
  # Same item rows: integer part of every y position matches by item.
  ly <- tapply(round(p[[1]]$data$y), p[[1]]$data$item, unique)
  ry <- tapply(round(p[[2]]$data$y), p[[2]]$data$item, unique)
  expect_equal(ly[names(ry)], ry)
  expect_equal(as.vector(ly[c("March", "Recount", "Court")]), c(3, 2, 1))
  # Four distinct rows per item (2 groups x 2 periods), none overlapping.
  expect_equal(nrow(unique(p[[1]]$data[c("y")])), 12)
  expect_identical(left$layout$panel_params[[1]]$y.range, right$layout$panel_params[[1]]$y.range)
})

test_that("plot_lollipop styles, ungrouped effects and means-only output", {
  d <- lolli_data()
  db <- plot_lollipop(d$means, d$effects, style = "dumbbell")
  expect_equal(nrow(unique(db[[1]]$data["y"])), 6)
  ggplot2::ggplot_build(db[[1]])
  ung <- plot_lollipop(d$means, d$effects[d$effects$group == "Trump", c("item", "estimate", "lower", "upper")],
                       effect_color = "red")
  expect_s3_class(ung, "patchwork")
  ggplot2::ggplot_build(ung[[2]])
  only <- plot_lollipop(d$means)
  expect_s3_class(only, "ggplot")
  renamed <- dplyr::rename(d$means, mean = estimate, wave = period)
  expect_s3_class(plot_lollipop(renamed, period = "wave", estimate = "mean"), "ggplot")
})

test_that("plot_lollipop validates its inputs", {
  d <- lolli_data()
  expect_error(plot_lollipop(d$means[d$means$period == "Pre", ]), "two levels")
  expect_error(plot_lollipop(rbind(d$means, d$means[1, ])), "one row per")
  expect_error(plot_lollipop(d$means, colors = c(Trump = "red")), "every group")
  bad <- d$effects; bad$item[1] <- "Other"
  expect_error(plot_lollipop(d$means, bad), "not in `means`")
  expect_error(plot_lollipop(d$means, band = 1), "band")
})

test_that("lollipop_effects folds predictions and period effects into one object", {
  d <- ces_sample[ces_sample$year %in% c(2016, 2020), ]
  d$period <- as.integer(d$year == 2020)
  d$rep <- as.integer(d$party_id7 >= 5)
  fit <- fit_model(d, "econ_retro", treatment = "period", moderator = "rep",
                   controls = "age", quiet = TRUE)
  fit2 <- fit_model(d, "appr_pres", treatment = "period", moderator = "rep", quiet = TRUE)
  le <- lollipop_effects(list(econ = fit, approval = fit2), period = "period", group = "rep",
                         period_labels = c("2016", "2020"), group_labels = c(`0` = "Other", `1` = "Rep"),
                         item_labels = c(econ = "Economy", approval = "Approval"), ndraws = 200)
  expect_s3_class(le, "vrm_lollipop")
  expect_equal(nrow(le$means), 8)
  expect_equal(nrow(le$effects), 4)
  expect_equal(levels(le$means$item), c("Economy", "Approval"))
  expect_equal(levels(le$means$period), c("2016", "2020"))
  expect_true(all(c("n_obs", "n_miss") %in% names(le$means)))
  expect_equal(le$means$n_obs[le$means$item == "Economy"][1], stats::nobs(fit))

  # ML point estimates are deterministic: effects equal contrast_at(), means equal predict_at().
  ref <- contrast_at(fit, "period", c(0, 1), at = list(rep = c(0, 1)), ndraws = 50)
  got <- le$effects[le$effects$item == "Economy", ]
  expect_equal(got$estimate, ref$estimate)
  pm <- predict_at(fit, list(period = c(0, 1), rep = c(0, 1)), ndraws = 50)
  expect_equal(sort(le$means$estimate[le$means$item == "Economy"]), sort(pm$estimate))

  expect_output(print(le), "Effects")
  p <- plot(le, x_limits = c(1, 5))
  expect_s3_class(p, "patchwork")
  expect_match(p[[2]]$labels$x, "2020")
  expect_error(lollipop_effects(fit, "period", "rep", period_values = c(0, 1, 2)), "two values")
  expect_error(lollipop_effects(fit, "period", "rep", group_labels = c("a", "b", "c")), "one label")
})

test_that("lollipop_effects collapses ordinal models to the expected response", {
  d <- ces_sample[ces_sample$year %in% c(2016, 2020), ]
  d$period <- as.integer(d$year == 2020)
  d$rep <- as.integer(d$party_id7 >= 5)
  fit <- fit_model(d, "appr_pres", treatment = "period", moderator = "rep",
                   family = "ordinal", quiet = TRUE)
  le <- lollipop_effects(fit, "period", "rep", ndraws = 100)
  pr <- predict_at(fit, list(period = c(0, 1), rep = c(0, 1)), ndraws = 10)
  expected <- dplyr::summarise(pr, e = sum(as.numeric(as.character(.category)) * estimate),
                               .by = c(period, rep))
  got <- le$means
  expect_equal(sort(got$estimate), sort(expected$e))
  expect_true(all(got$estimate >= 1 & got$estimate <= 4))
  expect_equal(unique(as.character(got$item)), "appr_pres")
})
