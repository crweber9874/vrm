sim_riclpm <- function(n = 3000, nt = 4, ar = 0.4, b_yx = 0.25, b_xy = 0, seed = 1) {
  set.seed(seed)
  ri_x <- rnorm(n); ri_y <- 0.3 * ri_x + rnorm(n, sd = sqrt(1 - 0.09))
  wx <- wy <- matrix(0, n, nt)
  wx[, 1] <- rnorm(n); wy[, 1] <- rnorm(n)
  for (t in 2:nt) {
    wx[, t] <- ar * wx[, t - 1] + b_xy * wy[, t - 1] + rnorm(n, sd = 0.8)
    wy[, t] <- ar * wy[, t - 1] + b_yx * wx[, t - 1] + rnorm(n, sd = 0.8)
  }
  d <- data.frame(ri_x + wx, ri_y + wy)
  names(d) <- c(paste0("x_", 1:nt), paste0("y_", 1:nt))
  d
}

test_that("panel_sem_model writes RI-CLPM and CLPM syntax", {
  m <- panel_sem_model(c("x", "y"), 1:3)
  expect_match(m, "RI_x =~ 1\\*x_1 \\+ 1\\*x_2 \\+ 1\\*x_3")
  expect_match(m, "RI_x ~~ RI_y")
  expect_match(m, "x_2 ~~ 0\\*x_2")
  expect_match(m, "w_y_3 ~ b_y_x_t3\\*w_x_2 \\+ b_y_y_t3\\*w_y_2", fixed = FALSE)
  expect_false(grepl("RI_", panel_sem_model(c("x", "y"), 1:2, type = "clpm")))
  expect_match(panel_sem_model(c("x", "y"), 1:3, constrain = "lagged"),
               "w_y_3 ~ b_y_x\\*w_x_2")
})

test_that("panel_sem_model validates input", {
  expect_error(panel_sem_model(c("x", "y"), 1:2), "at least 3")
  expect_error(panel_sem_model(c("x", "x"), 1:3), "unique")
  expect_error(panel_sem_model(1, 1:3), "character")
})

test_that("fit_panel_sem recovers within-person lagged effects", {
  skip_if_not_installed("lavaan")
  d <- sim_riclpm()
  d$x_2[1:100] <- NA
  fit <- fit_panel_sem(d, c("x", "y"), 1:4, constrain = "lagged")
  eff <- panel_sem_effects(fit)
  expect_equal(nrow(eff), 4)
  get <- function(o, p) eff$estimate[eff$outcome == o & eff$predictor == p]
  expect_equal(get("y", "x"), 0.25, tolerance = 0.05)
  expect_equal(get("x", "y"), 0, tolerance = 0.05)
  expect_equal(get("x", "x"), 0.4, tolerance = 0.05)
  expect_equal(unique(eff$n_obs), 3000L)
  expect_equal(unique(eff$n_miss), 100L)
  expect_true(all(is.na(eff$wave)))
  expect_false(attr(fit, "heywood")$heywood)
})

test_that("CLPM ignores stable traits and biases autoregression upward", {
  skip_if_not_installed("lavaan")
  d <- sim_riclpm()
  clpm <- panel_sem_effects(fit_panel_sem(d, c("x", "y"), 1:4, type = "clpm",
                                          constrain = "lagged", warn_heywood = FALSE))
  expect_gt(clpm$estimate[clpm$outcome == "x" & clpm$predictor == "x"], 0.6)
})

test_that("unconstrained fit returns wave-specific paths; digit stems parse", {
  skip_if_not_installed("lavaan")
  d <- sim_riclpm(nt = 3)
  names(d) <- sub("^x_", "v2_", sub("^y_", "q_", names(d)))
  eff <- panel_sem_effects(fit_panel_sem(d, c("v2", "q"), 1:3))
  expect_equal(nrow(eff), 8)
  expect_setequal(eff$wave, c("2", "3"))
  expect_setequal(eff$outcome, c("v2", "q"))
})

test_that("fit_panel_sem errors on missing columns", {
  skip_if_not_installed("lavaan")
  expect_error(fit_panel_sem(sim_riclpm(), c("x", "z"), 1:4), "z_1")
})
