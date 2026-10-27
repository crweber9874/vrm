d <- mtcars
d$am[3] <- NA
d$cyl_f <- factor(d$cyl)
fit_q <- function(...) fit_model(..., quiet = TRUE)

test_that("vrm_formula builds treatment * moderator + controls", {
  expect_equal(deparse1(vrm_formula("y", "x", "m", c("a", "b"))), "y ~ x * m + a + b")
  expect_equal(deparse1(vrm_formula("y", c("x", "z"), "m")), "y ~ (x + z) * m")
  expect_error(vrm_formula("y", NULL), "treatment")
})

test_that("fit_model drops incomplete rows and reports counts", {
  expect_message(f <- fit_model(d, "mpg", "wt", controls = "am"), "n_obs = 31, n_miss = 1")
  expect_equal(attr(f, "vrm")$sample, tibble::tibble(n_obs = 31L, n_miss = 1L))
  expect_equal(stats::nobs(f), 31)
  expect_error(fit_q(d, "mpg", "nope"), "nope")
})

test_that("engine is ml or bayes, with lm and brms as aliases", {
  f_ml <- fit_q(mtcars, "mpg", "wt", engine = "ml")
  f_lm <- fit_q(mtcars, "mpg", "wt", engine = "lm")
  expect_equal(attr(f_ml, "vrm")$engine, "ml")
  expect_equal(attr(f_lm, "vrm")$engine, "ml")
  expect_equal(coef(f_ml), coef(f_lm))
  expect_equal(attr(fit_q(mtcars, "mpg", "wt"), "vrm")$engine, "ml")
  expect_equal(vrm:::.vrm_engine("brms"), "bayes")
  expect_error(fit_q(mtcars, "mpg", "wt", engine = "ols"), "should be one of")
})

test_that("fit_model prepares outcomes by family", {
  expect_message(fit_q(transform(mtcars, am = ifelse(am == 1, "manual", "auto")), "am", "wt",
                       family = "binary"), "1 = 'manual'")
  expect_error(fit_q(mtcars, "gear", "wt", family = "binary"), "exactly two")
  expect_error(fit_q(mtcars, "am", "wt", family = "nominal"), "3\\+")
  expect_s3_class(suppressMessages(fit_q(mtcars, "gear", "wt", family = "ordinal")), "polr")
  w <- fit_q(mtcars, "mpg", "wt", weights = "hp")
  expect_equal(unname(coef(w)), unname(coef(lm(mpg ~ wt, mtcars, weights = hp))))
})

test_that("tidy_model matches lm and labels polr / multinom terms", {
  f <- fit_q(d, "mpg", "wt", controls = "cyl_f")
  t <- tidy_model(f)
  ref <- confint(lm(mpg ~ wt + cyl_f, d))
  expect_equal(t$estimate, unname(coef(f)))
  expect_equal(t$lower, unname(ref[, 1]))
  expect_true(all(c("n_obs", "n_miss") %in% names(t)))
  o <- tidy_model(suppressMessages(fit_q(mtcars, "gear", "wt", family = "ordinal")))
  expect_equal(o$term, c("wt", "cut:3|4", "cut:4|5"))
  m <- fit_q(transform(mtcars, cyl = factor(cyl)), "cyl", "mpg", family = "nominal")
  expect_equal(tidy_model(m)$term, rownames(vcov(m)))
})

test_that("typical-case predictions equal predict() for every lm engine", {
  nd <- function(f) .typical(attr(f, "vrm")$data)
  f1 <- fit_q(d, "mpg", "wt", controls = "cyl_f")
  expect_equal(predict_at(f1, list(wt = 3), average = FALSE)$estimate,
               unname(predict(f1, transform(nd(f1), wt = 3))))
  f2 <- fit_q(mtcars, "vs", "wt", controls = "hp", family = "binary")
  expect_equal(predict_at(f2, list(wt = 3), average = FALSE)$estimate,
               unname(predict(f2, transform(nd(f2), wt = 3), type = "response")))
  f3 <- suppressMessages(fit_q(mtcars, "gear", "wt", family = "ordinal"))
  expect_equal(predict_at(f3, list(wt = 3), average = FALSE)$estimate,
               unname(predict(f3, data.frame(wt = 3), type = "probs")))
  f4 <- fit_q(transform(mtcars, cyl = factor(cyl)), "cyl", "mpg", family = "nominal")
  expect_equal(predict_at(f4, list(mpg = 20), average = FALSE)$estimate,
               unname(predict(f4, data.frame(mpg = 20), type = "probs")))
})

test_that("average predictions are g-computation means", {
  f <- fit_q(mtcars, "vs", "wt", controls = "hp", family = "binary")
  p <- predict_at(f, list(wt = c(2, 4)))
  manual <- sapply(c(2, 4), function(v) mean(predict(f, transform(mtcars, wt = v), type = "response")))
  expect_equal(p$estimate, manual)
  expect_true(all(p$lower < p$estimate & p$estimate < p$upper))
  expect_equal(nrow(attr(p, "draws")), 2 * 1001)
})

test_that("contrast_at recovers linear coefficients and their uncertainty", {
  f <- fit_q(mtcars, "mpg", "wt", moderator = "am")
  b <- coef(f)
  con <- contrast_at(f, "wt", c(2, 3), at = list(am = c(0, 1)), ndraws = 4000)
  expect_equal(con$estimate, unname(c(b["wt"], b["wt"] + b["wt:am"])))
  se_sim <- (con$upper[1] - con$lower[1]) / (2 * qnorm(0.975))
  expect_equal(se_sim, sqrt(vcov(f)["wt", "wt"]), tolerance = 0.1)
  expect_true(all(con$pr_positive < 0.05))
  expect_error(contrast_at(f, "wt", 1:3), "length 2")
})

test_that("ordinal contrasts sum to zero across categories", {
  f <- suppressMessages(fit_q(mtcars, "gear", "wt", family = "ordinal"))
  con <- contrast_at(f, "wt", c(2, 3))
  expect_equal(sum(con$estimate), 0, tolerance = 1e-12)
  expect_equal(levels(con$.category), c("3", "4", "5"))
})

test_that("factor `at` values are validated", {
  f <- fit_q(d, "mpg", "wt", controls = "cyl_f")
  expect_error(predict_at(f, list(cyl_f = "5")), "not a level")
  expect_equal(nrow(predict_at(f, list(cyl_f = c("4", "8")))), 2)
})

test_that("plots build for predictions, contrasts and spec curves", {
  f <- fit_q(mtcars, "mpg", "wt", moderator = "am")
  expect_s3_class(plot_predictions(predict_at(f, list(wt = 2:5, am = 0:1))), "ggplot")
  expect_s3_class(plot_contrasts(contrast_at(f, "wt", c(2, 3), at = list(am = 0:1))), "ggplot")
  expect_s3_class(plot_contrasts(contrast_at(f, "am", c(0, 1))), "ggplot")
  expect_s3_class(gg_coef(f), "ggplot")
  expect_error(plot_predictions(mtcars), "predict_at")
})

test_that("diagnose_model reports checks with sources and plots", {
  dg <- diagnose_model(fit_q(mtcars, "vs", "wt", controls = "hp", family = "binary"))
  expect_s3_class(dg, "vrm_diagnosis")
  expect_true(all(c("check", "value", "rule", "flag", "source") %in% names(dg$checks)))
  expect_true("Fitted probabilities at 0 or 1" %in% dg$checks$check)
  expect_true("binned" %in% names(dg$plots))
  expect_output(print(dg), "rules of thumb")
  dc <- diagnose_model(fit_q(mtcars, "carb", "wt", family = "count"))
  expect_true("Pearson dispersion" %in% dc$checks$check)
})

test_that("sensitivity_ovb matches sensemakr (Cinelli & Hazlett 2020)", {
  # Reference values from sensemakr 0.1.6: robustness_value(), partial_r2() on
  # lm(mpg ~ wt + hp + am, mtcars), treatment "wt".
  s <- sensitivity_ovb(fit_q(mtcars, "mpg", "wt", controls = c("hp", "am")), "wt")
  expect_equal(s$partial_r2, 0.2654351591, tolerance = 1e-8)
  expect_equal(s$rv, 0.4470140723, tolerance = 1e-8)
  expect_equal(s$rv_alpha, 0.1860735940, tolerance = 1e-8)
  ns <- sensitivity_ovb(fit_q(mtcars, "mpg", "am", controls = c("wt", "hp")), "am", benchmark = "wt")
  expect_equal(ns$rv, 0.24808065214, tolerance = 1e-8)
  expect_equal(ns$rv_alpha, 0)
  expect_named(attr(ns, "benchmarks"), c("covariate", "r2_with_treatment", "r2_with_outcome"))
  expect_error(sensitivity_ovb(fit_q(mtcars, "vs", "wt", family = "binary"), "wt"), "linear")
})

test_that("spec_curve fits every subset on a common sample", {
  sc <- spec_curve(d, "mpg", "am", controls = c("wt", "hp", "cyl"))
  expect_equal(nrow(sc), 8)
  expect_equal(unique(sc$n_obs), 31L)
  expect_equal(unique(sc$n_miss), 1L)
  full <- coef(lm(mpg ~ am + wt + hp + cyl, d))["am"]
  expect_equal(sc$estimate[sc$controls == "wt + hp + cyl"], unname(full))
  expect_error(spec_curve(mtcars, "mpg", "wt", "hp"), "values")
  expect_error(spec_curve(mtcars, "mpg", "am", names(mtcars)[-c(1, 9)], max_specs = 10), "max_specs")
})

test_that("deprecated functions warn and point to replacements", {
  expect_warning(mytheme(), "theme_vrm", class = "deprecatedWarning")
  expect_warning(zero.one(1:3), "zero_one", class = "deprecatedWarning")
})

test_that("brms engine returns the same output shape", {
  skip_if_not(identical(Sys.getenv("VRM_TEST_STAN"), "true"),
              "set VRM_TEST_STAN=true to run models that compile Stan code")
  f <- fit_q(d, "mpg", "wt", engine = "brms", chains = 2, iter = 1000, refresh = 0)
  expect_equal(names(tidy_model(f)), names(tidy_model(fit_q(d, "mpg", "wt"))))
  p <- predict_at(f, list(wt = 3), ndraws = 200)
  expect_equal(nrow(attr(p, "draws")), 200)
  expect_equal(contrast_at(f, "wt", c(2, 3))$estimate, unname(brms::fixef(f)["wt", 1]),
               tolerance = 1e-8)
  dg <- diagnose_model(f)
  expect_true("Max R-hat" %in% dg$checks$check)
})

test_that("ordinal share check compares within focal-predictor groups", {
  h <- tidyr::uncount(MASS::housing, Freq)
  dg <- diagnose_model(fit_model(h, "Sat", "Infl", family = "ordinal", quiet = TRUE))
  d <- dg$plots$shares$data
  expect_setequal(as.character(unique(d$group)), c("Low", "Medium", "High"))
  obs_low <- prop.table(table(h$Sat[h$Infl == "Low"]))
  expect_equal(d$share[d$group == "Low" & d$source == "observed"], unname(as.vector(obs_low)))
})

test_that("polr predictions survive aliased (dropped) coefficients", {
  d <- transform(mtcars, gear = factor(gear), g = factor(ifelse(vs == 1, "a", "b"), c("a", "b", "c")))
  f <- suppressWarnings(suppressMessages(fit_q(d, "gear", "wt", controls = "g", family = "ordinal")))
  expect_named(coef(f), c("wt", "gb"))
  p <- predict_at(f, list(wt = 3), average = FALSE)
  eta <- sum(coef(f) * c(3, 1))
  expect_equal(p$estimate, unname(diff(c(0, plogis(f$zeta - eta), 1))))
})

test_that("plot labels: colour label also names fill; long x labels wrap", {
  f <- fit_q(mtcars, "mpg", "wt", moderator = "am")
  p <- plot_predictions(predict_at(f, list(wt = seq(2, 5, 0.5), am = 0:1)), labs = list(color = "Manual"))
  expect_equal(p$labels$fill, "Manual")
  g <- fit_q(transform(mtcars, gear = factor(gear, labels = c("three forward gears", "four", "five"), ordered = TRUE)),
             "gear", "wt", family = "ordinal")
  b <- ggplot2::ggplot_build(plot_predictions(predict_at(g, list(wt = 3))))
  expect_true(any(grepl("\n", b$layout$panel_params[[1]]$x$get_labels())))
})

test_that("sim_coefs: simulation matches vcov, bootstrap matches the bootstrap", {
  f <- fit_q(mtcars, "mpg", "wt", controls = "hp")
  set.seed(1)
  s <- sim_coefs(f, ndraws = 4000)
  expect_equal(unlist(s[1, -1]), coef(f))
  expect_equal(unname(cov(as.matrix(s[-1, -1]))), unname(vcov(f)), tolerance = 0.1)
  expect_equal(attr(s, "sample")$n_obs, 32L)
  set.seed(2)
  b <- sim_coefs(f, ndraws = 300, method = "bootstrap")
  set.seed(2)
  manual <- t(replicate(300, coef(lm(mpg ~ wt + hp, mtcars[sample.int(32, replace = TRUE), ]))))
  expect_equal(unname(as.matrix(b[-1, -1])), unname(manual))
  o <- suppressMessages(fit_q(mtcars, "gear", "wt", family = "ordinal"))
  expect_named(sim_coefs(o, 10), c(".draw", "wt", "cut:3|4", "cut:4|5"))
})

test_that("bootstrap predictions keep the MLE point estimate", {
  f <- fit_q(mtcars, "vs", "wt", family = "binary")
  sim <- predict_at(f, list(wt = 3))
  set.seed(3)
  bt <- predict_at(f, list(wt = 3), ndraws = 200, method = "bootstrap")
  expect_equal(bt$estimate, sim$estimate)
  expect_true(bt$lower < bt$estimate && bt$estimate < bt$upper)
  expect_equal(nrow(attr(bt, "draws")), 201)
  expect_s3_class(contrast_at(f, "wt", c(2, 3), ndraws = 50, method = "bootstrap"), "tbl_df")
})

test_that("fractional weights in a binary model fit without the binomial warning", {
  d <- transform(mtcars, w = runif(32, 0.5, 2))
  expect_no_warning(f <- fit_q(d, "vs", "wt", family = "binary", weights = "w"))
  ref <- suppressWarnings(glm(vs ~ wt, binomial, d, weights = w))
  expect_equal(unname(coef(f)), unname(coef(ref)))
})

test_that("brms fits from brm() are read without fit_model()", {
  fake <- structure(list(
    formula = list(formula = y | weights(w) ~ x * m),
    family = list(family = "cumulative", link = "logit"),
    data = data.frame(y = 1:3, w = 1, x = 0:2, m = 1)), class = "brmsfit")
  info <- .vrm_info(fake)
  expect_equal(info$family, "ordinal")
  expect_equal(info$engine, "bayes")
  expect_equal(all.vars(info$formula)[1], "y")
  expect_equal(info$sample$n_obs, 3L)
  expect_error(.vrm_info(lm(mpg ~ wt, mtcars)), "fit_model")
  fake$family$family <- "zero_inflated_poisson"
  expect_error(.vrm_info(fake), "not supported")
})

test_that("plot captions report n ranges and skip unknown n_miss", {
  f <- fit_q(mtcars, "mpg", "wt", moderator = "am")
  con <- contrast_at(f, "wt", c(2, 3), at = list(am = 0:1))
  con$n_obs <- c(30L, 32L); con$n_miss <- NA_integer_
  expect_equal(plot_contrasts(con)$labels$caption, "n_obs = 30–32")
})
