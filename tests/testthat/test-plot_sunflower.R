housing <- tidyr::uncount(MASS::housing, Freq)
fit <- suppressMessages(fit_model(housing, "Sat", treatment = "Infl", moderator = "Cont",
                                  family = "ordinal", quiet = TRUE))

test_that("each respondent is one flower dot in their cell and response", {
  skip_if_not_installed("vayr")
  pred <- predict_at(fit, list(Infl = c("Low", "Medium", "High"), Cont = c("Low", "High")))
  fl <- .flower_data(pred, attr(pred, "source"), c("Infl", "Cont", ".category"))
  expect_equal(nrow(fl), nrow(housing))
  n_cell <- sum(housing$Infl == "Low" & housing$Cont == "High" & housing$Sat == "Medium")
  expect_equal(sum(fl$Infl == "Low" & fl$Cont == "High" & fl$.category == "Medium"), n_cell)
})

test_that("plot_sunflower builds both styles and reports unplotted respondents", {
  skip_if_not_installed("vayr")
  pred <- predict_at(fit, list(Infl = c("Low", "High"), Cont = c("Low", "High")))
  expect_message(p <- plot_sunflower(pred), "not plotted")
  expect_s3_class(p, "ggplot")
  expect_silent(ggplot2::ggplot_build(p))
  expect_equal(levels(p$data$Infl), c("Low", "High"))
  lp <- suppressMessages(plot_sunflower(pred, style = "lollipop", flip = TRUE, line = TRUE))
  expect_s3_class(lp, "ggplot")
  expect_error(plot_sunflower(mtcars), "predict_at")
})

test_that("legacy sunflower functions are deprecated", {
  expect_warning(try(plotSunflower(data.frame(), data.frame()), silent = TRUE),
                 "plot_sunflower", class = "deprecatedWarning")
})
