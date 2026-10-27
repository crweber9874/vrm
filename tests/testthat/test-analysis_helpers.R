test_that("fit_brms_battery forwards seed to brms::brm", {
  seen <- list()
  local_mocked_bindings(
    brm = function(..., seed) { seen[[length(seen) + 1]] <<- seed; structure(list(), class = "brmsfit") },
    .package = "brms"
  )
  d <- data.frame(y = rnorm(10), x = rnorm(10), wts = 1)
  fits <- fit_brms_battery(d, items = "y", rhs = "x", families = list(linear = gaussian()),
                           data_dir = tempdir(), prefix = "t")
  expect_named(fits, c("y_linear", "y_linear_w"))
  expect_equal(unlist(seen), c(1234, 1234))

  seen <- list()
  fit_brms_battery(d, items = "y", rhs = "x", families = list(linear = gaussian()),
                   data_dir = tempdir(), prefix = "t", weight_var = NULL, seed = 99)
  expect_equal(unlist(seen), 99)
})

test_that("fit_brms_items validates inputs before fitting", {
  d <- data.frame(contestation = rep(c("a", "b"), 5), contestation_value = 1:10, x = rnorm(10))
  fam <- list(linear = gaussian())
  expect_error(fit_brms_items(d, "x", fam, tempdir(), "t", items = "zz"), "not in `data`")
  expect_error(fit_brms_items(d, "x", fam, tempdir(), "t", weight_var = "w"), "`weight_var` not in `data`")
})
