test_that("zero_one rescales to the unit interval", {
  expect_equal(zero_one(c(1, 2, 5)), c(0, 0.25, 1))
  expect_equal(range(zero_one(c(-3, 0, 7))), c(0, 1))
})

test_that("zero_one propagates NA without shifting the scale", {
  out <- zero_one(c(1, 2, NA, 5))
  expect_true(is.na(out[3]))
  expect_equal(out[-3], c(0, 0.25, 1))
})

test_that("zero.one is a deprecated alias for zero_one", {
  x <- c(2, 4, 9, NA)
  expect_warning(out <- zero.one(x), class = "deprecatedWarning")
  expect_equal(out, zero_one(x, na.rm = TRUE))
})

test_that("constant input yields NA with a warning", {
  expect_warning(out <- zero_one(c(3, 3, 3)), "no range")
  expect_true(all(is.na(out)))
})

test_that("five_r reverses and five_n preserves a 5-point scale", {
  expect_equal(unname(five_r[as.character(1:5)]), 5:1)
  expect_equal(unname(five_n[as.character(1:5)]), 1:5)
  expect_equal(unname(four_r[as.character(1:4)]), 4:1)
  expect_equal(unname(four_n[as.character(1:4)]), 1:4)
})

test_that("recodeList applies a rule and adds the new column", {
  df <- data.frame(q1 = c(1, 5, 3))
  out <- recodeList(df, list(list(column = "q1", recode_rules = five_r,
                                  new_column = "q1_rev")))
  expect_true("q1_rev" %in% names(out))
  expect_equal(out$q1_rev, c(5, 1, 3))
  expect_equal(out$q1, c(1, 5, 3))  # source column untouched
})

test_that("generation applies Pew cutoffs at the boundaries", {
  g <- generation(c(1927, 1928, 1945, 1946, 1964, 1965, 1980, 1981, 1996, 1997, 2012, 2013, NA))
  expect_equal(as.character(g),
               c("Greatest", "Silent", "Silent", "Boomer", "Boomer", "Gen X", "Gen X",
                 "Millennial", "Millennial", "Gen Z", "Gen Z", NA, NA))
  expect_equal(levels(g), c("Greatest", "Silent", "Boomer", "Gen X", "Millennial", "Gen Z"))
  expect_error(generation("1950"), "numeric")
})

test_that("election_period splits pre / uncertain / post", {
  d <- as.Date(c("2020-11-02", "2020-11-03", "2020-11-04", "2020-11-06", "2020-11-07", NA))
  p <- election_period(d, "2020-11-03", "2020-11-07")
  expect_equal(as.character(p), c("pre", "pre", "uncertain", "uncertain", "post", NA))
  expect_equal(levels(p), c("pre", "uncertain", "post"))
  expect_equal(as.character(election_period(d[1:3], "2020-11-03")), c("pre", "pre", "post"))
  expect_error(election_period(d, "2020-11-03", "2020-11-03"), "after")
})
