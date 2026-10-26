test_that("ces_sample has expected structure", {
  d <- ces_sample
  expect_s3_class(d, "tbl_df")
  expect_equal(dim(d), c(54000L, 24L))
  expect_equal(sort(unique(d$year)), seq(2008L, 2024L, by = 2L))
  expect_true(all(table(d$year) == 6000))
  expect_equal(anyDuplicated(d[c("year", "case_id")]), 0L)
  expect_equal(nlevels(d$state), 51L)
  expect_false(anyNA(d$region))
})

test_that("ces_sample codes are in range", {
  d <- ces_sample
  rng <- function(x, lo, hi) all(is.na(x) | (x >= lo & x <= hi))
  expect_true(rng(d$party_id7, 1, 7))
  expect_true(rng(d$ideology5, 1, 5))
  expect_true(rng(d$appr_pres, 1, 4))
  expect_true(rng(d$econ_retro, 1, 5))
  expect_true(rng(d$relig_attend, 1, 6))
  expect_true(rng(d$relig_imp, 1, 4))
  expect_true(rng(d$faminc, 1, 12))
  expect_true(rng(d$age, 18, 110))
  expect_true(all(d$weight >= 0))
  expect_true(all(nchar(stats::na.omit(d$county_fips)) == 5))
  expect_true(all(d$vote_pres_cycle %% 4 == 0 & d$year - d$vote_pres_cycle %in% c(0, 2)))
})

test_that("ces_sample has face validity", {
  d <- ces_sample
  expect_gt(stats::cor(d$party_id7, d$ideology5, use = "pairwise"), 0.5)
  appr <- d |>
    dplyr::filter(!is.na(party_id7), !is.na(appr_pres)) |>
    dplyr::mutate(copartisan = (party_id7 <= 3 & pres_party == "dem") |
                                (party_id7 >= 5 & pres_party == "rep")) |>
    dplyr::group_by(copartisan) |>
    dplyr::summarise(m = mean(appr_pres >= 3))
  expect_gt(appr$m[appr$copartisan], 0.7)
  expect_lt(appr$m[!appr$copartisan], 0.2)
  vs <- d |>
    dplyr::filter(year == vote_pres_cycle, vote_pres %in% c("dem", "rep")) |>
    dplyr::group_by(year) |>
    dplyr::summarise(dem2 = 100 * stats::weighted.mean(vote_pres == "dem", weight))
  certified <- c(53.7, 52.0, 51.1, 52.3, 49.2)
  expect_true(all(abs(vs$dem2 - certified) < 3))
})
