test_that("sim_dgp validates its arguments", {
  expect_s3_class(sim_dgp(), "vrm_dgp")
  expect_error(sim_dgp(rho_xz = 1), "between -1 and 1")
  expect_error(sim_dgp(clusters = 1), "at least 2")
  expect_error(sim_dgp(cluster_sd = 1), "clusters")
  expect_error(sim_dgp(x_dist = "binary", x_error = 0.5), "continuous")
  expect_error(sim_dgp(family = "binary", hetero = 1), "linear outcomes")
  expect_error(sim_dgp(overdispersion = 1), "count outcomes")
  expect_error(sim_dgp(family = "ordinal", cutpoints = c(1, 0)), "increasing")
  expect_error(sim_dgp(b_xm = 0.2, moderator = FALSE), "moderator")
  expect_true(sim_dgp(b_xm = 0.2)$moderator)
  expect_output(print(sim_dgp(b_z = 0.5, clusters = 10, cluster_sd = 1)), "10 clusters")
})

test_that("sim_data produces the requested structure", {
  set.seed(1)
  d <- sim_data(sim_dgp(rho_xz = 0.5, b_xm = 0.2, clusters = 20, cluster_sd = 1,
                        x_cluster_share = 0.5), n = 20000)
  expect_named(d, c("y", "x", "x_true", "z", "m", "cluster"))
  expect_equal(nrow(d), 20000)
  expect_equal(stats::cor(d$x, d$z), 0.5, tolerance = 0.03)
  expect_equal(length(unique(d$cluster)), 20)

  me <- sim_data(sim_dgp(x_error = 1), 20000)
  expect_equal(stats::var(me$x - me$x_true), 1, tolerance = 0.05)

  o <- sim_data(sim_dgp(family = "ordinal", cutpoints = c(-1, 0, 1)), 500)
  expect_true(is.ordered(o$y))
  expect_equal(nlevels(o$y), 4)
  ct <- sim_data(sim_dgp(family = "count", overdispersion = 1), 500)
  expect_true(all(ct$y >= 0 & ct$y == round(ct$y)))
  expect_true(all(sim_data(sim_dgp(family = "binary"), 200)$y %in% 0:1))
  expect_error(sim_data(sim_dgp(clusters = 50), 60), "twice")
})

test_that("sim_study is reproducible and leaves the global RNG alone", {
  dgp <- sim_dgp()
  set.seed(99)
  before <- stats::runif(1)
  set.seed(99)
  a <- sim_study(dgp, n = 50, reps = 5, seed = 1)
  after <- stats::runif(1)
  b <- sim_study(dgp, n = 50, reps = 5, seed = 1)
  expect_identical(before, after)
  strip <- function(x) { attr(x, "vrm_settings") <- NULL; as.data.frame(x) }
  expect_identical(strip(a), strip(b))
  expect_named(a, c("n", "rep", "spec", "se_type", "term", "truth", "estimate", "se",
                    "lower", "upper", "p", "covered", "reject"))
})

test_that("sim_study recovers known results", {
  st <- sim_study(sim_dgp(b_z = 0.5, rho_xz = 0.5), n = 400, reps = 300,
                  specs = c("full", "omit_z"), seed = 11)
  s <- sim_summary(st)
  x_full <- s[s$term == "x" & s$spec == "full", ]
  x_omit <- s[s$term == "x" & s$spec == "omit_z", ]
  expect_lt(abs(x_full$bias), 3 * x_full$bias_mcse)
  expect_equal(x_omit$bias, 0.5 * 0.5, tolerance = 0.03)
  expect_gt(x_full$coverage, 0.91)
  expect_lt(x_full$coverage, 0.985)

  cl <- sim_study(sim_dgp(clusters = 20, cluster_sd = 1, x_cluster_share = 0.6), n = 400,
                  reps = 150, se = c("model", "cluster"), seed = 3)
  cs <- sim_summary(cl)
  expect_lt(cs$se_ratio[cs$se_type == "model" & cs$term == "x"], 0.8)
  expect_gt(cs$se_ratio[cs$se_type == "cluster" & cs$term == "x"], 0.85)
  expect_error(sim_study(sim_dgp(), n = 50, reps = 5, se = "cluster"), "clusters")
})

test_that("sim_study handles every family and records failed fits", {
  for (fam in c("binary", "ordinal", "count")) {
    st <- sim_study(sim_dgp(family = fam), n = 150, reps = 5, se = c("model", "robust"), seed = 2)
    expect_true(all(c("model", "robust") %in% st$se_type), info = fam)
    expect_false(anyNA(st$estimate), info = fam)
  }
  rare <- sim_study(sim_dgp(family = "ordinal", cutpoints = c(-4, 4, 6)), n = 20, reps = 30, seed = 5)
  expect_true(anyNA(rare$estimate))
  expect_true(any(sim_summary(rare)$failed > 0))
})

test_that("sim_summary matches hand-computed performance measures", {
  toy <- tibble::tibble(n = 10, spec = "full", se_type = "model", term = "x", truth = 1,
                        estimate = c(0.8, 1.1, 1.3, 0.9), se = 0.2,
                        covered = c(TRUE, TRUE, FALSE, TRUE), reject = c(TRUE, TRUE, TRUE, FALSE))
  s <- sim_summary(toy)
  e <- toy$estimate
  expect_equal(s$bias, mean(e) - 1)
  expect_equal(s$emp_se, stats::sd(e))
  expect_equal(s$bias_mcse, stats::sd(e) / 2)
  expect_equal(s$emp_se_mcse, stats::sd(e) / sqrt(6))
  expect_equal(s$rmse, sqrt(mean((e - 1)^2)))
  expect_equal(s$coverage, 0.75)
  expect_equal(s$coverage_mcse, sqrt(0.75 * 0.25 / 4))
  expect_equal(s$se_ratio, 0.2 / stats::sd(e))
})

test_that("plot_sim builds every figure and geometry", {
  st <- sim_study(sim_dgp(b_z = 0.3, rho_xz = 0.3), n = c(60, 120), reps = 20,
                  specs = c("full", "omit_z"), se = c("model", "robust"), seed = 4)
  built <- function(p) { expect_s3_class(p, "ggplot"); ggplot2::ggplot_build(p); invisible(p) }
  for (g in c("histogram", "density", "freqpoly", "violin", "boxplot", "strip", "ecdf", "qq"))
    for (s in c("estimate", "error", "z", "se", "p"))
      built(plot_sim(st, stat = s, geom = g, facet_col = "n"))
  for (m in c("bias", "rmse", "coverage", "se_ratio", "emp_se", "mean_se", "reject_rate", "mean_estimate"))
    built(plot_sim(st, "performance", metric = m, color = "se_type", facet_col = "spec"))
  expect_no_warning(print(plot_sim(st, "power", facet_col = "n")))
  expect_no_warning(print(plot_sim(st, "performance", color = "spec", facet_row = "n")))
  for (pl in c("intervals", "power", "pvalues", "funnel"))
    built(plot_sim(st, pl, facet_col = "spec"))
  built(plot_sim(st, palette = "viridis", theme = "classic", flip = TRUE, legend = "none",
                 labs = list(title = "t")))
  expect_match(plot_sim(st, color = NULL)$labels$caption, "specification = full")
  expect_error(plot_sim(st, term = "w"), "term")
  expect_error(plot_sim(st, color = "rep"), "Grouping")
})

test_that("simulation plots convert to plotly", {
  skip_if_not_installed("plotly")
  st <- sim_study(sim_dgp(), n = 80, reps = 15, seed = 6)
  for (g in c("histogram", "density", "qq", "ecdf", "violin"))
    expect_s3_class(plot_interactive(plot_sim(st, geom = g)), "plotly")
  expect_s3_class(plot_interactive(plot_sim(st, "intervals")), "plotly")
  # plotly reads attr(data, "set") with partial matching; nothing may answer to it.
  expect_null(attr(plot_sim(st)$data, "set"))
  expect_null(attr(plot_sim(st)$data, "key"))
})

test_that("the simulator app builds and its exported code reproduces the figure", {
  skip_if_not_installed("shiny")
  skip_if_not_installed("bslib")
  dir <- system.file("shiny", "simulator", package = "vrm")
  skip_if(dir == "", "simulator app not found")
  expect_s3_class(shiny::shinyAppDir(dir), "shiny.appobj")

  env <- new.env()
  sys.source(file.path(dir, "R", "helpers.R"), envir = env)
  args <- list(family = "linear", b_x = 0.5, b_z = 0.3, rho_xz = 0.3)
  code <- env$call_code("sim_dgp", args, sim_dgp)
  expect_equal(eval(parse(text = code)), do.call(sim_dgp, args))
  pc <- env$call_code("plot_sim", list(plot = "pvalues", color = NULL, bins = 20), plot_sim,
                      first = "study", nulls = "color")
  expect_match(pc, "color = NULL")
  expect_no_match(pc, "power_target")
  for (k in names(env$presets)[-1]) {
    pr <- env$presets[[k]]
    d <- pr$dgp
    d$cutpoints <- env$parse_cutpoints(d$cutpoints)
    d$moderator <- d$moderator == "yes"
    expect_s3_class(do.call(sim_dgp, d), "vrm_dgp")
  }
})
