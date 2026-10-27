helpers <- system.file("shiny", "pipeline", "R", "helpers.R", package = "vrm")
skip_if(helpers == "", "pipeline app not found")
env <- new.env()
sys.source(helpers, envir = env)

roundtrip <- function(x, op, opts = list()) {
  app <- env$apply_recode(x, op, opts)
  data <- data.frame(v = I(x))
  data$v <- x
  eval(parse(text = env$recode_code("v", op, opts, x)))
  expect_identical(data$v, app, label = paste("exported code for", op))
  app
}

test_that("exported recode code reproduces the app's recode exactly", {
  x <- c(1, 2, 3, 4, 5, NA, 2)
  for (op in c("zero_one", "reverse", "z", "log1p", "factor", "ordered", "numeric"))
    roundtrip(x, op)
  roundtrip(x, "dichot", list(cut = 3))
  f <- factor(c("Low", "High", "Medium", NA, "Low"), levels = c("Low", "Medium", "High"))
  roundtrip(f, "ordered")
  roundtrip(f, "numeric")
})

test_that("custom value maps handle numeric, categorical, ordered and missing", {
  x <- c(1, 2, 3, 4, 5, NA)
  out <- roundtrip(x, "map", list(from = as.character(1:5), to = c("5", "4", "3", "2", ""), type = "numeric"))
  expect_equal(out, c(5, 4, 3, 2, NA, NA))
  f <- factor(c("Tower", "Apartment", "Atrium", "Terrace", NA))
  out <- roundtrip(f, "map", list(from = levels(f), to = c("Flat", "Flat", "House", "House"), type = "factor"))
  expect_equal(levels(out), c("Flat", "House"))
  expect_equal(as.character(out), c("House", "Flat", "Flat", "House", NA))
  out <- roundtrip(x, "map", list(from = as.character(1:5), to = c("low", "low", "mid", "high", "high"),
                                  type = "ordered"))
  expect_true(is.ordered(out))
  expect_equal(levels(out), c("low", "mid", "high"))
  expect_error(env$apply_recode(x, "map", list(from = "1", to = "a", type = "numeric")), "Not numbers")
})

test_that("bins cut numeric variables with optional labels", {
  age <- c(18, 25, 30, 44, 45, 70, NA)
  out <- roundtrip(age, "bin", list(breaks = c(18, 30, 45, 99), labels = c("18-30", "31-45", "46+")))
  expect_equal(as.character(out), c("18-30", "18-30", "18-30", "31-45", "31-45", "46+", NA))
  expect_true(is.ordered(out))
  roundtrip(age, "bin", list(breaks = c(18, 45, 99), labels = character(0)))
  expect_error(env$apply_recode(age, "bin", list(breaks = c(1, 2, 3), labels = "a")), "Give 2 labels")
  expect_error(env$parse_numbers("1, x, 3"), "x")
})

test_that("coding displays describe the current coding", {
  f <- factor(c("Low", "High", NA), levels = c("Low", "High"), ordered = TRUE)
  expect_equal(env$coding_summary(f), "Ordered: Low < High · 1 missing")
  ct <- env$coding_table(f)
  expect_equal(ct$Value, c("Low", "High", "(missing)"))
  expect_equal(ct$`Stored as`, c(1L, 2L, NA))
  expect_equal(env$coding_table(rnorm(50))$Statistic[1], "Minimum")
  expect_match(env$coding_summary(c(0, 1, 1)), "Numeric values: 0, 1")
})

test_that("explorer code runs for every combination of variable types", {
  d <- transform(mtcars, am = factor(am))
  combos <- list(c("hp", NA, NA), c("cyl", NA, NA), c("wt", "mpg", "am"), c("cyl", "mpg", NA),
                 c("mpg", "cyl", NA), c("cyl", "gear", NA), c("hp", NA, "am"))
  for (cb in combos) {
    y <- if (is.na(cb[2])) NULL else cb[2]
    col <- if (is.na(cb[3])) NULL else cb[3]
    code <- env$explore_code(d, cb[1], y, col)
    p <- env$run_plot_code(code, d)
    expect_s3_class(p, "ggplot")
    expect_silent(ggplot2::ggplot_build(p))
  }
  expect_s3_class(env$run_plot_code(env$correlation_code(), mtcars), "ggplot")
})

test_that("report embeds saved figures and notes in Word and LaTeX", {
  skip_if_not(rmarkdown::pandoc_available(), "pandoc not available")
  fig <- list(title = "MPG by weight", notes = "Heavier cars use **more** fuel.",
              plot = ggplot2::ggplot(mtcars, ggplot2::aes(wt, mpg)) + ggplot2::geom_point())
  st <- list(title = "Test report", author = "O'Brien", intro = "Why mpg?", include = c("estimates"),
             figures = list(fig, fig), data_note = "mtcars", n_rows = 32, n_cols = 11, recodes = character(0),
             model = list(family = "linear", engine = "ml", prior = NULL, formula = "mpg ~ wt",
                          n_obs = 32, n_miss = 0,
                          estimates = data.frame(term = "wt", estimate = -5.34, p = 1.29e-10)))
  md <- env$report_markdown(st, c("figures/a.png", "figures/b.png"))
  expect_true(any(grepl("^title: 'Test report'$", md)))
  expect_true(any(grepl("^author: 'O''Brien'$", md)))
  expect_equal(sum(grepl("^!\\[MPG by weight\\]", md)), 2)
  expect_true(any(grepl("1.3e-10", md)))

  docx <- tempfile(fileext = ".docx")
  env$build_report(st, "docx", docx)
  ex <- tempfile(); utils::unzip(docx, exdir = ex)
  expect_length(list.files(file.path(ex, "word", "media")), 2)
  expect_true(any(grepl("Heavier cars use", readLines(file.path(ex, "word", "document.xml"), warn = FALSE))))

  zipf <- tempfile(fileext = ".zip")
  env$build_report(st, "latex", zipf)
  expect_setequal(utils::unzip(zipf, list = TRUE)$Name,
                  c("report.tex", "figures/figure-01.pdf", "figures/figure-02.pdf"))
})
