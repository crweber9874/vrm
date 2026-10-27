`%||%` <- function(a, b) if (is.null(a) || !length(a) || identical(a, "")) b else a

demo_data <- list(
  housing = list(
    label  = "Tenant satisfaction (MASS::housing)",
    load   = function() tidyr::uncount(MASS::housing, Freq),
    code   = "data <- tidyr::uncount(MASS::housing, Freq)",
    source = "Madsen (1976), Scandinavian Journal of Statistics; see ?MASS::housing"),
  mtcars = list(
    label  = "Motor Trend cars (mtcars)",
    load   = function() tibble::as_tibble(datasets::mtcars),
    code   = "data <- tibble::as_tibble(mtcars)",
    source = "Henderson & Velleman (1981), Biometrics; see ?mtcars"),
  survey = list(
    label  = "Student survey (MASS::survey)",
    load   = function() tibble::as_tibble(MASS::survey),
    code   = "data <- tibble::as_tibble(MASS::survey)",
    source = "Venables & Ripley (2002), Modern Applied Statistics with S; see ?MASS::survey")
)

read_upload <- function(path, name) {
  ext <- tolower(tools::file_ext(name))
  need <- function(pkg) if (!requireNamespace(pkg, quietly = TRUE))
    stop("Reading .", ext, " files needs the '", pkg, "' package.", call. = FALSE)
  d <- switch(ext,
    csv  = utils::read.csv(path, stringsAsFactors = FALSE),
    tsv  = , txt = utils::read.delim(path, stringsAsFactors = FALSE),
    rds  = readRDS(path),
    sav  = { need("haven"); haven::as_factor(haven::read_sav(path)) },
    dta  = { need("haven"); haven::as_factor(haven::read_dta(path)) },
    xlsx = , xls = { need("readxl"); readxl::read_excel(path) },
    stop("Unsupported file type: .", ext, call. = FALSE))
  if (!is.data.frame(d)) stop("The file does not contain a data frame.", call. = FALSE)
  tibble::as_tibble(d)
}

upload_code <- function(name) {
  ext <- tolower(tools::file_ext(name))
  q <- deparse(name)
  switch(ext,
    csv  = sprintf("data <- read.csv(%s)", q),
    tsv  = , txt = sprintf("data <- read.delim(%s)", q),
    rds  = sprintf("data <- readRDS(%s)", q),
    sav  = sprintf("data <- haven::as_factor(haven::read_sav(%s))", q),
    dta  = sprintf("data <- haven::as_factor(haven::read_dta(%s))", q),
    sprintf("data <- readxl::read_excel(%s)", q))
}

var_type <- function(x) {
  if (is.ordered(x)) "ordered"
  else if (is.factor(x)) "categorical"
  else if (is.character(x)) "text"
  else if (is.logical(x)) "logical"
  else if (is.numeric(x) && length(unique(stats::na.omit(x))) == 2) "binary"
  else if (is.numeric(x)) "numeric"
  else class(x)[1]
}

var_summary <- function(d) {
  tibble::tibble(
    Variable = names(d),
    Type     = vapply(d, var_type, ""),
    Unique   = vapply(d, function(x) length(unique(stats::na.omit(x))), integer(1)),
    Missing  = vapply(d, function(x) sum(is.na(x)), integer(1)),
    Example  = vapply(d, function(x) {
      v <- unique(stats::na.omit(x))
      paste(utils::head(if (is.numeric(v)) signif(v, 3) else as.character(v), 4), collapse = ", ")
    }, ""))
}

suggest_family <- function(y) {
  n <- length(unique(stats::na.omit(y)))
  if (n == 2) "binary"
  else if (is.ordered(y)) "ordinal"
  else if (is.factor(y) || is.character(y)) "nominal"
  else "linear"
}

recode_ops <- c(
  "Map values (custom)"   = "map",
  "Cut into bins"         = "bin",
  "Rescale to 0-1"        = "zero_one",
  "Reverse the scale"     = "reverse",
  "Standardize (z-score)" = "z",
  "Log (x + 1)"           = "log1p",
  "Dichotomize at a cut"  = "dichot",
  "Treat as categorical"  = "factor",
  "Treat as ordered"      = "ordered",
  "Treat as numeric"      = "numeric")

numeric_ops <- c("zero_one", "reverse", "z", "log1p", "dichot", "bin")
max_map_values <- 40

# Current values of a variable, in coding order (factor levels, else sorted).
current_values <- function(x) if (is.factor(x)) levels(x) else sort(unique(stats::na.omit(x)))

parse_numbers <- function(txt) {
  v <- trimws(strsplit(txt %||% "", ",")[[1]])
  v <- v[nzchar(v)]
  n <- suppressWarnings(as.numeric(v))
  if (anyNA(n)) stop("Could not read these as numbers: ", paste(v[is.na(n)], collapse = ", "), call. = FALSE)
  n
}

parse_labels <- function(txt) {
  v <- trimws(strsplit(txt %||% "", ",")[[1]])
  v[nzchar(v)]
}

# opts: cut (dichot); from, to, type (map); breaks, labels (bin)
apply_recode <- function(x, op, opts = list()) {
  if (op %in% numeric_ops && !is.numeric(x))
    stop("This recode needs a numeric variable. Use 'Treat as numeric' or 'Map values' first.", call. = FALSE)
  switch(op,
    zero_one = vrm::zero_one(x),
    reverse  = max(x, na.rm = TRUE) + min(x, na.rm = TRUE) - x,
    z        = as.numeric(scale(x)),
    log1p    = log1p(x),
    dichot   = as.integer(x >= opts$cut),
    factor   = factor(x),
    ordered  = if (is.factor(x)) factor(x, levels = levels(x), ordered = TRUE) else factor(x, ordered = TRUE),
    numeric  = if (is.factor(x)) as.integer(x) else as.numeric(x),
    map      = {
      to <- opts$to
      to[!nzchar(trimws(to))] <- NA
      if (opts$type == "numeric") {
        num <- suppressWarnings(as.numeric(to))
        bad <- !is.na(to) & is.na(num)
        if (any(bad)) stop("Not numbers: ", paste(to[bad], collapse = ", "),
                           ". Choose 'Categorical' or 'Ordered' for text values.", call. = FALSE)
        to <- num
      }
      out <- unname(stats::setNames(to, opts$from)[as.character(x)])
      if (opts$type == "numeric") out
      else factor(out, levels = unique(stats::na.omit(to)), ordered = opts$type == "ordered")
    },
    bin      = {
      br <- sort(opts$breaks)
      if (length(br) < 2) stop("Give at least two break points.", call. = FALSE)
      lab <- opts$labels
      if (length(lab) && length(lab) != length(br) - 1)
        stop("Give ", length(br) - 1, " labels for ", length(br), " break points.", call. = FALSE)
      cut(x, br, labels = if (length(lab)) lab else NULL, include.lowest = TRUE, ordered_result = TRUE)
    })
}

recode_code <- function(v, op, opts = list(), x = NULL) {
  r <- paste0("data$", v)
  if (op == "map") {
    to <- opts$to
    to[!nzchar(trimws(to))] <- NA
    to_val <- if (opts$type == "numeric") as.numeric(to) else to
    map <- paste0("c(", paste(sprintf("%s = %s", deparse_each(as.character(opts$from)), deparse_each(to_val)),
                              collapse = ", "), ")")
    lookup <- sprintf("unname(map_%s[as.character(%s)])", v, r)
    rhs <- if (opts$type == "numeric") lookup
           else sprintf("factor(%s, levels = %s%s)", lookup, deparse1(unique(stats::na.omit(to))),
                        if (opts$type == "ordered") ", ordered = TRUE" else "")
    return(paste0(sprintf("map_%s <- %s
", v, map), r, " <- ", rhs))
  }
  rhs <- switch(op,
    zero_one = sprintf("zero_one(%s)", r),
    reverse  = sprintf("max(%s, na.rm = TRUE) + min(%s, na.rm = TRUE) - %s", r, r, r),
    z        = sprintf("as.numeric(scale(%s))", r),
    log1p    = sprintf("log1p(%s)", r),
    dichot   = sprintf("as.integer(%s >= %s)", r, opts$cut),
    factor   = sprintf("factor(%s)", r),
    ordered  = if (is.factor(x)) sprintf("factor(%s, levels = levels(%s), ordered = TRUE)", r, r)
               else sprintf("factor(%s, ordered = TRUE)", r),
    numeric  = if (is.factor(x)) sprintf("as.integer(%s)", r) else sprintf("as.numeric(%s)", r),
    bin      = sprintf("cut(%s, breaks = %s%s, include.lowest = TRUE, ordered_result = TRUE)", r,
                       deparse1(sort(opts$breaks)),
                       if (length(opts$labels)) paste0(", labels = ", deparse1(opts$labels)) else ""))
  paste(r, "<-", rhs)
}

deparse_each <- function(x) sub("^NA_character_$", "NA", vapply(x, function(e) deparse1(e), "", USE.NAMES = FALSE))

# How a variable is currently coded: one row per value (discrete) or a summary (continuous).
coding_table <- function(x) {
  if (is.numeric(x) && length(unique(stats::na.omit(x))) > 15) {
    q <- stats::quantile(x, c(0, 0.25, 0.5, 0.75, 1), na.rm = TRUE)
    return(tibble::tibble(
      Statistic = c("Minimum", "25th percentile", "Median", "75th percentile", "Maximum", "Mean", "Missing"),
      Value = c(format(signif(c(q, mean(x, na.rm = TRUE)), 4)), sum(is.na(x)))))
  }
  vals <- current_values(x)
  key <- as.character(x)
  n <- vapply(as.character(vals), function(v) sum(key == v, na.rm = TRUE), integer(1))
  out <- tibble::tibble(Value = as.character(vals), N = unname(n),
                        Percent = round(100 * unname(n) / length(x), 1))
  if (is.factor(x)) out <- tibble::add_column(out, `Stored as` = seq_along(vals), .after = "Value")
  if (anyNA(x)) out <- dplyr::bind_rows(out, tibble::tibble(Value = "(missing)", N = sum(is.na(x)),
                                                            Percent = round(100 * mean(is.na(x)), 1)))
  out
}

coding_summary <- function(x) {
  miss <- if (anyNA(x)) sprintf(" · %d missing", sum(is.na(x))) else ""
  vals <- current_values(x)
  txt <- if (is.ordered(x)) paste("Ordered:", paste(vals, collapse = " < "))
    else if (is.factor(x)) paste("Categories:", paste(vals, collapse = ", "))
    else if (is.character(x)) paste("Text:", length(vals), "distinct values")
    else if (length(vals) <= 15) paste("Numeric values:", paste(signif(vals, 4), collapse = ", "))
    else sprintf("Numeric: %s to %s (mean %s)", signif(min(x, na.rm = TRUE), 4),
                 signif(max(x, na.rm = TRUE), 4), signif(mean(x, na.rm = TRUE), 3))
  paste0(txt, miss)
}

# Values for predictions: all levels of a discrete variable, otherwise a grid
# from the 5th to the 95th percentile. Returns the values and the code for them.
grid_values <- function(x, n = 25) {
  if (is.factor(x)) return(list(values = levels(droplevels(x)), code = deparse1(levels(droplevels(x)))))
  ux <- sort(unique(stats::na.omit(x)))
  if (is.character(x) || length(ux) <= 7) return(list(values = ux, code = deparse1(ux)))
  q <- signif(stats::quantile(x, c(0.05, 0.95), na.rm = TRUE), 3)
  list(values = seq(q[1], q[2], length.out = n),
       code = sprintf("seq(%s, %s, length.out = %d)", q[1], q[2], n))
}

# Values for a moderator: levels if discrete, else the 10th / 50th / 90th percentiles.
mod_values <- function(x) {
  ux <- sort(unique(stats::na.omit(x)))
  if (is.factor(x)) return(levels(droplevels(x)))
  if (is.character(x) || length(ux) <= 7) return(ux)
  unname(signif(stats::quantile(x, c(0.1, 0.5, 0.9), na.rm = TRUE), 3))
}

contrast_defaults <- function(x) {
  if (is.factor(x) || is.character(x)) {
    lv <- if (is.factor(x)) levels(droplevels(x)) else sort(unique(stats::na.omit(x)))
    return(utils::head(c(lv, lv), 2))
  }
  ux <- sort(unique(stats::na.omit(x)))
  if (length(ux) == 2) return(ux)
  unname(signif(stats::quantile(x, c(0.25, 0.75), na.rm = TRUE), 3))
}

fit_code <- function(s) {
  arg <- function(name, value) if (!is.null(value) && length(value) && !identical(value, ""))
    sprintf("  %s = %s", name, deparse1(value))
  args <- c("  data", arg("outcome", s$outcome), arg("treatment", s$treatment),
            arg("moderator", s$moderator), arg("controls", s$controls),
            arg("family", s$family), arg("engine", s$engine),
            if (s$family %in% c("binary", "ordinal") && s$link != "logit") arg("link", s$link),
            arg("weights", s$weights))
  if (s$engine == "bayes") {
    if (!is.null(s$prior)) args <- c(args, sprintf("  prior = brms::set_prior(%s, class = \"b\")", deparse1(s$prior)))
    args <- c(args, arg("chains", s$chains), arg("iter", s$iter), arg("cores", s$chains))
  }
  paste0("fit <- fit_model(\n", paste(args, collapse = ",\n"), "\n)")
}

prior_string <- function(type, scale) switch(type,
  normal  = sprintf("normal(0, %s)", scale),
  student = sprintf("student_t(3, 0, %s)", scale),
  NULL)

plot_theme <- function() vrm::theme_vrm(base_size = 14) +
  ggplot2::theme(plot.title.position = "plot",
                 plot.caption = ggplot2::element_text(colour = "grey45"))

# Data explorer ---------------------------------------------------------------
is_discrete <- function(v) !is.numeric(v) || length(unique(stats::na.omit(v))) <= 7

# ggplot code for a quick look at one or two variables; evaluated by the app so
# the figure and its exported code cannot disagree.
explore_code <- function(d, x, y = NULL, color = NULL) {
  dx <- is_discrete(d[[x]])
  dy <- if (!is.null(y)) is_discrete(d[[y]])
  fx <- if (dx) sprintf("factor(%s)", x) else x
  col <- if (!is.null(color)) (if (is_discrete(d[[color]])) sprintf("factor(%s)", color) else color)
  aes_extra <- function(field) if (!is.null(col)) sprintf(", %s = %s", field, col) else ""
  labs_col <- function(field) if (!is.null(color)) sprintf(", %s = \"%s\"", field, color) else ""
  ink <- "\"#1D3557\""

  body <- if (is.null(y)) {
    if (dx) sprintf("ggplot(data, aes(x = %s%s)) +\n  geom_bar(%s) +\n  labs(x = \"%s\", y = \"Count\"%s)",
                    fx, aes_extra("fill"), if (is.null(col)) paste("fill =", ink) else "position = \"dodge\"",
                    x, labs_col("fill"))
    else sprintf("ggplot(data, aes(x = %s%s)) +\n  geom_histogram(bins = 30%s) +\n  labs(x = \"%s\", y = \"Count\"%s)",
                 x, aes_extra("fill"), if (is.null(col)) paste(", fill =", ink) else ", position = \"identity\", alpha = 0.5",
                 x, labs_col("fill"))
  } else if (!dx && !dy) {
    sprintf("ggplot(data, aes(x = %s, y = %s%s)) +\n  geom_point(alpha = 0.5) +\n  geom_smooth(method = \"lm\", formula = y ~ x, se = TRUE) +\n  labs(x = \"%s\", y = \"%s\"%s)",
            x, y, aes_extra("colour"), x, y, labs_col("colour"))
  } else if (dx && !dy) {
    sprintf("ggplot(data, aes(x = %s, y = %s%s)) +\n  geom_boxplot(outlier.shape = NA%s) +\n  geom_jitter(width = 0.15, alpha = 0.25) +\n  labs(x = \"%s\", y = \"%s\"%s)",
            fx, y, aes_extra("fill"), if (is.null(col)) ", fill = \"#A8DADC\"" else "", x, y, labs_col("fill"))
  } else if (!dx && dy) {
    sprintf("ggplot(data, aes(x = %s, y = factor(%s)%s)) +\n  geom_boxplot(%s) +\n  labs(x = \"%s\", y = \"%s\"%s)",
            x, y, aes_extra("fill"), if (is.null(col)) "fill = \"#A8DADC\"" else "", x, y, labs_col("fill"))
  } else {
    sprintf("ggplot(data, aes(x = %s, fill = factor(%s))) +\n  geom_bar(position = \"fill\") +\n  labs(x = \"%s\", y = \"Proportion\", fill = \"%s\")",
            fx, y, x, y)
  }
  paste0(body, " +\n  theme_vrm()")
}

correlation_code <- function() paste(
  "num <- data[vapply(data, is.numeric, logical(1))]",
  "cor_long <- as.data.frame(as.table(cor(num, use = \"pairwise.complete.obs\")))",
  "ggplot(cor_long, aes(Var1, Var2, fill = Freq)) +",
  "  geom_tile(colour = \"white\") +",
  "  geom_text(aes(label = sprintf(\"%.2f\", Freq)), size = 3) +",
  "  scale_fill_gradient2(low = \"#C8553D\", mid = \"white\", high = \"#1D3557\", limits = c(-1, 1)) +",
  "  labs(x = NULL, y = NULL, fill = \"r\") +",
  "  theme_vrm() +",
  "  theme(axis.text.x = element_text(angle = 45, hjust = 1))",
  sep = "\n")

# Evaluate exported plot code with ggplot2 and vrm available, whether or not
# they are attached.
plot_env <- local({
  cache <- NULL
  function() {
    if (is.null(cache)) {
      cache <<- new.env(parent = globalenv())
      for (pkg in c("ggplot2", "vrm")) {
        ns <- asNamespace(pkg)
        for (f in getNamespaceExports(pkg))
          if (exists(f, envir = ns, inherits = FALSE)) assign(f, get(f, envir = ns), envir = cache)
      }
    }
    cache
  }
})

run_plot_code <- function(code, data) {
  env <- new.env(parent = plot_env())
  env$data <- data
  eval(parse(text = code), envir = env)
}

# Report ----------------------------------------------------------------------
yaml_str <- function(x) paste0("'", gsub("'", "''", x %||% ""), "'")

md_table <- function(df, digits = 3) {
  df <- as.data.frame(df)
  fmt <- lapply(df, function(col) {
    if (is.double(col)) ifelse(is.na(col), "",
                               ifelse(col != 0 & abs(col) < 10^-digits, formatC(col, digits = 1, format = "e"),
                                      formatC(col, digits = digits, format = "f")))
    else gsub("\\|", "\\\\|", as.character(col))
  })
  rows <- do.call(paste, c(fmt, sep = " | "))
  c(paste("|", paste(names(df), collapse = " | "), "|"),
    paste0("|", paste(rep("---", ncol(df)), collapse = "|"), "|"),
    paste("|", rows, "|"))
}

report_markdown <- function(st, fig_files) {
  inc <- st$include
  out <- c("---", paste("title:", yaml_str(st$title)),
           if (nzchar(st$author %||% "")) paste("author:", yaml_str(st$author)),
           paste("date:", yaml_str(format(Sys.Date(), "%B %d, %Y"))), "---", "")
  if (nzchar(st$intro %||% "")) out <- c(out, "# Introduction", "", st$intro, "")
  if (!is.null(st$data_note))
    out <- c(out, "# Data", "", paste0(st$data_note, ". ", st$n_rows, " rows, ", st$n_cols, " variables."), "")
  if ("recodes" %in% inc && length(st$recodes))
    out <- c(out, "## Recodes", "", "```r", st$recodes, "```", "")
  if (!is.null(st$model)) {
    m <- st$model
    out <- c(out, "# Model", "",
             sprintf("A %s model estimated with %s: `%s`.", m$family,
                     if (m$engine == "bayes") "Bayesian estimation (brms)" else "maximum likelihood", m$formula),
             if (!is.null(m$prior)) sprintf("Prior on coefficients: `%s`.", m$prior),
             "", sprintf("n_obs = %s, n_miss = %s.", m$n_obs, m$n_miss), "")
    if ("estimates" %in% inc) out <- c(out, md_table(m$estimates), "",
                                       ": Estimates with 95% intervals.", "")
  }
  if ("diagnostics" %in% inc && !is.null(st$checks))
    out <- c(out, "# Diagnostics", "", md_table(st$checks), "", ": Diagnostic checks and the rules of thumb they were compared against.", "",
             if (nzchar(st$judgement %||% "")) c("**Judgement.** ", st$judgement, ""))
  if (length(st$figures)) {
    out <- c(out, "# Figures", "")
    for (i in seq_along(st$figures)) {
      f <- st$figures[[i]]
      out <- c(out, sprintf("![%s](%s){width=100%%}", f$title, fig_files[i]), "",
               if (nzchar(f$notes %||% "")) c(f$notes, ""))
    }
  }
  if ("code" %in% inc && !is.null(st$script))
    out <- c(out, "# Appendix: R code", "", "```r", st$script, "```", "")
  out
}

# format: "docx" or "latex"; writes `file` (a .docx, or a .zip with report.tex and figures/).
build_report <- function(st, format, file) {
  if (!rmarkdown::pandoc_available())
    stop("Word and LaTeX export need pandoc, which ships with RStudio and Quarto.", call. = FALSE)
  dir <- tempfile("vrm-report-")
  dir.create(file.path(dir, "figures"), recursive = TRUE)
  ext <- if (format == "latex") "pdf" else "png"
  fig_files <- vapply(seq_along(st$figures), function(i) {
    rel <- sprintf("figures/figure-%02d.%s", i, ext)
    ggplot2::ggsave(file.path(dir, rel), st$figures[[i]]$plot, width = 7, height = 4.5,
                    dpi = 300, bg = "white")
    rel
  }, "")
  writeLines(report_markdown(st, fig_files), file.path(dir, "report.md"))
  if (format == "docx") {
    rmarkdown::pandoc_convert("report.md", to = "docx", output = "report.docx", wd = dir,
                              options = "--standalone")
    file.copy(file.path(dir, "report.docx"), file, overwrite = TRUE)
  } else {
    rmarkdown::pandoc_convert("report.md", to = "latex", output = "report.tex", wd = dir,
                              options = "--standalone")
    zip::zip(file, c("report.tex", fig_files), root = dir)
  }
  invisible(file)
}
