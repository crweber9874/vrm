library(shiny)
library(bslib)
library(ggplot2)
if (!"package:vrm" %in% search()) library(vrm)

theme <- bs_theme(
  version = 5,
  bg = "#F6F7F9", fg = "#16202E",
  primary = "#1D3557", secondary = "#5C677D", success = "#2A9D8F",
  info = "#457B9D", warning = "#E9A23B", danger = "#C8553D",
  base_font = font_collection(font_google("Inter", local = FALSE), "system-ui", "sans-serif"),
  heading_font = font_collection(font_google("Inter Tight", wght = c(500, 700), local = FALSE),
                                 "system-ui", "sans-serif"),
  code_font = font_collection(font_google("JetBrains Mono", local = FALSE), "monospace"),
  "border-radius" = "0.65rem", "navbar-bg" = "#16202E"
)

page_head <- function(eyebrow, title, lead)
  div(class = "page-head", div(class = "eyebrow", eyebrow), h2(title), p(class = "lead", lead))

ui <- page_navbar(
  id = "tabs",
  title = span(class = "brand", span(class = "brand-mark", "VRM"), span(class = "brand-sub", "Simulator")),
  theme = theme,
  window_title = "VRM Simulator",
  fillable = FALSE,
  header = tags$head(tags$link(rel = "stylesheet", href = "simulator.css")),

  nav_panel(
    "1 · Design", value = "design", icon = icon("sliders"),
    div(class = "wrap",
      page_head("Data-generating process", "Design the truth",
                "Pick a scenario, then adjust any part of the process that generates the data."),
      layout_sidebar(
        sidebar = sidebar(
          width = 360,
          selectInput("preset", "Scenario", preset_choices, selected = "baseline"),
          uiOutput("preset_note"),
          accordion(
            open = c("Outcome", "Effects"),
            accordion_panel("Outcome", icon = icon("bullseye"),
              selectInput("family", "Outcome type", choices$family),
              conditionalPanel("input.family == 'binary' || input.family == 'ordinal'",
                selectInput("link", "Link", choices$link)),
              conditionalPanel("input.family == 'ordinal'",
                selectInput("cutpoints", "Categories and cutpoints", choices$cutpoints, selected = "-1, 0, 1")),
              selectInput("x_dist", "Focal predictor x", choices$x_dist),
              selectInput("moderator", "Moderator", choices$moderator)),
            accordion_panel("Effects", icon = icon("arrow-trend-up"),
              conditionalPanel("input.family != 'ordinal'",
                num_menu("intercept", "Intercept", c(-2, -1, 0, 0.5, 1, 2), 0)),
              num_menu("b_x", "Effect of x (b_x)", coef_values, 0.5),
              num_menu("b_z", "Effect of confounder z (b_z)", coef_values, 0),
              conditionalPanel("input.moderator == 'yes'",
                num_menu("b_m", "Effect of m (b_m)", coef_values, 0),
                num_menu("b_xm", "Interaction x:m (b_xm)", coef_values, 0))),
            accordion_panel("Complications", icon = icon("triangle-exclamation"),
              num_menu("rho_xz", "Correlation of x and z", c(-0.5, -0.3, 0, 0.1, 0.3, 0.5, 0.7, 0.9), 0),
              conditionalPanel("input.family == 'linear'",
                num_menu("sigma", "Residual SD", c(0.5, 1, 2, 4), 1),
                num_menu("hetero", "Heteroskedasticity", c(0, 0.25, 0.5, 0.75, 1), 0)),
              conditionalPanel("input.x_dist != 'binary'",
                num_menu("x_error", "Measurement error SD in x", c(0, 0.25, 0.5, 0.75, 1), 0)),
              conditionalPanel("input.family == 'count'",
                num_menu("overdispersion", "Overdispersion (alpha)", c(0, 0.25, 0.5, 1, 2), 0))),
            accordion_panel("Clustering", icon = icon("layer-group"),
              num_menu("clusters", "Number of clusters", c(0, 5, 10, 20, 30, 50, 100), 0),
              conditionalPanel("input.clusters != '0'",
                num_menu("cluster_sd", "Cluster effect SD", c(0, 0.25, 0.5, 1, 2), 0),
                num_menu("x_cluster_share", "Share of x between clusters", c(0, 0.25, 0.5, 0.75, 0.9), 0)))
          )
        ),
        layout_columns(
          col_widths = c(6, 6),
          card(card_header("The model"), div(class = "equation", verbatimTextOutput("dgp_print")),
               tableOutput("truth_table")),
          card(card_header(class = "d-flex justify-content-between align-items-center",
                           "One simulated dataset",
                           actionButton("resample", "Draw again", icon = icon("dice"),
                                        class = "btn-sm btn-outline-primary")),
               layout_columns(
                 selectInput("prev_n", "n", choices$n, selected = 400),
                 selectInput("prev_x", "x-axis", c("x (observed)" = "x", "x (true)" = "x_true", "z" = "z")),
                 selectInput("prev_col", "Colour", c("None" = "", "m" = "m", "cluster" = "cluster"))),
               plotOutput("prev_plot", height = 330))
        ),
        div(class = "next-row", actionButton("to_run", "Set up the study", icon = icon("arrow-right"),
                                             class = "btn-primary"))
      )
    )
  ),

  nav_panel(
    "2 · Run", value = "run", icon = icon("play"),
    div(class = "wrap",
      page_head("Monte Carlo", "Run the study",
                "Choose sample sizes, replications, models and standard errors."),
      layout_sidebar(
        sidebar = sidebar(
          width = 340,
          selectizeInput("n", "Sample sizes", choices$n, selected = c(100, 400), multiple = TRUE,
                         options = list(create = TRUE)),
          selectInput("reps", "Replications per sample size", choices$reps, selected = 500),
          selectizeInput("specs", "Models to compare", choices$specs, selected = "full", multiple = TRUE),
          selectizeInput("se", "Standard errors", choices$se, selected = "model", multiple = TRUE),
          selectInput("level", "Interval level", choices$level, selected = 0.95),
          num_menu("seed", "Seed", c(1, 42, 123, 2026), 2026),
          uiOutput("run_cost"),
          actionButton("run", "Run simulation", icon = icon("play"), class = "btn-success btn-lg w-100")
        ),
        uiOutput("run_boxes"),
        card(card_header(class = "d-flex justify-content-between align-items-center",
                         "Performance (Morris, White & Crowther 2019)",
                         div(selectInput("sum_cols", NULL, c("Key measures" = "key", "All, with Monte Carlo SEs" = "all"),
                                         width = "230px"))),
             DT::DTOutput("summary_table"),
             div(class = "hint", "MCSE: how much a measure would move if you reran the study. ",
                 "Coverage within about 2 MCSE of the nominal level is consistent with correct intervals.")),
        div(class = "d-flex gap-2 mt-2",
            downloadButton("dl_reps", "Replications (.csv)", class = "btn-outline-primary"),
            downloadButton("dl_sum", "Summary (.csv)", class = "btn-outline-primary")),
        div(class = "next-row", actionButton("to_plot", "Plot the results", icon = icon("arrow-right"),
                                             class = "btn-primary"))
      )
    )
  ),

  nav_panel(
    "3 · Plot", value = "plot", icon = icon("chart-area"),
    div(class = "wrap",
      page_head("Graphics", "Build the figure", "Every menu changes one part of the plot. The code below updates as you go."),
      layout_sidebar(
        sidebar = sidebar(
          width = 340,
          accordion(
            open = c("Figure", "Groups"),
            accordion_panel("Figure", icon = icon("chart-column"),
              selectInput("plot", "Figure", choices$plot),
              selectInput("term", "Coefficient", c("x", "z", "m", "x:m")),
              conditionalPanel("input.plot == 'distribution'",
                selectInput("stat", "Quantity", choices$stat),
                selectInput("geom", "Geometry", choices$geom, selected = "density")),
              conditionalPanel("input.plot == 'performance'",
                selectInput("metric", "Measure", choices$metric)),
              conditionalPanel("input.plot == 'intervals'",
                selectInput("n_intervals", "Intervals per panel", choices$n_int, selected = 50)),
              conditionalPanel("input.plot == 'power'",
                selectInput("power_target", "Target power line", choices$target, selected = 0.8))),
            accordion_panel("Groups", icon = icon("object-group"),
              selectInput("color", "Colour by", choices$group),
              selectInput("facet_row", "Facet rows by", choices$group),
              selectInput("facet_col", "Facet columns by", choices$group),
              div(class = "hint", "Groups not shown are held at their first level; the caption says which.")),
            accordion_panel("Style", icon = icon("palette"),
              selectInput("palette", "Palette", choices$palette),
              selectInput("theme_name", "Theme", choices$theme),
              selectInput("legend", "Legend", choices$legend),
              layout_columns(
                selectInput("base_size", "Font size", choices$size, selected = 12),
                selectInput("alpha", "Opacity", choices$alpha, selected = 0.5)),
              conditionalPanel("input.plot == 'pvalues' || (input.plot == 'distribution' && (input.geom == 'histogram' || input.geom == 'freqpoly'))",
                selectInput("bins", "Bins", choices$bins, selected = 40))),
            accordion_panel("Options", icon = icon("toggle-on"),
              input_switch("reference", "Reference lines", TRUE),
              input_switch("mcse", "Monte Carlo error bars", TRUE),
              input_switch("flip", "Flip axes", FALSE),
              input_switch("free_scales", "Free facet scales", FALSE),
              input_switch("interactive", "Interactive (plotly)", FALSE)),
            accordion_panel("Labels", icon = icon("font"),
              textInput("lab_title", "Title"),
              textInput("lab_x", "x-axis"),
              textInput("lab_y", "y-axis"),
              textInput("lab_caption", "Caption")),
            accordion_panel("Export", icon = icon("download"),
              layout_columns(
                selectInput("fmt", "Format", choices$format),
                selectInput("dims", "Size", choices$dims)),
              downloadButton("dl_plot", "Download figure", class = "btn-outline-primary w-100"))
          )
        ),
        card(full_screen = TRUE,
             conditionalPanel("!input.interactive", plotOutput("sim_plot", height = 560)),
             conditionalPanel("input.interactive", plotly::plotlyOutput("sim_plotly", height = 560))),
        card(card_header("Code for this figure"), div(class = "code-block", verbatimTextOutput("plot_code")))
      )
    )
  ),

  nav_panel(
    "Code", value = "code", icon = icon("code"),
    div(class = "wrap",
      page_head("Reproduce", "The whole study as an R script",
                "Design, run, summary and figure: paste into R and you get the same numbers."),
      card(card_header(class = "d-flex justify-content-between align-items-center", "simulation.R",
                       downloadButton("dl_code", "Download .R", class = "btn-sm btn-outline-primary")),
           div(class = "code-block", verbatimTextOutput("script"))))
  ),

  nav_panel(
    "Guide", value = "guide", icon = icon("circle-info"),
    div(class = "wrap",
      page_head("Reference", "What each scenario does", "Scenario notes were drafted with AI assistance; check them before teaching from them."),
      uiOutput("guide"))
  ),

  nav_spacer(),
  nav_item(input_dark_mode(id = "dark", mode = "light"))
)

server <- function(input, output, session) {
  rv <- reactiveValues(study = NULL, run_args = NULL, resample = 0)
  notify_error <- function(e) showNotification(conditionMessage(e), type = "error", duration = 8)
  num <- function(v) suppressWarnings(as.numeric(v))

  set_menu <- function(id, value) {
    value <- as.character(value)
    updateSelectizeInput(session, id, selected = value)
  }

  # Scenarios ------------------------------------------------------------------
  observeEvent(input$preset, {
    pr <- presets[[input$preset]]
    if (input$preset == "custom") return()
    d <- pr$dgp
    for (id in c("family", "link", "x_dist", "moderator", "cutpoints"))
      updateSelectInput(session, id, selected = d[[id]])
    for (id in c("intercept", "b_x", "b_z", "b_m", "b_xm", "rho_xz", "sigma", "hetero", "x_error",
                 "clusters", "cluster_sd", "x_cluster_share", "overdispersion"))
      set_menu(id, d[[id]])
    r <- pr$run
    updateSelectizeInput(session, "n", selected = as.character(r$n))
    updateSelectInput(session, "reps", selected = r$reps)
    updateSelectizeInput(session, "specs", selected = r$specs)
    updateSelectizeInput(session, "se", selected = r$se)
    updateSelectInput(session, "level", selected = r$level)
    p <- pr$plot
    for (id in c("plot", "stat", "geom", "metric", "color", "facet_row", "facet_col"))
      updateSelectInput(session, id, selected = p[[id]])
    updateSelectInput(session, "term", selected = p$term)
  }, ignoreInit = FALSE)

  output$preset_note <- renderUI({
    req(input$preset)
    div(class = "hint mb-3", icon("lightbulb"), " ", presets[[input$preset]]$note)
  })

  # Design ---------------------------------------------------------------------
  dgp_args <- reactive({
    lin <- input$family == "linear"
    mod <- input$moderator == "yes"
    G <- num(input$clusters) %||% 0
    args <- list(family = input$family, link = input$link,
                 intercept = num(input$intercept), b_x = num(input$b_x), b_z = num(input$b_z),
                 b_m = if (mod) num(input$b_m) else 0, b_xm = if (mod) num(input$b_xm) else 0,
                 x_dist = input$x_dist, rho_xz = num(input$rho_xz),
                 sigma = if (lin) num(input$sigma) else 1, hetero = if (lin) num(input$hetero) else 0,
                 x_error = if (input$x_dist != "binary") num(input$x_error) else 0,
                 clusters = G, cluster_sd = if (G > 0) num(input$cluster_sd) else 0,
                 x_cluster_share = if (G > 0) num(input$x_cluster_share) else 0,
                 overdispersion = if (input$family == "count") num(input$overdispersion) else 0,
                 cutpoints = if (input$family == "ordinal") parse_cutpoints(input$cutpoints) else c(-1, 0, 1),
                 moderator = mod)
    bad <- names(args)[vapply(args, function(v) is.numeric(v) && anyNA(v), logical(1))]
    validate(need(!length(bad), paste("Enter a number for:", paste(bad, collapse = ", "))))
    args
  })
  dgp <- reactive({
    a <- dgp_args()
    tryCatch(do.call(vrm::sim_dgp, a), error = function(e) validate(need(FALSE, conditionMessage(e))))
  })

  output$dgp_print <- renderText(paste(utils::capture.output(print(dgp())), collapse = "\n"))
  output$truth_table <- renderTable({
    g <- dgp()
    tibble::tibble(Term = c("x", "z", if (g$moderator) c("m", "x:m")),
                   `True coefficient` = c(g$b_x, g$b_z, if (g$moderator) c(g$b_m, g$b_xm)))
  }, digits = 3, striped = TRUE, spacing = "s")

  observeEvent(input$resample, rv$resample <- rv$resample + 1)
  preview <- reactive({
    rv$resample
    vrm::sim_data(dgp(), num(input$prev_n))
  })
  output$prev_plot <- renderPlot({
    d <- preview()
    xv <- input$prev_x
    col <- input$prev_col %||% NULL
    if (!is.null(col) && !col %in% names(d)) col <- NULL
    if (!is.null(col)) d[[col]] <- factor(d[[col]])
    disc_y <- !is.numeric(d$y) || length(unique(d$y)) <= 7
    yy <- if (is.factor(d$y)) as.integer(d$y) else d$y
    d$y_plot <- yy
    p <- ggplot(d, aes(.data[[xv]], .data$y_plot)) +
      (if (disc_y) geom_jitter(aes(colour = if (!is.null(col)) .data[[col]]), height = 0.12, width = 0, alpha = 0.4, size = 1.2)
       else geom_point(aes(colour = if (!is.null(col)) .data[[col]]), alpha = 0.4, size = 1.2)) +
      geom_smooth(method = if (input$family %in% c("linear", "ordinal") || length(unique(d[[xv]])) < 10) "lm" else "loess",
                  formula = y ~ x, se = FALSE, colour = "#C8553D", linewidth = 1) +
      labs(x = xv, y = if (is.factor(d$y)) "y (category)" else "y", colour = col) +
      vrm::theme_vrm(base_size = 13)
    if (!is.null(col) && nlevels(d[[col]]) > 8) p <- p + guides(colour = "none")
    p
  }, res = 110)

  # Run ------------------------------------------------------------------------
  run_args <- reactive({
    validate(need(length(input$n), "Choose at least one sample size."),
             need(length(input$specs), "Choose at least one model."),
             need(length(input$se), "Choose at least one type of standard error."))
    list(n = sort(num(input$n)), reps = num(input$reps), specs = input$specs, se = input$se,
         level = num(input$level), seed = num(input$seed))
  })
  output$run_cost <- renderUI({
    a <- run_args()
    fits <- length(a$n) * a$reps * length(a$specs)
    div(class = "hint mb-2", icon("calculator"),
        sprintf(" %s datasets, %s model fits.", format(length(a$n) * a$reps, big.mark = ","),
                format(fits, big.mark = ",")))
  })

  observeEvent(input$run, {
    tryCatch({
      a <- run_args()
      g <- dgp()
      if ("cluster" %in% a$se && !g$clusters) {
        a$se <- setdiff(a$se, "cluster")
        showNotification("Cluster-robust SEs need clusters (Design > Clustering); dropped.", type = "warning")
        if (!length(a$se)) stop("Choose another type of standard error.", call. = FALSE)
      }
      if (any(a$n < 2 * g$clusters)) stop("Every sample size must be at least twice the number of clusters.", call. = FALSE)
      total <- length(a$n) * a$reps
      st <- withProgress(message = "Simulating...", value = 0, {
        step <- max(1, total %/% 50)
        vrm::sim_study(g, n = a$n, reps = a$reps, specs = a$specs, se = a$se, level = a$level,
                       seed = a$seed, progress = function(done, tot)
                         if (done %% step == 0 || done == tot) setProgress(done / tot, detail = sprintf("%d of %d datasets", done, tot)))
      })
      rv$study <- st
      rv$run_args <- c(list(dgp = dgp_args()), list(run = a))
      terms <- unique(as.character(st$term))
      updateSelectInput(session, "term", choices = terms,
                        selected = if (isolate(input$term) %in% terms) isolate(input$term) else terms[1])
      failed <- sum(is.na(st$estimate[!duplicated(st[c("n", "rep", "spec")])]))
      if (failed) showNotification(sprintf("%d fits failed (for example an empty category) and are excluded.", failed),
                                   type = "warning", duration = 8)
    }, error = notify_error)
  })

  summ <- reactive({
    req(rv$study)
    vrm::sim_summary(rv$study)
  })
  output$run_boxes <- renderUI({
    req(rv$study)
    s <- attr(rv$study, "vrm_settings")
    layout_columns(
      fill = FALSE,
      value_box("Datasets", format(length(s$n) * s$reps, big.mark = ","), showcase = icon("database"), theme = "primary"),
      value_box("Models x SEs", sprintf("%d x %d", length(s$specs), length(s$se)), showcase = icon("cubes"), theme = "secondary"),
      value_box("Failed fits", sum(summ()$failed[!duplicated(summ()[c("n", "spec")])]),
                showcase = icon("circle-exclamation"), theme = "info"))
  })
  output$summary_table <- DT::renderDT({
    s <- summ()
    key <- c("n", "spec", "se_type", "term", "truth", "mean_estimate", "bias", "emp_se", "mean_se",
             "se_ratio", "rmse", "coverage", "reject_rate")
    if (input$sum_cols == "key") s <- s[key]
    num_cols <- names(s)[vapply(s, is.double, logical(1))]
    DT::datatable(dplyr::mutate(s, dplyr::across(dplyr::all_of(num_cols), ~ round(.x, 3))),
                  rownames = FALSE, filter = "top", class = "compact hover",
                  options = list(pageLength = 12, scrollX = TRUE, dom = "tip"))
  })
  output$dl_reps <- downloadHandler("simulation-replications.csv",
    function(file) utils::write.csv(as.data.frame(rv$study), file, row.names = FALSE))
  output$dl_sum <- downloadHandler("simulation-summary.csv",
    function(file) utils::write.csv(as.data.frame(summ()), file, row.names = FALSE))

  # Plot -----------------------------------------------------------------------
  plot_args <- reactive({
    lab <- list(title = input$lab_title, x = input$lab_x, y = input$lab_y, caption = input$lab_caption)
    lab <- lab[nzchar(unlist(lab))]
    list(plot = input$plot, term = input$term, stat = input$stat, geom = input$geom,
         metric = input$metric, color = input$color %||% NULL,
         facet_row = input$facet_row %||% NULL, facet_col = input$facet_col %||% NULL,
         palette = input$palette, theme = input$theme_name, base_size = num(input$base_size),
         alpha = num(input$alpha), bins = num(input$bins), n_intervals = num(input$n_intervals),
         reference = input$reference, mcse = input$mcse,
         power_target = if (nzchar(input$power_target %||% "")) num(input$power_target) else NULL,
         flip = input$flip, free_scales = input$free_scales, legend = input$legend,
         labs = if (length(lab)) lab else list())
  })
  sim_plot <- reactive({
    validate(need(rv$study, "Run a simulation (step 2) first."))
    a <- plot_args()
    validate(need(a$term %in% rv$study$term, "Choose a coefficient that is in the study."))
    tryCatch(do.call(vrm::plot_sim, c(list(rv$study), a)),
             error = function(e) validate(need(FALSE, conditionMessage(e))))
  })
  output$sim_plot <- renderPlot(sim_plot(), res = 110)
  output$sim_plotly <- plotly::renderPlotly(vrm::plot_interactive(sim_plot()))

  plot_code <- reactive({
    a <- plot_args()
    a <- a[c(plot_arg_sets$common, plot_arg_sets[[a$plot]])]
    code <- call_code("plot_sim", a, vrm::plot_sim, first = "study", nulls = c("color", "power_target"),
                      prefix = "p <- ")
    paste0(code, "\np", if (input$interactive) "\nplot_interactive(p)" else "")
  })
  output$plot_code <- renderText(plot_code())

  output$dl_plot <- downloadHandler(
    filename = function() paste0("simulation-", input$plot, ".", input$fmt),
    content = function(file) {
      wh <- num(strsplit(input$dims, "x")[[1]])
      ggsave(file, sim_plot(), width = wh[1], height = wh[2], dpi = 300, bg = "white",
             device = if (input$fmt == "svg") "svg" else NULL)
    })

  # Code -----------------------------------------------------------------------
  script <- reactive({
    lines <- c("# VRM Simulator export", paste("#", format(Sys.time(), "%Y-%m-%d %H:%M")), "",
               "library(vrm)", "")
    ra <- rv$run_args
    da <- if (!is.null(ra)) ra$dgp else tryCatch(dgp_args(), error = function(e) NULL)
    if (is.null(da)) return(paste(c(lines, "# Design a process in step 1."), collapse = "\n"))
    if (!isTRUE(da$moderator)) da$moderator <- NULL
    lines <- c(lines, "# Design", call_code("sim_dgp", da, vrm::sim_dgp, prefix = "dgp <- "), "dgp", "")
    if (is.null(ra)) return(paste(c(lines, "# Run a simulation in step 2."), collapse = "\n"))
    lines <- c(lines, "# Run",
               call_code("sim_study", ra$run, vrm::sim_study, first = "dgp", prefix = "study <- "),
               "sim_summary(study)", "", "# Figure", plot_code())
    paste(lines, collapse = "\n")
  })
  output$script <- renderText(script())
  output$dl_code <- downloadHandler("simulation.R", function(file) writeLines(script(), file))

  # Guide ----------------------------------------------------------------------
  output$guide <- renderUI({
    tagList(lapply(names(presets)[-1], function(k) {
      pr <- presets[[k]]
      card(card_header(pr$label), p(pr$note),
           actionButton(paste0("load_", k), "Load this scenario", class = "btn-sm btn-outline-primary"))
    }))
  })
  lapply(names(presets)[-1], function(k)
    observeEvent(input[[paste0("load_", k)]], {
      updateSelectInput(session, "preset", selected = k)
      nav_select("tabs", "design")
    }))

  observeEvent(input$to_run, nav_select("tabs", "run"))
  observeEvent(input$to_plot, nav_select("tabs", "plot"))
}

shinyApp(ui, server)
