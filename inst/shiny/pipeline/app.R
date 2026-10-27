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
  "border-radius" = "0.65rem",
  "card-border-color" = "#E4E7EC",
  "navbar-bg" = "#16202E"
)

step_header <- function(n, title, lead) {
  div(class = "step-header",
      div(class = "eyebrow", sprintf("Step %d of 6", n)),
      h2(title), p(class = "lead", lead))
}

next_button <- function(id, label = "Continue") {
  div(class = "next-row", actionButton(id, label, icon = icon("arrow-right"),
                                       class = "btn-primary btn-next"))
}

judgement_note <- function() {
  div(class = "callout",
      icon("scale-balanced"),
      span(strong("You make the call. "),
           "vrm shows the evidence and the rule of thumb it was compared against. ",
           "A flag is a prompt to look closer, not a verdict. Decide whether it matters ",
           "for your question, and record why below."))
}

save_figure_box <- function(prefix) {
  div(class = "save-box",
      textAreaInput(paste0(prefix, "_notes"), "Notes on this figure", width = "100%", rows = 3,
                    placeholder = "What does this figure show, and what should a reader take from it?"),
      actionButton(paste0(prefix, "_save"), "Save figure to report", icon = icon("bookmark"),
                   class = "btn-outline-success w-100"))
}

ui <- page_navbar(
  id = "steps",
  title = span(class = "brand", span(class = "brand-mark", "VRM"), span(class = "brand-sub", "Pipeline")),
  theme = theme,
  window_title = "VRM Pipeline",
  fillable = FALSE,
  header = tags$head(tags$link(rel = "stylesheet", href = "pipeline.css")),

  nav_panel(
    "1 · Data", value = "data", icon = icon("database"),
    div(class = "step-wrap",
      step_header(1, "Load and explore your data", "Start from a teaching dataset or upload your own file, then look before you model."),
      layout_sidebar(
        sidebar = sidebar(
          width = 320,
          radioButtons("data_src", NULL, c("Teaching dataset" = "demo", "Upload a file" = "upload")),
          conditionalPanel("input.data_src == 'demo'",
            selectInput("demo", "Dataset", stats::setNames(names(demo_data),
                                                           vapply(demo_data, `[[`, "", "label")))),
          conditionalPanel("input.data_src == 'upload'",
            fileInput("upload", "File", accept = c(".csv", ".tsv", ".txt", ".rds", ".sav", ".dta", ".xlsx", ".xls")),
            helpText("CSV, TSV, RDS, SPSS (.sav), Stata (.dta) or Excel.")),
          actionButton("load", "Load data", icon = icon("upload"), class = "btn-primary w-100"),
          uiOutput("data_source")
        ),
        layout_columns(
          fill = FALSE,
          value_box("Rows", textOutput("n_rows"), showcase = icon("table-list"), theme = "primary"),
          value_box("Variables", textOutput("n_cols"), showcase = icon("table-columns"), theme = "secondary"),
          value_box("Missing cells", textOutput("pct_miss"), showcase = icon("circle-question"), theme = "info")
        ),
        navset_card_underline(
          nav_panel("Variables", DT::DTOutput("var_table")),
          nav_panel("Preview", DT::DTOutput("data_preview")),
          nav_panel("Explore",
            layout_columns(
              col_widths = c(4, 8),
              div(
                radioButtons("ex_kind", NULL, inline = TRUE,
                             c("Variables" = "vars", "Correlation matrix" = "cor")),
                conditionalPanel("input.ex_kind == 'vars'",
                  selectInput("ex_x", "Variable", NULL),
                  selectInput("ex_y", "Against (optional)", NULL),
                  selectInput("ex_color", "Colour by (optional)", NULL)),
                helpText("Explore shows the data as currently coded, including any recodes."),
                save_figure_box("ex")),
              div(plotOutput("ex_plot", height = 440),
                  tags$details(class = "code-peek", tags$summary("Show the code"),
                               verbatimTextOutput("ex_code")))))
        ),
        next_button("to_recode")
      )
    )
  ),

  nav_panel(
    "2 · Recode", value = "recode", icon = icon("wand-magic-sparkles"),
    div(class = "step-wrap",
      step_header(2, "Recode (optional)", "Transform variables before modelling. Each recode is logged and exported."),
      layout_sidebar(
        sidebar = sidebar(
          width = 320,
          selectInput("rc_var", "Variable", NULL),
          selectInput("rc_op", "Recode", recode_ops),
          conditionalPanel("input.rc_op == 'dichot'",
            numericInput("rc_cut", "1 if value is at least", value = 0)),
          conditionalPanel("input.rc_op == 'map'",
            radioButtons("map_type", "New values are", inline = TRUE,
                         c("Numeric" = "numeric", "Categorical" = "factor", "Ordered" = "ordered")),
            helpText("Type the new value for each current value. Leave a box empty to set it to missing.",
                     "For ordered results, levels follow the order in which new values first appear."),
            uiOutput("map_ui")),
          conditionalPanel("input.rc_op == 'bin'",
            textInput("bin_breaks", "Break points (comma separated)", placeholder = "e.g. 18, 30, 45, 65, 99"),
            textInput("bin_labels", "Labels (optional)", placeholder = "e.g. 18-30, 31-45, 46-65, 66+"),
            helpText("Intervals include their upper bound, (a, b]; the lowest interval also includes its lower bound.")),
          actionButton("rc_apply", "Apply recode", icon = icon("check"), class = "btn-primary w-100"),
          actionButton("rc_reset", "Undo all recodes", icon = icon("rotate-left"), class = "btn-outline-secondary w-100 mt-2")
        ),
        layout_columns(
          col_widths = c(6, 6),
          card(card_header(textOutput("coding_title", inline = TRUE)),
               div(class = "coding-line", textOutput("coding_line")),
               tableOutput("coding_table")),
          card(card_header("Before / after"), plotOutput("rc_plot", height = 340))
        ),
        layout_columns(
          col_widths = c(7, 5),
          card(card_header("How every variable is coded now"), DT::DTOutput("coding_overview")),
          card(card_header("Recode log"), uiOutput("rc_log"))
        ),
        next_button("to_model")
      )
    )
  ),

  nav_panel(
    "3 · Model", value = "model", icon = icon("diagram-project"),
    div(class = "step-wrap",
      step_header(3, "Specify and fit a model", "Choose variable roles, then estimate with maximum likelihood (lm) or Bayesian (brms) methods."),
      layout_sidebar(
        sidebar = sidebar(
          width = 360,
          h6(class = "side-head", "Variables"),
          selectInput("outcome", "Outcome", NULL),
          selectInput("treatment", "Focal predictor (treatment)", NULL),
          selectInput("moderator", "Moderator (optional)", NULL),
          selectizeInput("controls", "Controls", NULL, multiple = TRUE),
          selectInput("weights", "Weights (optional)", NULL),
          h6(class = "side-head", "Estimation"),
          selectInput("family", "Outcome type", c("Linear (continuous)" = "linear", "Binary" = "binary",
                                                 "Ordinal" = "ordinal", "Nominal" = "nominal", "Count" = "count")),
          uiOutput("family_hint"),
          radioButtons("engine", NULL, c("Maximum likelihood" = "ml", "Bayesian (brms)" = "bayes")),
          conditionalPanel("input.family == 'binary' || input.family == 'ordinal'",
            radioButtons("link", "Link", c("Logit" = "logit", "Probit" = "probit"), inline = TRUE)),
          conditionalPanel("input.engine == 'bayes'",
            div(class = "prior-box",
              h6("Prior on coefficients"),
              selectInput("prior_type", NULL, c("Weakly informative: Normal(0, s)" = "normal",
                                                "Robust: Student-t(3, 0, s)" = "student",
                                                "brms default (flat)" = "default")),
              conditionalPanel("input.prior_type != 'default'",
                numericInput("prior_scale", "Scale s", value = 2.5, min = 0.01, step = 0.5)),
              helpText("Coefficients are on the scale of your predictors; rescale (Step 2) so the prior means something."),
              layout_columns(
                numericInput("chains", "Chains", 4, min = 1, max = 8),
                numericInput("iter", "Iterations", 2000, min = 500, step = 500)))),
          actionButton("fit", "Fit model", icon = icon("play"), class = "btn-success w-100 btn-lg")
        ),
        card(card_header("Formula"),
             div(class = "formula", textOutput("formula_preview")),
             DT::DTOutput("role_table")),
        uiOutput("fit_boxes"),
        layout_columns(
          col_widths = c(7, 5),
          card(card_header("Estimates"), DT::DTOutput("coef_table")),
          card(card_header("Coefficient plot"), plotOutput("coef_plot", height = 360))
        ),
        next_button("to_diag")
      )
    )
  ),

  nav_panel(
    "4 · Diagnose", value = "diag", icon = icon("stethoscope"),
    div(class = "step-wrap",
      step_header(4, "Diagnose & test sensitivity", "Would your conclusion survive reasonable alternative choices?"),
      judgement_note(),
      navset_card_underline(
        nav_panel("Model checks",
          div(class = "mb-3", DT::DTOutput("diag_table")),
          plotOutput("diag_plot", height = 520)),
        nav_panel("Specification curve",
          p(class = "text-muted", "Refits the model under every subset of your controls, on one common sample (lm only)."),
          layout_columns(col_widths = c(3, 3, 6),
            textInput("sc_from", "Treatment from"), textInput("sc_to", "Treatment to"),
            div(class = "pt-4", actionButton("run_sc", "Run specification curve", icon = icon("play"), class = "btn-primary"))),
          plotOutput("sc_plot", height = 520)),
        nav_panel("Omitted variables",
          p(class = "text-muted", "Cinelli & Hazlett (2020) robustness value: how strong would an unmeasured confounder need to be? (linear lm only)"),
          selectizeInput("ovb_bench", "Benchmark against observed control(s)", NULL, multiple = TRUE),
          tableOutput("ovb_table"), tableOutput("ovb_bench_table")),
        nav_panel("Prior sensitivity",
          p(class = "text-muted", "Refits a brms model with a tight Normal(0, 1) and a wide Normal(0, 10) prior."),
          actionButton("run_prior", "Run prior sensitivity", icon = icon("play"), class = "btn-primary"),
          plotOutput("prior_plot", height = 420))
      ),
      card(card_header("Your judgement"),
        textAreaInput("notes", NULL, width = "100%", rows = 4,
                      placeholder = "Which flags did you look into, what did the plots show, and why do (or don't) they change your conclusion?")),
      next_button("to_viz")
    )
  ),

  nav_panel(
    "5 · Visualize", value = "viz", icon = icon("chart-line"),
    div(class = "step-wrap",
      step_header(5, "Visualize", "Predictions and effects on the outcome scale, with uncertainty. Save the figures you want in your report."),
      layout_sidebar(
        sidebar = sidebar(
          width = 320,
          radioButtons("viz", "Figure", c("Predictions" = "pred", "Sunflower" = "sun",
                                          "Effect (contrast)" = "con", "Coefficients" = "coef")),
          conditionalPanel("input.viz == 'pred' || input.viz == 'sun' || input.viz == 'con'",
            radioButtons("average", "Predict for", c("Sample average (g-computation)" = "TRUE",
                                                     "A typical case" = "FALSE"))),
          conditionalPanel("input.viz == 'con'",
            layout_columns(textInput("con_from", "From"), textInput("con_to", "To"))),
          conditionalPanel("input.viz == 'sun'",
            radioButtons("sun_style", "Style", c("Interval" = "interval", "Lollipop" = "lollipop"), inline = TRUE),
            checkboxInput("sun_flip", "Flip axes")),
          hr(),
          textInput("lab_title", "Title"),
          textInput("lab_x", "x-axis label"),
          textInput("lab_y", "y-axis label"),
          downloadButton("dl_plot", "Download PNG", class = "btn-outline-primary w-100")
        ),
        layout_columns(
          col_widths = c(8, 4),
          card(full_screen = TRUE, card_header(textOutput("viz_title")), plotOutput("viz_plot", height = 500)),
          card(card_header("For your report"), save_figure_box("viz"))
        ),
        card(card_header("Estimates behind the figure"), DT::DTOutput("viz_table")),
        next_button("to_report", "Build the report")
      )
    )
  ),

  nav_panel(
    "6 · Report", value = "report", icon = icon("file-lines"),
    div(class = "step-wrap",
      step_header(6, "Create a report", "Your saved figures and notes, with the model and diagnostics, as a Word or LaTeX document."),
      layout_sidebar(
        sidebar = sidebar(
          width = 340,
          textInput("rep_title", "Title", value = "Analysis report"),
          textInput("rep_author", "Author"),
          textAreaInput("rep_intro", "Introduction", rows = 5,
                        placeholder = "The question, the data, and what the reader should look for."),
          checkboxGroupInput("rep_include", "Include",
                             c("Recodes" = "recodes", "Estimates table" = "estimates",
                               "Diagnostics and your judgement" = "diagnostics",
                               "R code appendix" = "code"),
                             selected = c("recodes", "estimates", "diagnostics")),
          helpText("Notes accept Markdown: **bold**, *italic*, bullet lists."),
          downloadButton("dl_docx", "Download Word (.docx)", class = "btn-primary w-100"),
          downloadButton("dl_tex", "Download LaTeX (.zip)", class = "btn-outline-primary w-100 mt-2"),
          helpText("The LaTeX download contains report.tex and a figures/ folder of PDF figures.")
        ),
        uiOutput("report_figs"),
        next_button("to_code", "See the R code")
      )
    )
  ),

  nav_panel(
    "Code", value = "code", icon = icon("code"),
    div(class = "step-wrap",
      div(class = "step-header", div(class = "eyebrow", "Reproduce"), h2("Your analysis as an R script"),
          p(class = "lead", "Everything you clicked, as code you can run, edit and hand in.")),
      card(card_header(class = "d-flex justify-content-between align-items-center", "pipeline.R",
                       downloadButton("dl_code", "Download .R", class = "btn-sm btn-outline-primary")),
           div(class = "code-block", verbatimTextOutput("code")))
    )
  ),

  nav_panel(
    "GitHub", value = "github", icon = icon("github"),
    div(class = "step-wrap",
      div(class = "step-header", div(class = "eyebrow", "Sync"), h2("Connect a GitHub repository"),
          p(class = "lead", "Pull data from your repository, and push your script, report and figures back as one commit.")),
      layout_sidebar(
        sidebar = sidebar(
          width = 340,
          uiOutput("gh_token_ui"),
          textInput("gh_repo", "Repository", placeholder = "owner/repo or a github.com URL"),
          actionButton("gh_connect", "Connect", icon = icon("plug"), class = "btn-primary w-100"),
          actionButton("gh_disconnect", "Disconnect", icon = icon("power-off"), class = "btn-outline-secondary w-100 mt-2"),
          div(class = "token-help",
            icon("shield-halved"),
            span("Use a ", tags$a("fine-grained token", href = "https://github.com/settings/personal-access-tokens/new",
                                   target = "_blank"),
                 " limited to this one repository with ", strong("Contents: Read and write"),
                 ". The token stays in this browser session only: it is never saved, logged, or written into your script or report."))
        ),
        uiOutput("gh_status"),
        layout_columns(
          col_widths = c(5, 7),
          card(card_header(icon("download"), " Pull data"),
            selectInput("gh_file", "Data file in the repository", NULL),
            actionButton("gh_pull", "Load into Step 1", icon = icon("table"), class = "btn-outline-primary w-100"),
            helpText("CSV, TSV, RDS, SPSS, Stata or Excel, up to 100 MB.")),
          card(card_header(icon("upload"), " Push this analysis"),
            layout_columns(
              selectInput("gh_branch", "Branch", NULL),
              textInput("gh_folder", "Folder in the repository", value = "vrm-analysis")),
            checkboxGroupInput("gh_include", "Include", inline = TRUE,
              c("R script" = "script", "README with figures" = "readme", "Figures (PNG)" = "figures",
                "Word report" = "docx", "LaTeX report" = "latex", "Analysis data (CSV)" = "data"),
              selected = c("script", "readme", "figures")),
            helpText(icon("triangle-exclamation"), " Only include the data if you are allowed to share it: anyone with access to the repository will see it."),
            textInput("gh_message", "Commit message", value = "Update analysis from VRM Pipeline"),
            actionButton("gh_sync", "Sync to GitHub", icon = icon("arrows-rotate"), class = "btn-success w-100 btn-lg"))
        ),
        uiOutput("gh_last")
      )
    )
  ),

  nav_spacer(),
  nav_item(uiOutput("fig_count")),
  nav_item(input_dark_mode(id = "dark", mode = "light"))
)

server <- function(input, output, session) {
  rv <- reactiveValues(raw = NULL, data = NULL, data_code = NULL, data_note = NULL,
                       renamed = FALSE, recodes = list(), fit = NULL, spec = NULL,
                       sc = NULL, prior_sens = NULL, figures = list(), fig_seq = 0)

  notify_error <- function(e) showNotification(conditionMessage(e), type = "error", duration = 8)
  none <- function(v) c("None" = "", v)

  save_figure <- function(plot, title, notes, code) {
    rv$fig_seq <- rv$fig_seq + 1
    id <- paste0("f", rv$fig_seq)
    thumb <- file.path(tempdir(), paste0("vrm-", session$token, "-", id, ".png"))
    ggplot2::ggsave(thumb, plot, width = 7, height = 4.5, dpi = 110, bg = "white")
    rv$figures[[id]] <- list(id = id, title = title, notes = notes %||% "", code = code,
                             plot = plot, thumb = thumb)
    showNotification(sprintf("Saved to report: %s (%d figure%s).", title, length(rv$figures),
                             if (length(rv$figures) == 1) "" else "s"), type = "message")
  }

  # 1. Data ----------------------------------------------------------------
  set_data <- function(d, code, note) {
      rv$data_code <- code
      rv$data_note <- note
      clean <- make.names(names(d), unique = TRUE)
      rv$renamed <- !identical(clean, names(d))
      names(d) <- clean
      rv$raw <- d
      rv$data <- d
      rv$recodes <- list()
      rv$fit <- NULL
      rv$sc <- NULL
      rv$prior_sens <- NULL
      showNotification(sprintf("Loaded %s rows and %s variables.", nrow(d), ncol(d)), type = "message")
  }

  observeEvent(input$load, {
    tryCatch({
      if (input$data_src == "demo") {
        dd <- demo_data[[input$demo]]
        set_data(dd$load(), dd$code, dd$source)
      } else {
        req(input$upload)
        set_data(read_upload(input$upload$datapath, input$upload$name),
                 upload_code(input$upload$name), paste("Uploaded file:", input$upload$name))
      }
    }, error = notify_error)
  })

  output$data_source <- renderUI({
    req(rv$data_note)
    div(class = "source-note", icon("book"), rv$data_note,
        if (rv$renamed) div(class = "mt-1", "Column names were made syntactic for R formulas."))
  })
  output$n_rows <- renderText(if (is.null(rv$data)) "-" else format(nrow(rv$data), big.mark = ","))
  output$n_cols <- renderText(if (is.null(rv$data)) "-" else ncol(rv$data))
  output$pct_miss <- renderText(if (is.null(rv$data)) "-" else sprintf("%.1f%%", 100 * mean(is.na(rv$data))))
  output$var_table <- DT::renderDT({
    req(rv$data)
    DT::datatable(var_summary(rv$data), rownames = FALSE, class = "compact hover",
                  options = list(pageLength = 10, dom = "ftp"))
  })
  output$data_preview <- DT::renderDT({
    req(rv$data)
    DT::datatable(utils::head(rv$data, 200), rownames = FALSE, class = "compact hover",
                  options = list(pageLength = 10, scrollX = TRUE, dom = "tp"))
  })

  observeEvent(rv$raw, {
    v <- names(rv$raw)
    updateSelectInput(session, "ex_x", choices = v, selected = v[1])
    updateSelectInput(session, "ex_y", choices = none(v), selected = "")
    updateSelectInput(session, "ex_color", choices = none(v), selected = "")
    updateSelectInput(session, "rc_var", choices = v, selected = v[1])
    updateSelectInput(session, "outcome", choices = v, selected = v[1])
    updateSelectInput(session, "treatment", choices = v, selected = v[min(2, length(v))])
    updateSelectInput(session, "moderator", choices = none(v), selected = "")
    updateSelectizeInput(session, "controls", choices = v, selected = character(0))
    updateSelectInput(session, "weights", choices = none(v[vapply(rv$raw, is.numeric, logical(1))]), selected = "")
  })

  explore <- reactive({
    req(rv$data)
    code <- if (input$ex_kind == "cor") {
      validate(need(sum(vapply(rv$data, is.numeric, logical(1))) >= 2, "Needs at least two numeric variables."))
      correlation_code()
    } else {
      req(input$ex_x %in% names(rv$data))
      explore_code(rv$data, input$ex_x, input$ex_y %||% NULL, input$ex_color %||% NULL)
    }
    list(code = code, plot = run_plot_code(code, rv$data),
         title = if (input$ex_kind == "cor") "Correlation matrix of numeric variables"
                 else if (nzchar(input$ex_y %||% "")) paste(input$ex_y, "by", input$ex_x)
                 else paste("Distribution of", input$ex_x))
  })
  output$ex_plot <- renderPlot(explore()$plot + plot_theme(), res = 110)
  output$ex_code <- renderText(explore()$code)
  observeEvent(input$ex_save, {
    tryCatch({
      e <- explore()
      save_figure(e$plot + plot_theme(), e$title, input$ex_notes, e$code)
      updateTextAreaInput(session, "ex_notes", value = "")
    }, error = notify_error)
  })

  # 2. Recode ----------------------------------------------------------------
  rc_x <- reactive({
    req(rv$data, input$rc_var %in% names(rv$data))
    rv$data[[input$rc_var]]
  })
  observeEvent(input$rc_var, {
    x <- rc_x()
    if (is.numeric(x)) updateNumericInput(session, "rc_cut", value = signif(stats::median(x, na.rm = TRUE), 3))
    updateRadioButtons(session, "map_type", selected = if (is.ordered(x)) "ordered"
                       else if (is.numeric(x)) "numeric" else "factor")
  })

  output$map_ui <- renderUI({
    x <- rc_x()
    vals <- current_values(x)
    if (length(vals) > max_map_values)
      return(div(class = "hint", sprintf("%d distinct values: too many to map one by one. Use 'Cut into bins'.", length(vals))))
    div(class = "map-grid",
        div(class = "map-head", "Current"), div(class = "map-head", "New"),
        unlist(lapply(seq_along(vals), function(i) list(
          div(class = "map-from", as.character(vals[i])),
          textInput(paste0("map_", i), NULL, value = as.character(vals[i]), width = "100%"))),
          recursive = FALSE))
  })

  rc_opts <- function(x) {
    switch(input$rc_op,
      dichot = list(cut = input$rc_cut),
      map = {
        vals <- current_values(x)
        if (length(vals) > max_map_values) stop("Too many distinct values to map; use 'Cut into bins'.", call. = FALSE)
        to <- vapply(seq_along(vals), function(i) input[[paste0("map_", i)]] %||% "", "")
        list(from = as.character(vals), to = to, type = input$map_type)
      },
      bin = list(breaks = parse_numbers(input$bin_breaks), labels = parse_labels(input$bin_labels)),
      list())
  }

  observeEvent(input$rc_apply, {
    req(rv$data, input$rc_var)
    tryCatch({
      v <- input$rc_var
      before <- rv$data[[v]]
      opts <- rc_opts(before)
      after <- apply_recode(before, input$rc_op, opts)
      newly_missing <- sum(is.na(after)) - sum(is.na(before))
      if (newly_missing > 0)
        showNotification(sprintf("%d value(s) of %s are now missing.", newly_missing, v), type = "warning")
      rv$data[[v]] <- after
      rv$recodes <- c(rv$recodes, list(list(var = v, op = input$rc_op,
                                            code = recode_code(v, input$rc_op, opts, before))))
      rv$fit <- NULL
    }, error = notify_error)
  })
  observeEvent(input$rc_reset, {
    rv$data <- rv$raw
    rv$recodes <- list()
    rv$fit <- NULL
  })

  output$coding_title <- renderText(paste("Current coding:", input$rc_var))
  output$coding_line <- renderText(coding_summary(rc_x()))
  output$coding_table <- renderTable(coding_table(rc_x()), striped = TRUE, spacing = "s", width = "100%")
  output$coding_overview <- DT::renderDT({
    req(rv$data)
    recoded <- unique(vapply(rv$recodes, `[[`, "", "var"))
    tab <- tibble::tibble(Variable = names(rv$data),
                          Coding = vapply(rv$data, coding_summary, ""),
                          Recoded = ifelse(names(rv$data) %in% recoded, "yes", ""))
    DT::datatable(tab, rownames = FALSE, class = "compact hover", options = list(dom = "tp", pageLength = 8))
  })
  output$rc_log <- renderUI({
    if (!length(rv$recodes)) return(p(class = "text-muted", "No recodes yet."))
    tags$ol(class = "rc-log", lapply(rv$recodes, function(r)
      tags$li(strong(r$var), ": ", names(recode_ops)[recode_ops == r$op], code(r$code))))
  })
  output$rc_plot <- renderPlot({
    v <- input$rc_var
    now <- rc_x()
    was <- if (any(vapply(rv$recodes, function(r) r$var == v, logical(1)))) rv$raw[[v]] else now
    show <- function(x, title) {
      d <- tibble::tibble(x = x)
      p <- if (is.numeric(x) && length(unique(stats::na.omit(x))) > 10)
        ggplot(d, aes(.data$x)) + geom_histogram(bins = 30, fill = "#1D3557", alpha = 0.8)
      else ggplot(d, aes(factor(.data$x))) + geom_bar(fill = "#1D3557", alpha = 0.8)
      p + labs(title = title, x = v, y = NULL) + plot_theme()
    }
    patchwork::wrap_plots(show(was, "Original"), show(now, "Current"), ncol = 1)
  }, res = 100)

  # 3. Model -----------------------------------------------------------------
  spec <- reactive({
    req(rv$data, input$outcome, input$treatment)
    list(outcome = input$outcome, treatment = input$treatment,
         moderator = input$moderator %||% NULL,
         controls = setdiff(input$controls, c(input$outcome, input$treatment, input$moderator)) %||% NULL,
         weights = input$weights %||% NULL)
  })

  output$formula_preview <- renderText({
    s <- spec()
    validate(need(s$outcome != s$treatment, "Outcome and focal predictor must differ."))
    deparse1(vrm::vrm_formula(s$outcome, s$treatment, s$moderator, s$controls))
  })
  output$role_table <- DT::renderDT({
    s <- spec()
    vars <- c(s$outcome, s$treatment, s$moderator, s$controls, s$weights)
    roles <- c("Outcome", "Focal predictor", if (!is.null(s$moderator)) "Moderator",
               rep("Control", length(s$controls)), if (!is.null(s$weights)) "Weights")
    tab <- tibble::tibble(Role = roles, Variable = vars,
                          Coding = vapply(vars, function(v) coding_summary(rv$data[[v]]), ""))
    DT::datatable(tab, rownames = FALSE, class = "compact", options = list(dom = "t", pageLength = 50))
  })

  last_suggestion <- reactiveVal(NULL)
  observe({
    req(rv$data, spec()$outcome %in% names(rv$data))
    sug <- paste(spec()$outcome, suggest_family(rv$data[[spec()$outcome]]))
    if (!identical(sug, isolate(last_suggestion()))) {
      last_suggestion(sug)
      updateSelectInput(session, "family", selected = suggest_family(rv$data[[spec()$outcome]]))
    }
  })
  output$family_hint <- renderUI({
    req(rv$data, spec()$outcome %in% names(rv$data))
    y <- rv$data[[spec()$outcome]]
    div(class = "hint", icon("lightbulb"),
        sprintf(" %s is %s with %d distinct values; suggested: %s.",
                spec()$outcome, var_type(y), length(unique(stats::na.omit(y))), suggest_family(y)))
  })

  observeEvent(input$fit, {
    s <- spec()
    if (s$outcome == s$treatment) return(showNotification("Outcome and focal predictor must differ.", type = "error"))
    prior <- if (input$engine == "bayes") prior_string(input$prior_type, input$prior_scale)
    args <- c(list(data = rv$data, outcome = s$outcome, treatment = s$treatment,
                   moderator = s$moderator, controls = s$controls, family = input$family,
                   engine = input$engine, link = input$link, weights = s$weights, quiet = TRUE),
              if (input$engine == "bayes")
                c(list(chains = input$chains, iter = input$iter, cores = input$chains, refresh = 0),
                  if (!is.null(prior)) list(prior = brms::set_prior(prior, class = "b"))))
    msgs <- character(0)
    fit <- withProgress(
      message = if (input$engine == "bayes") "Compiling and sampling (this can take a minute)..." else "Fitting...",
      tryCatch(withCallingHandlers(do.call(vrm::fit_model, args),
                                   message = function(m) { msgs <<- c(msgs, conditionMessage(m)); invokeRestart("muffleMessage") }),
               error = function(e) { notify_error(e); NULL }))
    for (m in msgs) showNotification(trimws(m), type = "warning", duration = 8)
    rv$fit <- fit
    rv$spec <- c(s, list(family = input$family, engine = input$engine, link = input$link,
                         prior = prior, chains = input$chains, iter = input$iter))
    rv$sc <- NULL
    rv$prior_sens <- NULL
    if (!is.null(fit)) {
      d <- attr(fit, "vrm")$data[[s$treatment]]
      cd <- contrast_defaults(d)
      for (id in c("con", "sc")) {
        updateTextInput(session, paste0(id, "_from"), value = as.character(cd[1]))
        updateTextInput(session, paste0(id, "_to"), value = as.character(cd[2]))
      }
      updateSelectizeInput(session, "ovb_bench", choices = s$controls)
    }
  })

  fit <- reactive({
    validate(need(rv$fit, "Fit a model in Step 3 first."))
    rv$fit
  })
  sample_info <- reactive(attr(fit(), "vrm")$sample)

  output$fit_boxes <- renderUI({
    req(rv$fit)
    s <- sample_info()
    layout_columns(
      fill = FALSE,
      value_box("Observations used", format(s$n_obs, big.mark = ","), showcase = icon("users"), theme = "primary"),
      value_box("Dropped (missing)", format(s$n_miss, big.mark = ","), showcase = icon("user-slash"),
                theme = if (s$n_miss > 0) "warning" else "secondary"),
      value_box("Model", paste(rv$spec$family, "/", rv$spec$engine), showcase = icon("cube"), theme = "info"))
  })
  estimates <- reactive({
    t <- vrm::tidy_model(fit())
    dplyr::mutate(t, dplyr::across(c("estimate", "se", "lower", "upper"), ~ round(.x, 3)),
                  p = signif(.data$p, 3))[c("term", "estimate", "se", "lower", "upper", "p")]
  })
  output$coef_table <- DT::renderDT(
    DT::datatable(estimates(), rownames = FALSE, class = "compact hover",
                  options = list(dom = "tp", pageLength = 12, scrollX = TRUE)))
  coef_plot <- reactive({
    t <- vrm::tidy_model(fit())
    vrm::gg_coef(t[!startsWith(t$term, "cut:"), ]) + plot_theme()
  })
  output$coef_plot <- renderPlot(coef_plot(), res = 110)

  # 4. Diagnose --------------------------------------------------------------
  diagnosis <- reactive(vrm::diagnose_model(fit()))
  output$diag_table <- DT::renderDT({
    ck <- diagnosis()$checks
    DT::datatable(ck, rownames = FALSE, class = "compact", options = list(dom = "t")) |>
      DT::formatStyle("flag", target = "row",
                      backgroundColor = DT::styleEqual(c(TRUE, FALSE), c("#FCEFE3", "transparent")))
  })
  output$diag_plot <- renderPlot(plot(diagnosis()), res = 110)

  observeEvent(input$run_sc, {
    s <- rv$spec
    tryCatch({
      if (is.null(rv$fit)) stop("Fit a model in Step 3 first.")
      if (s$engine != "ml") stop("Specification curves use maximum likelihood here; refit with that engine.")
      if (!s$family %in% c("linear", "binary", "count")) stop("Specification curves support linear, binary and count outcomes.")
      if (!length(s$controls)) stop("Add at least one control in Step 3.")
      if (!is.numeric(rv$data[[s$treatment]])) stop("The focal predictor must be numeric for a specification curve.")
      rv$sc <- withProgress(message = "Fitting every specification...",
        vrm::spec_curve(rv$data, s$outcome, s$treatment, controls = s$controls,
                        values = as.numeric(c(input$sc_from, input$sc_to)),
                        family = s$family, link = s$link, weights = s$weights))
    }, error = notify_error)
  })
  output$sc_plot <- renderPlot({
    validate(need(rv$sc, "Press 'Run specification curve'."))
    vrm::plot_spec_curve(rv$sc)
  }, res = 110)

  ovb <- reactive({
    s <- rv$spec
    validate(need(s$engine == "ml" && s$family == "linear", "Available for linear models estimated by maximum likelihood."),
             need(is.numeric(attr(fit(), "vrm")$data[[s$treatment]]), "The focal predictor must be numeric."))
    bench <- intersect(input$ovb_bench, names(stats::coef(fit())))
    vrm::sensitivity_ovb(fit(), s$treatment, benchmark = if (length(bench)) bench)
  })
  output$ovb_table <- renderTable(ovb(), digits = 3)
  output$ovb_bench_table <- renderTable(attr(ovb(), "benchmarks"), digits = 3)

  observeEvent(input$run_prior, {
    tryCatch({
      if (is.null(rv$fit) || rv$spec$engine != "bayes") stop("Fit a Bayesian (brms) model in Step 3 first.")
      rv$prior_sens <- withProgress(message = "Refitting under two priors...",
        vrm::sensitivity_prior(rv$fit, list(
          `Normal(0, 1)`  = brms::set_prior("normal(0, 1)", class = "b"),
          `Normal(0, 10)` = brms::set_prior("normal(0, 10)", class = "b"))))
    }, error = notify_error)
  })
  output$prior_plot <- renderPlot({
    validate(need(rv$prior_sens, "Press 'Run prior sensitivity' (brms models only)."))
    vrm::gg_coef(rv$prior_sens, color = "prior") + plot_theme()
  }, res = 110)

  # 5. Visualize -------------------------------------------------------------
  viz <- reactive({
    f <- fit()
    s <- rv$spec
    d <- attr(f, "vrm")$data
    avg <- as.logical(input$average)
    tv <- grid_values(d[[s$treatment]])
    at <- stats::setNames(list(tv$values), s$treatment)
    at_code <- sprintf("%s = %s", s$treatment, tv$code)
    if (!is.null(s$moderator)) {
      mv <- mod_values(d[[s$moderator]])
      at[[s$moderator]] <- mv
      at_code <- c(at_code, sprintf("%s = %s", s$moderator, deparse1(mv)))
    }
    at_str <- paste0("list(", paste(at_code, collapse = ", "), ")")
    avg_str <- if (avg) "" else ", average = FALSE"

    switch(input$viz,
      coef = list(plot = coef_plot(), table = vrm::tidy_model(f), title = "Coefficients",
                  code = "gg_coef(fit)"),
      pred = {
        p <- vrm::predict_at(f, at, average = avg)
        list(plot = vrm::plot_predictions(p), table = p, title = "Predicted outcome",
             code = sprintf("pred <- predict_at(fit, at = %s%s)\nplot_predictions(pred)", at_str, avg_str))
      },
      sun = {
        p <- vrm::predict_at(f, at, average = avg)
        pl <- withCallingHandlers(
          vrm::plot_sunflower(p, style = input$sun_style, flip = input$sun_flip),
          message = function(m) { showNotification(trimws(conditionMessage(m)), type = "warning"); invokeRestart("muffleMessage") })
        list(plot = pl, table = p, title = "Predictions over the respondents behind them",
             code = sprintf("pred <- predict_at(fit, at = %s%s)\nplot_sunflower(pred%s%s)", at_str, avg_str,
                            if (input$sun_style != "interval") ", style = \"lollipop\"" else "",
                            if (input$sun_flip) ", flip = TRUE" else ""))
      },
      con = {
        x <- d[[s$treatment]]
        vals <- c(input$con_from, input$con_to)
        if (is.numeric(x)) vals <- as.numeric(vals)
        validate(need(!anyNA(vals) && all(vals != ""), "Enter the two values to compare."))
        mod_at <- if (!is.null(s$moderator)) at[s$moderator] else list()
        cn <- vrm::contrast_at(f, s$treatment, vals, at = mod_at, average = avg)
        list(plot = vrm::plot_contrasts(cn), table = cn,
             title = sprintf("Effect of %s: %s to %s", s$treatment, vals[1], vals[2]),
             code = sprintf("eff <- contrast_at(fit, treatment = %s, values = %s%s%s)\nplot_contrasts(eff)",
                            deparse1(s$treatment), deparse1(vals),
                            if (length(mod_at)) sprintf(", at = list(%s = %s)", s$moderator, deparse1(mod_at[[1]])) else "",
                            avg_str))
      })
  })

  viz_labs <- reactive({
    labs <- list(title = input$lab_title %||% NULL, x = input$lab_x %||% NULL, y = input$lab_y %||% NULL)
    labs[!vapply(labs, is.null, logical(1))]
  })
  final_plot <- reactive({
    p <- viz()$plot + plot_theme()
    if (length(viz_labs())) p <- p + do.call(ggplot2::labs, viz_labs())
    p
  })
  output$viz_title <- renderText(viz()$title)
  output$viz_plot <- renderPlot(final_plot(), res = 110)
  output$viz_table <- DT::renderDT({
    t <- viz()$table
    num <- names(t)[vapply(t, is.double, logical(1))]
    DT::datatable(dplyr::mutate(t, dplyr::across(dplyr::all_of(num), ~ round(.x, 3))),
                  rownames = FALSE, class = "compact hover", options = list(dom = "tp", pageLength = 8, scrollX = TRUE))
  })
  output$dl_plot <- downloadHandler(
    filename = function() paste0("vrm-", input$viz, ".png"),
    content = function(file) ggplot2::ggsave(file, final_plot(), width = 8, height = 5.5, dpi = 300, bg = "white"))
  observeEvent(input$viz_save, {
    tryCatch({
      v <- viz()
      code <- v$code
      if (length(viz_labs()))
        code <- paste0(code, " +\n  labs(", paste(sprintf("%s = %s", names(viz_labs()),
                                                         vapply(viz_labs(), deparse1, "")), collapse = ", "), ")")
      save_figure(final_plot(), input$lab_title %||% v$title, input$viz_notes, code)
      updateTextAreaInput(session, "viz_notes", value = "")
    }, error = notify_error)
  })

  # 6. Report ----------------------------------------------------------------
  output$fig_count <- renderUI({
    n <- length(rv$figures)
    actionLink("go_report", span(class = "fig-pill", icon("bookmark"), sprintf(" %d saved", n)))
  })
  observeEvent(input$go_report, nav_select("steps", "report"))

  output$report_figs <- renderUI({
    if (!length(rv$figures))
      return(card(card_body(class = "text-center text-muted py-5",
        icon("images", class = "fa-2x mb-3"),
        p("No figures saved yet. Use ", strong("Save figure to report"), " in Explore (Step 1) or Visualize (Step 5)."))))
    tagList(lapply(seq_along(rv$figures), function(i) {
      f <- rv$figures[[i]]
      card(class = "fig-card",
        card_header(class = "d-flex justify-content-between align-items-center",
          span(sprintf("Figure %d · %s", i, f$title)),
          tags$button(class = "btn btn-sm btn-outline-danger", icon("trash"), " Remove",
                      onclick = sprintf("Shiny.setInputValue('fig_remove', '%s', {priority: 'event'})", f$id))),
        layout_columns(col_widths = c(7, 5),
          imageOutput(paste0("thumb_", f$id), height = "auto"),
          textAreaInput(paste0("fignote_", f$id), "Notes", rows = 7, width = "100%",
                        value = isolate(input[[paste0("fignote_", f$id)]]) %||% f$notes)))
    }))
  })
  observe({
    for (f in rv$figures) local({
      ff <- f
      output[[paste0("thumb_", ff$id)]] <- renderImage(
        list(src = ff$thumb, contentType = "image/png", width = "100%", alt = ff$title), deleteFile = FALSE)
    })
  })
  observeEvent(input$fig_remove, {
    rv$figures[[input$fig_remove]] <- NULL
  })

  report_state <- reactive({
    figs <- lapply(rv$figures, function(f) {
      f$notes <- input[[paste0("fignote_", f$id)]] %||% f$notes
      f
    })
    st <- list(title = input$rep_title, author = input$rep_author, intro = input$rep_intro,
               include = input$rep_include, figures = unname(figs),
               data_note = rv$data_note, n_rows = nrow(rv$data %||% data.frame()),
               n_cols = ncol(rv$data %||% data.frame()),
               recodes = vapply(rv$recodes, `[[`, "", "code"),
               judgement = input$notes, script = script())
    if (!is.null(rv$fit)) {
      smp <- attr(rv$fit, "vrm")$sample
      st$model <- list(family = rv$spec$family, engine = rv$spec$engine, prior = rv$spec$prior,
                       formula = deparse1(attr(rv$fit, "vrm")$formula),
                       n_obs = smp$n_obs, n_miss = smp$n_miss, estimates = estimates())
      st$checks <- diagnosis()$checks
    }
    st
  })
  report_download <- function(format) {
    function(file) {
      withProgress(message = "Building the report...",
                   tryCatch(build_report(report_state(), format, file),
                            error = function(e) { notify_error(e); stop(e) }))
    }
  }
  output$dl_docx <- downloadHandler(filename = function() "vrm-report.docx", content = report_download("docx"))
  output$dl_tex <- downloadHandler(filename = function() "vrm-report-latex.zip", content = report_download("latex"))

  # Code ---------------------------------------------------------------------
  script <- reactive({
    sec <- function(title) c("", paste0("# ", title, " ", strrep("-", max(0, 70 - nchar(title)))))
    lines <- c("# VRM Pipeline export", paste("#", format(Sys.time(), "%Y-%m-%d %H:%M")), "",
               "library(vrm)", "library(ggplot2)")
    if (!is.null(rv$data_code))
      lines <- c(lines, sec("Data"), paste("#", rv$data_note), rv$data_code,
                 if (rv$renamed) "names(data) <- make.names(names(data), unique = TRUE)")
    if (length(rv$recodes))
      lines <- c(lines, sec("Recodes"), vapply(rv$recodes, `[[`, "", "code"))
    if (!is.null(rv$fit)) {
      lines <- c(lines, sec("Model"), fit_code(rv$spec), "tidy_model(fit)",
                 sec("Diagnostics and sensitivity"), "dx <- diagnose_model(fit)", "dx", "plot(dx)")
      if (!is.null(rv$sc))
        lines <- c(lines, sprintf("sc <- spec_curve(data, %s, %s, controls = %s, values = %s, family = %s)",
                                  deparse1(rv$spec$outcome), deparse1(rv$spec$treatment),
                                  deparse1(rv$spec$controls),
                                  deparse1(as.numeric(c(input$sc_from, input$sc_to))),
                                  deparse1(rv$spec$family)), "plot_spec_curve(sc)")
      if (nzchar(input$notes %||% ""))
        lines <- c(lines, "", "# My judgement:", paste("#", strwrap(input$notes, 76)))
    }
    if (length(rv$figures)) {
      lines <- c(lines, sec("Saved figures"))
      for (i in seq_along(rv$figures)) {
        f <- rv$figures[[i]]
        notes <- input[[paste0("fignote_", f$id)]] %||% f$notes
        lines <- c(lines, "", sprintf("# Figure %d: %s", i, f$title),
                   if (nzchar(notes)) paste("#", strwrap(notes, 76)), f$code)
      }
    }
    paste(lines, collapse = "\n")
  })
  output$code <- renderText(script())
  output$dl_code <- downloadHandler(filename = "pipeline.R", content = function(file) writeLines(script(), file))

  # GitHub -------------------------------------------------------------------
  gh <- reactiveValues(token = NULL, info = NULL, files = NULL, synced = character(0), last = NULL)
  is_local <- reactive(isTRUE(session$clientData$url_hostname %in% c("127.0.0.1", "localhost")))
  env_token <- function() Sys.getenv("GITHUB_PAT", Sys.getenv("GITHUB_TOKEN", ""))

  output$gh_token_ui <- renderUI({
    tagList(
      if (is_local() && nzchar(env_token()))
        checkboxInput("gh_use_env", "Use the GITHUB_PAT from this computer", value = TRUE),
      conditionalPanel("!input.gh_use_env",
        passwordInput("gh_token", "Personal access token", placeholder = "github_pat_...")))
  })
  current_token <- function() {
    need <- c("httr2", "openssl")[!vapply(c("httr2", "openssl"), requireNamespace, logical(1), quietly = TRUE)]
    if (length(need)) stop("GitHub sync needs: ", paste(need, collapse = ", "), ". Install with install.packages().", call. = FALSE)
    tok <- if (is_local() && isTRUE(input$gh_use_env) && nzchar(env_token())) env_token() else input$gh_token
    if (!nzchar(trimws(tok %||% ""))) stop("Enter a personal access token.", call. = FALSE)
    trimws(tok)
  }

  refresh_files <- function() {
    r <- gh$info
    head <- gh_head(gh$token, r, input$gh_branch %||% r$default_branch)
    tr <- gh_tree(gh$token, r, head$tree)
    gh$files <- tr
    data_files <- tr$path[tolower(tools::file_ext(tr$path)) %in% data_extensions]
    updateSelectInput(session, "gh_file", choices = data_files)
  }

  observeEvent(input$gh_connect, {
    tryCatch({
      tok <- current_token()
      info <- withProgress(message = "Connecting to GitHub...", gh_connect(tok, input$gh_repo))
      gh$token <- tok
      gh$info <- info
      gh$synced <- character(0)
      updateSelectInput(session, "gh_branch", choices = info$branches, selected = info$default_branch)
      updateTextInput(session, "gh_token", value = "")
      if (!info$can_push)
        showNotification("Connected read-only: this token cannot push to the repository.", type = "warning", duration = 8)
    }, error = notify_error)
  })
  observeEvent(input$gh_branch, {
    req(gh$token, nzchar(input$gh_branch))
    tryCatch(refresh_files(), error = notify_error)
  })
  observeEvent(input$gh_disconnect, {
    gh$token <- NULL; gh$info <- NULL; gh$files <- NULL; gh$synced <- character(0); gh$last <- NULL
    updateSelectInput(session, "gh_file", choices = character(0))
    updateSelectInput(session, "gh_branch", choices = character(0))
    showNotification("Disconnected. The token has been cleared from this session.", type = "message")
  })

  output$gh_status <- renderUI({
    if (is.null(gh$info))
      return(div(class = "gh-status off", icon("circle"), " Not connected"))
    i <- gh$info
    div(class = "gh-status on", icon("circle-check"), " Connected to ",
        tags$a(i$full, href = i$url, target = "_blank"),
        span(class = "badge bg-secondary ms-2", if (i$private) "private" else "public"),
        span(class = paste("badge ms-1", if (i$can_push) "bg-success" else "bg-warning"),
             if (i$can_push) "can push" else "read-only"))
  })

  observeEvent(input$gh_pull, {
    tryCatch({
      if (is.null(gh$token)) stop("Connect to a repository first.", call. = FALSE)
      req(input$gh_file)
      f <- gh$files[gh$files$path == input$gh_file, ]
      if (isTRUE(f$size > 100e6)) stop("Files over 100 MB cannot be downloaded through the API.", call. = FALSE)
      dest <- file.path(tempfile("vrm-pull-"), basename(f$path))
      dir.create(dirname(dest))
      withProgress(message = "Downloading...", gh_download(gh$token, gh$info, f$sha, dest))
      d <- read_upload(dest, f$path)
      set_data(d, paste0(upload_code(f$path), sprintf("  # run from the root of %s (%s)", gh$info$full, input$gh_branch)),
               sprintf("GitHub: %s/%s (branch %s)", gh$info$full, f$path, input$gh_branch))
      nav_select("steps", "data")
    }, error = notify_error)
  })

  run_sync <- function(overwrite = FALSE) {
    tryCatch({
      if (is.null(gh$token)) stop("Connect to a repository first.", call. = FALSE)
      if (!gh$info$can_push) stop("This token cannot push. It needs Contents: Read and write.", call. = FALSE)
      if (!length(input$gh_include)) stop("Choose at least one item to include.", call. = FALSE)
      folder <- gsub("^/+|/+$", "", trimws(input$gh_folder %||% ""))
      if (grepl("\\.\\.|[^A-Za-z0-9_./-]", folder))
        stop("Use letters, numbers, '-', '_' and '/' in the folder name.", call. = FALSE)
      res <- withProgress(message = "Syncing to GitHub...", {
        files <- stage_outputs(report_state(), folder, input$gh_include, script(),
                               data = if ("data" %in% input$gh_include) rv$data)
        gh_push(gh$token, gh$info, input$gh_branch, files, input$gh_message %||% "Update analysis",
                last_synced = gh$synced, overwrite = overwrite)
      })
      if (res$status == "conflict") {
        bad <- res$plan$path[res$plan$status == "conflict"]
        showModal(modalDialog(
          title = "These files changed on GitHub",
          p("These files were changed on GitHub since your last sync, or existed before you first synced:"),
          tags$ul(lapply(bad, function(x) tags$li(code(x)))),
          p("Overwriting replaces them with your versions. Their previous versions stay in the repository's history.",
            " To keep both, cancel and choose a different folder."),
          footer = tagList(modalButton("Cancel"),
                           actionButton("gh_overwrite", "Overwrite these files", class = "btn-danger"))))
        return(invisible())
      }
      if (res$status == "unchanged") {
        showNotification("Nothing to sync: GitHub already has these exact files.", type = "message")
      } else {
        gh$synced <- c(gh$synced[setdiff(names(gh$synced), names(res$synced))], res$synced)
        gh$last <- list(url = res$url, time = format(Sys.time(), "%H:%M"),
                        changed = res$plan[res$plan$status != "unchanged", ])
        showNotification("Synced to GitHub.", type = "message")
      }
      refresh_files()
    }, error = notify_error)
  }
  observeEvent(input$gh_sync, run_sync())
  observeEvent(input$gh_overwrite, { removeModal(); run_sync(overwrite = TRUE) })

  output$gh_last <- renderUI({
    req(gh$last)
    l <- gh$last
    card(card_header(icon("code-commit"), sprintf(" Last sync at %s", l$time)),
         p(tags$a("View the commit on GitHub", href = l$url, target = "_blank")),
         tags$ul(class = "sync-list", lapply(seq_len(nrow(l$changed)), function(i)
           tags$li(span(class = paste("badge me-2", if (l$changed$status[i] == "new") "bg-success" else "bg-info"),
                        l$changed$status[i]), code(l$changed$path[i])))))
  })

  # Navigation ---------------------------------------------------------------
  steps <- c(to_recode = "recode", to_model = "model", to_diag = "diag",
             to_viz = "viz", to_report = "report", to_code = "code")
  lapply(names(steps), function(id) observeEvent(input[[id]], nav_select("steps", steps[[id]])))
}

shinyApp(ui, server)
