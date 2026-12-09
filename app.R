# GTLab: a Generalizability Theory toolkit and Shiny application in R (Asst. Prof. Anusorn Koedsri)
# Re-implementation EduG software from the published method (EduG User Guide, Cardinet-Tourneur, Brennan).
# Run:  double-click Run-EduG.command (macOS) / Run-GTLab.bat (Windows)   or   Rscript launch.R
library(shiny)
for (f in c("R/gtheory.R", "R/helpers.R", "R/agreement.R", "R/interpret.R", "R/about.R")) source(f, local = TRUE, encoding = "UTF-8")

read_setup <- function(dir) { kv <- strsplit(readLines(file.path(dir, "setup.txt"), warn = FALSE), "=", fixed = TRUE)
  setNames(lapply(kv, function(x) gsub("\\|", "\n", paste(x[-1], collapse = "="))), vapply(kv, `[`, "", 1)) }
ex_dirs <- list.dirs("examples", recursive = FALSE)

R_ <- function(name, label, n, parent = "", type = "random", N = NULL) list(name = name, label = label, n = n, parent = parent, type = type, N = N %||% n * 2)
TEMPLATES <- list(
  pxi   = list(R_("Persons", "P", 20), R_("Items", "I", 10)),
  pxir  = list(R_("Persons", "P", 20), R_("Items", "I", 10), R_("Raters", "R", 3)),
  pxio  = list(R_("Persons", "P", 20), R_("Items", "I", 6), R_("Occasions", "O", 2)),
  pxtr  = list(R_("Persons", "P", 10), R_("Tasks", "T", 3), R_("Raters", "R", 4, parent = "2")),
  psxi  = list(R_("Schools", "S", 8), R_("Persons", "P", 6, parent = "1"), R_("Items", "I", 5)),
  blank = list(R_("Persons", "P", 20))
)
TEMPLATE_GOAL <- list(pxi = "P", pxir = "P", pxio = "P", pxtr = "P", psxi = c("S", "P"), blank = "P")
TEMPLATE_CHOICES <- c("Choose a template to start from…" = "",
  "Persons × Items (one test, everyone answers every item)" = "pxi",
  "Persons × Items × Raters (every rater scores every answer)" = "pxir",
  "Persons × Items × Occasions (repeated testing)" = "pxio",
  "Persons × Tasks, with different Raters in each Task" = "pxtr",
  "Persons within Schools × Items" = "psxi",
  "Blank (one facet, add the rest yourself)" = "blank")

css <- "
.gt-card{border:1px solid #ddd;border-radius:10px;padding:16px 20px;margin-bottom:14px;background:#fff}
.gt-banner{background:#fff4d6;border:1px solid #e8c46a;border-radius:8px;padding:8px 14px;margin:8px 0 12px 0}
.gt-ok{background:#e6f4ea;border:1px solid #9bd0a8;border-radius:8px;padding:8px 14px;margin:8px 0}
.gt-bad{background:#fdecea;border:1px solid #f0a8a2;border-radius:8px;padding:8px 14px;margin:8px 0}
.gt-wait{background:#f1f1f1;border:1px solid #ddd;border-radius:8px;padding:8px 14px;margin:8px 0}
.gt-summary{background:#f4f7fb;border-radius:8px;padding:10px 14px;margin:10px 0}
.gt-metric{background:#f3f3f3;border-radius:8px;padding:10px 14px;text-align:left}
.gt-metric .v{font-size:30px;font-weight:600}
.gt-metric .l{font-size:13px;color:#555}
.gt-hdr{font-size:12px;color:#666;margin-bottom:0}
.gt-row .form-group{margin-bottom:6px}
"

ui <- fluidPage(
  tags$head(tags$style(HTML(css))),
  titlePanel(div(h2(APP_FULL, style = "margin-bottom:2px;"),
                 div(APP_AUTHOR, style = "font-size:16px;"),
                 div(APP_AFFIL, style = "font-size:14px; color:#444; font-weight:normal;"),
                 div(APP_DESC, style = "font-size:13px; color:#555; font-weight:normal;")), windowTitle = APP_NAME),
  uiOutput("banner"),
  tabsetPanel(id = "step", type = "pills",
    tabPanel("1 Start", br(),
      fluidRow(
        column(6, div(class = "gt-card", h4("Try an example"),
          p("Open a ready-made study (Brennan's data, Rajaratnam's data, or simulated teaching examples) and see how the results look."),
          selectInput("example", NULL, setNames(c("", ex_dirs), c("Choose an example…", vapply(ex_dirs, function(d) read_setup(d)$title, "")))),
          actionButton("load_example", "Open this example", class = "btn-primary"))),
        column(6, div(class = "gt-card", h4("Analyze my own data"),
          p("You will (1) describe how your study was designed, (2) add your scores as a CSV file, then (3) read the results."),
          p(tags$small("Not sure which design you have? Pick the closest template in the next step. You can change anything.")),
          actionButton("own", "Start with my own data", class = "btn-primary"))))),
    tabPanel("2 Describe your study", br(),
      div(class = "gt-card",
        textInput("title", "Name your study", "My study"),
        selectInput("template", "Start from a template (optional)", TEMPLATE_CHOICES, width = "100%"),
        h5("What was measured, and how often?"),
        fluidRow(class = "gt-hdr", column(2, "Facet name"), column(1, "Label"), column(2, "Levels"), column(3, "Relationship"), column(2, "Levels are…"), column(2, "")),
        uiOutput("facet_rows"),
        actionButton("add_facet", "+ Add a facet"), actionButton("del_facet", "− Remove last facet"),
        uiOutput("design_summary")),
      div(class = "gt-card",
        h5("What do you want to compare or rank?"),
        uiOutput("goal_ui"), uiOutput("goal_summary")),
      actionButton("to3", "Next: add data →", class = "btn-primary")),
    tabPanel("3 Add data", br(),
      div(class = "gt-card",
        radioButtons("dtype", NULL, c("Wide tables (one file per rater/occasion)" = "wide", "Long CSV (one row per score)" = "raw", "Sums of squares (from a published ANOVA table)" = "ss")),
        conditionalPanel("input.dtype == 'wide'", uiOutput("wide_help"),
          fileInput("wide_files", "Upload your table file(s) (.csv, .txt, .xlsx)", multiple = TRUE, accept = c(".csv", ".txt", ".xlsx", ".xls"))),
        conditionalPanel("input.dtype == 'raw'",
          p("1. Download a CSV template that matches your design, 2. fill in the score column, 3. upload it here."),
          downloadButton("dl_template", "Download CSV template")),
        conditionalPanel("input.dtype == 'ss'", p("One line per source: source ; sum of squares ; degrees of freedom (for example R;10;3).")),
        conditionalPanel("input.dtype != 'wide'",
          fileInput("file", "Upload your data file (.csv, .txt, .dat)", accept = c(".csv", ".txt", ".dat")),
          textAreaInput("paste", "…or paste data here, then press the button", "", rows = 3, width = "100%"),
          actionButton("use_paste", "Use pasted data")),
        conditionalPanel("input.dtype != 'ss'",
          checkboxInput("allow_missing", "Some scores are missing (unbalanced data; needs every facet random, i.e. universe INF)", FALSE),
          conditionalPanel("input.allow_missing", radioButtons("miss_method", "Estimator for missing scores", c("REML (recommended)" = "reml", "Henderson's Method 1 (faster)" = "henderson"), inline = TRUE))),
        actionButton("clear_data", "Remove data"),
        uiOutput("data_source"), uiOutput("data_check")),
      tags$details(class = "gt-card", tags$summary(strong("Advanced options (optional)")),
        checkboxInput("do_phi", "Estimate Phi(lambda) for a cut score", FALSE),
        conditionalPanel("input.do_phi", numericInput("lambda", "Cut score (same scale as your average score per observation)", 5)),
        textAreaInput("opt", "What-if: one line per scenario, for example R=5 or T=6, R=2 (leave empty for automatic suggestions)", "", rows = 3, width = "100%"),
        textInput("gfac", "G-Facets: label(s) of instrumentation facet(s) to check level by level, for example T", ""),
        checkboxInput("do_ci", "Add 95% bootstrap interval for Coef_G and agreement statistics between raters (a few seconds)", TRUE),
        textInput("rater_facet", "Agreement statistics: label of the rater facet, for example R (empty = automatic: a crossed facet named rater, judge, scorer, coder, or similar)", ""),
        textInput("ci_facets", "Bootstrap: facet label(s) to resample, for example PI to resample persons and items (empty = automatic: every crossed random facet with at least 5 levels, otherwise the differentiation facet only)", ""),
        textInput("means", "Means: facet sets separated by commas, for example P, T, PT", "")),
      actionButton("run", "Run analysis →", class = "btn-primary")),
    tabPanel("4 Results", br(),
      uiOutput("summary_ui"),
      actionButton("back3", "← Change settings"), actionButton("run2", "Re-run"),
      downloadButton("dl", "Save report (.txt)"), downloadButton("dl_script", "Save R script that reproduces this analysis (.R)"),
      br(), br(),
      div(class = "gt-card", h4("Results paragraph (APA 7 style)"),
        p(tags$small("Written directly from the numbers above, so it is reproducible. Check that the wording fits your study before you use it.")),
        uiOutput("apa_text"), downloadButton("dl_apa", "Save results paragraph (.txt)"),
        tags$details(tags$summary(strong("Optional: reword with AI")),
          p(tags$small("Only the summary numbers shown under 'Facts sent' are sent, never your scores. The key is used for this request only and is not saved.",
            "Every number in the reply is checked against the facts; numbers that do not match are listed in red.")),
          radioButtons("ai_provider", NULL, c(setNames(names(LLM_PROVIDERS), vapply(LLM_PROVIDERS, `[[`, "", "label")), "GTLab server (Cloudflare Workers AI)" = "worker"), inline = TRUE),
          p(tags$small("Groq: create a free key at console.groq.com (free-tier limits apply per key). Grok: key from console.x.ai.")),
          fluidRow(column(5, passwordInput("xai_key", "API key (or access key for the GTLab server)", "")),
                   column(3, conditionalPanel("input.ai_provider != 'worker'", textInput("xai_model", "Model (empty = default)", ""))),
                   column(4, radioButtons("xai_lang", "Language", c("English", "Thai"), inline = TRUE))),
          actionButton("grok_go", "Reword with AI"), uiOutput("grok_out"),
          tags$details(tags$summary("Facts sent"), verbatimTextOutput("apa_facts")))),
      verbatimTextOutput("report"),
      conditionalPanel("output.has_plot", plotOutput("optplot", height = "420px"), downloadButton("dlplot", "Save plot (.png)"))),
    tabPanel("About & references", br(), h4(APP_FULL), p(strong("Author: "), APP_AUTHOR, tags$br(), APP_AFFIL), p(APP_DESC), p(tags$small(APP_NOTE)),
      h4("How to cite"),
      tags$p(style = "padding-left:2em; text-indent:-2em;", "Koedsri, A. (2026). ", tags$em(APP_TITLE_APA), paste0(" (Version ", APP_VERSION, ") [Computer software]. Sukhothai Thammathirat Open University.")),
      h4("Licence and use"), lapply(APP_LICENSE, function(x) p(x)),
      h4("References"), .gt_refs_html())
  )
)

server <- function(input, output, session) {
  rv <- reactiveValues(tbl = TEMPLATES$pxi, nf = 2, goal = "P", lines = NULL, wide = NULL, source = NULL, example = NULL, run = 0)
  go <- function(tab) updateTabsetPanel(session, "step", selected = tab)
  STEP2 <- "2 Describe your study"; STEP3 <- "3 Add data"; STEP4 <- "4 Results"

  # ---------- design table ----------
  get_row <- function(i) {
    t <- rv$tbl[[i]]; g <- function(id, d) { v <- input[[paste0(id, i)]]; if (is.null(v)) d else v }
    list(name = g("f_name_", t$name), label = g("f_label_", t$label), n = g("f_n_", t$n), parent = g("f_rel_", t$parent),
         type = g("f_type_", t$type), N = g("f_N_", t$N))
  }
  capture_tbl <- function() lapply(seq_len(rv$nf), get_row)
  set_design <- function(rows, goal) { rv$tbl <- rows; rv$nf <- length(rows); rv$goal <- goal }

  output$facet_rows <- renderUI({
    rows <- rv$tbl
    tagList(lapply(seq_along(rows), function(i) {
      r <- rows[[i]]
      prev <- if (i > 1) setNames(as.character(seq_len(i - 1)), paste("nested in", vapply(rows[seq_len(i - 1)], function(x) x$name, ""))) else NULL
      fluidRow(class = "gt-row",
        column(2, textInput(paste0("f_name_", i), NULL, r$name)),
        column(1, textInput(paste0("f_label_", i), NULL, r$label)),
        column(2, numericInput(paste0("f_n_", i), NULL, r$n, min = 1, step = 1)),
        column(3, selectInput(paste0("f_rel_", i), NULL, c("crossed with the others" = "", prev), selected = r$parent)),
        column(2, selectInput(paste0("f_type_", i), NULL, c("a sample (random)" = "random", "all included (fixed)" = "fixed", "a finite set" = "finite"), selected = r$type)),
        column(2, conditionalPanel(sprintf("input.f_type_%d == 'finite'", i),
                  numericInput(paste0("f_N_", i), NULL, r$N, min = 1, step = 1))))
    }))
  })
  observe({ for (i in seq_len(rv$nf)) if (i > 1) {
    nm <- vapply(seq_len(i - 1), function(j) as.character(input[[paste0("f_name_", j)]] %||% rv$tbl[[j]]$name), "")
    updateSelectInput(session, paste0("f_rel_", i), choices = c("crossed with the others" = "", setNames(as.character(seq_len(i - 1)), paste("nested in", nm))),
                      selected = isolate(input[[paste0("f_rel_", i)]]) %||% "")
  } })
  observeEvent(input$add_facet, { if (rv$nf >= 8) return(); tb <- capture_tbl(); k <- length(tb) + 1
    used <- vapply(tb, function(r) toupper(as.character(r$label)), ""); pool <- setdiff(LETTERS, used)
    rv$tbl <- c(tb, list(R_(paste("Facet", k), pool[1], 3))); rv$nf <- k })
  observeEvent(input$del_facet, { if (rv$nf <= 1) return(); tb <- capture_tbl(); rv$tbl <- tb[-length(tb)]; rv$nf <- length(tb) - 1 })
  observeEvent(input$template, { k <- input$template; if (!nzchar(k)) return()
    set_design(TEMPLATES[[k]], TEMPLATE_GOAL[[k]]); updateSelectInput(session, "template", selected = "") }, ignoreInit = TRUE)

  design_fac <- reactive({
    rows <- lapply(seq_len(rv$nf), get_row)
    labs <- vapply(rows, function(r) trimws(as.character(r$label)), "")
    if (any(nchar(labs) != 1)) return(simpleError("Each facet needs a one-letter label."))
    if (anyDuplicated(labs)) return(simpleError("Two facets share the same label. Give each facet its own letter."))
    ids <- character(length(rows))
    for (i in seq_along(rows)) { nest <- character(0); j <- suppressWarnings(as.integer(rows[[i]]$parent))
      while (!is.na(j) && j < i) { nest <- c(nest, labs[j]); j <- suppressWarnings(as.integer(rows[[j]]$parent)) }
      ids[i] <- if (length(nest)) paste0(labs[i], ":", paste(nest, collapse = "")) else labs[i] }
    n <- vapply(rows, function(r) suppressWarnings(as.numeric(r$n)), 0)
    if (anyNA(n) || any(n < 1)) return(simpleError("Every facet needs at least 1 level."))
    N <- vapply(seq_along(rows), function(i) switch(rows[[i]]$type, random = Inf, fixed = n[i], finite = max(n[i], suppressWarnings(as.numeric(rows[[i]]$N))), Inf), 0)
    if (anyNA(N)) return(simpleError("Enter the size of the finite set."))
    tryCatch(gt_facets(vapply(rows, function(r) as.character(r$name), ""), ids, n, N), error = function(e) e)
  })
  describe_design <- function(fac) {
    par <- function(i) { ne <- fac$nest[[i]]; if (length(ne)) fac$name[max(match(ne, fac$letter))] else NULL }
    parts <- vapply(seq_len(fac$m), function(i) { p <- par(i)
      if (is.null(p)) sprintf("%s (%d)", fac$name[i], fac$n[i]) else sprintf("%s (%d within each %s)", fac$name[i], fac$n[i], p) }, "")
    paste0("Your design: ", paste(parts, collapse = " × "), ". You need ", format(prod(fac$n), big.mark = ","), " scores.")
  }
  output$design_summary <- renderUI({ fac <- design_fac()
    if (inherits(fac, "error")) div(class = "gt-bad", conditionMessage(fac)) else div(class = "gt-summary", describe_design(fac)) })

  # ---------- goal / measurement design ----------
  output$goal_ui <- renderUI({
    fac <- design_fac(); if (inherits(fac, "error")) return(helpText("Finish describing your study above."))
    checkboxGroupInput("goal", NULL, setNames(fac$letter, sprintf("%s (%s)", fac$name, fac$letter)), selected = intersect(isolate(rv$goal), fac$letter), inline = TRUE)
  })
  observeEvent(input$goal, rv$goal <- input$goal, ignoreNULL = FALSE, ignoreInit = TRUE)
  measurement <- reactive({
    fac <- design_fac(); if (inherits(fac, "error")) return(NULL)
    D <- intersect(fac$letter, rv$goal %||% character(0))
    if (!length(D)) return(simpleError("Tick at least one facet that you want to compare or rank."))
    repeat { add <- setdiff(unique(unlist(fac$nest[match(D, fac$letter)])), D); if (!length(add)) break; D <- c(D, add) }
    I <- setdiff(fac$letter, D)
    if (!length(I)) return(simpleError("Leave at least one facet unticked: it is the source of measurement error (for example Items or Raters)."))
    list(D = D, I = I)
  })
  output$goal_summary <- renderUI({ md <- measurement(); fac <- design_fac()
    if (is.null(md) || inherits(md, "error")) return(if (inherits(md, "error")) div(class = "gt-bad", conditionMessage(md)))
    nm <- function(l) paste(fac$name[match(l, fac$letter)], collapse = ", ")
    div(class = "gt-summary", sprintf("Compare: %s.  Sources of error: %s.", nm(md$D), nm(md$I)),
        tags$small(tags$br(), sprintf("(Technical code: measurement design %s/%s)", paste(md$D, collapse = ""), paste(md$I, collapse = ""))))
  })
  observeEvent(input$to3, go(STEP3))

  # ---------- banner / example / reset ----------
  output$banner <- renderUI({ ex <- rv$example; if (is.null(ex)) return(NULL)
    div(class = "gt-banner", strong("Example loaded: "), ex$title, " ", actionButton("exit_example", "Exit example", class = "btn-sm"),
        if (nzchar(ex$note %||% "")) tags$div(tags$small(ex$note))) })
  reset_all <- function() { set_design(TEMPLATES$pxi, "P"); rv$lines <- NULL; rv$source <- NULL; rv$example <- NULL; rv$run <- 0
    updateTextInput(session, "title", value = "My study"); updateTextAreaInput(session, "opt", value = ""); updateTextInput(session, "gfac", value = "")
    updateTextInput(session, "means", value = ""); updateCheckboxInput(session, "do_phi", value = FALSE); updateTextAreaInput(session, "paste", value = "")
    updateRadioButtons(session, "dtype", selected = "wide"); rv$wide <- NULL }
  observeEvent(input$exit_example, { reset_all(); go(STEP2) })
  observeEvent(input$own, { reset_all(); go(STEP2) })
  observeEvent(input$load_example, {
    if (!nzchar(input$example)) { showNotification("Choose an example from the list first.", type = "warning"); return() }
    d <- input$example; s <- read_setup(d); fac <- .gt_parse_design_text(s$design); md <- gt_parse_measurement(s$meas, fac)
    rows <- lapply(seq_len(fac$m), function(i) { ne <- fac$nest[[i]]
      R_(fac$name[i], fac$letter[i], fac$n[i], parent = if (length(ne)) as.character(max(match(ne, fac$letter))) else "",
         type = if (is.infinite(fac$N[i])) "random" else if (fac$N[i] == fac$n[i]) "fixed" else "finite", N = if (is.finite(fac$N[i])) fac$N[i] else fac$n[i] * 2) })
    set_design(rows, md$D); rv$lines <- readLines(d <- file.path(d, "data.txt"), warn = FALSE); rv$source <- paste("example data:", basename(dirname(d)))
    rv$example <- list(title = s$title, note = s$note); rv$run <- 0
    updateTextInput(session, "title", value = s$title); updateTextAreaInput(session, "opt", value = s$opt); updateTextInput(session, "gfac", value = s$gfac)
    updateTextInput(session, "means", value = s$means); updateCheckboxInput(session, "do_phi", value = nzchar(s$lambda))
    if (nzchar(s$lambda)) updateNumericInput(session, "lambda", value = as.numeric(s$lambda))
    updateCheckboxInput(session, "allow_missing", value = any(trimws(rv$lines) %in% c("NA", "")))
    updateRadioButtons(session, "dtype", selected = "raw"); updateTextAreaInput(session, "paste", value = ""); rv$wide <- NULL; go(STEP2) })

  # ---------- data (one source at a time) ----------
  observeEvent(input$file, { rv$lines <- readLines(input$file$datapath, warn = FALSE); rv$source <- paste("uploaded file", input$file$name); rv$example <- NULL })
  observeEvent(input$wide_files, { rv$wide <- input$wide_files[, c("name", "datapath")]; rv$example <- NULL
  rv$source <- paste("wide table file(s):", paste(sort(input$wide_files$name), collapse = ", ")) })
output$wide_help <- renderUI({ fac <- design_fac(); if (inherits(fac, "error")) return(NULL)
  if (fac$m < 2 || fac$m > 3 || any(vapply(fac$nest, length, 0) > 0)) return(div(class = "gt-bad", "Wide tables need a crossed design with 2 or 3 facets. Choose Long CSV instead."))
  p(sprintf("Each file: %d rows = %s, %d columns = %s, numbers only (a header row is fine).%s", fac$n[1], fac$name[1], fac$n[2], fac$name[2],
    if (fac$m == 3) sprintf(" Either upload %d files (one per level of %s, matched in alphabetical order of file name, e.g. 1_human, 2_AI), or ONE file with all the tables stacked on top of each other in level order (%d rows in total).", fac$n[3], fac$name[3], fac$n[1] * fac$n[3]) else ""))
})
observeEvent(input$use_paste, { if (!nzchar(trimws(input$paste))) { showNotification("The paste box is empty.", type = "warning"); return() }
    rv$lines <- strsplit(input$paste, "\n")[[1]]; rv$source <- "pasted data"; rv$example <- NULL })
  observeEvent(input$clear_data, { rv$lines <- NULL; rv$wide <- NULL; rv$source <- NULL; updateTextAreaInput(session, "paste", value = "") })
  output$data_source <- renderUI(if (!is.null(rv$source)) p(tags$small("Using: ", strong(rv$source))))
  output$dl_template <- downloadHandler(filename = function() "GTLab-data-template.csv", content = function(file) {
    fac <- design_fac(); validate(need(!inherits(fac, "error"), "Describe your study first."))
    g <- expand.grid(rev(lapply(fac$n, seq_len)), KEEP.OUT.ATTRS = FALSE); g <- g[, rev(seq_len(ncol(g))), drop = FALSE]; names(g) <- fac$letter; g$score <- ""
    utils::write.csv(g, file, row.names = FALSE, quote = FALSE) })

  data_check <- reactive({
    fac <- design_fac()
    if (inherits(fac, "error")) return(list(state = "wait", msg = "Finish describing your study (step 2) first."))
    dt <- input$dtype %||% "raw"
    if ((dt == "wide" && is.null(rv$wide)) || (dt != "wide" && is.null(rv$lines))) return(list(state = "wait", msg = sprintf("No data yet. Your design needs %s scores.", format(prod(fac$n), big.mark = ","))))
    tryCatch({
      if (dt != "ss") { am <- isTRUE(input$allow_missing)
        arr <- gt_read_scores(if (dt == "wide") gt_wide_to_long(rv$wide, fac, am) else rv$lines, fac, am); mm <- input$miss_method %||% "reml"; an <- gt_analyze(fac, arr = arr, missing = mm)
        nobs <- sum(!is.na(arr))
        list(state = "ok", an = an, arr = arr, msg = if (nobs == length(arr)) sprintf("%s of %s scores found · every facet combination is present · no missing values", format(nobs, big.mark = ","), format(prod(fac$n), big.mark = ","))
          else sprintf("%s of %s scores found · %s missing · estimated by %s (unbalanced random model); coefficients are given for the declared design and for the scores collected", format(nobs, big.mark = ","), format(prod(fac$n), big.mark = ","), format(length(arr) - nobs, big.mark = ","), if (mm == "reml") "REML" else "Henderson's Method 1")) }
      else { s <- gt_read_ss(rv$lines); an <- gt_analyze(fac, ss = setNames(s$ss, s$src), df = s$df)
        list(state = "ok", an = an, msg = sprintf("%d sources of variance found.", length(s$src))) }
    }, error = function(e) list(state = "bad", msg = paste0(conditionMessage(e), " Check the numbers of levels in step 2 and that every row has a score.")))
  })
  output$data_check <- renderUI({ dc <- data_check()
    div(class = switch(dc$state, ok = "gt-ok", bad = "gt-bad", "gt-wait"), if (dc$state == "ok") "✓ ", dc$msg) })

  # ---------- run ----------
  observeEvent(input$run, { rv$run <- rv$run + 1; go(STEP4) })
  observeEvent(input$run2, rv$run <- rv$run + 1)
  observeEvent(input$back3, go(STEP3))
  result <- reactive({
    req(rv$run > 0)
    isolate({
      fac <- design_fac(); md <- measurement(); dc <- data_check()
      if (inherits(fac, "error")) return(list(error = conditionMessage(fac)))
      if (is.null(md) || inherits(md, "error")) return(list(error = if (inherits(md, "error")) conditionMessage(md) else "Describe your study first."))
      if (dc$state != "ok") return(list(error = dc$msg))
      an <- dc$an; gs <- gt_gstudy(an, md)
      raw <- !is.na(an$grand_mean) && !isTRUE(an$unbalanced)
      phi <- if (isTRUE(input$do_phi) && raw && !is.na(input$lambda %||% NA)) gt_phi_lambda(gs, input$lambda)
      otxt <- if (nzchar(trimws(input$opt %||% ""))) input$opt else .gt_auto_options(fac)
      opt <- if (nzchar(trimws(otxt))) tryCatch(gt_dstudy_table(an, md, .gt_parse_options(otxt)), error = function(e) NULL)
      gf <- trimws(strsplit(input$gfac %||% "", "[, ]+")[[1]]); gf <- gf[nzchar(gf)]
      ms <- trimws(strsplit(input$means %||% "", ",")[[1]]); ms <- lapply(ms[nzchar(ms)], function(x) strsplit(x, "")[[1]])
      txt <- tryCatch(gt_report(input$title %||% "Study", fac, md, an, TRUE, TRUE, if (!is.null(phi)) input$lambda, otxt, gf, if (raw) ms else list()),
                      error = function(e) paste("Could not build the full report:", conditionMessage(e)))
      rf <- toupper(gsub("[^A-Za-z]", "", input$rater_facet %||% "")); rf <- if (nzchar(rf)) substr(rf, 1, 1) else NULL
      ag <- if (raw) tryCatch(gt_agreement(dc$arr, fac, md, rater = rf), error = function(e) NULL)
      cif <- strsplit(gsub("[^A-Za-z]", "", input$ci_facets %||% ""), "")[[1]]; if (!length(cif)) cif <- gt_default_ci_facets(fac, md)
      bf <- if (!is.na(an$grand_mean) && !isFALSE(input$do_ci)) gt_boot_fun(fac, md, an)
      ci <- if (!is.null(bf)) tryCatch(gt_ci(bf$fun, dc$arr, fac, md, B = 500, facets = cif), error = function(e) NULL)
      if (!is.null(ci)) ci$estimator <- bf$estimator
      warn <- c(gt_warnings(an, fac, md, ci), if (!is.null(ci)) bf$note)
      txt <- paste0(txt, gt_report_agreement(ag), if (!is.null(ci)) sprintf("\n\nBootstrap 95%% interval (%d resamples of %s): Coef_G relative %.3f to %.3f; absolute %.3f to %.3f",
        ci$B, paste(fac$name[match(ci$facets, fac$letter)], collapse = " + "), ci$q[1, 1], ci$q[2, 1], ci$q[1, 2], ci$q[2, 2]) else "")
      if (length(warn)) txt <- paste0(txt, "\n\nNotes\n-----\n", paste("*", warn, collapse = "\n"))
      apa <- tryCatch(gt_apa_results(fac, md, an, gs, ci, phi, ag), error = function(e) paste("Could not write the results paragraph:", conditionMessage(e)))
      facts <- tryCatch(gt_apa_facts(fac, md, an, gs, ci, phi, ag, warn), error = function(e) "")
      txt <- paste0(txt, "\n\nResults paragraph (APA 7 style)\n-------------------------------\n", apa)
      list(fac = fac, md = md, an = an, gs = gs, oc = .gt_observed_coefs(an, md), phi = phi, opt = opt, ag = ag, ci = ci, text = txt, title = input$title %||% "Study", warn = warn, apa = apa, facts = facts,
           script = gt_script(input$title %||% "Study", fac, md, an, if (!is.null(phi)) input$lambda, otxt, gf, if (raw) ms else list(), if (!is.null(ci)) ci$facets))
    })
  })
  output$summary_ui <- renderUI({ r <- result()
    if (!is.null(r$error)) return(div(class = "gt-bad", strong("We could not run the analysis. "), r$error))
    m <- function(label, v) column(3, div(class = "gt-metric", div(class = "l", label), div(class = "v", sprintf("%.2f", v))))
    tagList(h4(r$title), fluidRow(
      if (is.null(r$oc)) tagList(m("Relative reliability (Coef_G)", r$gs$coef_rel), m("Absolute reliability (Coef_G)", r$gs$coef_abs))
      else tagList(m("Relative, declared design", r$gs$coef_rel), m("Absolute, declared design", r$gs$coef_abs),
                   m("Relative, scores collected", r$oc$gs$coef_rel), m("Absolute, scores collected", r$oc$gs$coef_abs)),
      if (!is.null(r$phi)) m("Phi(lambda), cut score", r$phi$value)),
      if (!is.null(r$ci)) p(tags$small(sprintf("95%% bootstrap interval: relative %.2f to %.2f, absolute %.2f to %.2f (%d resamples)", r$ci$q[1, 1], r$ci$q[2, 1], r$ci$q[1, 2], r$ci$q[2, 2], r$ci$B))),
      if (length(r$warn)) div(class = "gt-bad", strong("Please note: "), tags$ul(lapply(r$warn, tags$li))),
      div(class = "gt-summary", gt_interpret(r$gs, r$md, r$fac)),
      if (!is.null(r$ag)) div(class = "gt-summary", strong("Agreement between ", r$ag$rater, ": "),
        sprintf("mean correlation %.2f; ICC absolute agreement %.2f (single) / %.2f (mean of raters); exact match %.0f%%, within 1 point %.0f%%%s.",
          r$ag$mean_r, r$ag$icc[[1]], r$ag$icc[[2]], 100 * r$ag$exact, 100 * r$ag$within1,
          if (!is.null(r$ag$kappa)) sprintf("; weighted kappa %.2f", r$ag$kappa) else "")), br())
  })
  output$report <- renderText({ r <- result(); if (!is.null(r$error)) "" else r$text })
  output$has_plot <- reactive({ r <- result(); is.null(r$error) && !is.null(r$opt) && nrow(r$opt) > 1 })
  outputOptions(output, "has_plot", suspendWhenHidden = FALSE)
  output$optplot <- renderPlot({ r <- result(); req(is.null(r$error), r$opt); gt_plot_dstudy(r$opt, paste("Coef_G by D-study option:", r$title)) })
  output$dl <- downloadHandler(filename = function() paste0("GTLab-report-", format(Sys.Date()), ".txt"),
    content = function(file) { r <- result(); writeLines(paste0(r$text, .gt_report_footer()), file) })
  output$apa_text <- renderUI({ r <- result(); if (!is.null(r$error)) return(NULL); div(class = "gt-summary", r$apa) })
  output$apa_facts <- renderText({ r <- result(); if (!is.null(r$error)) "" else r$facts })
  observeEvent(input$run, rv$grok <- NULL); observeEvent(input$run2, rv$grok <- NULL)
  observeEvent(input$grok_go, {
    r <- result(); req(is.null(r$error))
    prov <- input$ai_provider %||% "groq"
    key <- input$xai_key %||% ""
    rv$grok <- withProgress(message = "Asking the AI model…", value = 0.5, tryCatch({
      out <- if (prov == "worker") gt_worker_interpret(r$facts, if (nzchar(key)) key else Sys.getenv("GTLAB_AI_KEY"), language = input$xai_lang %||% "English")
             else gt_llm_interpret(r$facts, prov, key, input$xai_model %||% "", input$xai_lang %||% "English")
      out2 <- gt_tidy_ai_text(as.character(out))
      list(text = out2, bad = gt_check_numbers(out2, r$facts), issues = gt_check_statements(out2, r$fac, r$md), model = attr(out, "model")) },
      error = function(e) list(error = conditionMessage(e))))
    updateTextInput(session, "xai_key", value = "") })
  output$grok_out <- renderUI({ g <- rv$grok; if (is.null(g)) return(NULL)
    if (!is.null(g$error)) return(div(class = "gt-bad", g$error))
    tagList(div(class = "gt-summary", style = "white-space:pre-wrap", g$text),
      if (length(g$bad)) div(class = "gt-bad", strong("Numbers not found in the facts (check or delete them): "), paste(g$bad, collapse = ", "))
      else div(class = "gt-ok", "✓ Every number in the reply matches the facts."),
      if (length(g$issues)) div(class = "gt-bad", strong("Please check the wording: "), tags$ul(lapply(g$issues, tags$li))),
      p(tags$small(sprintf("AI-generated text (%s). Check it before use, and disclose AI assistance as your journal requires.", g$model)))) })
  output$dl_apa <- downloadHandler(filename = function() paste0("GTLab-results-APA-", format(Sys.Date()), ".txt"),
    content = function(file) { r <- result(); g <- rv$grok
      writeLines(c("Results paragraph (APA 7 style, generated by GTLab from the numbers)", "", r$apa,
        if (!is.null(g$text)) c("", sprintf("Reworded by %s (AI-generated; check before use)", g$model), "", g$text,
          if (length(g$bad)) paste("Numbers not found in the facts:", paste(g$bad, collapse = ", "))),
        "", "Facts", "", r$facts), file, useBytes = TRUE) })
  output$dl_script <- downloadHandler(filename = function() paste0("GTLab-analysis-", format(Sys.Date()), ".R"),
    content = function(file) { r <- result(); writeLines(r$script, file, useBytes = TRUE) })
  output$dlplot <- downloadHandler(filename = function() paste0("GTLab-coef-plot-", format(Sys.Date()), ".png"),
    content = function(file) { r <- result(); png(file, width = 1600, height = 1000, res = 200); gt_plot_dstudy(r$opt, paste("Coef_G by D-study option:", r$title)); dev.off() })
}
shinyApp(ui, server)
