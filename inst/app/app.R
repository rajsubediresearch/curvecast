# CurveCast: the interface. The models, scores and plots are in the curvecast package.
# Runs in the browser with shinylive (no installation) or locally with curvecast::run_app().

library(shiny)
library(bslib)
library(ggplot2)
library(forecast)
library(mgcv)
library(MASS)
if (file.exists("curvecast.so")) {                      # in the browser: files put next to this one by tools/browser.R
  for (f in list.files("functions", full.names = TRUE)) source(f, local = TRUE)      # not in a folder "R": shiny would load that a second time
  routines <- getDLLRegisteredRoutines(dyn.load("curvecast.so"))$.Call
  for (f in names(routines)) assign(paste0("C_", f), routines[[f]])
} else {                                                # on a computer: the installed package, all its functions
  ns <- asNamespace("curvecast")
  for (f in ls(ns, all.names = TRUE)) if (!grepl("^\\.__", f)) assign(f, get(f, ns))
}
VERSION <- if (file.exists("DESCRIPTION")) read.dcf("DESCRIPTION", "Version")[1] else as.character(packageVersion("curvecast"))
CHOICES <- setdiff(STAT_MODELS, if (!has_prophet()) "Prophet")

# Safari gives R in the browser a small call stack: deeply nested code works in
# Chrome but stops the app in Safari. Hence four rules in this file:
# 1. the page is built in small finished pieces, innermost first;
# 2. the default theme is used, because it is precompiled (colours are plain CSS);
# 3. R's just-in-time compiler, which nests very deeply, is off in the browser;
# 4. fitting, plots and tables run through off_stack() in the server, outside
#    the 100 or more calls that Shiny wraps around an output.
if (R.version$os == "emscripten") invisible(compiler::enableJIT(0))
app_theme <- bs_theme(version = 5)
bs_global_set(app_theme)
prerender <- function(x) { force(x); out <- htmltools::renderTags(x); htmltools::attachDependencies(HTML(out$html), out$dependencies) }
# Without this, Chrome saves the page instead of the file when run by shinylive
download_btn <- function(id, label) { b <- downloadButton(id, label, class = "btn-sm btn-outline-secondary"); b$attribs$download <- NULL; b }
small <- function(...) p(class = "small text-muted mb-2", ...)

# ---- sidebar ------------------------------------------------------------------

s_data <- prerender(tagList(
  h2(class = "step", "1. Data"),
  selectInput("example", NULL, example_choices(), names(EXAMPLES)[1]),
  conditionalPanel("input.example == 'own'",
    fileInput("file", NULL, accept = c(".csv", ".txt", ".tsv"), placeholder = "CSV file"),
    radioButtons("layout", "Each row is", c("A date with its counts" = "counts", "One case" = "cases"), inline = TRUE),
    conditionalPanel("input.layout == 'counts'", small("First column: dates, years or 1, 2, 3. Then one column per place. A long table (date, place, count) also works.")),
    conditionalPanel("input.layout == 'cases'", selectInput("case_date", "Date to count by", NULL), selectInput("case_by", "Count per", c("Week (ending Saturday)" = "week", "Day" = "day", "Month" = "month")),
      selectInput("case_group", "Separate series by (optional)", NULL))),
  uiOutput("about"), selectInput("series", "Series", NULL), uiOutput("notes"), actionLink("preview", "Preview the data", class = "d-inline-block mb-3")))
s_win <- prerender(tagList(
  h2(class = "step", "2. What to forecast"),
  selectizeInput("origin", "Last date the models may see", NULL),
  layout_columns(col_widths = c(6, 6), numericInput("window", "Points to fit", 20, 8, 1000), numericInput("h", "Points ahead", 4, 1, 60)),
  small("Pick an earlier date to test the models on data they have not seen.")))
s_opt <- prerender(tagList(
  h3(class = "opt", "Counts"),
  selectInput("family", "Counts follow", c("Negative binomial (usual for case counts)" = "nb", "Poisson" = "poisson", "Normal (large values or rates)" = "normal")),
  h3(class = "opt", "GLM and GAM"),
  radioButtons("degree", "GLM trend", c("Straight" = 1, "One bend" = 2), inline = TRUE),
  radioButtons("gam_end", "GAM beyond the data", c("Keeps its last slope" = "slope", "Levels off" = "level")),
  numericInput("k", "GAM flexibility (basis functions; blank = automatic)", NA, 3, 60),
  h3(class = "opt", "ARIMA and ETS"),
  selectInput("transform", "Fit on this scale", c("Square root" = "sqrt", "Log(x + 1)" = "log", "Original" = "none")),
  layout_columns(col_widths = c(4, 4, 4), numericInput("max_p", "Max p", 5, 0, 10), numericInput("max_d", "Max d", 2, 0, 2), numericInput("max_q", "Max q", 5, 0, 10)),
  h3(class = "opt", "Growth curves"),
  numericInput("B", "Bootstrap refits (more = smoother intervals, slower)", 100, 20, 500),
  h3(class = "opt", "Ensemble"),
  radioButtons("ensemble", NULL, c("Median" = "median", "Mean" = "mean"), inline = TRUE)))
s_opt <- prerender(accordion(open = FALSE, accordion_panel("Model options", s_opt)))
s_mod <- prerender(tagList(
  h2(class = "step", "3. Models"), actionLink("suggest", "Which models suit my data?", class = "d-inline-block mb-2"),
  checkboxGroupInput("models", "Statistical models", CHOICES, setdiff(CHOICES, c("Prophet", "GLM")), inline = TRUE),
  checkboxGroupInput("growth", "Growth curves", stats::setNames(c(names(GROWTH), "Multi-wave"), c(names(GROWTH), "Multi-wave (1 to 4 waves)")), c("Richards", "Multi-wave"), inline = TRUE),
  checkboxGroupInput("learn", "Learning models (use all earlier data, not only the window)", LEARN, LEARN, inline = TRUE),
  checkboxInput("ens", "Ensemble of the chosen models", TRUE),
  uiOutput("season_ui"), s_opt))
s_save <- prerender(accordion(open = FALSE, accordion_panel("Save or open a project",
  small("A project file holds the data and every setting. The same file gives the same forecasts again."), download_btn("save", "Save project"),
  fileInput("project", NULL, accept = ".json", buttonLabel = "Open", placeholder = "Project file"))))
side <- sidebar(width = 340, s_data, s_win, s_mod, div(class = "runbar", uiOutput("stale"), actionButton("run", "Run forecast", class = "btn-primary w-100")), s_save)

# ---- pages --------------------------------------------------------------------

pg_fc <- tagList(
  uiOutput("fails"),
  card(card_header(class = "d-flex justify-content-between align-items-center flex-wrap gap-2", textOutput("fc_title", inline = TRUE),
                   div(class = "d-flex gap-3 align-items-center", checkboxInput("log", "Log scale", FALSE, width = "auto"), download_btn("dl_png", "PNG"), download_btn("dl_pdf", "PDF"))),
       imageOutput("fc_plot", height = "auto"),
       small("Line: middle forecast. Dark band: 50% interval. Light band: 95% interval. Black dots were used for fitting; open dots were held back.")),
  uiOutput("waves_card"),
  card(card_header("Where this window sits in the series"), imageOutput("series_plot", height = "170px")),
  card(card_header(class = "d-flex justify-content-between align-items-center", "Forecast table", download_btn("dl_fc", "All quantiles (CSV)")),
       div(class = "table-responsive", uiOutput("fc_table")), small("Middle forecast, with the 95% interval in brackets.")),
  card(card_header("What each model did"), uiOutput("explain")))
pg_fc <- prerender(pg_fc)

ev_set <- tagList(
  p("One forecast can be lucky. This repeats the forecast from many past dates, each time hiding everything after that date, then scores what each model said against what happened."),
  layout_columns(col_widths = breakpoints(sm = 6, xl = c(2, 2, 4, 4)),
    numericInput("n_origins", "Past dates", 12, 2, 100), numericInput("every", "Points apart", 1, 1, 60),
    selectInput("ev_end", "Ending at", c("The end of the data" = "end", "The date chosen on the left" = "origin"), width = "100%"),
    fileInput("ext", "Forecasts made elsewhere (optional)", multiple = TRUE, accept = ".csv", placeholder = "CSV files")),
  checkboxInput("stack", "Also try a stacked ensemble (in our tests it was less steady than the weighted one)", FALSE, width = "100%"),
  checkboxInput("conf", "Correct the intervals from each model's past errors (conformal)", FALSE, width = "100%"),
  checkboxInput("log_score", "Score on the log scale (weighs small and large outbreaks alike)", FALSE, width = "100%"),
  actionButton("run_ev", "Run evaluation", class = "btn-primary"))
ev_set <- prerender(ev_set)
pg_ev <- tagList(card(card_header("Test the models on the past"), ev_set), uiOutput("ev_out"))

pg_fit <- prerender(tagList(
  div(style = "max-width: 260px", selectInput("fit_model", "Model", NULL)), uiOutput("fit_verdict"),
  card(card_header("Fitted line and data"), imageOutput("fit_plot", height = "300px")),
  layout_columns(col_widths = breakpoints(sm = 12, lg = c(6, 6)),
    card(card_header("Residuals over time"), imageOutput("resid_plot", height = "250px")),
    card(card_header("Are neighbouring residuals related?"), imageOutput("acf_plot", height = "250px"), small("Bars outside the grey band suggest a pattern the model missed."))),
  card(card_header("Fit statistics"), uiOutput("fit_table"),
       small("AICc compares versions of the same model on the same window (lower is better). Do not compare it between ARIMA, ETS, GLM/GAM and growth curves: they are not on the same scale. Use the Evaluate page to choose between models."))))

guide_md <- paste(readLines("guide.md", warn = FALSE), collapse = "\n")
pg_guide <- prerender(div(class = "guide", HTML(commonmark::markdown_html(guide_md, extensions = "table")), small(paste("Version", VERSION))))

css <- tags$head(tags$style(HTML("
 .btn-primary{--bs-btn-bg:#1b64be;--bs-btn-border-color:#1b64be;--bs-btn-hover-bg:#1757ac;--bs-btn-hover-border-color:#1757ac;--bs-btn-active-bg:#0f4a96;--bs-btn-disabled-bg:#1b64be}
 a{color:#1b64be} .form-check-input:checked,.checkbox input:checked,.radio input:checked,.checkbox-inline input:checked,.radio-inline input:checked{background-color:#1b64be!important;border-color:#1b64be!important}
 .tbl{font-variant-numeric:tabular-nums;border-collapse:collapse;margin-bottom:.75rem} .tbl th,.tbl td{padding:.35rem .9rem .35rem 0;text-align:left;vertical-align:top} .tbl th{border-bottom:1px solid #191919;white-space:nowrap} .tbl .num{text-align:right;padding:.35rem .9rem} .nowrap td{white-space:nowrap}
 .shiny-image-output img{display:block;max-width:100%}
 .step{font-size:1.05rem;font-weight:600;margin:0 0 .5rem} .opt{font-size:.95rem;font-weight:600;margin:.75rem 0 .5rem}
 .form-group{margin-bottom:.6rem} .bslib-sidebar-layout .sidebar-content{gap:.75rem}
 .runbar{position:sticky;bottom:0;background:#fff;padding:.6rem 0;z-index:5;border-top:1px solid #e7e7e7} .runbar .alert{margin-bottom:.5rem;font-size:.85rem}
 .card-header .form-group,.card-header .checkbox{margin:0} .card-header{font-weight:600}
 .card{overflow:visible}
 details.model{border-top:1px solid #e7e7e7;padding:.6rem 0} details.model>summary{font-weight:600;cursor:pointer} details.model>p{margin:.5rem 0}
 pre.code{background:#f6f6f6;padding:.75rem;border-radius:.4rem;font-size:.8rem;max-height:360px;overflow:auto;white-space:pre}
 .note-ok{color:#666} .note-warn{color:#8a4b00} .guide{max-width:46rem} .guide h2{font-size:1.25rem;margin-top:1.6rem} .guide table{margin-bottom:1rem} .guide td,.guide th{padding:.35rem .8rem .35rem 0;vertical-align:top;border-bottom:1px solid #e7e7e7}
 .bslib-page-navbar>.tab-content .card{margin-bottom:1rem}")))

p1 <- nav_panel("Forecast", pg_fc); p2 <- nav_panel("Evaluate", pg_ev); p3 <- nav_panel("Check the fit", pg_fit); p4 <- nav_panel("Guide", pg_guide)
ui <- page_navbar(title = "CurveCast", window_title = "CurveCast", theme = app_theme, sidebar = side, header = css, fillable = FALSE, p1, p2, p3, p4)

# ---- server -------------------------------------------------------------------

alert <- function(kind, ...) div(class = paste0("alert alert-", kind, " py-2"), role = "status", ...)
nice <- function(x) format(ifelse(abs(x) >= 100, round(x), signif(x, 3)), big.mark = ",", trim = TRUE, drop0trailing = TRUE, scientific = FALSE)
nice <- Vectorize(nice, USE.NAMES = FALSE)

html_table <- function(d, right = character(), nowrap = FALSE) {
  esc <- function(x) htmltools::htmlEscape(ifelse(is.na(x), "", as.character(x))); cl <- ifelse(names(d) %in% right, ' class="num"', "")
  cells <- vapply(seq_along(d), function(j) paste0("<td", cl[j], ">", esc(d[[j]]), "</td>"), character(nrow(d)))
  paste0('<table class="tbl', if (nowrap) " nowrap", '"><thead><tr>', paste0("<th", cl, ">", esc(names(d)), "</th>", collapse = ""), "</tr></thead><tbody>",
         paste0("<tr>", apply(matrix(cells, nrow(d)), 1, paste, collapse = ""), "</tr>", collapse = ""), "</tbody></table>")
}

server <- function(input, output, session) {
  # Run work() a moment later, from the top of the call stack
  off_stack <- function(work) later::later(function() if (!session$isClosed()) withReactiveDomain(session, tryCatch(work(), error = function(e)
    showNotification(paste("Something went wrong:", conditionMessage(e)), type = "error", duration = NULL))), 0.01)
  # An output in two steps: read() collects what it depends on, make() builds it
  # off the stack. A message from read() (validate) is shown in place of the output.
  two_step <- function(read, make) {
    out <- reactiveVal(NULL); turn <- 0
    observe({
      x <- tryCatch(list(v = read()), shiny.silent.error = function(e) list(msg = conditionMessage(e)))
      turn <<- turn + 1; mine <- turn
      if (!is.null(x$msg)) out(x) else off_stack(function() if (mine == turn) out(list(v = make(x$v), id = mine)))
    })
    reactive({ x <- out(); req(x); if (!is.null(x$msg)) { req(nzchar(x$msg)); validate(need(FALSE, x$msg)) }; x$v })
  }
  html_out <- function(id, read, make) { v <- two_step(read, function(x) as.character(make(x))); output[[id]] <- renderUI(HTML(v())) }
  plot_out <- function(id, read, draw, height) {
    size <- function(what) session$clientData[[paste0("output_", id, "_", what)]]
    v <- two_step(function() { req(isFALSE(size("hidden"))); w <- size("width"); req(w > 50); list(x = read(), w = w, px = session$clientData$pixelratio %||% 1) }, function(a) {
      h <- if (is.function(height)) height(a$x, a$w) else height
      f <- tempfile(fileext = ".png")
      plotPNG(function() print(draw(a$x, a$w)), f, width = a$w * a$px, height = h * a$px, res = 84 * a$px)
      list(src = f, width = a$w, height = h, alt = "Plot; the numbers are in the tables and downloads") })
    output[[id]] <- renderImage(v(), deleteFile = FALSE)
  }

  proj <- reactiveVal(NULL)      # an opened project: its data and settings, until other data are chosen
  ask <- function(code) tryCatch(code, error = function(e) validate(need(FALSE, conditionMessage(e))))
  raw <- reactive({ validate(need(input$file, "Choose a CSV file on the left.")); ask(read_table(input$file$datapath)) })
  observeEvent(raw(), { d <- raw(); dates <- names(d)[vapply(d, function(v) { v <- v[!is.na(v) & nzchar(v) & v != "NA"]; length(v) > 0 && inherits(parse_time(v), "Date") }, NA)]
    few <- setdiff(names(d)[vapply(d, function(v) length(unique(v)) <= 30, NA)], dates)
    updateSelectInput(session, "case_date", choices = dates); updateSelectInput(session, "case_group", choices = c("None" = "", few)) })
  dat <- reactive({
    if (!is.null(proj())) proj()$d else if (input$example != "own") read_series(file.path("data", EXAMPLES[[input$example]]$file)) else
      if (identical(input$layout, "cases")) { d <- raw(); validate(need(input$case_date %in% names(d), "No column with dates was found in this file.")); ask(count_cases(d, input$case_date, input$case_by, if (isTRUE(input$case_group %in% names(d))) input$case_group)) } else ask(clean_series(raw()))
  })
  ex <- reactive(if (!is.null(proj())) proj() else if (input$example != "own") EXAMPLES[[input$example]])
  observeEvent(input$example, if (input$example != "own") proj(NULL), ignoreInit = TRUE)
  observeEvent(list(input$file, input$layout), proj(NULL), ignoreInit = TRUE)

  observeEvent(dat(), {
    d <- dat(); n <- length(d$time); e <- ex(); v <- fmt_time(d$time)
    updateSelectInput(session, "series", choices = names(d$y), selected = e$series %||% names(d$y)[1])
    updateSelectizeInput(session, "origin", choices = rev(v[8:n]), selected = e$origin %||% v[n], server = FALSE, options = list(maxOptions = 5000))
    updateNumericInput(session, "window", value = e$window %||% min(n, c(day = 56, week = 20, month = 48, quarter = 24, year = 15, index = 30)[[d$freq]]))
    updateNumericInput(session, "h", value = e$h %||% c(day = 14, week = 4, month = 3, quarter = 2, year = 2, index = 4)[[d$freq]])
  })
  # Series can end on different dates: move back to the last date with a value
  observeEvent(input$series, { d <- dat(); req(input$series %in% names(d$y)); v <- fmt_time(d$time); o <- match(input$origin, v); y <- d$y[[input$series]]
    if (!is.na(o) && is.na(y[o])) { k <- which(!is.na(y[seq_len(o)])); if (length(k)) updateSelectizeInput(session, "origin", selected = v[max(k)]) } })
  output$about <- renderUI({ e <- ex(); if (!is.null(proj())) small("Opened from a project file.") else if (!is.null(e)) small(e$about, " Source: ", tags$a(href = e$url, target = "_blank", rel = "noopener", e$by, .noWS = "after"), ".") })
  output$notes <- renderUI({ nt <- dat()$notes; tagList(lapply(seq_len(nrow(nt)), function(i) div(class = paste0("small note-", nt$level[i]), if (nt$level[i] == "warn") strong("Check: "), nt$text[i]))) })
  observeEvent(input$preview, { d <- dat(); off_stack(function() { i <- utils::head(rev(seq_along(d$time)), 300)      # newest first
    y <- format(as.data.frame(lapply(d$y[i, , drop = FALSE], signif, 6)), big.mark = ",", trim = TRUE, drop0trailing = TRUE, scientific = FALSE); y[is.na(d$y[i, , drop = FALSE])] <- ""; names(y) <- names(d$y)
    showModal(modalDialog(title = "Data as the app reads it", size = "l", easyClose = TRUE, footer = modalButton("Close"),
      small(paste0(length(d$time), " rows, newest first", if (length(d$time) > 300) " (300 shown)", ". Empty cells are missing values.")),
      div(class = "table-responsive", style = "max-height:60vh", tabindex = "0", HTML(html_table(cbind(Date = fmt_time(d$time[i]), y), names(y), TRUE))))) }) })
  output$season_ui <- renderUI({
    d <- tryCatch(dat(), error = function(e) NULL); if (is.null(d)) return(NULL)
    f <- d$freq; s <- FREQ_SEASON[[f]]
    if (s == 1) return(NULL)
    checkboxInput("season", paste0("Include a ", c(day = "day-of-week", week = "yearly", month = "yearly", quarter = "yearly")[[f]], " pattern (needs at least ", 2 * s, " points)"), if (is.null(proj())) f == "day" || isTRUE(ex()$season) else isTRUE(proj()$season))
  })

  observeEvent(input$suggest, { s <- tryCatch(setup(), error = function(e) conditionMessage(e)); if (!is.list(s)) return(if (nzchar(s)) showNotification(s, type = "error"))
    g <- suggest_models(s$y[(s$origin - s$window + 1):s$origin], sum(!is.na(s$y[seq_len(s$origin)])), length(s$d$y), s$d$freq)
    showModal(modalDialog(title = "Which models suit this window?", easyClose = TRUE, footer = tagList(modalButton("Close"), actionButton("take", "Tick these models", class = "btn-primary")),
      p(strong(paste0(paste(g$models, collapse = ", "), ", and their ensemble."))), tags$ul(lapply(g$why, tags$li)), small("A starting point, not a verdict. The Evaluate page shows which models did well on your series."))) })
  tick <- function(m) { updateCheckboxGroupInput(session, "models", selected = intersect(CHOICES, m)); updateCheckboxGroupInput(session, "growth", selected = intersect(c(names(GROWTH), "Multi-wave"), m)); updateCheckboxGroupInput(session, "learn", selected = intersect(LEARN, m)) }
  observeEvent(input$take, { s <- setup(); tick(suggest_models(s$y[(s$origin - s$window + 1):s$origin], sum(!is.na(s$y[seq_len(s$origin)])), length(s$d$y), s$d$freq)$models); updateCheckboxInput(session, "ens", value = TRUE); removeModal() })

  # A project file: data and settings as JSON. Results are not stored, because the same settings give them again.
  KEEP <- list(select = c("family", "transform", "ev_end"), numeric = c("k", "max_p", "max_d", "max_q", "B", "n_origins", "every"), radio = c("degree", "gam_end", "ensemble"), check = c("ens", "stack", "conf", "log_score"))
  output$save <- downloadHandler("curvecast-project.json", function(file) { d <- dat()
    writeLines(jsonlite::toJSON(list(curvecast = VERSION, time = fmt_time(d$time), freq = d$freq, series_names = names(d$y), y = unname(as.list(d$y)), series = input$series, origin = input$origin, window = input$window, h = input$h,
      models = c(input$models, input$growth, input$learn), season = isTRUE(input$season), settings = sapply(unlist(KEEP, use.names = FALSE), function(i) input[[i]], simplify = FALSE)), auto_unbox = TRUE, digits = NA, na = "null", null = "null"), file) })
  observeEvent(input$project, { p <- tryCatch({ p <- jsonlite::fromJSON(input$project$datapath, simplifyVector = FALSE); if (is.null(p$curvecast)) stop("no version"); num <- function(v) vapply(v, function(x) if (is.null(x)) NA_real_ else as.numeric(x), 0)
      y <- as.data.frame(stats::setNames(lapply(p$y, num), unlist(p$series_names)), check.names = FALSE, optional = TRUE); names(y) <- unlist(p$series_names)
      p$d <- clean_series(data.frame(date = unlist(p$time), lapply(y, function(v) ifelse(is.na(v), NA, format(v, digits = 15, trim = TRUE, scientific = FALSE))), check.names = FALSE)); names(p$d$y) <- names(y); p }, error = function(e) NULL)
    if (is.null(p)) return(showNotification("This is not a CurveCast project file.", type = "error"))
    proj(p); updateSelectInput(session, "example", selected = "own"); tick(unlist(p$models)); up <- list(select = updateSelectInput, numeric = updateNumericInput, radio = updateRadioButtons, check = updateCheckboxInput)
    for (k in names(KEEP)) for (i in KEEP[[k]]) if (i %in% names(p$settings)) { v <- p$settings[[i]]; if (k %in% c("numeric", "check")) up[[k]](session, i, value = if (is.null(v)) NA else v) else up[[k]](session, i, selected = v) }
    showNotification("Project opened. Press Run forecast.", type = "message") })

  # Everything a run depends on, checked
  setup <- reactive({
    d <- dat(); req(input$series %in% names(d$y), input$origin %in% fmt_time(d$time))
    o <- match(input$origin, fmt_time(d$time)); w <- input$window; h <- input$h
    validate(need(isTRUE(w >= 8 && w == round(w)), "Points to fit must be a whole number, 8 or more."),
             need(isTRUE(h >= 1 && h <= 60 && h == round(h)), "Points ahead must be a whole number from 1 to 60."),
             need(length(c(input$models, input$growth, input$learn)) > 0, "Choose at least one model."),
             need(w <= o, paste0("Only ", o, " points are available up to ", input$origin, ". Lower 'Points to fit' or pick a later date.")))
    int <- function(x, lo, hi, default) if (isTRUE(is.finite(x))) min(max(round(x), lo), hi) else default
    list(d = d, series = input$series, y = d$y[[input$series]], origin = o, window = w, h = h, models = c(input$models, input$growth, setdiff(input$learn, if (length(d$y) < 2) "VAR lasso"), if (isTRUE(input$ens)) "Ensemble"),
         o = modifyList(default_options(), list(family = input$family, degree = as.numeric(input$degree), k = int(input$k, 3, 60, NA), gam_end = input$gam_end,
           transform = input$transform, max_p = int(input$max_p, 0, 10, 5), max_q = int(input$max_q, 0, 10, 5), max_d = int(input$max_d, 0, 2, 2),
           B = int(input$B, 20, 500, 100), season = isTRUE(input$season) && FREQ_SEASON[[d$freq]] > 1, ensemble = input$ensemble)))
  })

  res <- reactiveVal(NULL); first <- reactiveVal(TRUE)
  learned <- reactiveVal(FALSE)      # has "Use in the forecast" been pressed?
  same <- function(a, b) { k <- c("d", "series", "window", "h", "models", "o"); identical(a[k], b[k]) }      # everything but the date
  go <- function(s, tell = FALSE) off_stack(function() withProgress(message = "Fitting the models", value = 0.4, {
    idx <- (s$origin - s$window + 1):s$origin; e <- isolate(ev())
    fits <- run_models(s$models, s$y[idx], s$h, s$d$freq, s$o, s$d$time[idx], all_series(s$d, s$series)[seq_len(s$origin), , drop = FALSE])
    if (isolate(learned()) && !is.null(e) && same(e$s, s)) fits <- tryCatch({ f <- if (length(e$which)) combine_learned(fits, e$raw, s$d$time, s$y, s$origin, e$which) else fits; if (e$conf) f <- calibrate(e$raw, s$d$time, s$y, f, s$origin); if (tell) showNotification("Added to the Forecast page.", type = "message"); f },
      error = function(err) { learned(FALSE); showNotification(paste("The weighted ensemble", conditionMessage(err)), type = "warning", duration = 12); fits })
    res(list(s = s, idx = idx, fits = fits, ok = Filter(function(f) is.null(f$error), fits)))
  }))
  observeEvent(input$run, { s <- tryCatch(setup(), error = conditionMessage); if (is.list(s)) go(s) else if (nzchar(s)) showNotification(s, type = "error") })
  # Show the first example without waiting for a click, once its settings have arrived
  observe({ req(first()); s <- setup(); e <- ex(); req(e, s$series == e$series, input$origin == e$origin, s$window == e$window, s$h == e$h); first(FALSE); go(s) })

  output$stale <- renderUI({
    if (is.null(tryCatch(dat(), error = function(e) NULL))) return(NULL)
    s <- tryCatch(setup(), shiny.silent.error = function(e) if (nzchar(conditionMessage(e))) return(conditionMessage(e)) else NULL)
    if (is.character(s)) return(alert("warning", s))
    r <- res(); if (!is.null(r) && !is.null(s) && !identical(r$s, s)) alert("info", "Settings changed. Press Run forecast to update.")
  })
  R <- reactive({ validate(need(res(), "Press Run forecast.")); res() })
  good <- reactive({ r <- R(); validate(need(length(r$ok) > 0, "None of the chosen models could be fitted. The reasons are listed above.")); r })

  output$fails <- renderUI({ r <- R(); bad <- Filter(function(f) !is.null(f$error), r$fits); w <- r$s$y[r$idx]
    tagList(if (length(bad)) alert("warning", strong("Not fitted: "), { e <- vapply(bad, `[[`, "", "error"); paste0(vapply(unique(e), function(k) paste0(paste(names(bad)[e == k], collapse = ", "), " (", k, ")"), ""), collapse = "; ") }),
            if (isTRUE(input$season) && !identical(r$s$o$season, FALSE) && !season_ok(r$s$d$freq, length(r$idx))) alert("warning", "The seasonal pattern was left out: the window is shorter than two full cycles."),
            if (isTRUE(r$ok[["Multi-wave"]]$waves$new >= NEW_WAVE)) alert("info", strong("Possible new wave. "), "In the multi-wave fit, a wave that has not peaked yet adds to an earlier one. This is a hint, not a diagnosis. See the Guide for how often it was right."),
            if (mean(is.na(w)) > 0.2) alert("warning", sprintf("%d of the %d points in this window are missing for this series.", sum(is.na(w)), length(w))),
            if (sum(w, na.rm = TRUE) < 30 && all(w >= 0, na.rm = TRUE)) alert("warning", "Very few events in this window. Treat every forecast here with caution."),
            if (r$s$h > length(r$idx) / 2) alert("warning", "The forecast reaches more than half as far ahead as the data go back. Expect it to be unreliable.")) })
  output$fc_title <- renderText({ r <- R(); s <- r$s; paste0(s$series, ": ", plural(s$h, FREQ_WORD[[s$d$freq]]), " ahead from ", fmt_time(s$d$time[s$origin])) })
  narrow <- function(w) w < 560
  fc_gg <- function(r, log, narrow = FALSE) { s <- r$s; plot_forecast(r$fits, s$d$time, s$y, s$origin, s$window, s$h, s$d$freq, s$series, log, narrow) }
  fc_rows <- function(r, narrow = FALSE) ceiling(length(r$ok) / fc_cols(length(r$ok), narrow))
  plot_out("fc_plot", function() list(r = good(), log = input$log), function(x, w) fc_gg(x$r, x$log, narrow(w)),
           function(x, w) 60 + (if (narrow(w)) 190 else 250) * fc_rows(x$r, narrow(w)))
  plot_out("series_plot", function() R()$s, function(s, w) plot_series(s$d$time, s$y, s$origin, s$window, s$h, NULL), 170)

  output$waves_card <- renderUI(if (!is.null(R()$ok[["Multi-wave"]])) card(card_header("Waves found in this window"), imageOutput("p_waves", height = "260px"),
    small("Best multi-wave fit: each colour is one wave, stacked. Grey: the forecast period. The forecast itself also weighs fits with other numbers of waves.")))
  plot_out("p_waves", function() { r <- R(); req(r$ok[["Multi-wave"]]); r }, function(r, w) plot_waves(r$ok[["Multi-wave"]], r$s$d$time[r$idx], r$s$y[r$idx], r$s$h, r$s$d$freq, r$s$series), 260)
  html_out("fc_table", good, function(r) { s <- r$s; k <- s$origin + seq_len(s$h)
    t <- data.frame(Target = fmt_time(step_time(s$d$time[s$origin], seq_len(s$h), s$d$freq)))
    if (any(k <= length(s$y))) t$Observed <- ifelse(k <= length(s$y) & !is.na(s$y[k]), nice(s$y[k]), "")
    for (f in r$ok) t[[f$model]] <- paste0(nice(f$q[, 12]), " (", nice(f$q[, 2]), " to ", nice(f$q[, 22]), ")")
    html_table(t, nowrap = TRUE) })
  html_out("explain", good, function(r) { s <- r$s; esc <- htmltools::htmlEscape
    paste0(vapply(unname(r$ok), function(f) { code <- r_code(f, s$y[r$idx], s$h, s$d$freq)
      paste0('<details class="model"><summary>', esc(f$model), "</summary><p><strong>", esc(f$spec), "</strong></p><p>", esc(explain(f, s$d$freq)), "</p>",
             if (!is.null(code)) paste0('<details><summary>R code for this forecast</summary><pre class="code">', esc(code), "</pre></details>"), "</details>") }, ""), collapse = "") })

  fname <- function(what, ext) paste0(gsub("[^A-Za-z0-9]+", "-", R()$s$series), "-", what, "-", fmt_time(R()$s$d$time[R()$s$origin]), ".", ext)
  save_gg <- function(dev) function(file) { r <- good(); ggsave(file, fc_gg(r, input$log), device = dev, width = 10, height = 0.8 + 3 * fc_rows(r), dpi = 300, bg = "white") }
  output$dl_png <- downloadHandler(function() fname("forecast", "png"), save_gg("png"))
  output$dl_pdf <- downloadHandler(function() fname("forecast", "pdf"), save_gg("pdf"))
  output$dl_fc <- downloadHandler(function() fname("forecast", "csv"), function(file) { r <- good(); utils::write.csv(to_long(r$fits, r$s$series, r$s$d$time[r$s$origin], r$s$d$freq), file, row.names = FALSE) })

  # ---- evaluate
  ev <- reactiveVal(NULL)
  observeEvent(input$run_ev, {
    s <- tryCatch({ s <- setup(); validate(need(isTRUE(input$n_origins >= 2 && input$n_origins <= 100 && input$every >= 1), "Use 2 to 100 past dates, at least 1 point apart.")); s }, error = conditionMessage)
    if (!is.list(s)) { if (nzchar(s)) showNotification(s, type = "error"); return() }
    n0 <- round(input$n_origins); by <- round(input$every); up <- input$ext; stack <- isTRUE(input$stack); conf <- isTRUE(input$conf)
    last <- if (input$ev_end == "origin") min(s$origin + 1, length(s$y)) else length(s$y)
    off_stack(function() {
      out <- withProgress(message = "Re-forecasting the past", value = 0, tryCatch({
        r <- rolling(s$d$time, s$y, s$d$freq, union("Baseline", s$models), s$window, s$h, n0, by, modifyList(s$o, list(nsim = 1500, B = min(s$o$B, 50))), s$series, hist = all_series(s$d, s$series), last = last,
                     progress = function(i, n) setProgress(i / n, detail = paste(i, "of", n)))
        r$which <- if ("Ensemble" %in% s$models) c("Weighted ensemble", if (stack) "Stacked ensemble")
        r$raw <- add_learned(r$forecasts, s$d$time, s$y, r$which); r$every <- by; r$conf <- conf
        r$forecasts <- if (conf) calibrate(r$raw, s$d$time, s$y) else r$raw
        if (!is.null(up)) r$forecasts <- rbind(r$forecasts, do.call(rbind, Map(read_external, up$datapath, up$name, MoreArgs = list(series = s$series, freq = s$d$freq))))
        r$s <- s; r$asked <- n0; r$got <- length(unique(r$forecasts$origin_date)); r
      }, error = function(e) { showNotification(conditionMessage(e), type = "error", duration = 12); NULL }))
      if (!is.null(out)) { learned(FALSE); ev(out) }
    })
  })
  # Scores and every summary of them, worked out once; $msg if not possible
  sco <- two_step(function() list(e = req(ev()), log = isTRUE(input$log_score)), function(x) tryCatch({ e <- x$e
    all <- score_long(e$forecasts, e$s$d$time, e$s$y, x$log); if (is.null(all)) stop("None of the target dates have data yet.")
    s <- common_tasks(all); if (!nrow(s)) stop("The models have no dates and horizons in common, so they cannot be compared. Check the dates in the uploaded files, or run more past dates.")
    f <- e$forecasts[paste(e$forecasts$origin_date, e$forecasts$horizon) %in% paste(s$origin_date, s$horizon), ]
    list(e = e, s = s, levels = attr(all, "levels"), sum = summarise_scores(s), by_h = summarise_scores(s, "horizon"), f = f, cover = coverage_curve(f, e$s$d$time, e$s$y), quant = quantile_curve(f, e$s$d$time, e$s$y))
  }, error = function(err) list(msg = conditionMessage(err))))
  sc <- reactive({ x <- sco(); validate(need(is.null(x$msg), x$msg)); x })

  html_out("ev_out", function() req(ev()), function(e) {
    tagList(uiOutput("ev_head"),
      card(card_header(class = "d-flex justify-content-between align-items-center flex-wrap gap-2", "Scores", div(class = "d-flex gap-2", download_btn("dl_sum", "Table"), download_btn("dl_sc", "Every score"), download_btn("dl_ev", "Forecasts"))),
        div(class = "table-responsive", uiOutput("ev_table")), small("WIS (weighted interval score) rewards forecasts that are both close and honest about uncertainty; lower is better. 'Against baseline' below 1 beats assuming nothing changes. Good intervals hold about 50% and 95% of observations.")),
      layout_columns(col_widths = breakpoints(sm = 12, xl = if (length(e$which) || e$conf) c(7, 5) else 12),
        card(card_header("Is the difference real?"), selectInput("dm_ref", "Compare every model with", unique(e$forecasts$model), if ("Baseline" %in% e$forecasts$model) "Baseline", width = "240px"), uiOutput("dm")),
        if (length(e$which) || e$conf) card(card_header(class = "d-flex justify-content-between align-items-center", "What was learned from past dates", actionButton("use_w", "Use in the forecast", class = "btn-sm btn-outline-secondary")), uiOutput("weights"))),
      layout_columns(col_widths = breakpoints(sm = 12, xl = c(6, 6)),
        card(card_header("Where the score comes from"), imageOutput("p_wis", height = "340px")),
        card(card_header("Score by horizon"), imageOutput("p_hor", height = "340px"))),
      layout_columns(col_widths = breakpoints(sm = 12, xl = c(6, 6)),
        card(card_header("Are the forecasts honest?"), radioButtons("cov_kind", NULL, c("Intervals" = "i", "Too high or too low" = "q"), inline = TRUE), imageOutput("p_cov", height = "380px"), uiOutput("cov_note")),
        card(card_header("Forecasts against what happened"), selectInput("p_h", "Horizon", seq_len(e$s$h), width = "140px"), imageOutput("p_roll", height = "auto"), small("Dots: middle forecast. Bars: 95% interval. Black line: observed."))))
  })
  html_out("ev_head", sc, function(x) { e <- x$e; s <- x$s; b <- x$sum[1, ]; n <- length(unique(s$origin_date)); lv <- x$levels
    msg <- if (b$model == "Baseline") "No model beat the baseline here. Assuming nothing changes was the best forecast."
      else paste0(b$model, " scored best", if (is.finite(b$rel_wis)) sprintf(", %d%% better than the baseline", round(100 * (1 - b$rel_wis))), ".")
    p <- if ("Baseline" %in% s$model && b$model != "Baseline") { d <- dm_test(s, every = e$every); d$p[d$model == b$model] } else NA
    tagList(alert("info", strong(msg), sprintf(" Based on %d past dates and %d date-horizon pairs that every model forecast.", n, b$n), if (!is.na(p) && p >= 0.05) " The test below cannot rule out chance.", if (n < 8) " That is few; treat the ranking as tentative."),
      if (e$got < e$asked) alert("warning", sprintf("Only %d of the %d past dates have enough earlier data for a window of %d.", e$got, e$asked, e$s$window)),
      if (length(lv) < length(QL)) alert("info", sprintf("All models are scored on the %d quantiles that the uploaded forecasts also have.", length(lv))),
      if (!is.null(e$failures)) { t <- table(e$failures$model); alert("warning", "Some fits failed: ", paste0(names(t), " (", t, ")", collapse = ", "), ". Those dates are left out for every model.") }) })
  html_out("ev_table", sc, function(x) { a <- x$sum; pc <- function(v) ifelse(is.na(v), "", paste0(round(100 * v), "%"))
    d <- data.frame(Model = a$model, WIS = nice(a$wis), `Against baseline` = ifelse(is.na(a$rel_wis), "", sprintf("%.2f", a$rel_wis)), `Mean absolute error` = nice(a$ae), RMSE = nice(a$rmse),
                    `In 50% interval` = pc(a$in50), `In 95% interval` = pc(a$in95), check.names = FALSE)
    html_table(d, names(d)[-1], TRUE) })
  plot_out("p_wis", sc, function(x, w) plot_wis(x$sum), 340)
  plot_out("p_hor", sc, function(x, w) plot_horizon(x$by_h, x$e$s$d$freq), 340)
  plot_out("p_cov", function() list(x = sc(), q = identical(input$cov_kind, "q")), function(a, w) if (a$q) plot_coverage(a$x$quant, c("Quantile of the forecast", "Observations below it")) else plot_coverage(a$x$cover), 380)
  output$cov_note <- renderUI(small(if (identical(input$cov_kind, "q")) "On the dashed line is right. A model above it forecasts too high, below it too low. An S shape means intervals that are too narrow or too wide." else
    "On the dashed line, intervals hold as many observations as they claim. Below it, the model is overconfident."))
  html_out("dm", function() list(x = sc(), ref = req(input$dm_ref)), function(a) { if (!a$ref %in% a$x$s$model) return(""); d <- dm_test(a$x$s, a$ref, a$x$e$every)
    t <- data.frame(Model = d$model, `WIS difference` = nice(d$diff)); names(t)[2] <- "WIS difference"; enough <- !anyNA(d$p)
    if (enough) { t$`95% interval` <- paste(nice(d$lower), "to", nice(d$upper)); t$p <- ifelse(d$p < 0.001, "< 0.001", sprintf("%.3f", d$p)) }
    tagList(div(class = "table-responsive", HTML(html_table(t, names(t)[-1], TRUE))),
      small(paste0("Below zero: better than ", a$ref, ". "), if (enough) paste0("Diebold-Mariano test over ", attr(d, "n"), " past dates, adjusted for overlapping forecasts. If the interval includes zero, chance could explain the difference. With many models, a small p-value or two can also be chance.") else
        paste0("No test: it needs at least ", attr(d, "need"), " past dates at this horizon, and there are ", attr(d, "n"), ". With fewer it would raise false alarms."))) })
  html_out("weights", function() list(e = req(ev()), d = dat(), o = match(input$origin, fmt_time(dat()$time))), function(a) { e <- a$e; f <- e$raw; note <- if (e$conf) p("Intervals are corrected from each model's past errors, once at least 3 past dates have outcomes."); if (!length(e$which)) return(note); if (is.na(a$o) || !identical(a$d, e$s$d)) return(small("The data changed. Run the evaluation again."))
    m <- setdiff(unique(f$model[f$model %in% MODELS]), c("Baseline", "Ensemble")); if (length(m) < 2) return(small("It needs at least two models besides the baseline."))
    w <- weights_at(f, e$s$d$time, e$s$y, a$o, m); i <- order(-w$w[, 1]); t <- data.frame(Model = m[i], apply(w$w[i, e$which, drop = FALSE], 2, function(v) paste0(round(100 * v), "%")), check.names = FALSE)
    names(t) <- c("Model", sub(" ensemble", "", e$which))
    tagList(if (w$n < MIN_PAST) alert("warning", sprintf("There is too little to learn from: %d of these past dates had outcomes by %s, the date chosen on the left. To use dates before it, set 'Ending at' to that date and run again.", w$n, fmt_time(e$s$d$time[a$o]))) else
      tagList(HTML(html_table(t, names(t)[-1], TRUE)), note, small(sprintf("Weights for a forecast made on %s, from %d past dates whose outcomes were known by then. Models that scored better count for more, and weights stay close to equal while there are few dates.", fmt_time(e$s$d$time[a$o]), w$n)))) })
  observeEvent(input$use_w, { s <- tryCatch(setup(), error = conditionMessage); if (!is.list(s)) return(showNotification(s, type = "error"))
    if (!same(s, ev()$s)) return(showNotification("The settings on the left changed since this evaluation. Run it again first.", type = "warning", duration = 10))
    learned(TRUE); go(s, TRUE) })
  plot_out("p_roll", function() { x <- sc(); req(input$p_h); validate(need(any(x$f$horizon == input$p_h), "No forecasts at this horizon.")); list(x = x, h = as.numeric(input$p_h)) },
           function(a, w) { s <- a$x$e$s; plot_rolling(a$x$f, s$d$time, s$y, s$series, a$h, if (w < 330) 1 else 2) },
           function(a, w) max(480, 60 + 120 * ceiling(length(unique(a$x$f$model)) / if (w < 330) 1 else 2)))
  wcsv <- function(x) function(file) utils::write.csv(x(), file, row.names = FALSE)
  output$dl_sum <- downloadHandler("scores.csv", wcsv(function() sc()$sum))
  output$dl_sc <- downloadHandler("scores-by-date.csv", wcsv(function() sc()$s))
  output$dl_ev <- downloadHandler("past-forecasts.csv", wcsv(function() ev()$forecasts))

  # ---- check the fit
  observeEvent(res(), { m <- setdiff(names(res()$ok), c("Baseline", "Ensemble", LEARNED)); updateSelectInput(session, "fit_model", choices = m, selected = if (isTRUE(input$fit_model %in% m)) input$fit_model else m[1]) })
  fm <- reactive({ r <- R(); validate(need(length(setdiff(names(r$ok), c("Baseline", "Ensemble", LEARNED))) > 0, "Run a model other than the baseline to check its fit.")); req(input$fit_model %in% names(r$ok)); r$ok[[input$fit_model]] })
  fr <- function() list(f = fm(), r = R())
  html_out("fit_verdict", fr, function(x) { f <- x$f; k <- residual_check(f, x$r$s$d$freq)
    tagList(p(strong(f$spec)), if (!is.null(k)) alert(if (k$p < 0.05) "warning" else "success", k$text, sprintf(" (Ljung-Box Q = %.1f, df = %d, p = %s)", k$stat, as.integer(k$df), if (k$p < 0.001) "< 0.001" else sprintf("%.3f", k$p)))) })
  plot_out("fit_plot", fr, function(x, w) { r <- x$r; plot_fit(x$f, r$s$d$time[r$idx], r$s$y[r$idx], r$s$series) }, 300)
  plot_out("resid_plot", fr, function(x, w) plot_resid(x$f, x$r$s$d$time[x$r$idx]), 250)
  plot_out("acf_plot", function() { f <- fm(); validate(need(stats::sd(f$resid, na.rm = TRUE) > 0, "The residuals do not vary.")); f }, function(f, w) plot_acf(f), 250)
  html_out("fit_table", good, function(r) { y <- r$s$y[r$idx]
    d <- do.call(rbind, lapply(unname(r$ok[setdiff(names(r$ok), c("Ensemble", LEARNED))]), function(f) data.frame(Model = f$model, Specification = f$spec, Parameters = if (is.na(f$k)) "" else sprintf("%.3g", f$k),
      AICc = if (is.na(f$aicc)) "" else sprintf("%.1f", f$aicc), `Mean absolute error in the window` = nice(mean(abs(y - f$fitted), na.rm = TRUE)), check.names = FALSE)))
    html_table(d, names(d)[3:5]) })
}

shinyApp(ui, server)
