# =============================================================================
# Kenya Burden of Diseases - Shiny app
#   From the project folder:  shiny::runApp("shiny_app", launch.browser = TRUE)
# Needs the files written by run_bod.R (dashboard/ and Outputs/).
# Every file the app reads is listed and loaded in loader.R (lazy, cached).
#   Dashboard    : the full interactive dashboard
#   Explorer     : by county, year, age, sex and condition as map, table, charts or trends
#   Forecast     : 2022-2025 estimates plus a two-year projection by county and cause (forecast.R)
#   Data tables  : every condition x method x all metrics, national and county, plus the
#                  detailed table (county x year x age group x sex x condition)
#   Update data  : add a new tracker extract and rebuild (this computer only)
#   Ask (button) : assistant on every tab (assistant.R, Claude API, needs ANTHROPIC_API_KEY)
# =============================================================================
library(shiny)
library(bslib)
library(data.table)

# all data access goes through loader.R (paths, lazy loading, cache)
APP_DIR <- if (file.exists("loader.R")) "." else "shiny_app"
source(file.path(APP_DIR, "loader.R"), local = TRUE)
addResourcePath("bod", dirname(FILES$dashboard))
options(shiny.maxRequestSize = 1024^3)

# filter choices come from the data (load_choices() in loader.R); CH0 fills the page
# when it first opens, and the server refreshes every choice after each rebuild
CH0 <- load_choices()

# updating is offered only for a local session in a full project folder (never on a hosted server)
is_local <- function(session) {
  isTRUE(isolate(session$clientData$url_hostname) %in% c("127.0.0.1", "localhost")) && has_file("run_bod")
}

source(file.path(APP_DIR, "explorer.R"), local = TRUE)
source(file.path(APP_DIR, "forecast.R"), local = TRUE)
source(file.path(APP_DIR, "assistant.R"), local = TRUE)   # "Ask" panel (Claude API; needs ANTHROPIC_API_KEY)

# text sizes follow the KNBS KDHS portal: 17px text, 15px smallest, 19px menu, 22px title
TEXT_CSS <- "
  body { font-family: Inter, -apple-system, BlinkMacSystemFont, 'Segoe UI', Roboto, Helvetica, Arial, sans-serif; }
  .navbar .navbar-brand { font-size: 22.5px; font-weight: 700; }
  .navbar .nav-link, .navbar-nav > li > a { font-size: 19px; }
  .card .nav-link { font-size: 18px; }
  .help-block, .form-text, .shiny-input-container .help-block { font-size: 15px; }
  table.dataTable, .dataTables_info, .dataTables_paginate { font-size: 16px; }
  .leaflet-container, .leaflet-tooltip { font-size: 15px; }
"

ui <- page_navbar(
  id = "nav",
  title = "Kenya Burden of Diseases",
  theme = bs_theme(version = 5, primary = "#084887", secondary = "#27aae1", warning = "#fe7501", "font-size-base" = "1.0625rem"),
  header = tagList(tags$head(tags$style(HTML(TEXT_CSS))), assistant_ui()),
  navbar_options = navbar_options(bg = "#084887", theme = "dark"),
  fillable = c("Dashboard", "Distribution explorer"),
  nav_panel("Dashboard", uiOutput("dash", fill = TRUE)),
  nav_panel("Distribution explorer", explorer_ui()),
  nav_panel("Forecast", forecast_ui()),
  nav_panel("Data tables",
    layout_sidebar(
      sidebar = sidebar(
        radioButtons("level", "Level", c("National" = "nat", "County" = "cty", "County, year, age and sex" = "det")),
        selectInput("method", "Method", method_choices(CH0$methods), pick(CH0$methods, "Consensus")),
        conditionalPanel("input.level == 'cty'", selectInput("county", "County", "All counties")),
        conditionalPanel("input.level == 'det'",
          selectInput("dcounty", "County", c("All", CH0$counties)), selectInput("dyear", "Year", c("All", CH0$years)),
          selectInput("dage", "Age group", c("All", CH0$ages)), selectInput("dsex", "Sex", c("All", CH0$sexes)),
          checkboxInput("suppress", "Hide rows based on fewer than 5 records", TRUE),
          helpText("Single-year values. Bayesian appears here after the models are refitted: six age bands, sex shown as Both, 95% intervals in the _lo and _hi columns, fitted conditions only. Triangulated includes SHA claims; the claims it adds are the same in every year. Estimates from combined methods is the median of M1, M2, M3 and M1b in each row, so it does not add up to the national and county Estimates from combined methods tables. Confidential: hiding small rows does not by itself make a table safe to share.")),
        textInput("find", "Condition, ICD-11 code or cause"),
        downloadButton("dl", "Download filtered CSV"),
        helpText("Annual averages. Check small counts before sharing county tables: they may identify individuals.")),
      DT::DTOutput("tbl"))),
  nav_panel("Update data", uiOutput("update_ui"))
)

server <- function(input, output, session) {
  version <- reactiveVal(dashboard_version())

  explorer_server(input, output, session, version)
  forecast_server(input, output, session)
  assistant_server(input, output, session)

  output$dash <- renderUI(tags$iframe(src = sprintf("bod/index.html?v=%.0f", version()),
    title = "Burden of disease dashboard", style = "width:100%;height:calc(100vh - 90px);border:0"))

  observe({
    version()
    d <- load_county()
    if (!is.null(d)) updateSelectInput(session, "county", choices = c("All counties", sort(unique(d$ck))))
  })

  choices <- reactive({ version(); load_choices() })
  keep <- function(id, ch, default = ch[1]) if (isTRUE(isolate(input[[id]]) %in% ch)) isolate(input[[id]]) else default

  observe({
    ch <- choices()
    updateSelectInput(session, "dcounty", choices = c("All", ch$counties), selected = keep("dcounty", c("All", ch$counties)))
    updateSelectInput(session, "dyear", choices = c("All", ch$years), selected = keep("dyear", c("All", ch$years)))
  })
  # national and county tables list their own methods; the detailed table lists the
  # methods it holds (Bayesian once a refit has saved its year and age results)
  observeEvent(list(input$level, choices()), {
    ch <- if (input$level == "det") choices()$detail_methods else choices()$methods
    updateSelectInput(session, "method", choices = method_choices(ch), selected = keep("method", ch, pick(ch, "Consensus")))
  })
  # age groups and sexes follow the chosen method (Bayesian: its own age bands, no sex split)
  observeEvent(list(input$method, input$level, choices()), {
    b <- identical(input$method, "Bayesian"); ch <- choices()
    ages <- c("All", if (b) ch$bayes_ages else ch$ages)
    sexes <- c("All", if (!b) ch$sexes)
    updateSelectInput(session, "dage", choices = ages, selected = keep("dage", ages))
    updateSelectInput(session, "dsex", choices = sexes, selected = keep("dsex", sexes))
  }, ignoreInit = TRUE)

  # column heading shown in the table and in downloads
  public_names <- function(d) { d <- setnames(copy(d), "gbd_cause", "cause", skip_absent = TRUE); if ("method" %in% names(d)) d[, method := method_label(as.character(method))]; d[] }

  search_rows <- function(d, code) {
    q <- tolower(trimws(input$find))
    if (!nzchar(q)) return(d)
    d[grepl(q, tolower(d[[code]]), fixed = TRUE) | grepl(q, tolower(condition), fixed = TRUE) | grepl(q, tolower(gbd_cause), fixed = TRUE)]
  }
  filtered <- reactive({
    version()
    if (input$level == "det") {
      validate(need(has_file(if (input$method == "Bayesian") "detail_bayes" else "detail"), "Detailed table not found. Run the update first."))
      if (input$method == "Bayesian") validate(need(input$dage %in% c("All", choices()$bayes_ages) && input$dsex == "All", "Updating filters..."))
      # the whole detailed table (millions of rows) does not fit in the hosted app's memory
      validate(need(input$dcounty != "All", "Choose a county: the detailed table for all counties is too large to show at once. National and county totals are under the other levels, and the County & age explorer adds up any selection."))
      d <- detail_query(input$method, input$dcounty, input$dyear, input$dage, input$dsex)
      if (isTRUE(input$suppress)) d <- d[records >= 5]
      return(search_rows(d, "icd11_code")[order(-cases)])
    }
    d <- if (input$level == "nat") load_national() else load_county()
    validate(need(!is.null(d), "Result tables not found. Run the update first."))
    d <- d[method == input$method]
    if (input$level == "cty" && isTRUE(input$county != "All counties")) d <- d[ck == input$county]
    search_rows(d, "cond")[order(-cases)]
  })
  output$tbl <- DT::renderDT({
    d <- filtered()
    d <- public_names(whole_counts(d))
    DT::datatable(d, rownames = FALSE, filter = "none", options = list(pageLength = 20, scrollX = TRUE, dom = "tip")) |>
      DT::formatRound(setdiff(names(d)[vapply(d, is.numeric, TRUE)], c("year", "records", count_cols(d))), 1) |>
      DT::formatRound(count_cols(d), 0)
  }, server = TRUE)
  output$dl <- downloadHandler(
    filename = function() sprintf("bod_%s_%s_%s.csv", input$level, input$method, Sys.Date()),
    content = function(file) fwrite(public_names(whole_counts(filtered())), file))

  # ---- update ---------------------------------------------------------------
  output$update_ui <- renderUI({
    if (!is_local(session)) return(div(class = "alert alert-info m-3",
      "Updating is switched off here. Patient records should stay on the analyst's computer: run the app locally to add data."))
    layout_sidebar(
      sidebar = sidebar(
        fileInput("newfile", "New KHIS Tracker extract (optional)", accept = c(".csv", ".gz", ".rds", ".parquet")),
        radioButtons("bayes", "Bayesian models", c("Use saved fits (minutes)" = "cache", "Refit changed conditions (hours)" = "update")),
        checkboxInput("force", "Rebuild even if nothing changed", FALSE),
        actionButton("run", "Update estimates", class = "btn-primary"),
        helpText("The file is copied to incoming/ on this computer. Keep this window open until the run finishes.")),
      card(card_header(textOutput("status")), verbatimTextOutput("log")))
  })

  job <- reactiveVal(NULL)
  state <- reactiveVal("No update running.")
  logfile <- tempfile(fileext = ".log")

  observeEvent(input$run, {
    req(is_local(session))
    if (!is.null(job()) && job()$is_alive()) return(showNotification("An update is already running.", type = "warning"))
    if (!is.null(input$newfile)) {
      dir.create(P("incoming"), showWarnings = FALSE)
      safe <- gsub("[^A-Za-z0-9._-]", "_", basename(input$newfile$name))
      file.copy(input$newfile$datapath, P("incoming", paste0(format(Sys.time(), "%Y%m%d_%H%M%S_"), safe)))
    }
    job(callr::r_bg(function(root, bayes, force) {
      setwd(root)
      assign("BOD_BAYES_MODE", bayes, envir = globalenv()); assign("BOD_FORCE", force, envir = globalenv())
      source("run_bod.R", local = globalenv())
    }, args = list(root = ROOT, bayes = input$bayes, force = isTRUE(input$force)), stdout = logfile, stderr = "2>&1", supervise = TRUE))
    state("Update running...")
  })

  observe({
    j <- job(); req(j)
    if (j$is_alive()) return(invalidateLater(2000))
    ok <- identical(j$get_exit_status(), 0L)
    state(if (ok) "Update finished. The dashboard and tables have been reloaded." else "Update failed. See the log below.")
    version(dashboard_version())
    job(NULL)
  })
  output$status <- renderText(state())
  output$log <- renderText({
    j <- job(); state(); if (!is.null(j) && j$is_alive()) invalidateLater(2000)
    if (!file.exists(logfile)) return("")
    paste(utils::tail(readLines(logfile, warn = FALSE), 40), collapse = "\n")
  })
}

shinyApp(ui, server)

