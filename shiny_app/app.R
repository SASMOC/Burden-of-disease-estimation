# =============================================================================
# Kenya Burden of Diseases - Shiny app
#   From the project folder:  shiny::runApp("shiny_app", launch.browser = TRUE)
# Needs the files written by run_bod.R (dashboard/ and Outputs/).
#   Dashboard    : the full interactive dashboard
#   Explorer     : by county, year, age, sex and condition as map, table, charts or trends
#   Data tables  : every condition x method x all metrics, national and county, plus the
#                  detailed table (county x year x age group x sex x condition)
#   Update data  : add a new tracker extract and rebuild (this computer only)
# =============================================================================
library(shiny)
library(bslib)
library(data.table)

find_root <- function() {
  for (d in c(".", "..")) if (file.exists(file.path(d, "dashboard", "index.html"))) return(normalizePath(d))
  stop("dashboard/index.html not found. Run source(\"run_bod.R\") in the project folder first.")
}
ROOT <- find_root()
P <- function(...) file.path(ROOT, ...)
addResourcePath("bod", P("dashboard"))
options(shiny.maxRequestSize = 1024^3)

METHOD_LEVELS <- c("Consensus", "Triangulated", "Unadjusted", "M1_Facility", "M2_Catchment", "M3_BedCapacity",
                   "M1b_Level4_6", "M5_MOH718", "Bayesian")
NAT_FILE <- P("Outputs", "bod_condition_national_all_metrics.csv")
CTY_FILE <- P("Outputs", "bod_condition_county_all_metrics.parquet")
DET_FILE <- P("Outputs", "bod_detail_county_year_age_sex.parquet")
BAY_FILE <- P("Outputs", "bod_detail_bayes_county_year_ageband.parquet")
BAY_AGES <- c("0-4", "5-14", "15-29", "30-44", "45-59", "60+")
AGES <- c("0 - 1", "1-4", "5-9", "10-14", "15-19", "20-24", "25-29", "30-34", "35-39", "40-44", "45-49",
          "50-54", "55-59", "60-64", "65-69", "70-74", "75-79", "80+", "Unknown")
# filtered on disk, so the whole table is never loaded
detail_query <- function(method, county = "All", year = "All", age = "All", sex = "All") {
  q <- dplyr::filter(arrow::open_dataset(if (method == "Bayesian") BAY_FILE else DET_FILE), .data$method == !!method)
  if (county != "All") q <- dplyr::filter(q, .data$county == !!county)
  if (year != "All") q <- dplyr::filter(q, .data$year == !!as.integer(year))
  if (age != "All") q <- dplyr::filter(q, .data$age_group == !!age)
  if (sex != "All") q <- dplyr::filter(q, .data$sex == !!sex)
  as.data.table(dplyr::collect(q))
}

# tables are re-read only when the file on disk changes
cache <- new.env()
read_cached <- function(path, reader) {
  if (!file.exists(path)) return(NULL)
  stamp <- paste(file.size(path), as.numeric(file.mtime(path)))
  if (!identical(cache[[path]]$stamp, stamp)) cache[[path]] <- list(stamp = stamp, data = as.data.table(reader(path)))
  cache[[path]]$data
}
nat_table <- function() read_cached(NAT_FILE, fread)
cty_table <- function() read_cached(CTY_FILE, arrow::read_parquet)

# updating is offered only for a local session in a full project folder (never on a hosted server)
is_local <- function(session) {
  isTRUE(isolate(session$clientData$url_hostname) %in% c("127.0.0.1", "localhost")) && file.exists(P("run_bod.R"))
}

source(if (file.exists("explorer.R")) "explorer.R" else file.path(ROOT, "shiny_app", "explorer.R"), local = TRUE)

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

source(if (file.exists("forecast.R")) "forecast.R" else file.path(ROOT, "shiny_app", "forecast.R"), local = TRUE)
ui <- page_navbar(
  title = "Kenya Burden of Diseases",
  theme = bs_theme(version = 5, primary = "#084887", secondary = "#27aae1", warning = "#fe7501", "font-size-base" = "1.0625rem"),
  header = tags$head(tags$style(HTML(TEXT_CSS))),
  navbar_options = navbar_options(bg = "#084887", theme = "dark"),
  fillable = c("Dashboard", "Distribution explorer"),
  nav_panel("Dashboard", uiOutput("dash", fill = TRUE)),
  nav_panel("Distribution explorer", explorer_ui()),
  nav_panel("Forecast to 2035", forecast_ui()),
  nav_panel("Data tables",
    layout_sidebar(
      sidebar = sidebar(
        radioButtons("level", "Level", c("National" = "nat", "County" = "cty", "County, year, age and sex" = "det")),
        selectInput("method", "Method", METHOD_LEVELS, "Triangulated"),
        conditionalPanel("input.level == 'cty'", selectInput("county", "County", "All counties")),
        conditionalPanel("input.level == 'det'",
          selectInput("dcounty", "County", "All"), selectInput("dyear", "Year", "All"),
          selectInput("dage", "Age group", c("All", AGES)), selectInput("dsex", "Sex", c("All", "female", "male", "intersex", "Unknown")),
          checkboxInput("suppress", "Hide rows based on fewer than 5 records", TRUE),
          helpText("Single-year values. Bayesian appears here after the models are refitted: six age bands, sex shown as Both, 95% intervals in the _lo and _hi columns, fitted conditions only. Triangulated includes SHA claims; the claims it adds are the same in every year. Consensus is the median of M1, M2, M3 and M1b in each row, so it does not add up to the national and county Consensus tables. Confidential: hiding small rows does not by itself make a table safe to share.")),
        textInput("find", "Condition, ICD-11 code or cause"),
        downloadButton("dl", "Download filtered CSV"),
        helpText("Annual averages. Check small counts before sharing county tables: they may identify individuals.")),
      DT::DTOutput("tbl"))),
  nav_panel("Update data", uiOutput("update_ui"))
)

server <- function(input, output, session) {
  forecast_server(input, output, session, P("Outputs", "bod_trend_2022_2035.parquet"))
  version <- reactiveVal(as.numeric(file.mtime(P("dashboard", "index.html"))))

  explorer_server(input, output, session, version)

  output$dash <- renderUI(tags$iframe(src = sprintf("bod/index.html?v=%.0f", version()),
    title = "Burden of disease dashboard", style = "width:100%;height:calc(100vh - 90px);border:0"))

  observe({
    version()
    d <- cty_table()
    if (!is.null(d)) updateSelectInput(session, "county", choices = c("All counties", sort(unique(d$ck))))
  })

  observe({
    version()
    if (!file.exists(DET_FILE)) return()
    k <- dplyr::collect(dplyr::distinct(dplyr::select(arrow::open_dataset(DET_FILE), county, year)))
    updateSelectInput(session, "dcounty", choices = c("All", sort(unique(k$county))))
    updateSelectInput(session, "dyear", choices = c("All", sort(unique(k$year))))
  })
  # Bayesian is listed in the detailed table once a refit has saved its year and age results
  observeEvent(list(input$level, version()), {
    ch <- if (input$level == "det" && !file.exists(BAY_FILE)) setdiff(METHOD_LEVELS, "Bayesian") else METHOD_LEVELS
    updateSelectInput(session, "method", choices = ch, selected = if (isTRUE(input$method %in% ch)) input$method else "Triangulated")
  })
  # Bayesian has six age bands and no sex split
  observeEvent(list(input$method, input$level), {
    b <- identical(input$method, "Bayesian")
    updateSelectInput(session, "dage", choices = c("All", if (b) BAY_AGES else AGES))
    updateSelectInput(session, "dsex", choices = if (b) c("All") else c("All", "female", "male", "intersex", "Unknown"))
  }, ignoreInit = TRUE)

  # column heading shown in the table and in downloads
  public_names <- function(d) setnames(copy(d), "gbd_cause", "cause", skip_absent = TRUE)

  search_rows <- function(d, code) {
    q <- tolower(trimws(input$find))
    if (!nzchar(q)) return(d)
    d[grepl(q, tolower(d[[code]]), fixed = TRUE) | grepl(q, tolower(condition), fixed = TRUE) | grepl(q, tolower(gbd_cause), fixed = TRUE)]
  }
  filtered <- reactive({
    version()
    if (input$level == "det") {
      validate(need(file.exists(if (input$method == "Bayesian") BAY_FILE else DET_FILE), "Detailed table not found. Run the update first."))
      if (input$method == "Bayesian") validate(need(input$dage %in% c("All", BAY_AGES) && input$dsex == "All", "Updating filters..."))
      d <- detail_query(input$method, input$dcounty, input$dyear, input$dage, input$dsex)
      if (isTRUE(input$suppress)) d <- d[records >= 5]
      return(search_rows(d, "icd11_code")[order(-cases)])
    }
    d <- if (input$level == "nat") nat_table() else cty_table()
    validate(need(!is.null(d), "Result tables not found. Run the update first."))
    d <- d[method == input$method]
    if (input$level == "cty" && isTRUE(input$county != "All counties")) d <- d[ck == input$county]
    search_rows(d, "cond")[order(-cases)]
  })
  output$tbl <- DT::renderDT({
    d <- filtered()
    d <- public_names(d)
    DT::datatable(d, rownames = FALSE, filter = "none", options = list(pageLength = 20, scrollX = TRUE, dom = "tip")) |>
      DT::formatRound(setdiff(names(d)[vapply(d, is.numeric, TRUE)], c("year", "records")), 1)
  }, server = TRUE)
  output$dl <- downloadHandler(
    filename = function() sprintf("bod_%s_%s_%s.csv", input$level, input$method, Sys.Date()),
    content = function(file) fwrite(public_names(filtered()), file))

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
    version(as.numeric(file.mtime(P("dashboard", "index.html"))))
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
