# =============================================================================
# Kenya Burden of Disease - Shiny app
#   From the project folder:  shiny::runApp("shiny_app", launch.browser = TRUE)
# Needs the files written by run_bod.R (dashboard/ and Outputs/).
#   Dashboard    : the full interactive dashboard
#   Data tables  : every condition x method x all metrics, national and county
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

METHOD_LEVELS <- c("Consensus", "Unadjusted", "M1_Facility", "M2_Catchment", "M3_BedCapacity",
                   "M1b_Level4_6", "M5_MOH718", "Bayesian")
NAT_FILE <- P("Outputs", "bod_condition_national_all_metrics.csv")
CTY_FILE <- P("Outputs", "bod_condition_county_all_metrics.parquet")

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

ui <- page_navbar(
  title = "Kenya Burden of Disease",
  theme = bs_theme(version = 5, primary = "#084887", secondary = "#27aae1", warning = "#fe7501"),
  navbar_options = navbar_options(bg = "#084887", theme = "dark"),
  fillable = "Dashboard",
  nav_panel("Dashboard", uiOutput("dash", fill = TRUE)),
  nav_panel("Data tables",
    layout_sidebar(
      sidebar = sidebar(
        radioButtons("level", "Level", c("National" = "nat", "County" = "cty")),
        selectInput("method", "Method", METHOD_LEVELS, "Consensus"),
        conditionalPanel("input.level == 'cty'", selectInput("county", "County", "All counties")),
        textInput("find", "Condition, ICD-11 code or cause"),
        downloadButton("dl", "Download filtered CSV"),
        helpText("Annual averages. Check small counts before sharing county tables: they may identify individuals.")),
      DT::DTOutput("tbl"))),
  nav_panel("Update data", uiOutput("update_ui"))
)

server <- function(input, output, session) {
  version <- reactiveVal(as.numeric(file.mtime(P("dashboard", "index.html"))))

  output$dash <- renderUI(tags$iframe(src = sprintf("bod/index.html?v=%.0f", version()),
    title = "Burden of disease dashboard", style = "width:100%;height:calc(100vh - 90px);border:0"))

  observe({
    version()
    d <- cty_table()
    if (!is.null(d)) updateSelectInput(session, "county", choices = c("All counties", sort(unique(d$ck))))
  })

  filtered <- reactive({
    version()
    d <- if (input$level == "nat") nat_table() else cty_table()
    validate(need(!is.null(d), "Result tables not found. Run the update first."))
    d <- d[method == input$method]
    if (input$level == "cty" && isTRUE(input$county != "All counties")) d <- d[ck == input$county]
    q <- tolower(trimws(input$find))
    if (nzchar(q)) d <- d[grepl(q, tolower(cond), fixed = TRUE) | grepl(q, tolower(condition), fixed = TRUE) |
                            grepl(q, tolower(gbd_cause), fixed = TRUE)]
    d[order(-cases)]
  })
  output$tbl <- DT::renderDT({
    d <- filtered()
    DT::datatable(d, rownames = FALSE, filter = "none", options = list(pageLength = 20, scrollX = TRUE, dom = "tip")) |>
      DT::formatRound(names(d)[vapply(d, is.numeric, TRUE)], 1)
  }, server = TRUE)
  output$dl <- downloadHandler(
    filename = function() sprintf("bod_%s_%s_%s.csv", input$level, input$method, Sys.Date()),
    content = function(file) fwrite(filtered(), file))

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
