# "Forecast to 2035" tab. Reads Outputs/bod_trend_2022_2035.parquet written by
# R/18_forecast_2035.R (estimated 2022-2025, projected 2026-2035).
FC_METRICS <- c("Cases" = "cases", "Deaths" = "deaths", "DALYs (partial)" = "dalys", "Years of life lost" = "yll",
                "Years lived with disability (partial)" = "yld", "Cases per 100,000" = "cases_rate",
                "Deaths per 100,000" = "deaths_rate", "DALYs per 100,000 (partial)" = "dalys_rate")

forecast_ui <- function() {
  layout_sidebar(
    sidebar = sidebar(width = 300,
      selectInput("fc_county", "County", "Kenya"),
      selectizeInput("fc_cause", "Cause", "All conditions"),
      selectInput("fc_metric", "Measure", FC_METRICS),
      downloadButton("fc_dl", "Download table"),
      helpText("Shaded bands are 95% credible intervals, from how much each series varied from year to year in 2022-2025. They assume that level continues, and do not cover errors in the data or method. No bands for DALYs or years lived with disability."), helpText("2022-2025 are estimates, not observed counts. To compare them with official deaths, choose All conditions and Deaths. Registered deaths are those recorded by civil registration (2025 provisional); expected deaths are the official estimate of all deaths.", "2022-2025 are estimates from the data. 2026-2035 hold the 2022-2025 rates of each county, age group, sex and condition constant and apply the KNBS projected population, so only population growth and ageing change the figures. DALYs and years lived with disability cover only the few conditions with a disability weight, so they are far too low. Years of life lost cover all conditions."),
      helpText("Triangulated adds claims, programme and other sources to health records. Consensus uses health records only. The gap between them shows how much the data sources disagree. It is not a confidence interval.")),
    card(full_screen = TRUE, card_header("Trend 2022-2035"), plotly::plotlyOutput("fc_plot", height = "420px")),
    card(card_header("Table"), tableOutput("fc_tab")))
}

forecast_server <- function(input, output, session, file) {
  # official registered (county and national) and expected (national only) deaths
  cfg <- file.path(dirname(dirname(file)), "config")
  ckey <- function(x) sub("city$", "", gsub("[^a-z]", "", tolower(x)))
  official <- reactive({
    if (input$fc_metric != "deaths" || input$fc_cause != "All conditions") return(NULL)
    if (input$fc_county == "Kenya") {
      o <- data.table::fread(file.path(cfg, "knbs_deaths_national.csv"))
      data.table::data.table(year = o$year, Registered = o$registered, Expected = o$expected)
    } else {
      o <- data.table::fread(file.path(cfg, "knbs_registered_deaths_county.csv"))
      o <- o[ckey(o$county) == ckey(input$fc_county), ]
      data.table::data.table(year = o$year, Registered = o$registered)
    }
  })
  trend <- reactivePoll(10000, session, function() as.character(file.mtime(file)),
                        function() if (file.exists(file)) data.table::as.data.table(arrow::read_parquet(file)))
  observeEvent(trend(), {
    t <- trend()
    updateSelectInput(session, "fc_county", choices = c("Kenya", sort(unique(t$county))), selected = "Kenya")
    updateSelectizeInput(session, "fc_cause", choices = c("All conditions", sort(unique(t$cause))), selected = "All conditions", server = TRUE)
  })
  dat <- reactive({
    t <- trend(); validate(need(!is.null(t), "Forecast not found. Run the update first."))
    req(input$fc_county, input$fc_cause)
    if (input$fc_county != "Kenya") t <- t[county == input$fc_county]
    # population is repeated on every cause row: take it once per county and year
    pop <- unique(t[, .(county, year, population)])[, .(population = sum(population)), by = year]
    if (input$fc_cause != "All conditions") t <- t[cause == input$fc_cause]
    x <- t[, lapply(.SD, sum, na.rm = TRUE), by = .(method, year, type), .SDcols = c("cases", "deaths", "yll", "yld", "dalys")]
    x <- merge(x, pop, by = "year")
    x[, `:=`(cases_rate = cases / population * 1e5, deaths_rate = deaths / population * 1e5, dalys_rate = dalys / population * 1e5)]
    data.table::setorder(x, method, year)
    x
  })
  # 95% credible intervals for the projected years (cases, deaths, years of life lost)
  intervals <- reactivePoll(10000, session, function() as.character(file.mtime(file.path(dirname(file), "bod_forecast_intervals.parquet"))), function() {
    p <- file.path(dirname(file), "bod_forecast_intervals.parquet")
    if (file.exists(p)) data.table::as.data.table(arrow::read_parquet(p))
  })
  band <- reactive({
    v <- intervals(); m <- sub("_rate$", "", input$fc_metric)
    if (is.null(v) || !m %in% c("cases", "deaths", "yll")) return(NULL)
    lev <- if (input$fc_county == "Kenya") "national" else "county"
    b <- v[v$level == lev & v$place == input$fc_county & v$cause == input$fc_cause & v$measure == m, ]
    if (!nrow(b)) return(NULL)
    if (grepl("_rate$", input$fc_metric)) {          # same relative width on the rate
      x <- dat(); r <- x[[input$fc_metric]][match(paste(b$method, b$year), paste(x$method, x$year))]
      k <- r / b$estimate; b$low <- b$low * k; b$high <- b$high * k
    }
    b
  })
  output$fc_plot <- plotly::renderPlotly({
    x <- dat(); m <- input$fc_metric
    cols <- c(Triangulated = "#fe7501", Consensus = "#084887")
    p <- plotly::plot_ly()
    b <- band()
    if (!is.null(b)) for (md in names(cols)) {
      z <- b[b$method == md, ]; if (!nrow(z)) next
      z <- z[order(z$year), ]
      p <- plotly::add_ribbons(p, x = z$year, ymin = z$low, ymax = z$high, name = paste(md, "95% interval"), line = list(width = 0),
                               fillcolor = plotly::toRGB(cols[[md]], 0.18), inherit = FALSE)
    }
    for (md in names(cols)) for (tp in c("Estimated", "Projected")) {
      z <- x[method == md & (type == tp | (tp == "Projected" & year == max(x$year[x$type == "Estimated"])))]
      if (!nrow(z)) next
      p <- plotly::add_trace(p, x = z$year, y = z[[m]], type = "scatter", mode = "lines+markers", name = paste(md, tolower(tp)),
                             line = list(color = cols[[md]], width = 3, dash = if (tp == "Projected") "dash" else "solid"),
                             marker = list(color = cols[[md]], size = 7))
    }
    off <- official()
    for (v in intersect(c("Registered", "Expected"), names(off)))
      p <- plotly::add_trace(p, x = off$year, y = off[[v]], type = "scatter", mode = "lines+markers", name = paste(v, "deaths (official)"),
                             line = list(color = if (v == "Registered") "#27aae1" else "#497048", width = 3), marker = list(size = 7))
    plotly::layout(p, xaxis = list(dtick = 1, title = ""), yaxis = list(title = names(FC_METRICS)[FC_METRICS == m], rangemode = "tozero"),
                   legend = list(orientation = "h"))
  })
  wide <- reactive({
    x <- dat(); m <- input$fc_metric
    w <- data.table::dcast(x, year + type ~ method, value.var = m)
    data.table::setnames(w, c("year", "type"), c("Year", "Type"))
    data.table::setnames(w, intersect(c("Consensus", "Triangulated"), names(w)), paste(intersect(c("Consensus", "Triangulated"), names(w)), "(estimate)"))
    b <- band()
    if (!is.null(b)) for (md in c("Consensus", "Triangulated")) {
      z <- b[b$method == md, ]; i <- match(w$Year, z$year)
      data.table::set(w, j = paste(md, "95% low"), value = z$low[i]); data.table::set(w, j = paste(md, "95% high"), value = z$high[i])
    }
    off <- official()
    if (!is.null(off)) for (v in setdiff(names(off), "year")) data.table::set(w, j = paste(v, "(official)"), value = off[[v]][match(w$Year, off$year)])
    w
  })
  output$fc_tab <- renderTable(wide()[, Year := as.character(Year)][], digits = 0, format.args = list(big.mark = ","))
  output$fc_dl <- downloadHandler(function() paste0("forecast_2035_", gsub("[^A-Za-z]+", "_", paste(input$fc_county, input$fc_cause, input$fc_metric)), ".csv"),
                                  function(file) data.table::fwrite(wide(), file))
}
