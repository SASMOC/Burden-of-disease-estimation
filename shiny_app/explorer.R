# =============================================================================
# Distribution explorer: burden by county, year, age group, sex and condition,
# shown as a map, table, charts or trends. Sourced by app.R.
#   * Counts are the average per year over the selected years.
#   * Rates = counts of all selected years / KNBS projected person-years.
#   * YLD and DALYs exist only for conditions with a disability weight.
#   * Consensus is aligned so that, for each county and condition, the age, sex and
#     year cells add up to the dashboard's Consensus figure. (Bayesian-only
#     estimates for county-condition pairs with no tracker record, about 0.1% of
#     cases, cannot be split and are not included.)
# =============================================================================
EX_METRICS <- c("Cases per year" = "cases", "Deaths per year" = "deaths", "YLL per year" = "yll",
                "YLD per year" = "yld", "DALYs per year" = "dalys", "Prevalence per 100,000" = "prevalence_per_100k",
                "Mortality per 100,000" = "mortality_per_100k", "YLL rate per 100,000" = "yll_rate_per_100k",
                "YLD rate per 100,000" = "yld_rate_per_100k", "DALY rate per 100,000" = "daly_rate_per_100k")
EX_DIMS <- c("County" = "county", "Year" = "year", "Age group" = "age_group", "Sex" = "sex", "Condition" = "condition")
EX_PAL <- c("#27aae1", "#fe7501", "#084887", "#efca08", "#497048", "#006d77")
EX_SEXCOL <- c(female = "#fe7501", male = "#27aae1", intersex = "#006d77", Unknown = "#9aa5b1")
EX_BANDS <- c("0-4", "5-14", "15-29", "30-44", "45-59", "60+", "Unknown")
ex_band <- function(a) data.table::fcase(
  a %in% c("0 - 1", "1-4"), "0-4", a %in% c("5-9", "10-14"), "5-14", a %in% c("15-19", "20-24", "25-29"), "15-29",
  a %in% c("30-34", "35-39", "40-44"), "30-44", a %in% c("45-49", "50-54", "55-59"), "45-59",
  a %in% c("60-64", "65-69", "70-74", "75-79", "80+"), "60+", default = "Unknown")
# method, year, age group and sex choices come from the data: load_choices() in loader.R
ex_key <- function(x) tolower(gsub("[^A-Za-z]", "", x))
ex_sum <- function(x) if (all(is.na(x))) NA_real_ else sum(x, na.rm = TRUE)

# one method's cells; cached by loader.R until the files change or another method is chosen
ex_load <- function(method) memo("explorer", c("detail", "county"), function() {
  f <- ex_cache_file(method)
  if (fresh_file(f)) { message("explorer: prepared table for ", method); return(data.table::as.data.table(arrow::read_parquet(f))) }
  message("explorer: building ", method, " from the detailed table (slow, needs memory)")
  ex_prepare(method)
}, key = method)
ex_cache_file <- function(method) file.path(FILES$explorer_dir, paste0(gsub("[^A-Za-z0-9_]", "", method), ".parquet"))
# text columns as factors: about a quarter less memory than text, and much less than scanning the detailed table
ex_lean <- function(d) {
  for (j in intersect(c("county", "ck", "age_group", "sex", "icd11_code", "condition", "gbd_cause"), names(d)))
    data.table::set(d, j = j, value = factor(d[[j]]))
  d[]
}
# run after each update (run_bod.R): one prepared table per method, and the filter choices
ex_write_cache <- function() {
  dir.create(FILES$explorer_dir, showWarnings = FALSE)
  ch <- make_choices(); saveRDS(ch, file.path(FILES$explorer_dir, "choices.rds"))
  for (m in ch$detail_methods) { arrow::write_parquet(ex_prepare(m), ex_cache_file(m)); gc() }
  saveRDS(source_sizes(), file.path(FILES$explorer_dir, "sources.rds"))   # written last: marks the set complete
  invisible(ch$detail_methods)
}
ex_prepare <- function(method) {
  if (method == "Bayesian") return(ex_bayes())
  d <- detail_query(method)
  d[, c("population", "prevalence_per_100k", "mortality_per_100k", "daly_rate_per_100k", "method") := NULL]
  d[, ck := ex_key(county)]
  d[is.na(gbd_cause), gbd_cause := "Not mapped"]
  # "CODE - name"; a code without a title shows the code alone
  d[, condition := fifelse(is.na(condition) | tolower(condition) == tolower(icd11_code), toupper(icd11_code), paste0(toupper(icd11_code), " - ", condition))]
  if (method == "Consensus") d <- ex_align(d, load_county()[method == "Consensus"])
  ex_lean(d)
}
# The Bayesian model has county x condition annual averages only: no year, age or
# sex. Each year is given the annual average so that sums over years return it.
# Record counts (for hiding small values) come from the tracker.
ex_bayes <- function() {
  b <- data.table::copy(load_county()[method == "Bayesian"])
  u <- detail_query("Unadjusted")
  u[, ck := ex_key(county)]
  rec <- u[, .(records = sum(records)), by = .(ck, icd11_code)]
  nm <- unique(u[, .(ck, county)], by = "ck"); yrs <- sort(unique(u$year))
  b <- merge(b[, .(ck, icd11_code = cond, condition, gbd_cause, cases, deaths, yll, yld, dalys)], rec, by = c("ck", "icd11_code"), all.x = TRUE)
  b[is.na(records), records := 0L]
  b[, county := nm$county[match(ck, nm$ck)]]
  b[is.na(gbd_cause), gbd_cause := "Not mapped"]
  b[is.na(condition), condition := icd11_code]
  b[, condition := paste0(icd11_code, " - ", condition)]
  d <- b[rep(seq_len(nrow(b)), each = length(yrs))]
  d[, `:=`(year = rep(yrs, nrow(b)), age_group = "All ages", sex = "Both")]
  d[, records := as.integer(records %/% length(yrs) + (match(year, yrs) <= records %% length(yrs)))]
  ex_lean(d)
}
ex_align <- function(d, target) {
  ny <- data.table::uniqueN(d$year)
  w <- d[!is.na(yld) & cases > 0, .(w = yld[1] / cases[1]), by = icd11_code]   # disability weight per condition
  tg <- target[, .(ck, icd11_code = cond, t_cases = cases * ny, t_deaths = deaths * ny, t_yll = yll * ny)]
  d <- merge(d, tg, by = c("ck", "icd11_code"), all.x = TRUE, sort = FALSE)
  d[, rec := sum(records), by = .(ck, icd11_code)]
  for (v in c("cases", "deaths", "yll")) {
    tv <- paste0("t_", v)
    d[, now := sum(get(v)), by = .(ck, icd11_code)]
    # share the dashboard total by the cells' own values; by record counts where those are all zero
    d[!is.na(get(tv)), (v) := data.table::fifelse(now > 0, get(v) * get(tv) / now, get(tv) * records / rec)]
  }
  d[w, on = "icd11_code", yld := cases * i.w]
  d[, dalys := yld + yll]
  d[, c("t_cases", "t_deaths", "t_yll", "now", "rec") := NULL]
  d
}

ex_pop <- function() load_population()

# f: list(years, counties, ages, sexes, causes, conds); an empty entry means "all"
# row numbers of d that match f (NULL = every row); the table itself is never copied
ex_rows <- function(d, f) {
  keep <- NULL
  add <- function(k) keep <<- if (is.null(keep)) k else keep & k
  if (length(f$years)) add(d$year %in% as.integer(f$years))
  if (length(f$counties)) add(d$county %in% f$counties)
  if (length(f$ages)) add(d$age_group %in% f$ages)
  if (length(f$sexes)) add(d$sex %in% f$sexes)
  if (length(f$causes)) add(d$gbd_cause %in% f$causes)
  if (length(f$conds)) add(d$condition %in% f$conds)
  if (is.null(keep)) NULL else which(keep)
}
ex_filter <- function(d, f) { i <- ex_rows(d, f); if (is.null(i)) d else d[i] }

# by: any of county, year, age_group, age_band, sex, condition (or none for one total row)
# Grouped in place on the cached table (no copy of its millions of rows: the hosted app has 1 GB).
ex_summarise <- function(d, pop, f, by = character(), suppress = TRUE) {
  i <- ex_rows(d, f)
  if (!is.null(i) && !length(i)) return(NULL)
  if (is.null(i)) i <- seq_len(nrow(d))
  years <- if (length(f$years)) as.integer(f$years) else sort(unique(d$year))
  ny <- if ("year" %in% by) 1 else length(years)
  # when ages or sexes are restricted or shown separately, rates use only rows that have a population
  known <- rep(TRUE, nrow(d))
  if (length(f$ages)) known <- known & d$age_group != "Unknown"
  if (length(f$sexes)) known <- known & d$sex %in% c("female", "male")
  byx <- lapply(by, function(b) if (b == "age_band") ex_band(d$age_group[i]) else d[[b]][i]); names(byx) <- by
  if (!length(by)) byx <- list(.all = rep(1L, length(i)))   # always grouped: .I is then the row in d
  all_rows <- length(i) == nrow(d)   # no filter: group the whole table without taking a subset
  g <- d[if (all_rows) TRUE else i, .(records = sum(records), cases = ex_sum(cases), deaths = ex_sum(deaths), yll = ex_sum(yll), yld = ex_sum(yld),
              dalys = ex_sum(dalys), rc = ex_sum(cases * known[.I]), rd = ex_sum(deaths * known[.I]), ry = ex_sum(yll * known[.I]),
              rl = ex_sum(yld * known[.I]), ra = ex_sum(dalys * known[.I])), by = byx]
  if (!length(by)) g[, .all := NULL]
  for (b in intersect(by, c("county", "age_group", "sex", "condition"))) if (is.factor(g[[b]])) data.table::set(g, j = b, value = droplevels(g[[b]]))

  p <- pop[year %in% years]
  if (length(f$counties)) p <- p[ck %in% ex_key(f$counties)]
  if (length(f$ages)) p <- p[age_group %in% f$ages]
  if (length(f$sexes)) p <- p[sex %in% f$sexes]
  pby <- intersect(by, c("county", "year", "age_group", "age_band", "sex"))
  if ("county" %in% pby) { p <- data.table::copy(p); p[, county := as.character(d$county)[match(ck, as.character(d$ck))]] }
  if ("age_band" %in% pby) { p <- data.table::copy(p); p[, age_band := ex_band(age_group)] }
  for (b in intersect(pby, names(g))) if (is.factor(g[[b]])) data.table::set(g, j = b, value = as.character(g[[b]]))
  if (length(pby)) {
    pp <- p[, .(py = sum(as.numeric(population))), by = pby]
    g <- merge(g, pp, by = pby, all.x = TRUE, sort = FALSE)
  } else g[, py := if (nrow(p)) sum(as.numeric(p$population)) else NA_real_]
  g[, population := py / ny]
  g[, `:=`(prevalence_per_100k = rc / py * 1e5, mortality_per_100k = rd / py * 1e5, yll_rate_per_100k = ry / py * 1e5,
           yld_rate_per_100k = rl / py * 1e5, daly_rate_per_100k = ra / py * 1e5)]
  for (v in c("cases", "deaths", "yll", "yld", "dalys")) g[, (v) := get(v) / ny]
  g[, c("rc", "rd", "ry", "rl", "ra", "py") := NULL]
  g[, hidden := suppress & records < 5]
  if (any(g$hidden)) for (v in unname(EX_METRICS)) g[hidden == TRUE, (v) := NA_real_]
  data.table::setcolorder(g, c(by, "records", "population", unname(EX_METRICS), "hidden"))
  g[]
}

ex_order <- function(g, by) {
  if ("age_group" %in% by) g[, age_group := factor(age_group, age_order(c(load_choices()$ages, as.character(age_group))))]
  if ("age_band" %in% by) g[, age_band := factor(age_band, EX_BANDS)]
  g
}
ex_fmt <- function(v, rate) ifelse(is.na(v), "not available", format(round(v, if (rate) 1 else 0), big.mark = ",", trim = TRUE, scientific = FALSE))

ex_layout <- function(p, xt = "", yt = "", ...) plotly::layout(p, font = list(size = 15), xaxis = list(title = xt, gridcolor = "#e8edf2", automargin = TRUE),
  yaxis = list(title = yt, gridcolor = "#e8edf2", automargin = TRUE), plot_bgcolor = "white", paper_bgcolor = "white",
  legend = list(orientation = "h", y = 1.08), ...) |> plotly::config(displaylogo = FALSE)

# ---- UI ----------------------------------------------------------------------
explorer_ui <- function(ch = load_choices()) {
  meth <- unique(c(ch$methods, ch$detail_methods))
  layout_sidebar(
    sidebar = sidebar(width = 330,
      selectInput("ex_method", "Method", method_choices(meth), pick(meth, "Triangulated")),
      actionLink("ex_src", "ⓘ Triangulated sources"),
      selectInput("ex_metric", "Metric (map, charts, trends)", EX_METRICS, "cases"),
      selectizeInput("ex_counties", "County", NULL, multiple = TRUE, options = list(placeholder = "All counties")),
      checkboxGroupInput("ex_years", "Year", ch$years, ch$years, inline = TRUE),
      selectizeInput("ex_ages", "Age group", ch$ages, multiple = TRUE, options = list(placeholder = "All ages")),
      selectizeInput("ex_sexes", "Sex", ch$sexes, multiple = TRUE, options = list(placeholder = "All")),
      selectizeInput("ex_causes", "Cause", NULL, multiple = TRUE, options = list(placeholder = "All causes")),
      selectizeInput("ex_conds", "Condition (ICD-11)", NULL, multiple = TRUE, options = list(placeholder = "All conditions")),
      checkboxInput("ex_suppress", "Hide values based on fewer than 5 records", TRUE),
      helpText("Counts are yearly averages of the selected years. Rates use KNBS projected population. Bayesian has county and condition only: no year, age or sex. Triangulated adds SHA claims (county, age, sex) and other sources to Estimates from combined methods. Estimates from combined methods is about 0.1% below the dashboard, which also counts model estimates for places with no records. Confidential: hidden values can sometimes be worked out from totals.")),
    tags$style(".ex-box .value-box-area{padding:.6rem 1rem;gap:0} .ex-box .value-box-value{font-size:2.35rem;font-weight:700;margin:0} .ex-box .value-box-title{font-size:17px} .ex-box .value-box-title{margin:0}"),
    uiOutput("ex_boxes"),
    uiOutput("ex_bayes"),
    uiOutput("ex_tri"),
    helpText("Where another source changes the case count (programme data such as TB, HIV, asthma and diabetes, SHA claims or service utilisation), every method shows the Triangulated cases. Methods differ in cases only where no other source applies. Deaths differ by method."),
    uiOutput("ex_note"),
    navset_card_underline(id = "ex_view", full_screen = TRUE, selected = "Table",
      nav_panel("Map", leaflet::leafletOutput("ex_map", height = 620)),
      nav_panel("Table",
        selectizeInput("ex_by", "Break down by (remove any to add them together). Largest case counts first.", EX_DIMS, unname(EX_DIMS), multiple = TRUE, width = "100%"),
        div(downloadButton("ex_dl", "Download this table (CSV)", class = "btn-sm")),
        DT::DTOutput("ex_tbl")),
      nav_panel("Charts",
        radioButtons("ex_chart", "Distribution by", c("Age and sex" = "pyramid", "Age group" = "age_group", "Sex" = "sex",
          "Year" = "year", "Condition (top 20)" = "condition", "County" = "county"), inline = TRUE),
        plotly::plotlyOutput("ex_plot", height = "720px")),
      nav_panel("Trends",
        radioButtons("ex_split", "One line for each", c("Total only" = "none", "Sex" = "sex", "Age band" = "age_band",
          "County (up to 6)" = "county", "Condition (up to 6)" = "condition"), inline = TRUE),
        plotly::plotlyOutput("ex_trend", height = "480px"),
        uiOutput("ex_records"),
        helpText("Observed years only. A change over time can reflect changes in reporting or coverage as well as in disease. Projections are on the Forecast tab."))
    ))
}

# ---- server ------------------------------------------------------------------
explorer_server <- function(input, output, session, version) {
  # every choice is refreshed from the data after each rebuild, keeping what is still valid
  observe({
    version(); ch <- load_choices()
    meth <- unique(c(ch$methods, ch$detail_methods)); m <- isolate(input$ex_method)
    updateSelectInput(session, "ex_method", choices = method_choices(meth), selected = if (isTRUE(m %in% meth)) m else pick(meth, "Triangulated"))
    updateSelectizeInput(session, "ex_counties", choices = ch$counties, selected = intersect(isolate(input$ex_counties), ch$counties))
    updateCheckboxGroupInput(session, "ex_years", choices = ch$years, selected = ch$years, inline = TRUE)
    updateSelectizeInput(session, "ex_ages", choices = ch$ages, selected = intersect(isolate(input$ex_ages), ch$ages))
    updateSelectizeInput(session, "ex_sexes", choices = ch$sexes, selected = intersect(isolate(input$ex_sexes), ch$sexes))
  })
  observeEvent(input$ex_src, showModal(tri_modal(conds = sub(" .*", "", input$ex_conds), causes = input$ex_causes)))
  # the Triangulated entry names the data behind it for the condition, cause and metric chosen
  observe({
    version(); ch <- load_choices(); meth <- unique(c(ch$methods, ch$detail_methods))
    lab <- method_choices(meth, conds = sub(" .*", "", input$ex_conds), causes = input$ex_causes, metric = input$ex_metric)
    updateSelectInput(session, "ex_method", choices = lab, selected = if (isTRUE(isolate(input$ex_method) %in% meth)) isolate(input$ex_method) else pick(meth, "Triangulated"))
  })
  dat <- reactive({
    version()
    validate(need(has_file("detail"), "Detailed table not found. Run the update first."))
    req(input$ex_method)
    withProgress(message = "Loading data...", ex_load(input$ex_method))
  })
  observeEvent(dat(), {
    d <- dat()
    updateSelectizeInput(session, "ex_causes", choices = sort(unique(as.character(d$gbd_cause))), selected = isolate(input$ex_causes), server = TRUE)
  })
  # the condition list follows the chosen causes
  observe({
    d <- dat(); cs <- input$ex_causes
    ch <- sort(unique(as.character(if (length(cs)) d$condition[d$gbd_cause %in% cs] else d$condition)))
    updateSelectizeInput(session, "ex_conds", choices = ch, selected = intersect(isolate(input$ex_conds), ch), server = TRUE)
  })

  filt <- reactive({
    validate(need(length(input$ex_years) > 0, "Choose at least one year."))
    bayes <- identical(input$ex_method, "Bayesian")        # year, age and sex filters cannot apply to it
    list(years = if (!bayes) input$ex_years, counties = input$ex_counties, ages = if (!bayes) input$ex_ages, sexes = if (!bayes) input$ex_sexes,
         causes = input$ex_causes, conds = input$ex_conds)
  }) |> debounce(500)
  summ <- function(by = character(), f = filt()) {
    if (identical(input$ex_method, "Bayesian")) validate(need(!any(c("year", "age_group", "age_band", "sex") %in% by),
      "The Bayesian model has no year, age or sex split. Choose County or Condition, or another method."))
    g <- ex_summarise(dat(), ex_pop(), f, by, isTRUE(input$ex_suppress))
    validate(need(!is.null(g), "No records match these choices."))
    g
  }
  metric_label <- reactive(names(EX_METRICS)[match(input$ex_metric, EX_METRICS)])
  is_rate <- reactive(grepl("per_100k", input$ex_metric))

  total <- reactive(summ())
  output$ex_boxes <- renderUI({
    t1 <- total()
    box <- function(title, v, sub, col) value_box(title, ex_fmt(v, FALSE), p(class = "mb-0", sub), theme = value_box_theme(bg = col, fg = "#ffffff"), max_height = "165px", class = "ex-box")
    layout_columns(fill = FALSE,
      box("Cases per year", t1$cases, paste(ex_fmt(t1$prevalence_per_100k, TRUE), "per 100,000"), "#084887"),
      box("Deaths per year", t1$deaths, paste(ex_fmt(t1$mortality_per_100k, TRUE), "per 100,000"), "#a84d00"),
      box("YLL per year", t1$yll, paste(ex_fmt(t1$yll_rate_per_100k, TRUE), "per 100,000"), "#006d77"),
      box("DALYs per year (partial)", t1$dalys, paste("YLD", ex_fmt(t1$yld, FALSE), "(partial)"), "#497048"))
  })
  output$ex_bayes <- renderUI(if (identical(input$ex_method, "Bayesian")) div(class = "alert alert-info py-2 mb-2",
    "Bayesian: yearly averages by county and condition only. The year, age and sex filters and breakdowns do not apply. Where no model was fitted for a county and condition, the figure is the classical combined estimate."))
  output$ex_tri <- renderUI(if (isTRUE(input$ex_method == "Triangulated")) div(class = "alert alert-info py-2 mb-2",
    "Triangulated: Estimates from combined methods raised where SHA claims or another source is higher. TB cases follow programme notifications exactly (TIBU register where available, e.g. Kirinyaga), HIV cases are people living with HIV, set to the national figure (about 1.4 million, shared by people on ART in each county), and diabetes cases are people living with diabetes, set to the national figure (about 850,000, shared by outpatient diabetes diagnoses). Sex-specific conditions (for example prostate or cervical cancer, pregnancy and delivery) appear only in the possible sex. Claims cover April to November 2025 only, so the cases they add are the same in every year: do not read its trend as change over time. Claims also count people with insurance claims for check-ups and screening, not only illness."))
  output$ex_note <- renderUI({
    d <- dat(); i <- ex_rows(d, filt()); if (is.null(i)) i <- seq_len(nrow(d))
    cs <- d$cases[i]
    if (!length(i) || sum(cs) <= 0) return(NULL)
    cover <- 100 * sum(cs[!is.na(d$yld[i])]) / sum(cs)
    if (cover >= 99.5) return(NULL)
    div(class = "alert alert-warning py-2 mb-2", sprintf(
      "YLD and DALYs are incomplete: only %.0f%% of the selected cases have a disability weight. Conditions without one are left out of YLD and DALYs.", cover))
  })

  # ---- map: always all counties; chosen counties are outlined ----
  output$ex_map <- leaflet::renderLeaflet({
    f <- filt(); f$counties <- NULL
    g <- summ("county", f); g[, ck := ex_key(county)]
    s <- load_shapes(); i <- match(s$ck, g$ck)
    v <- g[[input$ex_metric]][i]
    validate(need(any(!is.na(v)), "No values to map for this metric and selection (YLD and DALYs need a disability weight)."))
    pal <- leaflet::colorNumeric(c("#e3f3fb", "#8fd0ee", "#27aae1", "#1673b1", "#084887", "#04244a"), v, na.color = "#d9d9d9")
    line <- function(m) ex_fmt(g[[m]][i], grepl("per_100k", m))
    why <- ifelse(is.na(i), "No records", ifelse(g$hidden[i], "Fewer than 5 records (hidden)", ""))
    tip <- lapply(sprintf("<b>%s</b><br>%s%s", s$NAME_1, ifelse(nzchar(why), paste0(why, "<br>"), ""),
      do.call(paste, c(lapply(seq_along(EX_METRICS), function(k) paste0(names(EX_METRICS)[k], ": ", line(EX_METRICS[[k]]))), sep = "<br>"))), htmltools::HTML)
    sel <- s$ck %in% ex_key(input$ex_counties)
    m <- leaflet::leaflet(s, options = leaflet::leafletOptions(zoomSnap = 0.25)) |>
      leaflet::addPolygons(fillColor = pal(v), fillOpacity = 1, color = "#ffffff", weight = 1, label = tip,
        highlightOptions = leaflet::highlightOptions(color = "#fe7501", weight = 3, bringToFront = TRUE)) |>
      leaflet::addLegend("bottomright", pal = pal, values = v[!is.na(v)], title = metric_label(), opacity = 1) |>
      htmlwidgets::onRender("function(el){var map=this;el.style.background='#ffffff';var fit=function(){map.invalidateSize();map.fitBounds([[-4.75,33.85],[5.55,41.95]])};fit();setTimeout(fit,400);}")
    if (any(sel)) m <- leaflet::addPolylines(m, data = s[sel, ], color = "#fe7501", weight = 3, opacity = 1)
    m
  })

  # ---- table ----
  tbl <- reactive({
    by <- input$ex_by
    if (identical(input$ex_method, "Bayesian")) { by <- intersect(by, c("county", "condition")); if (!length(by)) by <- c("county", "condition") }
    g <- ex_order(summ(if (length(by)) by else character()), by)
    data.table::setorderv(g, "cases", -1L, na.last = TRUE)   # rows with values first; hidden rows last
    g
  })
  output$ex_tbl <- DT::renderDT({
    g <- data.table::copy(tbl())
    g[, hidden := ifelse(hidden, "hidden (<5 records)", "")]
    g[hidden != "", records := NA]
    labs <- c(county = "County", year = "Year", age_group = "Age group", sex = "Sex", condition = "Condition",
              records = "Records", population = "Population", stats::setNames(names(EX_METRICS), EX_METRICS), hidden = "Note")
    num <- setdiff(names(g), c("county", "year", "age_group", "sex", "condition", "records", "hidden"))
    DT::datatable(g, rownames = FALSE, colnames = unname(labs[names(g)]), filter = "top",
                  options = list(pageLength = 15, scrollX = TRUE, dom = "tip"), class = "display nowrap compact") |>
      DT::formatRound(setdiff(num, c("population", count_cols(g))), 1) |> DT::formatRound(intersect(num, c("population", count_cols(g))), 0)
  }, server = TRUE)
  output$ex_dl <- downloadHandler(
    filename = function() sprintf("bod_%s_%s_%s.csv", input$ex_method, paste(c(input$ex_by, "table"), collapse = "_"), Sys.Date()),
    content = function(file) {
      g <- whole_counts(tbl()); g[hidden == TRUE, records := NA]
      data.table::fwrite(g[, method := method_label(input$ex_method)], file)
    })

  # ---- charts ----
  output$ex_plot <- plotly::renderPlotly({
    kind <- input$ex_chart; m <- input$ex_metric
    by <- if (kind == "pyramid") c("age_group", "sex") else kind
    f <- filt()
    g <- ex_order(summ(by, f), by)
    g[, value := get(m)]
    validate(need(any(!is.na(g$value)), "No values for this metric and selection."))
    tip <- paste0(metric_label(), ": ", ex_fmt(g$value, is_rate()))
    g[, tip := tip]
    if (kind == "pyramid") {
      g <- g[sex %in% c("female", "male") & age_group != "Unknown" & !is.na(value)]
      validate(need(nrow(g) > 0, "No female or male values with a known age."))
      g[, side := ifelse(sex == "male", -value, value)]
      top <- max(g$value); ticks <- pretty(c(-top, top), 7)
      p <- plotly::plot_ly(orientation = "h")
      for (sx in c("male", "female")) {
        z <- g[sex == sx][order(age_group)]
        p <- plotly::add_bars(p, x = z$side, y = as.character(z$age_group), name = sx, marker = list(color = EX_SEXCOL[[sx]]),
                              text = paste0(sx, ", ", z$age_group, "<br>", z$tip), hoverinfo = "text", textposition = "none")
      }
      p <- ex_layout(p, metric_label(), "", barmode = "relative", bargap = 0.15)
      return(plotly::layout(p, xaxis = list(tickvals = ticks, ticktext = format(abs(ticks), big.mark = ",", trim = TRUE, scientific = FALSE)),
                            yaxis = list(categoryorder = "array", categoryarray = levels(g$age_group), dtick = 1, tickfont = list(size = 13))))
    }
    g <- g[!is.na(value)]
    if (kind %in% c("condition", "county")) {
      data.table::setorder(g, -value)
      if (kind == "condition") g <- head(g, 20)
      g[, lab := substr(as.character(get(kind)), 1, 60)]
      p <- plotly::plot_ly(g, x = ~value, y = ~lab, type = "bar", orientation = "h", marker = list(color = "#084887"),
                           text = paste0(g[[kind]], "<br>", g$tip), hoverinfo = "text", textposition = "none")
      p <- ex_layout(p, metric_label(), "")
      return(plotly::layout(p, yaxis = list(categoryorder = "array", categoryarray = rev(g$lab), dtick = 1, tickfont = list(size = if (kind == "county") 12 else 14))))
    }
    xv <- as.character(g[[kind]])
    cols <- if (kind == "sex") unname(EX_SEXCOL[xv]) else "#084887"
    ord <- if (kind == "age_group") age_order(xv) else if (kind == "sex") in_order(xv, SEX_ORDER) else sort(unique(xv))
    p <- plotly::plot_ly(x = xv, y = g$value, type = "bar", marker = list(color = cols),
                         text = paste0(xv, "<br>", g$tip), hoverinfo = "text", textposition = "none")
    p <- ex_layout(p, names(EX_DIMS)[match(kind, EX_DIMS)], metric_label())
    plotly::layout(p, xaxis = list(type = "category", categoryorder = "array", categoryarray = ord))
  })

  # ---- trends ----
  output$ex_records <- renderUI({
    d <- dat(); i <- ex_rows(d, filt()); if (is.null(i)) i <- seq_len(nrow(d))
    r <- d[i, .(n = sum(records)), by = year][order(year)]
    if (nrow(r)) p(class = "text-muted small mb-1", paste(if (identical(isolate(input$ex_method), "Triangulated")) "Records behind these choices (tracker records plus claims patients):" else "Tracker records behind these choices:", paste0(r$year, ": ", format(r$n, big.mark = ",", trim = TRUE), collapse = " | ")))
  })
  output$ex_trend <- plotly::renderPlotly({
    split <- input$ex_split; m <- input$ex_metric; f <- filt()
    validate(need(!identical(input$ex_method, "Bayesian"), "The Bayesian model has yearly averages only, so there is no trend. Choose another method."))
    validate(need(length(f$years) > 1, "Choose at least two years to see a trend."))
    dim <- if (split == "none") character() else split
    if (split %in% c("county", "condition")) {
      r <- summ(split, f)
      data.table::setorderv(r, "cases", -1, na.last = TRUE)
      top <- head(r[[split]], 6)
      if (split == "county") f$counties <- top else f$conds <- top
    }
    g <- summ(c("year", dim), f)
    g[, value := get(m)]
    g[, series := if (length(dim)) as.character(get(dim)) else "Total"]
    if (split == "age_band") g <- g[series != "Unknown"]
    if (split == "sex") g <- g[series %in% c("female", "male")]
    g <- g[!is.na(value)]
    validate(need(nrow(g) > 0, "No values for this metric and selection."))
    keys <- unique(g$series)
    if (split == "age_band") keys <- intersect(EX_BANDS, keys)
    cols <- if (split == "sex") EX_SEXCOL[keys] else stats::setNames(rep_len(EX_PAL, length(keys)), keys)
    p <- plotly::plot_ly()
    for (k in keys) {
      z <- g[series == k][order(year)]
      p <- plotly::add_trace(p, x = z$year, y = z$value, type = "scatter", mode = "lines+markers", name = substr(k, 1, 45),
        line = list(color = cols[[k]], width = 2, shape = "spline", smoothing = 0.6), marker = list(color = cols[[k]], size = 9),
        text = paste0(k, ", ", z$year, "<br>", metric_label(), ": ", ex_fmt(z$value, is_rate()), "<br>Records: ", format(z$records, big.mark = ",", trim = TRUE)), hoverinfo = "text")
    }
    p <- ex_layout(p, "Year", metric_label(), showlegend = TRUE)
    plotly::layout(p, xaxis = list(tickvals = sort(unique(g$year)), tickformat = "d"), yaxis = list(rangemode = "tozero"),
                   legend = list(orientation = "h", y = -0.2))
  })
}
