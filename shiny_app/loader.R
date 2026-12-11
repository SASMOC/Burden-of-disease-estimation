# =============================================================================
# loader.R - every file the Shiny app reads, in one place. Sourced first by app.R;
# explorer.R and forecast.R call the load_*() functions below, never a path.
#
#   * Lazy: nothing is read until a load_*() function is first called.
#   * Cached: a file is re-read only when its size or modification time changes,
#     so a rebuild (Update data tab) is picked up without restarting the app.
#   * The detailed tables are large: they are filtered on disk (detail_query)
#     and never loaded whole.
# =============================================================================
library(data.table)

# ---- project folder and file registry ---------------------------------------
find_root <- function() {
  for (d in c(".", "..")) if (file.exists(file.path(d, "dashboard", "index.html"))) return(normalizePath(d))
  stop("dashboard/index.html not found. Run source(\"run_bod.R\") in the project folder first.")
}
ROOT <- find_root()
P <- function(...) file.path(ROOT, ...)

FILES <- list(
  # dashboard (served as static HTML in the Dashboard tab)
  dashboard       = P("dashboard", "index.html"),
  # result tables written by run_bod.R
  national        = P("Outputs", "bod_condition_national_all_metrics.csv"),
  county          = P("Outputs", "bod_condition_county_all_metrics.parquet"),
  detail          = P("Outputs", "bod_detail_county_year_age_sex.parquet"),
  detail_bayes    = P("Outputs", "bod_detail_bayes_county_year_ageband.parquet"),
  # short-term forecast (R/18_forecast_2035.R; file names are historical)
  trend           = P("Outputs", "bod_trend_2022_2035.parquet"),
  intervals       = P("Outputs", "bod_forecast_intervals.parquet"),
  # explorer tables and filter choices prepared after each run (explorer.R: ex_write_cache), so the
  # hosted app reads one small file instead of scanning the detailed table (memory)
  explorer_dir    = P("Outputs", "explorer"),
  # reference data
  population      = P("config", "knbs_population_projection.csv"),
  deaths_national = P("config", "knbs_deaths_national.csv"),
  deaths_county   = P("config", "knbs_registered_deaths_county.csv"),
  shapes          = P("kenya_shape_files", "gadm41_KEN_1.shp"),
  # pipeline entry point (its presence enables the Update data tab)
  run_bod         = P("run_bod.R")
)
has_file <- function(name) file.exists(FILES[[name]])
# a prepared file is used only if the files it was made from are unchanged since (same sizes, recorded in
# sources.rds when it was written). Sizes, not times: a hosted server does not keep file times.
SOURCE_FILES <- c("national", "county", "detail", "detail_bayes")
source_sizes <- function() vapply(SOURCE_FILES, function(n) if (has_file(n)) file.size(FILES[[n]]) else NA_real_, numeric(1))
fresh_file <- function(f, from = NULL) {
  s <- file.path(FILES$explorer_dir, "sources.rds")
  file.exists(f) && file.exists(s) && identical(readRDS(s), source_sizes())
}

# ---- cache ------------------------------------------------------------------
.cache <- new.env()
# a file's fingerprint; changes whenever the file is rewritten
file_stamp <- function(name) {
  f <- FILES[[name]]
  if (!file.exists(f)) return(NA_character_)
  paste(file.size(f), as.numeric(file.mtime(f)))
}
# value of fun(), kept until any of the named files changes. One value per slot:
# a new key in the same slot replaces the old value (keeps memory down).
memo <- function(slot, files, fun, key = "") {
  stamp <- paste(c(key, vapply(files, file_stamp, "")), collapse = "|")
  hit <- .cache[[slot]]
  if (!is.null(hit) && identical(hit$stamp, stamp)) return(hit$data)
  data <- fun()
  .cache[[slot]] <- list(stamp = stamp, data = data)
  data
}
# a whole file as a data.table (NULL if it does not exist)
read_file <- function(name, reader) {
  if (!has_file(name)) return(NULL)
  memo(name, name, function() as.data.table(reader(FILES[[name]])))
}
clear_cache <- function() rm(list = ls(.cache, all.names = TRUE), envir = .cache)

# ---- loaders ----------------------------------------------------------------
load_national        <- function() read_file("national", fread)
load_county          <- function() read_file("county", arrow::read_parquet)
load_population      <- function() read_file("population", fread)
# forecast: projected years kept to FORECAST_YEARS after the last estimated year.
# The data cover only a few years, so a longer projection would mostly be guesswork;
# older files that run further ahead are cut here.
FORECAST_YEARS <- 2
forecast_end <- function(t) max(t$year[t$type == "Estimated"]) + FORECAST_YEARS
load_trend <- function() {
  if (!has_file("trend")) return(NULL)
  memo("trend", "trend", function() { t <- as.data.table(arrow::read_parquet(FILES$trend)); t[year <= forecast_end(t)] })
}
load_intervals <- function() {
  t <- load_trend(); if (is.null(t) || !has_file("intervals")) return(NULL)
  memo("intervals", c("intervals", "trend"), function() as.data.table(arrow::read_parquet(FILES$intervals))[year <= forecast_end(t)])
}
load_deaths_national <- function() read_file("deaths_national", fread)
load_deaths_county   <- function() read_file("deaths_county", fread)

# county boundaries (sf), simplified, with a matching key column ck
load_shapes <- function() {
  if (!has_file("shapes")) return(NULL)
  memo("shapes", "shapes", function() {
    s <- sf::st_simplify(sf::st_read(FILES$shapes, quiet = TRUE), dTolerance = 500, preserveTopology = TRUE)
    s$ck <- tolower(gsub("[^A-Za-z]", "", s$NAME_1))
    s
  })
}

# detailed table (county x year x age group x sex x condition), filtered on disk
detail_query <- function(method, county = "All", year = "All", age = "All", sex = "All") {
  q <- dplyr::filter(arrow::open_dataset(FILES[[if (method == "Bayesian") "detail_bayes" else "detail"]]), .data$method == !!method)
  if (county != "All") q <- dplyr::filter(q, .data$county == !!county)
  if (year != "All") q <- dplyr::filter(q, .data$year == !!as.integer(year))
  if (age != "All") q <- dplyr::filter(q, .data$age_group == !!age)
  if (sex != "All") q <- dplyr::filter(q, .data$sex == !!sex)
  as.data.table(dplyr::collect(q))
}

# ---- filter choices ----------------------------------------------------------
# Every dropdown and checkbox in the app is filled from the data, never from a
# fixed list: a new year, method, age group or sex in the outputs appears in the
# app after the next rebuild. The vectors below only set the display ORDER of
# values that exist; values not listed are added at the end.
METHOD_ORDER <- c("Consensus", "Triangulated", "Unadjusted", "M1_Facility", "M2_Catchment", "M3_BedCapacity",
                  "M1b_Level4_6", "M5_MOH718", "Bayesian")
SEX_ORDER <- c("female", "male", "intersex", "Both", "Unknown")
in_order <- function(x, hint) { x <- unique(as.character(x[!is.na(x)])); c(intersect(hint, x), sort(setdiff(x, hint))) }
# age groups by their lower bound ("0 - 1", "1-4", ..., "80+"), "Unknown" last
age_order <- function(x) {
  x <- unique(as.character(x[!is.na(x)]))
  lo <- suppressWarnings(as.numeric(sub("^\\s*([0-9]+).*", "\\1", x)))
  x[order(is.na(lo), lo, x)]
}
distinct_cols <- function(name, cols) {
  if (!has_file(name)) return(NULL)
  as.data.table(dplyr::collect(dplyr::distinct(dplyr::select(arrow::open_dataset(FILES[[name]]), dplyr::all_of(cols)))))
}
# list(methods, detail_methods, counties, years, ages, sexes, bayes_ages, bayes_sexes)
load_choices <- function() memo("choices", c("national", "county", "detail", "detail_bayes"), function() {
  f <- file.path(FILES$explorer_dir, "choices.rds")
  if (fresh_file(f, c("national", "county", "detail", "detail_bayes"))) return(readRDS(f))
  make_choices()
})
make_choices <- function() {
  d <- distinct_cols("detail", c("method", "county", "year", "age_group", "sex"))
  b <- distinct_cols("detail_bayes", c("method", "age_group", "sex"))
  m <- unique(c(load_national()$method, load_county()$method))
  list(methods        = in_order(m, METHOD_ORDER),                       # national and county tables
       detail_methods = in_order(c(d$method, b$method), METHOD_ORDER),   # detailed table
       counties       = sort(unique(d$county)),
       years          = sort(unique(d$year)),
       ages           = age_order(d$age_group),
       sexes          = in_order(d$sex, SEX_ORDER),
       bayes_ages     = age_order(b$age_group),
       bayes_sexes    = in_order(b$sex, SEX_ORDER))
}
# counts (cases, deaths, YLL, YLD, DALYs and their intervals) are shown and downloaded as whole
# numbers; rates per 100,000 keep their decimals. The result files keep exact values.
count_cols <- function(d) grep("^(cases|deaths|yll|yld|dalys)(_lo|_hi|_low|_high)?$", names(d), value = TRUE)
whole_counts <- function(d) { d <- data.table::copy(data.table::as.data.table(d)); for (j in count_cols(d)) data.table::set(d, j = j, value = round(d[[j]])); d }
# the preferred value if it is a choice, else the first choice
pick <- function(choices, preferred) if (length(preferred) && preferred[1] %in% choices) preferred[1] else choices[1]

# ---- versioning -------------------------------------------------------------
# changes after each rebuild; the app's reactive "version" follows it
dashboard_version <- function() as.numeric(file.mtime(FILES$dashboard))

# ---- which data stand behind "Triangulated" ----------------------------------
# Outputs/bod_triangulated_sources.csv (written by each run): cond, sc = sources of the
# cases, sd = source of the deaths. The label names them for the current choice.
load_sources <- function() {
  f <- file.path("Outputs", "bod_triangulated_sources.csv"); f <- file.path(dirname(dirname(FILES$national)), f)
  if (!file.exists(f) || !has_file("national")) return(NULL)
  memo("sources", "national", function() {
    s <- fread(f, colClasses = "character")
    g <- unique(load_national()[, .(cond = tolower(cond), gbd_cause = as.character(gbd_cause))])
    merge(s[, cond := tolower(cond)], g, by = "cond", all.x = TRUE)
  })
}
tri_label <- function(conds = NULL, causes = NULL, metric = "cases") {
  s <- load_sources(); if (is.null(s)) return("Triangulated")
  if (length(conds)) s <- s[cond %in% tolower(conds)] else if (length(causes)) s <- s[gbd_cause %in% causes]
  keys <- if (grepl("daly", metric)) c("sc", "sd") else if (grepl("death|yll|mortal", metric)) "sd" else "sc"
  found <- unlist(lapply(keys, function(k) unlist(strsplit(s[[k]][!is.na(s[[k]]) & nzchar(s[[k]])], " + ", fixed = TRUE))))
  order <- c("KHIS aggregate", "Programme data (TB register)", "Programme data (national figure)", "SHA claims", "SHA utilisation", "KNBS vital statistics")
  found <- order[order %in% found]
  paste0("Triangulated (", if (length(found)) paste(found, collapse = " + ") else "health records only", ")")
}
# the name shown for a method; "Consensus" stays as the key in the files
method_label <- function(x) ifelse(x == "Consensus", "Estimates from combined methods", x)

# method choices with the Triangulated entry named by its sources
method_choices <- function(methods, ...) stats::setNames(methods, ifelse(methods == "Triangulated", tri_label(...), method_label(methods)))
# pop-up listing the sources behind "Triangulated" for the current choice
tri_modal <- function(conds = NULL, causes = NULL) {
  txt <- c(sc = tri_label(conds, causes, "cases"), sd = tri_label(conds, causes, "deaths"))
  what <- if (length(conds)) paste(toupper(conds), collapse = ", ") else if (length(causes)) paste(causes, collapse = ", ") else "All conditions"
  inside <- function(z) sub("\\)$", "", sub("^Triangulated \\(", "", z))
  shiny::modalDialog(title = "Triangulated: sources used", easyClose = TRUE, footer = shiny::modalButton("Close"),
    shiny::tags$p(shiny::tags$b(what)), shiny::tags$p(shiny::tags$b("Cases: "), inside(txt[["sc"]])), shiny::tags$p(shiny::tags$b("Deaths: "), inside(txt[["sd"]])),
    shiny::tags$p(class = "text-muted small", "KHIS aggregate: county totals reported in KHIS. Programme data: TB register or a national programme figure. SHA claims: April to November 2025, not scaled up. SHA utilisation: unique patients over 12 months. KNBS vital statistics: registered deaths by cause, adjusted for completeness."))
}
