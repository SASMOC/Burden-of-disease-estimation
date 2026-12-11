# =============================================================================
# R/19_burden_workbook.R - one Excel workbook with the burden of disease
# -----------------------------------------------------------------------------
# Reads the files the pipeline has just written and saves yearly averages of the
# estimates (national, cause, county, age and sex), the short-term forecast and the
# comparison with registered deaths. CONFIDENTIAL: small counts are included.
# =============================================================================
bod_burden_workbook <- function(years, out = "Outputs/Kenya_burden_of_disease.xlsx") {
  library(data.table)
  vals <- c("cases", "deaths", "yll", "yld", "dalys")
  key <- function(x) sub("^nairobicity$", "nairobi", gsub("[^a-z]", "", tolower(x)))
  main <- c("Triangulated", "Consensus")
  total <- function(d, by) d[, lapply(.SD, sum, na.rm = TRUE), by = by, .SDcols = vals]

  E <- as.data.table(arrow::read_parquet("Outputs/bod_condition_county_all_metrics.parquet"))
  pop <- fread("config/knbs_population_projection.csv")[year %in% years, .(population = sum(as.numeric(population)) / length(years)), by = ck]
  off <- fread("config/knbs_deaths_national.csv")[year %in% years]
  offc <- fread("config/knbs_registered_deaths_county.csv")[year %in% years, .(registered_deaths = mean(registered)), by = county]
  offc[, ck := key(county)]
  cp <- as.data.table(readRDS("Cache/knbs_county_completeness_2024.rds"))[, .(ck = key(county), expected_2024 = expected)]

  national <- total(E, "method")
  national[, `:=`(pct_of_registered_deaths = 100 * deaths / mean(off$registered), pct_of_expected_deaths = 100 * deaths / mean(off$expected))]

  cause <- total(E[method %in% main], c("method", "gbd_cause"))
  cause[is.na(gbd_cause) | gbd_cause == "", gbd_cause := "Not mapped"]
  cause <- total(cause, c("method", "gbd_cause"))
  setnames(cause, "gbd_cause", "cause")
  setorder(cause, method, -deaths, -cases)

  county <- merge(total(E[method %in% main], c("method", "ck")), offc, by = "ck", all.x = TRUE)
  county <- merge(merge(county, cp, by = "ck", all.x = TRUE), pop, by = "ck", all.x = TRUE)
  county[, `:=`(cases_per_1000 = 1000 * cases / population, deaths_per_1000 = 1000 * deaths / population,
                deaths_over_registered = deaths / registered_deaths)]
  setorder(county, method, county)

  county_cause <- total(E[method %in% main], c("method", "ck", "gbd_cause"))
  county_cause <- merge(county_cause, offc[, .(ck, county)], by = "ck", all.x = TRUE)
  setnames(county_cause, "gbd_cause", "cause")
  setcolorder(county_cause, c("method", "county", "cause"))[, ck := NULL]
  setorder(county_cause, method, county, -deaths)

  ds <- arrow::open_dataset("Outputs/bod_detail_county_year_age_sex.parquet")
  agesex <- as.data.table(dplyr::collect(dplyr::summarise(dplyr::group_by(dplyr::filter(ds, method %in% main), method, age_group, sex),
    cases = sum(cases, na.rm = TRUE), deaths = sum(deaths, na.rm = TRUE), yll = sum(yll, na.rm = TRUE),
    yld = sum(yld, na.rm = TRUE), dalys = sum(dalys, na.rm = TRUE), .groups = "drop")))
  agesex[, (vals) := lapply(.SD, function(v) v / length(years)), .SDcols = vals]
  agesex[, o := suppressWarnings(as.integer(sub("[^0-9].*", "", age_group)))]
  setorder(agesex, method, o, age_group, sex); agesex[, o := NULL]

  forecast <- fread("Outputs/bod_forecast_2035_national.csv")

  by_year <- as.data.table(dplyr::collect(dplyr::summarise(dplyr::group_by(ds, year, method), d = sum(deaths, na.rm = TRUE), .groups = "drop")))
  versus <- off[, .(year, registered_official = registered, expected_official = expected)]
  for (m in c("Triangulated", "Consensus")) versus[, (paste0(m, "_estimate")) := by_year[method == m]$d[match(year, by_year[method == m]$year)]]
  versus[, `:=`(Triangulated_pct_of_registered = 100 * Triangulated_estimate / registered_official, Triangulated_pct_of_expected = 100 * Triangulated_estimate / expected_official)]

  # show the full name of the combined method; "Consensus" stays as the key in the files
  for (d in list(national, cause, county, county_cause, agesex, forecast))
    if ("method" %in% names(d)) d[method == "Consensus", method := "Estimates from combined methods"]
  setnames(versus, "Consensus_estimate", "Combined_methods_estimate")

  notes <- data.table(Item = c("Period", "Figures", "Triangulated", "Estimates from combined methods", "Other methods", "DALYs and YLD", "YLL",
                               "Registered and expected deaths", "Forecast", "Confidentiality", "Written"),
    Detail = c(paste(min(years), "to", max(years)), "Yearly averages unless a year is shown.",
      "Health records raised by claims, programme, other reports and registered deaths. The fuller view.",
      "Median of the facility-adjusted methods. Where another source changes cases, or the vital statistics change deaths, the Triangulated figure is shown.",
      "Shown on the National sheet only. M5 exceeds expected deaths and should not be used for mortality.",
      "Partial: only conditions with a disability weight have YLD, so YLD and DALYs are far too low. Do not rank causes by DALYs.",
      "Years of life lost, CEMA life table.",
      "KNBS Statistical Abstract 2026 (2025 provisional). County expected deaths are from the 2024 completeness file, whose total is higher than the national figure.",
      "2022-2025 rates held constant and applied to the KNBS projected population. 95% credible intervals reflect year-to-year variation in 2022-2025; they assume that level continues and do not cover errors in the data or method.",
      "CONFIDENTIAL. Many county and cause cells rest on very few records. Do not publish or share without review.",
      format(Sys.time(), "%Y-%m-%d %H:%M")))

  sheets <- list(Notes = notes, "Deaths vs registered" = versus, National = national, "National by cause" = cause, County = county[, !"ck"],
                 "County by cause" = county_cause, "Age and sex" = agesex, "Forecast" = forecast,
                 "Official deaths" = off)
  iv <- "Outputs/bod_forecast_intervals.parquet"
  if (file.exists(iv)) {
    v <- as.data.table(arrow::read_parquet(iv))[level == "national" & measure %in% c("cases", "deaths")]
    sheets <- c(sheets, list("Forecast 95pct intervals" = v[, .(cause, method, measure, year, estimate, low95 = low, high95 = high)][order(cause, method, measure, year)]))
  }
  wb <- openxlsx::createWorkbook()
  head_style <- openxlsx::createStyle(fgFill = "#084887", fontColour = "#FFFFFF", textDecoration = "bold", wrapText = TRUE)
  num <- openxlsx::createStyle(numFmt = "#,##0"); dec <- openxlsx::createStyle(numFmt = "#,##0.00")
  for (s in names(sheets)) {
    d <- as.data.frame(sheets[[s]]); n <- nrow(d)
    openxlsx::addWorksheet(wb, s)
    openxlsx::writeData(wb, s, d, headerStyle = head_style)
    openxlsx::freezePane(wb, s, firstRow = TRUE)
    openxlsx::setColWidths(wb, s, seq_along(d), if (s == "Notes") c(32, 110) else 18)
    is_num <- vapply(d, is.numeric, TRUE) & !names(d) %in% "year"
    ratio <- is_num & grepl("per_1000|over_|pct_", names(d))
    if (any(is_num & !ratio)) openxlsx::addStyle(wb, s, num, rows = 1 + seq_len(n), cols = which(is_num & !ratio), gridExpand = TRUE)
    if (any(ratio)) openxlsx::addStyle(wb, s, dec, rows = 1 + seq_len(n), cols = which(ratio), gridExpand = TRUE)
  }
  openxlsx::saveWorkbook(wb, out, overwrite = TRUE)
  cat(sprintf("[burden workbook] %s (%.1f MB)\n", out, file.size(out) / 1e6))
  invisible(sheets)
}
