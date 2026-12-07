# =============================================================================
# R/18_forecast_2035.R - projection a few years ahead (horizon_end; run_bod uses 2 years)
# -----------------------------------------------------------------------------
# Demographic projection of the Triangulated and Consensus figures:
#   rate   = mean annual count 2022-2025 / mean KNBS population 2022-2025,
#            for each county x age group x sex x condition
#   future = rate x KNBS projected population of that county, age and sex
# Rows with unknown age or sex follow the county's total population.
# Rates are held CONSTANT. Four years of reporting data cannot identify a time
# trend (record volumes moved with reporting), so only population growth and
# ageing change the figures. Consensus is the lower view (health records only),
# Triangulated the fuller view (adds claims, programme and other sources).
# Outputs:
#   forecast_2035.parquet               every cell, projected years (CONFIDENTIAL)
#   Outputs/bod_trend_2022_2035.parquet county x year x cause, estimated + projected
#   Outputs/bod_forecast_2035_national.csv
# =============================================================================
bod_forecast_2035 <- function(years, horizon_end = max(years) + 2,
                              detail = "Outputs/bod_detail_county_year_age_sex.parquet",
                              pop_file = "config/knbs_population_projection.csv",
                              out = "forecast_2035.parquet") {
  library(data.table)
  fy <- (max(years) + 1):horizon_end
  pop <- fread(pop_file)
  pop[, population := as.numeric(population)]
  if (max(pop$year) < horizon_end) stop("KNBS projection ends in ", max(pop$year))
  pop <- pop[, .(population = sum(population)), by = .(ck, sex, year, age_group)]
  tot <- pop[, .(population = sum(population)), by = .(ck, year)]
  base_pop <- pop[year %in% years, .(p0 = mean(population)), by = .(ck, sex, age_group)]
  base_tot <- tot[year %in% years, .(t0 = mean(population)), by = ck]

  d <- as.data.table(dplyr::collect(dplyr::filter(arrow::open_dataset(detail), method %in% c("Triangulated", "Consensus"))))
  d[, ck := .ckey(county)]
  vals <- c("cases", "deaths", "yll", "yld", "dalys")
  nz <- function(x) fcoalesce(as.numeric(x), 0)
  cause_cols <- c("county", "ck", "gbd_cause", "method", "year")
  obs <- d[, lapply(.SD, function(v) sum(nz(v))), by = cause_cols, .SDcols = vals]
  b <- d[, lapply(.SD, function(v) sum(nz(v)) / length(years)), by = .(county, ck, age_group, sex, icd11_code, condition, gbd_cause, method), .SDcols = vals]
  rm(d); gc(verbose = FALSE)
  yld_known <- b$yld > 0 | b$cases == 0                 # YLD stays empty where there is no disability weight
  b <- merge(b[, yk := yld_known], base_pop, by = c("ck", "sex", "age_group"), all.x = TRUE, sort = FALSE)
  b <- merge(b, base_tot, by = "ck", all.x = TRUE, sort = FALSE)
  if (anyNA(b$t0)) stop("KNBS population missing for: ", paste(unique(b[is.na(t0), county]), collapse = ", "))

  writer <- NULL; sink <- arrow::FileOutputStream$create(out); trend <- list()
  for (y in fy) {
    p_y <- pop[year == y, .(ck, sex, age_group, p1 = population)]
    x <- merge(b, p_y, by = c("ck", "sex", "age_group"), all.x = TRUE, sort = FALSE)
    x <- merge(x, tot[year == y, .(ck, t1 = population)], by = "ck", all.x = TRUE, sort = FALSE)
    x[, k := fifelse(!is.na(p1) & !is.na(p0), p1 / p0, t1 / t0)]
    for (v in vals) set(x, j = v, value = x[[v]] * x$k)
    x[yk == FALSE, `:=`(yld = NA_real_)]
    x[, `:=`(year = y, population = as.numeric(p1))]
    trend[[length(trend) + 1]] <- x[, lapply(.SD, function(v) sum(nz(v))), by = cause_cols, .SDcols = vals]
    tab <- arrow::arrow_table(x[, .(county, year = as.integer(year), age_group, gender = sex, icd11_code, condition,
                                    cause = gbd_cause, method, population = as.numeric(population), cases, deaths, yll, yld, dalys)])
    if (is.null(writer)) writer <- arrow::ParquetFileWriter$create(tab$schema, sink,
        properties = arrow::ParquetWriterProperties$create(tab$schema$names, compression = "zstd"))
    writer$WriteTable(tab, chunk_size = 200000)
    rm(x, tab); gc(verbose = FALSE)
  }
  writer$Close(); sink$close()

  tr <- rbindlist(c(list(obs[, type := "Estimated"]), lapply(trend, function(t) t[, type := "Projected"])), use.names = TRUE)
  tr <- merge(tr, tot, by = c("ck", "year"), all.x = TRUE)
  setnames(tr, "gbd_cause", "cause"); tr[is.na(cause), cause := "Not mapped"]
  arrow::write_parquet(tr, "Outputs/bod_trend_2022_2035.parquet")
  nat <- tr[, lapply(.SD, sum), by = .(method, type, year), .SDcols = c(vals, "population")]
  nat[, population := tot[, sum(population), by = year]$V1[match(nat$year, tot[, sum(population), by = year]$year)]]
  setorder(nat, method, year)
  fwrite(nat, "Outputs/bod_forecast_2035_national.csv")
  cat(sprintf("[forecast] %d-%d -> %s (%.0f MB) | Outputs/bod_trend_2022_2035.parquet\n", min(fy), max(fy), out, file.size(out) / 1e6))
  invisible(nat)
}
