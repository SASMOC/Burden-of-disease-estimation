# =============================================================================
# R/17_analyzed_export.R - writes analyzed.parquet (project folder)
# One row per county x year x age group x sex x condition x reporting mode x method.
#   mode "Morbidity": cases, prevalence, YLD (and DALYs = YLD)
#   mode "Mortality": deaths, mortality rate, YLL (and DALYs = YLL)
# A cell with both illness and deaths gives two rows. DALYs of a condition in a cell
# are the sum of its two rows. YLD and DALYs exist only where a disability weight is known.
# CONFIDENTIAL: many cells rest on very few records (use `records`). Never commit.
# =============================================================================
bod_export_analyzed <- function(detail = "Outputs/bod_detail_county_year_age_sex.parquet", out = "analyzed.parquet") {
  library(data.table)
  d <- as.data.table(arrow::read_parquet(detail))
  bay <- "Outputs/bod_detail_bayes_county_year_ageband.parquet"
  if (file.exists(bay)) d <- rbindlist(list(d, as.data.table(arrow::read_parquet(bay))), use.names = TRUE, fill = TRUE)
  pre <- c("county", "year", "age_group", "sex", "icd11_code", "condition", "gbd_cause", "method", "records", "population")
  pre <- intersect(pre, names(d))
  rate <- function(x, p) fifelse(p > 0, round(x / p * 1e5, 2), NA_real_)
  m <- d[fcoalesce(cases, 0) > 0 | (fcoalesce(cases, 0) == 0 & fcoalesce(deaths, 0) == 0),
         c(pre, "cases", "yld"), with = FALSE]
  m[, `:=`(mode = "Morbidity", deaths = NA_real_, yll = NA_real_, dalys = yld,
           prevalence_per_100k = rate(cases, population), mortality_per_100k = NA_real_)]
  k <- d[fcoalesce(deaths, 0) > 0, c(pre, "deaths", "yll"), with = FALSE]
  k[, `:=`(mode = "Mortality", cases = NA_real_, yld = NA_real_, dalys = yll,
           prevalence_per_100k = NA_real_, mortality_per_100k = rate(deaths, population))]
  a <- rbindlist(list(m, k), use.names = TRUE)
  setnames(a, c("gbd_cause", "sex", "year"), c("cause", "gender", "year"), skip_absent = TRUE)
  a[, daly_rate_per_100k := rate(dalys, population)]
  setcolorder(a, c("county", "year", "age_group", "gender", "mode", "icd11_code", "condition", "cause", "method", "records", "population",
                   "cases", "deaths", "prevalence_per_100k", "mortality_per_100k", "yll", "yld", "dalys", "daly_rate_per_100k"))
  setorder(a, county, year, age_group, gender, mode, icd11_code, method)
  arrow::write_parquet(a, out, compression = "zstd")
  cat(sprintf("[analyzed] %s rows -> %s (%.0f MB)\n", format(nrow(a), big.mark = ","), out, file.size(out) / 1e6))
  invisible(a[, .N, by = .(method, mode)])
}
