# =============================================================================
# R/22_forecast_intervals.R - 95% credible intervals for the forecast to 2035
# -----------------------------------------------------------------------------
# For each series (cause x method x place), the yearly log rates 2022-2025 are
#   z_t = level + e_t,  e_t ~ N(0, s2)
# with a flat prior on the level and a scaled inverse chi-square prior on s2
# whose scale is the typical year-to-year variance of all series of the same
# method, measure and place type (empirical Bayes). The posterior predictive of
# a future year is a Student t; chance variation of small counts is added.
# Interval = central projection x exp(-/+ t x sd).
# It ASSUMES the 2022-2025 level continues: it does not widen with distance and
# does not cover errors in the data, the method or the population projection.
# =============================================================================
suppressMessages(library(data.table))
IV_NU0 <- 3
IV_MEASURES <- c("cases", "deaths", "yll")

# x: one row per series and year with columns id, year, value, population
bod_interval_stats <- function(x) {
  x[, z := log(pmax(value, 0.5) / population)]
  x[, .(n = .N, v = if (.N > 1) var(z) else 0, rate = sum(value) / sum(population), mean_count = mean(value)), by = id]
}
bod_interval_factor <- function(s, s02) {
  s2 <- (IV_NU0 * s02 + (s$n - 1) * s$v) / (IV_NU0 + s$n - 1)
  exp(qt(0.975, IV_NU0 + s$n - 1) * sqrt(s2 * (1 + 1 / s$n) + 1 / pmax(s$mean_count, 0.5)))
}

# all series of one place type: Kenya, or county
bod_series <- function(tr, level, measure) {
  d <- copy(tr)[, place := if (level == "national") "Kenya" else county]
  pop <- unique(d[, .(place, county, year, population)])[, .(population = sum(population)), by = .(place, year)]
  by_cause <- d[, .(value = sum(get(measure), na.rm = TRUE)), by = .(method, place, cause, year)]
  all <- d[, .(value = sum(get(measure), na.rm = TRUE), cause = "All conditions"), by = .(method, place, year)]
  y <- merge(rbind(by_cause, all, use.names = TRUE), pop, by = c("place", "year"))
  y[, id := paste(method, place, cause, sep = "\r")]
  y
}

bod_forecast_intervals <- function(trend_file = "Outputs/bod_trend_2022_2035.parquet", out_dir = "Outputs") {
  tr <- as.data.table(arrow::read_parquet(trend_file))
  res <- list(); prior <- list(); test <- list()
  for (level in c("national", "county")) for (m in IV_MEASURES) {
    y <- bod_series(tr, level, m)
    obs <- y[year <= 2025]
    # how well would the rule have done for 2025, using 2022-2024 only?
    st <- bod_interval_stats(obs[year <= 2024]); st[, method := tstrsplit(id, "\r", fixed = TRUE)[[1]]]
    p0 <- st[mean_count >= 10, .(s02 = median(v)), by = method]
    st <- merge(st, p0, by = "method")
    st[, f := bod_interval_factor(st, s02)]
    tt <- merge(st, obs[year == 2025, .(id, actual = value, pop25 = population)], by = "id")[mean_count >= 10]
    tt[, `:=`(pred = rate * pop25)]
    test[[length(test) + 1]] <- tt[, .(level = level, measure = m, series = .N, inside_95_pct = round(100 * mean(actual >= pred / f & actual <= pred * f), 1),
      median_abs_error_pct = round(100 * median(abs(pred / pmax(actual, 0.5) - 1)), 1)), by = method]
    # intervals for 2026 onward, using all four years
    st <- bod_interval_stats(copy(obs)); st[, method := tstrsplit(id, "\r", fixed = TRUE)[[1]]]
    p0 <- st[mean_count >= 10, .(s02 = median(v)), by = method]
    prior[[length(prior) + 1]] <- data.table(level = level, measure = m, p0)
    st <- merge(st, p0, by = "method")
    st[, f := bod_interval_factor(st, s02)]
    fc <- merge(y[year > 2025], st[, .(id, f)], by = "id")
    res[[length(res) + 1]] <- fc[, .(level = level, measure = m, method, place, cause, year, estimate = value, low = value / f, high = value * f)]
  }
  res <- rbindlist(res); test <- rbindlist(test); prior <- rbindlist(prior)
  arrow::write_parquet(res, file.path(out_dir, "bod_forecast_intervals.parquet"))
  fwrite(prior, file.path(out_dir, "bod_forecast_interval_prior.csv"))
  fwrite(test, file.path(out_dir, "bod_forecast_interval_test_2025.csv"))
  # national all-condition table gets the bounds beside the central figures
  nf <- file.path(out_dir, "bod_forecast_2035_national.csv"); nat <- fread(nf)
  nat <- nat[, setdiff(names(nat), grep("_(low|high)95$", names(nat), value = TRUE)), with = FALSE]
  a <- res[level == "national" & cause == "All conditions"]
  for (m in IV_MEASURES) {
    j <- a[measure == m]; i <- match(paste(nat$method, nat$year), paste(j$method, j$year))
    set(nat, j = paste0(m, "_low95"), value = j$low[i]); set(nat, j = paste0(m, "_high95"), value = j$high[i])
  }
  fwrite(nat, nf)
  cat(sprintf("[forecast intervals] %s rows -> %s\n", format(nrow(res), big.mark = ","), file.path(out_dir, "bod_forecast_intervals.parquet")))
  invisible(list(test = test, national = nat))
}
