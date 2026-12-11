# =============================================================================
# R/20_forecast_backtest.R - can 2025 be predicted? Asthma and COPD example
# -----------------------------------------------------------------------------
# Fit on earlier years, predict 2025, compare with the 2025 Consensus figures
# (facility-adjusted health records), by county and age band.
#   A  constant rate        mean training rate x 2025 population (current method)
#   B  last year            2024 rate x 2025 population
#   C  BYM2, no time term   negative binomial: age band + county (ICAR + iid)
#   D  BYM2 + linear year   as C with a year slope
#   E  BYM2 + RW1 year      trained on 2022-2024 only (needs 3+ years)
# Run: source("R/20_forecast_backtest.R"). Output: Outputs/forecast_backtest_*
# =============================================================================
suppressMessages({library(data.table); library(dplyr); library(arrow); library(INLA); library(ggplot2)})
set.seed(2025)
key <- function(x) sub("^nairobicity$", "nairobi", gsub("[^a-z]", "", tolower(x)))
band <- function(a) fcase(a %in% c("0 - 1", "1-4"), "00-04", a %in% c("5-9", "10-14"), "05-14",
  a %in% c("15-19", "20-24", "25-29"), "15-29", a %in% c("30-34", "35-39", "40-44"), "30-44",
  a %in% c("45-49", "50-54", "55-59"), "45-59", a %in% c("60-64", "65-69", "70-74", "75-79", "80+"), "60+")
causes <- c("Asthma", "Chronic obstructive pulmonary disease")

d <- as.data.table(collect(summarise(group_by(filter(open_dataset("Outputs/bod_detail_county_year_age_sex.parquet"),
  method == "Consensus", gbd_cause %in% causes), gbd_cause, county, year, age_group),
  cases = sum(cases, na.rm = TRUE), deaths = sum(deaths, na.rm = TRUE), .groups = "drop")))
d[, `:=`(ck = key(county), age_band = band(age_group))]
cat("share without an age band (left out):", round(100 * d[is.na(age_band), sum(cases)] / d[, sum(cases)], 2), "% of cases\n")
d <- d[!is.na(age_band), .(cases = sum(cases), deaths = sum(deaths)), by = .(gbd_cause, ck, year, age_band)]

pop <- fread("config/knbs_population_projection.csv")
pop[, age_band := band(age_group)]
stopifnot(!anyNA(pop$age_band))
pop <- pop[year %in% 2022:2025, .(population = sum(as.numeric(population))), by = .(ck, year, age_band)]
shp <- sf::st_read("kenya_shape_files/gadm41_KEN_1.shp", quiet = TRUE)
idx <- data.table(ck = key(shp$NAME_1), idx = seq_len(nrow(shp)))
stopifnot(all(idx$ck %in% pop$ck), all(d$ck %in% idx$ck))
grid <- merge(pop, idx, by = "ck")

fit_predict <- function(g, train, time, n = 2000) {
  g <- copy(g)[year %in% c(train, 2025)]
  g[, `:=`(y_fit = fifelse(year %in% train, round(y), NA_real_), yr = year - 2024)]
  base <- y_fit ~ factor(age_band) + f(idx, model = "bym2", graph = "Cache/county_gadm41.adj", scale.model = TRUE,
    hyper = list(prec = list(prior = "pc.prec", param = c(0.76, 0.01)), phi = list(prior = "pc", param = c(0.5, 0.5))))
  fml <- switch(time, none = base, linear = update(base, . ~ . + yr),
    rw1 = update(base, . ~ . + f(year, model = "rw1", scale.model = TRUE, hyper = list(prec = list(prior = "pc.prec", param = c(0.5, 0.01))))))
  fit <- inla(fml, family = "nbinomial", data = as.data.frame(g), offset = log(g$population),
              control.predictor = list(compute = TRUE, link = 1), control.compute = list(config = TRUE), num.threads = "1:1",
              # weak N(0,1) prior on age and year effects: with a vague prior INLA can settle on a wrong solution
              control.fixed = list(mean = 0, prec = 1, mean.intercept = 0, prec.intercept = 1e-4))
  fit_ratio <- sum(fit$summary.fitted.values$mean[g$year %in% train]) / sum(g$y[g$year %in% train])
  if (fit_ratio < 0.67 || fit_ratio > 1.5) warning("poor fit: fitted/observed in training years = ", round(fit_ratio, 2), call. = FALSE)
  fits <<- c(fits, fit_ratio)
  s <- inla.posterior.sample(n, fit, num.threads = "1:1")
  new <- which(g$year == 2025)
  pred <- vapply(s, function(z) {
    mu <- exp(z$latent[paste0("Predictor:", new), 1])
    size <- z$hyperpar[grep("size", names(z$hyperpar))]
    rnbinom(length(mu), mu = mu, size = size)           # includes year-to-year noise: a prediction interval
  }, numeric(length(new)))
  list(rows = g[new, .(ck, age_band)], pred = pred)
}

res <- list(); cty <- list(); fits <- numeric()
for (cause in causes) for (measure in c("cases", "deaths")) {
  g <- merge(grid, d[gbd_cause == cause, .(ck, year, age_band, y = get(measure))], by = c("ck", "year", "age_band"), all.x = TRUE)
  g[is.na(y), y := 0]
  actual <- g[year == 2025, .(actual = sum(y)), by = ck]
  rate_pred <- function(train) {
    r <- g[year %in% train, .(r = sum(y) / sum(population)), by = .(ck, age_band)]
    merge(g[year == 2025], r, by = c("ck", "age_band"))[, .(pred = sum(r * population)), by = ck]
  }
  score <- function(model, train, county_pred, lo = NULL, hi = NULL, nat = NULL) {
    m <- merge(actual, county_pred, by = "ck")
    if (!is.null(lo)) m <- merge(merge(m, lo, by = "ck"), hi, by = "ck")
    big <- m[actual >= 10]
    cty[[length(cty) + 1]] <<- copy(m)[, `:=`(cause = cause, measure = measure, model = model, trained_on = train)]
    res[[length(res) + 1]] <<- data.table(cause, measure, model, trained_on = train, actual_2025 = sum(m$actual), predicted = sum(m$pred),
      lower95 = if (is.null(nat)) NA_real_ else nat[1], upper95 = if (is.null(nat)) NA_real_ else nat[2],
      error_pct = 100 * (sum(m$pred) / sum(m$actual) - 1), county_mean_abs_error = mean(abs(m$pred - m$actual)),
      county_median_abs_pct = if (nrow(big)) 100 * median(abs(big$pred / big$actual - 1)) else NA_real_,
      counties_scored_pct = nrow(big),
      counties_inside_interval = if (is.null(lo)) NA_integer_ else m[, sum(actual >= lower & actual <= upper)])
  }
  for (tr in list(2023:2024, 2022:2024)) {
    lab <- paste(range(tr), collapse = "-")
    score("A constant rate", lab, rate_pred(tr))
    if (min(tr) == 2023) score("B last year (2024)", "2024", rate_pred(2024))
    for (tm in c("none", "linear", if (length(tr) >= 3) "rw1")) {
      p <- fit_predict(g, tr, tm)
      by_c <- rowsum(p$pred, p$rows$ck)
      q <- t(apply(by_c, 1, quantile, c(0.5, 0.025, 0.975)))
      nat <- quantile(colSums(by_c), c(0.025, 0.975))
      score(c(none = "C BYM2, no time", linear = "D BYM2 + linear year", rw1 = "E BYM2 + RW1 year")[[tm]], lab,
            data.table(ck = rownames(q), pred = q[, 1]), data.table(ck = rownames(q), lower = q[, 2]), data.table(ck = rownames(q), upper = q[, 3]), nat)
      # the national median of the draws, not the sum of county medians
      res[[length(res)]][, `:=`(predicted = median(colSums(by_c)), error_pct = 100 * (median(colSums(by_c)) / actual_2025 - 1))]
    }
  }
}
res <- rbindlist(res); setorder(res, cause, measure, trained_on, model)
cty <- rbindlist(cty, fill = TRUE)
fwrite(res, "Outputs/forecast_backtest_asthma_copd.csv")
fwrite(cty, "Outputs/forecast_backtest_asthma_copd_county.csv")

pl <- res[trained_on %in% c("2023-2024", "2024")][, cause := fifelse(cause == "Asthma", "Asthma", "COPD")]
act <- unique(pl[, .(cause, measure, actual_2025)])
fig <- ggplot(pl, aes(predicted, reorder(model, -as.integer(factor(model))))) +
  geom_vline(data = act, aes(xintercept = actual_2025), colour = "#fe7501", linewidth = 0.9) +
  geom_errorbar(aes(xmin = lower95, xmax = upper95), orientation = "y", width = 0.2, colour = "#084887", na.rm = TRUE) +
  geom_point(colour = "#084887", size = 2.6) +
  facet_wrap(~ cause + measure, scales = "free_x") +
  labs(title = "Predicting 2025 from 2023-2024 data", subtitle = "Orange line: 2025 figure from health records. Blue: prediction with 95% interval where available.",
       x = "National count in 2025", y = NULL) + theme_minimal(base_size = 12)
ggsave("Outputs/forecast_backtest_asthma_copd.png", fig, width = 11, height = 6.5, dpi = 150, bg = "white")
print(res[, lapply(.SD, function(v) if (is.numeric(v)) round(v, 1) else v)], nrows = 100, width = 220)
cat("\nfitted / observed in training years, all", length(fits), "fits: range", round(range(fits), 2), "\n")
