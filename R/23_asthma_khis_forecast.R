# =============================================================================
# R/23_asthma_khis_forecast.R - asthma from the KHIS aggregate, to 2035
# -----------------------------------------------------------------------------
# All outpatient asthma diagnoses (new and revisits) by county, 2019-2025.
# Negative binomial, county (BYM2) + year term, offset KNBS population.
#   Steady : year effects scatter around a fixed level
#   Trend  : straight-line change in the log rate, plus scatter
#   RW1    : year effect is a random walk
# Each is tested by predicting 2024 and 2025 from the earlier years.
# Intervals are 95% credible intervals for the expected national count and
# prediction intervals (adding chance variation) by county.
# Run: source("R/23_asthma_khis_forecast.R"). Output: Outputs/forecast_asthma_khis_*
# =============================================================================
suppressMessages({library(data.table); library(INLA); library(ggplot2)})
set.seed(2035)
key <- function(x) sub("^nairobicity$", "nairobi", gsub("[^a-z]", "", tolower(x)))
a <- fread("diabetes_htn/county-summary-data.csv")
setnames(a, 1:4, c("item", "year", "county", "value"))
a <- a[item == "Asthma" & year %in% 2019:2025, .(y = sum(value, na.rm = TRUE)), by = .(ck = key(sub(" County$", "", county)), year)]
# confirmed national totals override the county file; county shares are kept (other years as in the file)
off <- fread("config/asthma_khis_national.csv")
for (i in seq_len(nrow(off))) a[year == off$year[i], y := y * off$diagnoses[i] / sum(y)]
pop <- fread("config/knbs_population_projection.csv")[year %in% 2019:2035, .(population = sum(as.numeric(population))), by = .(ck, year)]
shp <- sf::st_read("kenya_shape_files/gadm41_KEN_1.shp", quiet = TRUE)
grid <- merge(pop, data.table(ck = key(shp$NAME_1), idx = seq_len(nrow(shp))), by = "ck")
stopifnot(all(a$ck %in% grid$ck), uniqueN(a$ck) == 47)

run <- function(model, train, new_years, n = 4000) {
  g <- merge(grid[year %in% c(train, new_years)], a, by = c("ck", "year"), all.x = TRUE)
  g[, `:=`(y_fit = fifelse(year %in% train, round(y), NA_real_), yr = year - max(train), yr2 = year)]
  base <- "y_fit ~ f(idx, model = 'bym2', graph = 'Cache/county_gadm41.adj', scale.model = TRUE)"
  iid <- "f(year, model = 'iid', hyper = list(prec = list(prior = 'pc.prec', param = c(0.5, 0.01))))"
  rw <- "f(year, model = 'rw1', scale.model = TRUE, hyper = list(prec = list(prior = 'pc.prec', param = c(0.5, 0.01))))"
  fml <- as.formula(paste(base, "+", switch(model, Steady = iid, Trend = paste("yr +", iid), RW1 = rw)))
  fit <- inla(fml, family = "nbinomial", data = as.data.frame(g), offset = log(g$population),
              control.predictor = list(compute = TRUE, link = 1), control.compute = list(config = TRUE), num.threads = "1:1",
              control.fixed = list(mean = 0, prec = 1, mean.intercept = 0, prec.intercept = 1e-4))
  ratio <- sum(fit$summary.fitted.values$mean[g$year %in% train]) / sum(g$y[g$year %in% train])
  if (ratio < 0.8 || ratio > 1.25) stop("poor fit (fitted/observed ", round(ratio, 2), ") for ", model)
  new <- which(g$year %in% new_years)
  s <- inla.posterior.sample(n, fit, num.threads = "1:1")
  mu <- vapply(s, function(z) exp(z$latent[paste0("Predictor:", new), 1]), numeric(length(new)))
  obs <- vapply(seq_along(s), function(i) rnbinom(length(new), mu = mu[, i], size = s[[i]]$hyperpar[grep("size", names(s[[i]]$hyperpar))]), numeric(length(new)))
  q <- function(m, p) apply(m, 1, quantile, p, names = FALSE)
  nm <- rowsum(mu, g$year[new]); np <- rowsum(obs, g$year[new])
  national <- data.table(model, year = as.integer(rownames(nm)), estimate = q(nm, 0.5), cri_low = q(nm, 0.025), cri_high = q(nm, 0.975), pri_low = q(np, 0.025), pri_high = q(np, 0.975))
  county <- data.table(model, ck = g$ck[new], year = g$year[new], estimate = q(obs, 0.5), low95 = q(obs, 0.025), high95 = q(obs, 0.975))
  list(national = national, county = county)
}
hist_nat <- a[, .(actual = sum(y)), by = year][order(year)]
models <- c("Steady", "Trend", "RW1")
test <- rbindlist(lapply(c(2024, 2025), function(ty) rbindlist(lapply(models, function(m) run(m, 2019:(ty - 1), ty)$national))))
test <- merge(test, hist_nat, by = "year")
test[, `:=`(error_pct = 100 * (estimate / actual - 1), inside_credible = actual >= cri_low & actual <= cri_high, inside_prediction = actual >= pri_low & actual <= pri_high)]
fc <- lapply(models, function(m) run(m, 2019:2025, 2026:2035))
nat <- rbindlist(lapply(fc, `[[`, "national")); cty <- rbindlist(lapply(fc, `[[`, "county"))
fwrite(hist_nat, "Outputs/forecast_asthma_khis_observed.csv"); fwrite(test, "Outputs/forecast_asthma_khis_test.csv")
fwrite(nat, "Outputs/forecast_asthma_khis_national.csv"); fwrite(cty, "Outputs/forecast_asthma_khis_county.csv")

fig <- ggplot(nat, aes(year)) +
  geom_ribbon(aes(ymin = cri_low, ymax = cri_high), fill = "#27aae1", alpha = 0.3) +
  geom_line(aes(y = estimate), colour = "#084887", linewidth = 0.9) +
  geom_line(data = hist_nat, aes(y = actual), colour = "#fe7501", linewidth = 0.9) +
  geom_point(data = hist_nat, aes(y = actual), colour = "#fe7501", size = 2) +
  facet_wrap(~ factor(model, models)) + scale_y_continuous(labels = scales::comma) + scale_x_continuous(breaks = seq(2019, 2034, 5)) + expand_limits(y = 0) +
  labs(title = "Asthma diagnoses in Kenya, KHIS aggregate, to 2035", subtitle = "Orange: reported 2019-2025 (new and revisits). Blue: forecast with 95% credible interval.", x = NULL, y = "Diagnoses a year") +
  theme_minimal(base_size = 12)
ggsave("Outputs/forecast_asthma_khis.png", fig, width = 11, height = 5, dpi = 150, bg = "white")
options(width = 200)
r0 <- function(x) as.data.frame(x[, lapply(.SD, function(v) if (is.double(v)) round(v) else v)])
cat("\nREPORTED\n"); print(r0(hist_nat), row.names = FALSE)
cat("\nTEST\n"); print(r0(test[order(model, year)]), row.names = FALSE)
cat("\nFORECAST\n"); print(r0(nat[year %in% c(2026, 2027, 2028, 2030, 2035)][order(model, year)]), row.names = FALSE)
