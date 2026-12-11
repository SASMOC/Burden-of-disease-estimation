# =============================================================================
# R/21_asthma_forecast.R - asthma to 2035 with 95% credible intervals
# -----------------------------------------------------------------------------
# Health-record (Consensus) asthma cases and deaths by county and age band,
# negative binomial, age band + county (BYM2) + a year term:
#   RW1      year effect is a random walk: uncertainty grows with distance
#   Steady   year effects scatter around a fixed level: no drift
# Credible interval   : uncertainty in the expected count
# Prediction interval : the same plus negative-binomial noise
# Both models are first tested by predicting 2025 from 2022-2024.
# Run: source("R/21_asthma_forecast.R"). Output: Outputs/forecast_asthma_*
# =============================================================================
suppressMessages({library(data.table); library(dplyr); library(arrow); library(INLA); library(ggplot2)})
set.seed(2035)
key <- function(x) sub("^nairobicity$", "nairobi", gsub("[^a-z]", "", tolower(x)))
band <- function(a) fcase(a %in% c("0 - 1", "1-4"), "00-04", a %in% c("5-9", "10-14"), "05-14",
  a %in% c("15-19", "20-24", "25-29"), "15-29", a %in% c("30-34", "35-39", "40-44"), "30-44",
  a %in% c("45-49", "50-54", "55-59"), "45-59", a %in% c("60-64", "65-69", "70-74", "75-79", "80+"), "60+")

d <- as.data.table(collect(summarise(group_by(filter(open_dataset("Outputs/bod_detail_county_year_age_sex.parquet"),
  method == "Consensus", gbd_cause == "Asthma"), county, year, age_group),
  cases = sum(cases, na.rm = TRUE), deaths = sum(deaths, na.rm = TRUE), .groups = "drop")))
d[, `:=`(ck = key(county), age_band = band(age_group))]
d <- d[!is.na(age_band), .(cases = sum(cases), deaths = sum(deaths)), by = .(ck, year, age_band)]

pop <- fread("config/knbs_population_projection.csv")[, age_band := band(age_group)]
pop <- pop[year %in% 2022:2035, .(population = sum(as.numeric(population))), by = .(ck, year, age_band)]
shp <- sf::st_read("kenya_shape_files/gadm41_KEN_1.shp", quiet = TRUE)
grid <- merge(pop, data.table(ck = key(shp$NAME_1), idx = seq_len(nrow(shp))), by = "ck")

run <- function(measure, model, train, new_years, n = 4000) {
  g <- merge(grid[year %in% c(train, new_years)], d[, .(ck, year, age_band, y = get(measure))], by = c("ck", "year", "age_band"), all.x = TRUE)
  g[year %in% train & is.na(y), y := 0]
  g[, y_fit := fifelse(year %in% train, round(y), NA_real_)]
  year_term <- switch(model,
    RW1 = quote(f(year, model = "rw1", scale.model = TRUE, hyper = list(prec = list(prior = "pc.prec", param = c(0.5, 0.01))))),
    Steady = quote(f(year, model = "iid", hyper = list(prec = list(prior = "pc.prec", param = c(0.5, 0.01))))))
  fml <- y_fit ~ factor(age_band) + f(idx, model = "bym2", graph = "Cache/county_gadm41.adj", scale.model = TRUE,
    hyper = list(prec = list(prior = "pc.prec", param = c(0.76, 0.01)), phi = list(prior = "pc", param = c(0.5, 0.5))))
  fml <- update(fml, as.formula(call("~", quote(.), call("+", quote(.), year_term))))
  fit <- inla(fml, family = "nbinomial", data = as.data.frame(g), offset = log(g$population),
              control.predictor = list(compute = TRUE, link = 1), control.compute = list(config = TRUE), num.threads = "1:1",
              control.fixed = list(mean = 0, prec = 1, mean.intercept = 0, prec.intercept = 1e-4))
  ratio <- sum(fit$summary.fitted.values$mean[g$year %in% train]) / sum(g$y[g$year %in% train])
  if (ratio < 0.67 || ratio > 1.5) stop("poor fit (fitted/observed ", round(ratio, 2), ") for ", measure, " ", model)
  new <- which(g$year %in% new_years)
  s <- inla.posterior.sample(n, fit, num.threads = "1:1")
  mu <- vapply(s, function(z) exp(z$latent[paste0("Predictor:", new), 1]), numeric(length(new)))
  obs <- vapply(seq_along(s), function(i) rnbinom(length(new), mu = mu[, i], size = s[[i]]$hyperpar[grep("size", names(s[[i]]$hyperpar))]), numeric(length(new)))
  summarise_by <- function(by) {
    grp <- do.call(paste, c(g[new, ..by], sep = "|"))
    m <- rowsum(mu, grp); p <- rowsum(obs, grp)
    q <- function(x, pr) apply(x, 1, quantile, pr, names = FALSE)
    out <- data.table(grp = rownames(m), estimate = q(m, 0.5), cri_low = q(m, 0.025), cri_high = q(m, 0.975), pri_low = q(p, 0.025), pri_high = q(p, 0.975))
    out[, (by) := tstrsplit(grp, "|", fixed = TRUE, type.convert = TRUE)][, grp := NULL]
    out[, `:=`(measure = measure, model = model)]
  }
  list(national = summarise_by("year"), county = summarise_by(c("ck", "year")))
}

hist_nat <- d[, .(cases = sum(cases), deaths = sum(deaths)), by = year]
test <- list(); nat <- list(); cty <- list()
for (measure in c("cases", "deaths")) for (model in c("RW1", "Steady")) {
  t25 <- run(measure, model, 2022:2024, 2025)$national
  t25[, actual := hist_nat[year == 2025][[measure]]]
  t25[, `:=`(inside_credible = actual >= cri_low & actual <= cri_high, inside_prediction = actual >= pri_low & actual <= pri_high)]
  test[[length(test) + 1]] <- t25
  f <- run(measure, model, 2022:2025, 2026:2035)
  nat[[length(nat) + 1]] <- f$national; cty[[length(cty) + 1]] <- f$county
}
test <- rbindlist(test); nat <- rbindlist(nat); cty <- rbindlist(cty)
setcolorder(nat, c("measure", "model", "year")); setorder(nat, measure, model, year)
fwrite(test, "Outputs/forecast_asthma_test_2025.csv")
fwrite(nat, "Outputs/forecast_asthma_2026_2035_national.csv")
fwrite(cty, "Outputs/forecast_asthma_2026_2035_county.csv")

h <- melt(hist_nat, id.vars = "year", variable.name = "measure", value.name = "value")
pl <- copy(nat)[, label := fifelse(model == "RW1", "RW1: drift allowed", "Steady level: no drift")]
h[, measure := as.character(measure)]
fig <- ggplot(pl, aes(year)) +
  geom_ribbon(aes(ymin = cri_low, ymax = cri_high), fill = "#27aae1", alpha = 0.3) +
  geom_line(aes(y = estimate), colour = "#084887", linewidth = 0.9) +
  geom_line(data = h, aes(y = value), colour = "#fe7501", linewidth = 0.9) +
  geom_point(data = h, aes(y = value), colour = "#fe7501", size = 2) +
  facet_wrap(~ measure + label, scales = "free_y") +
  scale_x_continuous(breaks = seq(2022, 2034, 3)) +
  labs(title = "Asthma to 2035, health records", subtitle = "Orange: 2022-2025 estimates. Blue: forecast with 95% credible interval.", x = NULL, y = "National count a year") +
  theme_minimal(base_size = 12)
ggsave("Outputs/forecast_asthma_2035.png", fig, width = 11, height = 7, dpi = 150, bg = "white")
options(width = 200)
r0 <- function(x) x[, lapply(.SD, function(v) if (is.double(v)) round(v) else v)]
cat("\nTEST: predict 2025 from 2022-2024\n"); print(as.data.frame(r0(test)), row.names = FALSE)
cat("\nFORECAST\n"); print(as.data.frame(r0(nat[year %in% c(2026, 2028, 2030, 2035)])), row.names = FALSE)
E <- as.data.table(read_parquet("Outputs/bod_condition_county_all_metrics.parquet"))
cat("\nasthma yearly average by method\n"); print(as.data.frame(E[gbd_cause == "Asthma", .(cases = round(sum(cases, na.rm = TRUE)), deaths = round(sum(deaths, na.rm = TRUE))), by = method]), row.names = FALSE)
