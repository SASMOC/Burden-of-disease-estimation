# =============================================================================
# R/24_forecast_all_rw1.R - every condition, two years ahead (2026-2027)
# -----------------------------------------------------------------------------
# County counts by year -> negative binomial, county (BYM2) + random-walk year,
# offset KNBS population -> 95% credible intervals. Each series is first tested
# by predicting 2025 from the earlier years.
#   Cases of asthma, diabetes, hypertension, epilepsy, malaria and tuberculosis:
#     the yearly KHIS reports (visits; TB = notified new and relapse cases).
#   Everything else (and all deaths): yearly Triangulated figures 2022-2025.
# Series averaging under 100 cases or 30 deaths a year are not modelled.
# Run: source("R/24_forecast_all_rw1.R"). Results are cached, so an interrupted
# run continues where it stopped. Output: Outputs/forecast_all_*
# =============================================================================
suppressMessages({library(data.table); library(INLA); library(ggplot2); library(parallel)})
key <- function(x) sub("^nairobicity$", "nairobi", gsub("[^a-z]", "", tolower(sub(" County$", "", x))))
num <- function(v) suppressWarnings(as.numeric(gsub(",", "", as.character(v))))
CACHE <- "Cache/forecast_rw1"; dir.create(CACHE, showWarnings = FALSE)
FY <- 2026:2027   # two years only: the yearly series are too short to forecast further

pop <- fread("config/knbs_population_projection.csv")[year %in% 2019:2035, .(population = sum(as.numeric(population))), by = .(ck, year)]
shp <- sf::st_read("kenya_shape_files/gadm41_KEN_1.shp", quiet = TRUE)
grid <- merge(pop, data.table(ck = key(shp$NAME_1), idx = seq_len(nrow(shp))), by = "ck")
county_names <- unique(as.data.table(arrow::read_parquet("Outputs/bod_trend_2022_2035.parquet", col_select = c("ck", "county"))))

# ---- yearly KHIS reports ----
ncd <- fread("diabetes_htn/county-summary-data.csv"); setnames(ncd, 1:4, c("item", "year", "county", "value"))
ncd_series <- function(it) ncd[item == it & year %in% 2019:2025, .(y = sum(num(value), na.rm = TRUE)), by = .(ck = key(county), year = as.integer(year))]
epi <- fread("Data for analysis HBTAP/Epilepsy.csv")
tb <- fread("TB_data_khis aggregate.csv")
tb_col <- grep("^TCP-1 Number of notified cases of all forms", names(tb), value = TRUE)[1]
mal <- fread("khis_aggregates.csv")
khis <- list(
  "Asthma" = ncd_series("Asthma"),
  "Diabetes mellitus" = ncd_series("Diabetes"),
  "Hypertension" = ncd_series("Hypertension"),
  "Epilepsy" = epi[periodid %in% 2019:2025, .(y = sum(num(Epilepsy), na.rm = TRUE)), by = .(ck = key(organisationunitname), year = as.integer(periodid))],
  "Tuberculosis (notified)" = tb[periodid %in% 2020:2025, .(ck = key(organisationunitname), year = as.integer(periodid), y = num(get(tb_col)))],
  "Malaria (confirmed)" = rbindlist(lapply(2022:2025, function(yr) data.table(ck = key(mal$organisationunitname), year = yr,
    y = num(mal[[paste("Total Confirmed malaria cases (<5Years MoH 705A+>5Years MoH 705B)", yr)]])))))
off <- fread("config/asthma_khis_national.csv")      # confirmed national asthma totals
for (i in seq_len(nrow(off))) khis$Asthma[year == off$year[i], y := y * off$diagnoses[i] / sum(y)]

# ---- Triangulated yearly figures ----
tr <- as.data.table(arrow::read_parquet("Outputs/bod_trend_2022_2035.parquet"))[type == "Estimated" & method == "Triangulated"]
tri <- function(d, m) d[, .(y = sum(get(m), na.rm = TRUE)), by = .(ck, year = as.integer(year))]
# diagnoses replaced by a KHIS series (diabetes spans several cause groups, so they stay in the Triangulated lists too)
skip_cases <- c("Asthma", "Epilepsy", "Hypertensive heart disease", "Tuberculosis", "Malaria")

series <- list()
add <- function(cause, measure, source, d) {
  d <- d[ck %in% grid$ck & is.finite(y) & y >= 0]
  tot <- d[, .(y = sum(y)), by = year]
  if (!nrow(tot) || mean(tot$y) < c(cases = 100, deaths = 30)[[measure]] || nrow(tot) < 4) return(invisible())
  series[[length(series) + 1]] <<- list(cause = cause, measure = measure, source = source, data = d, years = sort(unique(d$year)))
}
for (n in names(khis)) add(n, "cases", "KHIS yearly report", khis[[n]])
add("All conditions", "cases", "Triangulated", tri(tr, "cases")); add("All conditions", "deaths", "Triangulated", tri(tr, "deaths"))
for (cs in sort(unique(tr$cause))) {
  if (!cs %in% skip_cases) add(cs, "cases", "Triangulated", tri(tr[cause == cs], "cases"))
  add(cs, "deaths", "Triangulated", tri(tr[cause == cs], "deaths"))
}

run_model <- function(s, train, new_years, n) {
  g <- merge(grid[year %in% c(train, new_years)], s$data, by = c("ck", "year"), all.x = TRUE)
  g[year %in% train & is.na(y), y := 0]
  g[, y_fit := fifelse(year %in% train, round(y), NA_real_)]
  fit <- inla(y_fit ~ f(idx, model = "bym2", graph = "Cache/county_gadm41.adj", scale.model = TRUE) +
                f(year, model = "rw1", scale.model = TRUE, hyper = list(prec = list(prior = "pc.prec", param = c(0.5, 0.01)))),
              family = "nbinomial", data = as.data.frame(g), offset = log(g$population), num.threads = "1:1",
              control.predictor = list(compute = TRUE, link = 1), control.compute = list(config = TRUE),
              control.fixed = list(mean.intercept = 0, prec.intercept = 1e-4))
  ratio <- sum(fit$summary.fitted.values$mean[g$year %in% train]) / sum(g$y[g$year %in% train])
  new <- which(g$year %in% new_years)
  smp <- inla.posterior.sample(n, fit, num.threads = "1:1")
  mu <- vapply(smp, function(z) exp(z$latent[paste0("Predictor:", new), 1]), numeric(length(new)))
  obs <- vapply(seq_along(smp), function(i) suppressWarnings(rnbinom(length(new), mu = mu[, i], size = smp[[i]]$hyperpar[grep("size", names(smp[[i]]$hyperpar))])), numeric(length(new)))
  q <- function(m, p) apply(m, 1, quantile, p, names = FALSE, na.rm = TRUE)
  nm <- rowsum(mu, g$year[new]); np <- rowsum(obs, g$year[new])
  list(ratio = ratio,
       national = data.table(year = as.integer(rownames(nm)), estimate = q(nm, 0.5), low95 = q(nm, 0.025), high95 = q(nm, 0.975), pred_low95 = q(np, 0.025), pred_high95 = q(np, 0.975)),
       county = data.table(ck = g$ck[new], year = g$year[new], estimate = q(mu, 0.5), low95 = q(obs, 0.025), high95 = q(obs, 0.975)))
}

one <- function(i) {
  s <- series[[i]]
  file <- file.path(CACHE, paste0(rlang::hash(list(s$cause, s$measure, s$data, FY, "v2")), ".rds"))
  if (file.exists(file)) return(readRDS(file))
  set.seed(2027 + i)
  res <- tryCatch({
    last <- max(s$years)
    test <- run_model(s, s$years[s$years < last], last, 1000)
    f <- run_model(s, s$years, FY, 1000)
    hist <- s$data[, .(actual = sum(y)), by = year][order(year)]
    cv <- sd(hist$actual) / mean(hist$actual)
    flag <- c(if (f$ratio < 0.8 || f$ratio > 1.25) "model does not fit the observed years",
              if (cv < 0.02) "yearly figures barely differ (set or averaged figure): interval too narrow",
              if (f$national[year == max(FY), high95 > 10 * estimate]) paste("very wide interval: not usable by", max(FY)))
    tt <- test$national
    list(ok = TRUE, hist = hist, national = f$national, county = f$county,
         test = data.table(actual_2025 = hist[year == last]$actual, predicted_2025 = tt$estimate, low95 = tt$low95, high95 = tt$high95,
                           inside = hist[year == last]$actual >= tt$pred_low95 & hist[year == last]$actual <= tt$pred_high95),
         flag = paste(flag, collapse = "; "))
  }, error = function(e) list(ok = FALSE, flag = conditionMessage(e)))
  saveRDS(res, file); res
}

cat(length(series), "series to model\n")
res <- mclapply(seq_along(series), one, mc.cores = 3, mc.preschedule = FALSE)
meta <- rbindlist(lapply(seq_along(series), function(i) data.table(i, cause = series[[i]]$cause, measure = series[[i]]$measure, source = series[[i]]$source,
  ok = isTRUE(res[[i]]$ok), flag = if (is.null(res[[i]]$flag)) "failed" else res[[i]]$flag)))
good <- meta[ok == TRUE, i]
bind <- function(part) rbindlist(lapply(good, function(i) cbind(meta[i, .(cause, measure, source)], res[[i]][[part]])))
nat <- bind("national"); hist <- bind("hist"); test <- merge(bind("test"), meta[, .(cause, measure, source, flag)], by = c("cause", "measure", "source"))
test[, error_pct := 100 * (predicted_2025 / actual_2025 - 1)]
cty <- merge(bind("county"), county_names, by = "ck")
nat <- merge(nat, meta[, .(cause, measure, source, flag)], by = c("cause", "measure", "source"))
fwrite(nat, "Outputs/forecast_all_rw1_national.csv"); fwrite(hist, "Outputs/forecast_all_rw1_observed.csv")
fwrite(test, "Outputs/forecast_all_rw1_test_2025.csv"); fwrite(meta[, !"i"], "Outputs/forecast_all_rw1_series.csv")
arrow::write_parquet(cty, "Outputs/forecast_all_rw1_county.parquet")

# ---- one page per cause, same style as the asthma plot ----
first <- c("All conditions", names(khis))
causes <- c(intersect(first, nat$cause), sort(setdiff(unique(nat$cause), first)))
pdf("Outputs/forecast_all_rw1_plots.pdf", width = 11, height = 5)
for (cs in causes) {
  f <- nat[cause == cs]; h <- hist[cause == cs]
  lab <- function(x) paste0(x$measure, " (", x$source, ")")
  f[, panel := lab(.SD), .SDcols = c("measure", "source")]; h[, panel := lab(.SD), .SDcols = c("measure", "source")]
  print(ggplot(f, aes(year)) +
    geom_ribbon(aes(ymin = low95, ymax = pmin(high95, 6 * estimate)), fill = "#27aae1", alpha = 0.3) +
    geom_line(aes(y = estimate), colour = "#084887", linewidth = 0.9) + geom_point(aes(y = estimate), colour = "#084887", size = 2) +
    geom_line(data = h, aes(y = actual), colour = "#fe7501", linewidth = 0.9) + geom_point(data = h, aes(y = actual), colour = "#fe7501", size = 2) +
    facet_wrap(~panel, scales = "free_y") + scale_y_continuous(labels = scales::comma) + expand_limits(y = 0) + scale_x_continuous(breaks = function(l) seq(ceiling(l[1]), floor(l[2]))) +
    labs(title = paste0(cs, ", Kenya, to ", max(FY)), subtitle = "Orange: observed series. Blue: forecast with 95% credible interval (random-walk model).",
         caption = paste(unique(f$flag[nzchar(f$flag)]), collapse = "; "), x = NULL, y = "A year") +
    theme_minimal(base_size = 12))
}
invisible(dev.off())
cat("modelled", length(good), "of", nrow(meta), "series |", length(causes), "causes\n")
cat("2025 inside interval:", round(100 * mean(test$inside), 1), "% | median absolute error:", round(median(abs(test$error_pct)), 1), "%\n")
cat("flags:\n"); print(table(unlist(strsplit(meta$flag[nzchar(meta$flag)], "; "))))
