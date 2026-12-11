# =============================================================================
# R/25_codem_deaths.R - CODEm-style ensemble model for deaths by cause
# -----------------------------------------------------------------------------
# A simplified version of the design of IHME's Cause of Death Ensemble model
# (CODEm), built on this project's data. It is NOT IHME's CODEm: there is no
# vital-registration database, no age-sex models and no all-cause envelope.
#
# For each cause with enough deaths, the county-year death rate (Consensus
# deaths per 100,000 KNBS projected population) is modelled many ways, and the
# models are combined by how well they predict data they did not see:
#
#   1. Candidate covariates (county survey indicators, with sign priors for the
#      communicable, maternal, neonatal and nutritional group) plus the reporting
#      level of every other cause in the same county and year. Every subset of up
#      to 3 covariates is fitted; sets whose signs break the priors are dropped.
#   2. Stage 1 = weighted linear model on the log rate. Stage 2 = spatio-temporal
#      smoothing of its residuals over the same county in other years and over
#      neighbouring counties (none / light / strong).
#   3. Each model is tested on data held out two ways: random county-year cells
#      (5-fold), and the whole latest year. Models are ranked on both.
#   4. Weights = (1 / mean rank)^theta; theta is chosen to minimise the held-out
#      error of the weighted ensemble.
#   5. Draws: a model is picked in proportion to its weight and its unexplained
#      held-out error is added. The ensemble estimate is the mean of the draws and
#      the 95% uncertainty interval is their 2.5th and 97.5th percentiles.
#
# Use:  source("R/25_codem_deaths.R"); codem <- bod_codem_deaths()
# Writes Outputs/bod_codem_deaths.parquet, bod_codem_models.csv and
# bod_codem_validation.csv; returns the list the dashboard embeds.
# =============================================================================
suppressMessages({ library(data.table) })

CODEM_CFG <- list(min_deaths = 200, folds = 5, draws = 1000, max_sets = 30, max_cov = 3,
                  extra_var = 0.15, thetas = c(0, 0.5, 1, 2, 3, 4, 6), workers = 3, seed = 2026,
                  st = list(light = c(omega = 0.5, zeta = 0.25, kappa = 2),
                            strong = c(omega = 0.8, zeta = 0.6, kappa = 1)))

codem_ckey <- function(x) tolower(gsub("[^A-Za-z]", "", sub("Nairobi City", "Nairobi", iconv(as.character(x), "UTF-8", "ASCII", sub = ""))))

# county covariates by year: KDHS 2022 and mini-KDHS 2025-26 (as the forecast uses them)
CODEM_COV_LABEL <- c(edu_sec = "Secondary education or higher", clean_fuel = "Clean cooking fuel", handwash = "Handwashing facility",
                     phone = "Mobile phone ownership", vacc = "Fully vaccinated, 12-23 months", access = "Difficulty accessing care",
                     anc4 = "4+ antenatal visits", fdel = "Facility delivery", logpop = "County population (log)")
codem_covariates <- function(ck, years, avgpop, t22 = 2022.4, t25 = 2025.9) {
  k22 <- fread("SAE/Kenya_Admin_1_cov_template.csv"); setnames(k22, 1, "admin1.name")
  k22 <- k22[, .(ck = codem_ckey(admin1.name), anc22 = fourplus_ANC, fdel22 = facility_delivery, access = access_to_facility_difficulties)]
  mk <- fread("khis-vs-mkdhs-comparison/MKDHS_2025-26_appendixB_all_indicators.csv")
  ind <- c(anc25 = "4+ ANC visits", fdel25 = "Delivered in a health facility (live births)", vacc = "Fully vaccinated according to national schedule (12-23 months)",
           edu_sec = "Secondary education or higher", clean_fuel = "Primary reliance on clean fuels and technology",
           handwash = "Using a handwashing facility with soap and water", phone = "Mobile phone ownership")
  mk <- mk[Indicator %in% ind & !Geography %in% c("Kenya", "Total", "Urban", "Rural")]
  mk[, v := ind[match(Indicator, ind)] |> names()]
  mk <- dcast(unique(mk[, .(ck = codem_ckey(Geography), v, Value)], by = c("ck", "v")), ck ~ v, value.var = "Value")
  cv <- merge(data.table(ck = ck), merge(k22, mk, by = "ck", all = TRUE), by = "ck", all.x = TRUE)
  for (j in setdiff(names(cv), "ck")) set(cv, which(is.na(cv[[j]])), j, mean(cv[[j]], na.rm = TRUE))   # as the pipeline does
  cv <- cv[match(ck, cv$ck)]
  out <- CJ(i = seq_along(ck), year = years)
  tt <- out$year + 0.5; f <- pmin(pmax((tt - t22) / (t25 - t22), 0), 1)       # share of the way from KDHS 2022 to mini-KDHS 2025-26
  out[, `:=`(ck = ck[i],
             anc4 = cv$anc22[i] + f * (cv$anc25[i] - cv$anc22[i]), fdel = cv$fdel22[i] + f * (cv$fdel25[i] - cv$fdel22[i]),
             edu_sec = cv$edu_sec[i], clean_fuel = cv$clean_fuel[i], handwash = cv$handwash[i], phone = cv$phone[i],
             vacc = cv$vacc[i], access = cv$access[i], logpop = log(avgpop[i]))]
  out[, i := NULL]
  for (j in names(CODEM_COV_LABEL)) set(out, j = j, value = as.numeric(scale(out[[j]])))
  out[]
}
# sign priors (-1 = more of it lowers deaths, +1 = raises, 0 = free)
codem_priors <- function(fam) {
  p <- setNames(rep(0, length(CODEM_COV_LABEL)), names(CODEM_COV_LABEL))
  if (fam == "cmnn") p[c("edu_sec", "clean_fuel", "handwash", "phone", "vacc", "anc4", "fdel")] <- -1
  if (fam == "cmnn") p["access"] <- 1
  p
}
codem_adjacency <- function(path = "Cache/county_gadm41.adj") {
  l <- readLines(path); l <- strsplit(trimws(l[-1]), "\\s+"); l <- lapply(l, as.integer)
  lapply(l, function(v) if (v[2] > 0) v[3:(2 + v[2])] else integer(0))
}
# spatio-temporal kernel over cells ordered county-major, year inner
codem_kernel <- function(adj, ny, omega, zeta) {
  n <- length(adj); A <- matrix(0, n, n); for (i in seq_len(n)) A[i, adj[[i]]] <- 1
  kronecker(diag(n) + zeta * A, outer(seq_len(ny), seq_len(ny), function(a, b) omega^abs(a - b)))
}

# ---- one cause ----------------------------------------------------------------
codem_cause <- function(dd, fam, W, cfg, seed) {
  set.seed(seed)
  n <- nrow(dd); ny <- uniqueN(dd$year); last <- dd$year == max(dd$year)
  y <- log((dd$d + 0.5) / dd$pop * 1e5); v0 <- 1 / (dd$d + 0.5); w <- 1 / (v0 + cfg$extra_var)
  cn <- names(CODEM_COV_LABEL); pri <- codem_priors(fam)
  Z <- as.matrix(dd[, ..cn]); rep_ <- dd$rep
  # candidate covariate sets, filtered by sign prior and ranked by BIC on all data
  cand <- c(list(character(0)), unlist(lapply(seq_len(cfg$max_cov), function(k) combn(cn, k, simplify = FALSE)), recursive = FALSE))
  design <- function(S) cbind(1, rep_, Z[, S, drop = FALSE])
  sets <- list(); bic <- numeric()
  for (S in cand) {
    X <- design(S); f <- lm.wfit(X, y, w); b <- f$coefficients
    if (anyNA(b)) next
    if (length(S) && any(sign(b[S]) * pri[S] < 0)) next
    sets[[length(sets) + 1]] <- S; bic[length(bic)+1] <- n * log(sum(w * f$residuals^2) / n) + length(b) * log(n)
  }
  keep <- unique(c(1, order(bic)[seq_len(min(cfg$max_sets, length(sets)))]))
  sets <- sets[keep]
  stn <- c("none", "light", "strong"); M <- length(sets) * 3
  grid <- data.table(set = rep(seq_along(sets), each = 3), st = rep(stn, length(sets)))
  Xs <- lapply(sets, design)
  predict_all <- function(train) {
    P <- matrix(NA_real_, n, M)
    for (s in seq_along(sets)) {
      b <- lm.wfit(Xs[[s]][train, , drop = FALSE], y[train], w[train])$coefficients; b[is.na(b)] <- 0
      f <- drop(Xs[[s]] %*% b); r <- y - f; col <- (s - 1) * 3
      P[, col + 1] <- f
      for (j in 2:3) { p <- cfg$st[[stn[j] ]]; Wt <- W[[stn[j]]][, train, drop = FALSE]
        P[, col + j] <- f + drop(Wt %*% (w[train] * r[train])) / (drop(Wt %*% w[train]) + p["kappa"]) }
    }
    P
  }
  # held-out predictions: random cells (K-fold) and the latest year
  fold <- sample(rep(seq_len(cfg$folds), length.out = n)); Pcv <- matrix(NA_real_, n, M)
  for (k in seq_len(cfg$folds)) { P <- predict_all(fold != k); Pcv[fold == k, ] <- P[fold == k, ] }
  Pny <- predict_all(!last); Pfull <- predict_all(rep(TRUE, n))
  wm <- function(p, idx) sum(w[idx] * (y[idx] - p[idx])^2) / sum(w[idx])
  mse_cv <- apply(Pcv, 2, wm, idx = rep(TRUE, n)); mse_ny <- apply(Pny, 2, wm, idx = last)
  noise <- sum(w * v0) / sum(w)
  psi <- (rank(mse_cv) + rank(mse_ny)) / 2
  ens_err <- function(theta) { wt <- (1 / psi)^theta; wt <- wt / sum(wt)
    c(cv = sqrt(wm(drop(Pcv %*% wt), rep(TRUE, n))), ny = sqrt(wm(drop(Pny %*% wt), last)), wt = list(wt)) }
  tr <- lapply(cfg$thetas, ens_err); theta <- cfg$thetas[which.min(vapply(tr, function(z) (z$cv + z$ny) / 2, 0))]
  wt <- (1 / psi)^theta; wt <- wt / sum(wt)
  u <- pmax((mse_cv + mse_ny) / 2 - noise, 0.01)                 # unexplained held-out variance of each model
  # coverage of the 95% interval on held-out data (observed value = truth + count noise)
  sim <- function(P, idx) { S <- 300; j <- sample.int(M, S, TRUE, wt); cells <- which(idx)
    Y <- vapply(seq_len(S), function(s) P[cells, j[s]] + sqrt(u[j[s]]) * rnorm(length(cells)) + sqrt(v0[cells]) * rnorm(length(cells)), numeric(length(cells)))
    Y <- matrix(Y, length(cells)); mean(y[cells] >= apply(Y, 1, quantile, 0.025) & y[cells] <= apply(Y, 1, quantile, 0.975)) }
  cover <- c(cv = sim(Pcv, rep(TRUE, n)), ny = sim(Pny, last))
  # final draws
  S <- cfg$draws; j <- sample.int(M, S, TRUE, wt)
  L <- vapply(seq_len(S), function(s) Pfull[, j[s]] + sqrt(u[j[s]]) * rnorm(n), numeric(n))
  D <- pmax(exp(L) * dd$pop / 1e5 - 0.5, 0)
  # scale so the cause's window total equals the observed Consensus total: the model then moves deaths between counties and years and measures uncertainty, but does not change the national level
  kappa_raw <- sum(dd$d) / max(sum(rowMeans(D)), 1e-9); kappa <- min(max(kappa_raw, 0.5), 2); D <- D * kappa
  idx_cty <- rep(seq_len(n / ny), each = ny)
  qn <- function(x) c(mean(x), quantile(x, c(0.025, 0.975)))
  cells <- cbind(t(apply(D, 1, qn)))
  nat <- vapply(seq_len(ny), function(t) colSums(D[dd$year == sort(unique(dd$year))[t], , drop = FALSE]), numeric(S))      # S x ny
  cavg <- vapply(seq_len(n / ny), function(i) colMeans(D[((i - 1) * ny + 1):(i * ny), , drop = FALSE]), numeric(S))  # S x county
  # which covariates matter: weight of the models that hold each one, and the mean direction
  inc <- vapply(cn, function(cv) sum(wt[rep(vapply(sets, function(S_) cv %in% S_, TRUE), each = 3)]), 0)
  dirn <- vapply(cn, function(cv) { h <- which(vapply(sets, function(S_) cv %in% S_, TRUE)); if (!length(h)) return(0)
    sum(vapply(h, function(s) { b <- lm.wfit(Xs[[s]], y, w)$coefficients[cv]; sign(b) * sum(wt[(s - 1) * 3 + 1:3]) }, 0)) / max(sum(wt[rep(seq_along(sets) %in% h, each = 3)]), 1e-12) }, 0)
  top <- order(-wt)[seq_len(min(8, M))]
  models <- data.table(rank = seq_along(top), covariates = vapply(grid$set[top], function(s) if (length(sets[[s]])) paste(CODEM_COV_LABEL[sets[[s]]], collapse = " + ") else "none (reporting level only)", ""),
                       smoothing = grid$st[top], weight = wt[top], rmse_cv = sqrt(mse_cv[top]), rmse_ny = sqrt(mse_ny[top]))
  best <- which.min(psi); nul <- which(grid$set == 1 & grid$st == "none")
  val <- list(models = M, theta = theta, rmse_cv = tr[[match(theta, cfg$thetas)]]$cv, rmse_ny = tr[[match(theta, cfg$thetas)]]$ny,
              best_cv = sqrt(mse_cv[best]), best_ny = sqrt(mse_ny[best]), null_cv = sqrt(mse_cv[nul]), null_ny = sqrt(mse_ny[nul]),
              cover_cv = cover[["cv"]], cover_ny = cover[["ny"]], st_weight = tapply(wt, grid$st, sum)[stn] |> as.list(),
              noise = sqrt(noise), kappa = kappa_raw, kappa_used = kappa)
  list(cells = data.table(ck = dd$ck, year = dd$year, obs = dd$d, est = cells[, 1], lo = cells[, 2], hi = cells[, 3], pop = dd$pop),
       nat = nat, cavg = cavg, models = models, val = val, inclusion = inc, direction = dirn)
}

# ---- driver ----------------------------------------------------------------------
bod_codem_deaths <- function(trend_file = "Outputs/bod_trend_2022_2035.parquet", out_dir = "Outputs", ck_order = NULL,
                             cfg = CODEM_CFG, only = NULL, write = TRUE) {
  tr <- as.data.table(arrow::read_parquet(trend_file))[method == "Consensus" & type == "Estimated"]
  years <- sort(unique(tr$year)); ck <- if (is.null(ck_order)) sort(unique(tr$ck)) else ck_order
  pop <- unique(tr[, .(ck, year, population)])
  g <- fread("config/gbd2023_causes.csv"); lvl1 <- g[level == 1, cause_name]
  root <- function(nm) { p <- nm; for (i in 1:6) { q <- g$parent[match(p, g$cause_name)]; if (is.na(q) || !nzchar(q)) break; p <- q }; p }
  fam_of <- function(nm) { r <- root(nm); if (grepl("^Communicable", r)) "cmnn" else if (grepl("^Non-communicable", r)) "ncd" else if (grepl("^Injur", r)) "inj" else "oth" }
  tot <- tr[, .(d = sum(deaths)), by = cause][d >= cfg$min_deaths][order(-d)]
  if (!is.null(only)) tot <- tot[cause %in% only]
  allc <- tr[, .(dall = sum(deaths)), by = .(ck, year)]
  base <- CJ(ck = ck, year = years)
  base <- merge(base, pop, by = c("ck", "year"), all.x = TRUE); setnames(base, "population", "pop")
  ap <- base[, .(m = mean(pop)), by = ck]; avgpop <- ap$m[match(ck, ap$ck)]
  cov <- codem_covariates(ck, years, avgpop); base <- merge(base, cov, by = c("ck", "year"))
  base <- merge(base, allc, by = c("ck", "year"), all.x = TRUE)
  base[, ord := match(ck, ..ck)]; setorder(base, ord, year)
  adj <- codem_adjacency(); stopifnot(length(adj) == length(ck))
  W <- lapply(cfg$st, function(p) codem_kernel(adj, length(years), p[["omega"]], p[["zeta"]]))
  message("[codem] ", nrow(tot), " causes (", round(100 * sum(tot$d) / sum(tr$deaths), 1), "% of Consensus deaths); ",
          length(ck), " counties x ", length(years), " years; ", length(CODEM_COV_LABEL), " candidate covariates")
  one <- function(cs) {
    d <- tr[cause == cs, .(d = sum(deaths)), by = .(ck, year)]
    dd <- merge(base, d, by = c("ck", "year"), all.x = TRUE); dd[is.na(d), d := 0]
    dd[, rep := log((pmax(dall - d, 0) + 1) / pop * 1e5)]; setorder(dd, ord, year)
    r <- tryCatch(codem_cause(dd, fam_of(cs), W, cfg, cfg$seed + match(cs, tot$cause)), error = function(e) { message("[codem] ", cs, ": ", conditionMessage(e)); NULL })
    if (!is.null(r)) r$family <- fam_of(cs); r
  }
  res <- parallel::mclapply(tot$cause, one, mc.cores = cfg$workers, mc.preschedule = FALSE); names(res) <- tot$cause
  res <- res[!vapply(res, is.null, TRUE)]
  # tables
  cells <- rbindlist(lapply(names(res), function(cs) cbind(cause = cs, res[[cs]]$cells)))
  cells[, `:=`(rate = est / pop * 1e5, county = ck)]
  mods <- rbindlist(lapply(names(res), function(cs) cbind(cause = cs, res[[cs]]$models)))
  vtab <- rbindlist(lapply(names(res), function(cs) { v <- res[[cs]]$val; data.table(cause = cs, family = res[[cs]]$family, models = v$models, theta = v$theta,
    ensemble_rmse_cv = v$rmse_cv, best_single_rmse_cv = v$best_cv, null_rmse_cv = v$null_cv, ensemble_rmse_latest_year = v$rmse_ny,
    best_single_rmse_latest_year = v$best_ny, null_rmse_latest_year = v$null_ny, coverage95_cv = v$cover_cv, coverage95_latest_year = v$cover_ny,
    scale_factor_raw = v$kappa, scale_factor_used = v$kappa_used, observed_deaths_per_year = sum(res[[cs]]$cells$obs) / length(years), ensemble_deaths_per_year = sum(res[[cs]]$cells$est) / length(years)) }))
  if (write) { dir.create(out_dir, showWarnings = FALSE)
    arrow::write_parquet(as.data.frame(cells), file.path(out_dir, "bod_codem_deaths.parquet"))
    fwrite(mods, file.path(out_dir, "bod_codem_models.csv")); fwrite(vtab, file.path(out_dir, "bod_codem_validation.csv")) }
  message(sprintf("[codem] done. Held-out error vs best single model: %.1f%% lower (median); vs reporting-only baseline: %.1f%% lower; 95%% interval covers %.0f%% (random cells) and %.0f%% (latest year)",
          100 * (1 - median(vtab$ensemble_rmse_cv / vtab$best_single_rmse_cv)), 100 * (1 - median(vtab$ensemble_rmse_cv / vtab$null_rmse_cv)),
          100 * mean(vtab$coverage95_cv), 100 * mean(vtab$coverage95_latest_year)))
  list(res = res, years = years, ck = ck, cells = cells, models = mods, validation = vtab, totals = tot, all_deaths = sum(tr$deaths))
}

# ---- compact payload for the dashboard (Death model tab) ----------------------------
# nodes: data frame with id and name of the dashboard cause nodes; ck_order: county order of the dashboard
bod_codem_payload <- function(cm, nodes, ck_order = cm$ck) {
  r3 <- function(x) round(as.numeric(x), 3); sg <- function(x) signif(as.numeric(x), 4)
  ny <- length(cm$years); v <- cm$validation; out <- list()
  for (cs in names(cm$res)) {
    id <- nodes$id[match(cs, nodes$name)]; if (is.na(id)) { message("[codem] no dashboard node for: ", cs); next }
    x <- cm$res[[cs]]; ce <- x$cells[match(paste(rep(ck_order, each = ny), rep(cm$years, length(ck_order))), paste(ck, year))]
    vv <- v[cause == cs]
    nat <- apply(x$nat, 2, function(z) c(mean(z), quantile(z, c(0.025, 0.975)))); cav <- apply(x$cavg, 2, function(z) c(mean(z), quantile(z, c(0.025, 0.975))))
    cav <- cav[, match(ck_order, cm$ck), drop = FALSE]
    ob_y <- tapply(x$cells$obs, x$cells$year, sum); ob_c <- tapply(x$cells$obs, x$cells$ck, sum)[ck_order] / ny
    out[[id]] <- list(n = cs, f = x$family, d = sg(sum(x$cells$obs) / ny),
      a = sg(c(mean(x$nat), quantile(rowMeans(x$nat), c(0.025, 0.975)))), o = sg(ob_y), e = sg(nat[1, ]), l = sg(nat[2, ]), h = sg(nat[3, ]),
      k = list(o = sg(ob_c), e = sg(cav[1, ]), l = sg(cav[2, ]), h = sg(cav[3, ])),
      y = list(o = sg(ce$obs), e = sg(ce$est), l = sg(ce$lo), h = sg(ce$hi)),
      w = lapply(seq_len(nrow(x$models)), function(i) list(c = x$models$covariates[i], s = x$models$smoothing[i], w = r3(x$models$weight[i]), a = r3(x$models$rmse_cv[i]), b = r3(x$models$rmse_ny[i]))),
      i = lapply(setNames(names(x$inclusion), names(x$inclusion)), function(k) c(r3(x$inclusion[[k]]), r3(x$direction[[k]]))),
      s = r3(unlist(x$val$st_weight)),
      v = list(ecv = r3(vv$ensemble_rmse_cv), ncv = r3(vv$null_rmse_cv), bcv = r3(vv$best_single_rmse_cv), eny = r3(vv$ensemble_rmse_latest_year), nny = r3(vv$null_rmse_latest_year), bny = r3(vv$best_single_rmse_latest_year),
               ccv = r3(vv$coverage95_cv), cny = r3(vv$coverage95_latest_year), m = vv$models, th = vv$theta, sc = r3(vv$scale_factor_raw), su = r3(vv$scale_factor_used)))
  }
  fam <- v[, .(causes = .N, deaths = sum(observed_deaths_per_year), vs_null = median(ensemble_rmse_cv / null_rmse_cv), vs_null_latest = median(ensemble_rmse_latest_year / null_rmse_latest_year),
               cover = mean(coverage95_cv), cover_latest = mean(coverage95_latest_year)), by = family]
  list(years = cm$years, labels = as.list(CODEM_COV_LABEL), n_causes = length(out), share = r3(sum(cm$totals$d) / cm$all_deaths),
       summary = list(vs_null = r3(median(v$ensemble_rmse_cv / v$null_rmse_cv)), vs_best = r3(median(v$ensemble_rmse_cv / v$best_single_rmse_cv)), vs_null_latest = r3(median(v$ensemble_rmse_latest_year / v$null_rmse_latest_year)),
                      cover = r3(mean(v$coverage95_cv)), cover_latest = r3(mean(v$coverage95_latest_year)), models = median(v$models),
                      by_family = lapply(split(fam, fam$family), function(z) lapply(as.list(z[, -1]), r3))),
       folds = CODEM_CFG$folds, draws = CODEM_CFG$draws, min_deaths = CODEM_CFG$min_deaths, causes = out)
}

