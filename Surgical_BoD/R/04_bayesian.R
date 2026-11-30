# =============================================================================
# 04_bayesian.R - INLA negative-binomial BYM2 model (as in Bayesian_code.R)
# =============================================================================
#   y ~ age_band + sex + year_factor + f(idx, model = "bym2", graph = county adjacency)
#   family = "nbinomial", offset = log(population)
#   PC priors: prec pc.prec(0.76, 0.01), phi pc(0.5, 0.5); fixed effects N(0, 10^2)
#   (CFG$bayes_fixed_prec = 0.01; fits made earlier with N(0, 100^2) that passed the
#   plausibility guard were kept). Guard: a posterior total > CFG$bayes_max_ratio x
#   the observed adjusted count is treated as unstable -> Poisson-Gamma.
# y = tracker records adjusted for reporting with the M1 facility weights,
# on the full county x age band x sex x year grid (zero cells included); fitted
# separately for cases (Morbidity) and deaths (Mortality).
# Point estimate = posterior median; 95% credible interval = 2.5th-97.5th percentiles
# (posterior mean kept as post_mean). Posterior samples of every cell give 95% credible intervals - nationally and
# by county, year, sex, age band, county x sex and county x year - for cases,
# deaths, crude morbidity/mortality/DALY rates per 100,000, case fatality,
# age-standardised morbidity and mortality rates (national/county/sex/year),
# YLD (cases x cell DW) and YLL
# (deaths x cell life expectancy); DALY = YLD + YLL sample by sample.
# One fit per distinct condition set; results cached in cache/bayes/ so an
# interrupted run resumes where it stopped.
# Sparse condition sets (cases < bayes_min, deaths < bayes_min_deaths) or failed
# INLA fits use a conjugate Poisson-Gamma (Jeffreys) model: national total ~
# Gamma(Y + 0.5, 1) allocated to cells by Dirichlet(y + 0.5/ncell), so every
# group still has a posterior with 95% credible intervals.
# =============================================================================

run_bayesian <- function(inp, grp) {
  suppressMessages(library(INLA))
  mult <- method_multipliers(inp)$fac
  key_cty <- inp$county_names |> distinct(ck, .keep_all = TRUE)
  pop_band <- inp$pop |>
    mutate(age_band = age_band(age_group)) |>
    group_by(ck, Year, gender, age_band) |>
    summarise(le = weighted.mean(life_expectancy, population, na.rm = TRUE),
              population = sum(population), .groups = "drop")
  grid <- expand_grid(ck = inp$shp$ck, Year = CFG$years, gender = c("female", "male"),
                      age_band = sort(unique(pop_band$age_band))) |>
    left_join(inp$shp |> st_drop_geometry() |> dplyr::select(ck, idx), by = "ck") |>
    left_join(pop_band, by = c("ck", "Year", "gender", "age_band")) |>
    filter(!is.na(population), population > 0) |>
    mutate(year_factor = factor(Year), log_pop = log(population))

  trk <- inp$trk |>
    left_join(mult |> dplyr::select(county, keph_level_name, M1_Facility), by = c("county", "keph_level_name")) |>
    mutate(w = replace_na(M1_Facility, 0)) |>
    filter(!is.na(ck), !is.na(age_band), gender %in% c("female", "male"), ck %in% grid$ck) |>
    as.data.table()

  formula_bym <- y ~ age_band + gender + year_factor +
    f(idx, model = "bym2", graph = inp$adj, scale.model = TRUE,
      hyper = list(prec = list(prior = "pc.prec", param = c(0.76, 0.01)),
                   phi  = list(prior = "pc",      param = c(0.5, 0.5))))

  fit_samples <- function(dat) {
    fit <- tryCatch(inla(formula_bym, family = "nbinomial", data = dat, offset = log_pop,
                         control.fixed = list(mean = 0, prec = CFG$bayes_fixed_prec, mean.intercept = 0, prec.intercept = 0.0001),
                         control.predictor = list(compute = TRUE, link = 1),
                         control.compute = list(config = TRUE),
                         num.threads = CFG$bayes_threads, verbose = FALSE, silent = 2L),
                    error = function(e) NULL)
    if (is.null(fit) || is.null(fit$misc$configs)) return(NULL)      # failed / incomplete fit
    smp <- tryCatch(inla.posterior.sample(CFG$bayes_samples, fit, selection = list(Predictor = 0),
                                          num.threads = CFG$bayes_threads), error = function(e) NULL)
    if (is.null(smp)) return(NULL)
    m <- exp(vapply(smp, function(s) s$latent[, 1], numeric(nrow(dat))))   # cells x samples
    if (any(!is.finite(m))) return(NULL)
    # plausibility guard: posterior total far beyond the observed (adjusted) count = unstable fit
    if (sum(rowMeans(m)) > CFG$bayes_max_ratio * (sum(dat$y) + 10)) return(NULL)
    m
  }
  # INLA intermittently converges to a bad solution on sparse data (a fit giving ~3.5x the observed
  # adjusted count appeared in one of several identical fits), so a failed/implausible fit is retried
  # up to 3 times before the Poisson-Gamma fallback is used.
  fit_retry <- function(dat) { for (i in 1:3) { m <- fit_samples(dat); if (!is.null(m)) return(m) }; NULL }
  # ---- sparse fallback: conjugate Poisson-Gamma (Jeffreys) ------------------
  # total ~ Gamma(Y + 0.5, 1); allocation to cells ~ Dirichlet(y_cell + 0.5/ncell)
  sparse_samples <- function(y, S = CFG$bayes_samples) {
    tot <- rgamma(S, shape = sum(y) + 0.5, rate = 1)
    g <- matrix(rgamma(length(y) * S, shape = y + 0.5 / length(y), rate = 1), nrow = length(y))
    sweep(sweep(g, 2, colSums(g), "/"), 2, tot, "*")
  }
  # ---- posterior summaries of every measure at every level -------------------
  # point estimate = posterior median (robust to skewed posteriors); mean kept as post_mean
  qsum <- function(M, measure, level) {
    q <- apply(M, 1, quantile, c(0.025, 0.5, 0.975), na.rm = TRUE)
    tibble(key = rownames(M), measure = measure, level = level,
           median = q[2, ], mean = rowMeans(M), lo = q[1, ], hi = q[3, ])
  }
  std_w <- pop_band |> group_by(age_band) |> summarise(p = sum(population)) |> mutate(w = p / sum(p)) |>
    dplyr::select(age_band, w) |> deframe()
  summarise_all_levels <- function(C, D, dat) {
    YLD <- C * dat$dw_cell; YLL <- D * dat$le
    keys <- list(national = rep("Kenya", nrow(dat)), county = dat$ck, sex = dat$gender, age_band = dat$age_band,
                 county_sex = paste(dat$ck, dat$gender, sep = "|"), year = as.character(dat$Year),
                 county_year = paste(dat$ck, dat$Year, sep = "|"))
    map_dfr(names(keys), function(lv) {
      k <- keys[[lv]]; f <- if (lv %in% c("year", "county_year")) 1 else N_YEARS
      Ck <- rowsum(C, k) / f; Dk <- rowsum(D, k) / f
      Yd <- rowsum(YLD, k) / f; Yl <- rowsum(YLL, k) / f
      popk <- as.vector(rowsum(dat$population, k) / f)
      out <- bind_rows(
        qsum(Ck, "cases", lv), qsum(Dk, "deaths", lv), qsum(Yd, "yld", lv), qsum(Yl, "yll", lv),
        qsum(Yd + Yl, "daly", lv),
        qsum(1e5 * Ck / popk, "prev_rate", lv), qsum(1e5 * Dk / popk, "mort_rate", lv),
        qsum(1e5 * (Yd + Yl) / popk, "daly_rate", lv),
        qsum(100 * Dk / pmax(Ck + Dk, 1e-9), "cfr", lv))
      if (lv %in% c("national", "county", "sex", "year")) {     # direct age standardisation
        kb <- paste(k, dat$age_band, sep = "#")
        popkb <- as.vector(rowsum(dat$population, kb))
        wk <- std_w[str_extract(rownames(rowsum(C[, 1, drop = FALSE], kb)), "[^#]+$")]
        kk <- str_remove(rownames(rowsum(C[, 1, drop = FALSE], kb)), "#[^#]+$")
        out <- bind_rows(out,
          qsum(rowsum(1e5 * wk * rowsum(C, kb) / popkb, kk), "asr_prev", lv),
          qsum(rowsum(1e5 * wk * rowsum(D, kb) / popkb, kk), "asr_mort", lv))
      }
      out
    })
  }

  sets <- grp$groups |> filter(!is.na(sig)) |> distinct(sig, .keep_all = TRUE)
  if (nzchar(Sys.getenv("BAYES_TEST")))   # quick check: ALL, one specialty, two sparse interventions
    sets <- bind_rows(sets |> filter(gid %in% c("ALL", "S_General")),
                      sets |> filter(gid %in% c("I068", "I274", "I024", "I485")))
  if (nzchar(Sys.getenv("BAYES_SHARD"))) {   # "i/n": this process fits every n-th set (parallel prefit)
    sh <- as.integer(strsplit(Sys.getenv("BAYES_SHARD"), "/")[[1]])
    sets <- sets[seq_len(nrow(sets)) %% sh[2] == sh[1] %% sh[2], ]
  }
  cat("  condition sets to model:", nrow(sets), "(cached ones are skipped)\n")
  t0 <- Sys.time()
  res <- vector("list", nrow(sets))
  for (i in seq_len(nrow(sets))) {
    cf <- file.path(CFG$cache_dir, "bayes", paste0(sets$sig[i], "_v4.rds"))
    if (file.exists(cf)) { res[[i]] <- readRDS(cf); next }
    m <- grp$mem[gid == sets$gid[i]]
    r <- trk[m, on = "Final_Code", nomatch = 0]
    agg <- r[, .(y_cases = round(sum(w * (mode == "Morbidity"))), y_deaths = round(sum(w * (mode == "Mortality"))),
                 dw_cell = sum(w * dw * (mode == "Morbidity")) / pmax(sum(w * (mode == "Morbidity")), 1e-9),
                 n_cases = sum(mode == "Morbidity"), n_deaths = sum(mode == "Mortality")),
             by = .(ck, Year, gender, age_band)]
    dat <- grid |> left_join(as_tibble(agg), by = c("ck", "Year", "gender", "age_band")) |>
      mutate(across(c(y_cases, y_deaths, n_cases, n_deaths), ~ replace_na(.x, 0)))
    dw_mean <- with(dat, sum(dw_cell * y_cases, na.rm = TRUE) / max(sum(y_cases), 1))
    dat$dw_cell <- if_else(is.na(dat$dw_cell) | dat$y_cases == 0, dw_mean, dat$dw_cell)
    n_c <- sum(dat$n_cases); n_d <- sum(dat$n_deaths)
    C <- if (n_c >= CFG$bayes_min) fit_retry(mutate(dat, y = y_cases)) else NULL
    D <- if (n_d >= CFG$bayes_min_deaths) fit_retry(mutate(dat, y = y_deaths)) else NULL
    st_lab <- function(M, n, mn, what) if (!is.null(M)) "INLA BYM2" else if (n == 0) paste("no tracker", what, "(Poisson-Gamma prior only)") else
      if (n < mn) "Poisson-Gamma (sparse data)" else "Poisson-Gamma (INLA failed or unstable)"
    st_c <- st_lab(C, n_c, CFG$bayes_min, "records"); st_d <- st_lab(D, n_d, CFG$bayes_min_deaths, "deaths")
    # tail check: a national posterior mean above its 97.5% quantile = unstable heavy tail
    heavy <- function(M) { if (is.null(M)) return(FALSE); tot <- colSums(M); mean(tot) > quantile(tot, 0.975) }
    if (heavy(C)) C <- NULL
    if (heavy(D)) D <- NULL
    if (is.null(C)) C <- sparse_samples(dat$y_cases)
    if (is.null(D)) D <- sparse_samples(dat$y_deaths)
    # per-cell (county x year x sex x age band) estimates for the combined cross-tab
    cq <- function(M, ms) { q <- apply(M, 1, quantile, c(0.025, 0.5, 0.975))
      tibble(ck = dat$ck, Year = dat$Year, gender = dat$gender, age_band = dat$age_band,
             measure = ms, median = q[2, ], mean = rowMeans(M), lo = q[1, ], hi = q[3, ]) }
    cell <- bind_rows(cq(C, "cases"), cq(D, "deaths"), cq(C * dat$dw_cell + D * dat$le, "daly"))
    out <- list(sig = sets$sig[i], n_cases = n_c, n_deaths = n_d, status_cases = st_c, status_deaths = st_d,
                summ = summarise_all_levels(C, D, dat), cell = cell)
    saveRDS(out, cf); res[[i]] <- out
    if (i %% 10 == 0) cat(sprintf("   ... %d of %d sets (%.1f min)\n", i, nrow(sets),
                                  as.numeric(difftime(Sys.time(), t0, units = "mins"))))
  }

  cells <- map_dfr(res, ~ .x$cell |> mutate(sig = .x$sig)) |>
    left_join(key_cty, by = "ck") |> dplyr::select(-ck)
  long <- map_dfr(res, ~ .x$summ |> mutate(sig = .x$sig))
  status <- map_dfr(res, ~ tibble(sig = .x$sig, bayes_status_cases = .x$status_cases,
                                  bayes_status_deaths = .x$status_deaths))
  long <- long |>
    separate_wider_delim(key, "|", names = c("k1", "k2"), too_few = "align_start") |>
    mutate(ck = if_else(level %in% c("county", "county_sex", "county_year"), k1, NA_character_),
           gender = case_when(level == "sex" ~ k1, level == "county_sex" ~ k2),
           age_band = if_else(level == "age_band", k1, NA_character_),
           Year = case_when(level == "year" ~ suppressWarnings(as.numeric(k1)),
                            level == "county_year" ~ suppressWarnings(as.numeric(k2)))) |>
    left_join(key_cty, by = "ck") |>
    mutate(county = if_else(is.na(ck), "Kenya", county)) |>
    dplyr::select(sig, measure, level, county, gender, age_band, Year, median, mean, lo, hi)
  list(long = long, status = status, cells = cells)
}
