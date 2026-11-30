# =============================================================================
# ortho_keph_summary.R - the three Orthopaedic procedures of the surgical
# package, summarised by KEPH level of the reporting facility under Methods 1-7
# =============================================================================
# Scope: the three Orthopaedic rows of the "Specialized Surgeries" tab of the
#   package Google Sheet: Total hip replacement (THR), Total knee replacement
#   (TKR) and Rotator cuff repair; plus the three combined (each tracker record
#   counted once). Conditions and ICD-11 codes are the team's, with the verified
#   corrections in Surgical_BoD/inputs/package_code_overrides.csv.
# Data: df_dfs = the cleaned KHIS M&M tracker (Cache/dfs_df_clean.rds through
#   master_cleaning.R), 2022-2025. KEPH level = level of the facility that
#   reported the record (Geocodes_AllHealthFacilitiesInKenya.xlsx).
# Methods: Unadjusted, M1 facility, M2 catchment, M3 bed capacity, M1b Level 4-6,
#   M5 MOH 718 (as in the disease scripts) and M7 Bayesian hierarchical model
#   (INLA negative binomial, BYM2 county effect, age band + sex + year + KEPH
#   level, offset log population). Triangulated = higher of M1b and M7.
# Run from the project root:
#   Rscript Surgical_BoD/ortho_keph_summary.R --package
# Output: Outputs/Orthopaedic_KEPH_Summary_<date>/ (workbook, CSV, charts)
# =============================================================================

# Never connect to XQuartz: some package loaded by the project setup initialises Tk, and when XQuartz quits
# (it does when idle) the whole R process exits ("X connection ... broken"), killing long runs.
Sys.setenv(DISPLAY = "")
suppressMessages(library(INLA))
for (f in c("00_config.R", "01_inputs.R", "02_dw_lookup.R", "03_six_methods.R", "05_bod.R", "12_package.R"))
  source(file.path("Surgical_BoD", "R", f))
if (PROFILE != "package") stop("Run with --package (reads the package Google Sheet).")
set.seed(23)
CFG$ortho_m7_runs <- as.integer(Sys.getenv("ORTHO_M7_RUNS", "5"))   # independent INLA fits pooled for Method 7
CFG$ortho_m7_tol  <- 1.5                                              # fit-to-consensus tolerance (factor)
CFG$ortho_m7_cond_runs <- as.integer(Sys.getenv("ORTHO_M7_COND_RUNS", "3"))   # pooled fits per condition (sparser, cheaper)

OUT  <- file.path("Outputs", paste0("Orthopaedic_KEPH_Summary_", format(Sys.Date(), "%Y%m%d")))
dir.create(file.path(OUT, "charts"), showWarnings = FALSE, recursive = TRUE)
KEPH     <- c("Level 2", "Level 3", "Level 4", "Level 5", "Level 6")
KEPH_ALL <- c(KEPH, "Unknown", "All levels")
M_LAB <- c(Unadjusted = "Unadjusted", M1_Facility = "M1 Facility", M2_Catchment = "M2 Catchment",
           M3_BedCapacity = "M3 Bed capacity", M1b_Level4_6 = "M1b Level 4-6", M5_MOH718 = "M5 MOH 718",
           Bayesian = "M7 Bayesian (95% CrI)", Triangulated = "Triangulated (higher of M1b, M7)")
MEAS <- c(cases = "Morbidity: cases per year", deaths = "Mortality: deaths per year",
          yld = "YLD per year", yll = "YLL per year", daly = "DALYs per year")

# ---- 1. inputs ----------------------------------------------------------------
log_step("1/6 Inputs (package mapping from the Google Sheet, tracker, population, weights)")
inp <- load_inputs()
CFG$condition_level <- TRUE        # also build one group per ICD-11 code (condition) of each procedure
dw  <- build_dw_lookup(inp)
grp <- build_groups(inp, dw)

ortho <- inp$map |> filter(specialty == "Orthopaedic", package_tab == "Specialized Surgeries", is_intervention)
stopifnot("expected exactly three Orthopaedic procedures on the Specialized Surgeries tab" = nrow(ortho) == 3)
short <- function(x) case_when(str_detect(x, regex("hip", TRUE)) ~ "Total hip replacement (THR)",
                               str_detect(x, regex("knee", TRUE)) ~ "Total knee replacement (TKR)",
                               str_detect(x, regex("rotator", TRUE)) ~ "Rotator cuff repair", TRUE ~ x)
sel <- ortho |> transmute(no, gid = paste0("I", str_pad(no, 3, pad = "0")), group = short(intervention),
                          condition, icd, intervention)
# condition label = the OFFICIAL ICD-11 name of the code (records are selected by code, so that is what is counted);
# the team's own wording is shown beside it on the 'ICD-11 codes used' sheet
cond <- grp$groups |> filter(group_type == "Condition", parent_no %in% sel$no) |>
  transmute(gid, parent_no, icd = icd_code) |>
  left_join(PKG_VALIDATION |> distinct(no, code, official_name), by = c("parent_no" = "no", "icd" = "code")) |>
  mutate(cond_label = paste0(coalesce(official_name, icd), " [", icd, "]")) |>
  left_join(sel |> dplyr::select(no, procedure = group), by = c("parent_no" = "no")) |>
  mutate(group = paste0(procedure, ": ", cond_label))
groups <- bind_rows(
  sel |> transmute(gid, group, kind = "Procedure", procedure = group, cond_label = NA_character_, icd = icd),
  tibble(gid = "ORTHO3", group = "All three combined (deduplicated)", kind = "Procedure",
         procedure = "All three combined (deduplicated)", cond_label = NA_character_, icd = NA_character_),
  cond |> transmute(gid, group, kind = "Condition", procedure, cond_label, icd))
cat("  procedures:", paste(sel$group, collapse = " | "), "| conditions:", nrow(cond), "\n")

m3   <- grp$mem[gid %in% sel$gid, .(gid, Final_Code, dw)]
all3 <- m3[, .(dw = mean(dw)), by = Final_Code][, gid := "ORTHO3"]
mc   <- grp$mem[gid %in% cond$gid, .(gid, Final_Code, dw)]
mem_sel <- rbind(m3, all3[, .(gid, Final_Code, dw)], mc)

# independent count of matching tracker records (for the reconciliation sheet)
raw_n <- function(gid_) {
  fc <- mem_sel[gid == gid_, Final_Code]
  inp$trk |> filter(Final_Code %in% fc) |> count(mode, name = "n") |> mutate(gid = gid_)
}
raw <- map_dfr(groups$gid, raw_n)

# ---- 2. Methods 1-6 by KEPH level -----------------------------------------------
log_step("2/6 Methods 1-6 by KEPH level")
six <- run_six_methods(inp, list(mem = mem_sel))
k6  <- six$keph |> filter(gid %in% groups$gid)
tot <- k6 |> group_by(gid, method) |> summarise(across(c(cases, deaths, yld, yll), sum), .groups = "drop") |>
  mutate(keph_level_name = "All levels")
k6  <- bind_rows(k6, tot) |>
  tidyr::complete(gid = groups$gid, keph_level_name = KEPH_ALL, method = METHODS,
                  fill = list(cases = 0, deaths = 0, yld = 0, yll = 0))
obs <- k6 |> filter(method == "Unadjusted") |> transmute(gid, keph = keph_level_name,
                                                          obs_cases = cases, obs_deaths = deaths)
a6 <- k6 |> mutate(
  cases_v = cases / N_YEARS, cases_lo = pois_lo(round(cases)) / N_YEARS, cases_hi = pois_hi(round(cases)) / N_YEARS,
  deaths_v = deaths / N_YEARS, deaths_lo = pois_lo(round(deaths)) / N_YEARS, deaths_hi = pois_hi(round(deaths)) / N_YEARS,
  yld_v = yld / N_YEARS, yll_v = yll / N_YEARS,
  yld_lo = if_else(cases > 0, yld_v * cases_lo / cases_v, 0), yld_hi = if_else(cases > 0, yld_v * cases_hi / cases_v, 0),
  yll_lo = if_else(deaths > 0, yll_v * deaths_lo / deaths_v, 0), yll_hi = if_else(deaths > 0, yll_v * deaths_hi / deaths_v, 0),
  daly_v = yld_v + yll_v, daly_lo = yld_lo + yll_lo, daly_hi = yld_hi + yll_hi)
L6 <- bind_rows(lapply(names(MEAS), function(ms)
  a6 |> transmute(gid, keph = keph_level_name, method, measure = ms,
                  value = .data[[paste0(ms, "_v")]], lo = .data[[paste0(ms, "_lo")]], hi = .data[[paste0(ms, "_hi")]])))

# ---- 3. Method 7: the standard Bayesian hierarchical model, split by KEPH level ----------
# M7 estimates the burden per county x age band x sex x year; it has no facility dimension.
# A first version with a KEPH-level term added to the model gave a single fit that did not
# reconcile with the standard M7 (THR 8,294 vs 2,201 cases a year). INLA intermittently
# converges to a similar bad solution (~8,100) even in the standard model, so the cause may
# be that instability rather than the KEPH term; it was not investigated further and the
# KEPH-term model is not used. Instead each cell's posterior is split across
# KEPH levels by the share of M1-adjusted tracker records at each level in that cell
# (no records in the cell: the county's mix; none in the county: the national mix of the
# procedure; no records of that outcome at all: the mix of its cases). The M7 total
# therefore equals the headline M7.
log_step("3/6 Method 7 - Bayesian hierarchical model (county x age x sex x year), split by KEPH level")
mult <- method_multipliers(inp)$fac
pop_band <- inp$pop |> mutate(age_band = age_band(age_group)) |>
  group_by(ck, Year, gender, age_band) |>
  summarise(le = weighted.mean(life_expectancy, population, na.rm = TRUE), population = sum(population), .groups = "drop")
key4 <- c("ck", "Year", "gender", "age_band")
grid <- expand_grid(ck = inp$shp$ck, Year = CFG$years, gender = c("female", "male"),
                    age_band = sort(unique(pop_band$age_band))) |>
  left_join(inp$shp |> st_drop_geometry() |> dplyr::select(ck, idx), by = "ck") |>
  left_join(pop_band, by = key4) |>
  filter(!is.na(population), population > 0) |>
  mutate(le = coalesce(le, mean(le, na.rm = TRUE)), year_factor = factor(Year), log_pop = log(population))
trk <- inp$trk |>
  left_join(mult |> dplyr::select(county, keph_level_name, M1_Facility), by = c("county", "keph_level_name")) |>
  mutate(w = replace_na(M1_Facility, 0)) |>
  filter(!is.na(ck), !is.na(age_band), gender %in% c("female", "male"), ck %in% grid$ck, keph_level_name %in% KEPH) |>
  as.data.table()

formula_std <- y ~ age_band + gender + year_factor +
  f(idx, model = "bym2", graph = inp$adj, scale.model = TRUE,
    hyper = list(prec = list(prior = "pc.prec", param = c(0.76, 0.01)),
                 phi  = list(prior = "pc",      param = c(0.5, 0.5))))
fit_std <- function(dat) {
  fit <- tryCatch(inla(formula_std, family = "nbinomial", data = dat, offset = log_pop,
                       control.fixed = list(mean = 0, prec = CFG$bayes_fixed_prec, mean.intercept = 0, prec.intercept = 0.0001),
                       control.predictor = list(compute = TRUE, link = 1), control.compute = list(config = TRUE),
                       num.threads = CFG$bayes_threads, verbose = FALSE, silent = 2L), error = function(e) NULL)
  if (is.null(fit) || is.null(fit$misc$configs)) return(NULL)
  smp <- tryCatch(inla.posterior.sample(CFG$bayes_samples, fit, selection = list(Predictor = 0),
                                        num.threads = CFG$bayes_threads), error = function(e) NULL)
  if (is.null(smp)) return(NULL)
  m <- exp(vapply(smp, function(s) s$latent[, 1], numeric(nrow(dat))))
  if (any(!is.finite(m))) return(NULL)
  if (sum(rowMeans(m)) > CFG$bayes_max_ratio * (sum(dat$y) + 10)) return(NULL)   # plausibility guard
  tt <- colSums(m); if (mean(tt) > quantile(tt, 0.975)) return(NULL)               # heavy-tail guard
  m
}
sparse_samples <- function(y, S = CFG$bayes_samples) {          # conjugate Poisson-Gamma fallback
  tot <- rgamma(S, shape = sum(y) + 0.5, rate = 1)
  g <- matrix(rgamma(length(y) * S, shape = y + 0.5 / length(y), rate = 1), nrow = length(y))
  sweep(sweep(g, 2, colSums(g), "/"), 2, tot, "*")
}
qs <- function(v) quantile(v, c(0.5, 0.025, 0.975), names = FALSE, na.rm = TRUE)

kk_of <- function(d) paste(d$ck, d$Year, d$gender, d$age_band, sep = "|")
share_mat <- function(dat, yk, fallback = NULL) {   # cells x KEPH matrix of shares (rows sum to 1)
  n <- nrow(dat); S <- matrix(NA_real_, n, length(KEPH), dimnames = list(NULL, KEPH))
  if (nrow(yk) == 0 || sum(yk$y) <= 0) {
    if (!is.null(fallback)) return(fallback)
    S[] <- 1 / length(KEPH); return(S)
  }
  ykey <- kk_of(yk); kk <- kk_of(dat)
  cell_tot <- tapply(yk$y, ykey, sum); cty_tot <- tapply(yk$y, yk$ck, sum); nat_tot <- sum(yk$y)
  for (k in KEPH) {
    sk <- yk$keph == k
    cell <- if (any(sk)) tapply(yk$y[sk], ykey[sk], sum)[kk] else rep(NA_real_, n)
    cty  <- if (any(sk)) tapply(yk$y[sk], yk$ck[sk], sum)[dat$ck] else rep(NA_real_, n)
    cell[is.na(cell)] <- 0; cty[is.na(cty)] <- 0
    ct <- as.numeric(cell_tot[kk]); ctt <- as.numeric(cty_tot[dat$ck])
    s_cell <- ifelse(!is.na(ct) & ct > 0, as.numeric(cell) / ct, NA_real_)
    s_cty  <- ifelse(!is.na(ctt) & ctt > 0, as.numeric(cty) / ctt, NA_real_)
    S[, k] <- dplyr::coalesce(s_cell, s_cty, sum(yk$y[sk]) / nat_tot)
  }
  S
}

# R independent INLA fits; posterior samples of the plausible fits are pooled. INLA intermittently converges to
# a bad solution on this data (e.g. THR 8,131 cases a year in one fit against ~2,350 in the others), so a fit is
# rejected when its total (a) exceeds 3x the M1-adjusted observed annual count (+5) or (b) is more than
# CFG$ortho_m7_tol times away from the median of the fits' medians.
fit_pool <- function(dat, y, runs) {
  dat$y <- y; fits <- list(); obs_adj <- sum(y) / N_YEARS
  for (i in seq_len(runs)) { m <- fit_std(dat); if (!is.null(m)) fits[[length(fits) + 1]] <- m }
  med_all <- vapply(fits, function(m) median(colSums(m)) / N_YEARS, numeric(1))
  ok <- med_all <= 3 * (obs_adj + 5)
  if (any(ok)) { cons <- median(med_all[ok]); ok <- ok & med_all >= cons / CFG$ortho_m7_tol & med_all <= cons * CFG$ortho_m7_tol }
  list(pooled = if (any(ok)) do.call(cbind, fits[ok]) else NULL, n = sum(ok), n_converged = length(fits),
       med = med_all[ok], med_rejected = med_all[!ok])
}
bayes_group <- function(g) {
  mg <- mem_sel[gid == g, .(Final_Code, dw)]
  r  <- trk[mg, on = "Final_Code", nomatch = 0]
  agg <- r[, .(y_cases = round(sum(w * (mode == "Morbidity"))), y_deaths = round(sum(w * (mode == "Mortality"))),
               wc = sum(w * (mode == "Morbidity")), dwsum = sum(w * dw * (mode == "Morbidity")),
               n_cases = sum(mode == "Morbidity"), n_deaths = sum(mode == "Mortality")),
           by = .(ck, Year, gender, age_band)]
  dat <- grid |> left_join(as_tibble(agg), by = key4) |>
    mutate(across(c(y_cases, y_deaths, wc, dwsum, n_cases, n_deaths), ~ replace_na(.x, 0)))
  dw_mean <- if (sum(dat$wc) > 0) sum(dat$dwsum) / sum(dat$wc) else mean(mg$dw)
  dat <- dat |> mutate(dw_cell = if_else(wc > 0, dwsum / wc, dw_mean))
  n_c <- sum(dat$n_cases); n_d <- sum(dat$n_deaths)
  none <- list(pooled = NULL, n = 0, med = numeric(0), med_rejected = numeric(0))
  runs <- if (groups$kind[groups$gid == g] == "Condition") CFG$ortho_m7_cond_runs else CFG$ortho_m7_runs
  fc <- if (n_c >= CFG$bayes_min) fit_pool(dat, dat$y_cases, runs) else none
  fd <- if (n_d >= CFG$bayes_min_deaths) fit_pool(dat, dat$y_deaths, runs) else none
  C <- fc$pooled; D <- fd$pooled
  st <- function(f, n, mn) if (f$n > 0) sprintf("INLA BYM2, pooled over %d of %d fits%s", f$n, runs,
                                                 if (length(f$med_rejected)) sprintf(" (%d rejected as implausible: %s per year)", length(f$med_rejected),
                                                                                     paste(round(f$med_rejected), collapse = ", ")) else "") else
    if (n == 0) "no tracker records (Poisson-Gamma prior only)" else
    if (n < mn) "Poisson-Gamma (sparse data)" else "Poisson-Gamma (INLA failed or unstable in every fit)"
  st_c <- st(fc, n_c, CFG$bayes_min); st_d <- st(fd, n_d, CFG$bayes_min_deaths)
  if (is.null(C)) C <- sparse_samples(dat$y_cases)
  if (is.null(D)) D <- sparse_samples(dat$y_deaths)
  YLD <- C * dat$dw_cell; YLL <- D * dat$le
  ykeys <- c("ck", "Year", "gender", "age_band")
  yk_c <- r[mode == "Morbidity", .(y = sum(w)), by = c(ykeys, keph = "keph_level_name")]
  yk_d <- r[mode == "Mortality",  .(y = sum(w)), by = c(ykeys, keph = "keph_level_name")]
  Sc <- share_mat(dat, yk_c); Sd <- share_mat(dat, yk_d, fallback = Sc)
  one <- function(k) {
    sc <- if (k == "All levels") rep(1, nrow(dat)) else Sc[, k]
    sd <- if (k == "All levels") rep(1, nrow(dat)) else Sd[, k]
    cs <- colSums(C * sc) / N_YEARS; ds <- colSums(D * sd) / N_YEARS
    ys <- colSums(YLD * sc) / N_YEARS; ls <- colSums(YLL * sd) / N_YEARS
    bind_rows(lapply(list(cases = cs, deaths = ds, yld = ys, yll = ls, daly = ys + ls), qs) |>
                imap(~ tibble(gid = g, keph = k, method = "Bayesian", measure = .y, value = .x[1], lo = .x[2], hi = .x[3])))
  }
  tbl <- bind_rows(lapply(c(KEPH, "All levels"), one))
  cat(sprintf("  %-60s cases %5d recs (%s) | deaths %4d recs (%s)\n", substr(groups$group[groups$gid == g], 1, 60), n_c, st_c, n_d, st_d))
  list(tbl = tbl, status = tibble(gid = g, status_cases = st_c, status_deaths = st_d, n_cases = n_c, n_deaths = n_d,
                                  fits_cases = paste(round(c(fc$med, fc$med_rejected)), collapse = ", "),
                                  fits_deaths = paste(round(c(fd$med, fd$med_rejected), 1), collapse = ", ")))
}
if (nzchar(Sys.getenv("ORTHO_NO_BAYES"))) {          # dry run: skip Method 7 (tests the rest of the script)
  LB <- tibble(gid = character(), keph = character(), method = character(), measure = character(), value = numeric(), lo = numeric(), hi = numeric())
  bstat <- tibble(gid = groups$gid, status_cases = "skipped", status_deaths = "skipped", n_cases = 0, n_deaths = 0, fits_cases = "", fits_deaths = "")
} else {
  bay <- map(groups$gid, bayes_group)
  LB  <- bind_rows(map(bay, "tbl")); bstat <- bind_rows(map(bay, "status"))
}

# reconciliation: the same procedures under the standard M7 (no KEPH term) from the pipeline cache
sig_of <- grp$groups |> filter(gid %in% sel$gid) |> dplyr::select(gid, sig)
std <- map_dfr(seq_len(nrow(sig_of)), function(i) {
  f <- file.path(CFG$cache_dir, "bayes", paste0(sig_of$sig[i], "_v4.rds"))
  if (is.na(sig_of$sig[i]) || !file.exists(f)) return(NULL)
  readRDS(f)$summ |> filter(level == "national", measure %in% c("cases", "deaths")) |>
    transmute(gid = sig_of$gid[i], measure, std_median = median, std_lo = lo, std_hi = hi)
})

# ---- 4. triangulation -----------------------------------------------------------------
log_step("4/6 Triangulation and assembly")
cand <- bind_rows(L6 |> filter(method == "M1b_Level4_6"), LB) |> filter(measure %in% c("cases", "deaths", "yld", "yll"), !is.na(value))
tri  <- cand |> group_by(gid, keph, measure) |> slice_max(value, n = 1, with_ties = FALSE) |> ungroup() |>
  mutate(tri_source = method, method = "Triangulated")
tri_d <- tri |> filter(measure %in% c("yld", "yll")) |> group_by(gid, keph) |>
  summarise(value = sum(value), lo = sum(lo), hi = sum(hi), .groups = "drop") |>
  mutate(measure = "daly", method = "Triangulated", tri_source = "YLD + YLL of the selected sources")
L <- bind_rows(L6 |> mutate(interval = "95% CI, exact Poisson"),
               LB |> mutate(interval = "95% credible interval (posterior)"),
               bind_rows(tri, tri_d) |> mutate(interval = "interval of the selected source")) |>
  left_join(groups, by = "gid") |>
  mutate(keph = factor(keph, levels = KEPH_ALL), method = factor(method, levels = names(M_LAB))) |>
  arrange(match(gid, groups$gid), keph, method)
write_csv(L |> mutate(method = M_LAB[as.character(method)], measure = MEAS[measure]) |>
            dplyr::select(kind, procedure, condition = cond_label, icd, group, keph, method, measure, value, lo, hi, interval, tri_source),
          file.path(OUT, "Orthopaedic_KEPH_long.csv"))

# ---- 5. workbook -------------------------------------------------------------------------
log_step("5/6 Workbook")
HS <- createStyle(textDecoration = "bold", fgFill = "#1F4E78", fontColour = "#FFFFFF", wrapText = TRUE, valign = "center")
add_sheet <- function(wb, name, df, widths = 14, freeze = 2) {
  addWorksheet(wb, name); df <- as.data.frame(df)
  writeDataTable(wb, name, df, tableStyle = "TableStyleMedium2", headerStyle = HS)
  setColWidths(wb, name, seq_along(df), c(widths, rep(tail(widths, 1), max(0, ncol(df) - length(widths))))[seq_len(ncol(df))])
  freezePane(wb, name, firstRow = TRUE, firstActiveCol = freeze + 1)
  num <- which(vapply(df, is.numeric, logical(1)))
  if (length(num)) addStyle(wb, name, createStyle(numFmt = "#,##0"), rows = 2:(nrow(df) + 1), cols = num, gridExpand = TRUE, stack = TRUE)
}
wide <- function(ms, knd = "Procedure") {
  d <- L |> filter(measure == ms, kind == knd) |> mutate(method = M_LAB[as.character(method)])
  w <- d |> dplyr::select(gid, group, procedure, cond_label, icd, keph, method, value, lo, hi) |>
    pivot_wider(names_from = method, values_from = c(value, lo, hi), names_glue = "{method}__{.value}")
  cols <- unlist(lapply(M_LAB, function(m) paste0(m, c("__value", "__lo", "__hi"))))
  w <- w[, c("gid", "group", "procedure", "cond_label", "icd", "keph", intersect(cols, names(w)))]
  names(w) <- sub("__value$", "", sub("__lo$", " - lower 95%", sub("__hi$", " - upper 95%", names(w))))
  w <- w |> mutate(gid = factor(gid, levels = groups$gid)) |> arrange(gid, keph)
  if (ms %in% c("cases", "deaths")) {
    o <- obs |> transmute(gid = factor(gid, levels = groups$gid), keph = factor(keph, levels = KEPH_ALL),
                          `Observed tracker records 2022-2025` = if (ms == "cases") obs_cases else obs_deaths)
    w <- w |> left_join(o, by = c("gid", "keph")) |> relocate(`Observed tracker records 2022-2025`, .after = keph)
  }
  w <- w |> mutate(keph = as.character(keph), gid = as.character(gid))
  if (knd == "Procedure") w |> dplyr::select(-gid, -procedure, -cond_label, -icd) |> rename(Procedure = group, `KEPH level` = keph)
  else w |> dplyr::select(-gid, -group) |> rename(Procedure = procedure, Condition = cond_label, `ICD-11` = icd, `KEPH level` = keph)
}
share <- function(ms, knd = "Procedure") {
  x <- L |> filter(measure == ms, kind == knd, keph %in% c(KEPH, "Unknown", "All levels"), method != "Triangulated") |>
    group_by(gid, method) |> mutate(tot = value[keph == "All levels"], pct = if_else(tot > 0, 100 * value / tot, NA_real_)) |> ungroup() |>
    filter(keph != "All levels") |> mutate(method = M_LAB[as.character(method)]) |>
    dplyr::select(gid, group, procedure, cond_label, icd, keph, method, pct) |> pivot_wider(names_from = method, values_from = pct) |>
    mutate(across(where(is.numeric), ~ round(.x, 1)), gid = factor(gid, levels = groups$gid)) |> arrange(gid, keph)
  if (knd == "Procedure") x |> dplyr::select(-gid, -procedure, -cond_label, -icd) |> rename(Procedure = group, `KEPH level` = keph)
  else x |> dplyr::select(-gid, -group) |> rename(Procedure = procedure, Condition = cond_label, `ICD-11` = icd, `KEPH level` = keph)
}
rec <- bind_rows(
  raw |> pivot_wider(names_from = mode, values_from = n, values_fill = 0) |> left_join(groups, by = "gid") |>
    transmute(Procedure = group, Check = "Tracker records 2022-2025 matching the codes (independent count)",
              Cases = Morbidity, Deaths = Mortality),
  obs |> filter(keph == "All levels") |> left_join(groups, by = "gid") |>
    transmute(Procedure = group, Check = "Unadjusted x 4 years from the KEPH table (must equal the line above)",
              Cases = obs_cases, Deaths = obs_deaths),
  L |> filter(method != "Unadjusted", method != "Triangulated", method != "Bayesian", measure %in% c("cases", "deaths"), keph != "All levels") |>
    group_by(group, method, measure) |> summarise(v = sum(value), .groups = "drop") |>
    left_join(L |> filter(keph == "All levels", measure %in% c("cases", "deaths")) |> dplyr::select(group, method, measure, tot = value),
              by = c("group", "method", "measure")) |>
    group_by(group) |> summarise(maxdiff = max(abs(v - tot)), .groups = "drop") |>
    transmute(Procedure = group, Check = "Largest gap between the sum of the KEPH rows and the All-levels row, Methods 1-6", Cases = maxdiff, Deaths = NA_real_),
  L |> filter(method == "Triangulated", measure %in% c("cases", "deaths"), keph != "All levels") |>
    group_by(group, measure) |> summarise(v = sum(value), .groups = "drop") |>
    pivot_wider(names_from = measure, values_from = v) |>
    transmute(Procedure = group, Check = "Sum of the Triangulated KEPH rows (each row takes its own higher source, so this exceeds the All-levels Triangulated row)", Cases = cases, Deaths = deaths),
  L |> filter(method == "Triangulated", measure %in% c("cases", "deaths"), keph == "All levels") |>
    dplyr::select(group, measure, value) |> pivot_wider(names_from = measure, values_from = value) |>
    transmute(Procedure = group, Check = "Triangulated All-levels row", Cases = cases, Deaths = deaths),
  if (nrow(LB)) L |> filter(method == "Bayesian", measure %in% c("cases", "deaths"), keph == "All levels") |>
    dplyr::select(gid, group, measure, value) |> pivot_wider(names_from = measure, values_from = value) |>
    transmute(Procedure = group, Check = "M7 as shown (All levels, median per year)", Cases = cases, Deaths = deaths)
)
if (nrow(std) && nrow(LB)) {
  s <- std |> dplyr::select(gid, measure, std_median) |> pivot_wider(names_from = measure, values_from = std_median) |>
    left_join(groups, by = "gid") |> transmute(Procedure = group, Check = "M7 headline from the main pipeline cache (median per year) - should match the line above within sampling noise", Cases = cases, Deaths = deaths)
  inside <- std |> left_join(L |> filter(method == "Bayesian", keph == "All levels", measure %in% c("cases", "deaths")) |>
                               dplyr::select(gid, measure, lo, hi), by = c("gid", "measure")) |>
    mutate(ok = as.numeric(std_median >= lo & std_median <= hi)) |> dplyr::select(gid, measure, ok) |>
    pivot_wider(names_from = measure, values_from = ok) |> left_join(groups, by = "gid") |>
    transmute(Procedure = group, Check = "Is the main-pipeline M7 headline inside the M7 95% interval shown? (1 = yes)", Cases = cases, Deaths = deaths)
  rec <- bind_rows(rec, s, inside)
}
rec <- rec |> mutate(Procedure = factor(Procedure, levels = groups$group)) |> arrange(Procedure) |> mutate(Procedure = as.character(Procedure)) |>
  rename(`Procedure / condition` = Procedure)
status <- bstat |> left_join(groups, by = "gid") |>
  transmute(`Procedure / condition` = group, `Tracker case records` = n_cases, `Tracker death records` = n_deaths,
            `M7 model - morbidity` = status_cases, `M7 model - mortality` = status_deaths,
            `Median cases/yr of each converged INLA fit` = fits_cases, `Median deaths/yr of each converged INLA fit` = fits_deaths)
procs <- sel |> transmute(Procedure = group, `Package intervention` = intervention, `Conditions (team entry)` = condition,
                          `ICD-11 codes used` = icd)
w4 <- function(x) unique(str_extract_all(str_to_lower(x), "[a-z]{4,}")[[1]])
codes_tab <- PKG_VALIDATION |> filter(no %in% sel$no) |>
  mutate(wording = map2_chr(condition_for_code, official_name, function(t, o)
    if (is.na(t)) "team text could not be paired with this code (different number of conditions and codes)" else
    if (length(intersect(w4(t), w4(o))) == 0) "team text and official name differ - confirm the code" else "")) |>
  transmute(Procedure = short(intervention), `ICD-11 code` = code, `Official ICD-11 name (what is counted)` = official_name,
            `Condition (team text)` = condition_for_code, `Wording check` = wording, Status = status, `Review / correction` = review) |>
  arrange(match(Procedure, sel$group))

notes <- tribble(~Topic, ~Explanation,
  "What this is", "Total summary of the three Orthopaedic procedures of the Specialized Surgeries tab (THR, TKR, Rotator cuff repair) from the KHIS M&M tracker (df_dfs), by KEPH level of the reporting facility, after applying Methods 1-7. 'All three combined' counts each tracker record once even where procedures share a condition (e.g. rheumatoid arthritis for THR and TKR).",
  "Definition: cases", "Tracker records in Morbidity mode (discharged alive) whose Final_Code starts with any ICD-11 code of the procedure's conditions (the team's codes with the verified corrections in package_code_overrides.csv). Cases = people with the condition seen at a reporting facility, not people who needed or received the surgery.",
  "Definition: deaths", "Tracker records in Mortality, Bid or Unknown mode (died in the facility). In-facility deaths only.",
  "Definition: KEPH level", "KEPH level of the facility that reported the record (facility master list joined on organisation unit code). 'Unknown' = the facility code is not in the master list. Methods 1, 2 and 7 use the county x KEPH weight, so they give no estimate for Unknown (shown blank/zero); Methods 3, 1b and 5 use county weights, so they still adjust those records.",
  "Definition: per year", "Annual average = 2022-2025 total divided by 4. 2022 was a partial year of tracker roll-out, so the average understates a full reporting year.",
  "Method: Unadjusted", "Raw tracker records.",
  "Method: M1 to M5", "Each record is divided by a reporting weight, stratum by stratum (county, year, sex, age, KEPH level) and rounded: M1 facility weight (county x KEPH level); M2 catchment-population weight (county x KEPH level); M3 bed-capacity weight (county); M1b Level 4-6 reporting weight (county); M5 MOH 718 reporting rate (county x year). Only M1 and M2 vary by KEPH level, so the KEPH pattern under M3, M1b and M5 mirrors the raw pattern.",
  "Method: M7 Bayesian", "The project's hierarchical model (INLA negative binomial, BYM2 county spatial effect, age band + sex + year, offset log population, PC priors, N(0,10^2) fixed effects), fitted separately for cases and deaths on the M1-adjusted county x year x sex x age band grid (zeros included); posterior median with 95% credible interval from 1,000 posterior samples. The model has no facility dimension, so to show it by KEPH level each cell's posterior is split across KEPH levels by the share of M1-adjusted tracker records at each level in that cell (no records in the cell: the county's mix; none in the county: the national mix of the procedure; no records of that outcome: the mix of its cases). The M7 total therefore equals the headline M7 and the KEPH split is data-driven; the credible interval reflects uncertainty in the total, not in the split. A single INLA fit of a large group is not exactly reproducible: three consecutive fits of the same THR data gave medians of 2,348, 2,103 and 2,348 cases a year. So the fit is repeated five times per procedure and the posterior samples of the plausible fits are pooled; a fit is rejected if its total is more than 3x the M1-adjusted observed count or more than 1.5x away from the median of the fits (one THR fit gave 8,131 cases a year against about 2,350 in the others). The median of every converged fit, including any rejected, is listed in 'M7 model status'. A version with a KEPH-level term inside the model was tried once and not used: its single fit gave 8,294 cases a year for THR against about 2,350 here; INLA intermittently converges to a similar bad solution even in the standard model, so the cause may be that instability, which was not investigated further. Where there are too few records (under 20 cases or 5 deaths) or INLA is unstable, a Poisson-Gamma model is used (see 'M7 model status').",
  "Triangulated", "For every row and measure, the higher of M1b and M7; DALYs are the YLD and YLL of the selected sources. Interval = that of the selected source. Each KEPH row takes its own higher source, so the KEPH rows add up to more than the All-levels Triangulated row (see Reconciliation); use the All-levels row as the total.",
  "YLD, YLL, DALY", "YLD = cases x disability weight (GBD health state of the procedure's main condition, 1 year); YLL = deaths x remaining life expectancy at the age, sex, county and year; DALY = YLD + YLL.",
  "95% intervals", "Methods 1-6: exact Poisson interval on the 4-year count, scaled to the annual figure and carried to YLD/YLL/DALY. M7: 2.5th-97.5th posterior percentiles. These intervals reflect counting variation only, not the uncertainty in the reporting weights.",
  "Reconciliation", "See the Reconciliation sheet: independent record counts equal Unadjusted x 4; KEPH rows sum to the All-levels row for Methods 1-6; the M7 total is compared with the headline M7 of the main pipeline (they differ only by posterior sampling noise).",
  "Conditions", "Every ICD-11 code (condition) the team entered for a procedure is also run on its own, with the same methods and KEPH split, in the 'Conditions - ...' sheets. A condition's records are those whose Final_Code starts with its code. Conditions overlap: a record that matches several codes of a procedure counts under each, so do not add conditions within a procedure; use the procedure rows for totals. Condition M7 uses 3 pooled INLA fits instead of 5; conditions with under 20 case records (or 5 deaths) use the Poisson-Gamma model (see 'M7 model status').",
  "Caveats", "Tracker = inpatient attendance at reporting facilities; day-case and outpatient care is under-recorded (especially TKR and rotator cuff). Counts are by county of the reporting facility. Mapped conditions are broad (e.g. all hip osteoarthritis), so cases overstate the surgical population. See the ICD notes in the package validation sheet.")

# charts ---------------------------------------------------------------------------------------------
PAL <- c("#2a78d6", "#eb6834", "#1baf7a", "#eda100", "#e87ba4", "#008300", "#6250d6")   # validated slots 1-7
names(PAL) <- M_LAB[1:6] |> c(M_LAB["Bayesian"]) |> unname()
SHP <- c(16, 17, 15, 18, 3, 4, 8); names(SHP) <- names(PAL)
theme_o <- theme_minimal(base_size = 12) +
  theme(plot.title = element_text(face = "bold"), panel.grid.minor = element_blank(),
        panel.grid.major.x = element_blank(), legend.position = "bottom", strip.text = element_text(face = "bold"))
pgroups <- groups$group[groups$kind == "Procedure"]
chart_ms <- function(ms, ttl) {
  pg <- groups$gid[groups$kind == "Procedure"]
  keep <- intersect(pg, obs |> filter(keph == "All levels", if (ms == "deaths") obs_deaths > 0 else obs_cases > 0) |> pull(gid))
  dropped <- groups$group[groups$gid %in% setdiff(pg, keep)]
  d <- L |> filter(gid %in% keep, measure == ms, keph %in% KEPH, method %in% names(M_LAB)[1:6] | method == "Bayesian") |>
    mutate(m = factor(M_LAB[as.character(method)], levels = names(PAL)), group = factor(group, levels = pgroups))
  ggplot(d, aes(keph, value, colour = m, shape = m)) +
    geom_errorbar(data = ~ filter(.x, value > 0), aes(ymin = lo, ymax = hi), width = 0, linewidth = 0.5, position = position_dodge(0.8)) +
    geom_point(size = 2.4, position = position_dodge(0.8)) +
    facet_wrap(~ group, scales = "free_y", ncol = 2) +
    scale_colour_manual(values = PAL, name = NULL) + scale_shape_manual(values = SHP, name = NULL) +
    scale_x_discrete(limits = KEPH) +
    scale_y_continuous(labels = comma, expand = expansion(mult = c(0.02, 0.08))) +
    guides(colour = guide_legend(nrow = 2), shape = guide_legend(nrow = 2)) +
    labs(title = ttl, subtitle = "Annual average 2022-2025 by KEPH level of the reporting facility; bars = 95% interval (not drawn where the estimate is 0)",
         caption = if (length(dropped)) paste0("Not shown: ", paste(dropped, collapse = ", "), " (no ", if (ms == "deaths") "deaths" else "cases", " recorded in the tracker)") else NULL,
         x = NULL, y = NULL) + theme_o
}
ggsave(file.path(OUT, "charts", "cases_by_keph.png"), chart_ms("cases", "Orthopaedic procedures: cases per year by KEPH level, Methods 1-7"),
       width = 12, height = 8.5, dpi = 150, bg = "white")
ggsave(file.path(OUT, "charts", "deaths_by_keph.png"), chart_ms("deaths", "Orthopaedic procedures: in-facility deaths per year by KEPH level, Methods 1-7"),
       width = 12, height = 8.5, dpi = 150, bg = "white")
sh <- L |> filter(kind == "Procedure", measure == "cases", method == "Unadjusted", keph %in% KEPH) |>
  group_by(group) |> mutate(p = value / sum(value)) |> ungroup() |> mutate(group = factor(group, levels = rev(pgroups)))
ggsave(file.path(OUT, "charts", "share_by_keph.png"),
       ggplot(sh, aes(p, group, fill = keph)) + geom_col(width = 0.7, colour = "#fcfcfb", linewidth = 0.6) +
         geom_text(aes(label = ifelse(p >= 0.06, percent(p, 1), ""), colour = keph), position = position_stack(vjust = 0.5), size = 3.6,
                   show.legend = FALSE) +
         scale_colour_manual(values = c("Level 2" = "#0b0b0b", "Level 3" = "#0b0b0b", "Level 4" = "#0b0b0b", "Level 5" = "#0b0b0b", "Level 6" = "#ffffff")) +
         scale_fill_manual(values = c("#cfe1f5", "#9ec5ec", "#5e9fdf", "#2a78d6", "#144a8c"), name = "KEPH level") +
         scale_x_continuous(labels = percent, expand = expansion(mult = c(0, 0.04))) +
         labs(title = "Where people with these conditions are recorded", subtitle = "Share of tracker records by KEPH level of the reporting facility (Unadjusted, Level 2-6)", x = NULL, y = NULL) +
         theme_o + theme(panel.grid.major.y = element_blank()), width = 11, height = 4.2, dpi = 150, bg = "white")

# condition-level charts ------------------------------------------------------------------------------
conds <- groups |> filter(kind == "Condition")
nobs <- obs |> filter(keph == "All levels") |> transmute(gid, n = obs_cases)
clab <- conds |> left_join(nobs, by = "gid") |> mutate(lab = paste0(cond_label, "  (n=", comma(n), ")"))
hc <- max(5, 1.6 + 0.36 * nrow(conds))
shc <- L |> filter(kind == "Condition", measure == "cases", method == "Unadjusted", keph %in% KEPH) |>
  group_by(gid) |> mutate(tot = sum(value), p = if_else(tot > 0, value / tot, 0)) |> ungroup() |> filter(tot > 0) |>
  mutate(lab = factor(gid, levels = rev(clab$gid)), procedure = factor(procedure, levels = pgroups))
lab_map <- setNames(clab$lab, clab$gid)       # axis keyed by group id: the same condition can sit under two procedures
ggsave(file.path(OUT, "charts", "share_conditions_by_keph.png"),
       ggplot(shc, aes(p, lab, fill = keph)) + scale_y_discrete(labels = function(x) lab_map[x]) + geom_col(width = 0.7, colour = "#fcfcfb", linewidth = 0.5) +
         geom_text(aes(label = ifelse(p >= 0.08, percent(p, 1), ""), colour = keph), position = position_stack(vjust = 0.5), size = 3.2, show.legend = FALSE) +
         scale_colour_manual(values = c("Level 2" = "#0b0b0b", "Level 3" = "#0b0b0b", "Level 4" = "#0b0b0b", "Level 5" = "#0b0b0b", "Level 6" = "#ffffff")) +
         scale_fill_manual(values = c("#cfe1f5", "#9ec5ec", "#5e9fdf", "#2a78d6", "#144a8c"), name = "KEPH level") +
         scale_x_continuous(labels = percent, expand = expansion(mult = c(0, 0.04))) +
         facet_grid(procedure ~ ., scales = "free_y", space = "free_y") +
         labs(title = "Where each condition is recorded", subtitle = "Share of tracker records by KEPH level (Unadjusted, Level 2-6); n = records 2022-2025",
              x = NULL, y = NULL) + theme_o + theme(panel.grid.major.y = element_blank(), strip.text.y = element_text(angle = 0, hjust = 0)),
       width = 12.5, height = hc, dpi = 150, bg = "white")
dc <- L |> filter(kind == "Condition", measure == "cases", keph == "All levels", method %in% c(names(M_LAB)[1:6], "Bayesian"), value > 0) |>
  mutate(m = factor(M_LAB[as.character(method)], levels = names(PAL)), lab = factor(gid, levels = rev(clab$gid)), procedure = factor(procedure, levels = pgroups))
ggsave(file.path(OUT, "charts", "cases_by_condition.png"),
       ggplot(dc, aes(value, lab, colour = m, shape = m)) + scale_y_discrete(labels = function(x) lab_map[x]) +
         geom_errorbar(data = ~ filter(.x, lo > 0), aes(xmin = lo, xmax = hi), width = 0, orientation = "y", linewidth = 0.5, position = position_dodge(0.75)) +
         geom_point(size = 2.2, position = position_dodge(0.75)) +
         facet_grid(procedure ~ ., scales = "free_y", space = "free_y") +
         scale_colour_manual(values = PAL, name = NULL) + scale_shape_manual(values = SHP, name = NULL) +
         scale_x_log10(labels = comma) + guides(colour = guide_legend(nrow = 2), shape = guide_legend(nrow = 2)) +
         labs(title = "Cases per year by condition, Methods 1-7", subtitle = "All KEPH levels, annual average 2022-2025, log scale; bars = 95% interval (zero estimates not shown)",
              caption = "Conditions overlap within a procedure (a record matching several codes counts under each): do not add them.", x = NULL, y = NULL) +
         theme_o + theme(panel.grid.major.y = element_blank(), panel.grid.major.x = element_line(colour = "#ececec"), strip.text.y = element_text(angle = 0, hjust = 0)),
       width = 12.5, height = hc + 0.9, dpi = 150, bg = "white")
DIMS <- list(cases_by_keph = c(12, 8.5), deaths_by_keph = c(12, 8.5), share_by_keph = c(11, 4.2),
             share_conditions_by_keph = c(12.5, hc), cases_by_condition = c(12.5, hc + 0.9))

wb <- createWorkbook()
addWorksheet(wb, "Notes"); writeData(wb, "Notes", "Orthopaedic procedures by KEPH level - Methods 1-7 (KHIS M&M tracker, 2022-2025)", startRow = 1)
addStyle(wb, "Notes", createStyle(textDecoration = "bold", fontSize = 13), rows = 1, cols = 1)
writeData(wb, "Notes", notes, startRow = 3, headerStyle = HS); setColWidths(wb, "Notes", 1:2, c(26, 150))
addStyle(wb, "Notes", createStyle(wrapText = TRUE, valign = "top"), rows = 4:(nrow(notes) + 3), cols = 1:2, gridExpand = TRUE)
add_sheet(wb, "Procedures and codes", procs, c(30, 60, 70, 50), 1)
for (ms in c("cases", "deaths", "daly")) add_sheet(wb, c(cases = "Cases by KEPH", deaths = "Deaths by KEPH", daly = "DALYs by KEPH")[[ms]], wide(ms), c(30, 12, 14), 2)
add_sheet(wb, "YLD and YLL by KEPH", bind_rows(wide("yld") |> mutate(Measure = "YLD per year", .before = 1),
                                              wide("yll") |> mutate(Measure = "YLL per year", .before = 1)), c(12, 30, 12, 14), 3)
add_sheet(wb, "Share of cases by KEPH", share("cases"), 14, 2)
for (ms in c("cases", "deaths", "daly"))
  add_sheet(wb, c(cases = "Conditions - Cases", deaths = "Conditions - Deaths", daly = "Conditions - DALYs")[[ms]], wide(ms, "Condition"), c(30, 44, 12, 12, 14), 4)
add_sheet(wb, "Conditions - Share of cases", share("cases", "Condition"), c(30, 44, 12, 12, 14), 4)
add_sheet(wb, "ICD-11 codes used", codes_tab, c(30, 12, 48, 44, 62, 24, 90), 2)
add_sheet(wb, "Share of deaths by KEPH", share("deaths"), 14, 2)
add_sheet(wb, "M7 model status", status, c(30, 16, 16, 70, 60, 34, 34), 1)
add_sheet(wb, "Reconciliation", rec, c(60, 80, 16, 16), 1)
addWorksheet(wb, "Charts"); r <- 1
for (nm in names(DIMS)) {
  w_ <- DIMS[[nm]][1]; h_ <- DIMS[[nm]][2]
  insertImage(wb, "Charts", file.path(OUT, "charts", paste0(nm, ".png")), startRow = r, startCol = 1, width = w_ * 0.8, height = h_ * 0.8, units = "in")
  r <- r + ceiling(h_ * 0.8 * 5) + 3
}
worksheetOrder(wb) <- c(1, length(names(wb)), seq_len(length(names(wb)) - 2) + 1)
f_out <- file.path(OUT, paste0("Orthopaedic_KEPH_Summary_", format(Sys.Date(), "%Y%m%d"), ".xlsx"))
saveWorkbook(wb, f_out, overwrite = TRUE)
log_step("6/6 Done: ", f_out)

# console view -----------------------------------------------------------------------------------------
fmt <- function(v, lo, hi) sprintf("%s (%s-%s)", comma(round(v)), comma(round(lo)), comma(round(hi)))
print(L |> filter(measure == "cases", keph %in% c("Level 4", "All levels"), group == "All three combined (deduplicated)") |>
        mutate(method = M_LAB[as.character(method)], s = fmt(value, lo, hi)) |> dplyr::select(keph, method, s), n = 40)
