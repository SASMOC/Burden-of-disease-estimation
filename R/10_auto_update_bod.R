# =============================================================================
# 10_auto_update_bod.R — Self-updating burden-of-disease engine, ALL conditions
# =============================================================================
# One call, update_bod(new_data), re-estimates every condition in Kenya with
# SEVEN methods and ALL burden metrics:
#   Methods : Unadjusted, M1_Facility, M2_Catchment, M3_BedCapacity,
#             M1b_Level4_6, M5_MOH718   (same definitions as the disease scripts)
#             + Bayesian (INLA BYM2, nbinomial, M1-adjusted counts, offset log pop)
#   Metrics : cases, deaths, YLL, YLD, DALYs, prevalence / mortality / DALY
#             rate per 100,000   (annual averages over the estimation window)
# Condition = first LEVEL_CHARS characters of Final_Code (default 4, e.g. "5a11").
#
# Each call: (1) appends new records to Cache/bod_store.rds (de-duplicated on
# Event id), (2) re-derives the window from the data (latest N complete years),
# (3) recomputes the six classical methods for every condition, (4) refits the
# Bayesian model ONLY for conditions whose inputs changed, (5) writes
# Outputs/bod_estimates_latest.csv (long) + bod_estimates_wide.csv and appends
# to Cache/bod_estimates_history.rds with change vs the previous run.
#
# YLD = cases x disability weight (config/disability_weights.csv, prefix match).
# Conditions without a weight get YLD/DALY = NA (never a guessed value) unless
# default_dw is supplied. YLL = deaths x life expectancy of the county-sex-age-year
# stratum (CEMA life-expectancy table).
# =============================================================================

BOD_STORE   <- "Cache/bod_store.rds"
BOD_HISTORY <- "Cache/bod_estimates_history.rds"
BOD_BAYES   <- "Cache/bod_bayes_cache.rds"
BOD_BAYES_C <- "Cache/bod_bayes_county_cache.rds"   # county-level posterior summaries (same draws as the national fit)
BOD_COUNTY  <- "Cache/bod_county_estimates.rds"      # county x method x condition table (count metrics)
BOD_CY      <- "Cache/bod_county_year_classical.rds"  # county x year x method series (feeds the forecast)
BOD_REFSNAP <- "Cache/bod_reference_snapshot.rds"     # population by county-year, avg population, window
BOD_LATEST  <- "Outputs/bod_estimates_latest.csv"
BOD_WIDE    <- "Outputs/bod_estimates_wide.csv"
BOD_DW      <- "config/disability_weights.csv"
BOD_ADJ     <- "Cache/county_gadm41.adj"
BOD_SHP     <- "kenya_shape_files/gadm41_KEN_1.shp"
BOD_METHODS <- c("Unadjusted", "M1_Facility", "M2_Catchment", "M3_BedCapacity",
                 "M1b_Level4_6", "M5_MOH718", "Bayesian")

.ckey <- function(x) stringr::str_to_lower(stringr::str_replace_all(x, "[^A-Za-z]", ""))
.age_band <- function(a) dplyr::case_when(
  a %in% c("0 - 1", "1-4")            ~ "00-04", a %in% c("5-9", "10-14") ~ "05-14",
  a %in% c("15-19", "20-24", "25-29") ~ "15-29", a %in% c("30-34", "35-39", "40-44") ~ "30-44",
  a %in% c("45-49", "50-54", "55-59") ~ "45-59", !is.na(a) ~ "60+")

# --- 0. Standardise a cleaned tracker extract into the lean store schema ----
bod_standardise <- function(df, facilities_df) {
  if (!"Organisation unit code" %in% names(df)) return(df)      # already lean
  fac <- facilities_df |>
    dplyr::mutate(keph_level_name = dplyr::if_else(code == 13939, "Level 6", keph_level_name)) |>
    dplyr::select(code, county, keph_level_name)
  # Records with no reporting mode are classified from their own fields:
  # death certification fields -> Mortality; discharge-alive fields -> Morbidity;
  # both or neither -> left unclassified (excluded from estimates).
  col <- function(n) if (n %in% names(df)) !is.na(df[[n]]) else rep(FALSE, nrow(df))
  dead  <- col("M&MCCoD Manner of death") | col("M&MCCoD  Date and time of Death") |
    col("M&MCCoD_Birth/Death Notification Number") |
    col("M&MCCoD Report disease or condition directly leading to death on line a (Code)")
  alive <- col("M&MCCoD_Alive_Mode of discharge") | col("M&MCCoD_Alive_Date of Discharge")
  mode0 <- standardise_reporting_mode(df$`M&MCCoD  Reporting Mode`)
  miss  <- is.na(mode0)
  mode0[miss & dead & !alive] <- "Mortality"
  mode0[miss & alive & !dead] <- "Morbidity"
  message("[mode] missing reporting mode: ", sum(miss), " -> Mortality ", sum(miss & dead & !alive),
          ", Morbidity ", sum(miss & alive & !dead), ", unclassified ", sum(is.na(mode0)))
  df$.mode <- mode0
  df |>
    dplyr::filter(!is.na(Final_Code)) |>
    dplyr::transmute(Event, Final_Code = stringr::str_to_lower(Final_Code), Year, DateTime,
                     mode = .mode,
                     gender, age_group = fix_age_groups(`Age years categorical`),
                     org_code = as.character(`Organisation unit code`),
                     res_county = if ("M&MCCoD Usual Residence(County)" %in% names(df)) as.character(.data[["M&MCCoD Usual Residence(County)"]]) else NA_character_) |>
    dplyr::left_join(dplyr::mutate(fac, code = as.character(code)), by = c("org_code" = "code")) |>
    dplyr::mutate(county = fix_county_names(county)) |>
    dplyr::select(-org_code)
}

# --- 0b. Sex-specific conditions --------------------------------------------
# A record whose condition can occur in only one sex (config/sex_specific_conditions.csv:
# prostate, testis or male genital disease for men; ovary, cervix, uterus, female genital
# disease, pregnancy and childbirth for women) is given that sex when it is recorded as the
# other sex, as intersex or as unknown, so that no sex-specific condition is counted in the
# other sex. The diagnosis is kept and the sex field is treated as the error.
# Each correction is added to the log in Outputs/sex_corrections.csv.
BOD_SEX_RULES <- "config/sex_specific_conditions.csv"
# the only possible sex for each ICD-11 code ("female", "male"), NA where either sex is possible
bod_sex_need <- function(code) {
  code <- stringr::str_to_lower(code); need <- rep(NA_character_, length(code))
  if (!file.exists(BOD_SEX_RULES)) return(need)
  ru <- utils::read.csv(BOD_SEX_RULES, colClasses = "character")
  ru <- ru[order(-nchar(ru$prefix)), ]                                  # most specific prefix first
  for (i in seq_len(nrow(ru))) need[is.na(need) & startsWith(code, stringr::str_to_lower(ru$prefix[i]))] <- ru$sex[i]
  need
}
bod_fix_sex <- function(store, log_file = "Outputs/sex_corrections.csv") {
  if (is.null(store) || !nrow(store) || !file.exists(BOD_SEX_RULES)) return(store)
  code <- stringr::str_to_lower(store$Final_Code); need <- bod_sex_need(code)
  g <- store$gender
  fix <- !is.na(need) & (is.na(g) | g != need)
  if (!any(fix)) return(store)
  dir.create(dirname(log_file), showWarnings = FALSE)
  lg <- data.table::data.table(condition = substr(code[fix], 1, 4), recorded = data.table::fcoalesce(g[fix], "missing"), corrected_to = need[fix],
                               mode = if ("mode" %in% names(store)) store$mode[fix] else NA_character_)[, .(records = .N), by = .(condition, recorded, corrected_to, mode)]
  if (file.exists(log_file)) lg <- data.table::rbindlist(list(data.table::fread(log_file, colClasses = list(character = c("condition", "recorded", "corrected_to", "mode"))), lg), use.names = TRUE, fill = TRUE)[
    , .(records = sum(records)), by = .(condition, recorded, corrected_to, mode)]
  data.table::fwrite(lg[order(-records)], log_file)
  message("[sex] ", sum(fix), " records of sex-specific conditions given the only possible sex (", BOD_SEX_RULES, "); log: ", log_file)
  store$gender[fix] <- need[fix]
  store
}

# --- 1. Ingest: append + de-duplicate --------------------------------------
bod_ingest <- function(new_data, facilities_df) {
  store <- if (file.exists(BOD_STORE)) readRDS(BOD_STORE) else NULL
  if (!is.null(store)) { fixed <- bod_fix_sex(store); if (!identical(fixed$gender, store$gender)) { store <- fixed; saveRDS(store, BOD_STORE) } }
  if (!is.null(new_data)) {
    new <- bod_fix_sex(bod_standardise(new_data, facilities_df), log_file = "Outputs/sex_corrections_new_extract.csv")
    n0 <- if (is.null(store)) 0L else nrow(store)
    store <- dplyr::bind_rows(new, store)   # new first, so a re-sent (corrected) Event replaces the old row
    store <- if ("Event" %in% names(store)) dplyr::distinct(store, Event, .keep_all = TRUE) else dplyr::distinct(store)
    message("[ingest] +", nrow(store) - n0, " new records (store now ", nrow(store), ")")
    saveRDS(store, BOD_STORE)
  }
  if (is.null(store)) stop("No data yet: pass new_data on the first call.")
  store
}

# --- 2. Estimation window from the data ------------------------------------
bod_window <- function(store, n_years = 4, include_partial = FALSE) {
  yrs <- store |> dplyr::filter(!is.na(DateTime)) |> dplyr::group_by(Year) |>
    dplyr::summarise(months = dplyr::n_distinct(format(DateTime, "%m")), .groups = "drop") |>
    dplyr::arrange(Year)
  last <- max(yrs$Year); keep <- yrs$Year
  if (!include_partial && yrs$months[yrs$Year == last] < 12) {
    message("[window] ", last, " has only ", yrs$months[yrs$Year == last],
            " months -> excluded (include_partial = TRUE to keep)")
    keep <- setdiff(keep, last)
  }
  utils::tail(sort(keep), n_years)
}

# --- 3. Reference inputs (weights, population, life expectancy, DW) ---------
bod_reference <- function(years, default_dw = NA_real_) {
  ref <- NULL                         # the population table is a web download: retry on network errors
  for (try_i in 1:6) {
    ref <- tryCatch(load_reference_data(), error = function(e) { message("[reference] load failed (", conditionMessage(e), "), retry ", try_i, "/6"); NULL })
    if (!is.null(ref)) break
    Sys.sleep(30 * try_i)
  }
  if (is.null(ref)) stop("Reference data could not be loaded after 6 attempts (check network).")
  carry <- function(d, ycol) {            # years beyond the table reuse the latest year
    have <- sort(unique(d[[ycol]]))
    for (y in setdiff(years, have)) {
      src <- max(have[have < y], min(have)); message("[reference] ", ycol, ": ", y, " -> using ", src)
      d <- dplyr::bind_rows(d, dplyr::filter(d, .data[[ycol]] == src) |> dplyr::mutate(!!ycol := y))
    }
    d
  }
  popraw <- ref$population |>
    dplyr::mutate(county = fix_county_names(county),
                  # Excel turned 1-4, 5-9, 10-14 into dates in the source table
                  age_group = fix_age_groups(dplyr::recode(age_group, "4-Jan" = "1-4", "9-May" = "5-9", "14-Oct" = "10-14")))
  le <- popraw |> dplyr::group_by(county, Year = year_le, gender = sex, age_group) |>
    dplyr::summarise(le = stats::weighted.mean(life_expectancy, population, na.rm = TRUE), .groups = "drop") |>
    carry("Year")
  le_nat <- le |> dplyr::group_by(Year, gender, age_group) |>
    dplyr::summarise(le_nat = mean(le, na.rm = TRUE), .groups = "drop")
  popcell <- popraw |>
    dplyr::mutate(age_band = .age_band(age_group), ck = .ckey(county)) |>
    dplyr::filter(!is.na(age_band)) |>
    dplyr::group_by(ck, Year = year_le, age_band) |>
    dplyr::summarise(le = stats::weighted.mean(life_expectancy, population, na.rm = TRUE),
                     population = sum(population, na.rm = TRUE), .groups = "drop") |>
    carry("Year")
  natpop <- popcell |> dplyr::group_by(Year) |> dplyr::summarise(p = sum(population))
  popck <- popcell |> dplyr::group_by(ck, Year) |> dplyr::summarise(population = sum(population), .groups = "drop")
  avg_ck <- popck |> dplyr::filter(Year %in% years) |> dplyr::group_by(ck) |> dplyr::summarise(p = mean(population))
  avg_pop_ck <- stats::setNames(avg_ck$p, avg_ck$ck)
  # moh 718: carry the last reported year forward
  moh <- ref$moh_718_rate |> dplyr::select(year, county, rate1)
  for (y in setdiff(years, unique(moh$year))) {
    src <- max(moh$year[moh$year < y], min(moh$year))
    message("[reference] MOH 718 rate: ", y, " -> using ", src)
    moh <- dplyr::bind_rows(moh, dplyr::filter(moh, year == src) |> dplyr::mutate(year = y))
  }
  w <- ref$weightings
  dw <- readr::read_csv(BOD_DW, show_col_types = FALSE) |>
    dplyr::mutate(code_prefix = stringr::str_to_lower(code_prefix))
  list(le = le, le_nat = le_nat, popcell = popcell, avg_pop = mean(natpop$p[natpop$Year %in% years]),
       popck = popck, avg_pop_ck = avg_pop_ck,
       moh = moh, dw = dw, default_dw = default_dw,
       w_fac = w[, c("county", "Keph level", "weights_by_facility")],
       w_cat = w[!is.na(weight_by_catchment_pop), c("county", "Keph level", "weight_by_catchment_pop")],
       w_bed = w[!is.na(weght_by_bedcapacity), c("county", "weght_by_bedcapacity")],
       w_l46 = w[!is.na(`weights by_level_4_6`), c("county", "weights by_level_4_6")])
}

bod_dw_for <- function(conds, r) {
  vapply(conds, function(cd) {
    hit <- r$dw$dw[startsWith(cd, r$dw$code_prefix)]       # prefix no longer than the condition
    if (length(hit)) hit[which.max(nchar(r$dw$code_prefix[startsWith(cd, r$dw$code_prefix)]))] else r$default_dw
  }, numeric(1))
}

# --- 4. Six classical methods, every condition at once ----------------------
bod_classical <- function(rec, r, years) {
  data.table::setDT(rec)
  a <- rec[, .(cases = .N), by = .(cond, county, Year, gender, keph_level_name, age_group, mode)]
  a <- merge(a, data.table::as.data.table(r$le), by.x = c("county", "Year", "gender", "age_group"),
             by.y = c("county", "Year", "gender", "age_group"), all.x = TRUE)
  a <- merge(a, data.table::as.data.table(r$le_nat), by = c("Year", "gender", "age_group"), all.x = TRUE)
  a[, le := data.table::fcoalesce(le, le_nat)]
  mk <- function(method, w) {
    out <- copy(a); out[, w := w]; out[, method := method]; out
  }
  kl <- match(paste(a$county, a$keph_level_name),
              paste(r$w_fac$county, r$w_fac$`Keph level`))
  kc <- match(paste(a$county, a$keph_level_name), paste(r$w_cat$county, r$w_cat$`Keph level`))
  w_fac <- r$w_fac$weights_by_facility[kl]
  w_cat <- r$w_cat$weight_by_catchment_pop[kc]
  w_bed <- r$w_bed$weght_by_bedcapacity[match(a$county, r$w_bed$county)]
  w_l46 <- r$w_l46$`weights by_level_4_6`[match(a$county, r$w_l46$county)]
  w_718 <- r$moh$rate1[match(paste(a$Year, a$county), paste(r$moh$year, r$moh$county))] / 100
  all <- data.table::rbindlist(list(
    mk("Unadjusted", 1), mk("M1_Facility", w_fac), mk("M2_Catchment", w_cat),
    mk("M3_BedCapacity", w_bed), mk("M1b_Level4_6", w_l46), mk("M5_MOH718", w_718)))
  all[, v := round(cases / bod_w(w))]
  all[, yll := data.table::fifelse(mode == "Mortality", v * data.table::fcoalesce(le, 0), 0)]
  # county x year series (feeds the county tables and the forecast), then annual averages
  cy <- all[mode %in% c("Morbidity", "Mortality"), .(cases = sum(v[mode == "Morbidity"]), deaths = sum(v[mode == "Mortality"]),
                 yll = sum(yll)), by = .(cond, county, Year, method)]
  cty <- cy[, .(cases = sum(cases) / length(years), deaths = sum(deaths) / length(years),
                yll = sum(yll) / length(years)), by = .(cond, county, method)]
  nat <- cty[, .(cases = sum(cases), deaths = sum(deaths), yll = sum(yll)), by = .(cond, method)]
  list(national = tibble::as_tibble(nat), county = tibble::as_tibble(cty), cy = tibble::as_tibble(cy))
}

# --- 5. Bayesian model for one condition (cases + deaths -> all metrics) ----
# Cases and deaths are adjusted BEFORE the Bayesian fit: in each county where triangulation
# changed a figure (Cache/bayes_targets.rds, written by the dashboard), the yearly records are
# rescaled to it, keeping their year and age mix (national mix where the county has none).
bod_adjust_counts <- function(d, tg, col, n_years) {
  tg <- tg[!is.na(tg[[col]]), ]
  if (is.null(tg) || !nrow(tg)) return(d)
  mix <- stats::ave(d$y, d$Year, d$age_band, FUN = sum)
  if (!sum(mix)) mix <- d$population
  for (i in seq_len(nrow(tg))) {
    r <- which(d$ck == tg$ck[i]); if (!length(r)) next
    w <- if (sum(d$y[r]) > 0) d$y[r] else mix[r]
    x <- w / sum(w) * tg[[col]][i] * n_years
    y <- floor(x); left <- round(sum(x)) - sum(y)          # whole numbers that keep the county total
    if (left > 0) { j <- order(x - y, decreasing = TRUE)[seq_len(left)]; y[j] <- y[j] + 1 }
    d$y[r] <- y
  }
  d
}
bod_dat <- function(cd, inp, side) {
  rec <- inp$morb_or_mort[[side]]
  rec <- rec[startsWith(rec$Final_Code, cd), ]
  d <- inp$grid |>
    dplyr::left_join(rec |> dplyr::group_by(ck, Year, age_band) |>
                       dplyr::summarise(y = round(sum(w_case)), .groups = "drop"), by = c("ck", "Year", "age_band")) |>
    dplyr::mutate(y = tidyr::replace_na(y, 0), year_factor = factor(Year), log_pop = log(population))
  d <- bod_adjust_counts(d, inp$target[inp$target$cond == cd, ], if (side == "morb") "cases" else "deaths", length(inp$years))
  d
}
bod_fingerprint <- function(cd, inp, r, dw) {
  rlang::hash(list(bod_dat(cd, inp, "morb")[, c("ck", "Year", "age_band", "y")],
                   bod_dat(cd, inp, "mort")[, c("ck", "Year", "age_band", "y")], dw, r$avg_pop, inp$years))
}
bod_bayes_one <- function(cd, inp, r, dw, n_samp = 500, min_deaths = 30) {
  years <- inp$years
  fit_side <- function(side) {
    dat <- bod_dat(cd, inp, side)
    if (side == "mort" && sum(dat$y) < min_deaths) return(NULL)      # too sparse to model deaths
    fml <- y ~ age_band + year_factor +
      f(idx, model = "bym2", graph = BOD_ADJ, scale.model = TRUE,
        hyper = list(prec = list(prior = "pc.prec", param = c(0.76, 0.01)),
                     phi  = list(prior = "pc",      param = c(0.5, 0.5))))
    fit <- tryCatch(INLA::inla(fml, family = "nbinomial", data = dat, offset = log_pop,
                               control.fixed = list(mean = 0, prec = 1, mean.intercept = 0, prec.intercept = 1e-4),
                               control.predictor = list(compute = TRUE, link = 1),
                               control.compute = list(config = TRUE), num.threads = "1:1", verbose = FALSE),
                    error = function(e) NULL)
    if (is.null(fit)) return(NULL)
    smp <- INLA::inla.posterior.sample(n_samp, fit, selection = list(Predictor = 0), num.threads = "1:1")
    mat <- vapply(smp, function(s) exp(s$latent[, 1]), numeric(nrow(dat)))
    tot <- colSums(mat) / length(years)
    # reject diverged fits: non-finite or implausibly far above the observed adjusted count
    if (!all(is.finite(tot)) || stats::quantile(tot, 0.975) > 50 * max(sum(dat$y) / length(years), 1)) {
      message("[bayes] ", cd, " ", side, ": diverged fit rejected"); return(NULL) }
    fit_ratio <- stats::median(colSums(mat)) / max(sum(dat$y), 1)   # the fit must reproduce the counts it was given
    if (fit_ratio < 0.8 || fit_ratio > 1.25) {
      message("[bayes] ", cd, " ", side, ": fitted/observed ", round(fit_ratio, 2), ", rejected"); return(NULL) }
    list(dat = dat, mat = mat)
  }
  cs <- fit_side("morb"); ds <- fit_side("mort")
  if (is.null(cs)) return(NULL)
  N <- length(years)
  cases <- colSums(cs$mat) / N
  deaths <- if (is.null(ds)) rep(NA_real_, n_samp) else colSums(ds$mat) / N
  yll <- if (is.null(ds)) rep(NA_real_, n_samp) else colSums(ds$mat * ds$dat$le) / N
  yld <- if (is.na(dw)) rep(NA_real_, n_samp) else cases * dw
  S <- list(cases = cases, deaths = deaths, yll = yll, yld = yld, dalys = yld + yll,
            prevalence_per_100k = cases / r$avg_pop * 1e5, mortality_per_100k = deaths / r$avg_pop * 1e5,
            daly_rate_per_100k = (yld + yll) / r$avg_pop * 1e5)
  fp <- bod_fingerprint(cd, inp, r, dw)
  qn <- function(v, p) if (all(is.na(v))) NA_real_ else unname(stats::quantile(v, p, na.rm = TRUE))
  # point estimate = posterior mean; if a few extreme tail samples push the mean outside its own 95%
  # interval, the posterior median is reported instead (flagged in estimate_basis)
  pt <- lapply(S, function(v) {
    if (all(is.na(v))) return(c(NA_real_, NA_real_))
    m <- mean(v, na.rm = TRUE); lo <- qn(v, 0.025); hi <- qn(v, 0.975)
    if (is.finite(m) && m >= lo && m <= hi) c(m, 0) else c(stats::median(v, na.rm = TRUE), 1)
  })
  nat <- tibble::tibble(metric = names(S), estimate = vapply(pt, `[`, 0, 1),
                 estimate_basis = dplyr::if_else(vapply(pt, `[`, 0, 2) == 1, "posterior median (mean unstable)", "posterior mean"),
                 lower = vapply(S, qn, 0, 0.025), upper = vapply(S, qn, 0, 0.975),
                 fingerprint = fp)
  # County posteriors from the SAME draws: rows of the prediction grid are summed within county
  g <- cs$dat$ck; ucks <- unique(g)
  cnt <- rowsum(cs$mat, g)[ucks, , drop = FALSE] / N
  dth <- if (is.null(ds)) NULL else rowsum(ds$mat, ds$dat$ck)[ucks, , drop = FALSE] / N
  yl  <- if (is.null(ds)) NULL else rowsum(ds$mat * ds$dat$le, ds$dat$ck)[ucks, , drop = FALSE] / N
  q3 <- function(m) cbind(rowMeans(m), t(apply(m, 1, stats::quantile, c(0.025, 0.975), na.rm = TRUE)))
  nas <- matrix(NA_real_, length(ucks), n_samp)
  C <- list(cases = cnt, deaths = if (is.null(dth)) nas else dth, yll = if (is.null(yl)) nas else yl)
  C$yld <- if (is.na(dw)) nas else cnt * dw
  C$dalys <- C$yld + C$yll
  cty <- dplyr::bind_rows(lapply(names(C), function(mn) {
    if (all(is.na(C[[mn]]))) return(tibble::tibble(ck = ucks, metric = mn, estimate = NA_real_, lower = NA_real_, upper = NA_real_))
    z <- q3(C[[mn]]); tibble::tibble(ck = ucks, metric = mn, estimate = z[, 1], lower = z[, 2], upper = z[, 3])
  }))
  list(national = nat, county = cty, cell = bod_bayes_cells(cs, ds, dw))
}

# County x year x age-band posteriors from the same draws (single-year values, not
# averaged). One row per row of the model grid; the model has no sex term.
BOD_BAYES_CELLS <- "Cache/bayes_cells"        # one file per condition, so an interrupted refit can resume
bod_bayes_cells <- function(cs, ds, dw) {
  g <- cs$dat
  if (!is.null(ds)) stopifnot(identical(paste(g$ck, g$Year, g$age_band), paste(ds$dat$ck, ds$dat$Year, ds$dat$age_band)))
  summ <- function(m, name) {
    q <- t(apply(m, 1, stats::quantile, c(0.025, 0.975), na.rm = TRUE, names = FALSE))
    stats::setNames(data.frame(signif(rowMeans(m), 5), signif(q[, 1], 5), signif(q[, 2], 5)), paste0(name, c("", "_lo", "_hi")))
  }
  none <- function(name) stats::setNames(data.frame(rep(NA_real_, nrow(g)), NA_real_, NA_real_), paste0(name, c("", "_lo", "_hi")))
  dth <- if (is.null(ds)) NULL else ds$mat
  yl <- if (is.null(ds)) NULL else ds$mat * ds$dat$le
  yd <- if (is.na(dw)) NULL else cs$mat * dw
  cbind(data.frame(ck = g$ck, Year = g$Year, age_band = g$age_band, population = g$population, records_cases = g$y,
                   records_deaths = if (is.null(ds)) NA_real_ else ds$dat$y),
        summ(cs$mat, "cases"), if (is.null(dth)) none("deaths") else summ(dth, "deaths"),
        if (is.null(yl)) none("yll") else summ(yl, "yll"), if (is.null(yd)) none("yld") else summ(yd, "yld"),
        if (is.null(yd) || is.null(yl)) none("dalys") else summ(yd + yl, "dalys"))
}

# --- 6. Entry point ---------------------------------------------------------
update_bod <- function(new_data = NULL, n_years = 4, include_partial = FALSE, level_chars = 4,
                       claims_path = "claims data /SHA3.parquet",
                       util_path = "claims data /Aggregated_utilization_data_Jul2025-Jun2026-services.xlsx",
                       min_cases_bayes = 100, default_dw = NA_real_, only = NULL, force = FALSE,
                       adopt_cache = FALSE, bayes_only = NULL, bayes = TRUE) {   # adopt_cache: keep cached fits, re-stamping their fingerprint (one-off, after a fingerprint-method change)
  dir.create("Cache", showWarnings = FALSE); dir.create("Outputs", showWarnings = FALSE)
  facilities_df <- readxl::read_excel("Geocodes_AllHealthFacilitiesInKenya.xlsx")
  store <- bod_ingest(new_data, facilities_df)
  years <- bod_window(store, n_years, include_partial)
  cat("[update_bod] window:", min(years), "-", max(years), "\n")
  r <- bod_reference(years, default_dw)

  rec <- store |> dplyr::filter(Year %in% years, !is.na(county), !is.na(Final_Code)) |>
    dplyr::mutate(cond = substr(Final_Code, 1, level_chars))
  if (!is.null(only)) rec <- dplyr::filter(rec, cond %in% only)
  conds <- sort(unique(rec$cond)); cat("[update_bod] conditions:", length(conds), "\n")

  # classical methods
  clx <- bod_classical(data.table::copy(rec), r, years); cl <- clx$national
  dwv <- stats::setNames(bod_dw_for(conds, r), conds)
  popn <- r$avg_pop
  long_cl <- cl |>
    dplyr::mutate(yld = cases * dwv[cond], dalys = yld + yll,
                  prevalence_per_100k = cases / popn * 1e5, mortality_per_100k = deaths / popn * 1e5,
                  daly_rate_per_100k = dalys / popn * 1e5) |>
    tidyr::pivot_longer(c(cases, deaths, yll, yld, dalys, prevalence_per_100k, mortality_per_100k, daly_rate_per_100k),
                        names_to = "metric", values_to = "estimate") |>
    dplyr::mutate(lower = NA_real_, upper = NA_real_)

  # Bayesian (cached by input fingerprint)
  shp <- sf::st_read(BOD_SHP, quiet = TRUE) |> dplyr::mutate(ck = .ckey(NAME_1), idx = dplyr::row_number())
  spdep::nb2INLA(BOD_ADJ, spdep::poly2nb(shp))
  grid <- tidyr::expand_grid(ck = shp$ck, Year = years, age_band = sort(unique(r$popcell$age_band))) |>
    dplyr::left_join(sf::st_drop_geometry(shp)[, c("ck", "idx")], by = "ck") |>
    dplyr::left_join(r$popcell, by = c("ck", "Year", "age_band")) |> dplyr::filter(!is.na(population), population > 0)
  rec_w <- rec |> dplyr::left_join(r$w_fac, by = c("county", "keph_level_name" = "Keph level")) |>
    dplyr::mutate(w_case = 1 / bod_w(weights_by_facility), ck = .ckey(county), age_band = .age_band(age_group)) |>
    dplyr::filter(!is.na(age_band), ck %in% shp$ck)
  inp <- list(years = years, grid = grid,
              morb_or_mort = list(morb = dplyr::filter(rec_w, mode == "Morbidity"),
                                  mort = dplyr::filter(rec_w, mode == "Mortality")))
  tg_file <- "Cache/bayes_targets.rds"
  inp$target <- if (file.exists(tg_file)) as.data.frame(readRDS(tg_file)) else data.frame(cond = character(0), ck = character(0), cases = numeric(0), deaths = numeric(0))
  ncase <- table(inp$morb_or_mort$morb$cond)
  todo <- names(ncase)[ncase >= min_cases_bayes]
  if (!is.null(bayes_only)) todo <- intersect(todo, bayes_only)
  if (!bayes) todo <- character(0)
  cache <- if (file.exists(BOD_BAYES) && !force) readRDS(BOD_BAYES) else tibble::tibble()
  ccache <- if (file.exists(BOD_BAYES_C) && !force) readRDS(BOD_BAYES_C) else tibble::tibble()   # county posteriors
  window <- paste(min(years), max(years), sep = "-")
  cat("[update_bod] Bayesian candidates (>=", min_cases_bayes, "cases):", length(todo), "\n")
  t0 <- Sys.time(); done <- 0
  dir.create(BOD_BAYES_CELLS, showWarnings = FALSE, recursive = TRUE)
  fit_cd <- function(cd) {
    old <- cache[cache$cond == cd & cache$window == window, ]
    inp_cd <- inp; inp_cd$morb_or_mort <- lapply(inp$morb_or_mort, function(d) d[d$cond == cd, ])
    if (adopt_cache && nrow(old)) return(dplyr::mutate(old, fingerprint = bod_fingerprint(cd, inp_cd, r, dwv[[cd]])))
    has_c <- window %in% ccache$window[ccache$cond == cd]
    cell_file <- file.path(BOD_BAYES_CELLS, paste0(cd, ".rds"))
    if (!force && has_c && nrow(old) && file.exists(cell_file) &&
        identical(unique(old$fingerprint), bod_fingerprint(cd, inp_cd, r, dwv[[cd]]))) return(NULL)  # unchanged (national, county AND year-age cached)
    res <- tryCatch(bod_bayes_one(cd, inp_cd, r, dwv[[cd]]), error = function(e) { message("[bayes] ", cd, ": ", conditionMessage(e)); NULL })
    if (is.null(res)) { unlink(cell_file); return(list(failed = cd)) }   # drop the stale fit: classical figures are used
    saveRDS(list(cond = cd, window = window, fingerprint = res$national$fingerprint[1], cells = res$cell), cell_file)
    list(nat = dplyr::mutate(res$national, cond = cd, window = window),
         cty = dplyr::mutate(res$county, cond = cd, window = window))
  }
  # chunks keep a checkpoint on disk; workers = cores - 1 unless options(bod.workers = n)
  workers <- getOption("bod.workers", max(1, parallel::detectCores() - 1))
  for (chunk in split(todo, ceiling(seq_along(todo) / (workers * 4)))) {
    gl <- parallel::mclapply(chunk, fit_cd, mc.cores = workers, mc.preschedule = FALSE)
    gl <- gl[vapply(gl, function(z) is.list(z) || is.data.frame(z), TRUE)]
    adopt <- gl[vapply(gl, is.data.frame, TRUE)]; gl <- gl[vapply(gl, is.list, TRUE) & !vapply(gl, is.data.frame, TRUE)]
    failed <- unlist(lapply(gl, `[[`, "failed"))
    if (length(failed)) { cache <- cache[!(cache$cond %in% failed & cache$window == window), ]; ccache <- ccache[!(ccache$cond %in% failed & ccache$window == window), ] }
    got <- dplyr::bind_rows(c(lapply(gl, `[[`, "nat"), adopt)); gotc <- dplyr::bind_rows(lapply(gl, `[[`, "cty"))
    if (nrow(got)) cache <- dplyr::bind_rows(cache[!cache$cond %in% got$cond, ], got)
    if (nrow(gotc)) ccache <- dplyr::bind_rows(ccache[!(ccache$cond %in% gotc$cond & ccache$window == window), ], gotc)
    done <- done + length(chunk); saveRDS(cache, BOD_BAYES); saveRDS(ccache, BOD_BAYES_C)
    cat("   ... refit", done, "of", length(todo), "| modelled", dplyr::n_distinct(cache$cond), "| elapsed",
        round(difftime(Sys.time(), t0, units = "mins"), 1), "min\n")
  }
  saveRDS(cache, BOD_BAYES); saveRDS(ccache, BOD_BAYES_C)
  long_b <- cache |> dplyr::filter(window == !!window, cond %in% conds) |>
    dplyr::mutate(method = "Bayesian") |> dplyr::select(cond, method, metric, estimate, lower, upper, dplyr::any_of("estimate_basis"))
  # Rates always use the current KNBS population, also for fits cached under an earlier denominator
  rate_of <- c(prevalence_per_100k = "cases", mortality_per_100k = "deaths", daly_rate_per_100k = "dalys")
  from <- long_b |> dplyr::filter(metric %in% rate_of) |> dplyr::select(cond, count = metric, e = estimate, lo = lower, hi = upper)
  long_b <- long_b |> dplyr::mutate(count = unname(rate_of[metric])) |> dplyr::left_join(from, by = c("cond", "count")) |>
    dplyr::mutate(estimate = dplyr::if_else(!is.na(count), e / popn * 1e5, estimate), lower = dplyr::if_else(!is.na(count), lo / popn * 1e5, lower),
                  upper = dplyr::if_else(!is.na(count), hi / popn * 1e5, upper)) |> dplyr::select(-count, -e, -lo, -hi)
  # Plausibility screen on ALL cached fits (also those fitted before the guard existed): a side is
  # rejected when its 97.5% bound exceeds 50x the M1-adjusted count, i.e. the fit diverged.
  m1 <- long_cl |> dplyr::filter(method == "M1_Facility", metric %in% c("cases", "deaths")) |>
    dplyr::select(cond, metric, m1 = estimate)
  chk <- long_b |> dplyr::filter(metric %in% c("cases", "deaths")) |> dplyr::left_join(m1, by = c("cond", "metric")) |>
    dplyr::left_join(inp$target |> tidyr::pivot_longer(c(cases, deaths), names_to = "metric", values_to = "tg") |>
      dplyr::group_by(cond, metric) |> dplyr::summarise(tg = sum(tg, na.rm = TRUE), .groups = "drop"), by = c("cond", "metric")) |>
    dplyr::mutate(bad = is.na(upper) | upper > 50 * pmax(dplyr::coalesce(m1, 0), dplyr::coalesce(tg, 0), 1)) |>
    dplyr::filter(bad) |> dplyr::select(cond, metric)
  bad_cases  <- chk$cond[chk$metric == "cases"]
  bad_deaths <- chk$cond[chk$metric == "deaths"]
  # Same screen on the COUNTY fits: a diverged county posterior can survive when the national row was dropped.
  # A side is rejected when the county total exceeds 3x the highest classical adjusted national estimate.
  cl_max <- long_cl |> dplyr::filter(method != "Unadjusted", metric %in% c("cases", "deaths")) |>
    dplyr::group_by(cond, metric) |> dplyr::summarise(mx = max(c(estimate, 0), na.rm = TRUE), .groups = "drop")
  cty_chk <- ccache |> dplyr::filter(window == !!window, cond %in% conds, metric %in% c("cases", "deaths")) |>
    dplyr::group_by(cond, metric) |> dplyr::summarise(tot = sum(estimate, na.rm = TRUE), .groups = "drop") |>
    dplyr::left_join(cl_max, by = c("cond", "metric")) |>
    dplyr::filter(!is.finite(tot) | tot > 3 * pmax(dplyr::coalesce(mx, 0), 1))
  cat("[update_bod] county Bayesian screen: rejected cases", sum(cty_chk$metric == "cases"),
      "| deaths", sum(cty_chk$metric == "deaths"), "\n")
  bad_cases  <- union(bad_cases, cty_chk$cond[cty_chk$metric == "cases"])
  bad_deaths <- union(bad_deaths, cty_chk$cond[cty_chk$metric == "deaths"])
  death_metrics <- c("deaths", "yll", "dalys", "mortality_per_100k", "daly_rate_per_100k")
  long_b <- long_b |> dplyr::filter(!cond %in% bad_cases) |>
    dplyr::mutate(dplyr::across(c(estimate, lower, upper),
                                ~ dplyr::if_else(cond %in% bad_deaths & metric %in% death_metrics, NA_real_, .x)))
  cat("[update_bod] Bayesian screen: rejected cases fit for", length(bad_cases), "conditions, deaths side for",
      length(setdiff(bad_deaths, bad_cases)), "\n")

  # ---- COUNTY-LEVEL tables: every method x condition x county (count metrics; rates are derived downstream) ----
  county_cl <- clx$county |> dplyr::mutate(ck = .ckey(county)) |>
    dplyr::mutate(yld = cases * dwv[cond], dalys = yld + yll) |>
    dplyr::select(cond, ck, method, cases, deaths, yll, yld, dalys)
  county_b <- ccache |> dplyr::filter(window == !!window, cond %in% conds, !cond %in% bad_cases) |>
    dplyr::mutate(dplyr::across(c(estimate, lower, upper),
                                ~ dplyr::if_else(cond %in% bad_deaths & metric %in% c("deaths", "yll", "dalys"), NA_real_, .x))) |>
    tidyr::pivot_wider(id_cols = c(cond, ck), names_from = metric, values_from = c(estimate, lower, upper)) |>
    dplyr::rename_with(~ sub("^estimate_", "", .x), dplyr::starts_with("estimate_")) |>
    dplyr::rename_with(~ sub("^lower_", "", .x) |> paste0("_lo"), dplyr::starts_with("lower_")) |>
    dplyr::rename_with(~ sub("^upper_", "", .x) |> paste0("_hi"), dplyr::starts_with("upper_")) |>
    dplyr::mutate(method = "Bayesian")
  county_all <- dplyr::bind_rows(county_cl, county_b)
  saveRDS(list(est = county_all, window = window, years = years,
               counties = tibble::tibble(ck = shp$ck, county = shp$NAME_1)), BOD_COUNTY)
  saveRDS(dplyr::mutate(clx$cy, ck = .ckey(county)), BOD_CY)
  saveRDS(list(years = years, window = window, popck = r$popck, avg_pop_ck = r$avg_pop_ck, avg_pop = r$avg_pop,
               dw = dwv, names = r_names(conds), run_time = Sys.time(), n_records = nrow(rec),
               last_record = max(rec$DateTime, na.rm = TRUE)), BOD_REFSNAP)
  cat("[update_bod] county tables:", nrow(county_all), "rows ->", BOD_COUNTY, "\n")

  # assemble + names + change vs previous run
  nm <- r_names(conds)
  out <- dplyr::bind_rows(long_cl, long_b) |>
    dplyr::mutate(condition = nm[cond], disability_weight = unname(dwv[cond]),
                  window = window, run_time = Sys.time()) |>
    dplyr::rename(icd_code = cond) |>
    dplyr::select(icd_code, condition, method, metric, estimate, dplyr::any_of("estimate_basis"), lower, upper, disability_weight, window, run_time)
  hist <- if (file.exists(BOD_HISTORY)) readRDS(BOD_HISTORY) else NULL
  if (!is.null(hist)) {
    prev <- hist |> dplyr::group_by(icd_code, method, metric) |> dplyr::slice_max(run_time, n = 1, with_ties = FALSE) |>
      dplyr::ungroup() |> dplyr::transmute(icd_code, method, metric, prev_estimate = estimate, prev_window = window)
    out <- out |> dplyr::left_join(prev, by = c("icd_code", "method", "metric")) |>
      dplyr::mutate(change_pct = round(100 * (estimate - prev_estimate) / prev_estimate, 1))
  }
  saveRDS(dplyr::bind_rows(hist, dplyr::select(out, icd_code, condition, method, metric, estimate, lower, upper,
                                               disability_weight, window, run_time)), BOD_HISTORY)
  readr::write_csv(out |> dplyr::mutate(dplyr::across(c(estimate, lower, upper), ~ round(.x, 2))) |>
                     dplyr::select(-run_time), BOD_LATEST)
  wide <- out |> dplyr::select(icd_code, condition, disability_weight, method, metric, estimate) |>
    tidyr::pivot_wider(names_from = c(metric, method), values_from = estimate, names_sep = "__")
  readr::write_csv(wide, BOD_WIDE)
  tri <- bod_triangulate(out, bod_claims(claims_path, level_chars), bod_utilization(util_path, level_chars))
  if (!is.null(tri)) {
    readr::write_csv(dplyr::mutate(tri, dplyr::across(where(is.numeric), ~ round(.x, 2))), "Outputs/bod_triangulation_claims.csv")
    cat("[update_bod] claims triangulation:", sum(tri$claims_patients_annual > 0 | tri$util_patients_lower > 0), "conditions with claims/utilization;",
        sum(grepl("exceed ALL", tri$claims_check)), "where claims exceed every method\n")
  }
  cat("[update_bod] saved", BOD_LATEST, "(", nrow(out), "rows ) and", BOD_WIDE, "\n")
  invisible(out)
}

# --- 7. Claims triangulation (SHA claims, ICD-11 coded) ----------------------
# Distinct patients per condition over the months with full coverage, with their
# county of treating facility, sex and age group. A patient counts once per
# condition, placed where their first claim for it was made, so the cells add up
# to the national count. Patients are identified by the client registry id
# (cr_id): national_id does not separate children. Rejected and declined claims
# are left out. SHA claims cover insured, claimed-for care only, so they are a
# LOWER BOUND on the treated population. Cached; rebuilt only when the parquet
# file changes. $cells (aggregated, but with small counts) stays in Cache/.
BOD_CLAIMS_CACHE <- "Cache/claims_by_condition.rds"
bod_claims_data <- function(path = "claims data /SHA3.parquet", level_chars = 4) {
  if (!file.exists(path)) { message("[claims] ", path, " not found -> triangulation skipped"); return(NULL) }
  stamp <- paste("v2-crid", file.mtime(path), level_chars)
  if (file.exists(BOD_CLAIMS_CACHE)) { c0 <- readRDS(BOD_CLAIMS_CACHE); if (identical(c0$stamp, stamp)) return(c0) }
  message("[claims] summarising ", path, " with duckdb (cached afterwards)")
  tmp <- tempfile("duck"); dir.create(tmp)
  con <- DBI::dbConnect(duckdb::duckdb(), file.path(tmp, "claims.duckdb"))
  on.exit({ DBI::dbDisconnect(con, shutdown = TRUE); unlink(tmp, recursive = TRUE) }, add = TRUE)
  q <- function(sql) DBI::dbExecute(con, sql)
  q("SET memory_limit = '3GB'"); q("SET threads = 3"); q("SET preserve_insertion_order = false")
  q(sprintf("SET temp_directory = '%s'", tmp))
  q(sprintf("CREATE VIEW src AS SELECT claim_id, cr_id, admission_date, county, gender, age, status, substr(lower(trim(icd_codes)), 1, %d) AS cond, substr(CAST(admission_date AS VARCHAR), 1, 7) AS ym FROM read_parquet('%s')", as.integer(level_chars), gsub("'", "''", path)))
  ms <- sort(DBI::dbGetQuery(con, "SELECT DISTINCT ym FROM src WHERE ym IS NOT NULL")$ym)
  keep <- ms[-c(1, length(ms))]       # first/last calendar months of the extract are partial
  where <- sprintf("cond <> '' AND cond IS NOT NULL AND status NOT IN ('REJECTED', 'DECLINE') AND ym BETWEEN '%s' AND '%s'", min(keep), max(keep))
  # one row per condition and patient: earliest claim with a usable county
  q(sprintf("CREATE TABLE one AS SELECT cond, cr_id, arg_min({'county': county, 'gender': gender, 'age': age}, (CASE WHEN county = '\\N' THEN 1 ELSE 0 END, admission_date, claim_id)) AS f FROM src WHERE %s GROUP BY cond, cr_id", where))
  cells <- data.table::as.data.table(DBI::dbGetQuery(con, "SELECT cond, f.county AS county, f.gender AS gender, f.age AS age, COUNT(*) AS patients FROM one GROUP BY ALL"))
  ep <- DBI::dbGetQuery(con, sprintf("SELECT cond, approx_count_distinct(claim_id) AS claims_episodes FROM src WHERE %s GROUP BY cond", where))
  cells[, `:=`(ck = .ckey(county), sex = data.table::fcase(gender == "female", "female", gender == "male", "male", gender == "other", "intersex", default = "Unknown"),
    age_group = data.table::fcase(is.na(age) | age < 0 | age > 120, "Unknown", age < 1, "0 - 1", age < 5, "1-4", age >= 80, "80+",
      default = paste0(5 * (age %/% 5), "-", 5 * (age %/% 5) + 4)))]
  cells[ck %in% c("n", ""), ck := NA_character_]
  cells <- cells[, .(patients = sum(as.numeric(patients))), by = .(cond, ck, sex, age_group)]
  tab <- tibble::as_tibble(cells[, .(claims_patients = sum(patients)), by = cond]) |>
    dplyr::left_join(ep, by = "cond") |>
    dplyr::mutate(claims_patients_annual = claims_patients * 12 / length(keep),
                  claims_episodes_annual = claims_episodes * 12 / length(keep),
                  claims_months = length(keep), claims_period = paste(min(keep), max(keep), sep = " to "))
  out <- list(stamp = stamp, tab = tab, cells = cells); saveRDS(out, BOD_CLAIMS_CACHE); out
}
bod_claims <- function(path = "claims data /SHA3.parquet", level_chars = 4) bod_claims_data(path, level_chars)$tab

# Aggregated utilization (12-month unique patients / encounters per ICD-11 code x
# intervention). Within a condition, patients can overlap across interventions, so
# the LOWER bound is the largest single code-intervention figure and the SUM
# (over codes, best intervention each) is an upper bound that may double count.
bod_utilization <- function(path = "claims data /Aggregated_utilization_data_Jul2025-Jun2026-services.xlsx",
                            level_chars = 4) {
  if (!file.exists(path)) { message("[utilization] ", path, " not found -> skipped"); return(NULL) }
  u <- readxl::read_excel(path)
  names(u) <- c("icd", "intervention", "patients", "encounters")
  u |> dplyr::filter(!is.na(icd)) |>
    dplyr::mutate(icd = stringr::str_to_lower(stringr::str_trim(icd)), cond = substr(icd, 1, level_chars)) |>
    dplyr::group_by(cond, icd) |>
    dplyr::summarise(p = max(patients, na.rm = TRUE), e = sum(encounters, na.rm = TRUE), .groups = "drop") |>
    dplyr::group_by(cond) |>
    dplyr::summarise(util_patients_lower = max(p), util_patients_sum = sum(p),
                     util_encounters = sum(e), .groups = "drop")
}

bod_triangulate <- function(out, claims, util = NULL) {
  if (is.null(claims) && is.null(util)) return(NULL)
  if (is.null(claims)) claims <- tibble::tibble(cond = character(), claims_patients_annual = numeric())
  if (!is.null(util)) claims <- dplyr::full_join(claims, util, by = "cond")
  if (is.null(util)) claims$util_patients_lower <- NA_real_
  adj <- c("M1_Facility", "M2_Catchment", "M3_BedCapacity", "M1b_Level4_6")   # M5_MOH718 excluded from combined figures
  est <- out |> dplyr::filter(metric == "cases") |>
    dplyr::select(icd_code, condition, method, estimate, lower, upper)
  wide <- est |> dplyr::select(-lower, -upper) |>
    tidyr::pivot_wider(names_from = method, values_from = estimate)
  have <- intersect(adj, names(wide))
  wide <- wide |> dplyr::rowwise() |>
    dplyr::mutate(adjusted_median = stats::median(dplyr::c_across(dplyr::all_of(have)), na.rm = TRUE),
                  adjusted_min = min(dplyr::c_across(dplyr::all_of(have)), na.rm = TRUE),
                  adjusted_max = max(dplyr::c_across(dplyr::all_of(have)), na.rm = TRUE)) |> dplyr::ungroup()
  b <- est |> dplyr::filter(method == "Bayesian") |>
    dplyr::select(icd_code, bayes_lower = lower, bayes_upper = upper)
  wide |> dplyr::left_join(b, by = "icd_code") |>
    dplyr::left_join(claims, by = c("icd_code" = "cond")) |>
    dplyr::mutate(
      claims_patients_annual = tidyr::replace_na(claims_patients_annual, 0),
      claims_to_unadjusted = claims_patients_annual / Unadjusted,
      claims_to_adjusted_median = claims_patients_annual / adjusted_median,
      claims_to_bayesian = claims_patients_annual / Bayesian,
      claims_check = dplyr::case_when(
        claims_patients_annual == 0                           ~ "No claims for this condition",
        claims_patients_annual > adjusted_max                 ~ "Claims exceed ALL methods - tracker is inpatient-only, so outpatient-managed condition or under-estimate (claims are a lower bound)",
        claims_patients_annual > adjusted_median              ~ "Claims above adjusted median - upper methods favoured",
        claims_patients_annual > Unadjusted                   ~ "Claims between unadjusted and adjusted median - consistent",
        TRUE                                                  ~ "Claims below unadjusted tracker count - partial SHA capture, consistent"),
      util_patients_lower = tidyr::replace_na(util_patients_lower, 0),
      util_check = dplyr::case_when(
        util_patients_lower == 0                 ~ "No utilization records",
        util_patients_lower > adjusted_max       ~ "Utilization exceeds ALL methods - tracker is inpatient-only, so outpatient-managed condition or under-estimate",
        util_patients_lower > adjusted_median    ~ "Utilization above adjusted median - upper methods favoured",
        util_patients_lower > Unadjusted         ~ "Utilization between unadjusted and adjusted median - consistent",
        TRUE                                     ~ "Utilization below unadjusted tracker count - consistent"),
      source_floor = pmax(claims_patients_annual, util_patients_lower),
      methods_at_or_above_floor = rowSums(dplyr::across(dplyr::all_of(c("Unadjusted", have, "Bayesian")), ~ .x >= source_floor), na.rm = TRUE),
      claims_supported_range = dplyr::if_else(claims_patients_annual > 0,
        paste0(round(pmax(claims_patients_annual, adjusted_min)), " - ", round(adjusted_max)), NA_character_))
}

# ICD-11 titles for condition codes (4-char level); falls back to the code
r_names <- function(conds) {
  icd <- tryCatch(readxl::read_excel("icd11_cleaned.xlsx"), error = function(e) NULL)
  if (is.null(icd)) return(stats::setNames(conds, conds))
  icd <- icd |> dplyr::mutate(code = stringr::str_to_lower(Code),
                              title = dplyr::coalesce(Level6, Level5, Level4, Level3, Level2, Level1))
  t <- icd$title[match(conds, icd$code)]
  # titles missing from (or wrong in) the ICD file: config/icd11_name_overrides.csv (code, name)
  ov <- tryCatch(utils::read.csv("config/icd11_name_overrides.csv", stringsAsFactors = FALSE, colClasses = "character"), error = function(e) NULL)
  if (!is.null(ov) && nrow(ov)) { o <- ov$name[match(conds, stringr::str_to_lower(ov$code))]; t <- dplyr::coalesce(o, t) }
  stats::setNames(dplyr::coalesce(t, conds), conds)
}

message("[10_auto_update_bod.R] update_bod() ready.")
