# =============================================================================
# 05_bod.R - burden of disease by group, method and disaggregation level
# =============================================================================
# Outcomes / measures (every one with a 95% interval):
#   cases      Morbidity: annual cases (target population; tracker morbidity)
#   deaths     Mortality: annual deaths
#   yld        YLD = cases x DW x duration
#   yll        YLL = deaths x remaining life expectancy
#   daly       DALY = YLD + YLL
#   prev_rate  Morbidity rate per 100,000 (crude prevalence/incidence, project convention)
#   mort_rate  Mortality rate per 100,000
#   daly_rate  DALYs per 100,000
#   cfr        Case fatality ratio (%) = deaths / (cases + deaths)
#   asr_prev   Age-standardised morbidity rate per 100,000 (national, county, sex, year)
#   asr_mort   Age-standardised mortality rate per 100,000 (national, county, sex, year)
#   paf        Population attributable fraction (%), Levin: p(RR-1) / (p(RR-1) + 1)
# Intervals
#   Methods 1-6: exact Poisson 95% CI on counts (scaled to YLD/YLL/DALY and to
#     rates), Clopper-Pearson for CFR, Fay-Feuer for age-standardised rates.
#   Method 7 Bayesian: posterior median with 95% credible interval from posterior samples.
#   Triangulated: for each estimate, the HIGHER of the candidate sources
#     CFG$tri_sources (M1b Level 4-6, M7 Bayesian, KHIS aggregate when available;
#     claims are compared alongside but not used); the selected source's interval is kept and named in tri_source.
#     Deaths: highest among candidates with deaths. DALY, rates, CFR, PAF are
#     recomputed from the triangulated counts. Median_M1_M5 kept for reference.
#   PAF intervals transform the morbidity-rate interval (PAF is monotone in p).
# Standard population for age standardisation: Kenya 2022-2025, by age band.
# Levels: national, county, year, sex, age group, age band, county x sex,
# county x year, KEPH level (no rates). Annual averages over 2022-2025 except
# year levels.
# =============================================================================

LEVELS <- list(
  national    = character(0),
  county      = "county",
  year        = "Year",
  sex         = "gender",
  age_group   = "age_group",
  age_band    = "age_band",
  county_sex  = c("county", "gender"),
  county_year = c("county", "Year"),
  keph_level  = "keph_level_name"
)
MEASURES <- c("cases", "deaths", "yld", "yll", "daly")
ALL_MEASURES <- c(MEASURES, "prev_rate", "mort_rate", "daly_rate", "cfr", "asr_prev", "asr_mort", "paf")
ASR_LEVELS <- c("national", "county", "sex", "year")

pois_lo <- function(t) ifelse(t <= 0, 0, qchisq(0.025, 2 * t) / 2)
pois_hi <- function(t) qchisq(0.975, 2 * (t + 1)) / 2
levin <- function(rate, rr) { p <- rate / 1e5; 100 * p * (rr - 1) / (p * (rr - 1) + 1) }

compute_bod <- function(inp, grp, six, bay, dw = NULL, claims = NULL) {
  keph6 <- six$keph |> mutate(daly = yld + yll)
  six <- six$main |> mutate(daly = yld + yll, age_band = age_band(age_group),
                            age_band = if_else(age_group == "Unknown", "Unknown", age_band))
  pop <- inp$pop |> mutate(age_band = age_band(age_group))
  std_w <- pop |> group_by(age_band) |> summarise(p = sum(population)) |> mutate(w = p / sum(p)) |>
    dplyr::select(age_band, w)
  rr <- grp$groups |> dplyr::select(gid, no) |>
    left_join(if (!is.null(dw) && "rr" %in% names(dw)) dw |> dplyr::select(no, rr) else tibble(no = integer(), rr = numeric()), by = "no") |>
    transmute(gid, rr = replace_na(rr, CFG$paf_rr_default))

  pop_for <- function(by) {               # mean annual population for the level keys
    p <- pop |> group_by(across(all_of(unique(c(by, "Year"))))) |> summarise(population = sum(population), .groups = "drop")
    p |> group_by(across(all_of(by))) |> summarise(population = mean(population), .groups = "drop")
  }

  one_level <- function(lv) {
    by <- LEVELS[[lv]]; f <- if ("Year" %in% by) 1 else N_YEARS
    src <- if (lv == "keph_level") keph6 else six
    x <- src |> group_by(across(all_of(c("gid", by, "method")))) |>
      summarise(across(all_of(MEASURES), sum), .groups = "drop") |>
      mutate(across(all_of(MEASURES), ~ .x / f))
    if (lv != "keph_level") {
      p <- pop_for(by)
      x <- if (length(by)) left_join(x, p, by = by) else mutate(x, population = p$population)
    } else x$population <- NA_real_
    # ---- intervals for each method ----
    x <- x |> mutate(
      tc = round(cases * f), td = round(deaths * f),
      cases_lo = pois_lo(tc) / f, cases_hi = pois_hi(tc) / f,
      deaths_lo = pois_lo(td) / f, deaths_hi = pois_hi(td) / f,
      yld_lo = if_else(cases > 0, yld * cases_lo / cases, 0), yld_hi = if_else(cases > 0, yld * cases_hi / cases, 0),
      yll_lo = if_else(deaths > 0, yll * deaths_lo / deaths, 0), yll_hi = if_else(deaths > 0, yll * deaths_hi / deaths, 0),
      daly_lo = yld_lo + yll_lo, daly_hi = yld_hi + yll_hi,
      prev_rate = 1e5 * cases / population, prev_rate_lo = 1e5 * cases_lo / population, prev_rate_hi = 1e5 * cases_hi / population,
      mort_rate = 1e5 * deaths / population, mort_rate_lo = 1e5 * deaths_lo / population, mort_rate_hi = 1e5 * deaths_hi / population,
      daly_rate = 1e5 * daly / population, daly_rate_lo = 1e5 * daly_lo / population, daly_rate_hi = 1e5 * daly_hi / population,
      cfr = if_else(tc + td > 0, 100 * td / (tc + td), NA_real_),
      cfr_lo = if_else(tc + td > 0, 100 * qbeta(0.025, td, tc + 1), NA_real_),
      cfr_hi = if_else(tc + td > 0, 100 * qbeta(0.975, td + 1, pmax(tc, 1e-9)), NA_real_),
      cfr_lo = if_else(td == 0, 0, cfr_lo), cfr_hi = if_else(tc == 0 & td > 0, 100, cfr_hi))
    long <- bind_rows(lapply(setdiff(ALL_MEASURES, c("asr_prev", "asr_mort", "paf")), function(ms)
      x |> transmute(across(all_of(c("gid", by))), source = method, measure = ms, value = .data[[ms]],
                     lo = .data[[paste0(ms, "_lo")]], hi = .data[[paste0(ms, "_hi")]], population)))
    # ---- direct age standardisation (Fay-Feuer CI) ----
    if (lv %in% ASR_LEVELS) {
      a <- six |> filter(age_band != "Unknown") |>
        group_by(across(all_of(c("gid", by, "method", "age_band")))) |>
        summarise(cases = sum(cases), deaths = sum(deaths), .groups = "drop") |>
        left_join(pop |> group_by(across(all_of(unique(c(by, "age_band", "Year"))))) |>
                    summarise(py = sum(population), .groups = "drop") |>
                    group_by(across(all_of(c(by, "age_band")))) |> summarise(py = sum(py), .groups = "drop"),
                  by = c(by, "age_band")) |>
        left_join(std_w, by = "age_band") |> filter(py > 0)
      ff <- function(cnt, py, w) {
        asr <- sum(w * cnt / py); v <- sum(w^2 * cnt / py^2); wm <- max(w / py)
        lo <- if (asr > 0 && v > 0) v / (2 * asr) * qchisq(0.025, 2 * asr^2 / v) else 0
        hi <- (v + wm^2) / (2 * (asr + wm)) * qchisq(0.975, 2 * (asr + wm)^2 / (v + wm^2))
        c(1e5 * asr, 1e5 * lo, 1e5 * hi)
      }
      asr <- a |> group_by(across(all_of(c("gid", by, "method")))) |>
        summarise(p = list(ff(cases, py, w)), m = list(ff(deaths, py, w)), .groups = "drop")
      long <- bind_rows(long,
        asr |> transmute(across(all_of(c("gid", by))), source = method, measure = "asr_prev",
                         value = map_dbl(p, 1), lo = map_dbl(p, 2), hi = map_dbl(p, 3)),
        asr |> transmute(across(all_of(c("gid", by))), source = method, measure = "asr_mort",
                         value = map_dbl(m, 1), lo = map_dbl(m, 2), hi = map_dbl(m, 3)))
    }
    long |> mutate(level = lv)
  }
  long <- map_dfr(names(LEVELS), one_level)
  keys_all <- c("county", "Year", "gender", "age_group", "age_band", "keph_level_name")

  # ---- Method 7: Bayesian, through each group's condition-set signature ----
  if (!is.null(bay)) {
    bl <- bay$long |>
      mutate(county = if_else(level %in% c("county", "county_sex", "county_year"), county, NA_character_)) |>
      inner_join(grp$groups |> dplyr::select(gid, sig), by = "sig", relationship = "many-to-many") |>
      transmute(gid, level, county, gender, age_band, Year, source = "Bayesian", measure, value = median, lo, hi,
                post_mean = mean)
    bl <- map_dfr(unique(bl$level), function(lv) {
      by <- LEVELS[[lv]]; p <- pop_for(by)
      if (length(by)) bl |> filter(level == lv) |> left_join(p, by = by) else bl |> filter(level == lv) |> mutate(population = p$population)
    })
    long <- bind_rows(long, bl)
  }

  # ---- claims as comparison sources (same tables) ----
  if (!is.null(claims)) long <- bind_rows(long, claims |> dplyr::select(any_of(names(long))))

  # ---- reference: median of M1-M5 (min-max) ----
  med <- long |> filter(source %in% ADJ_METHODS) |>
    group_by(across(any_of(c("gid", "level", keys_all, "measure", "population")))) |>
    summarise(med = if (all(is.na(value))) NA_real_ else median(value, na.rm = TRUE),
              lo = if (all(is.na(value))) NA_real_ else min(value, na.rm = TRUE),
              hi = if (all(is.na(value))) NA_real_ else max(value, na.rm = TRUE), .groups = "drop") |>
    rename(value = med) |> mutate(source = "Median_M1_M5")

  # ---- Triangulated: higher of the candidate sources CFG$tri_sources (M1b, M7, KHIS aggregate) ----
  # Cases: max over candidates incl. claims; deaths: max over candidates with deaths.
  # YLD of claims = claims cases x DW (DW implied by the M1b estimate of the same row).
  # The selected source's interval is kept and recorded in tri_source.
  kcols <- intersect(c("gid", "level", keys_all), names(long))
  L <- as.data.table(long)
  cand <- L[source %in% CFG$tri_sources & measure %in% c("cases", "deaths", "yld", "yll", "asr_prev", "asr_mort")]
  dwbar <- L[source == "M1b_Level4_6" & measure %in% c("cases", "yld")] |>
    data.table::dcast(as.formula(paste(paste(kcols, collapse = " + "), "~ measure")), value.var = "value")
  dwbar[, dw := fifelse(cases > 0, yld / cases, NA_real_)]
  cy <- merge(L[source %in% intersect(c("Claims_SHA3", "Claims_SHA19"), CFG$tri_sources) & measure == "cases"],
              dwbar[, c(kcols, "dw"), with = FALSE], by = kcols)
  cy <- cy[!is.na(dw), `:=`(measure = "yld", value = value * dw)][!is.na(dw)][, dw := NULL]
  cand <- rbind(cand, cy, fill = TRUE)
  pick <- cand[!is.na(value), .SD[which.max(value)], by = c(kcols, "measure")]
  pick[, tri_source := source][, source := "Triangulated"]
  # derived measures from the triangulated counts
  w <- data.table::dcast(pick, as.formula(paste(paste(kcols, collapse = " + "), "~ measure")),
                         value.var = c("value", "lo", "hi"))
  pk <- pick[, .(population = if (all(is.na(population))) NA_real_ else max(population, na.rm = TRUE)), by = kcols]
  w <- merge(w, pk, by = kcols, all.x = TRUE)
  pick[, population := NULL]
  pick <- merge(pick, pk, by = kcols, all.x = TRUE)
  g <- function(x) if (x %in% names(w)) w[[x]] else NA_real_
  der <- function(ms, v, lo, hi) data.table(w[, kcols, with = FALSE], population = w$population,
                                            measure = ms, value = v, lo = lo, hi = hi, source = "Triangulated",
                                            tri_source = "derived from triangulated counts")
  yd <- g("value_yld"); yl <- coalesce(g("value_yll"), 0)
  ydl <- coalesce(g("lo_yld"), yd); ydh <- coalesce(g("hi_yld"), yd)
  yll_lo <- coalesce(g("lo_yll"), yl); yll_hi <- coalesce(g("hi_yll"), yl)
  ca <- g("value_cases"); cl <- coalesce(g("lo_cases"), ca); ch <- coalesce(g("hi_cases"), ca)
  de <- coalesce(g("value_deaths"), 0); dl <- coalesce(g("lo_deaths"), de); dh <- coalesce(g("hi_deaths"), de)
  pp <- w$population
  derived <- rbind(
    der("daly", yd + yl, ydl + yll_lo, ydh + yll_hi),
    der("prev_rate", 1e5 * ca / pp, 1e5 * cl / pp, 1e5 * ch / pp),
    der("mort_rate", 1e5 * de / pp, 1e5 * dl / pp, 1e5 * dh / pp),
    der("daly_rate", 1e5 * (yd + yl) / pp, 1e5 * (ydl + yll_lo) / pp, 1e5 * (ydh + yll_hi) / pp),
    der("cfr", 100 * de / pmax(ca + de, 1e-9), 100 * dl / pmax(ch + dl, 1e-9), 100 * dh / pmax(cl + dh, 1e-9)))
  tri <- rbind(pick, derived, fill = TRUE)
  long <- bind_rows(long, med, as_tibble(tri))

  # ---- PAF from the morbidity rate (all sources) ----
  paf <- long |> filter(measure == "prev_rate") |> left_join(rr, by = "gid") |>
    mutate(measure = "paf", value = levin(value, rr), lo = levin(lo, rr), hi = levin(hi, rr)) |> dplyr::select(-rr)
  long <- bind_rows(long, paf) |>
    mutate(rate_100k = if_else(measure %in% MEASURES, 1e5 * value / population, NA_real_),
           rate_lo = if_else(measure %in% MEASURES, 1e5 * lo / population, NA_real_),
           rate_hi = if_else(measure %in% MEASURES, 1e5 * hi / population, NA_real_)) |>
    left_join(grp$groups |> dplyr::select(gid, group_type, label, specialty, no), by = "gid") |>
    relocate(any_of(c("gid", "group_type", "label", "specialty", "no", "level", keys_all, "source", "measure")))
  if (!is.null(bay)) long <- long |> left_join(
    grp$groups |> dplyr::select(gid, sig) |> left_join(bay$status, by = "sig") |> dplyr::select(-sig), by = "gid")
  cat("  burden rows:", nrow(long), "| measures:", paste(sort(unique(long$measure)), collapse = ", "), "\n")
  list(long = long)
}

# Wide view: one row per group (national) with every measure x source
bod_wide <- function(long, lv = "national", keys = character(0)) {
  long |> filter(level == lv) |>
    mutate(col = paste(measure, source, sep = "__")) |>
    dplyr::select(gid, group_type, label, specialty, no, all_of(keys), col, value, lo, hi) |>
    pivot_wider(names_from = col, values_from = c(value, lo, hi), names_glue = "{col}__{.value}") |>
    dplyr::select(where(~ !all(is.na(.x))))
}
