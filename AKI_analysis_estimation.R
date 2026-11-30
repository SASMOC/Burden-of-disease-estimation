# =============================================================================
# STANDALONE SCRIPT FOR INTERVENTION: INTERV-2026-03-04-0001
# DISEASE: AKI
# This script contains ALL necessary code – no sourcing of common files.
# =============================================================================

# rm(list = ls())
gc()

# -----------------------------------------------------------------------------
# 0. Load required libraries (install if missing)
# -----------------------------------------------------------------------------
required_packages <- c(
  "tidyverse", "openxlsx", "lubridate", "janitor", "scales",
  "knitr", "kableExtra", "ggplot2", "patchwork",
  "stringdist", "fuzzyjoin", "here", "data.table"
)
for (pkg in required_packages) {
  if (!require(pkg, character.only = TRUE)) {
    install.packages(pkg, dependencies = TRUE)
    library(pkg, character.only = TRUE)
  }
}
options(scipen = 999, digits = 4, stringsAsFactors = FALSE, width = 120)

# -----------------------------------------------------------------------------
# 1. Source master cleaning pipelines (the only external dependencies)
# -----------------------------------------------------------------------------
source("master_cleaning.R")
# master_aki_ckd.R is a separate exploratory script (reloads raw data itself,
# has unrelated bugs, and none of its objects are used below) - not sourced.

# -----------------------------------------------------------------------------
# 2. Disease configuration
# -----------------------------------------------------------------------------

DISEASE_CONFIG <- list(
  aki = list(
    code = "gb60",
    label = "Acute Kidney Injury",
    icd11 = "GB60",
    dw = 0.051,
    rr = 2.8,
    dw_source = "GBD 2019"
  ),
  ckd = list(
    code = "gb61",
    label = "Chronic Kidney Disease",
    icd11 = "GB61|QB63",
    dw_stage5 = 0.571,
    dw_stage4 = 0.104,
    dw_stages1_3 = 0.069,
    rr = 2.2,
    dw_source = "GBD 2019"
  ),
  year_start = 2022,
  year_end = 2025,
  methods = c("Unadjusted", "M1_Facility", "M2_Catchment",
              "M3_BedCapacity", "M1b_Level4-6", "M5_MOH718")
)

# -----------------------------------------------------------------------------
# 3. Helper functions (calculations, formatting, CI)
# -----------------------------------------------------------------------------
safe_div <- function(num, den) {
  ifelse(is.na(den) | den == 0, 0, num / den)
}

poisson_ci <- function(n, alpha = 0.05) {
  if (length(n) > 1) {
    lo <- hi <- numeric(length(n))
    for (i in seq_along(n)) {
      if (n[i] == 0) {
        lo[i] <- 0
        hi[i] <- qchisq(1 - alpha, 2) / 2
      } else {
        lo[i] <- qchisq(alpha / 2, 2 * n[i]) / 2
        hi[i] <- qchisq(1 - alpha / 2, 2 * (n[i] + 1)) / 2
      }
    }
    return(list(lo = lo, hi = hi))
  }
  if (n == 0) return(list(lo = 0, hi = qchisq(1 - alpha, 2) / 2))
  list(lo = qchisq(alpha / 2, 2 * n) / 2,
       hi = qchisq(1 - alpha / 2, 2 * (n + 1)) / 2)
}

levin_paf <- function(cases, pop, rr) {
  p <- safe_div(cases, pop)
  safe_div(p * (rr - 1), p * (rr - 1) + 1) * 100
}

compute_asr <- function(data, event_col, pop_col, age_col) {
  data %>%
    filter(!is.na(.data[[age_col]]), !is.na(.data[[pop_col]]),
           .data[[pop_col]] > 0) %>%
    mutate(
      std_weight = safe_div(.data[[pop_col]], sum(.data[[pop_col]], na.rm = TRUE)),
      age_spec_rate = safe_div(.data[[event_col]], .data[[pop_col]]) * 1e5,
      weighted_rate = age_spec_rate * std_weight
    ) %>%
    summarise(asr = sum(weighted_rate, na.rm = TRUE)) %>%
    pull(asr)
}

fmt_n <- function(x) formatC(round(x, 0), format = "f", digits = 0, big.mark = ",")
fmt_r <- function(x) formatC(round(x, 2), format = "f", digits = 2)
fmt_p <- function(x) paste0(formatC(round(x, 2), format = "f", digits = 2), "%")
fmt_ci <- function(est, lo, hi, fmt = fmt_r) {
  paste0(fmt(est), " (", fmt(lo), " – ", fmt(hi), ")")
}
fmt_ci_p <- function(est, lo, hi) paste0(fmt_p(est), " (", fmt_p(lo), " – ", fmt_p(hi), ")")
fmt_ci_n <- function(est, lo, hi) paste0(fmt_n(est), " (", fmt_n(lo), " – ", fmt_n(hi), ")")

compute_method_summary <- function(df, case_col, death_col, yld_col, yll_col, daly_col,
                                   method_name, pop_total, rr_value,
                                   morb_df = NULL, mort_df = NULL) {
  total_cases <- sum(df[[case_col]], na.rm = TRUE)
  total_deaths <- sum(df[[death_col]], na.rm = TRUE)
  total_yld <- sum(df[[yld_col]], na.rm = TRUE)
  total_yll <- sum(df[[yll_col]], na.rm = TRUE)
  total_dalys <- sum(df[[daly_col]], na.rm = TRUE)
  
  ci_cases <- poisson_ci(total_cases)
  ci_deaths <- poisson_ci(total_deaths)
  ci_dalys <- poisson_ci(round(total_dalys))
  ci_yll <- poisson_ci(round(total_yll))
  ci_yld <- poisson_ci(round(total_yld))
  
  cfr <- safe_div(total_deaths, total_cases + total_deaths) * 100
  crude_prev <- safe_div(total_cases, pop_total) * 1e5
  mortality_rate <- safe_div(total_deaths, pop_total) * 1e5
  seroprev <- safe_div(total_cases, pop_total) * 100
  daly_rate <- safe_div(total_dalys, pop_total) * 1e5
  yll_rate <- safe_div(total_yll, pop_total) * 1e5
  yld_rate <- safe_div(total_yld, pop_total) * 1e5
  
  prev_lo <- safe_div(ci_cases$lo, pop_total) * 1e5
  prev_hi <- safe_div(ci_cases$hi, pop_total) * 1e5
  mort_lo <- safe_div(ci_deaths$lo, pop_total) * 1e5
  mort_hi <- safe_div(ci_deaths$hi, pop_total) * 1e5
  sero_lo <- safe_div(ci_cases$lo, pop_total) * 100
  sero_hi <- safe_div(ci_cases$hi, pop_total) * 100
  daly_rate_lo <- safe_div(ci_dalys$lo, pop_total) * 1e5
  daly_rate_hi <- safe_div(ci_dalys$hi, pop_total) * 1e5
  yll_rate_lo <- safe_div(ci_yll$lo, pop_total) * 1e5
  yll_rate_hi <- safe_div(ci_yll$hi, pop_total) * 1e5
  yld_rate_lo <- safe_div(ci_yld$lo, pop_total) * 1e5
  yld_rate_hi <- safe_div(ci_yld$hi, pop_total) * 1e5
  cfr_lo <- safe_div(ci_deaths$lo, total_cases + total_deaths) * 100
  cfr_hi <- safe_div(ci_deaths$hi, total_cases + total_deaths) * 100
  paf <- levin_paf(total_cases, pop_total, rr_value)
  paf_lo <- levin_paf(ci_cases$lo, pop_total, rr_value)
  paf_hi <- levin_paf(ci_cases$hi, pop_total, rr_value)
  
  asr_prev <- asr_mort <- asr_prev_lo <- asr_prev_hi <- asr_mort_lo <- asr_mort_hi <- NA
  if (!is.null(morb_df) && !is.null(mort_df)) {
    tryCatch({
      age_prev <- morb_df %>%
        group_by(`Age years categorical`) %>%
        summarise(cases = sum(.data[[case_col]], na.rm = TRUE),
                  pop = sum(population_total, na.rm = TRUE), .groups = "drop")
      age_mort <- mort_df %>%
        group_by(`Age years categorical`) %>%
        summarise(deaths = sum(.data[[death_col]], na.rm = TRUE),
                  pop = sum(population_total, na.rm = TRUE), .groups = "drop")
      if (nrow(age_prev) > 0 && sum(age_prev$pop) > 0) {
        asr_prev <- compute_asr(age_prev, "cases", "pop", "Age years categorical")
        age_prev_ci <- age_prev %>%
          rowwise() %>%
          mutate(ci_lo = if (cases == 0) 0 else qchisq(0.025, 2 * cases) / 2,
                 ci_hi = if (cases == 0) qchisq(0.975, 2) / 2 else qchisq(0.975, 2 * (cases + 1)) / 2) %>%
          ungroup()
        asr_prev_lo <- compute_asr(age_prev_ci, "ci_lo", "pop", "Age years categorical")
        asr_prev_hi <- compute_asr(age_prev_ci, "ci_hi", "pop", "Age years categorical")
      }
      if (nrow(age_mort) > 0 && sum(age_mort$pop) > 0) {
        asr_mort <- compute_asr(age_mort, "deaths", "pop", "Age years categorical")
        age_mort_ci <- age_mort %>%
          rowwise() %>%
          mutate(ci_lo = if (deaths == 0) 0 else qchisq(0.025, 2 * deaths) / 2,
                 ci_hi = if (deaths == 0) qchisq(0.975, 2) / 2 else qchisq(0.975, 2 * (deaths + 1)) / 2) %>%
          ungroup()
        asr_mort_lo <- compute_asr(age_mort_ci, "ci_lo", "pop", "Age years categorical")
        asr_mort_hi <- compute_asr(age_mort_ci, "ci_hi", "pop", "Age years categorical")
      }
    }, error = function(e) {})
  }
  
  list(
    method = method_name,
    total_cases = total_cases,
    total_deaths = total_deaths,
    total_pop = pop_total,
    total_dalys = total_dalys,
    total_yll = total_yll,
    total_yld = total_yld,
    daly_rate = daly_rate,
    yll_rate = yll_rate,
    yld_rate = yld_rate,
    crude_prev = crude_prev,
    mortality_rate = mortality_rate,
    cfr = cfr,
    seroprev = seroprev,
    paf = paf,
    asr_prev = asr_prev,
    asr_mort = asr_mort,
    ci_cases_lo = ci_cases$lo,
    ci_cases_hi = ci_cases$hi,
    ci_deaths_lo = ci_deaths$lo,
    ci_deaths_hi = ci_deaths$hi,
    ci_dalys_lo = ci_dalys$lo,
    ci_dalys_hi = ci_dalys$hi,
    prev_lo = prev_lo,
    prev_hi = prev_hi,
    mort_lo = mort_lo,
    mort_hi = mort_hi,
    daly_rate_lo = daly_rate_lo,
    daly_rate_hi = daly_rate_hi,
    yll_rate_lo = yll_rate_lo,
    yll_rate_hi = yll_rate_hi,
    yld_rate_lo = yld_rate_lo,
    yld_rate_hi = yld_rate_hi,
    cfr_lo = cfr_lo,
    cfr_hi = cfr_hi,
    paf_lo = paf_lo,
    paf_hi = paf_hi,
    yll_ci_lo = ci_yll$lo,
    yll_ci_hi = ci_yll$hi,
    yld_ci_lo = ci_yld$lo,
    yld_ci_hi = ci_yld$hi,
    asr_prev_lo = asr_prev_lo,
    asr_prev_hi = asr_prev_hi,
    asr_mort_lo = asr_mort_lo,
    asr_mort_hi = asr_mort_hi,
    sero_lo = sero_lo,
    sero_hi = sero_hi
  )
}

extract_summary_row <- function(s) {
  tibble(
    Cases = fmt_ci_n(s$total_cases, s$ci_cases_lo, s$ci_cases_hi),
    Deaths = fmt_ci_n(s$total_deaths, s$ci_deaths_lo, s$ci_deaths_hi),
    DALYs = fmt_ci_n(s$total_dalys, s$ci_dalys_lo, s$ci_dalys_hi),
    YLL = fmt_ci_n(s$total_yll, s$yll_ci_lo, s$yll_ci_hi),
    YLD = fmt_ci_n(s$total_yld, s$yld_ci_lo, s$yld_ci_hi),
    `DALYs per 100k` = fmt_ci(s$daly_rate, s$daly_rate_lo, s$daly_rate_hi),
    `YLL per 100k` = fmt_ci(s$yll_rate, s$yll_rate_lo, s$yll_rate_hi),
    `YLD per 100k` = fmt_ci(s$yld_rate, s$yld_rate_lo, s$yld_rate_hi),
    Prevalence = fmt_ci(s$crude_prev, s$prev_lo, s$prev_hi),
    Mortality = fmt_ci(s$mortality_rate, s$mort_lo, s$mort_hi),
    CFR = fmt_ci_p(s$cfr, s$cfr_lo, s$cfr_hi),
    `ASR Prevalence` = fmt_ci(s$asr_prev, s$asr_prev_lo, s$asr_prev_hi),
    `ASR Mortality` = fmt_ci(s$asr_mort, s$asr_mort_lo, s$asr_mort_hi),
    Seroprevalence = fmt_ci_p(s$seroprev, s$sero_lo, s$sero_hi),
    PAF = fmt_ci_p(s$paf, s$paf_lo, s$paf_hi)
  )
}

## Disability weights for the diseases and 
# -----------------------------------------------------------------------------
# 4. Population data (KNBS life‑expectancy data) – reusing in‑memory object
# -----------------------------------------------------------------------------


population <- fread("https://warehouse.cema.africa/api/v2/dataset/life-expenctancy/CKmbjJIQYe0?fmt=csv" )
pop_lookup <- population %>%
  group_by(county, year_le, age_group, sex) %>%
  summarise(pop = sum(population, na.rm = TRUE), .groups = "drop") %>%
  mutate(
    county = ifelse(county == "Elgeyo-\\n Marakwet", "Elgeyo Marakwet", county),
    age_group = case_when(
      age_group %in% c("4-Jan", "Jan-4") ~ "1-4",
      age_group %in% c("9-May", "May-9") ~ "5-9",
      age_group %in% c("14-Oct", "Oct-14") ~ "10-14",
      TRUE ~ age_group
    )
  )

# -----------------------------------------------------------------------------
# 5. Prepare the main data frame (from DHIS2 M&M tracker)
# -----------------------------------------------------------------------------
df_dfs <- dfs_df %>%
  mutate(
    number = 1,
    `Organisation unit code` = as.character(`Organisation unit code`),
    `M&MCCoD  Reporting Mode` = ifelse(
      `M&MCCoD  Reporting Mode` %in% c("Mortality", "Bid", "Unknown"),
      "Mortality", "Morbidity"
    )
  ) %>%
  left_join(
    facilities_df %>%
      mutate(keph_level_name = ifelse(code == 13939, "Level 6", keph_level_name)),
    by = c("Organisation unit code" = "code")
  ) %>%
  mutate(
    `Age years categorical` = fix_age_groups(`Age years categorical`),
    county = fix_county_names(county)
  ) %>%
  filter(Year >= DISEASE_CONFIG$year_start & Year <= DISEASE_CONFIG$year_end) |>
  mutate(
    age_category = ifelse(`Age years` <= 12, "Child", "Adult")
  )

# -----------------------------------------------------------------------------
# 6. Extract AKI (GB60) and CKD (GB61 / QB63.0) records
# -----------------------------------------------------------------------------
aki_raw <- df_dfs %>%
  filter(grepl("gb60|1f40|ja43|ja24.1|xs65|ka60|5c70|1a40.0|ba03|5a14|ja25|ja41|ja24.2|1c62", Final_Code, ignore.case = TRUE)) |>
  mutate(
    raw_cases = number,
    condition_label = case_when(
      grepl("1f40", Final_Code, ignore.case = TRUE) ~ "Malaria due to Plasmodium falciparum",
      grepl("ja24", Final_Code, ignore.case = TRUE) ~ "Pre-eclampsia / severe gestational hypertension",
      grepl("ja43", Final_Code, ignore.case = TRUE) ~ "Postpartum haemorrhage",
      grepl("xs65", Final_Code, ignore.case = TRUE) ~ "Severe sepsis (adult)",
      grepl("ka60", Final_Code, ignore.case = TRUE) ~ "Sepsis of fetus or newborn",
      grepl("ba03", Final_Code, ignore.case = TRUE) ~ "Hypertensive crisis",
      grepl("5a14", Final_Code, ignore.case = TRUE) ~ "Diabetes mellitus",
      grepl("1a40.0", Final_Code, ignore.case = TRUE) ~ "Gastroenteritis or colitis (infectious origin)",
      grepl("5c70", Final_Code, ignore.case = TRUE) ~ "Volume depletion",
      grepl("ja25", Final_Code, ignore.case = TRUE) ~ "Eclampsia",
      grepl("ja41", Final_Code, ignore.case = TRUE) ~ "Antepartum haemorrhage",
      grepl("ja24.2", Final_Code, ignore.case = TRUE) ~ "HELLP",
      grepl("1c62", Final_Code, ignore.case = TRUE) ~ "HELLP",
      TRUE ~ "Acute kidney failure (AKI, directly coded)"
    ),
    proportion_applied = case_when(
      grepl("1f40", Final_Code, ignore.case = TRUE) ~ 0.590,
      grepl("ja24.1", Final_Code, ignore.case = TRUE) ~ 0.476,
     
      grepl("ja43", Final_Code, ignore.case = TRUE) ~ 0.256,
      grepl("xs65", Final_Code, ignore.case = TRUE) ~ 0.11,
      grepl("ka60", Final_Code, ignore.case = TRUE) ~ 0.361,
      grepl("ba03", Final_Code, ignore.case = TRUE) ~ 0.369,
      grepl("5a14", Final_Code, ignore.case = TRUE) ~ 0.13,
      grepl("1a40.0", Final_Code, ignore.case = TRUE) ~ 0.22,
      grepl("5c70", Final_Code, ignore.case = TRUE) ~ 0.07,
      grepl("ja25", Final_Code, ignore.case = TRUE) ~ 0.42,
      grepl("ja41", Final_Code, ignore.case = TRUE) ~ 0.128,
      grepl("ja24.2", Final_Code, ignore.case = TRUE) ~ 0.325,
      TRUE ~ 1
    ),
    number = case_when(
      grepl("1f40", Final_Code, ignore.case = TRUE) ~ coalesce(number * 0.590),
      grepl("ja24.1", Final_Code, ignore.case = TRUE) ~ coalesce(number * 0.476),
      grepl("ja43", Final_Code, ignore.case = TRUE) ~ coalesce(number * 0.256),
      grepl("xs65", Final_Code, ignore.case = TRUE) ~ coalesce(number * 0.11),
      grepl("ka60", Final_Code, ignore.case = TRUE) ~ coalesce(number * 0.10),
      grepl("ba03", Final_Code, ignore.case = TRUE) ~ coalesce(number * 0.03),
      grepl("5a14", Final_Code, ignore.case = TRUE) ~ coalesce(number * 0.13),
      grepl("1a40.0", Final_Code, ignore.case = TRUE) ~ coalesce(number * 0.08),
      grepl("5c70", Final_Code, ignore.case = TRUE) ~ coalesce(number * 0.07),
      grepl("ja25", Final_Code, ignore.case = TRUE) ~ coalesce(number * 0.42),
      grepl("ja41", Final_Code, ignore.case = TRUE) ~ coalesce(number * 0.128),
      grepl("ja24.2", Final_Code, ignore.case = TRUE) ~ coalesce(number * 0.325),
      
      TRUE ~ number
    )
  )




# ---- Proportion of each listed condition contributing to total AKI cases ----
aki_condition_attribution <- aki_raw %>%
  group_by(condition_label, proportion_applied) %>%
  summarise(
    raw_cases = sum(raw_cases, na.rm = TRUE),
    attributed_aki_cases = sum(number, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(
    pct_of_total_aki_cases = round(attributed_aki_cases / sum(attributed_aki_cases) * 100, 2)
  ) %>%
  arrange(desc(attributed_aki_cases)) %>%
  rename(
    Condition = condition_label,
    `Proportion Applied` = proportion_applied,
    `Raw Matched Cases` = raw_cases,
    `Attributed AKI Cases` = attributed_aki_cases,
    `% of Total AKI Cases` = pct_of_total_aki_cases
  )

cat("\n=== AKI case attribution by listed condition ===\n")
print(as.data.frame(aki_condition_attribution))

sum(aki_condition_attribution$`Attributed AKI Cases`)

# -----------------------------------------------------------------------------
# 6b. Distribute raw matched AKI cases across ALL counties and ages
#     (largest-remainder allocation: rows with no county/age reported are
#     redistributed proportionally to the known distribution, so nothing is
#     dropped and both breakdowns sum exactly to nrow(aki_raw) = 206,786)
# -----------------------------------------------------------------------------
allocate_largest_remainder <- function(counts, total) {
  shares <- counts / sum(counts)
  raw <- shares * total
  base <- floor(raw)
  remainder <- total - sum(base)
  frac <- raw - base
  if (remainder > 0) {
    idx <- order(-frac)[seq_len(remainder)]
    base[idx] <- base[idx] + 1
  }
  as.integer(base)
}

raw_total <- nrow(aki_raw)

county_distribution <- aki_raw %>%
  filter(!is.na(county)) %>%
  count(county, name = "Known Raw Cases") %>%
  mutate(`Distributed Raw Cases` = allocate_largest_remainder(`Known Raw Cases`, raw_total),
         `% of Total` = round(`Distributed Raw Cases` / raw_total * 100, 2)) %>%
  arrange(desc(`Distributed Raw Cases`)) %>%
  rename(County = county)

age_distribution <- aki_raw %>%
  filter(!is.na(age_category)) %>%
  count(age_category, name = "Known Raw Cases") %>%
  mutate(`Distributed Raw Cases` = allocate_largest_remainder(`Known Raw Cases`, raw_total),
         `% of Total` = round(`Distributed Raw Cases` / raw_total * 100, 2)) %>%
  arrange(desc(`Distributed Raw Cases`)) %>%
  rename(`Age Band` = age_category)

cat("\n=== Raw matched AKI cases distributed by county (sum =",
    sum(county_distribution$`Distributed Raw Cases`), "/", raw_total, ") ===\n")
print(as.data.frame(county_distribution))

cat("\n=== Raw matched AKI cases distributed by age band (sum =",
    sum(age_distribution$`Distributed Raw Cases`), "/", raw_total, ") ===\n")
print(as.data.frame(age_distribution))

# ---- Age category (Child <=12y / Adult >12y) tracked year-by-year, 2022-2025 ----
# Each year's known age_category counts are distributed up to that year's FULL raw
# row count (including its NA-age rows), so every year's subtotal reconciles
# exactly, and the grand total still reconciles to 206,786.
year_raw_totals <- aki_raw %>% count(Year, name = "year_raw_total")

age_by_year_distribution <- aki_raw %>%
  filter(!is.na(age_category)) %>%
  count(Year, age_category, name = "Known Raw Cases") %>%
  left_join(year_raw_totals, by = "Year") %>%
  group_by(Year) %>%
  mutate(`Distributed Raw Cases` = allocate_largest_remainder(`Known Raw Cases`, unique(year_raw_total))) %>%
  ungroup() %>%
  mutate(`% of Year Total` = round(`Distributed Raw Cases` / year_raw_total * 100, 2)) %>%
  arrange(Year, desc(`Distributed Raw Cases`)) %>%
  rename(`Age Band` = age_category) %>%
  dplyr::select(-year_raw_total)

cat("\n=== Raw matched AKI cases by year x age band (grand total =",
    sum(age_by_year_distribution$`Distributed Raw Cases`), "/", raw_total, ") ===\n")
print(as.data.frame(age_by_year_distribution))

# -----------------------------------------------------------------------------
# 7. Color brand palette (used for every chart below)
# -----------------------------------------------------------------------------
color_myne <- c(
  "#27aae1",
  "#fe7501",
  "#084887",
  "#efca08",
  "#497048",
  "#006d77"
)

# -----------------------------------------------------------------------------
# 8. Core burden analysis function (Unadjusted + Methods 1/1b/2/3/5, YLD/YLL/DALYs)
# -----------------------------------------------------------------------------
run_burden_analysis <- function(df, intervention_id) {

  group_vars <- c("county", "Year", "gender", "keph_level_name", "age_category",
                   "Age years categorical", "M&MCCoD  Reporting Mode")

  agg <- df %>%
    group_by(!!!syms(group_vars)) %>%
    summarise(cases = sum(number), .groups = "drop") %>%
    mutate(
      `M&MCCoD  Reporting Mode` = ifelse(
        `M&MCCoD  Reporting Mode` %in% c("Mortality", "Bid", "Unknown"),
        "Mortality", "Morbidity"
      )
    )

  strata_vars <- setdiff(group_vars, "keph_level_name")

  # M1: Facility weighting
  m1 <- agg %>%
    left_join(
      weightings %>% dplyr::select(county, `Keph level`, weights_by_facility),
      by = c("county", "keph_level_name" = "Keph level")
    ) %>%
    mutate(cases_weighted = round(safe_div(cases, weights_by_facility), 0)) %>%
    group_by(!!!syms(strata_vars)) %>%
    summarise(
      cases_total = sum(cases, na.rm = TRUE),
      estimated_cases_total = sum(cases_weighted, na.rm = TRUE),
      .groups = "drop"
    ) %>%
    left_join(
      pop_lookup,
      by = c("county", "Year" = "year_le",
             "Age years categorical" = "age_group", "gender" = "sex")
    )

  # M2: Catchment population
  m2 <- agg %>%
    left_join(
      weightings %>%
        dplyr::select(county, `Keph level`, weight_by_catchment_pop) %>%
        filter(!is.na(weight_by_catchment_pop)),
      by = c("county", "keph_level_name" = "Keph level")
    ) %>%
    mutate(cases_weighted = round(safe_div(cases, weight_by_catchment_pop), 0)) %>%
    group_by(!!!syms(strata_vars)) %>%
    summarise(
      cases_total = sum(cases, na.rm = TRUE),
      estimated_cases_total = sum(cases_weighted, na.rm = TRUE),
      .groups = "drop"
    ) %>%
    left_join(
      pop_lookup,
      by = c("county", "Year" = "year_le",
             "Age years categorical" = "age_group", "gender" = "sex")
    )

  # M3: Bed capacity
  m3 <- agg %>%
    left_join(
      weightings %>%
        dplyr::select(county, weght_by_bedcapacity) %>%
        filter(!is.na(weght_by_bedcapacity)),
      by = "county"
    ) %>%
    mutate(cases_weighted = round(safe_div(cases, weght_by_bedcapacity), 0)) %>%
    group_by(!!!syms(strata_vars)) %>%
    summarise(
      cases_total = sum(cases, na.rm = TRUE),
      estimated_cases_total = sum(cases_weighted, na.rm = TRUE),
      .groups = "drop"
    ) %>%
    left_join(
      pop_lookup,
      by = c("county", "Year" = "year_le",
             "Age years categorical" = "age_group", "gender" = "sex")
    )

  # M1b: Level 4-6 reporting rate
  m1b <- agg %>%
    left_join(
      weightings %>%
        dplyr::select(county, `weights by_level_4_6`) %>%
        filter(!is.na(`weights by_level_4_6`)),
      by = "county"
    ) %>%
    mutate(cases_weighted = round(safe_div(cases, `weights by_level_4_6`), 0)) %>%
    group_by(!!!syms(strata_vars)) %>%
    summarise(
      cases_total = sum(cases, na.rm = TRUE),
      estimated_cases_total = sum(cases_weighted, na.rm = TRUE),
      .groups = "drop"
    ) %>%
    left_join(
      pop_lookup,
      by = c("county", "Year" = "year_le",
             "Age years categorical" = "age_group", "gender" = "sex")
    ) %>%
    rename(level4_level6_method = estimated_cases_total)

  # M5: MOH 718 reporting rate
  m5 <- agg %>%
    left_join(
      moh_718_rate,
      by = c("Year" = "year", "county")
    ) %>%
    mutate(cases_weighted = round(safe_div(cases, rate1 / 100), 0)) %>%
    group_by(!!!syms(strata_vars)) %>%
    summarise(
      cases_total = sum(cases, na.rm = TRUE),
      estimated_cases_total = sum(cases_weighted, na.rm = TRUE),
      .groups = "drop"
    ) %>%
    left_join(
      pop_lookup,
      by = c("county", "Year" = "year_le",
             "Age years categorical" = "age_group", "gender" = "sex")
    ) %>%
    rename(MOH_718_reporting_rate = estimated_cases_total)

  join_cols <- intersect(
    names(m1),
    c("county", "Year", "gender", "Age years categorical",
      "M&MCCoD  Reporting Mode", "age_category")
  )

  combined <- m1 %>%
    left_join(
      m2 %>% dplyr::select(-cases_total, -pop) %>% rename(mtd2 = estimated_cases_total),
      by = join_cols
    ) %>%
    left_join(
      m3 %>% dplyr::select(-cases_total, -pop) %>% rename(mtd3 = estimated_cases_total),
      by = join_cols
    ) %>%
    left_join(
      m1b %>% dplyr::select(-cases_total, -pop),
      by = join_cols
    ) %>%
    left_join(
      m5 %>% dplyr::select(-cases_total, -pop),
      by = join_cols
    )

  dw_val <- DISEASE_CONFIG$aki$dw
  rr_val <- DISEASE_CONFIG$aki$rr

  # ---- Morbidity (YLD) ----
  morb <- combined %>%
    filter(`M&MCCoD  Reporting Mode` == "Morbidity") %>%
    group_by(county, Year, gender, `Age years categorical`, age_category) %>%
    summarise(
      population_total = sum(pop, na.rm = TRUE),
      cases_unadjusted = sum(cases_total, na.rm = TRUE),
      method1_cases = sum(estimated_cases_total, na.rm = TRUE),
      method2_cases = sum(mtd2, na.rm = TRUE),
      method3_cases = sum(mtd3, na.rm = TRUE),
      method1b_cases = sum(level4_level6_method, na.rm = TRUE),
      method5_cases = sum(MOH_718_reporting_rate, na.rm = TRUE),
      .groups = "drop"
    ) %>%
    mutate(
      prev_unadjusted = round(safe_div(cases_unadjusted, population_total) * 1e5, 3),
      prev_method1   = round(safe_div(method1_cases, population_total) * 1e5, 3),
      prev_method2   = round(safe_div(method2_cases, population_total) * 1e5, 3),
      prev_method3   = round(safe_div(method3_cases, population_total) * 1e5, 3),
      prev_method1b  = round(safe_div(method1b_cases, population_total) * 1e5, 3),
      prev_method5   = round(safe_div(method5_cases, population_total) * 1e5, 3),
      yld_unadjusted = cases_unadjusted * dw_val,
      yld_method1    = method1_cases * dw_val,
      yld_method2    = method2_cases * dw_val,
      yld_method3    = method3_cases * dw_val,
      yld_method1b   = method1b_cases * dw_val,
      yld_method5    = method5_cases * dw_val,
      yld_unadjusted_rate = prev_unadjusted * dw_val,
      yld_method1_rate    = prev_method1 * dw_val,
      yld_method2_rate    = prev_method2 * dw_val,
      yld_method3_rate    = prev_method3 * dw_val,
      yld_method1b_rate   = prev_method1b * dw_val,
      yld_method5_rate    = prev_method5 * dw_val
    )

  # ---- Mortality (YLL) ----
  life_exp <- population %>%
    mutate(
      age_group = case_when(
        age_group %in% c("4-Jan", "Jan-4") ~ "1-4",
        age_group %in% c("9-May", "May-9") ~ "5-9",
        age_group %in% c("14-Oct", "Oct-14") ~ "10-14",
        TRUE ~ age_group
      )
    ) %>%
    distinct(age_group, county, sex, year_le, .keep_all = TRUE)

  mort <- combined %>%
    filter(`M&MCCoD  Reporting Mode` == "Mortality") %>%
    group_by(county, Year, gender, `Age years categorical`, age_category) %>%
    summarise(
      deaths_unadjusted = sum(cases_total, na.rm = TRUE),
      deaths_method1 = sum(estimated_cases_total, na.rm = TRUE),
      deaths_method2 = sum(mtd2, na.rm = TRUE),
      deaths_method3 = sum(mtd3, na.rm = TRUE),
      deaths_method1b = sum(level4_level6_method, na.rm = TRUE),
      deaths_method5 = sum(MOH_718_reporting_rate, na.rm = TRUE),
      .groups = "drop"
    ) %>%
    left_join(
      life_exp,
      by = c("county", "gender" = "sex",
             "Age years categorical" = "age_group", "Year" = "year_le")
    ) %>%
    mutate(
      yll_unadjusted = deaths_unadjusted * life_expectancy,
      yll_method1    = deaths_method1 * life_expectancy,
      yll_method2    = deaths_method2 * life_expectancy,
      yll_method3    = deaths_method3 * life_expectancy,
      yll_method1b   = deaths_method1b * life_expectancy,
      yll_method5    = deaths_method5 * life_expectancy,
      yll_rate_unadjusted = safe_div(deaths_unadjusted, population) * 1e5 * life_expectancy,
      yll_rate_method1    = safe_div(deaths_method1, population) * 1e5 * life_expectancy,
      yll_rate_method2    = safe_div(deaths_method2, population) * 1e5 * life_expectancy,
      yll_rate_method3    = safe_div(deaths_method3, population) * 1e5 * life_expectancy,
      yll_rate_method1b   = safe_div(deaths_method1b, population) * 1e5 * life_expectancy,
      yll_rate_method5    = safe_div(deaths_method5, population) * 1e5 * life_expectancy
    ) %>%
    rename(population_total_mort = population)

  # ---- Complete dataset (DALYs) ----
  complete <- morb %>%
    full_join(
      mort,
      by = c("county", "Year", "gender", "Age years categorical", "age_category")
    ) %>%
    mutate(
      population_total = coalesce(population_total, population_total_mort)
    ) %>%
    dplyr::select(-population_total_mort) %>%
    mutate(
      across(where(is.numeric), ~ replace_na(.x, 0)),
      dalys_unadjusted = yll_unadjusted + yld_unadjusted,
      dalys_method1    = yll_method1 + yld_method1,
      dalys_method2    = yll_method2 + yld_method2,
      dalys_method3    = yll_method3 + yld_method3,
      dalys_method1b   = yll_method1b + yld_method1b,
      dalys_method5    = yll_method5 + yld_method5,
      daly_rate_unadjusted = yll_rate_unadjusted + yld_unadjusted_rate,
      daly_rate_method1    = yll_rate_method1 + yld_method1_rate,
      daly_rate_method2    = yll_rate_method2 + yld_method2_rate,
      daly_rate_method3    = yll_rate_method3 + yld_method3_rate,
      daly_rate_method1b   = yll_rate_method1b + yld_method1b_rate,
      daly_rate_method5    = yll_rate_method5 + yld_method5_rate
    ) %>%
    filter(!is.na(county)) %>%
    mutate(`Intervention No` = intervention_id)

  # ---- Summary statistics per method ----
  pop_total <- complete %>% pull(population_total) %>% sum(na.rm = TRUE)

  unadj <- compute_method_summary(complete, "cases_unadjusted", "deaths_unadjusted",
                                   "yld_unadjusted", "yll_unadjusted", "dalys_unadjusted",
                                   "Unadjusted", pop_total, rr_val, morb, mort)
  m1s <- compute_method_summary(complete, "method1_cases", "deaths_method1",
                                 "yld_method1", "yll_method1", "dalys_method1",
                                 "Method 1 (Facility)", pop_total, rr_val, morb, mort)
  m1bs <- compute_method_summary(complete, "method1b_cases", "deaths_method1b",
                                  "yld_method1b", "yll_method1b", "dalys_method1b",
                                  "Method 1b (Level 4-6)", pop_total, rr_val, morb, mort)
  m2s <- compute_method_summary(complete, "method2_cases", "deaths_method2",
                                 "yld_method2", "yll_method2", "dalys_method2",
                                 "Method 2 (Catchment)", pop_total, rr_val, morb, mort)
  m3s <- compute_method_summary(complete, "method3_cases", "deaths_method3",
                                 "yld_method3", "yll_method3", "dalys_method3",
                                 "Method 3 (Bed capacity)", pop_total, rr_val, morb, mort)
  m5s <- compute_method_summary(complete, "method5_cases", "deaths_method5",
                                 "yld_method5", "yll_method5", "dalys_method5",
                                 "Method 5 (MOH 718)", pop_total, rr_val, morb, mort)

  summary_rows <- bind_rows(
    extract_summary_row(unadj) %>% mutate(Method = "Unadjusted"),
    extract_summary_row(m1s)  %>% mutate(Method = "Method 1 (Facility)"),
    extract_summary_row(m1bs) %>% mutate(Method = "Method 1b (Level 4-6)"),
    extract_summary_row(m2s)  %>% mutate(Method = "Method 2 (Catchment)"),
    extract_summary_row(m3s)  %>% mutate(Method = "Method 3 (Bed capacity)"),
    extract_summary_row(m5s)  %>% mutate(Method = "Method 5 (MOH 718)")
  ) %>%
    mutate(`Intervention No` = intervention_id) %>%
    dplyr::select(`Intervention No`, Method, everything())

  # ---- National / annual / county summaries ----
  national <- complete %>%
    filter(!is.na(gender), !is.na(`Age years categorical`)) %>%
    group_by(Year, gender, `Age years categorical`, age_category) %>%
    summarise(
      population_total = sum(population_total, na.rm = TRUE),
      cases_unadjusted = sum(cases_unadjusted, na.rm = TRUE),
      deaths_unadjusted = sum(deaths_unadjusted, na.rm = TRUE),
      dalys_unadjusted = round(sum(dalys_unadjusted, na.rm = TRUE), 2),
      dalys_method1 = round(sum(dalys_method1, na.rm = TRUE), 2),
      dalys_method2 = round(sum(dalys_method2, na.rm = TRUE), 2),
      dalys_method3 = round(sum(dalys_method3, na.rm = TRUE), 2),
      dalys_method1b = round(sum(dalys_method1b, na.rm = TRUE), 2),
      dalys_method5 = round(sum(dalys_method5, na.rm = TRUE), 2),
      .groups = "drop"
    ) %>%
    mutate(`Intervention No` = intervention_id)

  annual <- national %>%
    group_by(Year) %>%
    summarise(
      population = sum(population_total),
      cases = sum(cases_unadjusted),
      deaths = sum(deaths_unadjusted),
      dalys_unadjusted = round(sum(dalys_unadjusted), 2),
      dalys_method1 = round(sum(dalys_method1), 2),
      dalys_method2 = round(sum(dalys_method2), 2),
      dalys_method3 = round(sum(dalys_method3), 2),
      dalys_method1b = round(sum(dalys_method1b), 2),
      dalys_method5 = round(sum(dalys_method5), 2),
      .groups = "drop"
    ) %>%
    mutate(`Intervention No` = intervention_id)

  county <- complete %>%
    group_by(county) %>%
    summarise(
      Population = sum(population_total, na.rm = TRUE),
      Cases = sum(cases_unadjusted, na.rm = TRUE),
      Deaths = sum(deaths_unadjusted, na.rm = TRUE),
      DALYs = round(sum(dalys_unadjusted, na.rm = TRUE), 2),
      .groups = "drop"
    ) %>%
    arrange(desc(DALYs)) %>%
    mutate(`Intervention No` = intervention_id)

  age_band_summary <- complete %>%
    group_by(age_category) %>%
    summarise(
      Cases = sum(cases_unadjusted, na.rm = TRUE),
      Deaths = sum(deaths_unadjusted, na.rm = TRUE),
      DALYs = round(sum(dalys_unadjusted, na.rm = TRUE), 2),
      .groups = "drop"
    ) %>%
    mutate(`Intervention No` = intervention_id)

  list(
    complete = complete,
    national = national,
    annual = annual,
    county = county,
    summary = summary_rows,
    age_band = age_band_summary,
    pop_total = pop_total
  )
}

# -----------------------------------------------------------------------------
# 9. Plotting function (standard trend/method/age plots + dialysis modality
#    supplementary panel from KHIS tracker + SHA claims data, Jul 2025-Jun 2026)
# -----------------------------------------------------------------------------
generate_plots <- function(results, out_dir, intervention_id) {

  # 1. Time series (Cases / Deaths / DALYs by year, unadjusted)
  ts_data <- results$annual %>%
    dplyr::select(Year, cases, deaths, dalys_unadjusted) %>%
    pivot_longer(cols = c(cases, deaths, dalys_unadjusted),
                 names_to = "Metric", values_to = "Count") %>%
    mutate(Metric = case_when(
      Metric == "cases" ~ "Cases",
      Metric == "deaths" ~ "Deaths",
      TRUE ~ "DALYs"
    ))

  p1 <- ggplot(ts_data, aes(x = Year, y = Count, color = Metric, group = Metric)) +
    geom_line(linewidth = 1.2) +
    geom_point(size = 2.5) +
    scale_color_manual(values = color_myne[c(1, 2, 3)]) +
    scale_y_continuous(labels = comma) +
    labs(title = "Acute Kidney Injury Burden Trends (Unadjusted)", x = "Year", y = "Count") +
    theme_minimal() +
    theme(legend.position = "bottom")

  ggsave(file.path(out_dir, "1_Time_Series.png"), p1, width = 8, height = 5, dpi = 300)

  # 2. Method comparison (DALYs by adjustment method, latest year)
  latest <- max(results$annual$Year)

  method_comp <- results$annual %>%
    filter(Year == latest) %>%
    dplyr::select(starts_with("dalys")) %>%
    pivot_longer(everything(), names_to = "Method", values_to = "DALYs") %>%
    mutate(Method = str_replace(Method, "dalys_", ""))

  p2 <- ggplot(method_comp, aes(x = reorder(Method, -DALYs), y = DALYs, fill = Method)) +
    geom_col() +
    geom_text(aes(label = comma(DALYs)), vjust = -0.3, size = 3) +
    scale_fill_manual(values = color_myne) +
    scale_y_continuous(labels = comma) +
    labs(title = paste0("DALYs by Method (", latest, ")"), x = "Method", y = "DALYs") +
    theme_minimal() +
    theme(legend.position = "none", axis.text.x = element_text(angle = 45, hjust = 1))

  ggsave(file.path(out_dir, "2_Method_Comparison.png"), p2, width = 8, height = 5, dpi = 300)

  # 3. Age band distribution (Child <=12y, Adult >12y)
  p3 <- ggplot(results$age_band, aes(x = age_category, y = Cases, fill = age_category)) +
    geom_col() +
    geom_text(aes(label = comma(Cases)), vjust = -0.3, size = 3.5) +
    scale_fill_manual(values = color_myne[c(1, 2)]) +
    scale_y_continuous(labels = comma) +
    labs(title = "Age Band Distribution (Child <=12y, Adult >12y)", x = "Age Band", y = "Cases") +
    theme_minimal() +
    theme(legend.position = "none")

  ggsave(file.path(out_dir, "3_Age_Distribution.png"), p3, width = 6, height = 5, dpi = 300)

  # 4. Dialysis modality supplementary panel (KHIS tracker + SHA claims,
  #    Jul 2025-Jun 2026 - not part of the DHIS2 M&M tracker, entered manually)
  modality_breakdown <- tribble(
    ~modality,             ~age_group,          ~annual,
    "Haemodialysis",       "Child (<13 yrs)",     3865,
    "Haemodialysis",       "Adult (13+ yrs)",    42371,
    "Peritoneal Dialysis", "Child (<13 yrs)",       17,
    "Peritoneal Dialysis", "Adult (13+ yrs)",      201
  )

  p4a <- ggplot(modality_breakdown, aes(x = age_group, y = annual, fill = age_group)) +
    geom_col(width = 0.6) +
    geom_text(aes(label = comma(annual)), vjust = -0.4, size = 3.6, fontface = "bold") +
    facet_wrap(~modality, scales = "free_y") +
    scale_fill_manual(values = color_myne[c(1, 2)]) +
    scale_y_continuous(labels = comma, expand = expansion(mult = c(0, 0.18))) +
    labs(title = "Annual Patients by Dialysis Modality and Age",
         subtitle = "SHA claims data, July 2025 - June 2026", x = NULL, y = "Annual patients") +
    theme_minimal(base_size = 11) +
    theme(legend.position = "none", strip.text = element_text(face = "bold"),
          panel.grid.minor = element_blank(), panel.grid.major.x = element_blank())

  modality_comp <- tibble(
    modality = c("Haemodialysis", "Peritoneal Dialysis", "Renal Transplant"),
    pct = c(99.12, 0.46, 0.11)
  ) %>%
    mutate(modality = factor(modality, levels = modality),
           ymax = cumsum(pct), ymin = lag(ymax, default = 0),
           label_pos = (ymax + ymin) / 2, label = paste0(modality, "\n", pct, "%"))

  p4b <- ggplot(modality_comp, aes(ymax = ymax, ymin = ymin, xmax = 4, xmin = 3, fill = modality)) +
    geom_rect(color = "white") +
    coord_polar(theta = "y") +
    xlim(c(1.5, 4)) +
    scale_fill_manual(values = color_myne[c(1, 2, 3)]) +
    labs(title = "Treatment Modality Share (SHA claims)", fill = NULL) +
    geom_text(data = modality_comp %>% filter(pct >= 1),
              aes(x = 3.5, y = label_pos, label = label),
              inherit.aes = FALSE, size = 3.4, fontface = "bold", color = "white") +
    theme_void(base_size = 11) +
    theme(plot.title = element_text(face = "bold", hjust = 0.5), legend.position = "bottom")

  ggsave(file.path(out_dir, "4a_Dialysis_Modality_Bars.png"), p4a, width = 9, height = 5.5, dpi = 300)
  ggsave(file.path(out_dir, "4b_Dialysis_Modality_Share.png"), p4b, width = 6, height = 6.5, dpi = 300)

  # 5. Combined overview
  combined <- wrap_plots(list(p1, p2, p3, p4a), ncol = 2) +
    plot_annotation(
      title = "Acute Kidney Injury Overview",
      subtitle = paste("Intervention:", intervention_id)
    )

  ggsave(file.path(out_dir, "Combined_Overview.png"), combined, width = 14, height = 10, dpi = 300)
}

# -----------------------------------------------------------------------------
# 10. Excel export
# -----------------------------------------------------------------------------
header_style <- createStyle(
  fgFill = "#1A3C5E", fontColour = "#FFFFFF", textDecoration = "bold",
  halign = "center", valign = "center", border = "Bottom",
  fontSize = 11, fontName = "Calibri", wrapText = TRUE
)

write_sheet <- function(wb, sheet_name, data_df) {
  addWorksheet(wb, sheetName = sheet_name, gridLines = FALSE)
  writeDataTable(wb, sheet = sheet_name, x = data_df, startRow = 1,
                 tableStyle = "TableStyleMedium2", headerStyle = header_style,
                 withFilter = TRUE, bandedRows = TRUE)
  setColWidths(wb, sheet_name, cols = seq_along(names(data_df)), widths = "auto")
  freezePane(wb, sheet_name, firstRow = TRUE)
}

save_intervention_excel <- function(results, intervention_id, out_dir,
                                     condition_attribution, summary_by_condition,
                                     county_distribution, age_distribution,
                                     age_by_year_distribution) {
  wb <- createWorkbook()
  write_sheet(wb, "Complete", results$complete)
  write_sheet(wb, "National", results$national)
  write_sheet(wb, "Annual", results$annual)
  write_sheet(wb, "County", results$county)
  write_sheet(wb, "Summary_by_Method", results$summary)
  write_sheet(wb, "Summary_by_Method_by_Condition", summary_by_condition)
  write_sheet(wb, "Age_Band", results$age_band)
  write_sheet(wb, "Condition_Attribution", condition_attribution)
  write_sheet(wb, "County_Raw_Distribution", county_distribution)
  write_sheet(wb, "Age_Raw_Distribution", age_distribution)
  write_sheet(wb, "Age_Raw_Distribution_by_Year", age_by_year_distribution)

  target_pop <- results$annual %>%
    dplyr::select(Year, population) %>%
    mutate(Year = as.character(Year)) %>%
    bind_rows(
      tibble(Year = paste0("Mean (", DISEASE_CONFIG$year_start, "-", DISEASE_CONFIG$year_end, ")"),
             population = round(mean(results$annual$population, na.rm = TRUE), 0)),
      tibble(Year = paste0("Total (", DISEASE_CONFIG$year_start, "-", DISEASE_CONFIG$year_end, ")"),
             population = round(sum(results$annual$population, na.rm = TRUE), 0))
    ) %>%
    mutate(population = as.integer(population))
  write_sheet(wb, "Target_Population", target_pop)

  metadata <- tibble(
    Parameter = c("Disease", "ICD-11", "Intervention ID", "Time Period", "Age Definition",
                  "Disability Weight", "Relative Risk", "Target Population Source"),
    Value = c(
      DISEASE_CONFIG$aki$label,
      DISEASE_CONFIG$aki$icd11,
      intervention_id,
      paste(DISEASE_CONFIG$year_start, "-", DISEASE_CONFIG$year_end),
      "Child <=12y, Adult >12y",
      paste0(DISEASE_CONFIG$aki$dw, " (", DISEASE_CONFIG$aki$dw_source, ")"),
      DISEASE_CONFIG$aki$rr,
      "Estimated from DHIS2 M&M tracker (KNBS life-expectancy warehouse dataset)."
    )
  )
  write_sheet(wb, "Metadata", metadata)

  saveWorkbook(wb, file = file.path(out_dir, paste0(intervention_id, "_AKI_Burden.xlsx")), overwrite = TRUE)
}

# =============================================================================
# 11. MAIN EXECUTION
# =============================================================================
intervention_id <- "INTERV-2026-03-04-0001"
cat("\nProcessing intervention:", intervention_id, "\n")

# ---- Run burden analysis (overall AKI, all listed conditions combined) ----
results <- run_burden_analysis(df = aki_raw, intervention_id = intervention_id)

# ---- Same burden analysis, run separately for each listed condition ----
cat("\nComputing Summary_by_Method for each listed condition...\n")
aki_conditions <- sort(unique(aki_raw$condition_label))
aki_summary_by_condition <- map_dfr(aki_conditions, function(cond) {
  sub_results <- run_burden_analysis(
    df = aki_raw %>% filter(condition_label == cond),
    intervention_id = intervention_id
  )
  sub_results$summary %>% mutate(Condition = cond, .after = `Intervention No`)
})

# ---- Create output directories ----
out_dir <- file.path("Outputs", "Interventions", intervention_id)
if (!dir.exists(out_dir)) dir.create(out_dir, recursive = TRUE)
plots_dir <- file.path(out_dir, "Plots")
if (!dir.exists(plots_dir)) dir.create(plots_dir, recursive = TRUE)

# ---- Generate plots ----
generate_plots(results, plots_dir, intervention_id)

# ---- Save Excel workbook ----
save_intervention_excel(results, intervention_id, out_dir,
                        condition_attribution = aki_condition_attribution,
                        summary_by_condition = aki_summary_by_condition,
                        county_distribution = county_distribution,
                        age_distribution = age_distribution,
                        age_by_year_distribution = age_by_year_distribution)

cat("Output saved to", out_dir, "\n")
cat("\n==================== DONE ====================\n")

