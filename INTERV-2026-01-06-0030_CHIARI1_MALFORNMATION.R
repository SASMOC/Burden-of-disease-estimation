# =============================================================================
# CHIARI MALFORMATION (TYPE I & II) - BURDEN OF DISEASE ANALYSIS
# =============================================================================
# DISEASE: Chiari Malformation (Type I: la07.4, Type II: LA07.4)
# ICD-11: la07.4 (Chiari I Malformation), LA07.4 (Chiari II Malformation)
# DISABILITY WEIGHT: 0.067 (GBD 2019 - Congenital Neurological Disorders)
# RR FOR MORTALITY: 2.0 (GBD 2019)
# DATA SOURCE: DHIS2 M&M Tracker only (NO KHIS Aggregate)
# METHODS: M0 (Unadjusted), M1 (Facility), M2 (Catchment), M3 (Bed Capacity),
#          M1b (Level 4-6), M5 (MOH 718)
# =============================================================================

# -----------------------------------------------------------------------------
# 0. ENVIRONMENT SETUP & DEPENDENCIES
# -----------------------------------------------------------------------------

rm(list = ls())
gc()

# Load required libraries
required_packages <- c(
  "tidyverse", "openxlsx", "lubridate", "janitor", 
  "scales", "knitr", "kableExtra", "ggplot2", "patchwork",
  "stringr", "here"
)

for (pkg in required_packages) {
  if (!require(pkg, character.only = TRUE)) {
    install.packages(pkg, dependencies = TRUE)
    library(pkg, character.only = TRUE)
  }
}

# Set options
options(
  scipen = 999,
  digits = 4,
  stringsAsFactors = FALSE,
  width = 120
)

# -----------------------------------------------------------------------------
# 1. SOURCE MASTER CLEANING PIPELINE
# -----------------------------------------------------------------------------

source("master_cleaning.R")

# -----------------------------------------------------------------------------
# 2. DISEASE-SPECIFIC CONSTANTS
# -----------------------------------------------------------------------------

DISEASE_CONFIG <- list(
  code_pattern = "la07.4",
  label = "Chiari 1 Malformation (Type I1)",
  icd11 = "LA07 (Chiari II)",
  dw = 0.067,
  rr = 2.0,
  year_start = 2022,
  year_end = 2025,
  dw_source = "GBD 2019 — Congenital Neurological Disorders",
  rr_source = "GBD 2019",
  methods = c("Unadjusted", "M1_Facility", "M2_Catchment", 
              "M3_BedCapacity", "M1b_Level4-6", "M5_MOH718"),
  types = c("Chiari II (la07.4)")
)

# Output configuration
OUTPUT_CONFIG <- list(
  dir = "Outputs",
  prefix = "ChiariII_Malformation_Burden_of_Disease",
  date_stamp = format(Sys.Date(), "%Y%m%d")
)

# Create output directory
if (!dir.exists(OUTPUT_CONFIG$dir)) {
  dir.create(OUTPUT_CONFIG$dir, recursive = TRUE)
}

OUTPUT_FILE <- file.path(
  OUTPUT_CONFIG$dir,
  paste0(OUTPUT_CONFIG$prefix, "_", OUTPUT_CONFIG$date_stamp, ".xlsx")
)

# -----------------------------------------------------------------------------
# 3. HELPER FUNCTIONS
# -----------------------------------------------------------------------------

#' Safe Division - Handles NA/zero denominators
safe_div <- function(num, den) {
  ifelse(is.na(den) | den == 0, 0, num / den)
}

#' Exact Poisson 95% Confidence Intervals
poisson_ci <- function(n, alpha = 0.05) {
  if (n == 0) {
    return(list(lo = 0, hi = qchisq(1 - alpha, 2) / 2))
  }
  list(
    lo = qchisq(alpha / 2, 2 * n) / 2,
    hi = qchisq(1 - alpha / 2, 2 * (n + 1)) / 2
  )
}

#' Levin's Population Attributable Fraction
levin_paf <- function(cases, pop, rr) {
  p <- safe_div(cases, pop)
  safe_div(p * (rr - 1), p * (rr - 1) + 1) * 100
}

#' Direct Age-Standardized Rate
compute_asr <- function(data, event_col, pop_col, age_col) {
  data %>%
    filter(
      !is.na(.data[[age_col]]),
      !is.na(.data[[pop_col]]),
      .data[[pop_col]] > 0
    ) %>%
    mutate(
      std_weight = safe_div(.data[[pop_col]], sum(.data[[pop_col]], na.rm = TRUE)),
      age_spec_rate = safe_div(.data[[event_col]], .data[[pop_col]]) * 1e5,
      weighted_rate = age_spec_rate * std_weight
    ) %>%
    summarise(asr = sum(weighted_rate, na.rm = TRUE)) %>%
    pull(asr)
}

#' Formatting Helpers
fmt_n <- function(x) formatC(round(x, 0), format = "f", digits = 0, big.mark = ",")
fmt_r <- function(x) formatC(round(x, 2), format = "f", digits = 2)
fmt_p <- function(x) paste0(formatC(round(x, 2), format = "f", digits = 2), "%")
fmt_ci <- function(est, lo, hi, fmt = fmt_r) {
  paste0(fmt(est), " (", fmt(lo), " – ", fmt(hi), ")")
}
fmt_ci_p <- function(est, lo, hi) {
  paste0(fmt_p(est), " (", fmt_p(lo), " – ", fmt_p(hi), ")")
}
fmt_ci_n <- function(est, lo, hi) {
  paste0(fmt_n(est), " (", fmt_n(lo), " – ", fmt_n(hi), ")")
}

#' Extract formatted summary row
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

# -----------------------------------------------------------------------------
# 4. POPULATION LOOKUP
# -----------------------------------------------------------------------------

# Shared population lookup
pop_lookup <- population %>%
  group_by(county, year_le, age_group, sex) %>%
  summarise(pop = sum(population, na.rm = TRUE), .groups = "drop") %>%
  mutate(
    county = case_when(
      county == "Elgeyo-\n Marakwet" ~ "Elgeyo Marakwet",
      TRUE ~ county
    )
  )

# Shared join keys
STRATA_KEYS <- c("county", "Year", "gender", "Age years categorical",
                 "M&MCCoD  Reporting Mode")

POP_KEYS <- c(
  "county",
  "Year" = "year_le",
  "Age years categorical" = "age_group",
  "gender" = "sex"
)

# -----------------------------------------------------------------------------
# 5. DATA PREPARATION - CHIARI MALFORMATION RECORDS
# -----------------------------------------------------------------------------

cat("\n", rep("=", 100), "\n", sep = "")
cat("CHIARI MALFORMATION (TYPE I & II) - BURDEN OF DISEASE ANALYSIS\n")
cat(rep("=", 100), "\n\n", sep = "")

cat("[1] Extracting Chiari Malformation records from DHIS2...\n")

# Create standardized dataframe
df_dfs <- dfs_df %>%
  mutate(
    number = 1,
    `Organisation unit code` = as.character(`Organisation unit code`),
    `M&MCCoD  Reporting Mode` = case_when(
      `M&MCCoD  Reporting Mode` %in% c("Mortality", "Bid", "Unknown") ~ "Mortality",
      TRUE ~ `M&MCCoD  Reporting Mode`
    )
  ) %>%
  left_join(
    facilities_df %>%
      mutate(keph_level_name = case_when(
        code == 13939 ~ "Level 6",
        TRUE ~ keph_level_name
      )),
    by = c("Organisation unit code" = "code")
  ) %>%
  mutate(
    `Age years categorical` = fix_age_groups(`Age years categorical`),
    county = fix_county_names(county)
  )

# Extract Chiari records
chiari_raw <- df_dfs %>%
  filter(grepl(DISEASE_CONFIG$code_pattern, Final_Code, ignore.case = TRUE)) %>%
  mutate(
    `Organisation unit code` = as.character(`Organisation unit code`),
    # Classify Chiari type based on ICD code
    chiari_type = case_when(
      grepl("la07.4", Final_Code, ignore.case = TRUE) ~ "Chiari II (LA07.4)",
      TRUE ~ "Other Chiari"
    )
  ) %>%
  left_join(
    facilities_df %>%
      mutate(keph_level_name = case_when(
        code == 13939 ~ "Level 6",
        TRUE ~ keph_level_name
      )),
    by = c("Organisation unit code" = "code")
  ) %>%
  mutate(
    `Age years categorical` = fix_age_groups(`Age years categorical`),
    county = fix_county_names(county.x)
  ) %>%
  filter(
    Year >= DISEASE_CONFIG$year_start,
    Year <= DISEASE_CONFIG$year_end
  )|>
  rename( keph_level_name=keph_level_name.x)

cat("   Records found:", nrow(chiari_raw), "\n")

# Display breakdown by Chiari type
cat("\n[2] Breakdown by Chiari type:\n")
chiari_raw %>%
  group_by(chiari_type) %>%
  summarise(Count = n(), .groups = "drop") %>%
  print()

# Display age distribution
cat("\n[3] Age distribution:\n")
chiari_raw %>%
  group_by(`Age years categorical`) %>%
  summarise(Count = n(), .groups = "drop") %>%
  print()

# Display gender distribution
cat("\n[4] Gender distribution:\n")
chiari_raw %>%
  group_by(gender) %>%
  summarise(Count = n(), .groups = "drop") %>%
  print()

# -----------------------------------------------------------------------------
# 6. CASE ESTIMATION METHODS
# -----------------------------------------------------------------------------

cat("\n[5] Computing case estimates using all methods...\n")

# Helper to aggregate cases
aggregate_cases <- function(df) {
  df %>%
    group_by(county, Year, gender, keph_level_name,
             `Age years categorical`, `M&MCCoD  Reporting Mode`) %>%
    summarise(cases = sum(number), .groups = "drop") %>%
    mutate(
      `M&MCCoD  Reporting Mode` = case_when(
        `M&MCCoD  Reporting Mode` %in% c("Mortality", "Bid", "Unknown") ~ "Mortality",
        TRUE ~ `M&MCCoD  Reporting Mode`
      )
    )
}

# 6a. Method 1 - Facility weighting
mtd1 <- chiari_raw %>%
  aggregate_cases() %>%
  left_join(
    weightings %>% dplyr::select(county, `Keph level`, weights_by_facility),
    by = c("county", "keph_level_name" = "Keph level")
  ) %>%
  mutate(cases_weighted = round(safe_div(cases, weights_by_facility), 0)) %>%
  group_by(county, gender, `Age years categorical`, Year, `M&MCCoD  Reporting Mode`) %>%
  summarise(
    cases_total = sum(cases, na.rm = TRUE),
    estimated_cases_total = sum(cases_weighted, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  left_join(pop_lookup, by = POP_KEYS)

# 6b. Method 2 - Catchment population
mtd2 <- chiari_raw %>%
  aggregate_cases() %>%
  left_join(
    weightings %>%
      dplyr::select(county, `Keph level`, weight_by_catchment_pop) %>%
      filter(!is.na(weight_by_catchment_pop)),
    by = c("county", "keph_level_name" = "Keph level")
  ) %>%
  mutate(cases_weighted = round(safe_div(cases, weight_by_catchment_pop), 0)) %>%
  group_by(county, gender, `Age years categorical`, Year, `M&MCCoD  Reporting Mode`) %>%
  summarise(
    cases_total = sum(cases, na.rm = TRUE),
    estimated_cases_total = sum(cases_weighted, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  left_join(pop_lookup, by = POP_KEYS)

# 6c. Method 3 - Bed capacity
mtd3 <- chiari_raw %>%
  aggregate_cases() %>%
  left_join(
    weightings %>%
      dplyr::select(county, weght_by_bedcapacity) %>%
      filter(!is.na(weght_by_bedcapacity)),
    by = "county"
  ) %>%
  mutate(cases_weighted = round(safe_div(cases, weght_by_bedcapacity), 0)) %>%
  group_by(county, gender, `Age years categorical`, Year, `M&MCCoD  Reporting Mode`) %>%
  summarise(
    cases_total = sum(cases, na.rm = TRUE),
    estimated_cases_total = sum(cases_weighted, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  left_join(pop_lookup, by = POP_KEYS)

# 6d. Method 1b - Level 4-6 reporting rate
mtd1b <- chiari_raw %>%
  aggregate_cases() %>%
  left_join(
    weightings %>%
      dplyr::select(county, `weights by_level_4_6`) %>%
      filter(!is.na(`weights by_level_4_6`)),
    by = "county"
  ) %>%
  mutate(cases_weighted = round(safe_div(cases, `weights by_level_4_6`), 0)) %>%
  group_by(county, gender, `Age years categorical`, Year, `M&MCCoD  Reporting Mode`) %>%
  summarise(
    cases_total = sum(cases, na.rm = TRUE),
    estimated_cases_total = sum(cases_weighted, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  left_join(pop_lookup, by = POP_KEYS) %>%
  rename(level4_level6_method = estimated_cases_total)

# 6e. Method 5 - MOH 718 reporting rate
mtd5 <- chiari_raw %>%
  aggregate_cases() %>%
  left_join(
    moh_718_rate,
    by = c("Year" = "year", "county")
  ) %>%
  mutate(cases_weighted = round(safe_div(cases, rate1 / 100), 0)) %>%
  group_by(county, gender, `Age years categorical`, Year, `M&MCCoD  Reporting Mode`) %>%
  summarise(
    cases_total = sum(cases, na.rm = TRUE),
    estimated_cases_total = sum(cases_weighted, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  left_join(pop_lookup, by = POP_KEYS) %>%
  rename(MOH_718_reporting_rate = estimated_cases_total)

# 6f. Combine all methods
combined_data <- mtd1 %>%
  left_join(
    mtd2 %>% dplyr::select(-cases_total, -pop) %>% rename(mtd2 = estimated_cases_total),
    by = STRATA_KEYS
  ) %>%
  left_join(
    mtd3 %>% dplyr::select(-cases_total, -pop) %>% rename(mtd3 = estimated_cases_total),
    by = STRATA_KEYS
  ) %>%
  left_join(
    mtd1b %>% dplyr::select(-cases_total, -pop),
    by = STRATA_KEYS
  ) %>%
  left_join(
    mtd5 %>% dplyr::select(-cases_total, -pop),
    by = STRATA_KEYS
  )

# 6g. Annual totals by method
cat("\n[6] Annual case totals by method:\n")
combined_data %>%
  group_by(Year) %>%
  summarise(
    Unadjusted = sum(cases_total, na.rm = TRUE),
    Method1 = sum(estimated_cases_total, na.rm = TRUE),
    Method2 = sum(mtd2, na.rm = TRUE),
    Method3 = sum(mtd3, na.rm = TRUE),
    Method1b = sum(level4_level6_method, na.rm = TRUE),
    Method5 = sum(MOH_718_reporting_rate, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  print()

# -----------------------------------------------------------------------------
# 7. MORBIDITY ANALYSIS (YLD)
# -----------------------------------------------------------------------------

cat("\n[7] Computing morbidity (YLD)...\n")

morbidity_data <- combined_data %>%
  filter(`M&MCCoD  Reporting Mode` == "Morbidity") %>%
  group_by(county, Year, gender, `Age years categorical`) %>%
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
    # Prevalence rates (per 100,000)
    prev_unadjusted = round(safe_div(cases_unadjusted, population_total) * 1e5, 3),
    prev_method1 = round(safe_div(method1_cases, population_total) * 1e5, 3),
    prev_method2 = round(safe_div(method2_cases, population_total) * 1e5, 3),
    prev_method3 = round(safe_div(method3_cases, population_total) * 1e5, 3),
    prev_method1b = round(safe_div(method1b_cases, population_total) * 1e5, 3),
    prev_method5 = round(safe_div(method5_cases, population_total) * 1e5, 3),
    
    # YLD = Prevalence × Disability Weight
    yld_unadjusted = prev_unadjusted * DISEASE_CONFIG$dw,
    yld_method1 = prev_method1 * DISEASE_CONFIG$dw,
    yld_method2 = prev_method2 * DISEASE_CONFIG$dw,
    yld_method3 = prev_method3 * DISEASE_CONFIG$dw,
    yld_method1b = prev_method1b * DISEASE_CONFIG$dw,
    yld_method5 = prev_method5 * DISEASE_CONFIG$dw
  )

# -----------------------------------------------------------------------------
# 8. MORTALITY ANALYSIS (YLL)
# -----------------------------------------------------------------------------

cat("\n[8] Computing mortality (YLL)...\n")

mortality_data <- combined_data %>%
  filter(`M&MCCoD  Reporting Mode` == "Mortality") %>%
  group_by(county, Year, gender, `Age years categorical`) %>%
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
    population %>%
      mutate(age_group = case_when(
        age_group == "4-Jan" ~ "1-4",
        age_group == "9-May" ~ "5-9",
        age_group == "14-Oct" ~ "10-14",
        TRUE ~ age_group
      )) %>%
      distinct(age_group, county, sex, year_le, .keep_all = TRUE),
    by = c("county", "gender" = "sex", 
           "Age years categorical" = "age_group", 
           "Year" = "year_le")
  ) %>%
  mutate(
    # YLL = Deaths × Life Expectancy
    yll_unadjusted = deaths_unadjusted * life_expectancy,
    yll_method1 = deaths_method1 * life_expectancy,
    yll_method2 = deaths_method2 * life_expectancy,
    yll_method3 = deaths_method3 * life_expectancy,
    yll_method1b = deaths_method1b * life_expectancy,
    yll_method5 = deaths_method5 * life_expectancy,
    
    # YLL rates (per 100,000)
    yll_rate_unadjusted = safe_div(deaths_unadjusted, population) * 1e5 * life_expectancy,
    yll_rate_method1 = safe_div(deaths_method1, population) * 1e5 * life_expectancy,
    yll_rate_method2 = safe_div(deaths_method2, population) * 1e5 * life_expectancy,
    yll_rate_method3 = safe_div(deaths_method3, population) * 1e5 * life_expectancy,
    yll_rate_method1b = safe_div(deaths_method1b, population) * 1e5 * life_expectancy,
    yll_rate_method5 = safe_div(deaths_method5, population) * 1e5 * life_expectancy
  )

# -----------------------------------------------------------------------------
# 9. COMPLETE CHIARI DATAFRAME (DALYs)
# -----------------------------------------------------------------------------

cat("\n[9] Building complete Chiari dataframe with DALYs...\n")

chiari_complete <- morbidity_data %>%
  full_join(
    mortality_data,
    by = c("county", "Year", "gender", "Age years categorical")
  ) %>%
  mutate(
    # Replace NAs with zeros
    across(where(is.numeric), ~ replace_na(.x, 0)),
    
    # Crude DALYs (YLL + YLD)
    dalys_unadjusted = yll_unadjusted + yld_unadjusted,
    dalys_method1 = yll_method1 + yld_method1,
    dalys_method2 = yll_method2 + yld_method2,
    dalys_method3 = yll_method3 + yld_method3,
    dalys_method1b = yll_method1b + yld_method1b,
    dalys_method5 = yll_method5 + yld_method5,
    
    # DALY rates (per 100,000)
    daly_rate_unadjusted = yll_rate_unadjusted + yld_unadjusted,
    daly_rate_method1 = yll_rate_method1 + yld_method1,
    daly_rate_method2 = yll_rate_method2 + yld_method2,
    daly_rate_method3 = yll_rate_method3 + yld_method3,
    daly_rate_method1b = yll_rate_method1b + yld_method1b,
    daly_rate_method5 = yll_rate_method5 + yld_method5
  ) %>%
  filter(!is.na(county))

cat("   Complete dataset rows:", nrow(chiari_complete), "\n")

# -----------------------------------------------------------------------------
# 10. CHIARI II TYPE-SPECIFIC SUMMARY
# -----------------------------------------------------------------------------

cat("\n[10] Generating Chiari type-specific summary...\n")

chiari_type_summary <- chiari_raw %>%
  group_by( Year) %>%
  summarise(
    Records = n(),
    Morbidity = sum(`M&MCCoD  Reporting Mode` == "Morbidity"),
    Mortality = sum(`M&MCCoD  Reporting Mode` == "Mortality"),
    .groups = "drop"
  )

cat("\nChiari type summary:\n")
print(chiari_type_summary)

# -----------------------------------------------------------------------------
# 11. NATIONAL SUMMARY
# -----------------------------------------------------------------------------

cat("\n[11] Generating national summary...\n")

national_summary <- chiari_complete %>%
  filter(!is.na(gender), !is.na(`Age years categorical`)) %>%
  group_by(Year, gender, `Age years categorical`) %>%
  summarise(
    # Population
    population_total = sum(population, na.rm = TRUE),
    
    # Cases
    cases_unadjusted = sum(cases_observed, na.rm = TRUE),
    cases_method1 = sum(facility_weighting_level2_6_method_cases, na.rm = TRUE),
    cases_method2 = sum(bed_capacity_weighting_method_cases, na.rm = TRUE),
    cases_method3 = sum(probable_catchment_population_method_cases, na.rm = TRUE),
    cases_method1b = sum(facility_weighting_level4_6_method_cases, na.rm = TRUE),
    cases_method5 = sum(MOH718_reporting_rate_method_cases, na.rm = TRUE),
    
    # Prevalence rates
    prev_unadjusted = round(safe_div(cases_unadjusted, population_total) * 1e5, 3),
    prev_method1 = round(safe_div(cases_method1, population_total) * 1e5, 3),
    prev_method2 = round(safe_div(cases_method2, population_total) * 1e5, 3),
    prev_method3 = round(safe_div(cases_method3, population_total) * 1e5, 3),
    prev_method1b = round(safe_div(cases_method1b, population_total) * 1e5, 3),
    prev_method5 = round(safe_div(cases_method5, population_total) * 1e5, 3),
    
    # Deaths
    deaths_unadjusted = sum(deaths_observed, na.rm = TRUE),
    deaths_method1 = sum(deaths_facility_weighting_level2_6_method, na.rm = TRUE),
    deaths_method2 = sum(deaths_bed_capacity_weighting_method, na.rm = TRUE),
    deaths_method3 = sum(deaths_probable_catchment_population_method, na.rm = TRUE),
    deaths_method1b = sum(deaths_facility_weighting_level4_6_method, na.rm = TRUE),
    deaths_method5 = sum(deaths_MOH718_reporting_rate_method, na.rm = TRUE),
    
    # YLD
    yld_unadjusted = sum(yld_observed, na.rm = TRUE),
    yld_method1 = sum(yld_facility_weighting_level2_6_method, na.rm = TRUE),
    yld_method2 = sum(yld_bed_capacity_weighting_method, na.rm = TRUE),
    yld_method3 = sum(yld_probable_catchment_population_method, na.rm = TRUE),
    yld_method1b = sum(yld_facility_weighting_level4_6_method, na.rm = TRUE),
    yld_method5 = sum(yld_MOH718_reporting_rate_method, na.rm = TRUE),
    
    # YLL
    yll_unadjusted = sum(yll_observed, na.rm = TRUE),
    yll_method1 = sum(yll_facility_weighting_level2_6_method, na.rm = TRUE),
    yll_method2 = sum(yll_bed_capacity_weighting_method, na.rm = TRUE),
    yll_method3 = sum(yll_probable_catchment_population_method, na.rm = TRUE),
    yll_method1b = sum(yll_facility_weighting_level4_6_method, na.rm = TRUE),
    yll_method5 = sum(yll_MOH718_reporting_rate_method, na.rm = TRUE),
    
    # Crude DALYs
    dalys_unadjusted = sum(dalys_observed, na.rm = TRUE),
    dalys_method1 = sum(dalys_facility_weighting_level2_6_method, na.rm = TRUE),
    dalys_method2 = sum(dalys_bed_capacity_weighting_method, na.rm = TRUE),
    dalys_method3 = sum(dalys_probable_catchment_population_method, na.rm = TRUE),
    dalys_method1b = sum(dalys_facility_weighting_level4_6_method, na.rm = TRUE),
    dalys_method5 = sum(dalys_MOH718_reporting_rate_method, na.rm = TRUE),
    
    # DALY rates
    daly_rate_unadjusted = sum(daly_rate_observed, na.rm = TRUE),
    daly_rate_method1 = sum(daly_rate_facility_weighting_level2_6_method, na.rm = TRUE),
    daly_rate_method2 = sum(daly_rate_bed_capacity_weighting_method, na.rm = TRUE),
    daly_rate_method3 = sum(daly_rate_probable_catchment_population_method, na.rm = TRUE),
    daly_rate_method1b = sum(daly_rate_facility_weighting_level4_6_method, na.rm = TRUE),
    daly_rate_method5 = sum(daly_rate_MOH718_reporting_rate_method, na.rm = TRUE),
    
    .groups = "drop"
  )

# -----------------------------------------------------------------------------
# 12. ANNUAL TOTALS
# -----------------------------------------------------------------------------

cat("\n[12] Computing annual totals...\n")

annual_totals <- national_summary %>%
  group_by(Year) %>%
  summarise(
    # Population
    population = sum(population_total),
    
    # Cases
    cases_unadjusted = sum(cases_unadjusted),
    cases_method1 = sum(cases_method1),
    cases_method2 = sum(cases_method2),
    cases_method3 = sum(cases_method3),
    cases_method1b = sum(cases_method1b),
    cases_method5 = sum(cases_method5),
    
    # Deaths
    deaths_unadjusted = sum(deaths_unadjusted),
    deaths_method1 = sum(deaths_method1),
    deaths_method2 = sum(deaths_method2),
    deaths_method3 = sum(deaths_method3),
    deaths_method1b = sum(deaths_method1b),
    deaths_method5 = sum(deaths_method5),
    
    # Crude DALYs
    dalys_unadjusted = round(sum(dalys_unadjusted), 2),
    dalys_method1 = round(sum(dalys_method1), 2),
    dalys_method2 = round(sum(dalys_method2), 2),
    dalys_method3 = round(sum(dalys_method3), 2),
    dalys_method1b = round(sum(dalys_method1b), 2),
    dalys_method5 = round(sum(dalys_method5), 2),
    
    # DALY rates
    daly_rate_unadjusted = round(sum(daly_rate_unadjusted), 2),
    daly_rate_method1 = round(sum(daly_rate_method1), 2),
    daly_rate_method2 = round(sum(daly_rate_method2), 2),
    daly_rate_method3 = round(sum(daly_rate_method3), 2),
    daly_rate_method1b = round(sum(daly_rate_method1b), 2),
    daly_rate_method5 = round(sum(daly_rate_method5), 2),
    
    .groups = "drop"
  )

cat("\n=== Chiari Malformation Annual Totals ===\n")
print(annual_totals)

# -----------------------------------------------------------------------------
# 13. SUMMARY STATISTICS WITH 95% CI
# -----------------------------------------------------------------------------

cat("\n[13] Computing summary statistics with 95% CI...\n")

# Get total population
total_population <- chiari_complete %>%
  pull(population_total) %>%
  sum(na.rm = TRUE)

#' Compute comprehensive summary for a method
compute_method_summary <- function(data, 
                                   case_col, death_col, yld_col, yll_col, 
                                   daly_col, daly_rate_col, method_name) {
  
  # Total counts
  total_cases <- sum(data[[case_col]], na.rm = TRUE)
  total_deaths <- sum(data[[death_col]], na.rm = TRUE)
  total_yld <- sum(data[[yld_col]], na.rm = TRUE)
  total_yll <- sum(data[[yll_col]], na.rm = TRUE)
  total_dalys <- sum(data[[daly_col]], na.rm = TRUE)
  total_daly_rate <- sum(data[[daly_rate_col]], na.rm = TRUE)
  
  # Confidence intervals
  ci_cases <- poisson_ci(total_cases)
  ci_deaths <- poisson_ci(total_deaths)
  ci_dalys <- poisson_ci(round(total_dalys))
  ci_yld <- poisson_ci(round(total_yld))
  ci_yll <- poisson_ci(round(total_yll))
  
  # Rates
  crude_prev <- safe_div(total_cases, total_population) * 1e5
  mortality_rate <- safe_div(total_deaths, total_population) * 1e5
  cfr <- safe_div(total_deaths, total_cases + total_deaths) * 100
  daly_rate <- safe_div(total_dalys, total_population) * 1e5
  yld_rate <- safe_div(total_yld, total_population) * 1e5
  yll_rate <- safe_div(total_yll, total_population) * 1e5
  
  # CI for rates
  prev_lo <- safe_div(ci_cases$lo, total_population) * 1e5
  prev_hi <- safe_div(ci_cases$hi, total_population) * 1e5
  mort_lo <- safe_div(ci_deaths$lo, total_population) * 1e5
  mort_hi <- safe_div(ci_deaths$hi, total_population) * 1e5
  daly_rate_lo <- safe_div(ci_dalys$lo, total_population) * 1e5
  daly_rate_hi <- safe_div(ci_dalys$hi, total_population) * 1e5
  yld_rate_lo <- safe_div(ci_yld$lo, total_population) * 1e5
  yld_rate_hi <- safe_div(ci_yld$hi, total_population) * 1e5
  yll_rate_lo <- safe_div(ci_yll$lo, total_population) * 1e5
  yll_rate_hi <- safe_div(ci_yll$hi, total_population) * 1e5
  
  # PAF
  paf <- levin_paf(total_cases, total_population, DISEASE_CONFIG$rr)
  paf_lo <- levin_paf(ci_cases$lo, total_population, DISEASE_CONFIG$rr)
  paf_hi <- levin_paf(ci_cases$hi, total_population, DISEASE_CONFIG$rr)
  
  # Return comprehensive summary
  tibble(
    Method = method_name,
    Cases = fmt_ci_n(total_cases, ci_cases$lo, ci_cases$hi),
    Deaths = fmt_ci_n(total_deaths, ci_deaths$lo, ci_deaths$hi),
    YLD = fmt_ci_n(total_yld, ci_yld$lo, ci_yld$hi),
    YLL = fmt_ci_n(total_yll, ci_yll$lo, ci_yll$hi),
    DALYs = fmt_ci_n(total_dalys, ci_dalys$lo, ci_dalys$hi),
    `DALY Rate (per 100k)` = fmt_ci(daly_rate, daly_rate_lo, daly_rate_hi),
    `YLD Rate (per 100k)` = fmt_ci(yld_rate, yld_rate_lo, yld_rate_hi),
    `YLL Rate (per 100k)` = fmt_ci(yll_rate, yll_rate_lo, yll_rate_hi),
    Prevalence = fmt_ci(crude_prev, prev_lo, prev_hi),
    Mortality = fmt_ci(mortality_rate, mort_lo, mort_hi),
    CFR = fmt_ci_p(cfr, 
                   safe_div(ci_deaths$lo, total_cases + total_deaths) * 100,
                   safe_div(ci_deaths$hi, total_cases + total_deaths) * 100),
    PAF = fmt_ci_p(paf, paf_lo, paf_hi),
    `Total DALY Rate` = total_daly_rate
  )
}

# Compute for all methods
summary_by_method <- bind_rows(
  compute_method_summary(chiari_complete, "cases_observed", "deaths_observed",
                         "yld_observed", "yll_observed", "dalys_observed",
                         "daly_rate_observed", "observed"),
  compute_method_summary(chiari_complete, "facility_weighting_level2_6_method_cases", "deaths_facility_weighting_level2_6_method",
                         "yld_facility_weighting_level2_6_method", "yll_facility_weighting_level2_6_method", "dalys_facility_weighting_level2_6_method",
                         "daly_rate_facility_weighting_level2_6_method", "Method 1 (Facility)"),
  compute_method_summary(chiari_complete, "bed_capacity_weighting_method_cases", "deaths_bed_capacity_weighting_method",
                         "yld_bed_capacity_weighting_method", "yll_bed_capacity_weighting_method", "dalys_bed_capacity_weighting_method",
                         "daly_rate_bed_capacity_weighting_method", "Method 2 (Catchment)"),
  compute_method_summary(chiari_complete, "prev_probable_catchment_population_cases", "deaths_prev_probable_catchment_population",
                         "yld_prev_probable_catchment_population", "yll_prev_probable_catchment_population", "dalys_prev_probable_catchment_population",
                         "daly_rate_prev_probable_catchment_population", "Method 3 (Bed Capacity)"),
  compute_method_summary(chiari_complete, "facility_weighting_level4_6_method_cases", "deaths_facility_weighting_level4_6_method",
                         "yld_facility_weighting_level4_6_method", "yll_facility_weighting_level4_6_method", "dalys_facility_weighting_level4_6_method",
                         "daly_rate_facility_weighting_level4_6_method", "Method 1b (Level 4-6)"),
  compute_method_summary(chiari_complete, "MOH718_reporting_rate_method_cases", "deaths_MOH718_reporting_rate_method",
                         "yld_MOH718_reporting_rate_method", "yll_MOH718_reporting_rate_method", "dalys_MOH718_reporting_rate_method",
                         "daly_rate_MOH718_reporting_rate_method", "Method 5 (MOH 718)")
)

# -----------------------------------------------------------------------------
# 14. AGE-STANDARDIZED RATES
# -----------------------------------------------------------------------------

cat("\n[14] Computing age-standardized rates...\n")

#' Compute ASR for all methods
compute_asr_all_methods <- function(data, case_col, death_col, pop_col) {
  
  # ASR for cases
  asr_cases <- data %>%
    group_by(`Age years categorical`) %>%
    summarise(
      cases = sum(.data[[case_col]], na.rm = TRUE),
      pop = sum(.data[[pop_col]], na.rm = TRUE),
      .groups = "drop"
    ) %>%
    compute_asr("cases", "pop", "Age years categorical")
  
  # ASR for deaths
  asr_deaths <- data %>%
    group_by(`Age years categorical`) %>%
    summarise(
      deaths = sum(.data[[death_col]], na.rm = TRUE),
      pop = sum(.data[[pop_col]], na.rm = TRUE),
      .groups = "drop"
    ) %>%
    compute_asr("deaths", "pop", "Age years categorical")
  
  return(list(asr_cases = asr_cases, asr_deaths = asr_deaths))
}

# Compute ASR for all methods
asr_results <- list(
  Unadjusted = compute_asr_all_methods(chiari_complete, "cases_observed", "deaths_observed", "population_total"),
  Method1 = compute_asr_all_methods(chiari_complete, "facility_weighting_level2_6_method_cases", "deaths_facility_weighting_level2_6_method", "population_total"),
  Method2 = compute_asr_all_methods(chiari_complete, "bed_capacity_weighting_method_cases", "deaths_bed_capacity_weighting_method", "population_total"),
  Method3 = compute_asr_all_methods(chiari_complete, "probable_catchment_population_method_cases", "deaths_probable_catchment_population_method", "population_total"),
  Method1b = compute_asr_all_methods(chiari_complete, "facility_weighting_level4_6_method_cases", "deaths_facility_weighting_level4_6_method", "population_total"),
  Method5 = compute_asr_all_methods(chiari_complete, "MOH718_reporting_rate_method_cases", "deaths_MOH718_reporting_rate_method", "population_total")
)

# Format ASR results
asr_summary <- tibble(
  Method = names(asr_results),
  `ASR Prevalence` = map_dbl(asr_results, ~ .x$asr_cases),
  `ASR Mortality` = map_dbl(asr_results, ~ .x$asr_deaths)
)

# -----------------------------------------------------------------------------
# 15. EXPORT TO EXCEL
# -----------------------------------------------------------------------------

cat("\n[15] Exporting results to Excel...\n")

# Create workbook
wb <- createWorkbook()

# Define styles
header_style <- createStyle(
  fgFill = "#1A3C5E",
  fontColour = "#FFFFFF",
  textDecoration = "bold",
  halign = "center",
  valign = "center",
  border = "Bottom",
  borderColour = "#FFFFFF",
  fontSize = 11,
  fontName = "Calibri",
  wrapText = TRUE
)

num_style <- createStyle(
  numFmt = "0.000",
  halign = "center",
  fontName = "Calibri",
  fontSize = 10
)

int_style <- createStyle(
  numFmt = "#,##0",
  halign = "center",
  fontName = "Calibri",
  fontSize = 10
)

# Function to write sheets
write_sheet <- function(wb, sheet_name, data_df, include_header = TRUE) {
  addWorksheet(wb, sheetName = sheet_name, gridLines = FALSE)
  
  if (include_header) {
    writeDataTable(wb, sheet = sheet_name, x = data_df, startRow = 1,
                   tableStyle = "TableStyleMedium2", headerStyle = header_style,
                   withFilter = TRUE, bandedRows = TRUE)
  } else {
    writeData(wb, sheet = sheet_name, x = data_df, startRow = 1)
  }
  
  # Auto-width columns
  setColWidths(wb, sheet_name, cols = seq_along(names(data_df)), widths = "auto")
  freezePane(wb, sheet_name, firstRow = TRUE)
}

## add the renaming function for the cleaning for all names
library(dplyr)
library(stringr)

rename_burden <- function(df) {
  df %>%
    rename_with(~ str_replace(.x, "unadjusted", "observed"), contains("unadjusted")) %>%
    rename_with(~ str_replace_all(.x, c(
      "method1b" = "facility_weighting_level4_6_method",
      "method1"  = "facility_weighting_level2_6_method",
      "method2"  = "probable_catchment_population_method",
      "method3"  = "bed_capacity_weighting_method",
      "method5"  = "MOH718_reporting_rate_method",
      "method0"  = "KHIS_aggregate"
    )))
}


## Intervention code and names is 

intervention <- tribble(
  ~intervention_name, ~`Intervention No`,
  "Chiari I Malformation Posterior Decompression", "INTERV-2026-01-06-0030"

)
## rename all the data
chiari_complete1<-chiari_complete |>
  dplyr::select( everything()) |>
  crossing( intervention) |>   # This creates the cross product
  arrange(`Intervention No`) |>
  dplyr::select(`Intervention No`, intervention_name, everything())|>
  mutate(
    prop=cases_observed/sum(cases_observed, na.rm = TRUE),
    .by = c(Year,county),
    population_complications=round(population_total * prop)
  )
national_summary1<-national_summary|>
  dplyr::select( everything()) |>
  crossing(intervention) |>   # This creates the cross product
  arrange() |>
  dplyr::select(`Intervention No`, intervention_name, everything())|>
  dplyr::select(-population_total)

annual_totals1<-annual_totals|>
  # filter(
  # group_icd_category!="Total deliveries"
  # )|>
  dplyr::select( everything()) |>
  crossing(intervention) |>   # This creates the cross product
  arrange(`Intervention No`) |>
  dplyr::select(`Intervention No`, intervention_name, everything())

summary_by_method1<-summary_by_method|>
  dplyr::select( everything()) |>
  crossing(intervention) |>   # This creates the cross product
  arrange(`Intervention No`) |>
  dplyr::select(`Intervention No`, intervention_name, everything())
asr_summary1<-asr_summary|>
  dplyr::select( everything()) |>
  crossing(intervention) |>   # This creates the cross product
  arrange(`Intervention No`) |>
  dplyr::select(`Intervention No`, intervention_name, everything())





# 15.1 Main results
write_sheet(wb, "Chiari_Complete", chiari_complete<-rename_burden(chiari_complete))
write_sheet(wb, "National_Summary", national_summary<-rename_burden(national_summary))
write_sheet(wb, "Annual_Totals", annual_totals<-rename_burden(annual_totals))
write_sheet(wb, "Summary_by_Method", summary_by_method<-rename_burden(summary_by_method))
write_sheet(wb, "ASR_Summary", asr_summary<-rename_burden(asr_summary))

# 15.2 Chiari type-specific results
# write_sheet(wb, "Chiari_Type_Summary", chiari_type_summary<-rename_burden(chia))

# 15.3 County-level summaries
county_summary <- chiari_complete %>%
  group_by(county,Year) %>%
  summarise(
    # Population
    # Use distinct population - take the first value since it's repeated
    population_total = first(population_total, na.rm = TRUE),
    Cases = sum(cases_observed, na.rm = TRUE),
    Deaths = sum(deaths_observed, na.rm = TRUE),
    DALYs = round(sum(dalys_observed, na.rm = TRUE), 2),
    `DALY Rate` = round(safe_div(sum(dalys_observed, na.rm = TRUE), 
                                 sum(population_total, na.rm = TRUE)) * 1e5, 2),
    .groups = "drop"
  ) %>%
  arrange(desc(DALYs))|>
  dplyr::select( everything()) |>
  crossing(intervention) |>   # This creates the cross product
  arrange(`Intervention No`) |>
  dplyr::select(`Intervention No`, intervention_name, everything())

write_sheet(wb, "County_Summary", county_summary<-rename_burden(county_summary))

# 15.4 Method comparison
method_comparison <- chiari_complete %>%
  group_by(Year) %>%
  summarise(
    Population = sum(population_total, na.rm = TRUE),
    `DALYs_Unadjusted` = round(sum(dalys_observed, na.rm = TRUE), 0),
    `DALYs_Method1` = round(sum(dalys_facility_weighting_level2_6_method, na.rm = TRUE), 0),
    `DALYs_Method2` = round(sum(dalys_probable_catchment_population_method, na.rm = TRUE), 0),
    `DALYs_Method3` = round(sum(daly_rate_probable_catchment_population_method, na.rm = TRUE), 0),
    `DALYs_Method1b` = round(sum(daly_rate_facility_weighting_level4_6_method, na.rm = TRUE), 0),
    `DALYs_Method5` = round(sum(daly_rate_MOH718_reporting_rate_method, na.rm = TRUE), 0),
    .groups = "drop"
  )|>
  dplyr::select( everything()) |>
  crossing(intervention) |>   # This creates the cross product
  arrange(`Intervention No`) |>
  dplyr::select(`Intervention No`, intervention_name, everything())

write_sheet(wb, "Method_Comparison", method_comparison<-rename_burden(method_comparison))

# 15.5 Metadata
metadata <- tibble(
  Parameter = c(
    "Disease",
    "ICD-11 Codes",
    "Disability Weight",
    "DW Source",
    "Relative Risk (RR)",
    "RR Source",
    "Time Period",
    "Data Source",
    "Methods Applied",
    "YLD Formula",
    "YLL Formula",
    "DALYs Formula",
    "CI Method",
    "PAF Method",
    "Standardization",
    "Chiari Types Included",
    "Date Generated",
    "R Version",
    "Platform"
  ),
  Value = c(
    DISEASE_CONFIG$label,
    DISEASE_CONFIG$icd11,
    as.character(DISEASE_CONFIG$dw),
    DISEASE_CONFIG$dw_source,
    as.character(DISEASE_CONFIG$rr),
    DISEASE_CONFIG$rr_source,
    paste(DISEASE_CONFIG$year_start, "-", DISEASE_CONFIG$year_end),
    "DHIS2 M&M Tracker (No KHIS Aggregate)",
    paste(DISEASE_CONFIG$methods, collapse = ", "),
    "Prevalence (per 100,000) × Disability Weight (0.067)",
    "Deaths × Remaining Life Expectancy (KNBS)",
    "YLL + YLD",
    "Exact Mid-P Poisson (95% CI)",
    "Levin's Formula: P(RR-1)/[P(RR-1)+1]",
    "Direct Age-Standardization (pop_lookup reference)",
    paste(DISEASE_CONFIG$types, collapse = ", "),
    format(Sys.Date(), "%d %B %Y"),
    as.character(getRversion()),
    ifelse(.Platform$OS.type == "windows", "Windows", "Unix/Linux")
  )
)

write_sheet(wb, "Metadata", metadata)

# 15.6 Save workbook
saveWorkbook(wb, file = OUTPUT_FILE, overwrite = TRUE)
cat("\n✅ Excel file saved:\n  ", normalizePath(OUTPUT_FILE))

# -----------------------------------------------------------------------------
# 16. CONSOLE OUTPUT SUMMARY
# -----------------------------------------------------------------------------

cat("\n", rep("=", 100), "\n", sep = "")
cat("CHIARI MALFORMATION - BURDEN OF DISEASE - FINAL SUMMARY\n")
cat(rep("=", 100), "\n\n", sep = "")

# Key findings
cat("📊 KEY FINDINGS:\n")
cat("  Disease:", DISEASE_CONFIG$label, "\n")
cat("  ICD-11:", DISEASE_CONFIG$icd11, "\n")
cat("  Disability Weight:", DISEASE_CONFIG$dw, "\n")
cat("  Total Records:", nrow(chiari_raw), "\n")
cat("  Total Population:", fmt_n(total_population), "\n")
cat("  Time Period:", DISEASE_CONFIG$year_start, "-", DISEASE_CONFIG$year_end, "\n\n")

# Type distribution
cat("📊 CHIARI TYPE DISTRIBUTION:\n")
chiari_type_summary %>%
  group_by(chiari_type) %>%
  summarise(Total = sum(Records), .groups = "drop") %>%
  mutate(Percentage = round(Total / sum(Total) * 100, 1)) %>%
  print()

# Annual averages
annual_avg <- annual_totals %>%
  summarise(
    avg_cases = mean(cases_observed, na.rm = TRUE),
    avg_deaths = mean(deaths_observed, na.rm = TRUE),
    avg_dalys = mean(dalys_observed, na.rm = TRUE)
  )

cat("\n📈 ANNUAL AVERAGES (", DISEASE_CONFIG$year_start, "-", DISEASE_CONFIG$year_end, "):\n", sep = "")
cat("  Avg Cases/Year:", fmt_n(round(annual_avg$avg_cases)), "\n")
cat("  Avg Deaths/Year:", fmt_n(round(annual_avg$avg_deaths)), "\n")
cat("  Avg DALYs/Year:", fmt_n(round(annual_avg$avg_dalys)), "\n\n")

# Method comparison
cat("📊 METHOD COMPARISON (DALYs - Latest Year):\n")
method_comparison %>%
  filter(Year == max(Year)) %>%
  pivot_longer(cols = starts_with("DALYs_Method"), 
               names_to = "Method", 
               values_to = "DALYs") %>%
  mutate(Method = str_replace(Method, "DALYs_", "")) %>%
  arrange(desc(DALYs)) %>%
  mutate(Rank = row_number()) %>%
  print()

cat("\n📁 OUTPUT FILES:\n")
cat("  ", normalizePath(OUTPUT_FILE), "\n\n")
cat("  Excel Sheets:\n")
cat("    ✓ Chiari_Complete - Full dataset\n")
cat("    ✓ National_Summary - National stratified results\n")
cat("    ✓ Annual_Totals - Yearly summary\n")
cat("    ✓ Summary_by_Method - Methods comparison with CI\n")
cat("    ✓ ASR_Summary - Age-standardized rates\n")
cat("    ✓ Chiari_Type_Summary - Type I vs II breakdown\n")
cat("    ✓ County_Summary - County-level results\n")
cat("    ✓ Method_Comparison - Yearly method comparison\n")
cat("    ✓ Metadata - Analysis documentation\n")

cat("\n", rep("=", 100), "\n", sep = "")
cat("✅ ANALYSIS COMPLETE - ", format(Sys.time(), "%Y-%m-%d %H:%M:%S"), "\n")
cat(rep("=", 100), "\n", sep = "")

# -----------------------------------------------------------------------------
# 17. OPTIONAL: INTERACTIVE VIEW
# -----------------------------------------------------------------------------

if (interactive()) {
  cat("\n🔍 Interactive view available:\n")
  View(chiari_complete)
  View(national_summary)
  View(summary_by_method)
  View(county_summary)
  View(chiari_type_summary)
}

# -----------------------------------------------------------------------------
# 18. SAVE R ENVIRONMENT (Optional)
# -----------------------------------------------------------------------------

# Uncomment to save workspace
# save.image(file.path(OUTPUT_CONFIG$dir, 
#                      paste0("Chiari_Workspace_", OUTPUT_CONFIG$date_stamp, ".RData")))

# =============================================================================
# END OF ANALYSIS - CHIARI MALFORMATION BURDEN OF DISEASE
# =============================================================================

# =============================================================================
# SECTION 20: VISUALIZATION BLOCK
# =============================================================================

suppressPackageStartupMessages({
  library(sf)
  library(ggplot2)
  library(dplyr)
  library(tidyr)
  library(tibble)
  library(forcats)
  library(stringr)
  library(patchwork)
})
chiari_df=chiari_complete
# --- Plots directory ----------------------------------------------------------
PLOTS_DIR <- file.path(getwd(), "plots")
if (!dir.exists(PLOTS_DIR)) dir.create(PLOTS_DIR, recursive = TRUE)

INTERV_ID     <- "INTERV-2026-01-06-0029"
DISEASE_LABEL <- "Chiari Malformation (Type I & II)"

# --- Method configuration ----------------------------------------------------
method_config <- list(
  list(label = "Observed",            case_col = "cases_observed",
       daly_col = "DALYs_unadj_crude", prev_col = "prev_unadjusted"),
  list(label = "Method 1 (Facility)", case_col = "method1_cases",
       daly_col = "DALYs_m1_crude",   prev_col = "prev_method1"),
  list(label = "Method 1b (L4-6)",    case_col = "method1b_cases",
       daly_col = "DALYs_m1b_crude",  prev_col = "prev_mtd1b"),
  list(label = "Method 2 (Catchment)",case_col = "method2_cases",
       daly_col = "DALYs_m2_crude",   prev_col = "prev_method2"),
  list(label = "Method 3 (Bed Cap.)", case_col = "method3_cases",
       daly_col = "DALYs_m3_crude",   prev_col = "prev_method3"),
  list(label = "Method 5 (MOH 718)",  case_col = "method5_cases",
       daly_col = "DALYs_m5_crude",   prev_col = "prev_method5")
)

METHOD_PALETTE <- c(
  "Observed"             = "#4E79A7",
  "Method 1 (Facility)"  = "#F28E2B",
  "Method 1b (L4-6)"     = "#E15759",
  "Method 2 (Catchment)" = "#76B7B2",
  "Method 3 (Bed Cap.)"  = "#59A14F",
  "Method 5 (MOH 718)"   = "#EDC948"
)

YEARS <- 2022:2025

# --- Kenya shapefile (CEMA warehouse) ----------------------------------------
kenya_shp <- tryCatch({
  shp_url <- paste0(
    "https://raw.githubusercontent.com/cema-uonbi/",
    "canopy_data/main/data/Kenya_Counties.geojson"
  )
  sf::st_read(shp_url, quiet = TRUE) %>%
    mutate(county_alias = str_to_title(str_trim(County)))
}, error = function(e) {
  message("Shapefile load failed: ", conditionMessage(e),
          "\nMap plots will be skipped.")
  NULL
})

# county_alias alignment
county_alias <- c(
  "Murang'a" = "Muranga", "Elgeyo-Marakwet" = "Elgeyo Marakwet",
  "Tharaka-Nithi" = "Tharaka Nithi", "Nairobi City" = "Nairobi"
)

if (!is.null(kenya_shp)) {
  kenya_shp <- kenya_shp %>%
    mutate(county_alias = if_else(
      county_alias %in% names(county_alias),
      recode(county_alias, !!!county_alias),
      county_alias
    ))
}

# --- Themes ------------------------------------------------------------------
map_theme <- theme_void(base_family = "sans") +
  theme(
    plot.title    = element_text(size = 9,  face = "bold", hjust = 0.5),
    plot.subtitle = element_text(size = 7,  hjust = 0.5, colour = "grey40"),
    legend.title  = element_text(size = 7,  face = "bold"),
    legend.text   = element_text(size = 6),
    plot.margin   = margin(4, 4, 4, 4)
  )

bar_theme <- theme_minimal(base_family = "sans") +
  theme(
    plot.title    = element_text(size = 9,  face = "bold", hjust = 0.5),
    axis.title    = element_text(size = 8),
    axis.text     = element_text(size = 7),
    legend.text   = element_text(size = 7),
    legend.title  = element_text(size = 7, face = "bold"),
    panel.grid.minor = element_blank()
  )

# --- plot_panel helper -------------------------------------------------------
plot_panel <- function(p, title = NULL, subtitle = NULL) {
  if (!is.null(title))
    p <- p + ggtitle(title, subtitle = subtitle)
  p
}

# --- ggsave_safe helper ------------------------------------------------------
saved_files <- character(0)

ggsave_safe <- function(filename, plot, width = 12, height = 8, dpi = 300) {
  fp <- file.path(PLOTS_DIR, filename)
  tryCatch({
    ggsave(fp, plot = plot, width = width, height = height,
           dpi = dpi, bg = "white")
    saved_files <<- c(saved_files, fp)
    message("Saved: ", fp)
  }, error = function(e) {
    message("ggsave failed for ", filename, ": ", conditionMessage(e))
  })
}

# =============================================================================
# 20-A: AGE-GENDER PYRAMID BY YEAR
# =============================================================================

age_levels <- c("0-4","5-9","10-14","15-19","20-24","25-29",
                "30-34","35-39","40-44","45-49","50-54","55-59",
                "60-64","65-69","70-74","75-79","80+")

pyramid_data <- chiari_df %>%
  filter(!is.na(gender), !is.na(`Age years categorical`)) %>%
  mutate(
    `Age years categorical` = factor(`Age years categorical`,
                                     levels = age_levels),
    cases_dir = if_else(gender == "Male", -cases_observed,
                        cases_observed)
  ) %>%
  group_by(Year, gender, `Age years categorical`) %>%
  summarise(cases = sum(cases_observed, na.rm = TRUE),
            cases_dir = sum(cases_dir,    na.rm = TRUE),
            .groups = "drop")

pyramid_plot <- ggplot(pyramid_data,
                       aes(x = `Age years categorical`, y = cases_dir, fill = gender)) +
  geom_col(width = 0.8) +
  coord_flip() +
  facet_wrap(~ Year, nrow = 1) +
  scale_y_continuous(
    labels = function(x) fmt_n(abs(x)),
    name   = "Cases"
  ) +
  scale_fill_manual(values = c("Male" = "#2166AC", "Female" = "#D6604D"),
                    name = "Gender") +
  labs(
    title    = paste0(DISEASE_LABEL, " — Age-Gender Pyramid by Year"),
    subtitle = paste0(INTERV_ID, " | DHIS2 M&M Tracker | 2022–2025"),
    x        = "Age Group"
  ) +
  bar_theme +
  theme(strip.text = element_text(face = "bold", size = 8))

ggsave_safe(paste0(INTERV_ID, "_01_pyramid_age_gender.png"),
            pyramid_plot, width = 14, height = 7)

# =============================================================================
# 20-B: SUMMARY STATISTICS PANEL
# =============================================================================

# B-A: Age distribution by chiari_type
age_dist <- chiari_df %>%
  filter(!is.na(`Age years categorical`)) %>%
  mutate(`Age years categorical` = factor(`Age years categorical`,
                                          levels = age_levels)) %>%
  group_by( `Age years categorical`) %>%
  summarise(cases = sum(cases_observed, na.rm = TRUE), .groups = "drop")

pA_stack <- ggplot(age_dist,
                   aes(x = `Age years categorical`, y = cases)) +
  geom_col(position = "stack") +
  coord_flip() +
  scale_fill_brewer(palette = "Set2", name = "Chiari Type") +
  labs(title = "A: Age Distribution by Type (Stacked)",
       x = "Age Group", y = "Cases") +
  bar_theme + theme(legend.position = "bottom")

pA_dodge <- ggplot(age_dist,
                   aes(x = `Age years categorical`, y = cases)) +
  geom_col(position = "dodge") +
  coord_flip() +
  scale_fill_brewer(palette = "Set2", name = "Chiari Type") +
  labs(title = "A2: Age Distribution by Type (Grouped)",
       x = "Age Group", y = "Cases") +
  bar_theme + theme(legend.position = "bottom")

# B-B: Gender distribution
gender_dist <- chiari_df %>%
  filter(!is.na(gender)) %>%
  group_by(gender) %>%
  summarise(cases = sum(cases_observed, na.rm = TRUE), .groups = "drop")

pB <- ggplot(gender_dist,
             aes(x = chiari_type, y = cases, fill = gender)) +
  geom_col(position = "fill") +
  scale_y_continuous(labels = percent_format()) +
  scale_fill_manual(values = c("Male" = "#2166AC", "Female" = "#D6604D"),
                    name = "Gender") +
  labs(title = "B: Gender Distribution by Type",
       x = "Chiari Type", y = "Proportion") +
  bar_theme + coord_flip()

# B-C: Morbidity by year × method (long pivot)
morb_long <- chiari_df %>%
  group_by(Year) %>%
  summarise(
    Observed             = sum(cases_observed, na.rm = TRUE),
    `Method 1 (Facility)`= sum(facility_weighting_level2_6_method_cases,   na.rm = TRUE),
    `Method 1b (L4-6)`   = sum(facility_weighting_level4_6_method_cases,  na.rm = TRUE),
    `Method 2 (Catchment)`=sum(prev_bed_capacity_weighting_method,   na.rm = TRUE),
    `Method 3 (Bed Cap.)` =sum(probable_catchment_population_method_cases,   na.rm = TRUE),
    `Method 5 (MOH 718)`  =sum(MOH718_reporting_rate_method_cases,   na.rm = TRUE),
    .groups = "drop"
  ) %>%
  pivot_longer(cols = -c(Year),
               names_to = "Method", values_to = "cases") %>%
  mutate(Method = factor(Method, levels = names(METHOD_PALETTE)))

pC <- ggplot(morb_long,
             aes(x = Year, y = cases, colour = Method, group = Method)) +
  geom_line(linewidth = 0.8) + geom_point(size = 2) +
  # facet_wrap(~ chiari_type, scales = "free_y") +
  scale_colour_manual(values = METHOD_PALETTE) +
  scale_x_continuous(breaks = YEARS) +
  labs(title = "C: Morbidity by Year & Method",
       x = "Year", y = "Cases") +
  bar_theme + theme(legend.position = "bottom",
                    legend.text = element_text(size = 6))

# B-D: Mortality by year × method
mort_long <- chiari_df %>%
  group_by(Year) %>%
  summarise(
    Observed              = sum(deaths_observed, na.rm = TRUE),
    `Method 1 (Facility)` = sum(deaths_facility_weighting_level2_6_method,   na.rm = TRUE),
    `Method 1b (L4-6)`    = sum(deaths_facility_weighting_level4_6_method,  na.rm = TRUE),
    `Method 2 (Catchment)`= sum(deaths_bed_capacity_weighting_method,   na.rm = TRUE),
    `Method 3 (Bed Cap.)` = sum(deaths_probable_catchment_population_method,   na.rm = TRUE),
    `Method 5 (MOH 718)`  = sum(deaths_MOH718_reporting_rate_method,   na.rm = TRUE),
    .groups = "drop"
  ) %>%
  pivot_longer(cols = -c(Year),
               names_to = "Method", values_to = "deaths") %>%
  mutate(Method = factor(Method, levels = names(METHOD_PALETTE)))

pD <- ggplot(mort_long,
             aes(x = Year, y = deaths, colour = Method, group = Method)) +
  geom_line(linewidth = 0.8) + geom_point(size = 2) +
  # facet_wrap(~ chiari_type, scales = "free_y") +
  scale_colour_manual(values = METHOD_PALETTE) +
  scale_x_continuous(breaks = YEARS) +
  labs(title = "D: Mortality by Year & Method",
       x = "Year", y = "Deaths") +
  bar_theme + theme(legend.position = "bottom",
                    legend.text = element_text(size = 6))

# B-E: DALYs by year × method
daly_long <- chiari_df %>%
  group_by(Year) %>%
  summarise(
    Observed              = sum(dalys_observed, na.rm = TRUE),
    `Method 1 (Facility)` = sum(dalys_facility_weighting_level2_6_method,   na.rm = TRUE),
    `Method 1b (L4-6)`    = sum(dalys_facility_weighting_level4_6_method,  na.rm = TRUE),
    `Method 2 (Catchment)`= sum(dalys_bed_capacity_weighting_method,   na.rm = TRUE),
    `Method 3 (Bed Cap.)` = sum(dalys_probable_catchment_population_method,   na.rm = TRUE),
    `Method 5 (MOH 718)`  = sum(dalys_MOH718_reporting_rate_method,   na.rm = TRUE),
    .groups = "drop"
  ) %>%
  pivot_longer(cols = -c(Year),
               names_to = "Method", values_to = "DALYs") %>%
  mutate(Method = factor(Method, levels = names(METHOD_PALETTE)))

pE <- ggplot(daly_long,
             aes(x = Year, y = DALYs, colour = Method, group = Method)) +
  geom_line(linewidth = 0.8) + geom_point(size = 2) +
  facet_wrap(~ chiari_type, scales = "free_y") +
  scale_colour_manual(values = METHOD_PALETTE) +
  scale_x_continuous(breaks = YEARS) +
  labs(title = "E: DALYs by Year & Method",
       x = "Year", y = "DALYs") +
  bar_theme + theme(legend.position = "bottom",
                    legend.text = element_text(size = 6))

# Combined patchwork panel
stats_panel <- (pA_stack + pA_dodge) /
  pB /
  pC / pD / pE +
  plot_annotation(
    title    = paste0(DISEASE_LABEL, " — Summary Statistics Panel"),
    subtitle = paste0(INTERV_ID, " | 2022–2025"),
    theme    = theme(plot.title    = element_text(face = "bold", size = 11),
                     plot.subtitle = element_text(size = 9, colour = "grey40"))
  )

ggsave_safe(paste0(INTERV_ID, "_02_summary_statistics_panel.png"),
            stats_panel, width = 16, height = 24)

# =============================================================================
# 20-C: PREVALENCE & DALY MAPS (Method 1b) BY YEAR AND chiari_type
# =============================================================================

if (!is.null(kenya_shp)) {
  
  # Base data for maps
  daly_base <- chiari_df %>%
    group_by(county, Year, chiari_type) %>%
    summarise(
      method1b_cases = sum(method1b_cases,  na.rm = TRUE),
      DALYs_mtd1b    = sum(DALYs_m1b_crude, na.rm = TRUE),
      pop_total      = sum(pop_total,        na.rm = TRUE),
      .groups = "drop"
    ) %>%
    mutate(
      prev_mtd1b = round(safe_div(method1b_cases, pop_total) * 1e5, 3)
    )
  
  # Overall (summed across years)
  daly_overall <- daly_base %>%
    group_by(county, chiari_type) %>%
    summarise(
      method1b_cases = sum(method1b_cases, na.rm = TRUE),
      DALYs_mtd1b    = sum(DALYs_mtd1b,   na.rm = TRUE),
      pop_total      = sum(pop_total,       na.rm = TRUE),
      .groups = "drop"
    ) %>%
    mutate(
      prev_mtd1b = round(safe_div(method1b_cases, pop_total) * 1e5, 3),
      Year       = "2022-2025"
    )
  
  # Align county names to shapefile
  align_county <- function(df) {
    df %>%
      mutate(county_alias = str_to_title(str_trim(county))) %>%
      mutate(county_alias = recode(county_alias, !!!county_alias))
  }
  
  daly_plot_data <- bind_rows(daly_base, daly_overall) %>%
    align_county()
  
  types_to_plot <- unique(daly_plot_data$chiari_type)
  
  # --- Loop over chiari_type and year -----------------------------------------
  for (ct in types_to_plot) {
    
    ct_slug <- str_replace_all(ct, "[^A-Za-z0-9]", "_")
    
    for (yr in c(as.character(YEARS), "2022-2025")) {
      
      yr_label <- yr
      plot_df  <- daly_plot_data %>%
        filter(chiari_type == ct, as.character(Year) == yr_label)
      
      map_df <- kenya_shp %>%
        left_join(plot_df, by = "county_alias")
      
      # Prevalence map
      prev_map <- ggplot(map_df) +
        geom_sf(aes(fill = prev_mtd1b), colour = "white", linewidth = 0.3) +
        scale_fill_viridis_c(option = "plasma", na.value = "grey85",
                             name = "Prev\n(per 100k)") +
        labs(
          title    = paste0("Prevalence — ", ct),
          subtitle = paste0("Method 1b (Level 4-6) | ", yr_label)
        ) +
        map_theme
      
      # DALY map
      daly_map <- ggplot(map_df) +
        geom_sf(aes(fill = DALYs_mtd1b), colour = "white", linewidth = 0.3) +
        scale_fill_viridis_c(option = "inferno", na.value = "grey85",
                             name = "DALYs") +
        labs(
          title    = paste0("DALYs — ", ct),
          subtitle = paste0("Method 1b (Level 4-6) | ", yr_label)
        ) +
        map_theme
      
      # County bar (top 15)
      bar_df <- plot_df %>%
        arrange(desc(DALYs_mtd1b)) %>%
        slice_head(n = 15) %>%
        mutate(county = fct_reorder(county, DALYs_mtd1b))
      
      bar_p <- ggplot(bar_df,
                      aes(x = county, y = DALYs_mtd1b, fill = prev_mtd1b)) +
        geom_col() +
        coord_flip() +
        scale_fill_viridis_c(option = "inferno", name = "Prev/100k") +
        labs(title = "Top 15 Counties — DALYs",
             x = NULL, y = "DALYs (crude)") +
        bar_theme
      
      combined_map <- (prev_map | daly_map | bar_p) +
        plot_annotation(
          title    = paste0(DISEASE_LABEL, " | ", ct, " | ", yr_label),
          subtitle = paste0(INTERV_ID, " — Method 1b | DHIS2 M&M Tracker"),
          theme    = theme(
            plot.title    = element_text(face = "bold", size = 11),
            plot.subtitle = element_text(size = 9, colour = "grey40")
          )
        )
      
      fname <- paste0(INTERV_ID, "_03_map_", ct_slug, "_", yr_label, ".png")
      ggsave_safe(fname, combined_map, width = 18, height = 7)
    }
    
    # --- Combined panel for all individual years (no "2022-2025") -----------
    year_maps <- lapply(as.character(YEARS), function(yr) {
      plot_df <- daly_plot_data %>%
        filter(chiari_type == ct, as.character(Year) == yr)
      map_df <- kenya_shp %>%
        left_join(plot_df, by = "county_alias")
      ggplot(map_df) +
        geom_sf(aes(fill = DALYs_mtd1b), colour = "white", linewidth = 0.3) +
        scale_fill_viridis_c(option = "inferno", na.value = "grey85",
                             name = "DALYs") +
        labs(title = yr) +
        map_theme +
        theme(plot.title = element_text(size = 8, face = "bold", hjust = 0.5))
    })
    
    combined_years_panel <- wrap_plots(year_maps, nrow = 1) +
      plot_annotation(
        title    = paste0(DISEASE_LABEL, " — DALYs by Year | ", ct),
        subtitle = paste0(INTERV_ID, " — Method 1b"),
        theme    = theme(
          plot.title    = element_text(face = "bold", size = 11),
          plot.subtitle = element_text(size = 9)
        )
      )
    
    ggsave_safe(
      paste0(INTERV_ID, "_04_daly_allyears_", ct_slug, ".png"),
      combined_years_panel, width = 20, height = 6
    )
  }
  
  # --- Overall maps (summed 2022-2025) across all types -----------------------
  overall_all_types <- daly_overall %>%
    group_by(county, county_alias) %>%
    summarise(
      method1b_cases = sum(method1b_cases, na.rm = TRUE),
      DALYs_mtd1b    = sum(DALYs_mtd1b,   na.rm = TRUE),
      pop_total      = sum(pop_total,       na.rm = TRUE),
      .groups = "drop"
    ) %>%
    mutate(prev_mtd1b = round(safe_div(method1b_cases, pop_total) * 1e5, 3))
  
  overall_map_df <- kenya_shp %>%
    left_join(overall_all_types, by = "county_alias")
  
  overall_prev_map <- ggplot(overall_map_df) +
    geom_sf(aes(fill = prev_mtd1b), colour = "white", linewidth = 0.3) +
    scale_fill_viridis_c(option = "plasma", na.value = "grey85",
                         name = "Prev (per 100k)") +
    labs(title    = "Overall Prevalence (2022-2025)",
         subtitle = "Method 1b | All Types") +
    map_theme
  
  overall_daly_map <- ggplot(overall_map_df) +
    geom_sf(aes(fill = DALYs_mtd1b), colour = "white", linewidth = 0.3) +
    scale_fill_viridis_c(option = "inferno", na.value = "grey85",
                         name = "DALYs") +
    labs(title    = "Overall DALYs (2022-2025)",
         subtitle = "Method 1b | All Types") +
    map_theme
  
  overall_panel <- (overall_prev_map | overall_daly_map) +
    plot_annotation(
      title    = paste0(DISEASE_LABEL, " — National Overview (2022–2025)"),
      subtitle = paste0(INTERV_ID, " — Method 1b | DHIS2 M&M Tracker"),
      theme    = theme(
        plot.title    = element_text(face = "bold", size = 12),
        plot.subtitle = element_text(size = 9, colour = "grey40")
      )
    )
  
  ggsave_safe(paste0(INTERV_ID, "_05_overall_maps.png"),
              overall_panel, width = 16, height = 7)
  
} else {
  message("Map plots skipped (shapefile unavailable).")
}

# =============================================================================
# 20-D: NATIONAL TREND LINES
# =============================================================================

# Prevalence trends per 100k
prev_trend <- national_summary_chiari %>%
  group_by(Year) %>%
  summarise(
    pop_total          = sum(pop_total,        na.rm = TRUE),
    cases_observed   = sum(cases_observed, na.rm = TRUE),
    method1_cases      = sum(method1_cases,    na.rm = TRUE),
    method1b_cases     = sum(method1b_cases,   na.rm = TRUE),
    method2_cases      = sum(method2_cases,    na.rm = TRUE),
    method3_cases      = sum(method3_cases,    na.rm = TRUE),
    method5_cases      = sum(method5_cases,    na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(
    Observed              = safe_div(cases_observed, pop_total) * 1e5,
    `Method 1 (Facility)` = safe_div(method1_cases,   pop_total) * 1e5,
    `Method 1b (L4-6)`    = safe_div(method1b_cases,  pop_total) * 1e5,
    `Method 2 (Catchment)`= safe_div(method2_cases,   pop_total) * 1e5,
    `Method 3 (Bed Cap.)` = safe_div(method3_cases,   pop_total) * 1e5,
    `Method 5 (MOH 718)`  = safe_div(method5_cases,   pop_total) * 1e5
  ) %>%
  pivot_longer(cols = c(Observed, starts_with("Method")),
               names_to = "Method", values_to = "Prevalence_100k") %>%
  mutate(Method = factor(Method, levels = names(METHOD_PALETTE)))

trend_prev_plot <- ggplot(prev_trend,
                          aes(x = Year, y = Prevalence_100k, colour = Method, group = Method)) +
  geom_line(linewidth = 1) +
  geom_point(size = 3) +
  scale_colour_manual(values = METHOD_PALETTE) +
  scale_x_continuous(breaks = YEARS) +
  labs(
    title    = paste0(DISEASE_LABEL, " — National Prevalence Trend (per 100,000)"),
    subtitle = paste0(INTERV_ID, " | DHIS2 M&M Tracker | 2022–2025"),
    x        = "Year",
    y        = "Prevalence per 100,000",
    colour   = "Method"
  ) +
  bar_theme +
  theme(legend.position = "bottom")

ggsave_safe(paste0(INTERV_ID, "_06_national_prevalence_trend.png"),
            trend_prev_plot, width = 12, height = 7)

# DALYs trend
daly_trend <- chiari_df %>%
  group_by(Year) %>%
  summarise(
    Observed              = sum(DALYs_unadj_crude, na.rm = TRUE),
    `Method 1 (Facility)` = sum(DALYs_m1_crude,   na.rm = TRUE),
    `Method 1b (L4-6)`    = sum(DALYs_m1b_crude,  na.rm = TRUE),
    `Method 2 (Catchment)`= sum(DALYs_m2_crude,   na.rm = TRUE),
    `Method 3 (Bed Cap.)` = sum(DALYs_m3_crude,   na.rm = TRUE),
    `Method 5 (MOH 718)`  = sum(DALYs_m5_crude,   na.rm = TRUE),
    .groups = "drop"
  ) %>%
  pivot_longer(cols = -Year,
               names_to = "Method", values_to = "DALYs") %>%
  mutate(Method = factor(Method, levels = names(METHOD_PALETTE)))

trend_daly_plot <- ggplot(daly_trend,
                          aes(x = Year, y = DALYs, colour = Method, group = Method)) +
  geom_line(linewidth = 1) +
  geom_point(size = 3) +
  scale_colour_manual(values = METHOD_PALETTE) +
  scale_x_continuous(breaks = YEARS) +
  scale_y_continuous(labels = comma) +
  labs(
    title    = paste0(DISEASE_LABEL, " — National DALYs Trend"),
    subtitle = paste0(INTERV_ID, " | DHIS2 M&M Tracker | 2022–2025"),
    x        = "Year",
    y        = "DALYs (crude)",
    colour   = "Method"
  ) +
  bar_theme +
  theme(legend.position = "bottom")

ggsave_safe(paste0(INTERV_ID, "_07_national_daly_trend.png"),
            trend_daly_plot, width = 12, height = 7)

# =============================================================================
# SAVED FILES MANIFEST
# =============================================================================

cat("\n", strrep("=", 70), "\n")
cat("  SAVED FILES MANIFEST\n")
cat(strrep("=", 70), "\n")
cat("  Excel workbook:\n    ", OUTPUT_FILE, "\n\n")
cat("  Plots (", length(saved_files), " files):\n", sep = "")
for (f in saved_files) cat("    ", f, "\n")
cat(strrep("=", 70), "\n")