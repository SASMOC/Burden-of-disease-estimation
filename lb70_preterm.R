# =============================================================================
# INTERV-2026-01-06-0026-LB70.0 Craniosynostosis Repair / Release Suturectomy - COMPLETE BURDEN OF DISEASE ANALYSIS
# =============================================================================
# DISEASE: Disorders related to length of gestation & fetal growth
# ICD-11: LB70.0 Craniosynostosis Repair / Release Suturectomy
# DISABILITY WEIGHT: 0.079 (GBD 2019)
# RR FOR MORTALITY: 3.2 (GBD 2019)
# DATA SOURCE: DHIS2 M&M Tracker ONLY (No KHIS Aggregate)
# METHODS: M1 (Facility), M2 (Catchment), M3 (Bed Capacity), 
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
  "scales", "knitr", "kableExtra", "ggplot2", "patchwork"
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
  code = "lb70",
  label = "Craniosynostosis Repair / Release Suturectomy",
  icd11 = "LB70.0",
  dw = 0.079,
  rr = 1.0,
  age_limit_upper = 11,  # Years
  year_start = 2022,
  year_end = 2025,
  dw_source = "GBD 2019",
  rr_source = "GBD 2019",
  methods = c("Unadjusted", "M1_Facility", "M2_Catchment", 
              "M3_BedCapacity", "M1b_Level4-6", "M5_MOH718", "Method0_KHIS Aggregate")
)

# Output configuration
OUTPUT_CONFIG <- list(
  dir = "Outputs",
  prefix = "Craniosynostosis Repair_Release Suturectomy",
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

# -----------------------------------------------------------------------------
# 4. DATA PREPARATION
# -----------------------------------------------------------------------------

cat("\n", rep("=", 100), "\n", sep = "")
cat("LB70 - PRETERM BIRTH BURDEN OF DISEASE ANALYSIS\n")
cat(rep("=", 100), "\n\n", sep = "")

# 4.1 Prepare main dataframe
cat("[1] Preparing main data frame...\n")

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

# 4.2 Filter LB70 records
cat("[2] Filtering LB70 records...\n")

lb70_raw <- df_dfs %>%
  filter(grepl("lb70",Final_Code,ignore.case = TRUE),
    `Age years` < DISEASE_CONFIG$age_limit_upper,
    Year >= DISEASE_CONFIG$year_start,
    Year <= DISEASE_CONFIG$year_end
  ) %>%
  mutate(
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
    county = fix_county_names(county.x),
    keph_level_name = keph_level_name.x
    )
  

cat("   Records found:", nrow(lb70_raw), "\n")

# 4.3 Display age distribution
cat("\n[3] Age distribution:\n")
lb70_raw %>%
  group_by(`Age years categorical`) %>%
  summarise(Count = n(), .groups = "drop") %>%
  print()

# 4.4 Aggregate by strata
cat("\n[4] Aggregating by strata...\n")
lb70_strata <- aggregate_by_strata(lb70_raw)
cat("   Strata rows:", nrow(lb70_strata), "\n")

# -----------------------------------------------------------------------------
# 5. METHOD IMPLEMENTATIONS
# -----------------------------------------------------------------------------

cat("\n[5] Computing estimates using all methods...\n")

# 5.1 Method 1: Facility-Level Weighting
mtd1 <- lb70_strata %>%
  left_join(
    weightings %>% dplyr::select(county, `Keph level`, weights_by_facility),
    by = c("county", "keph_level_name" = "Keph level")
  ) %>%
  mutate(cases_weighted = round(safe_div(cases, weights_by_facility), 0)) %>%
  group_by(county, gender, `Age years categorical`, Year, 
           `M&MCCoD  Reporting Mode`) %>%
  summarise(
    cases_total = sum(cases, na.rm = TRUE),
    estimated_cases_total = sum(cases_weighted, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  left_join(pop_lookup, by = POP_KEYS)

# 5.2 Method 2: Catchment Population Weighting
mtd2 <- lb70_strata %>%
  left_join(
    weightings %>%
      dplyr::select(county, `Keph level`, weight_by_catchment_pop) %>%
      filter(!is.na(weight_by_catchment_pop)),
    by = c("county", "keph_level_name" = "Keph level")
  ) %>%
  mutate(cases_weighted = round(safe_div(cases, weight_by_catchment_pop), 0)) %>%
  group_by(county, gender, `Age years categorical`, Year, 
           `M&MCCoD  Reporting Mode`) %>%
  summarise(
    cases_total = sum(cases, na.rm = TRUE),
    estimated_cases_total = sum(cases_weighted, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  left_join(pop_lookup, by = POP_KEYS)

# 5.3 Method 3: Bed Capacity Weighting
mtd3 <- lb70_strata %>%
  left_join(
    weightings %>%
      dplyr::select(county, weght_by_bedcapacity) %>%
      filter(!is.na(weght_by_bedcapacity)),
    by = "county"
  ) %>%
  mutate(cases_weighted = round(safe_div(cases, weght_by_bedcapacity), 0)) %>%
  group_by(county, gender, `Age years categorical`, Year, 
           `M&MCCoD  Reporting Mode`) %>%
  summarise(
    cases_total = sum(cases, na.rm = TRUE),
    estimated_cases_total = sum(cases_weighted, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  left_join(pop_lookup, by = POP_KEYS)

# 5.4 Method 1b: Level 4-6 Reporting Rate
mtd1b <- lb70_strata %>%
  left_join(
    weightings %>%
      dplyr::select(county, `weights by_level_4_6`) %>%
      filter(!is.na(`weights by_level_4_6`)),
    by = "county"
  ) %>%
  mutate(cases_weighted = round(safe_div(cases, `weights by_level_4_6`), 0)) %>%
  group_by(county, gender, `Age years categorical`, Year, 
           `M&MCCoD  Reporting Mode`) %>%
  summarise(
    cases_total = sum(cases, na.rm = TRUE),
    estimated_cases_total = sum(cases_weighted, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  left_join(pop_lookup, by = POP_KEYS) %>%
  rename(level4_level6_method = estimated_cases_total)

# 5.5 Method 5: MOH 718 Reporting Rate
mtd5 <- lb70_strata %>%
  left_join(moh_718_rate, by = c("Year" = "year", "county")) %>%
  mutate(cases_weighted = round(safe_div(cases, rate1 / 100), 0)) %>%
  group_by(county, gender, `Age years categorical`, Year, 
           `M&MCCoD  Reporting Mode`) %>%
  summarise(
    cases_total = sum(cases, na.rm = TRUE),
    estimated_cases_total = sum(cases_weighted, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  left_join(pop_lookup, by = POP_KEYS) %>%
  rename(MOH_718_reporting_rate = estimated_cases_total)

# 5.6 Combine all methods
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

# 5.7 Annual totals by method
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
# 6. MORBIDITY ANALYSIS (YLD)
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
    ## Crude prevalence 
    
    # prev_unadjusted_crude = round(safe_div(cases_unadjusted, population_total) , 3),
    # prev_method1_crude = round(safe_div(method1_cases, population_total) , 3),
    # prev_method2_crude = round(safe_div(method2_cases, population_total) , 3),
    # prev_method3_crude = round(safe_div(method3_cases, population_total) , 3),
    # prev_method1b_crude = round(safe_div(method1b_cases, population_total), 3),
    # prev_method5_crude = round(safe_div(method5_cases, population_total) , 3),
    
    
    # Prevalence rates (per 100,000)
    prev_unadjusted = round(safe_div(cases_unadjusted, population_total) * 1e5, 3),
    prev_method1 = round(safe_div(method1_cases, population_total) * 1e5, 3),
    prev_method2 = round(safe_div(method2_cases, population_total) * 1e5, 3),
    prev_method3 = round(safe_div(method3_cases, population_total) * 1e5, 3),
    prev_method1b = round(safe_div(method1b_cases, population_total) * 1e5, 3),
    prev_method5 = round(safe_div(method5_cases, population_total) * 1e5, 3),
    
    # YLD = Prevalence × Disability Weight
    yld_unadjusted = cases_unadjusted * DISEASE_CONFIG$dw,
    yld_method1 = method1_cases * DISEASE_CONFIG$dw,
    yld_method2 = method2_cases * DISEASE_CONFIG$dw,
    yld_method3 = method3_cases * DISEASE_CONFIG$dw,
    yld_method1b = method1b_cases * DISEASE_CONFIG$dw,
    yld_method5 = method5_cases * DISEASE_CONFIG$dw,
    
    # YLD rates (per 100,000)
    yld_rate_unadjusted = prev_unadjusted * DISEASE_CONFIG$dw,
    yld_rate_method1 = prev_method1 * DISEASE_CONFIG$dw,
    yld_rate_method2 = prev_method2 * DISEASE_CONFIG$dw,
    yld_rate_method3 = prev_method3 * DISEASE_CONFIG$dw,
    yld_rate_method1b = prev_method1b * DISEASE_CONFIG$dw,
    yld_rate_method5 = prev_method5 * DISEASE_CONFIG$dw
  )

# -----------------------------------------------------------------------------
# 7. MORTALITY ANALYSIS (YLL)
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
    yll_rate_method5 = safe_div(deaths_method5,population) * 1e5 * life_expectancy
  )

# -----------------------------------------------------------------------------
# 8. COMPLETE LB70 DATAFRAME (DALYs)
# -----------------------------------------------------------------------------

cat("\n[9] Building complete LB70 dataframe with DALYs...\n")

lb70_complete <- morbidity_data %>%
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
    daly_rate_unadjusted = yll_rate_unadjusted + yld_rate_unadjusted,
    daly_rate_method1 = yll_rate_method1 + yld_rate_method1,
    daly_rate_method2 = yll_rate_method2 + yld_rate_method2,
    daly_rate_method3 = yll_rate_method3 + yld_rate_method3,
    daly_rate_method1b = yll_rate_method1b + yld_rate_method1b,
    daly_rate_method5 = yll_rate_method5 + yld_rate_method5
  ) %>%
  filter(!is.na(county))

cat("   Complete dataset rows:", nrow(lb70_complete), "\n")

# -----------------------------------------------------------------------------
# 9. NATIONAL SUMMARY
# -----------------------------------------------------------------------------

cat("\n[10] Generating national summary...\n")

national_summary <- lb70_complete %>%
  filter(!is.na(gender), !is.na(`Age years categorical`)) %>%
  group_by(Year, gender, `Age years categorical`) %>%
  summarise(
    # Population
    population_total = sum(population_total, na.rm = TRUE),
    
    # Cases
    cases_unadjusted = sum(cases_unadjusted, na.rm = TRUE),
    cases_method1 = sum(method1_cases, na.rm = TRUE),
    cases_method2 = sum(method2_cases, na.rm = TRUE),
    cases_method3 = sum(method3_cases, na.rm = TRUE),
    cases_method1b = sum(method1b_cases, na.rm = TRUE),
    cases_method5 = sum(method5_cases, na.rm = TRUE),
    
    # Prevalence rates
    prev_unadjusted = round(safe_div(cases_unadjusted, population_total) * 1e5, 3),
    prev_method1 = round(safe_div(cases_method1, population_total) * 1e5, 3),
    prev_method2 = round(safe_div(cases_method2, population_total) * 1e5, 3),
    prev_method3 = round(safe_div(cases_method3, population_total) * 1e5, 3),
    prev_method1b = round(safe_div(cases_method1b, population_total) * 1e5, 3),
    prev_method5 = round(safe_div(cases_method5, population_total) * 1e5, 3),
    
    # Deaths
    deaths_unadjusted = sum(deaths_unadjusted, na.rm = TRUE),
    deaths_method1 = sum(deaths_method1, na.rm = TRUE),
    deaths_method2 = sum(deaths_method2, na.rm = TRUE),
    deaths_method3 = sum(deaths_method3, na.rm = TRUE),
    deaths_method1b = sum(deaths_method1b, na.rm = TRUE),
    deaths_method5 = sum(deaths_method5, na.rm = TRUE),
    
    # YLD
    yld_unadjusted = sum(yld_unadjusted, na.rm = TRUE),
    yld_method1 = sum(yld_method1, na.rm = TRUE),
    yld_method2 = sum(yld_method2, na.rm = TRUE),
    yld_method3 = sum(yld_method3, na.rm = TRUE),
    yld_method1b = sum(yld_method1b, na.rm = TRUE),
    yld_method5 = sum(yld_method5, na.rm = TRUE),
    
    # YLL
    yll_unadjusted = sum(yll_unadjusted, na.rm = TRUE),
    yll_method1 = sum(yll_method1, na.rm = TRUE),
    yll_method2 = sum(yll_method2, na.rm = TRUE),
    yll_method3 = sum(yll_method3, na.rm = TRUE),
    yll_method1b = sum(yll_method1b, na.rm = TRUE),
    yll_method5 = sum(yll_method5, na.rm = TRUE),
    
    # Crude DALYs
    dalys_unadjusted = sum(dalys_unadjusted, na.rm = TRUE),
    dalys_method1 = sum(dalys_method1, na.rm = TRUE),
    dalys_method2 = sum(dalys_method2, na.rm = TRUE),
    dalys_method3 = sum(dalys_method3, na.rm = TRUE),
    dalys_method1b = sum(dalys_method1b, na.rm = TRUE),
    dalys_method5 = sum(dalys_method5, na.rm = TRUE),
    
    # DALY rates
    daly_rate_unadjusted = sum(daly_rate_unadjusted, na.rm = TRUE),
    daly_rate_method1 = sum(daly_rate_method1, na.rm = TRUE),
    daly_rate_method2 = sum(daly_rate_method2, na.rm = TRUE),
    daly_rate_method3 = sum(daly_rate_method3, na.rm = TRUE),
    daly_rate_method1b = sum(daly_rate_method1b, na.rm = TRUE),
    daly_rate_method5 = sum(daly_rate_method5, na.rm = TRUE),
    
    .groups = "drop"
  )

# -----------------------------------------------------------------------------
# 10. ANNUAL TOTALS
# -----------------------------------------------------------------------------

cat("\n[11] Computing annual totals...\n")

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
    
    # DALY rates (per 100,000)
    daly_rate_unadjusted = round(sum(daly_rate_unadjusted), 2),
    daly_rate_method1 = round(sum(daly_rate_method1), 2),
    daly_rate_method2 = round(sum(daly_rate_method2), 2),
    daly_rate_method3 = round(sum(daly_rate_method3), 2),
    daly_rate_method1b = round(sum(daly_rate_method1b), 2),
    daly_rate_method5 = round(sum(daly_rate_method5), 2),
    
    .groups = "drop"
  )

cat("\n=== LB70 Annual Totals ===\n")
print(annual_totals)

# -----------------------------------------------------------------------------
# 11. SUMMARY STATISTICS WITH 95% CI
# -----------------------------------------------------------------------------

cat("\n[12] Computing summary statistics with 95% CI...\n")

# Get total population
total_population <- lb70_complete %>%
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
  daly_rate <- safe_div(total_dalys, total_population)
  yld_rate <- safe_div(total_yld, total_population)
  yll_rate <- safe_div(total_yll, total_population)
  
  # CI for rates
  prev_lo <- safe_div(ci_cases$lo, total_population) * 1e5
  prev_hi <- safe_div(ci_cases$hi, total_population) * 1e5
  mort_lo <- safe_div(ci_deaths$lo, total_population) * 1e5
  mort_hi <- safe_div(ci_deaths$hi, total_population) * 1e5
  daly_rate_lo <- safe_div(ci_dalys$lo, total_population) * 1e5
  daly_rate_hi <- safe_div(ci_dalys$hi, total_population) * 1e5
  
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
  compute_method_summary(lb70_complete, "cases_unadjusted", "deaths_unadjusted",
                         "yld_unadjusted", "yll_unadjusted", "dalys_unadjusted",
                         "daly_rate_unadjusted", "Unadjusted"),
  compute_method_summary(lb70_complete, "method1_cases", "deaths_method1",
                         "yld_method1", "yll_method1", "dalys_method1",
                         "daly_rate_method1", "Method 1 (Facility)"),
  compute_method_summary(lb70_complete, "method2_cases", "deaths_method2",
                         "yld_method2", "yll_method2", "dalys_method2",
                         "daly_rate_method2", "Method 2 (Catchment)"),
  compute_method_summary(lb70_complete, "method3_cases", "deaths_method3",
                         "yld_method3", "yll_method3", "dalys_method3",
                         "daly_rate_method3", "Method 3 (Bed Capacity)"),
  compute_method_summary(lb70_complete, "method1b_cases", "deaths_method1b",
                         "yld_method1b", "yll_method1b", "dalys_method1b",
                         "daly_rate_method1b", "Method 1b (Level 4-6)"),
  compute_method_summary(lb70_complete, "method5_cases", "deaths_method5",
                         "yld_method5", "yll_method5", "dalys_method5",
                         "daly_rate_method5", "Method 5 (MOH 718)")
)

# -----------------------------------------------------------------------------
# 12. AGE-STANDARDIZED RATES
# -----------------------------------------------------------------------------

cat("\n[13] Computing age-standardized rates...\n")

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
  Unadjusted = compute_asr_all_methods(lb70_complete, "cases_unadjusted", "deaths_unadjusted", "population_total"),
  Method1 = compute_asr_all_methods(lb70_complete, "method1_cases", "deaths_method1", "population_total"),
  Method2 = compute_asr_all_methods(lb70_complete, "method2_cases", "deaths_method2", "population_total"),
  Method3 = compute_asr_all_methods(lb70_complete, "method3_cases", "deaths_method3", "population_total"),
  Method1b = compute_asr_all_methods(lb70_complete, "method1b_cases", "deaths_method1b", "population_total"),
  Method5 = compute_asr_all_methods(lb70_complete, "method5_cases", "deaths_method5", "population_total")
)

# Format ASR results
asr_summary <- tibble(
  Method = names(asr_results),
  `ASR Prevalence` = map_dbl(asr_results, ~ .x$asr_cases),
  `ASR Mortality` = map_dbl(asr_results, ~ .x$asr_deaths)
)

# -----------------------------------------------------------------------------
# 13. EXPORT TO EXCEL
# -----------------------------------------------------------------------------cat("\n[14] Exporting results to Excel...\n")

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

## add the intervention code and intervention name
lb70_complete1<-lb70_complete|>
  mutate(
    `Intervention No`="INTERV-2026-01-06-0026",
    `Intervention name`="Craniosynostosis Repair / Release Suturectomy"
  )

national_summary1<-national_summary|>
  mutate(
    `Intervention No`="INTERV-2026-01-06-0026",
     `Intervention name`="Craniosynostosis Repair / Release Suturectomy"
  )
annual_totals1<-annual_totals|>
  mutate(
    `Intervention No`="INTERV-2026-01-06-0026",
     `Intervention name`="Craniosynostosis Repair / Release Suturectomy"
  )
summary_by_method1<-summary_by_method|> 
  mutate(
  `Intervention No`="INTERV-2026-01-06-0026",
   `Intervention name`="Craniosynostosis Repair / Release Suturectomy"
)
asr_summary1<-asr_summary|>
  mutate(
    `Intervention No`="INTERV-2026-01-06-0026",
     `Intervention name`="Craniosynostosis Repair / Release Suturectomy"
  )
## Rename columns =====================================================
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
## rename all the data




# 13.1 Main results
write_sheet(wb, "LB70_Complete", lb70_complete<-rename_burden(lb70_complete))
write_sheet(wb, "National_Summary", national_summary<-rename_burden(national_summary))
write_sheet(wb, "Annual_Totals", annual_totals<-rename_burden(annual_totals))
write_sheet(wb, "Summary_by_Method", summary_by_method<-rename_burden(summary_by_method))
write_sheet(wb, "ASR_Summary", asr_summary<-rename_burden(asr_summary))

# 13.2 County-level summaries
county_summary <- lb70_complete %>%
  group_by(county) %>%
  summarise(
    Population = sum(population_total, na.rm = TRUE),
    Cases = sum(cases_observed, na.rm = TRUE),
    Deaths = sum(deaths_observed, na.rm = TRUE),
    DALYs = round(sum(dalys_observed, na.rm = TRUE), 2),
    `DALY Rate` = round(safe_div(sum(dalys_observed, na.rm = TRUE), 
                                 sum(population_total, na.rm = TRUE)) * 1e5, 2),
    .groups = "drop"
  ) %>%
  arrange(desc(DALYs))|>
   mutate(
    `Intervention No`="INTERV-2026-01-06-0026",
     `Intervention name`="Craniosynostosis Repair / Release Suturectomy"
  )
  

write_sheet(wb, "County_Summary", county_summary<-rename_burden(county_summary))

# 13.3 Method comparison
method_comparison <- lb70_complete %>%
  group_by(Year) %>%
  summarise(
    Population = sum(population_total, na.rm = TRUE),
    Cases = sum(cases_observed, na.rm = TRUE),
    Deaths = sum(deaths_observed, na.rm = TRUE),
    `DALYs_Unadjusted` = round(sum(dalys_observed, na.rm = TRUE), 0),
    `DALYs_Method1` = round(sum(dalys_facility_weighting_level2_6_method, na.rm = TRUE), 0),
    `DALYs_Method2` = round(sum(dalys_probable_catchment_population_method, na.rm = TRUE), 0),
    `DALYs_Method3` = round(sum(dalys_bed_capacity_weighting_method, na.rm = TRUE), 0),
    `DALYs_Method1b` = round(sum(dalys_facility_weighting_level4_6_method, na.rm = TRUE), 0),
    `DALYs_Method5` = round(sum(dalys_MOH718_reporting_rate_method, na.rm = TRUE), 0),
    .groups = "drop"
  )

method_comparison1<-method_comparison|>
  mutate(
    `Intervention No`="INTERV-2026-01-06-0026",
     `Intervention name`="Craniosynostosis Repair / Release Suturectomy"
  )
  
  

write_sheet(wb, "Method_Comparison", method_comparison1<-rename_burden(method_comparison1))

# 13.4 Metadata
metadata <- tibble(
  Parameter = c(
    "Disease",
    "ICD-11 Code",
    "Disability Weight",
    "DW Source",
    "Relative Risk (RR)",
    "RR Source",
    "Age Restriction",
    "Time Period",
    "Data Source",
    "Methods Applied",
    "YLD Formula",
    "YLL Formula",
    "DALYs Formula",
    "CI Method",
    "PAF Method",
    "Standardization",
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
    paste0("< ", DISEASE_CONFIG$age_limit_upper, " years"),
    paste(DISEASE_CONFIG$year_start, "-", DISEASE_CONFIG$year_end),
    "DHIS2 M&M Tracker (No KHIS Aggregate)",
    paste(DISEASE_CONFIG$methods, collapse = ", "),
    "Prevalence (per 100,000) × Disability Weight",
    "Deaths × Remaining Life Expectancy (KNBS)",
    "YLL + YLD",
    "Exact Mid-P Poisson (95% CI)",
    "Levin's Formula: P(RR-1)/[P(RR-1)+1]",
    "Direct Age-Standardization (pop_lookup reference)",
    format(Sys.Date(), "%d %B %Y"),
    as.character(getRversion()),
    ifelse(.Platform$OS.type == "windows", "Windows", "Unix/Linux")
  )
)

write_sheet(wb, "Metadata", metadata)

# 13.5 Save workbook
saveWorkbook(wb, file = OUTPUT_FILE, overwrite = TRUE)
cat("\n✅ Excel file saved:\n  ", normalizePath(OUTPUT_FILE))

# -----------------------------------------------------------------------------
# 14. CONSOLE OUTPUT SUMMARY
# -----------------------------------------------------------------------------

cat("\n", rep("=", 100), "\n", sep = "")
cat("LB70 - PRETERM BIRTH BURDEN OF DISEASE - FINAL SUMMARY\n")
cat(rep("=", 100), "\n\n", sep = "")

# Key findings
cat("📊 KEY FINDINGS:\n")
cat("  Disease:", DISEASE_CONFIG$label, "\n")
cat("  ICD-11:", DISEASE_CONFIG$icd11, "\n")
cat("  Disability Weight:", DISEASE_CONFIG$dw, "\n")
cat("  Total Records:", nrow(lb70_raw), "\n")
cat("  Total Population:", fmt_n(total_population), "\n")
cat("  Age Restriction:", paste0("< ", DISEASE_CONFIG$age_limit_upper, " years"), "\n\n")

# Annual averages
annual_avg <- annual_totals %>%
  summarise(
    avg_cases = mean(cases_unadjusted, na.rm = TRUE),
    avg_deaths = mean(deaths_unadjusted, na.rm = TRUE),
    avg_dalys = mean(dalys_unadjusted, na.rm = TRUE)
  )

cat("📈 ANNUAL AVERAGES (", DISEASE_CONFIG$year_start, "-", DISEASE_CONFIG$year_end, "):\n", sep = "")
cat("  Avg Cases/Year:", fmt_n(round(annual_avg$avg_cases)), "\n")
cat("  Avg Deaths/Year:", fmt_n(round(annual_avg$avg_deaths)), "\n")
cat("  Avg DALYs/Year:", fmt_n(round(annual_avg$avg_dalys)), "\n\n")

# Method comparison
cat("📊 METHOD COMPARISON (DALYs):\n")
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
cat("    ✓ LB70_Complete - Full dataset\n")
cat("    ✓ National_Summary - National stratified results\n")
cat("    ✓ Annual_Totals - Yearly summary\n")
cat("    ✓ Summary_by_Method - Methods comparison with CI\n")
cat("    ✓ ASR_Summary - Age-standardized rates\n")
cat("    ✓ County_Summary - County-level results\n")
cat("    ✓ Method_Comparison - Yearly method comparison\n")
cat("    ✓ Metadata - Analysis documentation\n")

cat("\n", rep("=", 100), "\n", sep = "")
cat("✅ ANALYSIS COMPLETE - ", format(Sys.time(), "%Y-%m-%d %H:%M:%S"), "\n")
cat(rep("=", 100), "\n", sep = "")

# -----------------------------------------------------------------------------
# 15. OPTIONAL: INTERACTIVE VIEW
# -----------------------------------------------------------------------------

if (interactive()) {
  cat("\n🔍 Interactive view available:\n")
  View(lb70_complete)
  View(national_summary)
  View(summary_by_method)
  View(county_summary)
}

# -----------------------------------------------------------------------------
# 16. SAVE R ENVIRONMENT (Optional)
# -----------------------------------------------------------------------------

# Uncomment to save workspace
# save.image(file.path(OUTPUT_CONFIG$dir, 
#                      paste0("LB70_Workspace_", OUTPUT_CONFIG$date_stamp, ".RData")))

# =============================================================================
# END OF ANALYSIS
# =============================================================================
# =============================================================================
# plot_intervention() – drop-in visualization block for analyses/ommaya.R
# DHIS2 M&M Tracker · Intervention INTERV-2026-01-06-0026
# =============================================================================

library(dplyr)
library(tidyr)
library(ggplot2)
library(sf)
library(patchwork)
library(viridis)
library(scales)

# -----------------------------------------------------------------------------
# Helper: canonical 18-bucket age order
# -----------------------------------------------------------------------------
AGE_LEVELS <- c(
  "0-1","1-4","5-9","10-14","15-19","20-24","25-29","30-34",
  "35-39","40-44","45-49","50-54","55-59","60-64","65-69",
  "70-74","75-79","80+"
)

# -----------------------------------------------------------------------------
# Helper: harmonise county names to match GADM / kenya_sf
# -----------------------------------------------------------------------------
harmonise_county <- function(x) {
  dplyr::recode(x,
                "Elgeyo Marakwet" = "Elgeyo-Marakwet",
                "Tharaka Nithi"   = "Tharaka-Nithi"
  )
}

# =============================================================================
# MAIN FUNCTION
# =============================================================================
plot_intervention <- function(
    data,
    `Intervention No`,
    output_dir = "plots/",
    years      = 2022:2025,
    kenya_sf   = kenya_sf
) {
  
  interv_id <- `Intervention No`   # capture NSE arg as plain string
  
  # --------------------------------------------------------------------------
  # 1. Filter & clean
  # --------------------------------------------------------------------------
  d <- data |>
    dplyr::filter(`Intervention No` == interv_id,
                  Year %in% years) |>
    dplyr::mutate(
      county = harmonise_county(trimws(county)),
      gender = trimws(gender),
      `Age years categorical` = factor(
        trimws(`Age years categorical`),
        levels = AGE_LEVELS
      ),
      MOH718_reporting_rate_method_cases =
        suppressWarnings(as.numeric(MOH718_reporting_rate_method_cases)),
      prev_MOH718_reporting_rate_method =
        suppressWarnings(as.numeric(prev_MOH718_reporting_rate_method)),
      Year = as.integer(Year)
    ) |>
    dplyr::filter(!is.na(MOH718_reporting_rate_method_cases))
  
  if (nrow(d) == 0L) {
    message("[plot_intervention] No data for intervention: ", interv_id)
    return(invisible(NULL))
  }
  
  # --------------------------------------------------------------------------
  # 2. Output directories
  # --------------------------------------------------------------------------
  fig_dir <- file.path(output_dir, interv_id, "figures")
  dir.create(fig_dir, recursive = TRUE, showWarnings = FALSE)
  
  # ==========================================================================
  # 3. PYRAMID PLOT  (cases by gender × age, all years pooled)
  # ==========================================================================
  pyr_data <- d |>
    dplyr::filter(gender %in% c("Male","Female"),
                  !is.na(`Age years categorical`)) |>
    dplyr::group_by(gender, `Age years categorical`) |>
    dplyr::summarise(cases = sum(MOH718_reporting_rate_method_cases,
                                 na.rm = TRUE), .groups = "drop") |>
    dplyr::mutate(
      cases_plot = dplyr::if_else(gender == "Male", -cases, cases)
    )
  
  x_max <- max(abs(pyr_data$cases_plot), na.rm = TRUE)
  x_lim <- ceiling(x_max * 1.1)
  
  pyramid_plot <- ggplot(pyr_data,
                         aes(x = cases_plot, y = `Age years categorical`, fill = gender)) +
    geom_col(width = 0.8) +
    scale_x_continuous(
      limits = c(-x_lim, x_lim),
      labels = function(x) scales::comma(abs(x))
    ) +
    scale_fill_manual(values = c("Male" = "#4575b4", "Female" = "#d73027")) +
    labs(
      title   = paste0("Age-Sex Pyramid – Intervention ", interv_id),
      subtitle = paste0("MOH718 Cases  |  Years: ",
                        min(years), "–", max(years)),
      x       = "Number of Cases",
      y       = "Age Group",
      fill    = "Gender",
      caption = "Source: DHIS2 M&M Tracker"
    ) +
    theme_minimal(base_size = 11) +
    theme(
      plot.title    = element_text(face = "bold"),
      panel.grid.minor = element_blank()
    )
  
  pyramid_path <- file.path(fig_dir, "pyramid.png")
  ggsave(pyramid_path, pyramid_plot, width = 8, height = 7, dpi = 300)
  message("[plot_intervention] Saved: ", pyramid_path)
  
  # ==========================================================================
  # 4. YEARLY PANELS  (bar cases + choropleth prevalence, one per year)
  # ==========================================================================
  make_year_panel <- function(yr) {
    
    dy <- dplyr::filter(d, Year == yr)
    
    # ---- bar: total cases per county
    county_cases <- dy |>
      dplyr::group_by(county) |>
      dplyr::summarise(
        total_cases = sum(MOH718_reporting_rate_method_cases, na.rm = TRUE),
        .groups = "drop"
      ) |>
      dplyr::arrange(dplyr::desc(total_cases))
    
    bar <- ggplot(county_cases,
                  aes(x = total_cases,
                      y = reorder(county, total_cases))) +
      geom_col(fill = "#2166ac", width = 0.7) +
      scale_x_continuous(labels = scales::comma) +
      labs(
        title = paste0(yr, " – Cases by County"),
        x = "MOH718 Cases", y = NULL,
        caption = "Source: DHIS2 M&M Tracker"
      ) +
      theme_minimal(base_size = 9) +
      theme(plot.title = element_text(face = "bold"),
            panel.grid.minor = element_blank())
    
    # ---- map: mean prevalence
    county_prev <- dy |>
      dplyr::group_by(county) |>
      dplyr::summarise(
        mean_prev = mean(prev_MOH718_reporting_rate_method, na.rm = TRUE),
        .groups = "drop"
      )
    
    map_data <- kenya_sf |>
      dplyr::left_join(county_prev,
                       by = c("NAME_1" = "county"))
    
    choropleth <- ggplot(map_data) +
      geom_sf(aes(fill = mean_prev), colour = "white",
              linewidth = 0.25) +
      scale_fill_viridis_c(option = "plasma", na.value = "grey90",
                           name = "Prevalence",
                           labels = scales::comma) +
      labs(title = paste0(yr, " – Mean Prevalence")) +
      theme_void(base_size = 9) +
      theme(plot.title     = element_text(face = "bold"),
            legend.position = "right")
    
    patchwork::wrap_plots(bar, choropleth, ncol = 2,
                          widths = c(1, 1.2))
  }
  
  yearly_panels <- lapply(years, make_year_panel)
  yearly_plot   <- patchwork::wrap_plots(yearly_panels,
                                         ncol  = 1,
                                         nrow  = length(yearly_panels)) +
    patchwork::plot_annotation(
      title    = paste0("Yearly Cases & Prevalence – Intervention ",
                        interv_id),
      caption  = "Source: DHIS2 M&M Tracker",
      theme    = theme(plot.title = element_text(face = "bold", size = 13))
    )
  
  yearly_path <- file.path(fig_dir, "yearly_cases_prevalence.png")
  ggsave(yearly_path, yearly_plot,
         width  = 14,
         height = 5 * length(years),
         dpi    = 300,
         limitsize = FALSE)
  message("[plot_intervention] Saved: ", yearly_path)
  
  # ==========================================================================
  # 5. ALL-YEARS OVERALL PANEL
  #    – total cases aggregated; MEAN annual prevalence across all years
  # ==========================================================================
  overall_cases <- d |>
    dplyr::group_by(county) |>
    dplyr::summarise(
      total_cases = sum(MOH718_reporting_rate_method_cases, na.rm = TRUE),
      .groups = "drop"
    ) |>
    dplyr::arrange(dplyr::desc(total_cases))
  
  overall_prev <- d |>
    dplyr::group_by(county, Year) |>
    dplyr::summarise(
      annual_prev = mean(prev_MOH718_reporting_rate_method, na.rm = TRUE),
      .groups = "drop"
    ) |>
    dplyr::group_by(county) |>
    dplyr::summarise(
      mean_prev = mean(annual_prev, na.rm = TRUE),
      .groups = "drop"
    )
  
  overall_bar <- ggplot(overall_cases,
                        aes(x = total_cases, y = reorder(county, total_cases))) +
    geom_col(fill = "#1a6faf", width = 0.75) +
    scale_x_continuous(labels = scales::comma) +
    labs(
      title    = paste0(min(years), "–", max(years),
                        "  Total Cases by County"),
      subtitle = paste0("Intervention ", interv_id),
      x = "Total MOH718 Cases", y = NULL,
      caption  = "Source: DHIS2 M&M Tracker"
    ) +
    theme_minimal(base_size = 10) +
    theme(plot.title    = element_text(face = "bold"),
          plot.subtitle = element_text(colour = "grey40"),
          panel.grid.minor = element_blank())
  
  overall_map_data <- kenya_sf |>
    dplyr::left_join(overall_prev, by = c("NAME_1" = "county"))
  
  overall_map <- ggplot(overall_map_data) +
    geom_sf(aes(fill = mean_prev), colour = "white",
            linewidth = 0.25) +
    scale_fill_viridis_c(option = "plasma", na.value = "grey90",
                         name = "Mean\nPrevalence",
                         labels = scales::comma) +
    labs(
      title    = paste0(min(years), "–", max(years),
                        "  Mean Annual Prevalence"),
      subtitle = paste0("Intervention ", interv_id)
    ) +
    theme_void(base_size = 10) +
    theme(plot.title     = element_text(face = "bold"),
          plot.subtitle  = element_text(colour = "grey40"),
          legend.position = "right")
  
  overall_plot <- patchwork::wrap_plots(overall_bar, overall_map,
                                        ncol   = 2,
                                        widths = c(1, 1.3)) +
    patchwork::plot_annotation(
      title   = paste0("All-Years Summary – Intervention ", interv_id,
                       "  (", min(years), "–", max(years), ")"),
      caption = "Source: DHIS2 M&M Tracker",
      theme   = theme(plot.title = element_text(face = "bold", size = 13))
    )
  
  overall_path <- file.path(fig_dir, "yearly_cases_prevalence_overall.png")
  ggsave(overall_path, overall_plot, width = 14, height = 7, dpi = 300)
  message("[plot_intervention] Saved: ", overall_path)
  
  # --------------------------------------------------------------------------
  # 6. Return plots invisibly for interactive inspection
  # --------------------------------------------------------------------------
  invisible(list(
    pyramid = pyramid_plot,
    yearly  = yearly_plot,
    overall = overall_plot
  ))
}

# =============================================================================
# CALL SITE
# =============================================================================
intervention_code <- c("INTERV-2026-01-06-0026")

results <- lapply(
  intervention_code,
  function(ic) {
    plot_intervention(
      data            = lb70_complete1,
      `Intervention No` = ic,
      output_dir      = "plots/",
      years           = 2022:2025,
      kenya_sf        = kenya_sf
    )
  }
)