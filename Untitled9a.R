# =============================================================================
# INTERV-2026-01-06-0019	Hemispherotomy for Epilepsy-EPILEPSY BURDEN OF DISEASE ANALYSIS - COMPLETE IMPLEMENTATION
# =============================================================================
# DISEASE: Epilepsy
# ICD-11: 8A6
# DISABILITY WEIGHT: 0.336 (Joshua Solomon et al.)
# RR FOR MORTALITY: 2.5 (GBD 2019)
# DATA SOURCE: DHIS2 M&M Tracker + KHIS Aggregate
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
  "vroom", "here"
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

intervention <- tribble(
  ~intervention_name, ~`Intervention No`,
  "AKI", "INTERV-2026-01-06-0021"
)

# -----------------------------------------------------------------------------
# 1. SOURCE MASTER CLEANING PIPELINE
# -----------------------------------------------------------------------------
source("master_cleaning.R")
# source("master_aki_ckd.R")


# -----------------------------------------------------------------------------
# 2. DISEASE-SPECIFIC CONSTANTS
# -----------------------------------------------------------------------------
population<-population|>
  mutate(
    age_group = case_when(
      age_group %in%c( "4-Jan","Jan-4") ~ "1-4",
      age_group %in%c( "9-May","May-9") ~ "5-9",
      age_group %in%c( "14-Oct","Oct-14" )~ "10-14",
      TRUE ~ age_group
      
    )
  )

# Hemispherotomy indicated for drug-resistant epilepsy from unilateral hemispheric pathology
DISEASE_CONFIG <- list(
  code = "8a6",  # ICD-11 codes for Epilepsy (all subcategories - Hemispherotomy covers lesional, non-lesional, other, unspecified)
  label = "aki",
  icd11 = "8A60; 8A61; 8A6Y; 8A6Z",
  dw = 0.336,
  rr = 2.5,
  year_start = 2022,
  year_end = 2025,
  dw_source = "Joshua Solomon et al.",
  rr_source = "GBD 2019",
  methods = c("Unadjusted", "M1_Facility", "M2_Catchment", 
              "M3_BedCapacity", "M1b_Level4-6", "M5_MOH718","M0_KHIS Aggregate ")
)

# Output configuration
OUTPUT_CONFIG <- list(
  dir = "Outputs",
  prefix = "Hemispherotomy for Epilepsy_Burden_of_Disease",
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
# 4. POPULATION LOOKUP
# -----------------------------------------------------------------------------

# Shared population lookup — standardises county name and aggregates pop
pop_lookup <- population %>%
  group_by(county, year_le, age_group, sex) %>%
  summarise(pop = sum(population, na.rm = TRUE), .groups = "drop") %>%
  mutate(
    county = case_when(
      county == "Elgeyo-\n Marakwet" ~ "Elgeyo Marakwet",
      TRUE ~ county
    ),
    age_group = case_when(
      age_group %in%c( "4-Jan","Jan-4") ~ "1-4",
      age_group %in%c( "9-May","May-9") ~ "5-9",
      age_group %in%c( "14-Oct","Oct-14" )~ "10-14",
      TRUE ~ age_group
      
    )
  )

# Shared join keys
STRATA_KEYS <- c("county", "Year", "gender", "Age years categorical",
                 "M&MCCoD  Reporting Mode","icd_group")

POP_KEYS <- c(
  "county",
  "Year" = "year_le",
  "Age years categorical" = "age_group",
  "gender" = "sex"
)

# -----------------------------------------------------------------------------
# 5. DATA PREPARATION - EPILEPSY RECORDS
# -----------------------------------------------------------------------------

cat("\n", rep("=", 100), "\n", sep = "")
cat("Hemispherotomy for Epilepsy- BURDEN OF DISEASE ANALYSIS\n")
cat(rep("=", 100), "\n\n", sep = "")

cat("[1] Extracting epilepsy records from DHIS2...\n")

aki_raw <- df_dfs %>%
  filter(grepl("gb60|1f40|ja43|ja24.1|xs65|ka60|5c70|1a40.0|ba03|5a14", Final_Code, ignore.case = TRUE))|># 1f40-Severe malaruia; ja24.1-severe pre-eclampsia; ja43-post-partum heamorrage; xs65-severe sepsis; ka60 -neonatal sepsis; 5c70-volume depletion; 1a40.0-neonatal diarrhea; ba23 emergency hypertensive; 5a14-severe diabetes mellitus
  mutate(
    ## Numbers are from expert opinion
    number=case_when(
      grepl("1f40",Final_Code,ignore.case = TRUE)~coalesce(number*0.1),
      grepl("ja24",Final_Code,ignore.case = TRUE)~coalesce(number*0.4),
      grepl("ja43",Final_Code,ignore.case = TRUE)~coalesce(number*0.4),
      grepl("xs65",Final_Code,ignore.case = TRUE)~coalesce(number*0.11),
      grepl("ka60",Final_Code,ignore.case = TRUE)~coalesce(number*0.10),
      grepl("ba03",Final_Code,ignore.case = TRUE)~coalesce(number*0.03),
      grepl("5a14",Final_Code,ignore.case = TRUE)~coalesce(number*0.13),
      grepl("1a40.0",Final_Code,ignore.case = TRUE)~coalesce(number*0.08),
      grepl("5c70",Final_Code,ignore.case = TRUE)~coalesce(number*0.07),
      TRUE~number
    )
  ) %>%
  left_join(
    facilities_df %>%
      mutate(
        keph_level_name = case_when(
          code == 13939 ~ "Level 6",
          TRUE ~ keph_level_name
        )
      ),
    by = c("Organisation unit code" = "code")
  ) %>%
  mutate(
    `Age years categorical` = case_when(
      `Age years categorical` %in% c("1-2", "3-4") ~ "1-4",
      `Age years categorical` == "<1" ~ "0 - 1",
      `Age years categorical` %in% c("80-84", "85-89", "90-94", "95+") ~ "80+",
      TRUE ~ `Age years categorical`
    ),
    county = case_when(
      county == "Muranga" ~ "Murang'a",
      TRUE ~ county
    )
  ) %>%
  filter(Year >= DISEASE_CONFIG$year_start & Year <= DISEASE_CONFIG$year_end)|>
  ## Generate the grouping of ICD for all epilepsy types (lesional, non-lesional, other/unspecified) 
  mutate(
    icd_group = case_when(
      grepl("gb60", Final_Code,ignore.case = TRUE) ~ "gb60-AKI",
  TRUE ~ "Othe risk conditions"
    )
  )
table(aki_raw$age_category)

cat("   Records found:", nrow(aki_raw), "\n")
aki_raw|>group_by(
  age_category,
  
)|>tally()
# Display age distribution
cat("\n[2] Age distribution:\n")
aki_raw %>%
  group_by(`Age years categorical`) %>%
  summarise(Count = n(), .groups = "drop") %>%
  print()

# -----------------------------------------------------------------------------
# 6. KHIS AGGREGATE DATA TRIANGULATION
# -----------------------------------------------------------------------------

cat("\n[3] Loading KHIS aggregate data for triangulation...\n")

# 6a. Tracker summary by strata
summary_epilepsy <- epilepsy_raw %>%
  count(Year, county, gender, `Age years categorical`, `M&MCCoD  Reporting Mode`,icd_group) %>%
  ungroup() %>%
  arrange(`M&MCCoD  Reporting Mode`)

# 6b. County-level totals (2022 onwards)
county_summary <- summary_epilepsy %>%
  group_by(Year, county,icd_group) %>%
  summarise(cases = sum(n), .groups = "drop") %>%
  ungroup()|>
  pivot_wider(
    names_from = icd_group,
    values_from = cases,
    values_fill = list(cases = 0)
  )

# 6c. KHIS aggregate with reporting rate
cat("   Reading KHIS epilepsy data...\n")
khis_agg <- suppressMessages(suppressWarnings(
  vroom("Data for analysis HBTAP/Epilepsy.csv")
)) %>%
  mutate(
    rate = (
      `MOH 705 A Outpatient summary < 5 years Revised 2020 - Reporting rate` +
        `MOH 705 B Outpatient summary > 5 years Revised 2020 - Reporting rate`
    ) / (2 * 100),
    county = gsub(" County", "", organisationunitname)
  ) %>%
  dplyr::select(periodid, county, Epilepsy, rate) %>%
  mutate(adjusted_cases = round(safe_div(Epilepsy, rate), 0))

# 6d. Merge tracker with aggregate to derive multiplying factor
epilepsy_data <- county_summary %>%
  left_join(khis_agg, by = c("county", "Year" = "periodid")) %>%
  mutate(mult_fac = safe_div(adjusted_cases, (lesional +`non-lesional`+other_unspecified)))

## What is the proportion attributed to all epilepsy types in the tracker data
# 6e. Distribute aggregate cases using tracker proportions
mtd0_est <- summary_epilepsy %>%
  mutate(
    proportion = n / sum(n, na.rm = TRUE),
    .by = c(Year, county)
  ) %>%
  ungroup() |>
  # bring in the aggregate + multiplying factor from step 6d
  left_join(epilepsy_data, by = c("county", "Year")) %>%
  mutate(estimated_cases = round(Epilepsy * proportion, 0)) %>%
  ungroup() %>%
  dplyr::select(
    Year, county, gender, `Age years categorical`, `M&MCCoD  Reporting Mode`,icd_group,
    KHIS_Tracker = n,
    KHIS_Aggregate = Epilepsy,
    KHIS_Aggregate_reporting_rate = rate,
    KHIS_Aggregate_adjusted_cases = adjusted_cases,
    multiplying_factor = mult_fac,
    estimated_cases
  ) %>%
  mutate(
    KHIS_Aggregate_reporting_rate = paste0(KHIS_Aggregate_reporting_rate * 100, "%"),
    multiplying_factor = round(multiplying_factor, 2)
  )

cat("   KHIS triangulation complete\n")




cat("   KHIS triangulation complete\n")

# -----------------------------------------------------------------------------
# 7. CASE ESTIMATION METHODS
# -----------------------------------------------------------------------------

cat("\n[4] Computing case estimates using all methods...\n")

# Internal helper: aggregate cases by strata
aggregate_cases_pop <- function(df) {
  df %>%
    group_by(county, Year, gender, keph_level_name,
             `Age years categorical`, `M&MCCoD  Reporting Mode`,icd_group) %>%
    summarise(cases = sum(number), .groups = "drop") %>%
    mutate(
      `M&MCCoD  Reporting Mode` = case_when(
        `M&MCCoD  Reporting Mode` %in% c("Mortality", "Bid", "Unknown") ~ "Mortality",
        TRUE ~ `M&MCCoD  Reporting Mode`
      )
    )
}

# 7a. Method 1 — Facility-level weighting
mtd1 <- epilepsy_raw %>%
  aggregate_cases_pop() %>%
  left_join(
    weightings %>%
      dplyr::select(county, `Keph level`, weights_by_facility),
    by = c("county", "keph_level_name" = "Keph level")
  ) %>%
  mutate(
    cases_weighted = round(safe_div(cases, weights_by_facility), 0)
  ) %>%
  group_by(county, gender, `Age years categorical`, Year, `M&MCCoD  Reporting Mode`,icd_group) %>%
  summarise(
    cases_total = sum(cases, na.rm = TRUE),
    estimated_cases_total = sum(cases_weighted, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  left_join(pop_lookup, by = POP_KEYS)

# 7b. Method 2 — Catchment population weighting
mtd2 <- epilepsy_raw %>%
  aggregate_cases_pop() %>%
  left_join(
    weightings %>%
      dplyr::select(county, `Keph level`, weight_by_catchment_pop) %>%
      filter(!is.na(weight_by_catchment_pop)),
    by = c("county", "keph_level_name" = "Keph level")
  ) %>%
  mutate(
    cases_weighted = round(safe_div(cases, weight_by_catchment_pop), 0)
  ) %>%
  group_by(county, gender, `Age years categorical`, Year, `M&MCCoD  Reporting Mode`, icd_group) %>%
  summarise(
    cases_total = sum(cases, na.rm = TRUE),
    estimated_cases_total = sum(cases_weighted, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  left_join(pop_lookup, by = POP_KEYS)

# 7c. Method 3 — Bed capacity weighting
mtd3 <- epilepsy_raw %>%
  aggregate_cases_pop() %>%
  left_join(
    weightings %>%
      dplyr::select(county, weght_by_bedcapacity) %>%
      filter(!is.na(weght_by_bedcapacity)),
    by = "county"
  ) %>%
  mutate(
    cases_weighted = round(safe_div(cases, weght_by_bedcapacity), 0)
  ) %>%
  group_by(county, gender, `Age years categorical`, Year, `M&MCCoD  Reporting Mode`,icd_group
  ) %>%
  summarise(
    cases_total = sum(cases, na.rm = TRUE),
    estimated_cases_total = sum(cases_weighted, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  left_join(pop_lookup, by = POP_KEYS)

# 7d. Method 1b — Level 4-6 reporting rate
mtd1b <- epilepsy_raw %>%
  aggregate_cases_pop() %>%
  left_join(
    weightings %>%
      dplyr::select(county, `weights by_level_4_6`) %>%
      filter(!is.na(`weights by_level_4_6`)),
    by = "county"
  ) %>%
  mutate(
    cases_weighted = round(safe_div(cases, `weights by_level_4_6`), 0)
  ) %>%
  group_by(county, gender, `Age years categorical`, Year, `M&MCCoD  Reporting Mode`,icd_group) %>%
  summarise(
    cases_total = sum(cases, na.rm = TRUE),
    estimated_cases_total = sum(cases_weighted, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  left_join(pop_lookup, by = POP_KEYS) %>%
  rename(level4_level6_method = estimated_cases_total)

# 7e. Method 5 — MOH 718 reporting rate
mtd5 <- epilepsy_raw %>%
  aggregate_cases_pop() %>%
  left_join(
    moh_718_rate,
    by = c("Year" = "year", "county")
  ) %>%
  mutate(
    cases_weighted = round(safe_div(cases, rate1 / 100), 0)
  ) %>%
  group_by(county, gender, `Age years categorical`, Year, `M&MCCoD  Reporting Mode`,icd_group
  ) %>%
  summarise(
    cases_total = sum(cases, na.rm = TRUE),
    estimated_cases_total = sum(cases_weighted, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  left_join(pop_lookup, by = POP_KEYS) %>%
  rename(MOH_718_reporting_rate = estimated_cases_total)

# 7f. Combine all methods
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
  ) %>%
  left_join(mtd0_est, by = STRATA_KEYS)

# 7g. Annual totals by method
cat("\n[5] Annual case totals by method:\n")
combined_data %>%
  
  group_by(Year,icd_group) %>%
  summarise(
    Unadjusted = sum(cases_total, na.rm = TRUE),
    Method1 = sum(estimated_cases_total, na.rm = TRUE),
    Method2 = sum(mtd2, na.rm = TRUE),
    Method3 = sum(mtd3, na.rm = TRUE),
    Method1b = sum(level4_level6_method, na.rm = TRUE),
    Method5 = sum(MOH_718_reporting_rate, na.rm = TRUE),
    KHIS = sum(KHIS_Aggregate_adjusted_cases, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  print()

# -----------------------------------------------------------------------------
# 8. MORBIDITY ANALYSIS (YLD)
# -----------------------------------------------------------------------------

cat("\n[6] Computing morbidity (YLD)...\n")

morbidity_data <- combined_data %>%
  filter(`M&MCCoD  Reporting Mode` == "Morbidity") %>%
  # pivot_wider(names_from = icd_group,
  #             values_from = estimated_cases, values_fill = 0)|>
  # mutate(pop=lesional+`non-lesional`)|>
  group_by(county, Year, gender, `Age years categorical`,icd_group) %>%
  summarise(
    population_total = sum(unique(KHIS_Aggregate, na.rm = TRUE)),
    cases_unadjusted = sum(cases_total, na.rm = TRUE),
    method1_cases = sum(estimated_cases_total, na.rm = TRUE),
    method2_cases = sum(mtd2, na.rm = TRUE),
    method3_cases = sum(mtd3, na.rm = TRUE),
    method1b_cases = sum(level4_level6_method, na.rm = TRUE),
    method5_cases = sum(MOH_718_reporting_rate, na.rm = TRUE),
    method0_cases = sum(KHIS_Aggregate_adjusted_cases, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  ## No icd_group filter - Hemispherotomy covers ALL epilepsy types %>%
  mutate(
    # Prevalence rates (per 100,000)
    prev_unadjusted = round(safe_div(cases_unadjusted, population_total) * 1e5, 3),
    prev_method1 = round(safe_div(method1_cases, population_total) * 1e5, 3),
    prev_method2 = round(safe_div(method2_cases, population_total) * 1e5, 3),
    prev_method3 = round(safe_div(method3_cases, population_total) * 1e5, 3),
    prev_method1b = round(safe_div(method1b_cases, population_total) * 1e5, 3),
    prev_method5 = round(safe_div(method5_cases, population_total) * 1e5, 3),
    prev_method0 = round(safe_div(method0_cases, population_total) * 1e5, 3),
    
    # YLD = Prevalence × Disability Weight
    yld_unadjusted = cases_unadjusted * 0.336,
    yld_method1 = method1_cases * 0.336,
    yld_method2 = method2_cases * 0.336,
    yld_method3 = prev_method3 * 0.336,
    yld_method1b = method1b_cases * 0.336,
    yld_method5 = method5_cases * 0.336,
    yld_method0 = method0_cases * 0.336,
    
    ## YLD prevalence rate
    yld_unadjusted_rate=prev_unadjusted*0.336,
    yld_method1_rate=prev_method1*0.336,
    yld_method2_rate=prev_method2*0.336,
    yld_method3_rate=prev_method3*0.336,
    yld_method1b_rate=prev_method1b*0.336,
    yld_method5_rate=prev_method5*0.336,
    yld_method0_rate=prev_method0*0.336
  )

# -----------------------------------------------------------------------------
# 9. MORTALITY ANALYSIS (YLL)
# -----------------------------------------------------------------------------

cat("\n[7] Computing mortality (YLL)...\n")

mortality_data <- combined_data %>%
  filter(`M&MCCoD  Reporting Mode` == "Mortality") %>%
  group_by(county, Year, gender, `Age years categorical`,icd_group) %>%
  summarise(
    deaths_unadjusted = sum(cases_total, na.rm = TRUE),
    deaths_method1 = sum(estimated_cases_total, na.rm = TRUE),
    deaths_method2 = sum(mtd2, na.rm = TRUE),
    deaths_method3 = sum(mtd3, na.rm = TRUE),
    deaths_method1b = sum(level4_level6_method, na.rm = TRUE),
    deaths_method5 = sum(MOH_718_reporting_rate, na.rm = TRUE),
    deaths_method0 = sum(KHIS_Aggregate_adjusted_cases, na.rm = TRUE),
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
    yll_method0 = deaths_method0 * life_expectancy,
    
    # YLL rates (per 100,000)
    yll_rate_unadjusted = safe_div(deaths_unadjusted, population) * 1e5 * life_expectancy,
    yll_rate_method1 = safe_div(deaths_method1, population) * 1e5 * life_expectancy,
    yll_rate_method2 = safe_div(deaths_method2, population) * 1e5 * life_expectancy,
    yll_rate_method3 = safe_div(deaths_method3, population) * 1e5 * life_expectancy,
    yll_rate_method1b = safe_div(deaths_method1b, population) * 1e5 * life_expectancy,
    yll_rate_method5 = safe_div(deaths_method5, population) * 1e5 * life_expectancy,
    yll_rate_method0 = safe_div(deaths_method0, population) * 1e5 * life_expectancy
  )

# -----------------------------------------------------------------------------
# 10. COMPLETE EPILEPSY DATAFRAME (DALYs)
# -----------------------------------------------------------------------------

cat("\n[8] Building complete epilepsy dataframe with DALYs...\n")

epilepsy_complete <- morbidity_data %>%
  full_join(
    mortality_data,
    by = c("county", "Year", "gender", "Age years categorical","icd_group")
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
    dalys_method0 = yll_method0 + yld_method0,
    
    # DALY rates (per 100,000)
    daly_rate_unadjusted = yll_rate_unadjusted + yld_unadjusted_rate,
    daly_rate_method1 = yll_rate_method1 + yld_method1_rate,
    daly_rate_method2 = yll_rate_method2 + yld_method2_rate,
    daly_rate_method3 = yll_rate_method3 + yld_method3_rate,
    daly_rate_method1b = yll_rate_method1b + yld_method1b_rate,
    daly_rate_method5 = yll_rate_method5 + yld_method5_rate,
    daly_rate_method0 = yll_rate_method0 + yld_method0_rate
  ) %>%
  filter(!is.na(county))

cat("   Complete dataset rows:", nrow(epilepsy_complete), "\n")

# -----------------------------------------------------------------------------
# 11. NATIONAL SUMMARY
# -----------------------------------------------------------------------------

cat("\n[9] Generating national summary...\n")

national_summary <- epilepsy_complete %>%
  filter(!is.na(gender), !is.na(`Age years categorical`)) %>%
  group_by(Year, gender, `Age years categorical`) %>%
  summarise(
    # Population
    population_total = sum(unique(population), na.rm = TRUE),
    
    # Cases
    cases_unadjusted = sum(cases_unadjusted, na.rm = TRUE),
    cases_method1 = sum(method1_cases, na.rm = TRUE),
    cases_method2 = sum(method2_cases, na.rm = TRUE),
    cases_method3 = sum(method3_cases, na.rm = TRUE),
    cases_method1b = sum(method1b_cases, na.rm = TRUE),
    cases_method5 = sum(method5_cases, na.rm = TRUE),
    cases_method0 = sum(method0_cases, na.rm = TRUE),
    
    # Prevalence rates
    prev_unadjusted = round(safe_div(cases_unadjusted, population_total) * 1e5, 3),
    prev_method1 = round(safe_div(cases_method1, population_total) * 1e5, 3),
    prev_method2 = round(safe_div(cases_method2, population_total) * 1e5, 3),
    prev_method3 = round(safe_div(cases_method3, population_total) * 1e5, 3),
    prev_method1b = round(safe_div(cases_method1b, population_total) * 1e5, 3),
    prev_method5 = round(safe_div(cases_method5, population_total) * 1e5, 3),
    prev_method0 = round(safe_div(cases_method0, population_total) * 1e5, 3),
    
    # Deaths
    deaths_unadjusted = sum(deaths_unadjusted, na.rm = TRUE),
    deaths_method1 = sum(deaths_method1, na.rm = TRUE),
    deaths_method2 = sum(deaths_method2, na.rm = TRUE),
    deaths_method3 = sum(deaths_method3, na.rm = TRUE),
    deaths_method1b = sum(deaths_method1b, na.rm = TRUE),
    deaths_method5 = sum(deaths_method5, na.rm = TRUE),
    deaths_method0 = sum(deaths_method0, na.rm = TRUE),
    # YLD
    yld_unadjusted = sum(yld_unadjusted, na.rm = TRUE),
    yld_method1 = sum(yld_method1, na.rm = TRUE),
    yld_method2 = sum(yld_method2, na.rm = TRUE),
    yld_method3 = sum(yld_method3, na.rm = TRUE),
    yld_method1b = sum(yld_method1b, na.rm = TRUE),
    yld_method5 = sum(yld_method5, na.rm = TRUE),
    yld_method0 = sum(yld_method0, na.rm = TRUE),
    
    # YLL
    yll_unadjusted = sum(yll_unadjusted, na.rm = TRUE),
    yll_method1 = sum(yll_method1, na.rm = TRUE),
    yll_method2 = sum(yll_method2, na.rm = TRUE),
    yll_method3 = sum(yll_method3, na.rm = TRUE),
    yll_method1b = sum(yll_method1b, na.rm = TRUE),
    yll_method5 = sum(yll_method5, na.rm = TRUE),
    yld_method0 = sum(yld_method0, na.rm = TRUE),
    
    # Crude DALYs
    dalys_unadjusted = sum(dalys_unadjusted, na.rm = TRUE),
    dalys_method1 = sum(dalys_method1, na.rm = TRUE),
    dalys_method2 = sum(dalys_method2, na.rm = TRUE),
    dalys_method3 = sum(dalys_method3, na.rm = TRUE),
    dalys_method1b = sum(dalys_method1b, na.rm = TRUE),
    dalys_method5 = sum(dalys_method5, na.rm = TRUE),
    dalys_method0 = sum(dalys_method0, na.rm = TRUE),
    
    # DALY rates
    daly_rate_unadjusted = sum(daly_rate_unadjusted, na.rm = TRUE),
    daly_rate_method1 = sum(daly_rate_method1, na.rm = TRUE),
    daly_rate_method2 = sum(daly_rate_method2, na.rm = TRUE),
    daly_rate_method3 = sum(daly_rate_method3, na.rm = TRUE),
    daly_rate_method1b = sum(daly_rate_method1b, na.rm = TRUE),
    daly_rate_method5 = sum(daly_rate_method5, na.rm = TRUE),
    daly_rate_method0 = sum(daly_rate_method0, na.rm = TRUE),
    
    .groups = "drop"
  )

# -----------------------------------------------------------------------------
# 12. ANNUAL TOTALS
# -----------------------------------------------------------------------------

cat("\n[10] Computing annual totals...\n")

annual_totals <- national_summary %>%
  ## No icd_group filter - all epilepsy types included %>%
  group_by(Year) %>%
  summarise(
    # Population
    population = sum(unique(population_total)),
    
    # Cases
    cases_unadjusted = sum(cases_unadjusted),
    cases_method1 = sum(cases_method1),
    cases_method2 = sum(cases_method2),
    cases_method3 = sum(cases_method3),
    cases_method1b = sum(cases_method1b),
    cases_method5 = sum(cases_method5),
    cases_method0 = sum(cases_method0),
    
    # Deaths
    deaths_unadjusted = sum(deaths_unadjusted),
    deaths_method1 = sum(deaths_method1),
    deaths_method2 = sum(deaths_method2),
    deaths_method3 = sum(deaths_method3),
    deaths_method1b = sum(deaths_method1b),
    deaths_method5 = sum(deaths_method5),
    deaths_method0 = sum(deaths_method0),
    
    # Crude DALYs
    dalys_unadjusted = round(sum(dalys_unadjusted), 2),
    dalys_method1 = round(sum(dalys_method1), 2),
    dalys_method2 = round(sum(dalys_method2), 2),
    dalys_method3 = round(sum(dalys_method3), 2),
    dalys_method1b = round(sum(dalys_method1b), 2),
    dalys_method5 = round(sum(dalys_method5), 2),
    dalys_method0 = round(sum(dalys_method0), 2),
    
    # DALY rates (per 100,000)
    daly_rate_unadjusted = round(sum(daly_rate_unadjusted), 2),
    daly_rate_method1 = round(sum(daly_rate_method1), 2),
    daly_rate_method2 = round(sum(daly_rate_method2), 2),
    daly_rate_method3 = round(sum(daly_rate_method3), 2),
    daly_rate_method1b = round(sum(daly_rate_method1b), 2),
    daly_rate_method5 = round(sum(daly_rate_method5), 2),
    daly_rate_method0 = round(sum(daly_rate_method0), 2),
    
    .groups = "drop"
  )

cat("\n=== Epilepsy Annual Totals ===\n")
print(annual_totals)

# -----------------------------------------------------------------------------
# 13. SUMMARY STATISTICS WITH 95% CI
# -----------------------------------------------------------------------------

cat("\n[11] Computing summary statistics with 95% CI...\n")

# Get total population
total_population <- epilepsy_complete %>%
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
  compute_method_summary(epilepsy_complete, "cases_unadjusted", "deaths_unadjusted",
                         "yld_unadjusted", "yll_unadjusted", "dalys_unadjusted",
                         "daly_rate_unadjusted", "Unadjusted"),
  compute_method_summary(epilepsy_complete, "method1_cases", "deaths_method1",
                         "yld_method1", "yll_method1", "dalys_method1",
                         "daly_rate_method1", "Method 1 (Facility)"),
  compute_method_summary(epilepsy_complete, "method2_cases", "deaths_method2",
                         "yld_method2", "yll_method2", "dalys_method2",
                         "daly_rate_method2", "Method 2 (Catchment)"),
  compute_method_summary(epilepsy_complete, "method3_cases", "deaths_method3",
                         "yld_method3", "yll_method3", "dalys_method3",
                         "daly_rate_method3", "Method 3 (Bed Capacity)"),
  compute_method_summary(epilepsy_complete, "method1b_cases", "deaths_method1b",
                         "yld_method1b", "yll_method1b", "dalys_method1b",
                         "daly_rate_method1b", "Method 1b (Level 4-6)"),
  compute_method_summary(epilepsy_complete, "method5_cases", "deaths_method5",
                         "yld_method5", "yll_method5", "dalys_method5",
                         "daly_rate_method5", "Method 5 (MOH 718)")
)

# -----------------------------------------------------------------------------
# 14. AGE-STANDARDIZED RATES
# -----------------------------------------------------------------------------

cat("\n[12] Computing age-standardized rates...\n")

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
  Unadjusted = compute_asr_all_methods(epilepsy_complete, "cases_unadjusted", "deaths_unadjusted", "population_total"),
  Method1 = compute_asr_all_methods(epilepsy_complete, "method1_cases", "deaths_method1", "population_total"),
  Method2 = compute_asr_all_methods(epilepsy_complete, "method2_cases", "deaths_method2", "population_total"),
  Method3 = compute_asr_all_methods(epilepsy_complete, "method3_cases", "deaths_method3", "population_total"),
  Method1b = compute_asr_all_methods(epilepsy_complete, "method1b_cases", "deaths_method1b", "population_total"),
  Method5 = compute_asr_all_methods(epilepsy_complete, "method5_cases", "deaths_method5", "population_total")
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

cat("\n[13] Exporting results to Excel...\n")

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

#' Deterministic column widths (chars, +padding, clamped) — avoids
#' setColWidths(..., widths = "auto"), which measures text via a graphics
#' device and can silently return NA when run non-interactively (Rscript).
#' openxlsx then writes that NA straight into the worksheet XML as
#' width="NA", which Excel/Numbers/LibreOffice treat as corrupt and "repair"
#' by stripping the sheet's content — i.e. the sheet renders blank even
#' though R's own reader (openxlsx::read.xlsx) still sees the data fine.
safe_col_widths <- function(data_df, min_width = 8, max_width = 60, padding = 2) {
  vapply(seq_along(data_df), function(i) {
    w <- tryCatch({
      chars <- c(names(data_df)[i], format(data_df[[i]]))
      max(nchar(chars, type = "chars"), 0, na.rm = TRUE)
    }, error = function(e) min_width)
    if (!is.finite(w)) w <- min_width
    min(max(w + padding, min_width), max_width)
  }, numeric(1))
}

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
  
  # Column widths (deterministic — see safe_col_widths() above)
  setColWidths(wb, sheet_name, cols = seq_along(names(data_df)), widths = safe_col_widths(data_df))
  freezePane(wb, sheet_name, firstRow = TRUE)
  
  # Recompute the sheet dimension explicitly — belt-and-braces alongside the
  # width fix above, in case any viewer relies on it being exact.
  sheet_idx <- which(names(wb) == sheet_name)
  last_row <- nrow(data_df) + 1
  last_col <- ncol(data_df)
  wb$worksheets[[sheet_idx]]$dimension <- sprintf(
    '<dimension ref="A1:%s%d"/>', int2col(last_col), last_row
  )
}




### generte the intervention code

intervention <- tribble(
  ~`Intervention No`, ~`intervention_name`,
  "INTERV-2026-01-06-0021", "Hemispherotomy for Epilepsy"
)

## We add the intervention code

epilepsy_complete1<-epilepsy_complete|>
  dplyr::select( everything()) |>
  crossing(intervention) |>   # This creates the cross product
  arrange(`Intervention No`) |>
  dplyr::select(`Intervention No`, intervention_name, everything())
national_summary1<-national_summary|>
  dplyr::select( everything()) |>
  crossing(intervention) |>   # This creates the cross product
  arrange(`Intervention No`) |>
  dplyr::select(`Intervention No`, intervention_name, everything())

annual_totals1<-annual_totals|>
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



## Rename colums
## Save the output with the when already renamed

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


# 15.1 Main results
write_sheet(wb, "Epilepsy_Complete", epilepsy_complete1<-rename_burden(epilepsy_complete1))
write_sheet(wb, "National_Summary", national_summary1<-rename_burden(national_summary1))
write_sheet(wb, "Annual_Totals", annual_totals2<-rename_burden(annual_totals1))
write_sheet(wb, "Summary_by_Method", summary_by_method2<-rename_burden(summary_by_method1))
write_sheet(wb, "ASR_Summary", asr_summary2<-rename_burden(asr_summary1))

# 15.2 County-level summaries
county_summary <- epilepsy_complete %>%
  group_by(county) %>%
  summarise(
    Population = sum(population_total, na.rm = TRUE),
    Cases = sum(cases_unadjusted, na.rm = TRUE),
    Deaths = sum(deaths_unadjusted, na.rm = TRUE),
    DALYs = round(sum(dalys_unadjusted, na.rm = TRUE), 2),
    `DALY Rate` = round(safe_div(sum(dalys_unadjusted, na.rm = TRUE), 
                                 sum(population_total, na.rm = TRUE)) * 1e5, 2),
    .groups = "drop"
  ) %>%
  arrange(desc(DALYs))|>
  dplyr::select( everything()) |>
  crossing(intervention) |>   # This creates the cross product
  arrange(`Intervention No`) |>
  dplyr::select(`Intervention No`, intervention_name, everything())


write_sheet(wb, "County_Summary", county_summary1<-rename_burden(county_summary))

# 15.3 Method comparison
method_comparison <- epilepsy_complete %>%
  group_by(Year) %>%
  summarise(
    Population = sum(population_total, na.rm = TRUE),
    `DALYs_Unadjusted` = round(sum(dalys_unadjusted, na.rm = TRUE), 0),
    `DALYs_Method1` = round(sum(dalys_method1, na.rm = TRUE), 0),
    `DALYs_Method2` = round(sum(dalys_method2, na.rm = TRUE), 0),
    `DALYs_Method3` = round(sum(dalys_method3, na.rm = TRUE), 0),
    `DALYs_Method1b` = round(sum(dalys_method1b, na.rm = TRUE), 0),
    `DALYs_Method5` = round(sum(dalys_method5, na.rm = TRUE), 0),
    .groups = "drop"
  )
method_comparison1<-method_comparison|>
  dplyr::select( everything()) |>
  crossing(intervention) |>   # This creates the cross product
  arrange(`Intervention No`) |>
  dplyr::select(`Intervention No`, intervention_name, everything())

write_sheet(wb, "Method_Comparison", method_comparison1<-rename_burden(method_comparison1))

# 15.4 KHIS triangulation results
mtd0_est<-mtd0_est|>
  dplyr::select( everything()) |>
  crossing(intervention) |>   # This creates the cross product
  arrange(`Intervention No`) |>
  dplyr::select(`Intervention No`, intervention_name, everything())
write_sheet(wb, "KHIS_Triangulation", mtd0_est1<-rename_burden(mtd0_est))

# 15.5 Metadata
metadata <- tibble(
  Parameter = c(
    "Disease",
    "ICD-11 Code",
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
    "KHIS Data Used",
    "Date Generated",
    "R Version",
    "Platform"
  ),
  Value = c(
    DISEASE_CONFIG$label,
    DISEASE_CONFIG$icd11,
    as.character(0.336),
    0.336,
    as.character(DISEASE_CONFIG$rr),
    DISEASE_CONFIG$rr_source,
    paste(DISEASE_CONFIG$year_start, "-", DISEASE_CONFIG$year_end),
    "DHIS2 M&M Tracker + KHIS Aggregate",
    paste(DISEASE_CONFIG$methods, collapse = ", "),
    "Prevalence (per 100,000) × Disability Weight",
    "Deaths × Remaining Life Expectancy (KNBS)",
    "YLL + YLD",
    "Exact Mid-P Poisson (95% CI)",
    "Levin's Formula: P(RR-1)/[P(RR-1)+1]",
    "Direct Age-Standardization (pop_lookup reference)",
    "Yes - MOH 705 A & B Outpatient summaries",
    format(Sys.Date(), "%d %B %Y"),
    as.character(getRversion()),
    ifelse(.Platform$OS.type == "windows", "Windows", "Unix/Linux")
  )
)

write_sheet(wb, "Metadata", metadata)

# 15.6 Save workbook
saveWorkbook(wb, file = OUTPUT_FILE, overwrite = TRUE)
cat("\n✅ Excel file saved:\n  ", normalizePath(OUTPUT_FILE))



# 15.6 Save workbook
saveWorkbook(wb, file = OUTPUT_FILE, overwrite = TRUE)
cat("\n✅ Excel file saved:\n  ", normalizePath(OUTPUT_FILE))

# -----------------------------------------------------------------------------
# 16. CONSOLE OUTPUT SUMMARY
# -----------------------------------------------------------------------------

cat("\n", rep("=", 100), "\n", sep = "")
cat("HEMISPHEROTOMY FOR EPILEPSY - BURDEN OF DISEASE - FINAL SUMMARY\n")
cat(rep("=", 100), "\n\n", sep = "")

# Key findings
cat("📊 KEY FINDINGS:\n")
cat("  Disease:", DISEASE_CONFIG$label, "\n")
cat("  ICD-11:", DISEASE_CONFIG$icd11, "\n")
cat("  Disability Weight:", 0.336, "\n")
cat("  Total Records:", nrow(epilepsy_raw), "\n")
cat("  Total Population:", fmt_n(total_population), "\n")
cat("  Time Period:", DISEASE_CONFIG$year_start, "-", DISEASE_CONFIG$year_end, "\n\n")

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

# KHIS triangulation summary
cat("\n📊 KHIS TRIANGULATION SUMMARY:\n")
mtd0_est %>%
  group_by(Year) %>%
  summarise(
    KHIS_Total = sum(KHIS_Aggregate_adjusted_cases, na.rm = TRUE),
    Tracker_Total = sum(KHIS_Tracker, na.rm = TRUE),
    Ratio = round(KHIS_Total / Tracker_Total, 2),
    .groups = "drop"
  ) %>%
  print()

cat("\n📁 OUTPUT FILES:\n")
cat("  ", normalizePath(OUTPUT_FILE), "\n\n")
cat("  Excel Sheets:\n")
cat("    ✓ Hemispherotomy_Complete - Full dataset\n")
cat("    ✓ Hemispherotomy_National_Summary - National stratified results\n")
cat("    ✓ Hemispherotomy_Annual_Totals - Yearly summary\n")
cat("    ✓ Hemispherotomy_Summary_by_Method - Methods comparison with CI\n")
cat("    ✓ Hemispherotomy_ASR_Summary - Age-standardized rates\n")
cat("    ✓ Hemispherotomy_County_Summary - County-level results\n")
cat("    ✓ Hemispherotomy_Method_Comparison - Yearly method comparison\n")
cat("    ✓ Hemispherotomy_KHIS_Triangulation - KHIS aggregate comparison\n")
cat("    ✓ Metadata - Analysis documentation\n")

cat("\n", rep("=", 100), "\n", sep = "")
cat("✅ ANALYSIS COMPLETE - ", format(Sys.time(), "%Y-%m-%d %H:%M:%S"), "\n")
cat(rep("=", 100), "\n", sep = "")

# -----------------------------------------------------------------------------
# 17. OPTIONAL: INTERACTIVE VIEW
# -----------------------------------------------------------------------------

if (interactive()) {
  cat("\n🔍 Interactive view available:\n")
  View(epilepsy_complete)
  View(national_summary)
  View(summary_by_method)
  View(county_summary)
  View(mtd0_est)
}

# -----------------------------------------------------------------------------
# 18. SAVE R ENVIRONMENT (Optional)
# -----------------------------------------------------------------------------

# Uncomment to save workspace
# save.image(file.path(OUTPUT_CONFIG$dir, 
#                      paste0("Epilepsy_Workspace_", OUTPUT_CONFIG$date_stamp, ".RData")))

# =============================================================================
# END OF ANALYSIS - HEMISPHEROTOMY FOR EPILEPSY
# =============================================================================

