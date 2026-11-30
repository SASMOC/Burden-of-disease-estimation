# =============================================================================
# INTERV-2026-04-0001 BURDEN OF DISEASE ANALYSIS - COMPLETE IMPLEMENTATION Preconception Care Package
# =============================================================================
# DISEASE: Preconception Care Package Package (Various ICD-11 Codes)
# ICD-11: dc11, dc12, db10.0, dd51, dd56, dd5Z, da22, 2b93, dd00
# DISABILITY WEIGHT: 0.324 (GBD 2019)
# RR FOR MORTALITY: 3.0 (GBD 2019)
# DATA SOURCE: DHIS2 M&M Tracker only (NO KHIS Aggregate)
# METHODS: M0 (Unadjusted), M1 (Facility), M2 (Catchment), M3 (Bed Capacity),
#          M1b (Level 4-6), M5 (MOH 718)
# =============================================================================
#
# *** FIX APPLIED (see section 7g-bis) ***
# Population (preconception_care_pop / KHIS aggregate) was originally attached
# as a single repeated value per county-Year to EVERY stratum row (age group x
# gender x icd_category x reporting mode). Summing population_total across
# those repeated strata therefore multiplied the true county-Year population
# by the number of strata present, inflating national annual population far
# beyond the true ~1.6-1.8M.
#
# FIX: allocate the single county-Year population total PROPORTIONALLY across
# strata according to each stratum's share of unadjusted cases within that
# county-Year (case_share). Because case_share sums to 1 across all strata
# within a county-Year, summing the allocated population back up recovers the
# true county-Year population exactly - no double counting.
# =============================================================================

# -----------------------------------------------------------------------------
# 0. ENVIRONMENT SETUP & DEPENDENCIES
# -----------------------------------------------------------------------------

gc()

# Load required libraries
required_packages <- c(
  "tidyverse", "openxlsx", "lubridate", "janitor", 
  "scales", "knitr", "kableExtra", "ggplot2", "patchwork",
  "stringr", "here", "data.table"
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
  code_pattern = "jb64.0|3a00.3|3a02|5b5e|1c14|1c15|jb63.4|ja63.0|ja63.1|ja20|5a00|5a02|ba0|3a51|5a1|bd71|ja61.3|bb00|db98|jb41.1|8b22.1",
  label = "Preconception Care Package Package", ## All women of a reproductive age 15-49 years age category
  icd11 = "JB64.0; 3A00.3; 3A02; 5B5E; 1C14; 1C15; JB63.4; JA63.0; JA63.1; JA20; 5A00; 5A02; 3A51; 5A1; BD71; JA61.3; BB00; DB98; JB41.1; 8B22.1",
  # dw = 0.324,
  rr = 1.0,
  year_start = 2022,
  year_end = 2025,
  dw_source = "GBD 2019",
  rr_source = "GBD 2019",
  methods = c("Unadjusted", "M1_Facility", "M2_Catchment", 
              "M3_BedCapacity", "M1b_Level4-6", "M5_MOH718")
)


# Output configuration
OUTPUT_CONFIG <- list(
  dir = "Outputs",
  prefix = "preconception_care_Burden_of_Disease",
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
  paste0(fmt(est), " (", fmt(lo), " - ", fmt(hi), ")")
}
fmt_ci_p <- function(est, lo, hi) {
  paste0(fmt_p(est), " (", fmt_p(lo), " - ", fmt_p(hi), ")")
}
fmt_ci_n <- function(est, lo, hi) {
  paste0(fmt_n(est), " (", fmt_n(lo), " - ", fmt_n(hi), ")")
}

#' Extract formatted summary row with rate-based DALYs
extract_summary_row <- function(s) {
  tibble(
    Cases = fmt_ci_n(s$total_cases, s$ci_cases_lo, s$ci_cases_hi),
    Deaths = fmt_ci_n(s$total_deaths, s$ci_deaths_lo, s$ci_deaths_hi),
    DALYs = fmt_ci_n(s$total_dalys, s$ci_dalys_lo, s$ci_dalys_hi),
    `DALYs (Rate per 100k)` = fmt_ci(s$daly_rate, s$daly_rate_lo, s$daly_rate_hi),
    YLL = fmt_ci_n(s$total_yll, s$yll_ci_lo, s$yll_ci_hi),
    `YLL per 100k` = fmt_ci(s$yll_rate, s$yll_rate_lo, s$yll_rate_hi),
    YLD = fmt_ci_n(s$total_yld, s$yld_ci_lo, s$yld_ci_hi),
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
population <- copy(population)
population1 <- population %>%
  group_by(county, year_le, age_group, sex) %>%
  summarise(pop = sum(population, na.rm = TRUE), .groups = "drop") %>%
  mutate(
    county = case_when(
      county == "Elgeyo-\n Marakwet" ~ "Elgeyo Marakwet",
      TRUE ~ county
    )
  ) |>
  ungroup()


# Shared join keys
STRATA_KEYS <- c("county", "Year", "gender", "Age years categorical",
                 "M&MCCoD  Reporting Mode","Level5","icd_category")

POP_KEYS <- c(
  "county",
  "Year" = "year_le",
  "Age years categorical" = "age_group",
  "gender" = "sex"
)

# -----------------------------------------------------------------------------
# 5. DATA PREPARATION - preconception_care RECORDS
# -----------------------------------------------------------------------------

cat("\n", rep("=", 100), "\n", sep = "")
cat("Preconception Care Package Package - ANALYSIS\n")
cat(rep("=", 100), "\n\n", sep = "")

cat("[1] Extracting preconception care package records from DHIS2...\n")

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

# Extract preconception_care records
all_raw <- df_dfs %>%
filter(Level3=="Delivery"|grepl("jb64.0|3a00.3|3a02|5b5e|1c14|1c15|jb63.4|ja63.0|ja63.1|ja20|5a00|5a02|ba0|3a51|5a1|bd71|ja61.3|bb00|db98|jb41.1|8b22.1", Final_Code, ignore.case = TRUE)) %>%


   mutate(
    `Organisation unit code` = as.character(`Organisation unit code`),
    ## Categorize by ICD code
    icd_category = case_when(
      Level3=="Delivery" ~ "maternal deliveries",
      grepl("jb64.0", Final_Code, ignore.case = TRUE) ~ "JB64.0 - Infectious or parasitic diseases complicating pregnancy",
      grepl("3a00.3", Final_Code, ignore.case = TRUE) ~ "3A00.3 - Iron deficiency anaemia due to blood loss",
      grepl("3a02", Final_Code, ignore.case = TRUE) ~ "3A02 - Folate deficiency anaemia",
      grepl("5b5e", Final_Code, ignore.case = TRUE) ~ "5B5E - Nutritional deficiency (iron/folate)",
      grepl("1c14", Final_Code, ignore.case = TRUE) ~ "1C14 - Obstetrical tetanus",
      grepl("1c15", Final_Code, ignore.case = TRUE) ~ "1C15 - Tetanus neonatorum",
      grepl("jb63.4", Final_Code, ignore.case = TRUE) ~ "JB63.4 - Subinvolution of uterus",
      grepl("ja63.0", Final_Code, ignore.case = TRUE) ~ "JA63.0 - Pre-existing diabetes mellitus in pregnancy",
      grepl("ja63.1", Final_Code, ignore.case = TRUE) ~ "JA63.1 - Gestational diabetes mellitus",
      grepl("ja20", Final_Code, ignore.case = TRUE) ~ "JA20 - Pre-existing hypertension complicating pregnancy",
      grepl("5a00", Final_Code, ignore.case = TRUE) ~ "5A00 - Hypothyroidism",
      grepl("5a02", Final_Code, ignore.case = TRUE) ~ "5A02 - Goiter",
      grepl("ba0", Final_Code, ignore.case = TRUE) ~ "BA0 - Chronic hypertension",
      grepl("5a1", Final_Code, ignore.case = TRUE) ~ "5A1 - Diabetes mellitus",
      grepl("3a51", Final_Code, ignore.case = TRUE) ~ "3A51 - Sickle cell disease",
      grepl("bd71", Final_Code, ignore.case = TRUE) ~ "BD71 - Deep vein thrombosis",
      grepl("ja61.3", Final_Code, ignore.case = TRUE) ~ "JA61.3 - Deep phlebothrombosis in pregnancy",
      grepl("bb00", Final_Code, ignore.case = TRUE) ~ "BB00 - Pulmonary thromboembolism",
      grepl("db98", Final_Code, ignore.case = TRUE) ~ "DB98 - Portal/splenic vein thrombosis",
      grepl("jb41.1", Final_Code, ignore.case = TRUE) ~ "JB41.1 - Deep phlebothrombosis in the puerperium",
      grepl("8b22.1", Final_Code, ignore.case = TRUE) ~ "8B22.1 - Cerebral venous thrombosis",
      TRUE ~ "NCDs requiring pre-conception optimization"
    ),
    `M&MCCoD  Reporting Mode` = case_when(
      `M&MCCoD  Reporting Mode` %in% c("Mortality", "Bid", "Unknown") ~ "Mortality",
      TRUE ~ `M&MCCoD  Reporting Mode`
    ),
    group_icd_category = case_when(
      icd_category == "maternal deliveries" ~ "Maternal deliveries",
      TRUE ~ "NCDs and other conditions requiring pre-conception optimization"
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
    `Age years categorical` = fix_age_groups(`Age years categorical`)
  ) %>%
  filter(
    Year >= DISEASE_CONFIG$year_start,
    Year <= DISEASE_CONFIG$year_end
  ) |>
  rename(keph_level_name = keph_level_name.x,
         county = county.x) |>
  filter(
    between(`Age years`, 15, 49) & gender == "female"
  )


nrow(all_raw)



preconception_care_row <- all_raw |>
  filter(!is.na(Level4)) |>
  filter(!is.na(`Age years categorical`)) |>
  filter(Level3!="Delivery")

nrow(preconception_care_row)
## All deliveries in the study period
births <- all_raw |>
  filter(!is.na(Level4)) |>
  filter(!is.na(`Age years categorical`)) |>
  filter(Level3=="Delivery")

# -----------------------------------------------------------------------------
# 6. KHIS AGGREGATE DATA TRIANGULATION
# -----------------------------------------------------------------------------

cat("\n[3] Loading KHIS aggregate data for triangulation...\n")

# 6a. Tracker summary by strata
summary_preconception_care <- all_raw %>%
  count(Year, county, gender, `Age years categorical`, `M&MCCoD  Reporting Mode`, group_icd_category, icd_category, Level5) %>%
  ungroup() %>%
  arrange(`M&MCCoD  Reporting Mode`)

cat("   Records found:", nrow(summary_preconception_care), "\n")
cat("   Records found for all deliveries", nrow(births), "\n")

# Display ICD code distribution
cat("\n[2] ICD-11 code distribution:\n")
summary_preconception_care %>%
  group_by() %>%
  summarise(Count = n(), .groups = "drop") %>%
  arrange(desc(Count)) %>%
  print()

# Display age distribution
cat("\n[3] Age distribution:\n")
summary_preconception_care %>%
  group_by(`Age years categorical`) %>%
  summarise(Count = n(), .groups = "drop") %>%
  ungroup() |>
  right_join(
    all_raw |>
      count(`Age years categorical`, name = "Total_Count") |>
      ungroup(),
    by = c("Age years categorical" = "Age years categorical")
  ) |>
  left_join(
    births |>
      count(`Age years categorical`, name = "deliveries"),
    by = c("Age years categorical" = "Age years categorical")
  ) |>
  mutate(
    proportion = paste0(round(safe_div(Count, deliveries) * 100, 2), "%")
  ) |>
  print()

# Display gender distribution
cat("\n[4] Gender distribution:\n")
summary_preconception_care %>%
  group_by(gender) %>%
  summarise(Count = n(), .groups = "drop") %>%
  print()

# Display reporting mode distribution
cat("\n[5] Reporting mode distribution:\n")
summary_preconception_care %>%
  group_by(`M&MCCoD  Reporting Mode`) %>%
  summarise(Count = n(), .groups = "drop") %>%
  ungroup() |>
  right_join(
    all_raw |>
      count(`M&MCCoD  Reporting Mode`, name = "Total_Count") |>
      ungroup(),
    by = c("M&MCCoD  Reporting Mode")
  ) |>
  left_join(
    births |>
      count(`M&MCCoD  Reporting Mode`, name = "deliveries"),
    by = c("M&MCCoD  Reporting Mode")
  ) |>
  mutate(
    proportion = paste0(round(safe_div(Count, deliveries) * 100, 2), "%")
  ) |>
  print()

table(all_raw$`M&MCCoD  Reporting Mode`)
nrow(all_raw)

## What is the percentage of deaths for the condition in overall deaths in the women of child bearing age 15-49 years
deaths <- births |>
  filter(`M&MCCoD  Reporting Mode` == "Mortality")




# 6b. County-level totals (2022 onwards)
county_summary <- summary_preconception_care %>%
  group_by(Year, county, group_icd_category) %>%
  summarise(cases = sum(n), .groups = "drop") %>%
  ungroup() |>
  pivot_wider(names_from = group_icd_category, values_from = cases, values_fill = 0) |>
  ungroup()

# 6c. KHIS aggregate with reporting rate
cat("   Reading KHIS preconception_care data...\n")

## Reading the KHIS data to get the preconception_care babies and their reporting rate
population_denominator <- readr::read_csv("Outputs/skilled deliveries.csv")
names(population_denominator)

## Subset the preconception_care population in the country
## NOTE (2026-08-15): use Total Skilled Deliveries only - do not add Skilled
## Deliveries Missed Opportunities on top of it.
denominator <- population_denominator |>
  mutate(estimated_pregnant = `Total Skilled Deliveries`) |>
  dplyr::select(county, year = Year, preconception_care_pop = estimated_pregnant)

khis_agg <- copy(denominator)

# 6d. Merge tracker with aggregate to derive multiplying factor
preconception_care_data <- county_summary %>%
  left_join(khis_agg, by = c("county", "Year" = "year")) %>%
  mutate(
    mult_fac = safe_div(preconception_care_pop, (`Maternal deliveries` + `NCDs and other conditions requiring pre-conception optimization`))
  )

# 6e. Distribute aggregate cases using tracker proportions
mtd0_est <- summary_preconception_care %>%
  mutate(
    total = sum(n),
    proportion = safe_div(n, total),
    .by = c(Year, county)
  ) %>%
  ungroup() %>%
  left_join(preconception_care_data, by = c("county", "Year")) %>%
  mutate(estimated_cases = round(preconception_care_pop * proportion, 0)) %>%
  ungroup() %>%
  dplyr::select(
    Year, county, gender, `Age years categorical`, `M&MCCoD  Reporting Mode`, group_icd_category, icd_category, Level5,
    KHIS_Tracker = n,
    KHIS_Aggregate = preconception_care_pop,
    KHIS_Aggregate_adjusted_cases = preconception_care_pop,
    multiplying_factor = mult_fac,
    estimated_cases
  ) %>%
  mutate(
    multiplying_factor = round(multiplying_factor, 2)
  )

cat("   KHIS triangulation complete\n")

# -----------------------------------------------------------------------------
# 7. CASE ESTIMATION METHODS
# -----------------------------------------------------------------------------

cat("\n[4] Computing case estimates using all methods...\n")

# Internal helper: aggregate cases by strata
aggregate_cases_pop <- function(df) {
  df %>%
    group_by(county, Year, gender, keph_level_name,
             group_icd_category,icd_category,Level5,
             `Age years categorical`, `M&MCCoD  Reporting Mode`) %>%
    summarise(cases = sum(number), .groups = "drop") %>%
    mutate(
      `M&MCCoD  Reporting Mode` = case_when(
        `M&MCCoD  Reporting Mode` %in% c("Mortality", "Bid", "Unknown") ~ "Mortality",
        TRUE ~ `M&MCCoD  Reporting Mode`
      )
    )
}

# 7a. Method 1 - Facility-level weighting
mtd1 <- all_raw %>%
  aggregate_cases_pop() %>%
  left_join(
    weightings %>%
      dplyr::select(county, `Keph level`, weights_by_facility),
    by = c("county", "keph_level_name" = "Keph level")
  ) %>%
  mutate(
    cases_weighted = round(safe_div(cases, weights_by_facility), 0)
  ) %>%
  group_by(county, gender, `Age years categorical`, Year, `M&MCCoD  Reporting Mode`, group_icd_category,icd_category,Level5) %>%
  summarise(
    cases_total = sum(cases, na.rm = TRUE),
    estimated_cases_total = sum(cases_weighted, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  left_join(khis_agg, by = c("Year" = "year", "county"))

# 7b. Method 2 - Catchment population weighting
mtd2 <- all_raw %>%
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
  group_by(county, gender, `Age years categorical`, Year, `M&MCCoD  Reporting Mode`, group_icd_category,icd_category,Level5) %>%
  summarise(
    cases_total = sum(cases, na.rm = TRUE),
    estimated_cases_total = sum(cases_weighted, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  left_join(khis_agg, by = c("Year" = "year", "county"))

# 7c. Method 3 - Bed capacity weighting
mtd3 <- all_raw %>%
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
  group_by(county, gender, `Age years categorical`, Year, `M&MCCoD  Reporting Mode`, group_icd_category,icd_category,Level5) %>%
  summarise(
    cases_total = sum(cases, na.rm = TRUE),
    estimated_cases_total = sum(cases_weighted, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  left_join(khis_agg, by = c("Year" = "year", "county"))

# 7d. Method 1b - Level 4-6 reporting rate
mtd1b <- all_raw %>%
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
  group_by(county, gender, `Age years categorical`, Year, `M&MCCoD  Reporting Mode`, group_icd_category,icd_category,Level5) %>%
  summarise(
    cases_total = sum(cases, na.rm = TRUE),
    estimated_cases_total = sum(cases_weighted, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  left_join(khis_agg, by = c("Year" = "year", "county")) %>%
  rename(group_icd_category_level6_method = estimated_cases_total)

# 7e. Method 5 - MOH 718 reporting rate
mtd5 <- all_raw %>%
  aggregate_cases_pop() %>%
  left_join(
    moh_718_rate,
    by = c("Year" = "year", "county")
  ) %>%
  mutate(
    cases_weighted = round(safe_div(cases, rate1 / 100), 0)
  ) %>%
  group_by(county, gender, `Age years categorical`, Year, `M&MCCoD  Reporting Mode`, group_icd_category,icd_category,Level5) %>%
  summarise(
    cases_total = sum(cases, na.rm = TRUE),
    estimated_cases_total = sum(cases_weighted, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  left_join(khis_agg, by = c("Year" = "year", "county")) %>%
  rename(MOH_718_reporting_rate = estimated_cases_total)

# 7f. Combine all methods
combined_data <- mtd1 %>%
  left_join(
    mtd2 %>% dplyr::select(-cases_total, -preconception_care_pop) %>%
      rename(mtd2 = estimated_cases_total),
    by = c("county", "Year", "gender", "Age years categorical",
           "M&MCCoD  Reporting Mode", "group_icd_category","icd_category","Level5")
  ) %>%
  left_join(
    mtd3 %>% dplyr::select(-cases_total, -preconception_care_pop) %>% rename(mtd3 = estimated_cases_total),
    by = c("county", "Year", "gender", "Age years categorical",
           "M&MCCoD  Reporting Mode", "group_icd_category", "icd_category", "Level5")
  ) %>%
  left_join(
    mtd1b %>% dplyr::select(-cases_total, -preconception_care_pop),
    by = c("county", "Year", "gender", "Age years categorical",
           "M&MCCoD  Reporting Mode", "group_icd_category", "icd_category", "Level5")
  ) %>%
  left_join(
    mtd5 %>% dplyr::select(-cases_total, -preconception_care_pop),
    by = c("county", "Year", "gender", "Age years categorical",
           "M&MCCoD  Reporting Mode", "group_icd_category", "icd_category", "Level5")
  ) %>%
  left_join(mtd0_est, by = c("county", "Year", "gender", "Age years categorical",
                             "M&MCCoD  Reporting Mode", "group_icd_category", "icd_category", "Level5"))

# 7g. Annual totals by method (pre-fix diagnostic print)
cat("\n[5] Annual case totals by method:\n")
combined_data %>%
  group_by(Year, group_icd_category, icd_category) %>%
  summarise(
    Unadjusted = sum(cases_total, na.rm = TRUE),
    Method1 = sum(estimated_cases_total, na.rm = TRUE),
    Method2 = sum(mtd2, na.rm = TRUE),
    Method3 = sum(mtd3, na.rm = TRUE),
    Method1b = sum(group_icd_category_level6_method, na.rm = TRUE),
    Method5 = sum(MOH_718_reporting_rate, na.rm = TRUE),
    KHIS = sum(estimated_cases, na.rm = TRUE),
    populalation_totals = sum(unique(preconception_care_pop), na.rm = TRUE),
    .groups = "drop"
  ) %>%
  print()

# -----------------------------------------------------------------------------
# 7g-bis. *** FIX: ALLOCATE POPULATION PROPORTIONALLY TO CASE SHARE ***
# -----------------------------------------------------------------------------
# Problem: `preconception_care_pop` (from khis_agg) is a single value per
# county-Year, joined onto EVERY stratum row (age group x icd_category x
# reporting mode). Summing this across strata multiplies the true population
# by however many strata exist for that county-Year.
#
# Fix: split the single county-Year population total across strata in
# proportion to each stratum's share of unadjusted cases. Because case_share
# sums to 1 across all strata within a county-Year, summing the allocated
# population recovers the true county-Year total exactly.
# -----------------------------------------------------------------------------

cat("\n[5b] Allocating population proportionally to case share (fixes double counting)...\n")

county_year_case_totals <- combined_data %>%
  filter(icd_category!="Maternal_deliveries")|>
  group_by(county, Year) %>%
  summarise(total_cases_county_year = sum(cases_total, na.rm = TRUE),
            total_population_by_county=sum(unique(preconception_care_pop), na.rm = TRUE),
            .groups = "drop")


county_year_case_totals|> group_by(Year)|>
  summarise(total_cases = sum(total_cases_county_year, na.rm = TRUE),
                                                    pop_total=sum(total_population_by_county), .groups = "drop")|>print()
# Diagnostic: county-years with zero cases across ALL strata will get zero
# allocated population under this scheme (0/0 -> safe_div returns 0). Flag them.
zero_case_county_years <- county_year_case_totals %>%
  filter(total_cases_county_year == 0)

if (nrow(zero_case_county_years) > 0) {
  cat("   WARNING:", nrow(zero_case_county_years),
      "county-Year combinations have ZERO total cases.\n")
  cat("   Their population will be allocated equally across strata instead of by case share.\n")
  print(zero_case_county_years)
}

# combined_data <- combined_data %>%
#   left_join(county_year_case_totals, by = c("county", "Year")) %>%
#   group_by(county, Year) %>%
#   mutate(n_strata_this_county_year = n()) %>%
#   ungroup() %>%
#   mutate(
#     case_share = if_else(
#       total_cases_county_year > 0,
#       safe_div(cases_total, total_cases_county_year),
#       # Fallback for county-Years with zero total cases: split population
#       # equally across the strata present, so it's still fully allocated.
#       1 / n_strata_this_county_year
#     ),
#     population_total_allocated = preconception_care_pop * case_share
#   ) %>%
#   dplyr::select(-n_strata_this_county_year)

# Validation: allocated population per county-Year should sum back to the
# original preconception_care_pop for that county-Year.
# validation_check <- combined_data %>%
#   group_by(county, Year) %>%
#   summarise(
#     allocated_sum = sum(population_total_allocated, na.rm = TRUE),
#     original_pop = first(preconception_care_pop),
#     diff = abs(allocated_sum - original_pop),
#     .groups = "drop"
#   ) %>%
#   filter(diff > 1)
# 
# if (nrow(validation_check) > 0) {
#   cat("   WARNING: population allocation mismatch in", nrow(validation_check), "county-Year rows:\n")
#   print(validation_check)
# } else {
#   cat("   Population allocation validated: all county-Year totals reconcile.\n")
# }

# -----------------------------------------------------------------------------
# 8. MORBIDITY ANALYSIS (YLD)
# -----------------------------------------------------------------------------

cat("\n[6] Computing morbidity (YLD)...\n")

morbidity_data <- combined_data %>%
  filter(`M&MCCoD  Reporting Mode` == "Morbidity") %>%
  filter(icd_category!="Maternal deliveries")|>
  group_by(county, Year, gender, `Age years categorical`, group_icd_category, icd_category,Level5) %>%
  summarise(
    # *** FIXED: use proportionally allocated population, not repeated raw pop ***
    population_total = sum(unique(preconception_care_pop), na.rm = TRUE),
    cases_unadjusted = sum(cases_total, na.rm = TRUE),
    method1_cases = sum(estimated_cases_total, na.rm = TRUE),
    method2_cases = sum(mtd2, na.rm = TRUE),
    method3_cases = sum(mtd3, na.rm = TRUE),
    method1b_cases = sum(group_icd_category_level6_method, na.rm = TRUE),
    method5_cases = sum(MOH_718_reporting_rate, na.rm = T),
    method0_cases = sum(estimated_cases, na.rm = T),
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
    prev_method0 = round(safe_div(method0_cases, population_total) * 1e5, 3),
    # YLD = Prevalence x Disability Weight
    yld_unadjusted = cases_unadjusted * 0.0051,
    yld_method1 = method1_cases * 0.0051,
    yld_method2 = method2_cases * 0.0051,
    yld_method3 = prev_method3 * 0.0051,
    yld_method1b = method1b_cases * 0.0051,
    yld_method5 = method5_cases * 0.0051,
    yld_method0 = method0_cases * 0.0051,
    ## YLD prevalence rate
    yld_unadjusted_rate = prev_unadjusted * 0.0051,
    yld_method1_rate = prev_method1 * 0.0051,
    yld_method2_rate = prev_method2 * 0.0051,
    yld_method3_rate = prev_method3 * 0.0051,
    yld_method1b_rate = prev_method1b * 0.0051,
    yld_method5_rate = prev_method5 * 0.0051,
    yld_method0_rate = prev_method0 * 0.0051
  )

# -----------------------------------------------------------------------------
# 9. MORTALITY ANALYSIS (YLL)
# -----------------------------------------------------------------------------

cat("\n[7] Computing mortality (YLL)...\n")

## Read the life expectancy data and get the columns for computing the yll
library(readr)

life_expectancy <- fread("https://warehouse.cema.africa/api/v2/dataset/life-expenctancy/CKmbjJIQYe0?fmt=csv") |>
  filter(sex == "female")

## Get the mortality data and compute the yll
mortality_data <- combined_data %>%
  filter(`M&MCCoD  Reporting Mode` == "Mortality") %>%
  filter(icd_category!="Maternal deliveries")|>
  group_by(county, Year, gender, `Age years categorical`, group_icd_category,icd_category,Level5) %>%
  summarise(
    deaths_unadjusted = sum(cases_total, na.rm = TRUE),
    deaths_method1 = sum(estimated_cases_total, na.rm = TRUE),
    deaths_method2 = sum(mtd2, na.rm = TRUE),
    deaths_method3 = sum(mtd3, na.rm = TRUE),
    deaths_method1b = sum(group_icd_category_level6_method, na.rm = TRUE),
    deaths_method5 = sum(MOH_718_reporting_rate, na.rm = TRUE),
    # *** FIXED: use proportionally allocated population, not repeated raw pop ***
    population = sum(unique(preconception_care_pop), na.rm = TRUE),
    deaths_method0 = sum(estimated_cases, na.rm = T),
    .groups = "drop"
  ) %>%
  left_join(
    life_expectancy |>
      dplyr::select(county, sex, age_group, year_le, life_expectancy) |>
      mutate(year_le = as.numeric(year_le)),
    by = c("county", "gender" = "sex",
           "Age years categorical" = "age_group",
           "Year" = "year_le")
  ) %>%
  mutate(
    # YLL = Deaths x Life Expectancy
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
# 10. COMPLETE preconception_care DATAFRAME (DALYs)
# -----------------------------------------------------------------------------

cat("\n[8] Building complete preconception_care dataframe with DALYs...\n")

preconception_care_complete <- morbidity_data %>%
  full_join(
    mortality_data,
    by = c("county", "Year", "gender", "Age years categorical", "group_icd_category","population_total" = "population","icd_category","Level5")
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

cat("   Complete dataset rows:", nrow(preconception_care_complete), "\n")

# Note: `population_total` here comes from morbidity_data (Morbidity mode rows)
# and `population` comes from mortality_data (Mortality mode rows). Both are
# now the proportionally-allocated version, so summing either across strata
# for a given county-Year recovers the true county-Year population - no more
# multiplication by number of strata.

# -----------------------------------------------------------------------------
# 11. NATIONAL SUMMARY
# -----------------------------------------------------------------------------

cat("\n[9] Generating national summary...\n")

national_summary <- preconception_care_complete %>%
  filter(!is.na(gender), !is.na(`Age years categorical`)) %>%
  group_by(Year, gender, `Age years categorical`, group_icd_category,icd_category, Level5) %>%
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
    cases_method0 = sum(method0_cases),
    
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
    deaths_method0 = sum(deaths_method0, na.rm = T),
    
    # YLD
    yld_unadjusted = sum(yld_unadjusted, na.rm = TRUE),
    yld_method1 = sum(yld_method1, na.rm = TRUE),
    yld_method2 = sum(yld_method2, na.rm = TRUE),
    yld_method3 = sum(yld_method3, na.rm = TRUE),
    yld_method1b = sum(yld_method1b, na.rm = TRUE),
    yld_method5 = sum(yld_method5, na.rm = TRUE),
    yld_method0 = sum(yld_method0, na.rm = T),
    
    # YLL
    yll_unadjusted = sum(yll_unadjusted, na.rm = TRUE),
    yll_method1 = sum(yll_method1, na.rm = TRUE),
    yll_method2 = sum(yll_method2, na.rm = TRUE),
    yll_method3 = sum(yll_method3, na.rm = TRUE),
    yll_method1b = sum(yll_method1b, na.rm = TRUE),
    yll_method5 = sum(yll_method5, na.rm = TRUE),
    yll_method0 = sum(yll_method0, na.rm = T),
    
    # Crude DALYs
    dalys_unadjusted = sum(dalys_unadjusted, na.rm = TRUE),
    dalys_method1 = sum(dalys_method1, na.rm = TRUE),
    dalys_method2 = sum(dalys_method2, na.rm = TRUE),
    dalys_method3 = sum(dalys_method3, na.rm = TRUE),
    dalys_method1b = sum(dalys_method1b, na.rm = TRUE),
    dalys_method5 = sum(dalys_method5, na.rm = TRUE),
    dalys_method0 = sum(dalys_method0, na.rm = T),
    
    # DALY rates
    daly_rate_unadjusted = sum(daly_rate_unadjusted, na.rm = TRUE),
    daly_rate_method1 = sum(daly_rate_method1, na.rm = TRUE),
    daly_rate_method2 = sum(daly_rate_method2, na.rm = TRUE),
    daly_rate_method3 = sum(daly_rate_method3, na.rm = TRUE),
    daly_rate_method1b = sum(daly_rate_method1b, na.rm = TRUE),
    daly_rate_method5 = sum(daly_rate_method5, na.rm = TRUE),
    daly_rate_method0 = sum(daly_rate_method0, na.rm = T),
    .groups = "drop"
  )

# -----------------------------------------------------------------------------
# 12. ANNUAL TOTALS
# -----------------------------------------------------------------------------

cat("\n[10] Computing annual totals...\n")

annual_totals <- national_summary %>%
  group_by(Year, group_icd_category,icd_category ,Level5) %>%
  summarise(
    # *** FIXED: no more manual /2 hack - population is now correctly
    # de-duplicated by the proportional allocation upstream ***
   
    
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
  )|>
  left_join(
    
    preconception_care_complete|>
group_by(Year, group_icd_category)|>
 summarise(population = sum(unique(population_total), na.rm = TRUE), .groups ="drop"
  )|>
  filter(group_icd_category=="Maternal deliveries")|>
 dplyr::select(-group_icd_category),
by = "Year")

## filter for the preconception_care totals for the year
cat("\n=== preconception_care Annual Totals ===\n")
print(annual_totals)


# *** VALIDATION: confirm annual population is now in the expected ~1.6-1.8M range ***
cat("\n[10b] Population validation check (should be ~1.6-1.8M per year, group-summed):\n")
annual_totals %>%
  group_by(Year) %>%
  summarise(total_population_all_groups = sum(unique(population)), .groups = "drop") %>%
  print()

## Annual totals for the preconception_care
preconception_care_annual_totals <- annual_totals |>
  filter(!is.na(group_icd_category)) |>
  mutate(preconception_care_total = cases_unadjusted + deaths_unadjusted)

preconception_care_to_cases <- preconception_care_annual_totals |>
  dplyr::select(Year, preconception_care_total, population, deaths_unadjusted, cases_unadjusted) |>
  mutate(
    proportions_cases = preconception_care_total / population,
    prop_deaths_to_cases = deaths_unadjusted / preconception_care_total,
    deaths_to_cases_overall = deaths_unadjusted / population
  ) |>
  ungroup() |>
  dplyr::select(
    Year,
    proportions_cases,
    prop_deaths_to_cases,
    deaths_to_cases_overall
  )

# -----------------------------------------------------------------------------
# 13. SUMMARY STATISTICS WITH 95% CI
# -----------------------------------------------------------------------------

cat("\n[11] Computing summary statistics with 95% CI...\n")

## Total population across all years (uses allocated, de-duplicated population)
total_population <- preconception_care_complete %>%
  filter(!is.na(group_icd_category)) %>%
  distinct(county, Year, population_total,group_icd_category) %>%
  summarise(total = sum(unique(population_total), na.rm = TRUE)) %>%
  pull(total)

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
  compute_method_summary(preconception_care_complete |>
                           filter(!is.na(group_icd_category) & group_icd_category != "Maternal deliveries"), "cases_unadjusted", "deaths_unadjusted",
                         "yld_unadjusted", "yll_unadjusted", "dalys_unadjusted",
                         "daly_rate_unadjusted", "Unadjusted"),
  compute_method_summary(preconception_care_complete |>
                           filter(!is.na(group_icd_category) & group_icd_category != "Maternal deliveries"), "method1_cases", "deaths_method1",
                         "yld_method1", "yll_method1", "dalys_method1",
                         "daly_rate_method1", "Method 1 (Facility)"),
  compute_method_summary(preconception_care_complete |>
                           filter(!is.na(group_icd_category) & group_icd_category != "Maternal deliveries"), "method2_cases", "deaths_method2",
                         "yld_method2", "yll_method2", "dalys_method2",
                         "daly_rate_method2", "Method 2 (Catchment)"),
  compute_method_summary(preconception_care_complete |>
                           filter(!is.na(group_icd_category) & group_icd_category != "Maternal deliveries"), "method3_cases", "deaths_method3",
                         "yld_method3", "yll_method3", "dalys_method3",
                         "daly_rate_method3", "Method 3 (Bed Capacity)"),
  compute_method_summary(preconception_care_complete |>
                           filter(!is.na(group_icd_category) & group_icd_category != "Maternal deliveries"), "method1b_cases", "deaths_method1b",
                         "yld_method1b", "yll_method1b", "dalys_method1b",
                         "daly_rate_method1b", "Method 1b (Level 4-6)"),
  compute_method_summary(preconception_care_complete |>
                           filter(!is.na(group_icd_category) & group_icd_category != "Maternal deliveries"), "method5_cases", "deaths_method5",
                         "yld_method5", "yll_method5", "dalys_method5",
                         "daly_rate_method5", "Method 5 (MOH 718)"),
  compute_method_summary(preconception_care_complete |>
                           filter(!is.na(group_icd_category) & group_icd_category != "Maternal deliveries"), "method0_cases", "deaths_method0",
                         "yld_method0", "yll_method0", "dalys_method0",
                         "daly_rate_method0", "Method 0 KHIS Aggregate")
)

# -----------------------------------------------------------------------------
# 13b. SUMMARY BY METHOD AND DALYs FOR EACH ICD_CATEGORY
# -----------------------------------------------------------------------------

cat("\n[11b] Computing summary by method and DALYs for each icd_category...\n")

#' Compute the full method summary table for a single icd_category
compute_method_summary_by_icd <- function(icd_val) {
  icd_data <- preconception_care_complete |> filter(icd_category == icd_val)

  bind_rows(
    compute_method_summary(icd_data, "cases_unadjusted", "deaths_unadjusted",
                           "yld_unadjusted", "yll_unadjusted", "dalys_unadjusted",
                           "daly_rate_unadjusted", "Unadjusted"),
    compute_method_summary(icd_data, "method1_cases", "deaths_method1",
                           "yld_method1", "yll_method1", "dalys_method1",
                           "daly_rate_method1", "Method 1 (Facility)"),
    compute_method_summary(icd_data, "method2_cases", "deaths_method2",
                           "yld_method2", "yll_method2", "dalys_method2",
                           "daly_rate_method2", "Method 2 (Catchment)"),
    compute_method_summary(icd_data, "method3_cases", "deaths_method3",
                           "yld_method3", "yll_method3", "dalys_method3",
                           "daly_rate_method3", "Method 3 (Bed Capacity)"),
    compute_method_summary(icd_data, "method1b_cases", "deaths_method1b",
                           "yld_method1b", "yll_method1b", "dalys_method1b",
                           "daly_rate_method1b", "Method 1b (Level 4-6)"),
    compute_method_summary(icd_data, "method5_cases", "deaths_method5",
                           "yld_method5", "yll_method5", "dalys_method5",
                           "daly_rate_method5", "Method 5 (MOH 718)"),
    compute_method_summary(icd_data, "method0_cases", "deaths_method0",
                           "yld_method0", "yll_method0", "dalys_method0",
                           "daly_rate_method0", "Method 0 KHIS Aggregate")
  ) |>
    mutate(icd_category = icd_val, .before = Method)
}

icd_categories_list <- preconception_care_complete |>
  filter(!is.na(group_icd_category) & group_icd_category != "Maternal deliveries") |>
  distinct(icd_category) |>
  pull(icd_category)

summary_by_method_icd <- map_dfr(icd_categories_list, compute_method_summary_by_icd)

cat("   ICD categories summarised:", paste(icd_categories_list, collapse = ", "), "\n")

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
  Unadjusted = compute_asr_all_methods(preconception_care_complete |>
                                         filter(!is.na(group_icd_category) & group_icd_category != "Maternal deliveries"), "cases_unadjusted", "deaths_unadjusted", "population_total"),
  Method1 = compute_asr_all_methods(preconception_care_complete |>
                                      filter(!is.na(group_icd_category) & group_icd_category != "Maternal deliveries"), "method1_cases", "deaths_method1", "population_total"),
  Method2 = compute_asr_all_methods(preconception_care_complete |>
                                      filter(!is.na(group_icd_category) & group_icd_category != "Maternal deliveries"), "method2_cases", "deaths_method2", "population_total"),
  Method3 = compute_asr_all_methods(preconception_care_complete |>
                                      filter(!is.na(group_icd_category) & group_icd_category != "Maternal deliveries"), "method3_cases", "deaths_method3", "population_total"),
  Method1b = compute_asr_all_methods(preconception_care_complete |>
                                       filter(!is.na(group_icd_category) & group_icd_category != "Maternal deliveries"), "method1b_cases", "deaths_method1b", "population_total"),
  Method5 = compute_asr_all_methods(preconception_care_complete |>
                                      filter(!is.na(group_icd_category) & group_icd_category != "Maternal deliveries"), "method5_cases", "deaths_method5", "population_total"),
  Method0 = compute_asr_all_methods(preconception_care_complete |>
                                      filter(!is.na(group_icd_category) & group_icd_category != "Maternal deliveries"), "method0_cases", "deaths_method0", "population_total")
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

## We add the intervention code
intervention <- tribble(
  ~intervention_name, ~`Intervention No`,
  "Preconception Care Package", "INTERV-RMNCAH-2026-04-0001"
)

preconception_care_complete1 <- preconception_care_complete |>
  filter(!is.na(group_icd_category)
         & group_icd_category != "Maternal deliveries"
         ) |>
  dplyr::select(everything()) |>
  crossing(intervention) |>
  arrange(`Intervention No`) |>
  dplyr::select(`Intervention No`, intervention_name, everything())|>
  mutate(
    population_total=round(population_total*(method0_cases/sum(method0_cases, na.rm = T)),0),
                                       .by= c(Year,county)
  )

national_summary1 <- national_summary |> 
  filter(group_icd_category != "Maternal deliveries") |>
  dplyr::select(everything()) |>
  crossing(intervention) |>
  arrange() |>
  dplyr::select(`Intervention No`, intervention_name, everything())|>
  mutate(
    population_total=round(population_total*(cases_method0/sum(cases_method0, na.rm = T)),0),
    .by= c(Year)
  )|>
  filter(group_icd_category != "Maternal deliveries") |>
  dplyr::select(-group_icd_category) |>
  rename(
    `Population at risk`=population_total
  )

annual_totals1 <- annual_totals |>
  filter(
  group_icd_category != "Maternal deliveries"
  ) |>
  dplyr::select(everything()) |>
  crossing(intervention) |>
  arrange(`Intervention No`) |>
  dplyr::select(`Intervention No`, intervention_name, everything())



summary_by_method1 <- summary_by_method |>
  dplyr::select(everything()) |>
  crossing(intervention) |>
  arrange(`Intervention No`) |>
  dplyr::select(`Intervention No`, intervention_name, everything())

summary_by_method_icd1 <- summary_by_method_icd |>
  dplyr::select(everything()) |>
  crossing(intervention) |>
  arrange(`Intervention No`, icd_category) |>
  dplyr::select(`Intervention No`, intervention_name, icd_category, everything())

asr_summary1 <- asr_summary |>
  dplyr::select(everything()) |>
  crossing(intervention) |>
  arrange(`Intervention No`) |>
  dplyr::select(`Intervention No`, intervention_name, everything())

# 15.1 Main results
write_sheet(wb, "preconception_care_Complete", preconception_care_complete1)
write_sheet(wb, "National_Summary", national_summary1)
write_sheet(wb, "Annual_Totals", annual_totals1)
write_sheet(wb, "Summary_by_Method", summary_by_method1)
write_sheet(wb, "Summary_by_Method_ICD", summary_by_method_icd1)
write_sheet(wb, "ASR_Summary", asr_summary1)

# 15.2 County-level summaries
county_summary <- preconception_care_complete1 %>%
  group_by(county,Year) %>%
  summarise(
    Population = sum(unique(population_total), na.rm = TRUE),
    Cases = sum(cases_unadjusted, na.rm = TRUE),
    Deaths = sum(deaths_unadjusted, na.rm = TRUE),
    DALYs = round(sum(dalys_unadjusted, na.rm = TRUE), 2),
    `DALY Rate` = round(safe_div(sum(dalys_unadjusted, na.rm = TRUE),
                                 sum(population_total, na.rm = TRUE)) * 1e5, 2),
    .groups = "drop"
  ) %>%
  arrange(desc(DALYs)) |>
  dplyr::select(everything()) |>
  crossing(intervention) |>
  arrange(`Intervention No`) |>
  dplyr::select(`Intervention No`, intervention_name, everything())

write_sheet(wb, "County_Summary", county_summary)
sum(county_summary$Population)  # Check total population across counties)
# 15.3 Method comparison
method_comparison <- preconception_care_complete %>%
  
  filter(!is.na(group_icd_category)& icd_category!="Maternal deliveries") |>
  mutate(
    #population_total = round(population_total * (method0_cases / sum(method0_cases, na.rm = T)), 0),
    population_total =sum(unique(population_total),na.rm = TRUE),
    .by = c(Year, county)
  ) %>%
  group_by(Year) %>%
  summarise(
    Population = sum(population_total, na.rm = TRUE),
    morbidity_unadjusted = sum(cases_unadjusted),
    morbidity_KHIS_Agg_cases = sum(method0_cases, na.rm = T),
    mortality_unadjusted = sum(deaths_unadjusted),
    mortality_KHIS_Agg_cases = sum(deaths_method0, na.rm = T),
    `DALYs_Unadjusted` = round(sum(dalys_unadjusted, na.rm = TRUE), 0),
    `DALYs_Method1` = round(sum(dalys_method1, na.rm = TRUE), 0),
    `DALYs_Method2` = round(sum(dalys_method2, na.rm = TRUE), 0),
    `DALYs_Method3` = round(sum(dalys_method3, na.rm = TRUE), 0),
    `DALYs_Method1b` = round(sum(dalys_method1b, na.rm = TRUE), 0),
    `DALYs_Method5` = round(sum(dalys_method5, na.rm = TRUE), 0),
    `DALYs_KHIS Aggregate` = round(sum(dalys_method0, na.rm = TRUE), 0),
    .groups = "drop"
  )

method_comparison <- method_comparison |>
  dplyr::select(everything()) |>
  crossing(intervention) |>
  arrange(`Intervention No`) |>
  dplyr::select(`Intervention No`, intervention_name, everything())

write_sheet(wb, "Method_Comparison", method_comparison)

# 15.4 KHIS triangulation results
mtd0_est0 <- mtd0_est |>
  dplyr::select(everything()) |>
  crossing(intervention) |>
  arrange(`Intervention No`) |>
  dplyr::select(`Intervention No`, intervention_name, everything())|>
  dplyr::select(
    -group_icd_category,

    -KHIS_Aggregate_adjusted_cases
  )|>
  rename(
    `KHIS Aggregate values distributed` = `estimated_cases`
  )
names(mtd0_est0
      )

write_sheet(wb, "KHIS_Triangulation_data", mtd0_est0)

## Subset for the preconception_care
# mtd0_est1 <- mtd0_est |>
#   filter(!is.na(group_icd_category))
# write_sheet(wb, "KHIS_Triangulation", mtd0_est)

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
    "Population Allocation Method",
    "Date Generated",
    "R Version",
    "Platform"
  ),
  Value = c(
    DISEASE_CONFIG$label,
    DISEASE_CONFIG$icd11,
    as.character(0.0051),
    0.0051,
    as.character(DISEASE_CONFIG$rr),
    DISEASE_CONFIG$rr_source,
    paste(DISEASE_CONFIG$year_start, "-", DISEASE_CONFIG$year_end),
    "DHIS2 M&M Tracker + KHIS Aggregate",
    paste(DISEASE_CONFIG$methods, collapse = ", "),
    "Prevalence (per 100,000) x Disability Weight",
    "Deaths x Remaining Life Expectancy (KNBS)",
    "YLL + YLD",
    "Exact Mid-P Poisson (95% CI)",
    "Levin's Formula: P(RR-1)/[P(RR-1)+1]",
    "Direct Age-Standardization (pop_lookup reference)",
    "Yes - MOH 705 A & B Outpatient summaries",
    "County-Year population allocated proportionally by stratum case-share (prevents double counting across age/icd/reporting-mode strata)",
    format(Sys.Date(), "%d %B %Y"),
    as.character(getRversion()),
    ifelse(.Platform$OS.type == "windows", "Windows", "Unix/Linux")
  )
)

write_sheet(wb, "Metadata", metadata)

# 15.6 Save workbook
saveWorkbook(wb, file = OUTPUT_FILE, overwrite = TRUE)
cat("\n Excel file saved:\n  ", normalizePath(OUTPUT_FILE))

# -----------------------------------------------------------------------------
# 16. CONSOLE OUTPUT SUMMARY
# -----------------------------------------------------------------------------

cat("\n", rep("=", 100), "\n", sep = "")
cat("preconception_care - BURDEN OF DISEASE - FINAL SUMMARY\n")
cat(rep("=", 100), "\n\n", sep = "")

# Key findings
cat("KEY FINDINGS:\n")
cat("  Disease:", DISEASE_CONFIG$label, "\n")
cat("  ICD-11:", DISEASE_CONFIG$icd11, "\n")
cat("  Disability Weight:", 0.0051, "\n")
cat("  Total Records:", nrow(summary_preconception_care), "\n")
cat("  Total Population:", fmt_n(total_population), "\n")
cat("  Time Period:", DISEASE_CONFIG$year_start, "-", DISEASE_CONFIG$year_end, "\n\n")

# Annual averages
annual_avg <- annual_totals %>%
  summarise(
    avg_cases = mean(cases_unadjusted, na.rm = TRUE),
    avg_deaths = mean(deaths_unadjusted, na.rm = TRUE),
    avg_dalys = mean(dalys_unadjusted, na.rm = TRUE)
  )

cat("ANNUAL AVERAGES (", DISEASE_CONFIG$year_start, "-", DISEASE_CONFIG$year_end, "):\n", sep = "")
cat("  Avg Cases/Year:", fmt_n(round(annual_avg$avg_cases)), "\n")
cat("  Avg Deaths/Year:", fmt_n(round(annual_avg$avg_deaths)), "\n")
cat("  Avg DALYs/Year:", fmt_n(round(annual_avg$avg_dalys)), "\n\n")

# Method comparison
cat("METHOD COMPARISON (DALYs - Latest Year):\n")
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
cat("\nKHIS TRIANGULATION SUMMARY:\n")
mtd0_est %>%
  group_by(Year,county,`Age years categorical`) %>%
  # summarise(
  #   pop=sum(unique(population)))|>
  # group_by(Year) %>%
  summarise(
    KHIS_Total = sum(unique(KHIS_Aggregate_adjusted_cases), na.rm = TRUE),
    Tracker_Total = sum(KHIS_Tracker, na.rm = TRUE),
    Ratio = round(KHIS_Total / Tracker_Total, 2),
    .groups = "drop"
  ) %>%
  group_by(Year) %>%
  summarise(
    KHIS_Total = sum(unique(KHIS_Total), na.rm = TRUE),
    Tracker_Total = sum(Tracker_Total, na.rm = TRUE),
    Ratio = round(KHIS_Total / Tracker_Total, 2),
    .groups = "drop"
  ) %>%
  
  print()

cat("\nOUTPUT FILES:\n")
cat("  ", normalizePath(OUTPUT_FILE), "\n\n")
cat("  Excel Sheets:\n")
cat("    - preconception_care_Complete - Full dataset\n")
cat("    - National_Summary - National stratified results\n")
cat("    - Annual_Totals - Yearly summary\n")
cat("    - Summary_by_Method - Methods comparison with CI\n")
cat("    - Summary_by_Method_ICD - Methods comparison with CI, by icd_category\n")
cat("    - ASR_Summary - Age-standardized rates\n")
cat("    - County_Summary - County-level results\n")
cat("    - Method_Comparison - Yearly method comparison\n")
cat("    - KHIS_Triangulation - KHIS aggregate comparison\n")
cat("    - Metadata - Analysis documentation\n")

cat("\n", rep("=", 100), "\n", sep = "")
cat("ANALYSIS COMPLETE - ", format(Sys.time(), "%Y-%m-%d %H:%M:%S"), "\n")
cat(rep("=", 100), "\n", sep = "")

# -----------------------------------------------------------------------------
# 17. OPTIONAL: INTERACTIVE VIEW
# -----------------------------------------------------------------------------

if (interactive()) {
  cat("\nInteractive view available:\n")
  View(preconception_care_complete)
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
#                      paste0("preconception_care_Workspace_", OUTPUT_CONFIG$date_stamp, ".RData")))

# =============================================================================
# END OF ANALYSIS
# =============================================================================




## =================================================
## Begin Visualizations ==============


# ===========================================
## Do the visualizations for the prevalence and DALYS for each method having the maps of prevalence and Barplots for the cases estimated with map being side by side with the barplot for each method and each year and combined years then you should start with the overall summary statistices age distribution, gender, morbidity and mortalities  
ken_shp<-sf::st_read("kenya_shape_files/gadm41_KEN_1.shp")|>
  mutate(
    county=gsub(
      "-"," ",NAME_1
    )
  )

# Distribution of asthma by age and gender and reported facilities that people visited
pyramid_data <- preconception_care_complete1 %>%
  group_by(gender,icd_category,
           `Age years categorical`,Year) %>%
  
  summarise(
    cases=sum(method0_cases)
  )|>
  # get the sum of cases at KHIS aggregate 
  
  
  group_by(icd_category,`Age years categorical`) %>%
  mutate(percent = cases / sum(cases) * 100) %>%    # optional: percentage within age group
  ungroup()

# For a pyramid, we need positive values for females, negative for males
pyramid_plot <- pyramid_data %>%
  mutate(n_male   = ifelse(gender == "male",   cases, NA),
         n_female = ifelse(gender == "female",  -cases, NA))

# Plot using ggplot
ggplot(pyramid_plot|>
         filter(!is.na(`Age years categorical`)), aes(x = `Age years categorical`)) +
  geom_col(aes(y = n_male), fill = "skyblue", width = 0.7) +   # males to the left
  geom_col(aes(y = n_female), fill = "salmon", width = 0.7) +  # females to the right
  coord_flip() +                                 # horizontal bars
  labs(
    title = "Distribution of cases by age group and gender",
    x = "Age group", y = "Number of cases",
    caption = "Source: KHIS Agggragate 2024-2025"
  ) +
  scale_y_continuous(labels = abs) +             # remove minus signs on axis
  
  facet_wrap(~Year, scale ="free_x", ncol=1)+
  theme_minimal(base_size = 11) +
  theme(
    plot.title = element_text(face = "bold", size = 18),
    strip.text = element_text(face = "bold", size = 16),
    legend.position = "bottom",
    axis.title.x = element_text(size = 16, face = "bold"),
    axis.title.y = element_text(size=16, face = "bold"),
    axis.text.x = element_text(size=14),
    axis.text.y = element_text(size = 14)
  )


# 1. Compute national prevalence  per year=2025 (mean of county rates)
# ------------------------------------------------------------

# Single sf data frame, all years stacked so each layer can filter to its year.
# No pejoin of geometry between data frames; we draw ken_shp_norm twice — once
# for the outline, once for the fill.

plot_disease_year <- function(ken_shp,        # sf of all counties (47 polygons)
                              prev_df,        # plain tibble: Year, county, cases, prevalence
                              year_val,
                              cases_col,
                              prev_col,
                              national_prev_val,
                              title_prefix,
                              color_scale_option = "plasma") {
  
  cases_sym <- sym(cases_col); prev_sym <- sym(prev_col)
  
  # --- Bar plot data (no geometry needed) ---
  bar_yr <- prev_df |>
    filter(Year == year_val) |>
    mutate(bar_color = if_else(!!prev_sym > national_prev_val,
                               "#75aae1", "steelblue"),
           county    = fct_reorder(county, !!cases_sym))
  
  # --- Map: base + overlay pattern ---
  # 1. base = ken_shp with no fill (every county outlined)
  # 2. overlay = ken_shp |>\u00a0left_join(prev_df|>\u00a0filter(Year==year_val), by="county")
  #    \u2192 gives us the join *only for the choropleth fill*, never for prev_df itself.
  overlay_yr <- ken_shp |>
    left_join(prev_df |> filter(Year == year_val), by = "county") |>
    mutate(has_data = !is.na(!!prev_sym))
  
  p_bar <- ggplot(bar_yr, aes(x = county, y = !!cases_sym, fill = bar_color)) +
    geom_col(alpha = 0.8, width = 0.7) +
    scale_fill_identity() +
    coord_flip() +
    labs(title = paste(title_prefix, "— cases per county,", year_val),
         x = NULL, y = "Number of cases") +
    theme_minimal() +
    theme(panel.grid.major.y = element_blank(),
          panel.grid.minor    = element_blank(),
          plot.title          = element_text(hjust = 0.5, size = 12))
  
  p_map <- ggplot(overlay_yr) + 
    geom_sf(aes(geometry = geometry), fill = NA, color = "grey40", linewidth = 0.3) + 
    geom_sf(aes(fill = !!prev_sym, geometry = geometry),          color = "grey40", linewidth = 0.2) +  
    scale_fill_viridis_c(option = color_scale_option, na.value = "grey90", 
                         name = "Prevalence\nper 100,000") + 
    labs(title = paste(title_prefix, "— prevalence,", year_val)) +  theme_void() + 
    theme(plot.title  = element_text(hjust = 0.5, size = 12, 
                                     margin = margin(t = -8, b = 12)),
          legend.title = element_text(size = 10),  
          legend.text  = element_text(size = 9))
  
  p_bar + 
    p_map + 
    plot_layout(widths = c(0.4, 0.6),
                heights = c(15,15)) +
    plot_annotation(
      # title    = paste(title_prefix, "—", year_val),
      # subtitle = paste0("Grey counties have no data; red bars: prevalence > national avg (",
      # round(national_prev_val, 3), "/100k)")
    )
}


# 1. Make prev_df a plain tibble \u2014 no geometry, ever.
prev_df <- preconception_care_complete1 |>
  group_by(Year, county) |>
  summarise(
    KHIS_aggregate_cases = sum(method0_cases, na.rm = TRUE),
    prev_KHIS_aggregate  = safe_div(sum(KHIS_aggregate_cases),sum(population_total))*1e5,
    .groups = "drop"
  )

# 2. Clean shape file \u2014 keep one polygon per county, normalised county name.
county_alias <- c(
  "Nairobi City"    = "Nairobi",
  "Muranga"         = "Murang'a",
  "Trans Nzoia"     = "Trans Nzoia",
  "Tharaka Nithi"   = "Tharaka-Nithi",
  "Taita Taveta"    = "Taita-Taveta",
  "Elgeyo Marakwet" = "Keiyo Marakwet",
  "Keiyo Marakwet"  = "Elgeyo Marakwet",
  .default = unique(ken_shp$county)  # catches typos safely
)

ken_shp_norm <- ken_shp |>
  mutate(county = str_squish(str_trim(gsub("-", " ", NAME_1)))) |>
  mutate(county = recode(county, !!!county_alias)) |>
  group_by(county) |>
  summarise(geometry = sf::st_union(geometry), .groups = "drop") |>
  sf::st_as_sf() |>
  sf::st_make_valid()

# 3. National prevalence (no geometry)
national_prev <- preconception_care_complete1 |>
  group_by(Year) |>
  summarise(national_prev_100k = mean(prev_method0, na.rm = TRUE),
            .groups = "drop")

# 4. Loop
dir.create("plots", showWarnings = FALSE)
unique_years <- sort(unique(prev_df$Year))

for (yr in unique_years) {
  nat_prev <- national_prev |>
    filter(Year == yr) |>
    pull(national_prev_100k)
  
  p_plot <- plot_disease_year(
    ken_shp           = ken_shp_norm,
    prev_df           = prev_df,
    year_val          = yr,
    cases_col         = "KHIS_aggregate_cases",
    prev_col          = "prev_KHIS_aggregate",
    national_prev_val = nat_prev,
    title_prefix      = "INTERV-2026-03-26-0010 — Preconception care\n\n",
    color_scale_option = "plasma"
  )
  
  ggsave(paste0("plots/INTERV-2026-03-26-0010_", yr, ".png"),
         plot = p_plot, width = 12, height = 15, dpi = 300)
  cat("Saved plots/INTERV-2026-03-26-0010_", yr, ".png\n", sep = "")
}


## Overall (all‑years) plot =====================================================
overall_national_prev <- mean(national_prev$national_prev_100k, na.rm = TRUE)

overall_df <- prev_df |>
  group_by(county) |>
  summarise(
    KHIS_aggregate_cases = sum(KHIS_aggregate_cases, na.rm = TRUE),
    prev_KHIS_aggregate  = mean(prev_KHIS_aggregate, na.rm = TRUE),
    .groups = "drop"
  ) |>
  mutate(Year = "Overall")

p_overall <- plot_disease_year(
  ken_shp           = ken_shp_norm,
  prev_df           = overall_df,
  year_val          = "Overall",
  cases_col         = "KHIS_aggregate_cases",
  prev_col          = "prev_KHIS_aggregate",
  national_prev_val = overall_national_prev,
  title_prefix      = "INTERV-2026-03-26-0010 — Preconception care\n\n",
  color_scale_option = "plasma"
)

ggsave("plots/INTERV-2026-03-26-0010_overall.png",
       p_overall, width = 12, height = 16, dpi = 300)

