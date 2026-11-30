# =============================================================================
# INTERV-2026-03-30-0005	Anti-D Serum and Blood Thinner for Expectant Women
# BURDEN OF DISEASE ANALYSIS - COMPLETE IMPLEMENTATION
# High-Risk Antenatal Mothers - Level 6 Facilities Package
# =============================================================================
# DISEASE: High-Risk Antenatal Mothers - Level 6 Facilities Package (Various ICD-11 Codes)
# ICD-11: JA86.0 (Maternal care for suspected CNS malformation in fetus),
#         KA84 (Haemolytic disease of fetus or newborn), NE80.2 (Rh incompatibility reaction),
#         JA61 / JA61.2 (Superficial thrombophlebitis in pregnancy),
#         JA61.3 (Deep phlebothrombosis in pregnancy), JA61.5 (Cerebral venous thrombosis in pregnancy),
#         JA61.Z (Venous complications in pregnancy, unspecified),
#         JB41.1 (Deep phlebothrombosis in the puerperium), JB42.2 (Obstetric blood-clot embolism)
# DISABILITY WEIGHT: case-weighted mean by ICD-11 category (GBD 2019; see DISEASE_CONFIG$dw per product group)
# RR FOR MORTALITY: 1.0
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
  code_pattern = "ja86.0|ka84|ja61|jb41.1|jb42.2|ne80.2",
  label = "INTERV-2026-03-30-0005	Anti-D Serum and Blood Thinner for Expectant Women",
  icd11 = "ja86.0|ka84|ja61|ja61.2|ja61.3|ja61.5|ja61.z|jb41.1|jb42.2|ne80.2",
  rr = 1.0,
  year_start = 2022,
  year_end = 2025,
  dw_source = "GBD 2019",
  rr_source = "GBD 2019",
  methods = c("Unadjusted", "M1_Facility", "M2_Catchment",
              "M3_BedCapacity", "M1b_Level4-6", "M5_MOH718"),
  icd_categories = c()
)

# Output configuration
OUTPUT_CONFIG <- list(
  dir = "Outputs",
  prefix = "Anti_D_Serun_Burden_of_Disease",
  date_stamp = format(Sys.Date(), "%Y%m%d")
)

# Create output directory
if (!dir.exists(OUTPUT_CONFIG$dir)) {
  dir.create(OUTPUT_CONFIG$dir, recursive = TRUE)
}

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
    Morbidity = fmt_ci(s$morbidity_rate, s$morb_lo, s$morb_hi),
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

population <- fread(
  "https://warehouse.cema.africa/api/v2/dataset/life-expenctancy/CKmbjJIQYe0?fmt=csv"
)
head(population)
population <- copy(population)
population1 <- population %>%
  filter(sex == "female") %>%
  group_by(county, year_le, age_group, sex) %>%
  summarise(pop = sum(population, na.rm = TRUE), .groups = "drop") %>%
  mutate(
    county = case_when(
      county == "Elgeyo-\n Marakwet" ~ "Elgeyo Marakwet",
      TRUE ~ county
    )
  ) %>%
  ungroup()

# Shared join keys
STRATA_KEYS <- c("county", "Year", "gender", "Age years categorical",
                 "M&MCCoD  Reporting Mode", "Level3", "Level6_a", "icd_category")

POP_KEYS <- c(
  "county",
  "Year" = "year_le",
  "Age years categorical" = "age_group",
  "gender" = "sex"
)

# -----------------------------------------------------------------------------
# 5. DATA PREPARATION - Anti_D_Serun RECORDS
# -----------------------------------------------------------------------------

cat("\n", rep("=", 100), "\n", sep = "")
cat("High-Risk Antenatal Mothers - Level 6 Facilities Package - BURDEN OF DISEASE ANALYSIS\n")
cat(rep("=", 100), "\n\n", sep = "")

cat("[1] Extracting Anti_D_Serun records from DHIS2...\n")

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

# Extract Anti_D_Serun records
Anti_D_Serun_raw_all <- df_dfs %>%
  filter(grepl("ja86.0|ka84|ja61|jb41.1|jb42.2|ne80.2", Final_Code, ignore.case = TRUE)) %>%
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
    `Age years categorical` = fix_age_groups(`Age years categorical`)
  ) %>%
  filter(
    Year >= DISEASE_CONFIG$year_start,
    Year <= DISEASE_CONFIG$year_end
  ) %>%
  mutate(
    dw = case_when(
      # From GBD 2019 - Maternal disorders (Other)
      grepl("JA86", Final_Code, ignore.case = T) ~ 0.067,  # Maternal care for red cell antibodies - Rh incompatibility
      # From GBD 2019 - Perinatal conditions (estimate from similar conditions)
      grepl("ka84", Final_Code, ignore.case = T) ~ 0.067,  # Haemolytic disease of fetus or newborn
      # Same mechanism as JA86.0 (Rh incompatibility), no distinct GBD entry
      grepl("NE80.2", Final_Code, ignore.case = T) ~ 0.067,  # Rh incompatibility reaction
      # From GBD 2019 - Other hypertensive disorders of pregnancy
      grepl("JA61", Final_Code, ignore.case = T) ~ 0.049,  # Deep phlebothrombosis in pregnancy
      # From GBD 2019 - Other maternal infections
      grepl("jb41", Final_Code, ignore.case = T) ~ 0.051,  # Deep phlebothrombosis in the puerperium
      # From GBD 2019 - Eclampsia (severe event with high disability)
      grepl("jb42", Final_Code, ignore.case = T) ~ 0.602,  # Obstetric blood-clot embolism
      TRUE ~ NA_real_
    ),
    # Categorize by ICD code
    icd_category = case_when(
      grepl("jb2", Final_Code, ignore.case = TRUE) ~ "Delivery",
      grepl("JB42.2", Final_Code, ignore.case = TRUE) ~ "JB42.2 - Obstetric blood-clot embolism",
      grepl("JB41.1", Final_Code, ignore.case = TRUE) ~ "JB41.1 - Deep phlebothrombosis in the puerperium",
      grepl("JA61.3", Final_Code, ignore.case = TRUE) ~ "JA61.3 - Deep phlebothrombosis in pregnancy",
      grepl("JA61.2", Final_Code, ignore.case = TRUE) ~ "JA61.2 - Superficial thrombophlebitis in pregnancy",
      grepl("JA61.5", Final_Code, ignore.case = TRUE) ~ "JA61.5 - Cerebral venous thrombosis in pregnancy",
      grepl("JA61.Z", Final_Code, ignore.case = TRUE) ~ "JA61.Z - Venous complications in pregnancy, unspecified",
      grepl("JA61", Final_Code, ignore.case = TRUE) ~ "JA61 - Venous complications in pregnancy",
      grepl("KA84", Final_Code, ignore.case = TRUE) ~ "KA84 - Haemolytic disease of fetus or newborn",
      grepl("JA86.0", Final_Code, ignore.case = TRUE) ~ "JA86.0 - Maternal care for suspected CNS malformation in fetus",
      grepl("NE80.2", Final_Code, ignore.case = TRUE) ~ "NE80.2 - Rh incompatibility reaction",
      TRUE ~ "Other Anti-D Serum and Blood Thinner for women"
    ),
    # Clinical product group -- drives the two separate burden-of-disease outputs
    # NOTE: JA61 and its sub-codes (JA61.2/.3/.5/.Z) are grouped under
    # "Anti-D Serum" per explicit user direction, alongside JA86.0/KA84/NE80.2.
    # "Blood Thinner" now covers only the puerperium/embolism codes (JB41.1, JB42.2).
    product_group = case_when(
      grepl("jb2", Final_Code, ignore.case = TRUE) ~ NA_character_,  # Delivery, excluded from both groups
      grepl("JA86.0|KA84|NE80.2|JA61", Final_Code, ignore.case = TRUE) ~ "Anti-D Serum",
      grepl("JB41.1|JB42.2", Final_Code, ignore.case = TRUE) ~ "Blood Thinner",
      TRUE ~ NA_character_
    ),
    # --- Sub-category for proportions (Anti-D, Oral, Injectable) ---
    # Kept independent of product_group so the clinical sub-labels stay correct
    # even though JA61 now lives in the "Anti-D Serum" product_group workbook.
    sub_category = case_when(
      grepl("JA86.0|KA84|NE80.2", Final_Code, ignore.case = TRUE) ~ "Anti-D Serum for Rhesus negative Women",
      grepl("JA61|JB41\\.1", Final_Code, ignore.case = TRUE) ~ "Oral Blood thinners for expectant women",
      grepl("JB42\\.2", Final_Code, ignore.case = TRUE) ~ "Injectable Blood thinners for expectant women",
      TRUE ~ "Other / Unclassified"
    )
  ) %>%
  rename(keph_level_name = keph_level_name.x,
         county = county.x) %>%
  ## Filter the reproductive 15-49 for females
  filter(between(`Age years`, 15, 49) & gender == "female") %>%
  mutate(
    Level6_a = case_when(is.na(Level6) ~ coalesce(c(Level5)),
                         is.na(Level5) ~ coalesce(Level4),
                         TRUE ~ Level6)
  )

# -----------------------------------------------------------------------------
# 5b. PER-PRODUCT-GROUP BURDEN OF DISEASE ANALYSIS
# -----------------------------------------------------------------------------
## Sections 6-17 run once per clinical product group, each producing its own
## independent Excel workbook (Anti-D Serum vs Blood Thinner).
PRODUCT_GROUPS <- c("Anti-D Serum", "Blood Thinner")

# We'll store the final complete dataframes for each group to combine later
complete_dfs <- list()

for (product_grp in PRODUCT_GROUPS) {
  
  cat("\n", rep("#", 100), "\n", sep = "")
  cat("PRODUCT GROUP:", product_grp, "\n")
  cat(rep("#", 100), "\n\n", sep = "")
  
  Anti_D_Serun_raw <- Anti_D_Serun_raw_all %>% filter(product_group == product_grp)
  
  OUTPUT_FILE <- file.path(
    OUTPUT_CONFIG$dir,
    paste0(ifelse(product_grp == "Anti-D Serum", "Anti_D_Serum", "Blood_Thinner"),
           "_Burden_of_Disease_", OUTPUT_CONFIG$date_stamp, ".xlsx")
  )
  
  cat("   Records found:", nrow(Anti_D_Serun_raw), "\n")
  
  ## Derive a single disease-level disability weight, case-weighted
  DISEASE_CONFIG$dw <- mean(Anti_D_Serun_raw$dw, na.rm = TRUE)
  cat("   Disability weight (case-weighted):", round(DISEASE_CONFIG$dw, 4), "\n")
  
  # Display ICD code distribution
  cat("\n[2] ICD-11 code distribution:\n")
  Anti_D_Serun_raw %>%
    group_by(icd_category) %>%
    summarise(Count = n(), .groups = "drop") %>%
    arrange(desc(Count)) %>%
    print()
  ## Display by level 3 of disease hierarchy
  Anti_D_Serun_raw %>%
    group_by(Level3) %>%
    summarise(Count = n(), .groups = "drop") %>%
    arrange(desc(Count)) %>%
    print()
  Anti_D_Serun_raw %>%
    group_by(Level6_a) %>%
    summarise(Count = n(), .groups = "drop") %>%
    print()
  
  # Display age distribution
  cat("\n[3] Age distribution:\n")
  Anti_D_Serun_raw %>%
    group_by(`Age years categorical`) %>%
    summarise(Count = n(), .groups = "drop") %>%
    print()
  
  # Display gender distribution
  cat("\n[4] Gender distribution:\n")
  Anti_D_Serun_raw %>%
    group_by(gender) %>%
    summarise(Count = n(), .groups = "drop") %>%
    print()
  
  # Display reporting mode distribution
  cat("\n[5] Reporting mode distribution:\n")
  Anti_D_Serun_raw %>%
    group_by(`M&MCCoD  Reporting Mode`) %>%
    summarise(Count = n(), .groups = "drop") %>%
    print()
  
  # -----------------------------------------------------------------------------
  # 6. CASE ESTIMATION METHODS
  # -----------------------------------------------------------------------------
  
  cat("\n[6] Computing case estimates using all methods...\n")
  
  # Helper to aggregate cases
  aggregate_cases <- function(df) {
    df %>%
      group_by(county, Year, gender, keph_level_name,
               `Age years categorical`, `M&MCCoD  Reporting Mode`, Level3, Level6_a, icd_category) %>%
      summarise(cases = sum(number),
                dw = mean(dw, na.rm = TRUE),
                .groups = "drop") %>%
      mutate(
        `M&MCCoD  Reporting Mode` = case_when(
          `M&MCCoD  Reporting Mode` %in% c("Mortality", "Bid", "Unknown") ~ "Mortality",
          TRUE ~ `M&MCCoD  Reporting Mode`
        )
      )
  }
  
  ## KHIS AGGREGATE
  # -----------------------------------------------------------------------------
  # 6. KHIS AGGREGATE DATA TRIANGULATION
  # -----------------------------------------------------------------------------
  
  cat("\n[3] Loading KHIS aggregate data for triangulation...\n")
  
  # 6a. Tracker summary by strata
  summary_anti_d <- Anti_D_Serun_raw %>%
    count(Year, county, gender, `Age years categorical`, `M&MCCoD  Reporting Mode`, Level3, Level6_a, icd_category) %>%
    ungroup() %>%
    arrange(`M&MCCoD  Reporting Mode`)
  
  # 6b. County-level totals (2022 onwards)
  county_summary <- summary_anti_d %>%
    group_by(Year, county) %>%
    summarise(cases = sum(n), .groups = "drop") %>%
    ungroup()
  
  # 6c. KHIS aggregate with reporting rate
  cat("   Reading KHIS kb23 data...\n")
  
  ## Reading the KHIS data to get the preterm babies and their reporting rate
  population_denominator <- readxl::read_excel("Outputs/Denominator data for RMNCAH package.xlsx")
  names(population_denominator)
  
  ## Subset the preterm population in the country
  denominator <- population_denominator %>%
    dplyr::select(county, year, pregnant_pop = `Estimated Number of Pregnant Women`, 
                  rate = `MOH 711 Integrated Summary Report: Reproductive & Child Health, Medical & Rehabilitation Services Rev 2020  - Reporting rate`) %>%
    mutate(est_pop_pregn = round(safe_div(pregnant_pop, (rate / 100)), 0))
  
  khis_agg <- copy(denominator)
  # NOTE: No disease-specific KHIS aggregate case data exists for this
  # intervention (per header: "DATA SOURCE: DHIS2 M&M Tracker only (NO KHIS
  # Aggregate)"). `khis_agg`/`pregnant_pop` is a POPULATION denominator only
  # (used below via population3 for rate calculations across all methods) --
  # it must not be redistributed as a case-count numerator (that previously
  # produced a spurious "Method 0" of ~population size, not case counts).

  cat("   KHIS population denominator loaded\n") # ======================================
  
  Anti_D_county_summary <- Anti_D_Serun_raw %>%
    aggregate_cases() %>%
    group_by(
      county, Year, `Age years categorical`,
      `M&MCCoD  Reporting Mode`,
      Level6_a
    ) %>%
    summarise(
      n = sum(cases)
    ) %>%
    group_by(
      Year, county, Level6_a
    ) %>%
    reframe(
      cases = sum(n)
    ) %>%
    ungroup()
  
  # 6a. Method 1 - Facility weighting ============================================
  
  ## Set the age category for women of reproductive age (WRA)
  wra <- c("15-19", "20-24", "25-29", "30-34", "35-39", "40-44", "45-49")
  population2 <- population1 %>%
    filter(age_group %in% wra) %>%
    mutate(
      prop = pop / sum(pop),
      .by = c(county, year_le)
    ) %>%
    ungroup()
  population2 %>% group_by(county, year_le) %>% summarise(n = sum(prop))
  
  ## Join the population with the khis estimated pregnant women based on their population size
  population3 <- population2 %>%
    left_join(khis_agg,
              by = c("year_le" = "year", "county")) %>%
    mutate(
      pop = round(prop * pregnant_pop)
    ) %>%
    dplyr::select(county, year_le, sex, age_group, pop)
  
  if (interactive()) View(population3)
  
  mtd1 <- Anti_D_Serun_raw %>%
    aggregate_cases() %>%
    left_join(
      weightings %>% dplyr::select(county, `Keph level`, weights_by_facility),
      by = c("county", "keph_level_name" = "Keph level")
    ) %>%
    mutate(cases_weighted = round(safe_div(cases, weights_by_facility), 0),
           dw = mean(dw, na.rm = TRUE)) %>%
    group_by(county, gender, `Age years categorical`, Year, `M&MCCoD  Reporting Mode`, Level3, Level6_a, icd_category) %>%
    summarise(
      cases_total = sum(cases, na.rm = TRUE),
      estimated_cases_total = sum(cases_weighted, na.rm = TRUE),
      dw = mean(dw, na.rm = TRUE),
      .groups = "drop"
    ) %>%
    left_join(population3,
              by = POP_KEYS)
  
  if (interactive()) View(mtd1)
  # 6b. Method 2 - Catchment population
  mtd2 <- Anti_D_Serun_raw %>%
    aggregate_cases() %>%
    left_join(
      weightings %>%
        dplyr::select(county, `Keph level`, weight_by_catchment_pop) %>%
        filter(!is.na(weight_by_catchment_pop)),
      by = c("county", "keph_level_name" = "Keph level")
    ) %>%
    mutate(cases_weighted = round(safe_div(cases, weight_by_catchment_pop), 0)) %>%
    group_by(county, gender, `Age years categorical`, Year, `M&MCCoD  Reporting Mode`, Level3, Level6_a, icd_category) %>%
    summarise(
      cases_total = sum(cases, na.rm = TRUE),
      estimated_cases_total = sum(cases_weighted, na.rm = TRUE),
      .groups = "drop"
    ) %>%
    left_join(population3, by = POP_KEYS)

  # 6c. Method 3 - Bed capacity
  mtd3 <- Anti_D_Serun_raw %>%
    aggregate_cases() %>%
    left_join(
      weightings %>%
        dplyr::select(county, weght_by_bedcapacity) %>%
        filter(!is.na(weght_by_bedcapacity)),
      by = "county"
    ) %>%
    mutate(cases_weighted = round(safe_div(cases, weght_by_bedcapacity), 0)) %>%
    group_by(county, gender, `Age years categorical`, Year, `M&MCCoD  Reporting Mode`, Level3, Level6_a, icd_category) %>%
    summarise(
      cases_total = sum(cases, na.rm = TRUE),
      estimated_cases_total = sum(cases_weighted, na.rm = TRUE),
      .groups = "drop"
    ) %>%
    left_join(population3, by = POP_KEYS)

  # 6d. Method 1b - Level 4-6 reporting rate
  mtd1b <- Anti_D_Serun_raw %>%
    aggregate_cases() %>%
    left_join(
      weightings %>%
        dplyr::select(county, `weights by_level_4_6`) %>%
        filter(!is.na(`weights by_level_4_6`)),
      by = "county"
    ) %>%
    mutate(cases_weighted = round(safe_div(cases, `weights by_level_4_6`), 0)) %>%
    group_by(county, gender, `Age years categorical`, Year, `M&MCCoD  Reporting Mode`, Level3, Level6_a, icd_category) %>%
    summarise(
      cases_total = sum(cases, na.rm = TRUE),
      estimated_cases_total = sum(cases_weighted, na.rm = TRUE),
      .groups = "drop"
    ) %>%
    left_join(population3, by = POP_KEYS) %>%
    rename(level4_level6_method = estimated_cases_total)
  
  # 6e. Method 5 - MOH 718 reporting rate
  mtd5 <- Anti_D_Serun_raw %>%
    aggregate_cases() %>%
    left_join(
      moh_718_rate,
      by = c("Year" = "year", "county")
    ) %>%
    mutate(cases_weighted = round(safe_div(cases, rate1 / 100), 0)) %>%
    group_by(county, gender, `Age years categorical`, Year, `M&MCCoD  Reporting Mode`, Level3, Level6_a, icd_category) %>%
    summarise(
      cases_total = sum(cases, na.rm = TRUE),
      estimated_cases_total = sum(cases_weighted, na.rm = TRUE),
      .groups = "drop"
    ) %>%
    left_join(population3, by = POP_KEYS) %>%
    rename(MOH_718_reporting_rate = estimated_cases_total)
  
  # 6f. Combine all methods
  combined_data <- mtd1 %>%
    left_join(
      mtd2 %>% dplyr::select(-cases_total, -pop) %>%
        rename(mtd2 = estimated_cases_total),
      by = STRATA_KEYS
    ) %>%
    left_join(
      mtd3 %>% dplyr::select(-cases_total, -pop) %>%
        rename(mtd3 = estimated_cases_total),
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
  cat("\n[7] Annual case totals by method:\n")
  combined_data %>%
    group_by(Year) %>%
    summarise(
      Unadjusted = sum(cases_total, na.rm = TRUE),
      Method1 = sum(estimated_cases_total, na.rm = TRUE),
      Method2 = sum(mtd2, na.rm = TRUE),
      Method3 = sum(mtd3, na.rm = TRUE),
      Method1b = sum(level4_level6_method, na.rm = TRUE),
      Method5 = sum(MOH_718_reporting_rate, na.rm = TRUE),
      dw = mean(dw),
      .groups = "drop"
    ) %>%
    print()
  
  # -----------------------------------------------------------------------------
  # 7. ICD CATEGORY-SPECIFIC SUMMARY
  # -----------------------------------------------------------------------------
  
  cat("\n[8] Generating ICD category-specific summary...\n")
  
  icd_category_summary <- Anti_D_Serun_raw %>%
    group_by(icd_category, Year) %>%
    summarise(
      Records = n(),
      Morbidity = sum(`M&MCCoD  Reporting Mode` == "Morbidity"),
      Mortality = sum(`M&MCCoD  Reporting Mode` == "Mortality"),
      .groups = "drop"
    )
  
  cat("\nICD category summary:\n")
  print(icd_category_summary)
  
  # -----------------------------------------------------------------------------
  # 8. MORBIDITY ANALYSIS (YLD) WITH RATES
  # -----------------------------------------------------------------------------
  
  cat("\n[9] Computing morbidity (YLD) with rates...\n")
  
  morbidity_data <- combined_data %>%
    filter(`M&MCCoD  Reporting Mode` == "Morbidity") %>%
    group_by(county, Year, gender, `Age years categorical`, Level3, Level6_a, icd_category) %>%
    summarise(
      population_total = sum(pop, na.rm = TRUE),
      cases_unadjusted = sum(cases_total, na.rm = TRUE),
      method1_cases = sum(estimated_cases_total, na.rm = TRUE),
      method2_cases = sum(mtd2, na.rm = TRUE),
      method3_cases = sum(mtd3, na.rm = TRUE),
      method1b_cases = sum(level4_level6_method, na.rm = TRUE),
      method5_cases = sum(MOH_718_reporting_rate, na.rm = TRUE),
      dw = mean(dw),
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

      # YLD = Prevalence × Disability Weight (crude counts)
      yld_unadjusted_crude = cases_unadjusted * mean(dw, na.rm = TRUE),
      yld_method1_crude = method1_cases * mean(dw, na.rm = TRUE),
      yld_method2_crude = method2_cases * mean(dw, na.rm = TRUE),
      yld_method3_crude = method3_cases * mean(dw, na.rm = TRUE),
      yld_method1b_crude = method1b_cases * mean(dw, na.rm = TRUE),
      yld_method5_crude = method5_cases * mean(dw, na.rm = TRUE),

      # YLD = Prevalence × Disability Weight (rate-based)
      yld_unadjusted = prev_unadjusted * mean(dw, na.rm = TRUE),
      yld_method1 = prev_method1 * mean(dw, na.rm = TRUE),
      yld_method2 = prev_method2 * mean(dw, na.rm = TRUE),
      yld_method3 = prev_method3 * mean(dw, na.rm = TRUE),
      yld_method1b = prev_method1b * mean(dw, na.rm = TRUE),
      yld_method5 = prev_method5 * mean(dw, na.rm = TRUE)
    )
  
  # -----------------------------------------------------------------------------
  # 9. MORTALITY ANALYSIS (YLL) WITH RATES
  # -----------------------------------------------------------------------------
  
  cat("\n[10] Computing mortality (YLL) with rates...\n")
  
  mortality_data <- combined_data %>%
    filter(`M&MCCoD  Reporting Mode` == "Mortality") %>%
    group_by(county, Year, gender, `Age years categorical`, icd_category) %>%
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
      # YLL = Deaths × Life Expectancy (crude)
      yll_unadjusted_crude = deaths_unadjusted * life_expectancy,
      yll_method1_crude = deaths_method1 * life_expectancy,
      yll_method2_crude = deaths_method2 * life_expectancy,
      yll_method3_crude = deaths_method3 * life_expectancy,
      yll_method1b_crude = deaths_method1b * life_expectancy,
      yll_method5_crude = deaths_method5 * life_expectancy,

      # YLL = Deaths × Life Expectancy (rate-based)
      yll_unadjusted = safe_div(deaths_unadjusted, population) * 1e5 * life_expectancy,
      yll_method1 = safe_div(deaths_method1, population) * 1e5 * life_expectancy,
      yll_method2 = safe_div(deaths_method2, population) * 1e5 * life_expectancy,
      yll_method3 = safe_div(deaths_method3, population) * 1e5 * life_expectancy,
      yll_method1b = safe_div(deaths_method1b, population) * 1e5 * life_expectancy,
      yll_method5 = safe_div(deaths_method5, population) * 1e5 * life_expectancy
    )
  
  # -----------------------------------------------------------------------------
  # 10. COMPLETE Anti_D_Serun DATAFRAME (DALYs)
  # -----------------------------------------------------------------------------
  
  cat("\n[11] Building complete Anti_D_Serun dataframe with DALYs...\n")
  
  Anti_D_Serun_complete <- morbidity_data %>%
    full_join(
      mortality_data,
      by = c("county", "Year", "gender", "Age years categorical", "icd_category")
    ) %>%
    mutate(
      # Replace NAs with zeros
      across(where(is.numeric), ~ replace_na(.x, 0)),
      
      # Crude DALYs (YLL_crude + YLD_crude)
      dalys_unadjusted_crude = yll_unadjusted_crude + yld_unadjusted_crude,
      dalys_method1_crude = yll_method1_crude + yld_method1_crude,
      dalys_method2_crude = yll_method2_crude + yld_method2_crude,
      dalys_method3_crude = yll_method3_crude + yld_method3_crude,
      dalys_method1b_crude = yll_method1b_crude + yld_method1b_crude,
      dalys_method5_crude = yll_method5_crude + yld_method5_crude,

      # Rate-based DALYs (YLL_rate + YLD_rate)
      dalys_unadjusted = yll_unadjusted + yld_unadjusted,
      dalys_method1 = yll_method1 + yld_method1,
      dalys_method2 = yll_method2 + yld_method2,
      dalys_method3 = yll_method3 + yld_method3,
      dalys_method1b = yll_method1b + yld_method1b,
      dalys_method5 = yll_method5 + yld_method5,

      # DALY rates (per 100,000) - already rate-based
      daly_rate_unadjusted = dalys_unadjusted,
      daly_rate_method1 = dalys_method1,
      daly_rate_method2 = dalys_method2,
      daly_rate_method3 = dalys_method3,
      daly_rate_method1b = dalys_method1b,
      daly_rate_method5 = dalys_method5
    ) %>%
    filter(!is.na(county))
  
  cat("   Complete dataset rows:", nrow(Anti_D_Serun_complete), "\n")
  
  ## Population 
  pop <- Anti_D_Serun_complete %>%
    distinct(
      Year, county, `Age years categorical`, population_total
    ) %>%
    group_by(Year, county) %>%
    reframe(population = sum(population_total)) %>%
    ungroup()
  
  if (interactive()) View(pop)
  
  ## -------------------------------------------------------------------------------
  
  # -----------------------------------------------------------------------------
  # 11. NATIONAL SUMMARY WITH RATE-BASED DALYs
  # -----------------------------------------------------------------------------
  
  cat("\n[12] Generating national summary with rate-based DALYs...\n")
  
  national_summary <- Anti_D_Serun_complete %>%
    filter(Level3 != "Delivery") %>%
    filter(!is.na(gender), !is.na(`Age years categorical`)) %>%
    group_by(Year, `Age years categorical`, Level3, Level6_a) %>%
    summarise(
      # Population
      population_total = sum(unique(population_total), na.rm = TRUE),
      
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

      # Crude YLD
      yld_unadjusted_crude = sum(yld_unadjusted_crude, na.rm = TRUE),
      yld_method1_crude = sum(yld_method1_crude, na.rm = TRUE),
      yld_method2_crude = sum(yld_method2_crude, na.rm = TRUE),
      yld_method3_crude = sum(yld_method3_crude, na.rm = TRUE),
      yld_method1b_crude = sum(yld_method1b_crude, na.rm = TRUE),
      yld_method5_crude = sum(yld_method5_crude, na.rm = TRUE),

      # Rate-based YLD
      yld_unadjusted = sum(yld_unadjusted, na.rm = TRUE),
      yld_method1 = sum(yld_method1, na.rm = TRUE),
      yld_method2 = sum(yld_method2, na.rm = TRUE),
      yld_method3 = sum(yld_method3, na.rm = TRUE),
      yld_method1b = sum(yld_method1b, na.rm = TRUE),
      yld_method5 = sum(yld_method5, na.rm = TRUE),

      # Crude YLL
      yll_unadjusted_crude = sum(yll_unadjusted_crude, na.rm = TRUE),
      yll_method1_crude = sum(yll_method1_crude, na.rm = TRUE),
      yll_method2_crude = sum(yll_method2_crude, na.rm = TRUE),
      yll_method3_crude = sum(yll_method3_crude, na.rm = TRUE),
      yll_method1b_crude = sum(yll_method1b_crude, na.rm = TRUE),
      yll_method5_crude = sum(yll_method5_crude, na.rm = TRUE),

      # Rate-based YLL
      yll_unadjusted = sum(yll_unadjusted, na.rm = TRUE),
      yll_method1 = sum(yll_method1, na.rm = TRUE),
      yll_method2 = sum(yll_method2, na.rm = TRUE),
      yll_method3 = sum(yll_method3, na.rm = TRUE),
      yll_method1b = sum(yll_method1b, na.rm = TRUE),
      yll_method5 = sum(yll_method5, na.rm = TRUE),

      # Crude DALYs
      dalys_unadjusted_crude = sum(dalys_unadjusted_crude, na.rm = TRUE),
      dalys_method1_crude = sum(dalys_method1_crude, na.rm = TRUE),
      dalys_method2_crude = sum(dalys_method2_crude, na.rm = TRUE),
      dalys_method3_crude = sum(dalys_method3_crude, na.rm = TRUE),
      dalys_method1b_crude = sum(dalys_method1b_crude, na.rm = TRUE),
      dalys_method5_crude = sum(dalys_method5_crude, na.rm = TRUE),

      # Rate-based DALYs
      dalys_unadjusted = sum(dalys_unadjusted, na.rm = TRUE),
      dalys_method1 = sum(dalys_method1, na.rm = TRUE),
      dalys_method2 = sum(dalys_method2, na.rm = TRUE),
      dalys_method3 = sum(dalys_method3, na.rm = TRUE),
      dalys_method1b = sum(dalys_method1b, na.rm = TRUE),
      dalys_method5 = sum(dalys_method5, na.rm = TRUE),

      # DALY rates (per 100,000)
      daly_rate_unadjusted = sum(daly_rate_unadjusted, na.rm = TRUE),
      daly_rate_method1 = sum(daly_rate_method1, na.rm = TRUE),
      daly_rate_method2 = sum(daly_rate_method2, na.rm = TRUE),
      daly_rate_method3 = sum(daly_rate_method3, na.rm = TRUE),
      daly_rate_method1b = sum(daly_rate_method1b, na.rm = TRUE),
      daly_rate_method5 = sum(daly_rate_method5, na.rm = TRUE),
      
      .groups = "drop"
    )
  
  # -----------------------------------------------------------------------------
  # 12. ANNUAL TOTALS WITH RATE-BASED DALYs
  # -----------------------------------------------------------------------------
  
  cat("\n[13] Computing annual totals with rate-based DALYs...\n")
  
  annual_totals <- national_summary %>%
    filter(Level3 != "Delivery") %>%
    group_by(Year) %>%
    summarise(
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
      dalys_unadjusted_crude = round(sum(dalys_unadjusted_crude), 2),
      dalys_method1_crude = round(sum(dalys_method1_crude), 2),
      dalys_method2_crude = round(sum(dalys_method2_crude), 2),
      dalys_method3_crude = round(sum(dalys_method3_crude), 2),
      dalys_method1b_crude = round(sum(dalys_method1b_crude), 2),
      dalys_method5_crude = round(sum(dalys_method5_crude), 2),

      # Rate-based DALYs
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
    ) %>%
    mutate(
      # Add clear labels for rate-based columns
      `DALYs_Unadjusted_per100k` = daly_rate_unadjusted,
      `DALYs_Method1_per100k` = daly_rate_method1,
      `DALYs_Method2_per100k` = daly_rate_method2,
      `DALYs_Method3_per100k` = daly_rate_method3,
      `DALYs_Method1b_per100k` = daly_rate_method1b,
      `DALYs_Method5_per100k` = daly_rate_method5
    )
  
  cat("\n=== Anti_D_Serun Annual Totals ===\n")
  print(annual_totals)
  if (interactive()) View(annual_totals)
  # -----------------------------------------------------------------------------
  # 13. SUMMARY STATISTICS WITH 95% CI AND RATE-BASED DALYs
  # -----------------------------------------------------------------------------
  
  cat("\n[14] Computing summary statistics with 95% CI and rate-based DALYs...\n")
  
  # Get total population (real pregnant-women population base)
  total_population <- Anti_D_Serun_complete %>%
    filter(Level3 != "Delivery") %>%
    distinct(county, Year, `Age years categorical`, population_total) %>%
    summarise(total = sum(population_total, na.rm = TRUE)) %>%
    pull(total)
  
  #' Compute comprehensive summary for a method with rate-based DALYs
  compute_method_summary <- function(data, 
                                     case_col, death_col, 
                                     yld_col, yll_col, 
                                     daly_col, daly_rate_col, 
                                     method_name) {
    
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
    compute_method_summary(Anti_D_Serun_complete |> filter(Level3 != "Delivery"),
                           "cases_unadjusted", "deaths_unadjusted",
                           "yld_unadjusted", "yll_unadjusted", 
                           "dalys_unadjusted", "daly_rate_unadjusted", 
                           "Unadjusted"),
    compute_method_summary(Anti_D_Serun_complete |> filter(Level3 != "Delivery"), 
                           "method1_cases", "deaths_method1",
                           "yld_method1", "yll_method1", 
                           "dalys_method1", "daly_rate_method1", 
                           "Method 1 (Facility)"),
    compute_method_summary(Anti_D_Serun_complete |> filter(Level3 != "Delivery"), 
                           "method2_cases", "deaths_method2",
                           "yld_method2", "yll_method2", 
                           "dalys_method2", "daly_rate_method2", 
                           "Method 2 (Catchment)"),
    compute_method_summary(Anti_D_Serun_complete |> filter(Level3 != "Delivery"), 
                           "method3_cases", "deaths_method3",
                           "yld_method3", "yll_method3", 
                           "dalys_method3", "daly_rate_method3", 
                           "Method 3 (Bed Capacity)"),
    compute_method_summary(Anti_D_Serun_complete |> filter(Level3 != "Delivery"), 
                           "method1b_cases", "deaths_method1b",
                           "yld_method1b", "yll_method1b", 
                           "dalys_method1b", "daly_rate_method1b", 
                           "Method 1b (Level 4-6)"),
    compute_method_summary(Anti_D_Serun_complete |> filter(Level3 != "Delivery"),
                           "method5_cases", "deaths_method5",
                           "yld_method5", "yll_method5",
                           "dalys_method5", "daly_rate_method5",
                           "Method 5 (MOH 718)")
  )

  # -----------------------------------------------------------------------------
  # 13b. SUMMARY BY METHOD AND DALYs FOR EACH ICD_CATEGORY
  # -----------------------------------------------------------------------------

  cat("\n[14b] Computing summary by method and DALYs for each icd_category...\n")

  #' Compute the full method summary table for a single icd_category
  compute_method_summary_by_icd <- function(icd_val) {
    icd_data <- Anti_D_Serun_complete |> filter(Level3 != "Delivery", icd_category == icd_val)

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
                             "daly_rate_method5", "Method 5 (MOH 718)")
    ) |>
      mutate(icd_category = icd_val, .before = Method)
  }

  icd_categories_list <- Anti_D_Serun_complete |>
    filter(Level3 != "Delivery") |>
    distinct(icd_category) |>
    pull(icd_category)

  summary_by_method_icd <- map_dfr(icd_categories_list, compute_method_summary_by_icd)

  cat("   ICD categories summarised:", paste(icd_categories_list, collapse = ", "), "\n")

  # -----------------------------------------------------------------------------
  # 14. AGE-STANDARDIZED RATES
  # -----------------------------------------------------------------------------
  
  cat("\n[15] Computing age-standardized rates...\n")
  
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
    Unadjusted = compute_asr_all_methods(Anti_D_Serun_complete,
                                         "cases_unadjusted", "deaths_unadjusted", 
                                         "population_total"),
    Method1 = compute_asr_all_methods(Anti_D_Serun_complete, 
                                      "method1_cases", "deaths_method1", 
                                      "population_total"),
    Method2 = compute_asr_all_methods(Anti_D_Serun_complete, 
                                      "method2_cases", "deaths_method2", 
                                      "population_total"),
    Method3 = compute_asr_all_methods(Anti_D_Serun_complete, 
                                      "method3_cases", "deaths_method3", 
                                      "population_total"),
    Method1b = compute_asr_all_methods(Anti_D_Serun_complete, 
                                       "method1b_cases", "deaths_method1b", 
                                       "population_total"),
    Method5 = compute_asr_all_methods(Anti_D_Serun_complete, 
                                      "method5_cases", "deaths_method5", 
                                      "population_total")
  )
  
  # Format ASR results
  asr_summary <- tibble(
    Method = names(asr_results),
    `ASR Prevalence` = map_dbl(asr_results, ~ .x$asr_cases),
    `ASR Mortality` = map_dbl(asr_results, ~ .x$asr_deaths)
  )
  
  # -----------------------------------------------------------------------------
  # 15. RATE-BASED DALY SUMMARY
  # -----------------------------------------------------------------------------
  
  cat("\n[16] Creating rate-based DALY summary...\n")
  
  rate_daly_summary <- Anti_D_Serun_complete %>%
    filter(Level3 != "Delivery") %>%
    group_by(Year) %>%
    summarise(
      `DALY Rate (Unadjusted)` = sum(daly_rate_unadjusted, na.rm = TRUE),
      `DALY Rate (Method 1)` = sum(daly_rate_method1, na.rm = TRUE),
      `DALY Rate (Method 2)` = sum(daly_rate_method2, na.rm = TRUE),
      `DALY Rate (Method 3)` = sum(daly_rate_method3, na.rm = TRUE),
      `DALY Rate (Method 1b)` = sum(daly_rate_method1b, na.rm = TRUE),
      `DALY Rate (Method 5)` = sum(daly_rate_method5, na.rm = TRUE),
      .groups = "drop"
    )
  
  # -----------------------------------------------------------------------------
  # 16. EXPORT TO EXCEL
  # -----------------------------------------------------------------------------
  
  cat("\n[17] Exporting results to Excel...\n")
  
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
  
  ## Add the intervention code for each of the rows
  Anti_D_Serun_complete <- Anti_D_Serun_complete %>%
    mutate(`Intervention No` = "INTERV-2026-03-30-0005")
  national_summary <- national_summary %>%
    mutate(`Intervention No` = "INTERV-2026-03-30-0005")
  annual_totals <- annual_totals %>%
    mutate(`Intervention No` = "INTERV-2026-03-30-0005")
  summary_by_method <- summary_by_method %>%
    mutate(`Intervention No` = "INTERV-2026-03-30-0005")
  summary_by_method_icd <- summary_by_method_icd %>%
    mutate(`Intervention No` = "INTERV-2026-03-30-0005")
  asr_summary <- asr_summary
  rate_daly_summary <- rate_daly_summary %>%
    mutate(`Intervention No` = "INTERV-2026-03-30-0005")
  icd_category_summary <- icd_category_summary %>%
    mutate(`Intervention No` = "INTERV-2026-03-30-0005")
  
  ## Rename before saving 
  rename_burden <- function(df) {
    df %>%
      rename_with(~ str_replace(.x, "unadjusted", "observed"), contains("unadjusted")) %>%
      rename_with(~ str_replace_all(.x, c(
        "method1b" = "facility_weighting_level4_6_method",
        "method1"  = "facility_weighting_level2_6_method",
        "method2"  = "probable_catchment_population_method",
        "method3"  = "bed_capacity_weighting_method",
        "method5"  = "MOH718_reporting_rate_method"
      )))
  }
  
  # 16.1 Main results
  write_sheet(wb, "High_Risk_ANC", Anti_D_Serun_complete1 <- rename_burden(Anti_D_Serun_complete))
  write_sheet(wb, "National_Summary", national_summary <- rename_burden(national_summary))
  write_sheet(wb, "Annual_Totals", annual_totals_export <- rename_burden(annual_totals))
  write_sheet(wb, "Summary_by_Method", summary_by_method <- rename(summary_by_method))
  write_sheet(wb, "Summary_by_Method_ICD", summary_by_method_icd <- rename_burden(summary_by_method_icd))
  write_sheet(wb, "ASR_Summary", asr_summary <- rename_burden(asr_summary))
  write_sheet(wb, "Rate_DALY_Summary", rate_daly_summary <- rename_burden(rate_daly_summary))
  
  # 16.2 ICD category-specific results
  write_sheet(wb, "ICD_Category_Summary", icd_category_summary <- rename_burden(icd_category_summary))
  
  # 16.3 County-level summaries
  county_summary <- Anti_D_Serun_complete %>%
    filter(Level3 != "Delivery") %>%
    group_by(county) %>%
    summarise(
      population_with_Ant_D = sum(unique(population_total), na.rm = TRUE),
      Cases = sum(cases_unadjusted, na.rm = TRUE),
      Deaths = sum(deaths_unadjusted, na.rm = TRUE),
      DALYs = round(sum(dalys_unadjusted, na.rm = TRUE), 2),
      `DALY Rate` = round(safe_div(sum(dalys_unadjusted, na.rm = TRUE), 
                                   sum(population_total, na.rm = TRUE)) * 1e5, 2),
      .groups = "drop"
    ) %>%
    arrange(desc(DALYs)) %>%
    mutate(
      `Intervention No` = "INTERV-2026-03-30-0005"
    ) %>%
    left_join(pop %>%
                group_by(county) %>%
                summarise(`expected pregnant women` = sum(population)) %>%
                ungroup(),
              by = c("county"))
  
  write_sheet(wb, "County_Summary", county_summary <- rename_burden(county_summary))
  
  # 16.4 Method comparison with rates
  method_comparison <- Anti_D_Serun_complete %>%
    group_by(Year) %>%
    summarise(
      cases_unadjusted = sum(cases_unadjusted),
      cases_method1 = sum(method1_cases),
      cases_method1b = sum(method1b_cases),
      cases_method2 = sum(method2_cases),
      cases_method3 = sum(method3_cases),
      cases_method5 = sum(method5_cases),

      deaths_unadjusted = sum(deaths_unadjusted),
      deaths_method1 = sum(deaths_method1),
      deaths_method2 = sum(deaths_method2),
      deaths_method3 = sum(deaths_method3),
      deaths_method1b = sum(deaths_method1b),
      deaths_method5 = sum(deaths_method5),
      
      `DALYs_Unadjusted` = round(sum(dalys_unadjusted, na.rm = TRUE), 0),
      `DALYs_Method1` = round(sum(dalys_method1, na.rm = TRUE), 0),
      `DALYs_Method2` = round(sum(dalys_method2, na.rm = TRUE), 0),
      `DALYs_Method3` = round(sum(dalys_method3, na.rm = TRUE), 0),
      `DALYs_Method1b` = round(sum(dalys_method1b, na.rm = TRUE), 0),
      `DALYs_Method5` = round(sum(dalys_method5, na.rm = TRUE), 0),
      `DALY_Rate_Unadjusted` = round(sum(daly_rate_unadjusted, na.rm = TRUE), 2),
      `DALY_Rate_Method1` = round(sum(daly_rate_method1, na.rm = TRUE), 2),
      `DALY_Rate_Method2` = round(sum(daly_rate_method2, na.rm = TRUE), 2),
      `DALY_Rate_Method3` = round(sum(daly_rate_method3, na.rm = TRUE), 2),
      `DALY_Rate_Method1b` = round(sum(daly_rate_method1b, na.rm = TRUE), 2),
      `DALY_Rate_Method5` = round(sum(daly_rate_method5, na.rm = TRUE), 2),
      .groups = "drop"
    ) %>%
    mutate(
      `Intervention No` = "INTERV-2026-03-30-0005"
    ) %>%
    left_join(pop %>%
                group_by(Year) %>%
                summarise(`expected pregnant women` = sum(population)) %>%
                ungroup(),
              by = c("Year"))
  
  method_comparison1 <- Anti_D_Serun_complete %>%
    filter(Level3 != "Delivery") %>%
    group_by(Year) %>%
    summarise(
      cases_unadjusted = sum(cases_unadjusted),
      cases_method1 = sum(method1_cases),
      cases_method1b = sum(method1b_cases),
      cases_method2 = sum(method2_cases),
      cases_method3 = sum(method3_cases),
      cases_method5 = sum(method5_cases),

      deaths_unadjusted = sum(deaths_unadjusted),
      deaths_method1 = sum(deaths_method1),
      deaths_method2 = sum(deaths_method2),
      deaths_method3 = sum(deaths_method3),
      deaths_method1b = sum(deaths_method1b),
      deaths_method5 = sum(deaths_method5),
      
      `DALYs_Unadjusted` = round(sum(dalys_unadjusted, na.rm = TRUE), 0),
      `DALYs_Method1` = round(sum(dalys_method1, na.rm = TRUE), 0),
      `DALYs_Method2` = round(sum(dalys_method2, na.rm = TRUE), 0),
      `DALYs_Method3` = round(sum(dalys_method3, na.rm = TRUE), 0),
      `DALYs_Method1b` = round(sum(dalys_method1b, na.rm = TRUE), 0),
      `DALYs_Method5` = round(sum(dalys_method5, na.rm = TRUE), 0),
      `DALY_Rate_Unadjusted` = round(sum(daly_rate_unadjusted, na.rm = TRUE), 2),
      `DALY_Rate_Method1` = round(sum(daly_rate_method1, na.rm = TRUE), 2),
      `DALY_Rate_Method2` = round(sum(daly_rate_method2, na.rm = TRUE), 2),
      `DALY_Rate_Method3` = round(sum(daly_rate_method3, na.rm = TRUE), 2),
      `DALY_Rate_Method1b` = round(sum(daly_rate_method1b, na.rm = TRUE), 2),
      `DALY_Rate_Method5` = round(sum(daly_rate_method5, na.rm = TRUE), 2),
      .groups = "drop"
    )
  
  method_comparison3 <- method_comparison %>%
    left_join(method_comparison1 %>%
                rename_with(~ paste0("Ant-D_", .x), -Year),
              by = "Year")
  
  write_sheet(wb, "Method_Comparison", method_comparison3 <- rename_burden(method_comparison))
  
  # 16.5 Metadata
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
      "ICD Categories Included",
      "YLD Formula (Crude)",
      "YLL Formula (Crude)",
      "DALYs Formula (Crude)",
      "YLD Formula (Rate-based)",
      "YLL Formula (Rate-based)",
      "DALYs Formula (Rate-based)",
      "CI Method",
      "PAF Method",
      "Standardization",
      "Date Generated",
      "R Version",
      "Platform"
    ),
    Value = c(
      paste0(DISEASE_CONFIG$label, " — ", product_grp, " component"),
      paste(sort(unique(Anti_D_Serun_raw$icd_category)), collapse = "; "),
      as.character(round(DISEASE_CONFIG$dw, 4)),
      DISEASE_CONFIG$dw_source,
      as.character(DISEASE_CONFIG$rr),
      DISEASE_CONFIG$rr_source,
      paste(DISEASE_CONFIG$year_start, "-", DISEASE_CONFIG$year_end),
      "DHIS2 M&M Tracker (No KHIS Aggregate)",
      paste(DISEASE_CONFIG$methods, collapse = ", "),
      paste(sort(unique(Anti_D_Serun_raw$icd_category)), collapse = ", "),
      paste0("Cases × Disability Weight (", round(DISEASE_CONFIG$dw, 4), ")"),
      "Deaths × Life Expectancy (KNBS)",
      "YLL + YLD (Crude counts)",
      paste0("Prevalence (per 100,000) × Disability Weight (", round(DISEASE_CONFIG$dw, 4), ")"),
      "Death Rate (per 100,000) × Life Expectancy",
      "YLL Rate + YLD Rate (per 100,000)",
      "Exact Mid-P Poisson (95% CI)",
      "Levin's Formula: P(RR-1)/[P(RR-1)+1]",
      "Direct Age-Standardization (population reference)",
      format(Sys.Date(), "%d %B %Y"),
      as.character(getRversion()),
      ifelse(.Platform$OS.type == "windows", "Windows", "Unix/Linux")
    )
  )
  
  write_sheet(wb, "Metadata", metadata)
  
  # 16.6 Save workbook
  saveWorkbook(wb, file = OUTPUT_FILE, overwrite = TRUE)
  cat("\n✅ Excel file saved:\n  ", normalizePath(OUTPUT_FILE))
  
  # -----------------------------------------------------------------------------
  # 17. CONSOLE OUTPUT SUMMARY
  # -----------------------------------------------------------------------------
  
  cat("\n", rep("=", 100), "\n", sep = "")
  cat("High-Risk Antenatal Mothers - Level 6 Facilities Package - BURDEN OF DISEASE - FINAL SUMMARY [", product_grp, "]\n")
  cat(rep("=", 100), "\n\n", sep = "")
  
  # Key findings
  cat("📊 KEY FINDINGS:\n")
  cat("  Product Group:", product_grp, "\n")
  cat("  ICD-11 categories:", paste(sort(unique(Anti_D_Serun_raw$icd_category)), collapse = "; "), "\n")
  cat("  Disability Weight:", round(DISEASE_CONFIG$dw, 4), "\n")
  cat("  Total Records:", nrow(Anti_D_Serun_raw), "\n")
  cat("  Total Population:", fmt_n(total_population), "\n")
  cat("  Time Period:", DISEASE_CONFIG$year_start, "-", DISEASE_CONFIG$year_end, "\n\n")
  
  # ICD category distribution
  cat("📊 ICD-11 CATEGORY DISTRIBUTION:\n")
  icd_category_summary %>%
    group_by(icd_category) %>%
    summarise(Total = sum(Records), .groups = "drop") %>%
    mutate(Percentage = round(Total / sum(Total) * 100, 1)) %>%
    arrange(desc(Total)) %>%
    print()
  
  # Annual averages
  annual_avg <- annual_totals %>%
    summarise(
      avg_cases = mean(cases_unadjusted, na.rm = TRUE),
      avg_deaths = mean(deaths_unadjusted, na.rm = TRUE),
      avg_dalys = mean(dalys_unadjusted, na.rm = TRUE),
      avg_daly_rate = mean(daly_rate_unadjusted, na.rm = TRUE)
    )
  
  cat("\n📈 ANNUAL AVERAGES (", DISEASE_CONFIG$year_start, "-", DISEASE_CONFIG$year_end, "):\n", sep = "")
  cat("  Avg Cases/Year:", fmt_n(round(annual_avg$avg_cases)), "\n")
  cat("  Avg Deaths/Year:", fmt_n(round(annual_avg$avg_deaths)), "\n")
  cat("  Avg DALYs/Year:", fmt_n(round(annual_avg$avg_dalys)), "\n")
  cat("  Avg DALY Rate (per 100k):", fmt_r(round(annual_avg$avg_daly_rate, 2)), "\n\n")
  
  # Method comparison - Latest Year
  latest_year <- max(annual_totals$Year)
  cat("📊 METHOD COMPARISON (", latest_year, "):\n", sep = "")
  method_comparison %>%
    filter(Year == latest_year) %>%
    dplyr::select(Year, starts_with("DALY_Rate_")) %>%
    pivot_longer(cols = starts_with("DALY_Rate_"), 
                 names_to = "Method", 
                 values_to = "DALY_Rate") %>%
    mutate(Method = str_replace(Method, "DALY_Rate_", "")) %>%
    arrange(desc(DALY_Rate)) %>%
    mutate(Rank = row_number()) %>%
    print()
  
  cat("\n📁 OUTPUT FILES:\n")
  cat("  ", normalizePath(OUTPUT_FILE), "\n\n")
  cat("  Excel Sheets:\n")
  cat("    ✓ High_Risk_ANC - Full dataset with rates\n")
  cat("    ✓ National_Summary - National stratified results\n")
  cat("    ✓ Annual_Totals - Yearly summary with rates\n")
  cat("    ✓ Summary_by_Method - Methods comparison with CI and rates\n")
  cat("    ✓ Summary_by_Method_ICD - Methods comparison with CI and rates, by icd_category\n")
  cat("    ✓ ASR_Summary - Age-standardized rates\n")
  cat("    ✓ Rate_DALY_Summary - Rate-based DALY summary\n")
  cat("    ✓ ICD_Category_Summary - ICD-11 category breakdown\n")
  cat("    ✓ County_Summary - County-level results\n")
  cat("    ✓ Method_Comparison - Yearly method comparison with rates\n")
  cat("    ✓ Metadata - Analysis documentation\n")
  
  cat("\n", rep("=", 100), "\n", sep = "")
  cat("✅ ANALYSIS COMPLETE [", product_grp, "] - ", format(Sys.time(), "%Y-%m-%d %H:%M:%S"), "\n")
  cat(rep("=", 100), "\n", sep = "")
  
  # Store the complete dataframe for later use (proportions)
  complete_dfs[[product_grp]] <- Anti_D_Serun_complete
  
} # end PRODUCT_GROUPS loop

# -----------------------------------------------------------------------------
# 18. PROPORTIONS BY SUB‑CATEGORY (Anti‑D Serum, Oral/Injectable Blood Thinners)
# -----------------------------------------------------------------------------

cat("\n", rep("=", 100), "\n", sep = "")
cat("PROPORTIONS ANALYSIS FOR SUB-CATEGORIES\n")
cat(rep("=", 100), "\n\n", sep = "")

# Compute proportions from the raw data (case counts)
proportions_raw <- Anti_D_Serun_raw_all %>%
  filter(!is.na(sub_category), sub_category != "Other / Unclassified") %>%
  group_by(sub_category) %>%
  summarise(
    Records = n(),
    .groups = "drop"
  ) %>%
  mutate(
    Percentage_Records = round(Records / sum(Records) * 100, 1)
  ) %>%
  arrange(desc(Percentage_Records))

# Optionally, also compute proportions of estimated cases (using unadjusted method)
# For that we need to aggregate the complete data by sub_category. However, the complete
# dataframes are per product group. We can combine them and then assign sub_category.
# We'll combine the complete_dfs and join with the raw data to get sub_category.

# Combine both product groups' complete data
combined_complete <- bind_rows(complete_dfs)

# Add sub_category by joining with the raw data (distinct per record)
# We can use the raw data with sub_category and then aggregate by strata.
# But the complete data is already aggregated; we can re-aggregate at sub_category level
# by summing over the strata. We'll need to assign sub_category to each stratum.
# Simplest: use the raw data to create a lookup table of strata -> sub_category,
# then join to combined_complete.

strata_subcat <- Anti_D_Serun_raw_all %>%
  filter(!is.na(sub_category)) %>%
  distinct(county, Year, gender, `Age years categorical`,
           Level3, Level6_a, sub_category)

combined_complete_sub <- combined_complete %>%
  left_join(strata_subcat,
            by = c("county", "Year", "gender", "Age years categorical",
                   "Level3", "Level6_a")) %>%
  filter(!is.na(sub_category))

# Now we can compute proportions by sub_category for cases, deaths, DALYs (unadjusted)
proportions_estimated <- combined_complete_sub %>%
  group_by(sub_category) %>%
  summarise(
    Cases = sum(cases_unadjusted, na.rm = TRUE),
    Deaths = sum(deaths_unadjusted, na.rm = TRUE),
    DALYs = sum(dalys_unadjusted, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(
    Case_Pct = round(Cases / sum(Cases) * 100, 1),
    Death_Pct = round(Deaths / sum(Deaths) * 100, 1),
    DALY_Pct = round(DALYs / sum(DALYs) * 100, 1)
  )

# Anti-D post-delivery: not distinguished in the M&M tracker data (all Anti-D
# codes are treated as pre-delivery per user direction) -- included as an
# explicit zero row so the reported levels match the intervention hierarchy.
post_delivery_row <- tibble(
  sub_category = "Anti-D post-delivery",
  Records = 0L,
  Percentage_Records = 0
)

# Combine raw and estimated proportions
proportions_final <- proportions_raw %>%
  bind_rows(post_delivery_row) %>%
  left_join(proportions_estimated, by = "sub_category") %>%
  mutate(
    across(c(Cases, Deaths, DALYs, Case_Pct, Death_Pct, DALY_Pct), ~ replace_na(.x, 0)),
    `Cases (Unadjusted)` = fmt_n(Cases),
    `Deaths (Unadjusted)` = fmt_n(Deaths),
    `DALYs (Unadjusted)` = fmt_n(round(DALYs, 0)),
    `% of Cases` = paste0(Case_Pct, "%"),
    `% of Deaths` = paste0(Death_Pct, "%"),
    `% of DALYs` = paste0(DALY_Pct, "%")
  ) %>%
  dplyr::select(sub_category, Records, Percentage_Records,
                `Cases (Unadjusted)`, `% of Cases`,
                `Deaths (Unadjusted)`, `% of Deaths`,
                `DALYs (Unadjusted)`, `% of DALYs`)

cat("\nProportions by sub‑category (raw records):\n")
print(proportions_raw)

cat("\nProportions by sub‑category (estimated burden):\n")
print(proportions_estimated)

# -----------------------------------------------------------------------------
# 19. EXPORT PROPORTIONS TO EXCEL
# -----------------------------------------------------------------------------

cat("\n[19] Saving proportions to Excel...\n")

prop_wb <- createWorkbook()

# Write proportions sheet
write_sheet(prop_wb, "Proportions", proportions_final)

# Add metadata
metadata_prop <- tibble(
  Parameter = c(
    "Intervention",
    "Classification Basis",
    "Assumptions",
    "Data Sources",
    "Methods",
    "Date Generated"
  ),
  Value = c(
    "INTERV-2026-03-30-0005 Anti-D Serum and Blood Thinner for Expectant Women",
    "ICD-11 codes mapped to sub‑categories",
    "JA61 (incl. JA61.2/.3/.5/.Z) & JB41.1 → Oral; JB42.2 → Injectable; JA86.0/KA84/NE80.2 → Anti‑D Serum",
    "DHIS2 M&M Tracker (2022-2025), KNBS population estimates",
    paste(DISEASE_CONFIG$methods, collapse = ", "),
    format(Sys.Date(), "%d %B %Y")
  )
)
write_sheet(prop_wb, "Metadata", metadata_prop)

# Save
prop_file <- file.path(OUTPUT_CONFIG$dir,
                       paste0("Proportions_AntiD_BloodThinners_", OUTPUT_CONFIG$date_stamp, ".xlsx"))
saveWorkbook(prop_wb, file = prop_file, overwrite = TRUE)
cat("\n✅ Proportions file saved:\n  ", normalizePath(prop_file))

# -----------------------------------------------------------------------------
# 20. OPTIONAL: INTERACTIVE VIEW
# -----------------------------------------------------------------------------

if (interactive()) {
  cat("\n🔍 Interactive view available:\n")
  View(Anti_D_Serun_raw_all)
  View(combined_complete)
  View(proportions_final)
}

cat("\n", rep("=", 100), "\n", sep = "")
cat("✅ ALL ANALYSES COMPLETE - ", format(Sys.time(), "%Y-%m-%d %H:%M:%S"), "\n")
cat(rep("=", 100), "\n", sep = "")

# =============================================================================
# END OF ANALYSIS - Anti_D_Serun BURDEN OF DISEASE WITH PROPORTIONS
# =============================================================================