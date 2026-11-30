## Disorders of refraction eye conditions - Age Limit Review
## Intervention: Review of Optical Tariff and Access Rules (Age Limit)

# =============================================================================
# INTERV-SHA-2026-04-0001 BURDEN OF DISEASE ANALYSIS - Optical Health Services
#   Review of Age Limit (currently <= 18 years) - PHC Fund
# =============================================================================
# CONTEXT (from benefit package review sheet):
#   - Current design limits optical coverage to persons aged <= 18 years,
#     excluding the majority of the adult population.
#   - Visual impairment burden associated with NCDs (diabetes, hypertension)
#     predominantly affects adults and the elderly.
#   - Persons with albinism and those with chronic visual conditions represent
#     high-need, vulnerable groups currently excluded.
#   - Expanding to adults aligns with UHC principles and responds to the
#     growing NCD-related visual impairment burden.
#   - Review status: "Costing study required."
# DISEASE: Disorders of Refraction (same clinical scope as INTERV-NRFH-2026-04-0001)
# ICD-11: 9d00.0 (Myopia), 9d00.1 (Hypermetropia), 9d00.2 (Astigmatism), 9d00.3 (Presbyopia),
#         9d00.4-9d00.z (Anisometropia, Aniseikonia, Transient refractive change,
#         Other specified / unspecified disorders of refraction - grouped as "Other")
# DISABILITY WEIGHT: 0.011 (GBD 2019)
# RR FOR MORTALITY: 1.0 (GBD 2019)
# DATA SOURCE: DHIS2 M&M Tracker + KHIS Aggregate (MOH 735 Presbyopia / Refractive
#              Errors, MOH 717 Eye Clinic Attendance)
# METHODS: M0 (KHIS Aggregate), M1 (Facility), M2 (Catchment), M3 (Bed Capacity),
#          M1b (Level 4-6), M5 (MOH 718) - plus Unadjusted baseline
# =============================================================================
#
# *** WHAT THIS SCRIPT ADDS relative to INTERV-NRFH-2026-04-0001 ***
# This intervention does not introduce a new disease or ICD-11 scope - it asks
# a single policy question about the SAME disorders-of-refraction burden
# already estimated for INTERV-NRFH-2026-04-0001: what share of that burden
# sits inside the current age-eligible population (<=18) versus the adult
# population the proposal would newly bring into scope? The full M0-M5
# case-estimation pipeline is therefore re-run unchanged (identical inputs,
# identical methods - see notes 1-2 below, carried over from the parent
# script), and a new `age_band` split is layered on top of every summary
# table to directly feed the "Costing study required" ask on this row.
#
# *** AGE-BAND BOUNDARY NOTE ***
# The tracker and population references only carry standard 5-year age bands
# (...,"10-14","15-19","20-24",...), so an exact <=18 cut does not exist in
# the data - the "15-19" band straddles it. `age_band` therefore uses the
# nearest standard-band approximation: "Current Scope (0-19)" for bands
# 0-1..15-19 (approximates the existing <=18 eligibility rule) and "Proposed
# Expansion (Adults 20+)" for bands 20-24 and above. This slightly overstates
# the current-scope population by including ages 19 within it; the costing
# study should treat "Adults 20+" as a conservative floor on the
# newly-eligible population and "Current Scope (0-19)" as a conservative
# ceiling on the already-covered population.
#
# *** FIXES CARRIED OVER FROM INTERV-NRFH-2026-04-0001 ***
# 1. Method 0 (KHIS Aggregate) distributes each county-Year condition total
#    using the tracker's NATIONAL demographic shape per condition (section
#    6c), not a county-Year-specific one - the tracker only has a handful of
#    records nationally for this disease, far too sparse to support a
#    county-Year-specific split without silently dropping most of the KHIS
#    total in cells the tracker never happened to record.
# 2. Because Method 0's row-space (from #1) does not touch every (county,
#    Year, gender, age) cell, morbidity/mortality/DALY tables are built by
#    right-anchoring case-estimate NUMERATORS onto a complete population
#    GRID (`population_grid` / `population_grid_by_condition`, section 4) -
#    every demographic cell that exists in Kenya for the study years, not
#    just the cells some method happened to produce a row for. This keeps
#    population denominators correct and stable regardless of which method's
#    row-space is patchy. Population is therefore never summed off
#    combined_data/SHA_AgeLimit_complete directly - always off population1
#    (section 4) or the grid built from it.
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

# Label used for the residual ICD-11 bucket (9d00.4 Anisometropia, 9d00.5
# Aniseikonia, 9d00.6 Transient refractive change, 9d00.y Other specified,
# 9d00.z Unspecified) - defined once so the tracker categorisation, the KHIS
# condition map, and DISEASE_CONFIG all reference the identical string.
OTHER_REFRACTION_LABEL <- "9d00.4-9d00.z - Other disorders of refraction"

DISEASE_CONFIG <- list(
  code_pattern = "9d00.0|9d00.1|9d00.2|9d00.3|9d00.4|9d00.5|9d00.6|9d00.y|9d00.z",
  label = "Optical Health Services - Age Limit Review (Disorders of Refraction)",
  icd11 = "9d00.0; 9d00.1; 9d00.2; 9d00.3; 9d00.4; 9d00.5; 9d00.6; 9d00.y; 9d00.z",
  dw = 0.011,
  rr = 1.0,
  year_start = 2022,
  year_end = 2025,
  dw_source = "GBD 2019",
  rr_source = "GBD 2019",
  methods = c("Unadjusted", "M0_KHIS_Aggregate", "M1_Facility", "M2_Catchment",
              "M3_BedCapacity", "M1b_Level4-6", "M5_MOH718"),
  icd_categories = c("9d00.0 -Myopia", "9d00.1 -Hypermetropia",
                      "9d00.2 - Astigmatism", "9d00.3- Presbyopia",
                      OTHER_REFRACTION_LABEL),
  # Share each disorder-of-refraction condition contributes to the whole
  # group, used to back-calculate KHIS Aggregate condition totals from the
  # Presbyopia (MOH 735) county-Year total - see section 6. Sums to 1.
  khis_condition_share = c(
    presbyopia    = 0.386,
    myopia        = 0.318,
    hypermetropia = 0.114,
    astigmatism   = 0.068,
    other         = 0.114
  )
)

# Age bands (5-year) that fall within the current <=18 eligibility rule.
# "15-19" is kept on the "current scope" side of the split - see the
# AGE-BAND BOUNDARY NOTE above for why an exact <=18 cut is not possible.
CURRENT_SCOPE_AGE_BANDS <- c("0 - 1", "1-4", "5-9", "10-14", "15-19")

AGE_BAND_LEVELS <- c("Current Scope (0-19)", "Proposed Expansion (Adults 20+)")

# Output configuration
OUTPUT_CONFIG <- list(
  dir = "Outputs",
  prefix = "SHA_2026_04_0001_Optical_AgeLimit_Burden_of_Disease",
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

#' Map a standard 5-year "Age years categorical" band onto the current-scope /
#' proposed-expansion age_band used throughout this script.
classify_age_band <- function(age_col) {
  ifelse(age_col %in% CURRENT_SCOPE_AGE_BANDS, AGE_BAND_LEVELS[1], AGE_BAND_LEVELS[2])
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
                 "M&MCCoD  Reporting Mode", "icd_category")

POP_KEYS <- c(
  "county",
  "Year" = "year_le",
  "Age years categorical" = "age_group",
  "gender" = "sex"
)

# Authoritative population reference, independent of which (county, Year,
# gender, age) cells any given case-estimation method happens to produce a
# row for - see FIXES note #2 above.
POPULATION_BY_YEAR <- population1 %>%
  filter(year_le >= DISEASE_CONFIG$year_start, year_le <= DISEASE_CONFIG$year_end) %>%
  group_by(Year = year_le) %>%
  summarise(population = sum(pop, na.rm = TRUE), .groups = "drop")

TOTAL_STUDY_POPULATION <- sum(POPULATION_BY_YEAR$population, na.rm = TRUE)

POPULATION_BY_COUNTY <- population1 %>%
  filter(year_le >= DISEASE_CONFIG$year_start, year_le <= DISEASE_CONFIG$year_end) %>%
  group_by(county) %>%
  summarise(population = sum(pop, na.rm = TRUE), .groups = "drop")

# Complete demographic grid - every (county, Year, gender, age) combination
# that exists in Kenya for the study years, independent of whether any
# case-estimation method produced a row there. `age_band` is added here so it
# flows through morbidity_data/mortality_data/*_complete/*_by_condition via
# the left_join right-anchor, without touching the case-estimation methods.
population_grid <- population1 %>%
  filter(year_le >= DISEASE_CONFIG$year_start, year_le <= DISEASE_CONFIG$year_end) %>%
  transmute(county, Year = year_le, `Age years categorical` = age_group,
            gender = sex, population_total = pop) %>%
  mutate(age_band = factor(classify_age_band(`Age years categorical`), levels = AGE_BAND_LEVELS))

population_grid_by_condition <- population_grid %>%
  tidyr::crossing(icd_category = DISEASE_CONFIG$icd_categories)

# Current-scope vs proposed-expansion POPULATION split (Costing Study input #1)
POPULATION_BY_AGE_BAND <- population_grid %>%
  group_by(Year, age_band) %>%
  summarise(population = sum(population_total, na.rm = TRUE), .groups = "drop")

# -----------------------------------------------------------------------------
# 5. DATA PREPARATION - OPTICAL / DISORDERS OF REFRACTION RECORDS
# -----------------------------------------------------------------------------

cat("\n", rep("=", 100), "\n", sep = "")
cat("INTERV-SHA-2026-04-0001 - Optical Tariff and Access Rules (Age Limit) - BURDEN OF DISEASE ANALYSIS\n")
cat(rep("=", 100), "\n\n", sep = "")

cat("[1] Extracting disorders-of-refraction records from DHIS2...\n")

# Extract disorders-of-refraction records (same clinical scope as
# INTERV-NRFH-2026-04-0001)
SHA_AgeLimit_raw <- dfs_df %>%
  filter(grepl("9d00", Final_Code, ignore.case = TRUE)) %>%
  mutate(
    `Organisation unit code` = as.character(`Organisation unit code`),
    # Categorize by ICD code. 9d00.0-.3 map to their own named condition;
    # everything else under 9d00 (Anisometropia, Aniseikonia, Transient
    # refractive change, Other specified, Unspecified) is grouped into the
    # residual "Other" bucket, which is also what KHIS's back-calculated
    # "other_refractive_disorders" total (section 6) represents.
    icd_category = case_when(
      grepl("9d00.0", Final_Code, ignore.case = TRUE) ~ "9d00.0 -Myopia",
      grepl("9d00.1", Final_Code, ignore.case = TRUE) ~ "9d00.1 -Hypermetropia",
      grepl("9d00.2", Final_Code, ignore.case = TRUE) ~ "9d00.2 - Astigmatism",
      grepl("9d00.3", Final_Code, ignore.case = TRUE) ~ "9d00.3- Presbyopia",
      TRUE ~ OTHER_REFRACTION_LABEL
    ),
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
  ) %>%
  filter(
    Year >= DISEASE_CONFIG$year_start,
    Year <= DISEASE_CONFIG$year_end
  ) %>%
  mutate(
    dw = case_when(str_detect(Final_Code, '9d00.00') ~ 0.011,
                   str_detect(Final_Code, '9d00.1') ~ 0.011,
                   str_detect(Final_Code, '9d00.2') ~ 0.011,
                   str_detect(Final_Code, '9d00.3') ~ 0.011,
                   TRUE ~ NA_real_),
    age_band = factor(classify_age_band(`Age years categorical`), levels = AGE_BAND_LEVELS)
  )

# `dw` is a per-record constant that does not survive the
# aggregate_cases()/combined_data summarise() steps further down (it is not a
# group_by key and is not re-aggregated), so it is extracted once here and
# referenced as a constant everywhere morbidity_data needs a disability weight.
OPTICAL_DW <- SHA_AgeLimit_raw$dw[!is.na(SHA_AgeLimit_raw$dw)][1]
if (is.na(OPTICAL_DW)) OPTICAL_DW <- DISEASE_CONFIG$dw

cat("   Records found:", nrow(SHA_AgeLimit_raw), "\n")

# Display ICD code distribution
cat("\n[2] ICD-11 code distribution:\n")
SHA_AgeLimit_raw %>%
  group_by(icd_category) %>%
  summarise(Count = n(), .groups = "drop") %>%
  arrange(desc(Count)) %>%
  print()

# Display age-band distribution (the core policy split for this review)
cat("\n[3] Age-band distribution (Current Scope <=19 vs Proposed Expansion Adults 20+):\n")
SHA_AgeLimit_raw %>%
  group_by(age_band) %>%
  summarise(Count = n(), .groups = "drop") %>%
  mutate(Percentage = round(Count / sum(Count) * 100, 1)) %>%
  print()

# Display age distribution
cat("\n[4] Age distribution:\n")
SHA_AgeLimit_raw %>%
  group_by(`Age years categorical`) %>%
  summarise(Count = n(), .groups = "drop") %>%
  print()

# Display gender distribution
cat("\n[5] Gender distribution:\n")
SHA_AgeLimit_raw %>%
  group_by(gender) %>%
  summarise(Count = n(), .groups = "drop") %>%
  print()

# Display reporting mode distribution
cat("\n[6] Reporting mode distribution:\n")
SHA_AgeLimit_raw %>%
  group_by(`M&MCCoD  Reporting Mode`) %>%
  summarise(Count = n(), .groups = "drop") %>%
  print()

# -----------------------------------------------------------------------------
# 6. KHIS AGGREGATE DATA TRIANGULATION (Method 0)
# -----------------------------------------------------------------------------
# KHIS aggregate reporting for disorders of refraction (MOH 735) only
# reliably captures Presbyopia as its own line item at county-Year level.
# The other four conditions are back-calculated from the Presbyopia total
# using DISEASE_CONFIG$khis_condition_share. Each county-Year condition total
# is then distributed across the tracker's gender / age / reporting-mode
# strata in proportion to the tracker's own within-condition case share
# (national shape, see 6c) - this is unchanged from INTERV-NRFH-2026-04-0001,
# since the age_band split is layered on afterwards from `Age years
# categorical`, not re-derived here.
# -----------------------------------------------------------------------------

cat("\n[7] Loading KHIS aggregate data for triangulation...\n")

khis_aggregate_raw <- fread("disorders of refraction.csv") %>%
  mutate(county = fix_county_names(gsub(" County", "", county))) %>%
  filter(Year >= DISEASE_CONFIG$year_start, Year <= DISEASE_CONFIG$year_end)

# 6a. County-Year KHIS totals per condition, back-calculated from Presbyopia
share <- DISEASE_CONFIG$khis_condition_share

khis_agg_wide <- khis_aggregate_raw %>%
  dplyr::select(Year, county, total_presbyopia, adjusted_eye_clinic_attendance) %>%
  mutate(
    total_myopia                     = round(total_presbyopia * share["myopia"]        / share["presbyopia"], 0),
    total_hypermetropia              = round(total_presbyopia * share["hypermetropia"] / share["presbyopia"], 0),
    total_astigmatism                = round(total_presbyopia * share["astigmatism"]   / share["presbyopia"], 0),
    total_other_refractive_disorders = round(total_presbyopia * share["other"]         / share["presbyopia"], 0),
    total_refractive_errors          = total_myopia + total_hypermetropia +
                                        total_astigmatism + total_other_refractive_disorders,
    total_disorders_of_refraction    = total_presbyopia + total_refractive_errors,
    proportion_eyeclinic             = safe_div(total_disorders_of_refraction, adjusted_eye_clinic_attendance)
  ) %>%
  group_by(county) %>%
  mutate(county_mean_prop = mean(proportion_eyeclinic, na.rm = TRUE)) %>%
  ungroup() %>%
  mutate(
    khis_capture_rate = round(if_else(proportion_eyeclinic > 1, county_mean_prop, proportion_eyeclinic), 3)
  ) %>%
  dplyr::select(-county_mean_prop)

cat("   KHIS county-Years loaded:", nrow(khis_agg_wide), "\n")

# 6b. Map each KHIS condition column onto the tracker's icd_category label
condition_icd_map <- tribble(
  ~condition,      ~icd_category,
  "presbyopia",    "9d00.3- Presbyopia",
  "myopia",        "9d00.0 -Myopia",
  "hypermetropia", "9d00.1 -Hypermetropia",
  "astigmatism",   "9d00.2 - Astigmatism",
  "other",         OTHER_REFRACTION_LABEL
)

khis_agg_long <- khis_agg_wide %>%
  dplyr::select(county, Year, total_presbyopia, total_myopia, total_hypermetropia,
                total_astigmatism, total_other_refractive_disorders) %>%
  pivot_longer(
    cols = starts_with("total_"),
    names_to = "condition",
    values_to = "KHIS_condition_cases"
  ) %>%
  mutate(
    condition = str_remove(condition, "^total_"),
    condition = case_when(
      condition == "other_refractive_disorders" ~ "other",
      TRUE ~ condition
    )
  ) %>%
  left_join(condition_icd_map, by = "condition")

# 6c. Tracker's NATIONAL demographic shape per condition (gender x age x
# reporting mode), pooled across all counties/Years - see FIXES note #1.
national_condition_shape <- SHA_AgeLimit_raw %>%
  count(gender, `Age years categorical`, `M&MCCoD  Reporting Mode`,
        icd_category, name = "national_tracker_n") %>%
  group_by(icd_category) %>%
  mutate(
    condition_national_tracker_total = sum(national_tracker_n),
    proportion                       = safe_div(national_tracker_n, condition_national_tracker_total)
  ) %>%
  ungroup()

# 6d. Distribute each county-Year condition total using that condition's
# national shape.
mtd0_est <- khis_agg_long %>%
  dplyr::select(county, Year, icd_category, KHIS_condition_cases) %>%
  inner_join(national_condition_shape, by = "icd_category", relationship = "many-to-many") %>%
  mutate(estimated_cases = round(KHIS_condition_cases * proportion, 0))

cat("   Method 0 (KHIS Aggregate) triangulation complete\n")
cat("   Method 0 national total (should reconcile to sum of KHIS condition totals):",
    sum(mtd0_est$estimated_cases, na.rm = TRUE), "\n")

# 6e. KHIS reporting-completeness diagnostic (Tracker vs KHIS, by condition/Year)
tracker_county_year_condition <- SHA_AgeLimit_raw %>%
  count(Year, county, icd_category, name = "Tracker_Total")

khis_reporting_diagnostic <- khis_agg_long %>%
  left_join(tracker_county_year_condition, by = c("Year", "county", "icd_category")) %>%
  mutate(Tracker_Total = coalesce(Tracker_Total, 0L)) %>%
  group_by(Year, icd_category) %>%
  summarise(
    KHIS_Total    = sum(KHIS_condition_cases, na.rm = TRUE),
    Tracker_Total = sum(Tracker_Total, na.rm = TRUE),
    Ratio         = round(safe_div(KHIS_Total, Tracker_Total), 2),
    .groups = "drop"
  )

cat("\n[7b] KHIS reporting-completeness diagnostic (by condition):\n")
print(khis_reporting_diagnostic)

# -----------------------------------------------------------------------------
# 7. CASE ESTIMATION METHODS
# -----------------------------------------------------------------------------

cat("\n[8] Computing case estimates using all methods...\n")

aggregate_cases <- function(df) {
  df %>%
    group_by(county, Year, gender, keph_level_name,
             `Age years categorical`, `M&MCCoD  Reporting Mode`, icd_category) %>%
    summarise(cases = n(), .groups = "drop") %>%
    mutate(
      `M&MCCoD  Reporting Mode` = case_when(
        `M&MCCoD  Reporting Mode` %in% c("Mortality", "Bid", "Unknown") ~ "Mortality",
        TRUE ~ `M&MCCoD  Reporting Mode`
      )
    )
}

# 7a. Method 1 - Facility weighting
mtd1 <- SHA_AgeLimit_raw %>%
  aggregate_cases() %>%
  left_join(
    weightings %>% dplyr::select(county, `Keph level`, weights_by_facility),
    by = c("county", "keph_level_name" = "Keph level")
  ) %>%
  mutate(cases_weighted = round(safe_div(cases, weights_by_facility), 0)) %>%
  group_by(county, gender, `Age years categorical`, Year, `M&MCCoD  Reporting Mode`, icd_category) %>%
  summarise(
    cases_total = sum(cases, na.rm = TRUE),
    estimated_cases_total = sum(cases_weighted, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  left_join(population1, by = POP_KEYS)

# 7b. Method 2 - Catchment population
mtd2 <- SHA_AgeLimit_raw %>%
  aggregate_cases() %>%
  left_join(
    weightings %>%
      dplyr::select(county, `Keph level`, weight_by_catchment_pop) %>%
      filter(!is.na(weight_by_catchment_pop)),
    by = c("county", "keph_level_name" = "Keph level")
  ) %>%
  mutate(cases_weighted = round(safe_div(cases, weight_by_catchment_pop), 0)) %>%
  group_by(county, gender, `Age years categorical`, Year, `M&MCCoD  Reporting Mode`, icd_category) %>%
  summarise(
    cases_total = sum(cases, na.rm = TRUE),
    estimated_cases_total = sum(cases_weighted, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  left_join(population1, by = POP_KEYS)

# 7c. Method 3 - Bed capacity
mtd3 <- SHA_AgeLimit_raw %>%
  aggregate_cases() %>%
  left_join(
    weightings %>%
      dplyr::select(county, weght_by_bedcapacity) %>%
      filter(!is.na(weght_by_bedcapacity)),
    by = "county"
  ) %>%
  mutate(cases_weighted = round(safe_div(cases, weght_by_bedcapacity), 0)) %>%
  group_by(county, gender, `Age years categorical`, Year, `M&MCCoD  Reporting Mode`, icd_category) %>%
  summarise(
    cases_total = sum(cases, na.rm = TRUE),
    estimated_cases_total = sum(cases_weighted, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  left_join(population1, by = POP_KEYS)

# 7d. Method 1b - Level 4-6 reporting rate
mtd1b <- SHA_AgeLimit_raw %>%
  aggregate_cases() %>%
  left_join(
    weightings %>%
      dplyr::select(county, `weights by_level_4_6`) %>%
      filter(!is.na(`weights by_level_4_6`)),
    by = "county"
  ) %>%
  mutate(cases_weighted = round(safe_div(cases, `weights by_level_4_6`), 0)) %>%
  group_by(county, gender, `Age years categorical`, Year, `M&MCCoD  Reporting Mode`, icd_category) %>%
  summarise(
    cases_total = sum(cases, na.rm = TRUE),
    estimated_cases_total = sum(cases_weighted, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  left_join(population1, by = POP_KEYS) %>%
  rename(level4_level6_method = estimated_cases_total)

# 7e. Method 5 - MOH 718 reporting rate
mtd5 <- SHA_AgeLimit_raw %>%
  aggregate_cases() %>%
  left_join(
    moh_718_rate,
    by = c("Year" = "year", "county")
  ) %>%
  mutate(cases_weighted = round(safe_div(cases, rate1 / 100), 0)) %>%
  group_by(county, gender, `Age years categorical`, Year, `M&MCCoD  Reporting Mode`, icd_category) %>%
  summarise(
    cases_total = sum(cases, na.rm = TRUE),
    estimated_cases_total = sum(cases_weighted, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  left_join(population1, by = POP_KEYS) %>%
  rename(MOH_718_reporting_rate = estimated_cases_total)

# 7f. Combine all methods (incl. Method 0 - KHIS Aggregate)
combined_data <- mtd1 %>%
  full_join(
    mtd2 %>% dplyr::select(-cases_total, -pop) %>%
      rename(mtd2 = estimated_cases_total),
    by = STRATA_KEYS
  ) %>%
  full_join(
    mtd3 %>% dplyr::select(-cases_total, -pop) %>%
      rename(mtd3 = estimated_cases_total),
    by = STRATA_KEYS
  ) %>%
  full_join(
    mtd1b %>% dplyr::select(-cases_total, -pop),
    by = STRATA_KEYS
  ) %>%
  full_join(
    mtd5 %>% dplyr::select(-cases_total, -pop),
    by = STRATA_KEYS
  ) %>%
  full_join(
    mtd0_est %>%
      dplyr::select(county, Year, gender, `Age years categorical`,
                    `M&MCCoD  Reporting Mode`, icd_category,
                    method0_cases = estimated_cases),
    by = STRATA_KEYS
  ) %>%
  left_join(population1 %>% rename(pop_fallback = pop), by = POP_KEYS) %>%
  mutate(
    pop = coalesce(pop, pop_fallback),
    across(c(cases_total, estimated_cases_total, mtd2, mtd3,
             level4_level6_method, MOH_718_reporting_rate, method0_cases),
           ~ replace_na(.x, 0))
  ) %>%
  dplyr::select(-pop_fallback)

# 7g. Annual totals by method
cat("\n[9] Annual case totals by method:\n")
combined_data %>%
  group_by(Year) %>%
  summarise(
    Unadjusted = sum(cases_total, na.rm = TRUE),
    Method0_KHIS = sum(method0_cases, na.rm = TRUE),
    Method1 = sum(estimated_cases_total, na.rm = TRUE),
    Method2 = sum(mtd2, na.rm = TRUE),
    Method3 = sum(mtd3, na.rm = TRUE),
    Method1b = sum(level4_level6_method, na.rm = TRUE),
    Method5 = sum(MOH_718_reporting_rate, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  print()

# -----------------------------------------------------------------------------
# 8. MORBIDITY ANALYSIS (YLD) WITH RATES - OVERALL (all conditions combined)
# -----------------------------------------------------------------------------

cat("\n[10] Computing morbidity (YLD) with rates...\n")

morbidity_cases <- combined_data %>%
  filter(`M&MCCoD  Reporting Mode` == "Morbidity") %>%
  group_by(county, Year, gender, `Age years categorical`) %>%
  summarise(
    cases_unadjusted = sum(cases_total, na.rm = TRUE),
    method0_cases = sum(method0_cases, na.rm = TRUE),
    method1_cases = sum(estimated_cases_total, na.rm = TRUE),
    method2_cases = sum(mtd2, na.rm = TRUE),
    method3_cases = sum(mtd3, na.rm = TRUE),
    method1b_cases = sum(level4_level6_method, na.rm = TRUE),
    method5_cases = sum(MOH_718_reporting_rate, na.rm = TRUE),
    .groups = "drop"
  )

morbidity_data <- population_grid %>%
  left_join(morbidity_cases, by = c("county", "Year", "gender", "Age years categorical")) %>%
  mutate(across(c(cases_unadjusted, method0_cases, method1_cases, method2_cases,
                  method3_cases, method1b_cases, method5_cases), ~ replace_na(.x, 0))) %>%
  mutate(
    prev_unadjusted = round(safe_div(cases_unadjusted, population_total) * 1e5, 3),
    prev_method0 = round(safe_div(method0_cases, population_total) * 1e5, 3),
    prev_method1 = round(safe_div(method1_cases, population_total) * 1e5, 3),
    prev_method2 = round(safe_div(method2_cases, population_total) * 1e5, 3),
    prev_method3 = round(safe_div(method3_cases, population_total) * 1e5, 3),
    prev_method1b = round(safe_div(method1b_cases, population_total) * 1e5, 3),
    prev_method5 = round(safe_div(method5_cases, population_total) * 1e5, 3),

    yld_unadjusted_crude = cases_unadjusted * OPTICAL_DW,
    yld_method0_crude = method0_cases * OPTICAL_DW,
    yld_method1_crude = method1_cases * OPTICAL_DW,
    yld_method2_crude = method2_cases * OPTICAL_DW,
    yld_method3_crude = method3_cases * OPTICAL_DW,
    yld_method1b_crude = method1b_cases * OPTICAL_DW,
    yld_method5_crude = method5_cases * OPTICAL_DW,

    yld_unadjusted = prev_unadjusted * OPTICAL_DW,
    yld_method0 = prev_method0 * OPTICAL_DW,
    yld_method1 = prev_method1 * OPTICAL_DW,
    yld_method2 = prev_method2 * OPTICAL_DW,
    yld_method3 = prev_method3 * OPTICAL_DW,
    yld_method1b = prev_method1b * OPTICAL_DW,
    yld_method5 = prev_method5 * OPTICAL_DW
  )

# -----------------------------------------------------------------------------
# 9. MORTALITY ANALYSIS (YLL) WITH RATES - OVERALL (all conditions combined)
# -----------------------------------------------------------------------------

cat("\n[11] Computing mortality (YLL) with rates...\n")

life_expectancy_lookup <- population %>%
  mutate(age_group = case_when(
    age_group == "4-Jan" ~ "1-4",
    age_group == "9-May" ~ "5-9",
    age_group == "14-Oct" ~ "10-14",
    TRUE ~ age_group
  )) %>%
  distinct(age_group, county, sex, year_le, .keep_all = TRUE) %>%
  dplyr::select(county, sex, age_group, year_le, life_expectancy)

mortality_cases <- combined_data %>%
  filter(`M&MCCoD  Reporting Mode` == "Mortality") %>%
  group_by(county, Year, gender, `Age years categorical`) %>%
  summarise(
    deaths_unadjusted = sum(cases_total, na.rm = TRUE),
    deaths_method0 = sum(method0_cases, na.rm = TRUE),
    deaths_method1 = sum(estimated_cases_total, na.rm = TRUE),
    deaths_method2 = sum(mtd2, na.rm = TRUE),
    deaths_method3 = sum(mtd3, na.rm = TRUE),
    deaths_method1b = sum(level4_level6_method, na.rm = TRUE),
    deaths_method5 = sum(MOH_718_reporting_rate, na.rm = TRUE),
    .groups = "drop"
  )

mortality_data <- population_grid %>%
  left_join(mortality_cases, by = c("county", "Year", "gender", "Age years categorical")) %>%
  mutate(across(starts_with("deaths_"), ~ replace_na(.x, 0))) %>%
  left_join(
    life_expectancy_lookup,
    by = c("county", "gender" = "sex",
           "Age years categorical" = "age_group",
           "Year" = "year_le")
  ) %>%
  mutate(
    yll_unadjusted_crude = deaths_unadjusted * life_expectancy,
    yll_method0_crude = deaths_method0 * life_expectancy,
    yll_method1_crude = deaths_method1 * life_expectancy,
    yll_method2_crude = deaths_method2 * life_expectancy,
    yll_method3_crude = deaths_method3 * life_expectancy,
    yll_method1b_crude = deaths_method1b * life_expectancy,
    yll_method5_crude = deaths_method5 * life_expectancy,

    yll_unadjusted = safe_div(deaths_unadjusted, population_total) * 1e5 * life_expectancy,
    yll_method0 = safe_div(deaths_method0, population_total) * 1e5 * life_expectancy,
    yll_method1 = safe_div(deaths_method1, population_total) * 1e5 * life_expectancy,
    yll_method2 = safe_div(deaths_method2, population_total) * 1e5 * life_expectancy,
    yll_method3 = safe_div(deaths_method3, population_total) * 1e5 * life_expectancy,
    yll_method1b = safe_div(deaths_method1b, population_total) * 1e5 * life_expectancy,
    yll_method5 = safe_div(deaths_method5, population_total) * 1e5 * life_expectancy
  ) %>%
  # population_total/age_band are already carried by morbidity_data - drop
  # here to avoid a .x/.y collision when full_joined in section 10.
  dplyr::select(-population_total, -age_band)

# -----------------------------------------------------------------------------
# 10. COMPLETE DATAFRAME (DALYs) - OVERALL
# -----------------------------------------------------------------------------

cat("\n[12] Building complete dataframe with DALYs...\n")

SHA_AgeLimit_complete <- morbidity_data %>%
  full_join(
    mortality_data,
    by = c("county", "Year", "gender", "Age years categorical")
  ) %>%
  mutate(
    across(where(is.numeric), ~ replace_na(.x, 0)),

    dalys_unadjusted_crude = yll_unadjusted_crude + yld_unadjusted_crude,
    dalys_method0_crude = yll_method0_crude + yld_method0_crude,
    dalys_method1_crude = yll_method1_crude + yld_method1_crude,
    dalys_method2_crude = yll_method2_crude + yld_method2_crude,
    dalys_method3_crude = yll_method3_crude + yld_method3_crude,
    dalys_method1b_crude = yll_method1b_crude + yld_method1b_crude,
    dalys_method5_crude = yll_method5_crude + yld_method5_crude,

    dalys_unadjusted = yll_unadjusted + yld_unadjusted,
    dalys_method0 = yll_method0 + yld_method0,
    dalys_method1 = yll_method1 + yld_method1,
    dalys_method2 = yll_method2 + yld_method2,
    dalys_method3 = yll_method3 + yld_method3,
    dalys_method1b = yll_method1b + yld_method1b,
    dalys_method5 = yll_method5 + yld_method5,

    daly_rate_unadjusted = dalys_unadjusted,
    daly_rate_method0 = dalys_method0,
    daly_rate_method1 = dalys_method1,
    daly_rate_method2 = dalys_method2,
    daly_rate_method3 = dalys_method3,
    daly_rate_method1b = dalys_method1b,
    daly_rate_method5 = dalys_method5
  ) %>%
  filter(!is.na(county))

cat("   Complete dataset rows:", nrow(SHA_AgeLimit_complete), "\n")

# -----------------------------------------------------------------------------
# 11. AGE-BAND SUMMARY - THE COSTING-STUDY DELIVERABLE
# -----------------------------------------------------------------------------
# Current Scope (0-19)         = burden already inside the <=18 eligibility
#                                 rule (nearest standard-band approximation).
# Proposed Expansion (Adults 20+) = burden the age-limit removal would newly
#                                 bring into the optical benefit - the
#                                 incremental population this costing study
#                                 needs to price.
# -----------------------------------------------------------------------------

cat("\n[13] Generating age-band summary (Current Scope vs Proposed Expansion)...\n")

age_band_summary <- SHA_AgeLimit_complete %>%
  filter(!is.na(gender), !is.na(`Age years categorical`)) %>%
  group_by(Year, age_band) %>%
  summarise(
    population_total = sum(population_total, na.rm = TRUE),

    cases_unadjusted = sum(cases_unadjusted, na.rm = TRUE),
    cases_method0 = sum(method0_cases, na.rm = TRUE),
    cases_method1 = sum(method1_cases, na.rm = TRUE),
    cases_method2 = sum(method2_cases, na.rm = TRUE),
    cases_method3 = sum(method3_cases, na.rm = TRUE),
    cases_method1b = sum(method1b_cases, na.rm = TRUE),
    cases_method5 = sum(method5_cases, na.rm = TRUE),

    deaths_unadjusted = sum(deaths_unadjusted, na.rm = TRUE),
    deaths_method0 = sum(deaths_method0, na.rm = TRUE),
    deaths_method1 = sum(deaths_method1, na.rm = TRUE),
    deaths_method2 = sum(deaths_method2, na.rm = TRUE),
    deaths_method3 = sum(deaths_method3, na.rm = TRUE),
    deaths_method1b = sum(deaths_method1b, na.rm = TRUE),
    deaths_method5 = sum(deaths_method5, na.rm = TRUE),

    dalys_unadjusted = round(sum(dalys_unadjusted, na.rm = TRUE), 2),
    dalys_method0 = round(sum(dalys_method0, na.rm = TRUE), 2),
    dalys_method1 = round(sum(dalys_method1, na.rm = TRUE), 2),
    dalys_method2 = round(sum(dalys_method2, na.rm = TRUE), 2),
    dalys_method3 = round(sum(dalys_method3, na.rm = TRUE), 2),
    dalys_method1b = round(sum(dalys_method1b, na.rm = TRUE), 2),
    dalys_method5 = round(sum(dalys_method5, na.rm = TRUE), 2),

    .groups = "drop"
  ) %>%
  mutate(
    prev_unadjusted = round(safe_div(cases_unadjusted, population_total) * 1e5, 2),
    prev_method0 = round(safe_div(cases_method0, population_total) * 1e5, 2),
    daly_rate_unadjusted = round(safe_div(dalys_unadjusted, population_total) * 1e5, 2),
    daly_rate_method0 = round(safe_div(dalys_method0, population_total) * 1e5, 2)
  ) %>%
  arrange(Year, age_band)

cat("\n=== Age-Band Summary (all years) ===\n")
print(age_band_summary)

# Study-period totals by age band (single-number costing inputs)
age_band_totals <- age_band_summary %>%
  group_by(age_band) %>%
  summarise(
    Population_avg_annual = round(mean(population_total, na.rm = TRUE), 0),
    Cases_Unadjusted_total = sum(cases_unadjusted, na.rm = TRUE),
    Cases_Method0_KHIS_total = sum(cases_method0, na.rm = TRUE),
    Cases_Method1_Facility_total = sum(cases_method1, na.rm = TRUE),
    DALYs_Unadjusted_total = round(sum(dalys_unadjusted, na.rm = TRUE), 1),
    DALYs_Method0_KHIS_total = round(sum(dalys_method0, na.rm = TRUE), 1),
    .groups = "drop"
  ) %>%
  mutate(
    Share_of_Cases_Unadjusted = round(Cases_Unadjusted_total / sum(Cases_Unadjusted_total) * 100, 1),
    Share_of_DALYs_Unadjusted = round(DALYs_Unadjusted_total / sum(DALYs_Unadjusted_total) * 100, 1)
  )

cat("\n=== Age-Band Totals (", DISEASE_CONFIG$year_start, "-", DISEASE_CONFIG$year_end,
    ") - Costing Study Inputs ===\n", sep = "")
print(age_band_totals)

# County x age-band breakdown - useful for prioritising a phased rollout
county_age_band_summary <- SHA_AgeLimit_complete %>%
  group_by(county, age_band) %>%
  summarise(
    Population = sum(population_total, na.rm = TRUE),
    Cases_Unadjusted = sum(cases_unadjusted, na.rm = TRUE),
    Cases_Method0_KHIS = sum(method0_cases, na.rm = TRUE),
    DALYs_Unadjusted = round(sum(dalys_unadjusted, na.rm = TRUE), 2),
    .groups = "drop"
  ) %>%
  arrange(county, age_band)

# -----------------------------------------------------------------------------
# 12. NATIONAL SUMMARY WITH RATE-BASED DALYs - OVERALL
# -----------------------------------------------------------------------------

cat("\n[14] Generating national summary with rate-based DALYs...\n")

national_summary <- SHA_AgeLimit_complete %>%
  filter(!is.na(gender), !is.na(`Age years categorical`)) %>%
  group_by(Year, gender, `Age years categorical`, age_band) %>%
  summarise(
    population_total = sum(population_total, na.rm = TRUE),

    cases_unadjusted = sum(cases_unadjusted, na.rm = TRUE),
    cases_method0 = sum(method0_cases, na.rm = TRUE),
    cases_method1 = sum(method1_cases, na.rm = TRUE),
    cases_method2 = sum(method2_cases, na.rm = TRUE),
    cases_method3 = sum(method3_cases, na.rm = TRUE),
    cases_method1b = sum(method1b_cases, na.rm = TRUE),
    cases_method5 = sum(method5_cases, na.rm = TRUE),

    prev_unadjusted = round(safe_div(cases_unadjusted, population_total) * 1e5, 3),
    prev_method0 = round(safe_div(cases_method0, population_total) * 1e5, 3),

    deaths_unadjusted = sum(deaths_unadjusted, na.rm = TRUE),
    deaths_method0 = sum(deaths_method0, na.rm = TRUE),
    deaths_method1 = sum(deaths_method1, na.rm = TRUE),
    deaths_method2 = sum(deaths_method2, na.rm = TRUE),
    deaths_method3 = sum(deaths_method3, na.rm = TRUE),
    deaths_method1b = sum(deaths_method1b, na.rm = TRUE),
    deaths_method5 = sum(deaths_method5, na.rm = TRUE),

    dalys_unadjusted = sum(dalys_unadjusted, na.rm = TRUE),
    dalys_method0 = sum(dalys_method0, na.rm = TRUE),
    dalys_method1 = sum(dalys_method1, na.rm = TRUE),
    dalys_method2 = sum(dalys_method2, na.rm = TRUE),
    dalys_method3 = sum(dalys_method3, na.rm = TRUE),
    dalys_method1b = sum(dalys_method1b, na.rm = TRUE),
    dalys_method5 = sum(dalys_method5, na.rm = TRUE),

    daly_rate_unadjusted = sum(daly_rate_unadjusted, na.rm = TRUE),
    daly_rate_method0 = sum(daly_rate_method0, na.rm = TRUE),
    daly_rate_method1 = sum(daly_rate_method1, na.rm = TRUE),
    daly_rate_method2 = sum(daly_rate_method2, na.rm = TRUE),
    daly_rate_method3 = sum(daly_rate_method3, na.rm = TRUE),
    daly_rate_method1b = sum(daly_rate_method1b, na.rm = TRUE),
    daly_rate_method5 = sum(daly_rate_method5, na.rm = TRUE),

    .groups = "drop"
  )

# -----------------------------------------------------------------------------
# 13. ANNUAL TOTALS WITH RATE-BASED DALYs - OVERALL
# -----------------------------------------------------------------------------

cat("\n[15] Computing annual totals with rate-based DALYs...\n")

annual_totals <- national_summary %>%
  group_by(Year) %>%
  summarise(
    cases_unadjusted = sum(cases_unadjusted),
    cases_method0 = sum(cases_method0),
    cases_method1 = sum(cases_method1),
    cases_method2 = sum(cases_method2),
    cases_method3 = sum(cases_method3),
    cases_method1b = sum(cases_method1b),
    cases_method5 = sum(cases_method5),

    deaths_unadjusted = sum(deaths_unadjusted),
    deaths_method0 = sum(deaths_method0),
    deaths_method1 = sum(deaths_method1),
    deaths_method2 = sum(deaths_method2),
    deaths_method3 = sum(deaths_method3),
    deaths_method1b = sum(deaths_method1b),
    deaths_method5 = sum(deaths_method5),

    dalys_unadjusted = round(sum(dalys_unadjusted), 2),
    dalys_method0 = round(sum(dalys_method0), 2),
    dalys_method1 = round(sum(dalys_method1), 2),
    dalys_method2 = round(sum(dalys_method2), 2),
    dalys_method3 = round(sum(dalys_method3), 2),
    dalys_method1b = round(sum(dalys_method1b), 2),
    dalys_method5 = round(sum(dalys_method5), 2),

    daly_rate_unadjusted = round(sum(daly_rate_unadjusted), 2),
    daly_rate_method0 = round(sum(daly_rate_method0), 2),
    daly_rate_method1 = round(sum(daly_rate_method1), 2),
    daly_rate_method2 = round(sum(daly_rate_method2), 2),
    daly_rate_method3 = round(sum(daly_rate_method3), 2),
    daly_rate_method1b = round(sum(daly_rate_method1b), 2),
    daly_rate_method5 = round(sum(daly_rate_method5), 2),

    .groups = "drop"
  ) %>%
  left_join(POPULATION_BY_YEAR, by = "Year") %>%
  relocate(population, .after = Year)

cat("\n=== Annual Totals (all ages) ===\n")
print(annual_totals)

# -----------------------------------------------------------------------------
# 14. SUMMARY STATISTICS WITH 95% CI, BY AGE BAND AND METHOD
# -----------------------------------------------------------------------------

cat("\n[16] Computing summary statistics with 95% CI, by age band and method...\n")

#' Compute comprehensive summary for a method with rate-based DALYs, over a
#' given (already age-band-filtered) slice of SHA_AgeLimit_complete.
compute_method_summary <- function(data, pop_total,
                                   case_col, death_col,
                                   yld_col, yll_col,
                                   daly_col, daly_rate_col,
                                   method_name) {

  total_cases <- sum(data[[case_col]], na.rm = TRUE)
  total_deaths <- sum(data[[death_col]], na.rm = TRUE)
  total_yld <- sum(data[[yld_col]], na.rm = TRUE)
  total_yll <- sum(data[[yll_col]], na.rm = TRUE)
  total_dalys <- sum(data[[daly_col]], na.rm = TRUE)
  total_daly_rate <- sum(data[[daly_rate_col]], na.rm = TRUE)

  ci_cases <- poisson_ci(total_cases)
  ci_deaths <- poisson_ci(total_deaths)
  ci_dalys <- poisson_ci(round(total_dalys))
  ci_yld <- poisson_ci(round(total_yld))
  ci_yll <- poisson_ci(round(total_yll))

  crude_prev <- safe_div(total_cases, pop_total) * 1e5
  mortality_rate <- safe_div(total_deaths, pop_total) * 1e5
  cfr <- safe_div(total_deaths, total_cases + total_deaths) * 100
  daly_rate <- safe_div(total_dalys, pop_total) * 1e5
  yld_rate <- safe_div(total_yld, pop_total) * 1e5
  yll_rate <- safe_div(total_yll, pop_total) * 1e5

  prev_lo <- safe_div(ci_cases$lo, pop_total) * 1e5
  prev_hi <- safe_div(ci_cases$hi, pop_total) * 1e5
  mort_lo <- safe_div(ci_deaths$lo, pop_total) * 1e5
  mort_hi <- safe_div(ci_deaths$hi, pop_total) * 1e5
  daly_rate_lo <- safe_div(ci_dalys$lo, pop_total) * 1e5
  daly_rate_hi <- safe_div(ci_dalys$hi, pop_total) * 1e5
  yld_rate_lo <- safe_div(ci_yld$lo, pop_total) * 1e5
  yld_rate_hi <- safe_div(ci_yld$hi, pop_total) * 1e5
  yll_rate_lo <- safe_div(ci_yll$lo, pop_total) * 1e5
  yll_rate_hi <- safe_div(ci_yll$hi, pop_total) * 1e5

  paf <- levin_paf(total_cases, pop_total, DISEASE_CONFIG$rr)
  paf_lo <- levin_paf(ci_cases$lo, pop_total, DISEASE_CONFIG$rr)
  paf_hi <- levin_paf(ci_cases$hi, pop_total, DISEASE_CONFIG$rr)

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
    PAF = fmt_ci_p(paf, paf_lo, paf_hi)
  )
}

compute_method_summary_by_age_band <- function(band) {
  band_data <- SHA_AgeLimit_complete %>% filter(age_band == band)
  band_pop <- sum(POPULATION_BY_AGE_BAND$population[POPULATION_BY_AGE_BAND$age_band == band], na.rm = TRUE)

  bind_rows(
    compute_method_summary(band_data, band_pop, "cases_unadjusted", "deaths_unadjusted",
                           "yld_unadjusted", "yll_unadjusted", "dalys_unadjusted",
                           "daly_rate_unadjusted", "Unadjusted"),
    compute_method_summary(band_data, band_pop, "method0_cases", "deaths_method0",
                           "yld_method0", "yll_method0", "dalys_method0",
                           "daly_rate_method0", "Method 0 (KHIS Aggregate)"),
    compute_method_summary(band_data, band_pop, "method1_cases", "deaths_method1",
                           "yld_method1", "yll_method1", "dalys_method1",
                           "daly_rate_method1", "Method 1 (Facility)"),
    compute_method_summary(band_data, band_pop, "method2_cases", "deaths_method2",
                           "yld_method2", "yll_method2", "dalys_method2",
                           "daly_rate_method2", "Method 2 (Catchment)"),
    compute_method_summary(band_data, band_pop, "method3_cases", "deaths_method3",
                           "yld_method3", "yll_method3", "dalys_method3",
                           "daly_rate_method3", "Method 3 (Bed Capacity)"),
    compute_method_summary(band_data, band_pop, "method1b_cases", "deaths_method1b",
                           "yld_method1b", "yll_method1b", "dalys_method1b",
                           "daly_rate_method1b", "Method 1b (Level 4-6)"),
    compute_method_summary(band_data, band_pop, "method5_cases", "deaths_method5",
                           "yld_method5", "yll_method5", "dalys_method5",
                           "daly_rate_method5", "Method 5 (MOH 718)")
  ) |>
    mutate(age_band = band, .before = Method)
}

summary_by_method_age_band <- map_dfr(AGE_BAND_LEVELS, compute_method_summary_by_age_band)

cat("\n=== Summary by Method and Age Band ===\n")
print(summary_by_method_age_band)

# Overall (both age bands combined) summary, for comparability with
# INTERV-NRFH-2026-04-0001's whole-population figures
summary_by_method <- bind_rows(
  compute_method_summary(SHA_AgeLimit_complete, TOTAL_STUDY_POPULATION,
                         "cases_unadjusted", "deaths_unadjusted",
                         "yld_unadjusted", "yll_unadjusted",
                         "dalys_unadjusted", "daly_rate_unadjusted", "Unadjusted"),
  compute_method_summary(SHA_AgeLimit_complete, TOTAL_STUDY_POPULATION,
                         "method0_cases", "deaths_method0",
                         "yld_method0", "yll_method0",
                         "dalys_method0", "daly_rate_method0", "Method 0 (KHIS Aggregate)"),
  compute_method_summary(SHA_AgeLimit_complete, TOTAL_STUDY_POPULATION,
                         "method1_cases", "deaths_method1",
                         "yld_method1", "yll_method1",
                         "dalys_method1", "daly_rate_method1", "Method 1 (Facility)"),
  compute_method_summary(SHA_AgeLimit_complete, TOTAL_STUDY_POPULATION,
                         "method2_cases", "deaths_method2",
                         "yld_method2", "yll_method2",
                         "dalys_method2", "daly_rate_method2", "Method 2 (Catchment)"),
  compute_method_summary(SHA_AgeLimit_complete, TOTAL_STUDY_POPULATION,
                         "method3_cases", "deaths_method3",
                         "yld_method3", "yll_method3",
                         "dalys_method3", "daly_rate_method3", "Method 3 (Bed Capacity)"),
  compute_method_summary(SHA_AgeLimit_complete, TOTAL_STUDY_POPULATION,
                         "method1b_cases", "deaths_method1b",
                         "yld_method1b", "yll_method1b",
                         "dalys_method1b", "daly_rate_method1b", "Method 1b (Level 4-6)"),
  compute_method_summary(SHA_AgeLimit_complete, TOTAL_STUDY_POPULATION,
                         "method5_cases", "deaths_method5",
                         "yld_method5", "yll_method5",
                         "dalys_method5", "daly_rate_method5", "Method 5 (MOH 718)")
)

# -----------------------------------------------------------------------------
# 15. EXPORT TO EXCEL
# -----------------------------------------------------------------------------

cat("\n[17] Exporting results to Excel...\n")

wb <- createWorkbook()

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

write_sheet <- function(wb, sheet_name, data_df, include_header = TRUE) {
  addWorksheet(wb, sheetName = sheet_name, gridLines = FALSE)

  if (include_header) {
    writeDataTable(wb, sheet = sheet_name, x = data_df, startRow = 1,
                   tableStyle = "TableStyleMedium2", headerStyle = header_style,
                   withFilter = TRUE, bandedRows = TRUE)
  } else {
    writeData(wb, sheet = sheet_name, x = data_df, startRow = 1)
  }

  setColWidths(wb, sheet_name, cols = seq_along(names(data_df)), widths = "auto")
  freezePane(wb, sheet_name, firstRow = TRUE)
}

## Tag every export sheet with the intervention code
INTERV_NO <- "INTERV-SHA-2026-04-0001"

SHA_AgeLimit_complete <- SHA_AgeLimit_complete |> mutate(`Intervention No` = INTERV_NO)
age_band_summary <- age_band_summary |> mutate(`Intervention No` = INTERV_NO)
age_band_totals <- age_band_totals |> mutate(`Intervention No` = INTERV_NO)
county_age_band_summary <- county_age_band_summary |> mutate(`Intervention No` = INTERV_NO)
national_summary <- national_summary |> mutate(`Intervention No` = INTERV_NO)
annual_totals <- annual_totals |> mutate(`Intervention No` = INTERV_NO)
summary_by_method <- summary_by_method |> mutate(`Intervention No` = INTERV_NO)
summary_by_method_age_band <- summary_by_method_age_band |> mutate(`Intervention No` = INTERV_NO)

mtd0_est_export <- mtd0_est |>
  dplyr::select(
    Year, county, gender, `Age years categorical`, `M&MCCoD  Reporting Mode`,
    icd_category, national_tracker_n, condition_national_tracker_total, proportion,
    KHIS_Aggregate_condition_total = KHIS_condition_cases,
    `KHIS Aggregate values distributed` = estimated_cases
  ) |>
  mutate(`Intervention No` = INTERV_NO)

khis_reporting_diagnostic <- khis_reporting_diagnostic |> mutate(`Intervention No` = INTERV_NO)

# 15.1 The costing-study deliverable, first
write_sheet(wb, "Age_Band_Totals", age_band_totals)
write_sheet(wb, "Age_Band_Summary", age_band_summary)
write_sheet(wb, "Summary_by_Method_AgeBand", summary_by_method_age_band)
write_sheet(wb, "County_by_AgeBand", county_age_band_summary)

# 15.2 Whole-population results (comparable to INTERV-NRFH-2026-04-0001)
write_sheet(wb, "Optical_complete", SHA_AgeLimit_complete)
write_sheet(wb, "National_Summary", national_summary)
write_sheet(wb, "Annual_Totals", annual_totals)
write_sheet(wb, "Summary_by_Method", summary_by_method)

# 15.3 County-level summary (all ages)
county_summary <- SHA_AgeLimit_complete %>%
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
  arrange(desc(DALYs)) |>
  mutate(`Intervention No` = INTERV_NO)

write_sheet(wb, "County_Summary", county_summary)

# 15.4 KHIS triangulation results
write_sheet(wb, "KHIS_Triangulation_data", mtd0_est_export)
write_sheet(wb, "KHIS_Reporting_Diagnostic", khis_reporting_diagnostic)

# 15.5 Metadata - includes the policy context from the benefit review sheet
metadata <- tibble(
  Parameter = c(
    "Intervention No",
    "Intervention Name",
    "Benefit Package",
    "Policy Question",
    "Rationale",
    "Review Status",
    "Disease Scope",
    "ICD-11 Codes",
    "Disability Weight",
    "DW Source",
    "Relative Risk (RR)",
    "RR Source",
    "Time Period",
    "Data Source",
    "Methods Applied",
    "Age-Band Definition",
    "Age-Band Boundary Caveat",
    "YLD Formula (Rate-based)",
    "YLL Formula (Rate-based)",
    "DALYs Formula (Rate-based)",
    "CI Method",
    "PAF Method",
    "Date Generated",
    "R Version",
    "Platform"
  ),
  Value = c(
    INTERV_NO,
    "Review of Optical Tariff and Access Rules (Age Limit)",
    "Optical Health Services - PHC Fund",
    "Current design limits optical coverage to persons aged <=18 years. Should the age limit be removed to cover adults?",
    paste(
      "Visual impairment burden associated with NCDs (diabetes, hypertension) predominantly affects adults and the elderly.",
      "Persons with albinism and those with chronic visual conditions represent high-need, vulnerable groups currently excluded.",
      "Expanding to adults aligns with UHC principles and responds to the growing NCD-related visual impairment burden."
    ),
    "Costing study required.",
    DISEASE_CONFIG$label,
    DISEASE_CONFIG$icd11,
    as.character(DISEASE_CONFIG$dw),
    DISEASE_CONFIG$dw_source,
    as.character(DISEASE_CONFIG$rr),
    DISEASE_CONFIG$rr_source,
    paste(DISEASE_CONFIG$year_start, "-", DISEASE_CONFIG$year_end),
    "DHIS2 M&M Tracker + KHIS Aggregate (MOH 735 Presbyopia, MOH 717 Eye Clinic Attendance)",
    paste(DISEASE_CONFIG$methods, collapse = ", "),
    paste0("Current Scope (0-19) = age bands ", paste(CURRENT_SCOPE_AGE_BANDS, collapse = ", "),
           "; Proposed Expansion (Adults 20+) = all remaining age bands"),
    "Tracker/population age data is banded in 5-year groups, so the exact <=18 cutoff falls inside the 15-19 band. Current Scope (0-19) is therefore a conservative CEILING on the already-covered population, and Proposed Expansion (Adults 20+) a conservative FLOOR on the newly-eligible population.",
    paste0("Prevalence (per 100,000) x Disability Weight (", DISEASE_CONFIG$dw, ")"),
    "Death Rate (per 100,000) x Life Expectancy",
    "YLL Rate + YLD Rate (per 100,000)",
    "Exact Mid-P Poisson (95% CI)",
    "Levin's Formula: P(RR-1)/[P(RR-1)+1]",
    format(Sys.Date(), "%d %B %Y"),
    as.character(getRversion()),
    ifelse(.Platform$OS.type == "windows", "Windows", "Unix/Linux")
  )
)

write_sheet(wb, "Metadata", metadata)

# 15.6 Save workbook
saveWorkbook(wb, file = OUTPUT_FILE, overwrite = TRUE)
cat("\nExcel file saved:\n  ", normalizePath(OUTPUT_FILE))

# -----------------------------------------------------------------------------
# 16. CONSOLE OUTPUT SUMMARY
# -----------------------------------------------------------------------------

cat("\n", rep("=", 100), "\n", sep = "")
cat("INTERV-SHA-2026-04-0001 - Optical Age Limit Review - FINAL SUMMARY\n")
cat(rep("=", 100), "\n\n", sep = "")

cat("KEY FINDINGS:\n")
cat("  Disease:", DISEASE_CONFIG$label, "\n")
cat("  ICD-11:", DISEASE_CONFIG$icd11, "\n")
cat("  Total Records:", nrow(SHA_AgeLimit_raw), "\n")
cat("  Total Population:", fmt_n(TOTAL_STUDY_POPULATION), "\n")
cat("  Time Period:", DISEASE_CONFIG$year_start, "-", DISEASE_CONFIG$year_end, "\n\n")

cat("AGE-BAND SPLIT (", DISEASE_CONFIG$year_start, "-", DISEASE_CONFIG$year_end, "):\n", sep = "")
print(age_band_totals)

cat("\nThis Age_Band_Totals table is the primary input for the 'Costing study\n")
cat("required' item on this benefit row - it prices the incremental adult\n")
cat("(20+) population and burden that removing the <=18 age limit would\n")
cat("newly bring into the optical benefit.\n")

cat("\nOUTPUT FILES:\n")
cat("  ", normalizePath(OUTPUT_FILE), "\n\n")
cat("  Excel Sheets:\n")
cat("    - Age_Band_Totals - Costing-study inputs: population/cases/DALYs by age band\n")
cat("    - Age_Band_Summary - Age-band totals by Year\n")
cat("    - Summary_by_Method_AgeBand - Method comparison with CI, per age band\n")
cat("    - County_by_AgeBand - County-level breakdown, per age band\n")
cat("    - Optical_complete - Full dataset with rates (all ages)\n")
cat("    - National_Summary - National stratified results (incl. age_band)\n")
cat("    - Annual_Totals - Yearly summary with rates (all ages)\n")
cat("    - Summary_by_Method - Methods comparison with CI and rates (all ages)\n")
cat("    - County_Summary - County-level results (all ages)\n")
cat("    - KHIS_Triangulation_data - Method 0 KHIS Aggregate distribution\n")
cat("    - KHIS_Reporting_Diagnostic - Tracker vs KHIS completeness, by condition\n")
cat("    - Metadata - Policy context and analysis documentation\n")

cat("\n", rep("=", 100), "\n", sep = "")
cat("ANALYSIS COMPLETE - ", format(Sys.time(), "%Y-%m-%d %H:%M:%S"), "\n")
cat(rep("=", 100), "\n", sep = "")

# -----------------------------------------------------------------------------
# 17. OPTIONAL: INTERACTIVE VIEW
# -----------------------------------------------------------------------------

if (interactive()) {
  cat("\nInteractive view available:\n")
  View(age_band_totals)
  View(age_band_summary)
  View(summary_by_method_age_band)
  View(county_age_band_summary)
  View(SHA_AgeLimit_complete)
  View(national_summary)
}

# =============================================================================
# END OF ANALYSIS - INTERV-SHA-2026-04-0001 Optical Age Limit Review
# =============================================================================
