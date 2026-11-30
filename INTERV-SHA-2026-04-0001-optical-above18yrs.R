## Disorders of refraction eye conditions

## Intervention name and icd-11 codes for it

# paste URL directly
# library(data.table)
#
# claims_data <- fread(
#   "http://warehouse.cema.africa/api/v2/dataset/national-health-insurance-fund-claims/CKmbjJIQYe0?fmt=csv"
# )


# =============================================================================
# INTERV-SHA-2026-04-0001 Optical Care BURDEN OF DISEASE ANALYSIS - Optical Care - Level 6 Facilities Package
# =============================================================================
# DISEASE: Optical Care - Level 6 Facilities Package (Disorders of Refraction)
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
# *** FIXES APPLIED ***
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
#    population denominators (Total Population, annual/county/method
#    population figures) correct and stable regardless of which method's
#    row-space is patchy. Population is therefore never summed off
#    combined_data/Optical_Care_complete directly - always off population1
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
source("master_aki_ckd.R")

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
  label = "Optical care - Level 6 Facilities Package",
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

# Output configuration
OUTPUT_CONFIG <- list(
  dir = "Outputs",
  prefix = "Optical_Care_18_Burden_of_Disease",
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
population<-fread(
  "http://warehouse.cema.africa/api/v2/dataset/life-expenctancy/CKmbjJIQYe0?fmt=csv"
)
population<-copy(population)
population1 <- population %>%
  group_by(county, year_le, age_group, sex) %>%
  summarise(pop = sum(population, na.rm = TRUE), .groups = "drop") %>%
  mutate(
    county = case_when(
      county == "Elgeyo-\n Marakwet" ~ "Elgeyo Marakwet",
      TRUE ~ county
    )
  )|>
  ungroup()


# Shared join keys
STRATA_KEYS <- c("county", "Year", "gender", "Age years categorical",
                 "M&MCCoD  Reporting Mode", "icd_category", "age_cat")

POP_KEYS <- c(
  "county",
  "Year" = "year_le",
  "Age years categorical" = "age_group",
  "gender" = "sex"
)

# Authoritative population reference, independent of which (county, Year,
# gender, age) cells any given case-estimation method happens to produce a
# row for. Method 0 distributes each county-Year KHIS total using a NATIONAL
# demographic shape (section 6c) - it does not touch every age/gender cell
# for every county-Year, so combined_data's row-space is patchy relative to
# the true population grid. Summing population_total straight off that
# patchy row-space (as the rest of this pipeline necessarily does at the
# per-stratum level) therefore over- or under-states POPULATION TOTALS at
# the annual/national/county level, even though each existing row's own
# population_total value is individually correct. POPULATION_BY_YEAR /
# TOTAL_STUDY_POPULATION are the true, complete figures and are used
# wherever an aggregate (not per-stratum) population denominator is needed.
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
# case-estimation method produced a row there. morbidity_data/mortality_data
# (and their by-condition counterparts, crossed with icd_category) are
# right-anchored on this grid rather than derived from combined_data's own
# row-space, so population denominators are always complete - never patchy
# from Method 0's national-shape cross-join (section 6) leaving some
# (gender, age) cells untouched for a given county-Year.
population_grid <- population1 %>%
  
  filter(year_le >= DISEASE_CONFIG$year_start, year_le <= DISEASE_CONFIG$year_end) %>%
  transmute(county, Year = year_le, `Age years categorical` = age_group,
            gender = sex, population_total = pop)|>
  mutate(
    
  )

population_grid_by_condition <- population_grid %>%
  tidyr::crossing(icd_category = DISEASE_CONFIG$icd_categories)

# -----------------------------------------------------------------------------
# 5. DATA PREPARATION - Optical Care RECORDS
# -----------------------------------------------------------------------------

cat("\n", rep("=", 100), "\n", sep = "")
cat("Optical Care - Level 6 Facilities Package - BURDEN OF DISEASE ANALYSIS\n")
cat(rep("=", 100), "\n\n", sep = "")

cat("[1] Extracting Optical Care records from DHIS2...\n")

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

# Extract Optical Care records
Optical_Care_raw <- df_dfs %>%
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
    `Age years categorical` = fix_age_groups(`Age years categorical`)
    # county = fix_county_names(county)
  ) %>%
  filter(
    Year >= DISEASE_CONFIG$year_start,
    Year <= DISEASE_CONFIG$year_end
  )|>
  mutate(
    dw = case_when(str_detect(Final_Code, '9d00.00') ~ 0.011,
                   str_detect(Final_Code,'9d00.1') ~0.011,
                   str_detect(Final_Code,'9d00.2') ~ 0.011,
                   str_detect(Final_Code, '9d00.3') ~ 0.011,
                   
                   TRUE~NA_real_)
  )|>
  rename(keph_level_name=keph_level_name.x,
         county=county.x)|>
  mutate(
    # Exact-age split from the tracker's own `Age years` field (not the
    # banded `Age years categorical`, which groups 15-19 together and can't
    # resolve an 18-year cut). NA ages are kept as NA rather than silently
    # falling into "18+ years".
    age_cat = case_when(
      is.na(`Age years`) ~ NA_character_,
      `Age years` < 18    ~ "0-17 years",
      TRUE                ~ "18+ years"
    )
  )


# `dw` is a per-record constant (see mutate() above) that does not survive the
# aggregate_cases()/combined_data summarise() steps further down (it is not a
# group_by key and is not re-aggregated), so it is extracted once here and
# referenced as a constant everywhere morbidity_data needs a disability weight.
OPTICAL_CARE_DW <- Optical_Care_raw$dw[!is.na(Optical_Care_raw$dw)][1]
if (is.na(OPTICAL_CARE_DW)) OPTICAL_CARE_DW <- DISEASE_CONFIG$dw

cat("   Records found:", nrow(Optical_Care_raw), "\n")

# Display ICD code distribution
cat("\n[2] ICD-11 code distribution:\n")
Optical_Care_raw %>%
  group_by(icd_category) %>%
  summarise(Count = n(), .groups = "drop") %>%
  arrange(desc(Count)) %>%
  print()

# Display age distribution
cat("\n[3] Age distribution:\n")
Optical_Care_raw %>%
  group_by(`Age years categorical`) %>%
  summarise(Count = n(), .groups = "drop") %>%
  print()

# Display gender distribution
cat("\n[4] Gender distribution:\n")
Optical_Care_raw %>%
  group_by(gender) %>%
  summarise(Count = n(), .groups = "drop") %>%
  print()

# Display reporting mode distribution
cat("\n[5] Reporting mode distribution:\n")
Optical_Care_raw %>%
  group_by(`M&MCCoD  Reporting Mode`) %>%
  summarise(Count = n(), .groups = "drop") %>%
  print()

## Get the proportion by the keph level for high risk cases

# Composition of the residual "Other" bucket, using Level4 (the ICD-11
# reference table holds the condition name at Level4 for 9d00.x codes -
# Level5/Level6 are NA for this block) - a diagnostic only, not used in
# any downstream calculation.
cat("\n[5b] Composition of the 'Other disorders of refraction' bucket (Level4):\n")
Optical_Care_raw %>%
  filter(icd_category == OTHER_REFRACTION_LABEL) %>%
  count(Level4, name = "Count") %>%
  arrange(desc(Count)) %>%
  print()




# -----------------------------------------------------------------------------
# 6. KHIS AGGREGATE DATA TRIANGULATION (Method 0)
# -----------------------------------------------------------------------------
# KHIS aggregate reporting for disorders of refraction (MOH 735) only
# reliably captures Presbyopia as its own line item at county-Year level.
# The other four conditions are back-calculated from the Presbyopia total
# using DISEASE_CONFIG$khis_condition_share - the share each condition
# contributes to all disorders of refraction combined (Presbyopia 38.6%,
# Myopia 31.8%, Hypermetropia 11.4%, Astigmatism 6.8%, Other 11.4%; sums to
# 100%). Each county-Year condition total is then distributed across the
# tracker's gender / age / reporting-mode strata in proportion to the
# tracker's own within-condition case share, so Method 0 keeps the same
# condition-level granularity as Methods 1/2/3/1b/5.
# -----------------------------------------------------------------------------

cat("\n[6] Loading KHIS aggregate data for triangulation...\n")

khis_aggregate_raw <- fread("disorders of refraction.csv") %>%
  mutate(county = fix_county_names(gsub(" County", "", county))) %>%
  # Keep the KHIS window identical to the tracker's (DISEASE_CONFIG$year_start
  # to year_end). The CSV has data through 2026, a partial year in progress -
  # including it here would put a Method 0 total next to all-zero
  # tracker-based methods for that year, which is not comparable.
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
    # Diagnostic only: what share of all eye-clinic attendance the estimated
    # disorders-of-refraction total accounts for (capped at the county mean
    # when a county-Year ratio exceeds 1, i.e. is not credible).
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
# reporting mode), pooled across all counties/Years. The M&M tracker only has
# a handful of records nationally for this disease (44 in the current pull)
# spread across up to 47 counties x 4 Years x 5 conditions - far too sparse to
# support a county-Year-specific split. Distributing each county-Year's KHIS
# total using a county-Year-specific tracker proportion would divide by zero
# (no matching tracker stratum) in the vast majority of cells and silently
# drop most of the KHIS total instead of distributing it. Using the pooled
# NATIONAL shape per condition guarantees every KHIS cell has somewhere to
# land, so Method 0's national total reconciles to the KHIS input exactly
# (see khis_reporting_diagnostic below for how sparse the tracker is by
# comparison - that sparsity is the whole reason Method 0 exists).
national_condition_shape <- Optical_Care_raw %>%
  count(gender, `Age years categorical`,age_cat, `M&MCCoD  Reporting Mode`,
        icd_category, name = "national_tracker_n") %>%
  group_by(icd_category) %>%
  mutate(
    condition_national_tracker_total = sum(national_tracker_n),
    proportion                       = safe_div(national_tracker_n, condition_national_tracker_total)
  ) %>%
  ungroup()

# 6d. Distribute each county-Year condition total using that condition's
# national shape (deliberately an inner_join on icd_category only, i.e. a
# per-condition cross-join - every county-Year gets every stratum the
# tracker has ever recorded nationally for that condition).
mtd0_est <- khis_agg_long %>%
  dplyr::select(county, Year, icd_category, KHIS_condition_cases) %>%
  inner_join(national_condition_shape, by = "icd_category", relationship = "many-to-many") %>%
  mutate(estimated_cases = round(KHIS_condition_cases * proportion, 0))

cat("   Method 0 (KHIS Aggregate) triangulation complete\n")
cat("   Method 0 national total (should reconcile to sum of KHIS condition totals):",
    sum(mtd0_est$estimated_cases, na.rm = TRUE), "\n")

# 6e. KHIS reporting-completeness diagnostic (Tracker vs KHIS, by condition/Year)
# Genuine LOCAL tracker counts (not the national shape used for distribution
# above) - this is what shows how sparse the tracker is relative to KHIS.
tracker_county_year_condition <- Optical_Care_raw %>%
  count(Year, county, icd_category, age_cat,name = "Tracker_Total")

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

cat("\n[6b] KHIS reporting-completeness diagnostic (by condition):\n")
print(khis_reporting_diagnostic)

# -----------------------------------------------------------------------------
# 7. CASE ESTIMATION METHODS
# -----------------------------------------------------------------------------

cat("\n[7] Computing case estimates using all methods...\n")

# Helper to aggregate cases
aggregate_cases <- function(df) {
  df %>%
    group_by(county, Year, gender, keph_level_name,
             `Age years categorical`, `M&MCCoD  Reporting Mode`, icd_category,age_cat) %>%
    summarise(cases = sum(number), .groups = "drop") %>%
    mutate(
      `M&MCCoD  Reporting Mode` = case_when(
        `M&MCCoD  Reporting Mode` %in% c("Mortality", "Bid", "Unknown") ~ "Mortality",
        TRUE ~ `M&MCCoD  Reporting Mode`
      )
    )
}

# 7a. Method 1 - Facility weighting
mtd1 <- Optical_Care_raw %>%
  aggregate_cases() %>%
  left_join(
    weightings %>% dplyr::select(county, `Keph level`, weights_by_facility),
    by = c("county", "keph_level_name" = "Keph level")
  ) %>%
  mutate(cases_weighted = round(safe_div(cases, weights_by_facility), 0)) %>%
  group_by(county, gender, `Age years categorical`, Year, `M&MCCoD  Reporting Mode`, icd_category,age_cat) %>%
  summarise(
    cases_total = sum(cases, na.rm = TRUE),
    estimated_cases_total = sum(cases_weighted, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  left_join(population1, by = POP_KEYS)

# 7b. Method 2 - Catchment population
mtd2 <- Optical_Care_raw %>%
  aggregate_cases() %>%
  left_join(
    weightings %>%
      dplyr::select(county, `Keph level`, weight_by_catchment_pop) %>%
      filter(!is.na(weight_by_catchment_pop)),
    by = c("county", "keph_level_name" = "Keph level")
  ) %>%
  mutate(cases_weighted = round(safe_div(cases, weight_by_catchment_pop), 0)) %>%
  group_by(county, gender, `Age years categorical`, Year, `M&MCCoD  Reporting Mode`, icd_category,age_cat) %>%
  summarise(
    cases_total = sum(cases, na.rm = TRUE),
    estimated_cases_total = sum(cases_weighted, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  left_join(population1, by = POP_KEYS)

# 7c. Method 3 - Bed capacity
mtd3 <- Optical_Care_raw %>%
  aggregate_cases() %>%
  left_join(
    weightings %>%
      dplyr::select(county, weght_by_bedcapacity) %>%
      filter(!is.na(weght_by_bedcapacity)),
    by = "county"
  ) %>%
  mutate(cases_weighted = round(safe_div(cases, weght_by_bedcapacity), 0)) %>%
  group_by(county, gender, `Age years categorical`, Year, `M&MCCoD  Reporting Mode`, icd_category,age_cat) %>%
  summarise(
    cases_total = sum(cases, na.rm = TRUE),
    estimated_cases_total = sum(cases_weighted, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  left_join(population1, by = POP_KEYS)

# 7d. Method 1b - Level 4-6 reporting rate
mtd1b <- Optical_Care_raw %>%
  aggregate_cases() %>%
  left_join(
    weightings %>%
      dplyr::select(county, `weights by_level_4_6`) %>%
      filter(!is.na(`weights by_level_4_6`)),
    by = "county"
  ) %>%
  mutate(cases_weighted = round(safe_div(cases, `weights by_level_4_6`), 0)) %>%
  group_by(county, gender, `Age years categorical`, Year, `M&MCCoD  Reporting Mode`, icd_category,age_cat) %>%
  summarise(
    cases_total = sum(cases, na.rm = TRUE),
    estimated_cases_total = sum(cases_weighted, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  left_join(population1, by = POP_KEYS) %>%
  rename(level4_level6_method = estimated_cases_total)

# 7e. Method 5 - MOH 718 reporting rate
mtd5 <- Optical_Care_raw %>%
  aggregate_cases() %>%
  left_join(
    moh_718_rate,
    by = c("Year" = "year", "county")
  ) %>%
  mutate(cases_weighted = round(safe_div(cases, rate1 / 100), 0)) %>%
  group_by(county, gender, `Age years categorical`, Year, `M&MCCoD  Reporting Mode`, icd_category,age_cat) %>%
  summarise(
    cases_total = sum(cases, na.rm = TRUE),
    estimated_cases_total = sum(cases_weighted, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  left_join(population1, by = POP_KEYS) %>%
  rename(MOH_718_reporting_rate = estimated_cases_total)

# 7f. Combine all methods (incl. Method 0 - KHIS Aggregate)
# Method 0's row set (section 6d) deliberately covers every county-Year-
# condition-stratum combination the NATIONAL tracker shape can reach, which
# is broader than what mtd1..mtd5 observed locally (those only have rows for
# cells the tracker actually recorded in that specific county-Year). A
# left_join anchored on mtd1 would silently drop every KHIS-only cell, so
# this uses full_join to keep them - and backfills `pop`/zero-fills the
# tracker-based method columns for the cells that only Method 0 contributes.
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
      dplyr::select(county, Year, gender, `Age years categorical`,age_cat,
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
cat("\n[8] Annual case totals by method:\n")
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
# 7h. AGE-BAND CASE SUMMARY (0-17 years vs 18+ years) - TRACKER-DERIVED
# -----------------------------------------------------------------------------
# Case counts only, split on the exact `Age years` field (age_cat) - no
# population denominator is needed for a raw case count, which sidesteps the
# 5-year-band population limitation entirely (see the note above
# morbidity_cases: population can only be split down to `Age years
# categorical` bands like "15-19", not down to an exact 18-year cut).
# cases_total here is ALL reporting modes (Morbidity + Mortality); the
# Morbidity-only ("cases") vs Mortality-only ("deaths") split used elsewhere
# in this script is reproduced below for consistency with Annual_Totals.

cat("\n[8b] Age-band case summary (0-17 years vs 18+ years, tracker-derived, exact age)...\n")

age_band_summary <- combined_data %>%
  filter(!is.na(age_cat)) %>%
  mutate(
    cases_unadjusted_m = if_else(`M&MCCoD  Reporting Mode` == "Morbidity", cases_total, 0L),
    deaths_unadjusted_m = if_else(`M&MCCoD  Reporting Mode` == "Mortality", cases_total, 0L),
    method0_cases_m = if_else(`M&MCCoD  Reporting Mode` == "Morbidity", method0_cases, 0),
    method1_cases_m = if_else(`M&MCCoD  Reporting Mode` == "Morbidity", estimated_cases_total, 0),
    method2_cases_m = if_else(`M&MCCoD  Reporting Mode` == "Morbidity", mtd2, 0),
    method3_cases_m = if_else(`M&MCCoD  Reporting Mode` == "Morbidity", mtd3, 0),
    method1b_cases_m = if_else(`M&MCCoD  Reporting Mode` == "Morbidity", level4_level6_method, 0),
    method5_cases_m = if_else(`M&MCCoD  Reporting Mode` == "Morbidity", MOH_718_reporting_rate, 0)
  ) %>%
  group_by(Year, age_cat) %>%
  summarise(
    cases_unadjusted = sum(cases_unadjusted_m, na.rm = TRUE),
    cases_method0 = sum(method0_cases_m, na.rm = TRUE),
    cases_method1 = sum(method1_cases_m, na.rm = TRUE),
    cases_method2 = sum(method2_cases_m, na.rm = TRUE),
    cases_method3 = sum(method3_cases_m, na.rm = TRUE),
    cases_method1b = sum(method1b_cases_m, na.rm = TRUE),
    cases_method5 = sum(method5_cases_m, na.rm = TRUE),
    deaths_unadjusted = sum(deaths_unadjusted_m, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  arrange(Year, age_cat)

age_band_totals <- age_band_summary %>%
  group_by(age_cat) %>%
  summarise(
    Cases_Unadjusted_total = sum(cases_unadjusted, na.rm = TRUE),
    Cases_Method0_KHIS_total = sum(cases_method0, na.rm = TRUE),
    Cases_Method1_total = sum(cases_method1, na.rm = TRUE),
    Cases_Method2_total = sum(cases_method2, na.rm = TRUE),
    Cases_Method3_total = sum(cases_method3, na.rm = TRUE),
    Cases_Method1b_total = sum(cases_method1b, na.rm = TRUE),
    Cases_Method5_total = sum(cases_method5, na.rm = TRUE),
    Deaths_Unadjusted_total = sum(deaths_unadjusted, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(
    `Share_of_Cases_Unadjusted_(%)` = round(Cases_Unadjusted_total / sum(Cases_Unadjusted_total) * 100, 1),
    `Share_of_Cases_Method0_KHIS_(%)` = round(Cases_Method0_KHIS_total / sum(Cases_Method0_KHIS_total) * 100, 1)
  )

cat("\nAge-band totals (0-17 years vs 18+ years, exact `Age years` cut), study period ",
    DISEASE_CONFIG$year_start, "-", DISEASE_CONFIG$year_end, ":\n", sep = "")
print(age_band_totals)

# -----------------------------------------------------------------------------
# 8. ICD CATEGORY-SPECIFIC SUMMARY
# -----------------------------------------------------------------------------

cat("\n[9] Generating ICD category-specific summary...\n")

icd_category_summary <- Optical_Care_raw %>%
  group_by(icd_category, Year,age_cat) %>%
  summarise(
    Records = n(),
    Morbidity = sum(`M&MCCoD  Reporting Mode` == "Morbidity"),
    Mortality = sum(`M&MCCoD  Reporting Mode` == "Mortality"),
    .groups = "drop"
  )

cat("\nICD category summary:\n")
print(icd_category_summary)

# -----------------------------------------------------------------------------
# 9. MORBIDITY ANALYSIS (YLD) WITH RATES - OVERALL (all conditions combined)
# -----------------------------------------------------------------------------

cat("\n[10] Computing morbidity (YLD) with rates...\n")

# Case numerators only - population comes from population_grid (right-anchor
# below), not from combined_data's own row-space, which is patchy wherever
# Method 0's national demographic shape (section 6c) didn't touch a given
# county-Year's (gender, age) cell.
# age_cat is deliberately NOT included in this grouping: population_grid
# (the join target two steps below) only has `Age years categorical` (5-year
# bands), not the exact-age age_cat split. A single band like "15-19" can
# contain both "0-17 years" and "18+ years" tracker records, so grouping by
# age_cat here would fan the join out to 2 rows per population_grid row for
# that band, double-counting population_total and every rate/DALY built on
# it. The age_cat case-count split (which needs no population denominator)
# is computed separately below in section 7h, straight off combined_data.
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
    # Prevalence rates (per 100,000)
    prev_unadjusted = round(safe_div(cases_unadjusted, population_total) * 1e5, 3),
    prev_method0 = round(safe_div(method0_cases, population_total) * 1e5, 3),
    prev_method1 = round(safe_div(method1_cases, population_total) * 1e5, 3),
    prev_method2 = round(safe_div(method2_cases, population_total) * 1e5, 3),
    prev_method3 = round(safe_div(method3_cases, population_total) * 1e5, 3),
    prev_method1b = round(safe_div(method1b_cases, population_total) * 1e5, 3),
    prev_method5 = round(safe_div(method5_cases, population_total) * 1e5, 3),
    
    # YLD = Prevalence × Disability Weight (crude counts)
    yld_unadjusted_crude = cases_unadjusted *OPTICAL_CARE_DW,
    yld_method0_crude = method0_cases * OPTICAL_CARE_DW,
    yld_method1_crude = method1_cases *OPTICAL_CARE_DW,
    yld_method2_crude = method2_cases * OPTICAL_CARE_DW,
    yld_method3_crude = method3_cases * OPTICAL_CARE_DW,
    yld_method1b_crude = method1b_cases *OPTICAL_CARE_DW,
    yld_method5_crude = method5_cases * OPTICAL_CARE_DW,
    
    # YLD = Prevalence × Disability Weight (rate-based)
    yld_unadjusted = prev_unadjusted * OPTICAL_CARE_DW,
    yld_method0 = prev_method0 * OPTICAL_CARE_DW,
    yld_method1 = prev_method1 * OPTICAL_CARE_DW,
    yld_method2 = prev_method2 * OPTICAL_CARE_DW,
    yld_method3 = prev_method3 * OPTICAL_CARE_DW,
    yld_method1b = prev_method1b * OPTICAL_CARE_DW,
    yld_method5 = prev_method5 * OPTICAL_CARE_DW
  )

# -----------------------------------------------------------------------------
# 9b. MORBIDITY ANALYSIS (YLD) WITH RATES - BY CONDITION
# -----------------------------------------------------------------------------

cat("\n[10b] Computing morbidity (YLD) with rates, by condition...\n")

morbidity_cases_by_condition <- combined_data %>%
  filter(`M&MCCoD  Reporting Mode` == "Morbidity") %>%
  group_by(county, Year, gender, `Age years categorical`, icd_category) %>%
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

morbidity_data_by_condition <- population_grid_by_condition %>%
  left_join(morbidity_cases_by_condition,
            by = c("county", "Year", "gender", "Age years categorical", "icd_category")) %>%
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
    
    yld_unadjusted_crude = cases_unadjusted * OPTICAL_CARE_DW,
    yld_method0_crude = method0_cases * OPTICAL_CARE_DW,
    yld_method1_crude = method1_cases * OPTICAL_CARE_DW,
    yld_method2_crude = method2_cases * OPTICAL_CARE_DW,
    yld_method3_crude = method3_cases * OPTICAL_CARE_DW,
    yld_method1b_crude = method1b_cases * OPTICAL_CARE_DW,
    yld_method5_crude = method5_cases * OPTICAL_CARE_DW,
    
    yld_unadjusted = prev_unadjusted * OPTICAL_CARE_DW,
    yld_method0 = prev_method0 * OPTICAL_CARE_DW,
    yld_method1 = prev_method1 * OPTICAL_CARE_DW,
    yld_method2 = prev_method2 * OPTICAL_CARE_DW,
    yld_method3 = prev_method3 * OPTICAL_CARE_DW,
    yld_method1b = prev_method1b * OPTICAL_CARE_DW,
    yld_method5 = prev_method5 * OPTICAL_CARE_DW
  )

# -----------------------------------------------------------------------------
# 10. MORTALITY ANALYSIS (YLL) WITH RATES - OVERALL (all conditions combined)
# -----------------------------------------------------------------------------

cat("\n[11] Computing mortality (YLL) with rates...\n")

# Life expectancy lookup (per county/gender/age/Year) - kept separate from
# the population denominator, which now comes from population_grid.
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
    # YLL = Deaths × Life Expectancy (crude)
    yll_unadjusted_crude = deaths_unadjusted * life_expectancy,
    yll_method0_crude = deaths_method0 * life_expectancy,
    yll_method1_crude = deaths_method1 * life_expectancy,
    yll_method2_crude = deaths_method2 * life_expectancy,
    yll_method3_crude = deaths_method3 * life_expectancy,
    yll_method1b_crude = deaths_method1b * life_expectancy,
    yll_method5_crude = deaths_method5 * life_expectancy,
    
    # YLL = Deaths × Life Expectancy (rate-based)
    yll_unadjusted = safe_div(deaths_unadjusted, population_total) * 1e5 * life_expectancy,
    yll_method0 = safe_div(deaths_method0, population_total) * 1e5 * life_expectancy,
    yll_method1 = safe_div(deaths_method1, population_total) * 1e5 * life_expectancy,
    yll_method2 = safe_div(deaths_method2, population_total) * 1e5 * life_expectancy,
    yll_method3 = safe_div(deaths_method3, population_total) * 1e5 * life_expectancy,
    yll_method1b = safe_div(deaths_method1b, population_total) * 1e5 * life_expectancy,
    yll_method5 = safe_div(deaths_method5, population_total) * 1e5 * life_expectancy
  ) %>%
  # population_total is already carried by morbidity_data - drop here to
  # avoid a .x/.y collision when the two are full_joined in section 11.
  dplyr::select(-population_total)

# -----------------------------------------------------------------------------
# 10b. MORTALITY ANALYSIS (YLL) WITH RATES - BY CONDITION
# -----------------------------------------------------------------------------

cat("\n[11b] Computing mortality (YLL) with rates, by condition...\n")

mortality_cases_by_condition <- combined_data %>%
  filter(`M&MCCoD  Reporting Mode` == "Mortality") %>%
  group_by(county, Year, gender, `Age years categorical`, icd_category) %>%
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

mortality_data_by_condition <- population_grid_by_condition %>%
  left_join(mortality_cases_by_condition,
            by = c("county", "Year", "gender", "Age years categorical", "icd_category")) %>%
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
  dplyr::select(-population_total)

# -----------------------------------------------------------------------------
# 11. COMPLETE Optical Care DATAFRAME (DALYs) - OVERALL
# -----------------------------------------------------------------------------

cat("\n[12] Building complete Optical Care dataframe with DALYs...\n")

Optical_Care_complete <- morbidity_data %>%
  full_join(
    mortality_data,
    by = c("county", "Year", "gender", "Age years categorical")
  ) %>%
  mutate(
    # Replace NAs with zeros
    across(where(is.numeric), ~ replace_na(.x, 0)),
    
    # Crude DALYs (YLL_crude + YLD_crude)
    dalys_unadjusted_crude = yll_unadjusted_crude + yld_unadjusted_crude,
    dalys_method0_crude = yll_method0_crude + yld_method0_crude,
    dalys_method1_crude = yll_method1_crude + yld_method1_crude,
    dalys_method2_crude = yll_method2_crude + yld_method2_crude,
    dalys_method3_crude = yll_method3_crude + yld_method3_crude,
    dalys_method1b_crude = yll_method1b_crude + yld_method1b_crude,
    dalys_method5_crude = yll_method5_crude + yld_method5_crude,
    
    # Rate-based DALYs (YLL_rate + YLD_rate)
    dalys_unadjusted = yll_unadjusted + yld_unadjusted,
    dalys_method0 = yll_method0 + yld_method0,
    dalys_method1 = yll_method1 + yld_method1,
    dalys_method2 = yll_method2 + yld_method2,
    dalys_method3 = yll_method3 + yld_method3,
    dalys_method1b = yll_method1b + yld_method1b,
    dalys_method5 = yll_method5 + yld_method5,
    
    # DALY rates (per 100,000) - already rate-based
    daly_rate_unadjusted = dalys_unadjusted,
    daly_rate_method0 = dalys_method0,
    daly_rate_method1 = dalys_method1,
    daly_rate_method2 = dalys_method2,
    daly_rate_method3 = dalys_method3,
    daly_rate_method1b = dalys_method1b,
    daly_rate_method5 = dalys_method5
  ) %>%
  filter(!is.na(county))

cat("   Complete dataset rows:", nrow(Optical_Care_complete), "\n")

# -----------------------------------------------------------------------------
# 11b. COMPLETE Optical Care DATAFRAME (DALYs) - BY CONDITION
# -----------------------------------------------------------------------------

cat("\n[12b] Building complete Optical Care dataframe with DALYs, by condition...\n")

Optical_Care_by_condition <- morbidity_data_by_condition %>%
  full_join(
    mortality_data_by_condition,
    by = c("county", "Year", "gender", "Age years categorical", "icd_category")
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

cat("   Complete by-condition dataset rows:", nrow(Optical_Care_by_condition), "\n")

# -----------------------------------------------------------------------------
# 12. NATIONAL SUMMARY WITH RATE-BASED DALYs - OVERALL
# -----------------------------------------------------------------------------

cat("\n[13] Generating national summary with rate-based DALYs...\n")

national_summary <- Optical_Care_complete %>%
  filter(!is.na(gender), !is.na(`Age years categorical`)) %>%
  group_by(Year, gender, `Age years categorical`) %>%
  summarise(
    # Population
    population_total = sum(population_total, na.rm = TRUE),
    
    # Cases
    cases_unadjusted = sum(cases_unadjusted, na.rm = TRUE),
    cases_method0 = sum(method0_cases, na.rm = TRUE),
    cases_method1 = sum(method1_cases, na.rm = TRUE),
    cases_method2 = sum(method2_cases, na.rm = TRUE),
    cases_method3 = sum(method3_cases, na.rm = TRUE),
    cases_method1b = sum(method1b_cases, na.rm = TRUE),
    cases_method5 = sum(method5_cases, na.rm = TRUE),
    
    # Prevalence rates
    prev_unadjusted = round(safe_div(cases_unadjusted, population_total) * 1e5, 3),
    prev_method0 = round(safe_div(cases_method0, population_total) * 1e5, 3),
    prev_method1 = round(safe_div(cases_method1, population_total) * 1e5, 3),
    prev_method2 = round(safe_div(cases_method2, population_total) * 1e5, 3),
    prev_method3 = round(safe_div(cases_method3, population_total) * 1e5, 3),
    prev_method1b = round(safe_div(cases_method1b, population_total) * 1e5, 3),
    prev_method5 = round(safe_div(cases_method5, population_total) * 1e5, 3),
    
    # Deaths
    deaths_unadjusted = sum(deaths_unadjusted, na.rm = TRUE),
    deaths_method0 = sum(deaths_method0, na.rm = TRUE),
    deaths_method1 = sum(deaths_method1, na.rm = TRUE),
    deaths_method2 = sum(deaths_method2, na.rm = TRUE),
    deaths_method3 = sum(deaths_method3, na.rm = TRUE),
    deaths_method1b = sum(deaths_method1b, na.rm = TRUE),
    deaths_method5 = sum(deaths_method5, na.rm = TRUE),
    
    # Crude YLD
    yld_unadjusted_crude = sum(yld_unadjusted_crude, na.rm = TRUE),
    yld_method0_crude = sum(yld_method0_crude, na.rm = TRUE),
    yld_method1_crude = sum(yld_method1_crude, na.rm = TRUE),
    yld_method2_crude = sum(yld_method2_crude, na.rm = TRUE),
    yld_method3_crude = sum(yld_method3_crude, na.rm = TRUE),
    yld_method1b_crude = sum(yld_method1b_crude, na.rm = TRUE),
    yld_method5_crude = sum(yld_method5_crude, na.rm = TRUE),
    
    # Rate-based YLD
    yld_unadjusted = sum(yld_unadjusted, na.rm = TRUE),
    yld_method0 = sum(yld_method0, na.rm = TRUE),
    yld_method1 = sum(yld_method1, na.rm = TRUE),
    yld_method2 = sum(yld_method2, na.rm = TRUE),
    yld_method3 = sum(yld_method3, na.rm = TRUE),
    yld_method1b = sum(yld_method1b, na.rm = TRUE),
    yld_method5 = sum(yld_method5, na.rm = TRUE),
    
    # Crude YLL
    yll_unadjusted_crude = sum(yll_unadjusted_crude, na.rm = TRUE),
    yll_method0_crude = sum(yll_method0_crude, na.rm = TRUE),
    yll_method1_crude = sum(yll_method1_crude, na.rm = TRUE),
    yll_method2_crude = sum(yll_method2_crude, na.rm = TRUE),
    yll_method3_crude = sum(yll_method3_crude, na.rm = TRUE),
    yll_method1b_crude = sum(yll_method1b_crude, na.rm = TRUE),
    yll_method5_crude = sum(yll_method5_crude, na.rm = TRUE),
    
    # Rate-based YLL
    yll_unadjusted = sum(yll_unadjusted, na.rm = TRUE),
    yll_method0 = sum(yll_method0, na.rm = TRUE),
    yll_method1 = sum(yll_method1, na.rm = TRUE),
    yll_method2 = sum(yll_method2, na.rm = TRUE),
    yll_method3 = sum(yll_method3, na.rm = TRUE),
    yll_method1b = sum(yll_method1b, na.rm = TRUE),
    yll_method5 = sum(yll_method5, na.rm = TRUE),
    
    # Crude DALYs
    dalys_unadjusted_crude = sum(dalys_unadjusted_crude, na.rm = TRUE),
    dalys_method0_crude = sum(dalys_method0_crude, na.rm = TRUE),
    dalys_method1_crude = sum(dalys_method1_crude, na.rm = TRUE),
    dalys_method2_crude = sum(dalys_method2_crude, na.rm = TRUE),
    dalys_method3_crude = sum(dalys_method3_crude, na.rm = TRUE),
    dalys_method1b_crude = sum(dalys_method1b_crude, na.rm = TRUE),
    dalys_method5_crude = sum(dalys_method5_crude, na.rm = TRUE),
    
    # Rate-based DALYs
    dalys_unadjusted = sum(dalys_unadjusted, na.rm = TRUE),
    dalys_method0 = sum(dalys_method0, na.rm = TRUE),
    dalys_method1 = sum(dalys_method1, na.rm = TRUE),
    dalys_method2 = sum(dalys_method2, na.rm = TRUE),
    dalys_method3 = sum(dalys_method3, na.rm = TRUE),
    dalys_method1b = sum(dalys_method1b, na.rm = TRUE),
    dalys_method5 = sum(dalys_method5, na.rm = TRUE),
    
    # DALY rates (per 100,000)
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
# 12b. NATIONAL SUMMARY WITH RATE-BASED DALYs - BY CONDITION
# -----------------------------------------------------------------------------

cat("\n[13b] Generating national summary with rate-based DALYs, by condition...\n")

national_summary_by_condition <- Optical_Care_by_condition %>%
  filter(!is.na(gender), !is.na(`Age years categorical`)) %>%
  group_by(Year, gender, `Age years categorical`, icd_category) %>%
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
    prev_method1 = round(safe_div(cases_method1, population_total) * 1e5, 3),
    prev_method2 = round(safe_div(cases_method2, population_total) * 1e5, 3),
    prev_method3 = round(safe_div(cases_method3, population_total) * 1e5, 3),
    prev_method1b = round(safe_div(cases_method1b, population_total) * 1e5, 3),
    prev_method5 = round(safe_div(cases_method5, population_total) * 1e5, 3),
    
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

cat("\n[14] Computing annual totals with rate-based DALYs...\n")

annual_totals <- national_summary %>%
  group_by(Year) %>%
  summarise(
    # Cases
    cases_unadjusted = sum(cases_unadjusted),
    cases_method0 = sum(cases_method0),
    cases_method1 = sum(cases_method1),
    cases_method2 = sum(cases_method2),
    cases_method3 = sum(cases_method3),
    cases_method1b = sum(cases_method1b),
    cases_method5 = sum(cases_method5),
    
    # Deaths
    deaths_unadjusted = sum(deaths_unadjusted),
    deaths_method0 = sum(deaths_method0),
    deaths_method1 = sum(deaths_method1),
    deaths_method2 = sum(deaths_method2),
    deaths_method3 = sum(deaths_method3),
    deaths_method1b = sum(deaths_method1b),
    deaths_method5 = sum(deaths_method5),
    
    # Crude DALYs
    dalys_unadjusted_crude = round(sum(dalys_unadjusted_crude), 2),
    dalys_method0_crude = round(sum(dalys_method0_crude), 2),
    dalys_method1_crude = round(sum(dalys_method1_crude), 2),
    dalys_method2_crude = round(sum(dalys_method2_crude), 2),
    dalys_method3_crude = round(sum(dalys_method3_crude), 2),
    dalys_method1b_crude = round(sum(dalys_method1b_crude), 2),
    dalys_method5_crude = round(sum(dalys_method5_crude), 2),
    
    # Rate-based DALYs
    dalys_unadjusted = round(sum(dalys_unadjusted), 2),
    dalys_method0 = round(sum(dalys_method0), 2),
    dalys_method1 = round(sum(dalys_method1), 2),
    dalys_method2 = round(sum(dalys_method2), 2),
    dalys_method3 = round(sum(dalys_method3), 2),
    dalys_method1b = round(sum(dalys_method1b), 2),
    dalys_method5 = round(sum(dalys_method5), 2),
    
    # DALY rates (per 100,000)
    daly_rate_unadjusted = round(sum(daly_rate_unadjusted), 2),
    daly_rate_method0 = round(sum(daly_rate_method0), 2),
    daly_rate_method1 = round(sum(daly_rate_method1), 2),
    daly_rate_method2 = round(sum(daly_rate_method2), 2),
    daly_rate_method3 = round(sum(daly_rate_method3), 2),
    daly_rate_method1b = round(sum(daly_rate_method1b), 2),
    daly_rate_method5 = round(sum(daly_rate_method5), 2),
    
    .groups = "drop"
  ) %>%
  # Population comes from the authoritative POPULATION_BY_YEAR reference, not
  # from summing national_summary's population_total - Method 0's row-space
  # (section 6) is patchy across (gender, age) cells, so a naive sum would
  # over/undercount true annual population (see section 4 note).
  left_join(POPULATION_BY_YEAR, by = "Year") %>%
  mutate(
    # Add clear labels for rate-based columns
    `DALYs_Unadjusted_per100k` = daly_rate_unadjusted,
    `DALYs_Method0_per100k` = daly_rate_method0,
    `DALYs_Method1_per100k` = daly_rate_method1,
    `DALYs_Method2_per100k` = daly_rate_method2,
    `DALYs_Method3_per100k` = daly_rate_method3,
    `DALYs_Method1b_per100k` = daly_rate_method1b,
    `DALYs_Method5_per100k` = daly_rate_method5
  ) %>%
  relocate(population, .after = Year)

cat("\n=== Optical Care Annual Totals ===\n")
print(annual_totals)

# -----------------------------------------------------------------------------
# 13b. ANNUAL TOTALS WITH RATE-BASED DALYs - BY CONDITION
# -----------------------------------------------------------------------------

cat("\n[14b] Computing annual totals with rate-based DALYs, by condition...\n")

annual_totals_by_condition <- national_summary_by_condition %>%
  group_by(Year, icd_category) %>%
  summarise(
    population = sum(population_total),
    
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
  arrange(Year, desc(dalys_unadjusted))

cat("\n=== Optical Care Annual Totals by Condition ===\n")
print(annual_totals_by_condition)

# -----------------------------------------------------------------------------
# 14. SUMMARY STATISTICS WITH 95% CI AND RATE-BASED DALYs - OVERALL
# -----------------------------------------------------------------------------

cat("\n[15] Computing summary statistics with 95% CI and rate-based DALYs...\n")

# Total population - the authoritative reference (section 4), not a sum off
# Optical_Care_complete. The two are now numerically equal (both anchored on
# the same complete population_grid), but TOTAL_STUDY_POPULATION is used
# directly so this figure stays correct even if Optical_Care_complete's row
# space changes upstream.
total_population <- TOTAL_STUDY_POPULATION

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
  compute_method_summary(Optical_Care_complete,
                         "cases_unadjusted", "deaths_unadjusted",
                         "yld_unadjusted", "yll_unadjusted",
                         "dalys_unadjusted", "daly_rate_unadjusted",
                         "Unadjusted"),
  compute_method_summary(Optical_Care_complete,
                         "method0_cases", "deaths_method0",
                         "yld_method0", "yll_method0",
                         "dalys_method0", "daly_rate_method0",
                         "Method 0 (KHIS Aggregate)"),
  compute_method_summary(Optical_Care_complete,
                         "method1_cases", "deaths_method1",
                         "yld_method1", "yll_method1",
                         "dalys_method1", "daly_rate_method1",
                         "Method 1 (Facility)"),
  compute_method_summary(Optical_Care_complete,
                         "method2_cases", "deaths_method2",
                         "yld_method2", "yll_method2",
                         "dalys_method2", "daly_rate_method2",
                         "Method 2 (Catchment)"),
  compute_method_summary(Optical_Care_complete,
                         "method3_cases", "deaths_method3",
                         "yld_method3", "yll_method3",
                         "dalys_method3", "daly_rate_method3",
                         "Method 3 (Bed Capacity)"),
  compute_method_summary(Optical_Care_complete,
                         "method1b_cases", "deaths_method1b",
                         "yld_method1b", "yll_method1b",
                         "dalys_method1b", "daly_rate_method1b",
                         "Method 1b (Level 4-6)"),
  compute_method_summary(Optical_Care_complete,
                         "method5_cases", "deaths_method5",
                         "yld_method5", "yll_method5",
                         "dalys_method5", "daly_rate_method5",
                         "Method 5 (MOH 718)")
)

# -----------------------------------------------------------------------------
# 14b. SUMMARY STATISTICS WITH 95% CI, BY CONDITION AND METHOD
# -----------------------------------------------------------------------------

cat("\n[15b] Computing summary statistics with 95% CI, by condition and method...\n")

#' Compute the full method summary table for a single icd_category. Rates use
#' the SAME overall total_population as the denominator (prevalence of a
#' single condition is cases-of-that-condition / whole population, not a
#' condition-specific population share).
compute_method_summary_by_icd <- function(icd_val) {
  icd_data <- Optical_Care_by_condition %>% filter(icd_category == icd_val)
  
  bind_rows(
    compute_method_summary(icd_data, "cases_unadjusted", "deaths_unadjusted",
                           "yld_unadjusted", "yll_unadjusted", "dalys_unadjusted",
                           "daly_rate_unadjusted", "Unadjusted"),
    compute_method_summary(icd_data, "method0_cases", "deaths_method0",
                           "yld_method0", "yll_method0", "dalys_method0",
                           "daly_rate_method0", "Method 0 (KHIS Aggregate)"),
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

icd_categories_list <- Optical_Care_by_condition |>
  distinct(icd_category) |>
  pull(icd_category)

summary_by_method_icd <- map_dfr(icd_categories_list, compute_method_summary_by_icd)

cat("   ICD categories summarised:", paste(icd_categories_list, collapse = ", "), "\n")

# -----------------------------------------------------------------------------
# 15. AGE-STANDARDIZED RATES
# -----------------------------------------------------------------------------

cat("\n[16] Computing age-standardized rates...\n")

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
  Unadjusted = compute_asr_all_methods(Optical_Care_complete,
                                       "cases_unadjusted", "deaths_unadjusted",
                                       "population_total"),
  Method0 = compute_asr_all_methods(Optical_Care_complete,
                                    "method0_cases", "deaths_method0",
                                    "population_total"),
  Method1 = compute_asr_all_methods(Optical_Care_complete,
                                    "method1_cases", "deaths_method1",
                                    "population_total"),
  Method2 = compute_asr_all_methods(Optical_Care_complete,
                                    "method2_cases", "deaths_method2",
                                    "population_total"),
  Method3 = compute_asr_all_methods(Optical_Care_complete,
                                    "method3_cases", "deaths_method3",
                                    "population_total"),
  Method1b = compute_asr_all_methods(Optical_Care_complete,
                                     "method1b_cases", "deaths_method1b",
                                     "population_total"),
  Method5 = compute_asr_all_methods(Optical_Care_complete,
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
# 16. RATE-BASED DALY SUMMARY
# -----------------------------------------------------------------------------

cat("\n[17] Creating rate-based DALY summary...\n")

rate_daly_summary <- Optical_Care_complete %>%
  group_by(Year) %>%
  summarise(
    Population = sum(population_total, na.rm = TRUE),
    `DALY Rate (Unadjusted)` = sum(daly_rate_unadjusted, na.rm = TRUE),
    `DALY Rate (Method 0 KHIS Aggregate)` = sum(daly_rate_method0, na.rm = TRUE),
    `DALY Rate (Method 1)` = sum(daly_rate_method1, na.rm = TRUE),
    `DALY Rate (Method 2)` = sum(daly_rate_method2, na.rm = TRUE),
    `DALY Rate (Method 3)` = sum(daly_rate_method3, na.rm = TRUE),
    `DALY Rate (Method 1b)` = sum(daly_rate_method1b, na.rm = TRUE),
    `DALY Rate (Method 5)` = sum(daly_rate_method5, na.rm = TRUE),
    .groups = "drop"
  )

# -----------------------------------------------------------------------------
# 17. EXPORT TO EXCEL
# -----------------------------------------------------------------------------

cat("\n[18] Exporting results to Excel...\n")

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


Optical_Care_complete<- Optical_Care_complete|>
  mutate(
    `Intervention No`="INTERV-SHA-2026-04-0001"
  )
Optical_Care_by_condition <- Optical_Care_by_condition |>
  mutate(
    `Intervention No`="INTERV-SHA-2026-04-0001"
  )
national_summary<-national_summary|>
  mutate(
    `Intervention No`="INTERV-SHA-2026-04-0001"
  )
national_summary_by_condition <- national_summary_by_condition |>
  mutate(
    `Intervention No`="INTERV-SHA-2026-04-0001"
  )
annual_totals<-annual_totals|>
  mutate(
    `Intervention No`="INTERV-SHA-2026-04-0001"
  )
annual_totals_by_condition <- annual_totals_by_condition |>
  mutate(
    `Intervention No`="INTERV-SHA-2026-04-0001"
  )
summary_by_method<-summary_by_method|>
  mutate(
    `Intervention No`="INTERV-SHA-2026-04-0001"
  )
summary_by_method_icd <- summary_by_method_icd |>
  mutate(
    `Intervention No`="INTERV-SHA-2026-04-0001"
  )
asr_summary<-asr_summary|>
  mutate(
    
  )
rate_daly_summary<-rate_daly_summary|>
  mutate(
    `Intervention No`="INTERV-SHA-2026-04-0001"
  )

icd_category_summary<-icd_category_summary|>
  mutate(
    `Intervention No`="INTERV-SHA-2026-04-0001"
  )

mtd0_est_export <- mtd0_est |>
  dplyr::select(
    Year, county, gender, `Age years categorical`, `M&MCCoD  Reporting Mode`,
    icd_category, national_tracker_n, condition_national_tracker_total, proportion,
    KHIS_Aggregate_condition_total = KHIS_condition_cases,
    `KHIS Aggregate values distributed` = estimated_cases
  ) |>
  mutate(
    `Intervention No`="INTERV-SHA-2026-04-0001"
  )

khis_reporting_diagnostic <- khis_reporting_diagnostic |>
  mutate(
    `Intervention No`="INTERV-SHA-2026-04-0001"
  )

age_band_summary <- age_band_summary |>
  mutate(
    `Intervention No`="INTERV-SHA-2026-04-0001"
  )
age_band_totals <- age_band_totals |>
  mutate(
    `Intervention No`="INTERV-SHA-2026-04-0001"
  )

# 18.1 Main results
write_sheet(wb, "Optical_complete", Optical_Care_complete)
write_sheet(wb, "Optical_complete_by_Condition", Optical_Care_by_condition)
write_sheet(wb, "National_Summary", national_summary)
write_sheet(wb, "National_Summary_by_Condition", national_summary_by_condition)
write_sheet(wb, "Annual_Totals", annual_totals)
write_sheet(wb, "Annual_Totals_by_Condition", annual_totals_by_condition)
write_sheet(wb, "Summary_by_Method", summary_by_method)
write_sheet(wb, "Summary_by_Method_ICD", summary_by_method_icd)
write_sheet(wb, "ASR_Summary", asr_summary)
write_sheet(wb, "Rate_DALY_Summary", rate_daly_summary)

# 18.2 ICD category-specific results
write_sheet(wb, "ICD_Category_Summary", icd_category_summary)

# 18.2b Age-band results (0-17 years vs 18+ years, exact `Age years` cut)
write_sheet(wb, "Age_Band_Summary", age_band_summary)
write_sheet(wb, "Age_Band_Totals", age_band_totals)

# 18.3 County-level summaries
county_summary <- Optical_Care_complete %>%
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
  mutate(
    `Intervention No`="INTERV-SHA-2026-04-0001"
  )

write_sheet(wb, "County_Summary", county_summary)

# 18.4 Method comparison with rates
method_comparison <- Optical_Care_complete %>%
  group_by(Year) %>%
  summarise(
    Population = sum(population_total, na.rm = TRUE),
    `DALYs_Unadjusted` = round(sum(dalys_unadjusted, na.rm = TRUE), 0),
    `DALYs_Method0_KHIS` = round(sum(dalys_method0, na.rm = TRUE), 0),
    `DALYs_Method1` = round(sum(dalys_method1, na.rm = TRUE), 0),
    `DALYs_Method2` = round(sum(dalys_method2, na.rm = TRUE), 0),
    `DALYs_Method3` = round(sum(dalys_method3, na.rm = TRUE), 0),
    `DALYs_Method1b` = round(sum(dalys_method1b, na.rm = TRUE), 0),
    `DALYs_Method5` = round(sum(dalys_method5, na.rm = TRUE), 0),
    `DALY_Rate_Unadjusted` = round(sum(daly_rate_unadjusted, na.rm = TRUE), 2),
    `DALY_Rate_Method0_KHIS` = round(sum(daly_rate_method0, na.rm = TRUE), 2),
    `DALY_Rate_Method1` = round(sum(daly_rate_method1, na.rm = TRUE), 2),
    `DALY_Rate_Method2` = round(sum(daly_rate_method2, na.rm = TRUE), 2),
    `DALY_Rate_Method3` = round(sum(daly_rate_method3, na.rm = TRUE), 2),
    `DALY_Rate_Method1b` = round(sum(daly_rate_method1b, na.rm = TRUE), 2),
    `DALY_Rate_Method5` = round(sum(daly_rate_method5, na.rm = TRUE), 2),
    .groups = "drop"
  )|>
  mutate(
    `Intervention No`="INTERV-SHA-2026-04-0001"
  )

write_sheet(wb, "Method_Comparison", method_comparison)

# 18.5 KHIS triangulation results
write_sheet(wb, "KHIS_Triangulation_data", mtd0_est_export)
write_sheet(wb, "KHIS_Reporting_Diagnostic", khis_reporting_diagnostic)

# 18.6 Metadata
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
    "KHIS Condition Shares (Method 0)",
    "YLD Formula (Crude)",
    "YLL Formula (Crude)",
    "DALYs Formula (Crude)",
    "YLD Formula (Rate-based)",
    "YLL Formula (Rate-based)",
    "DALYs Formula (Rate-based)",
    "CI Method",
    "PAF Method",
    "Standardization",
    "Population Fix Note",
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
    "DHIS2 M&M Tracker + KHIS Aggregate (MOH 735 Presbyopia, MOH 717 Eye Clinic Attendance)",
    paste(DISEASE_CONFIG$methods, collapse = ", "),
    paste(DISEASE_CONFIG$icd_categories, collapse = ", "),
    paste(paste0(names(DISEASE_CONFIG$khis_condition_share), "=",
                 DISEASE_CONFIG$khis_condition_share), collapse = ", "),
    paste0("Cases × Disability Weight (", DISEASE_CONFIG$dw, ")"),
    "Deaths × Life Expectancy (KNBS)",
    "YLL + YLD (Crude counts)",
    paste0("Prevalence (per 100,000) × Disability Weight (", DISEASE_CONFIG$dw, ")"),
    "Death Rate (per 100,000) × Life Expectancy",
    "YLL Rate + YLD Rate (per 100,000)",
    "Exact Mid-P Poisson (95% CI)",
    "Levin's Formula: P(RR-1)/[P(RR-1)+1]",
    "Direct Age-Standardization (population reference)",
    "Population denominators are right-anchored on a complete (county x Year x gender x age) grid built from the population lookup, independent of which case-estimation rows Method 0/1/2/3/1b/5 happen to produce - see script header",
    format(Sys.Date(), "%d %B %Y"),
    as.character(getRversion()),
    ifelse(.Platform$OS.type == "windows", "Windows", "Unix/Linux")
  )
)

write_sheet(wb, "Metadata", metadata)

# 18.7 Save workbook
saveWorkbook(wb, file = OUTPUT_FILE, overwrite = TRUE)
cat("\n✅ Excel file saved:\n  ", normalizePath(OUTPUT_FILE))

# -----------------------------------------------------------------------------
# 18. CONSOLE OUTPUT SUMMARY
# -----------------------------------------------------------------------------

cat("\n", rep("=", 100), "\n", sep = "")
cat("Optical Care - Level 6 Facilities Package - BURDEN OF DISEASE - FINAL SUMMARY\n")
cat(rep("=", 100), "\n\n", sep = "")

# Key findings
cat("📊 KEY FINDINGS:\n")
cat("  Disease:", DISEASE_CONFIG$label, "\n")
cat("  ICD-11:", DISEASE_CONFIG$icd11, "\n")
cat("  Disability Weight:", DISEASE_CONFIG$dw, "\n")
cat("  Total Records:", nrow(Optical_Care_raw), "\n")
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

# DALYs by condition - Latest Year
cat("\n📊 DALYs BY CONDITION (Unadjusted, ", latest_year, "):\n", sep = "")
annual_totals_by_condition %>%
  filter(Year == latest_year) %>%
  dplyr::select(icd_category, dalys_unadjusted, dalys_method0, daly_rate_unadjusted) %>%
  arrange(desc(dalys_unadjusted)) %>%
  print()

cat("\n📁 OUTPUT FILES:\n")
cat("  ", normalizePath(OUTPUT_FILE), "\n\n")
cat("  Excel Sheets:\n")
cat("    ✓ Optical_complete - Full dataset with rates (all conditions combined)\n")
cat("    ✓ Optical_complete_by_Condition - Full dataset with rates, per condition\n")
cat("    ✓ National_Summary - National stratified results\n")
cat("    ✓ National_Summary_by_Condition - National stratified results, per condition\n")
cat("    ✓ Annual_Totals - Yearly summary with rates\n")
cat("    ✓ Annual_Totals_by_Condition - Yearly summary with rates, per condition\n")
cat("    ✓ Summary_by_Method - Methods comparison with CI and rates\n")
cat("    ✓ Summary_by_Method_ICD - Methods comparison with CI and rates, per condition\n")
cat("    ✓ ASR_Summary - Age-standardized rates\n")
cat("    ✓ Rate_DALY_Summary - Rate-based DALY summary\n")
cat("    ✓ ICD_Category_Summary - ICD-11 category breakdown\n")
cat("    ✓ Age_Band_Summary - cases by Year x age band (0-17 years / 18+ years, exact `Age years` cut)\n")
cat("    ✓ Age_Band_Totals - study-period totals by age band, all methods\n")
cat("    ✓ County_Summary - County-level results\n")
cat("    ✓ Method_Comparison - Yearly method comparison with rates\n")
cat("    ✓ KHIS_Triangulation_data - Method 0 KHIS Aggregate distribution\n")
cat("    ✓ KHIS_Reporting_Diagnostic - Tracker vs KHIS completeness, by condition\n")
cat("    ✓ Metadata - Analysis documentation\n")

cat("\n", rep("=", 100), "\n", sep = "")
cat("✅ ANALYSIS COMPLETE - ", format(Sys.time(), "%Y-%m-%d %H:%M:%S"), "\n")
cat(rep("=", 100), "\n", sep = "")

# -----------------------------------------------------------------------------
# 19. OPTIONAL: INTERACTIVE VIEW
# -----------------------------------------------------------------------------

if (interactive()) {
  cat("\n🔍 Interactive view available:\n")
  View(Optical_Care_complete)
  View(Optical_Care_by_condition)
  View(national_summary)
  View(summary_by_method)
  View(summary_by_method_icd)
  View(rate_daly_summary)
  View(county_summary)
  View(icd_category_summary)
}

# -----------------------------------------------------------------------------
# 20. SAVE R ENVIRONMENT (Optional)
# -----------------------------------------------------------------------------

# Uncomment to save workspace
# save.image(file.path(OUTPUT_CONFIG$dir,
#                      paste0("Optical Care_Workspace_", OUTPUT_CONFIG$date_stamp, ".RData")))

# =============================================================================
# END OF ANALYSIS - Optical Care BURDEN OF DISEASE
# =============================================================================

