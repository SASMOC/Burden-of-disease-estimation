## NCD-linked and chronic vision conditions - justification evidence base
## for INTERV-SHA-2026-04-0001 (Review of Optical Tariff and Access Rules -
## Age Limit)

# =============================================================================
# INTERV-SHA-2026-04-0001 BURDEN OF DISEASE ANALYSIS - Justification Conditions
#   Diabetic Retinopathy, Hypertensive Retinopathy, Glaucoma, Cataract,
#   Oculocutaneous Albinism
# =============================================================================
# WHY THIS SCRIPT EXISTS
#   The benefit-package review sheet justifies removing the <=18 optical age
#   limit with four specific claims:
#     1. "Visual impairment burden associated with NCDs (diabetes,
#        hypertension) predominantly affects adults and the elderly."
#     2. "Persons with albinism and those with chronic visual conditions
#        represent high-need, vulnerable groups currently excluded."
#     3. "Expanding to adults aligns with UHC principles and responds to the
#        growing NCD-related visual impairment burden."
#   The companion age-limit script (INTERV-SHA-2026-04-0001 Optical Tariff and
#   Access Rules (Age Limit).R) tests the age split on disorders of refraction
#   (9D00.x) only, because that is the clinical scope inherited from
#   INTERV-NRFH-2026-04-0001. It cannot, by itself, evidence the NCD/albinism
#   claims above, because diabetic/hypertensive retinopathy, glaucoma,
#   cataract and albinism are NOT disorders of refraction. This script
#   estimates burden for the actual conditions named in the justification, so
#   the "growing NCD-related visual impairment burden" claim is quantified
#   from tracker data rather than asserted.
#
# ICD-11 SCOPING - IMPORTANT CORRECTIONS FOUND DURING SCOPING
#   A naive top-level grep (e.g. "9b71" for all Retinopathy, "9c61" for all
#   Glaucoma, "9b10" for all Cataract, "ec23" for all skin-pigmentation
#   genetic disorders) would silently pull in conditions that are NOT part of
#   the NCD/adult-vision-loss story this row is arguing for, and in some
#   cases actively contradict it:
#     - 9b71.3 "Retinopathy of prematurity" (206 tracker records - the
#       SECOND LARGEST bucket under Retinopathy) is a NEONATAL condition.
#       Included by mistake, it would have diluted/reversed the "adults
#       predominantly affected" finding. EXCLUDED.
#     - 9b71.2 Radiation retinopathy, 9b71.4x Paraneoplastic retinopathy,
#       9b71.5 Autoimmune retinopathy are not diabetes/hypertension-linked.
#       EXCLUDED from the Diabetic/Hypertensive Retinopathy count (reported
#       separately as "Other Retinopathy (excluded)" for transparency).
#     - 9c61.4x "Developmental glaucoma" is congenital/paediatric glaucoma.
#       EXCLUDED from Glaucoma.
#     - 9b10.1x "Infantile or juvenile cataract" is paediatric. EXCLUDED
#       from Cataract.
#     - Under ec23 (genetic skin-pigmentation disorders), only ec23.2x is
#       actually "Oculocutaneous albinism" (the form causing photophobia /
#       nystagmus / reduced acuity referenced by the justification). ec23.1
#       is "Syndromic hypermelanosis or lentiginosis" - HYPERpigmentation,
#       the OPPOSITE condition to albinism. ec23.0/.y/.z are unspecified
#       generic pigmentation-disorder codes, not albinism specifically.
#       Only ec23.2x is counted as Albinism-related visual impairment.
#   See CONDITIONS (section 2) for the exact include/exclude regex per
#   condition, and section 5 for the exclusion counts actually observed in
#   the tracker.
#
# DISABILITY WEIGHT
#   The M&M tracker does not record visual-acuity severity (mild/moderate/
#   severe/blind), so a condition- or severity-specific DALY weight cannot be
#   derived from this data source. A single representative weight -
#   GBD 2019 "Moderate distance vision impairment" (DW = 0.031) - is applied
#   uniformly across all five conditions below as a documented PROXY
#   assumption. This is a modelling simplification, not a measured value; if
#   condition-specific or severity-stratified DALY weights are available
#   (e.g. from RAAB survey data or GBD cause-specific vision-loss envelopes),
#   they should replace CONDITION_DW below and the analysis re-run.
# RELATIVE RISK (RR) FOR MORTALITY: 1.0 - none of these conditions carry an
#   independent excess-mortality pathway in GBD 2019, consistent with the
#   RR used for disorders of refraction elsewhere in this project.
#
# NO KHIS AGGREGATE / METHOD 0
#   Unlike disorders of refraction (MOH 735 reports Presbyopia as a named
#   line item), KHIS aggregate reporting does not break eye-clinic
#   attendance down by these specific conditions - "eye_clinic_data.csv"
#   only carries a total "Eye Clinic Attendance" and an undifferentiated
#   "Other Eye Conditions" bucket, not per-condition totals. There is
#   therefore no basis for a Method 0 (KHIS Aggregate) triangulation here.
#   Case estimates use Methods 1 (Facility), 2 (Catchment), 3 (Bed
#   Capacity), 1b (Level 4-6), 5 (MOH 718), plus the Unadjusted tracker
#   baseline - the same methods used for INTERV-NRFH-2026-04-0001 minus
#   Method 0.
#
# AGE-BAND BOUNDARY NOTE (same as the companion age-limit script)
#   Tracker/population age data is banded in 5-year groups, so an exact
#   <=18 cut is not available - "15-19" is grouped into "Current Scope
#   (0-19)". "Proposed Expansion (Adults 20+)" is therefore a conservative
#   FLOOR on the newly-eligible population, and "Current Scope (0-19)" a
#   conservative CEILING on the already-covered population.
# =============================================================================

# -----------------------------------------------------------------------------
# 0. ENVIRONMENT SETUP & DEPENDENCIES
# -----------------------------------------------------------------------------

rm(list = ls())
gc()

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
# 2. CONDITION DEFINITIONS (justification-driven scope)
# -----------------------------------------------------------------------------
# include_regex is applied to Final_Code first; exclude_regex (when not NA) is
# then applied to drop the paediatric / non-NCD contaminating subcodes
# documented in the header above. Regexes are matched case-insensitively
# against Final_Code, anchored with ^ so e.g. "9b71.1" does not also match a
# hypothetical "9b71.10".

CONDITIONS <- tribble(
  ~condition,                            ~include_regex, ~exclude_regex,  ~label,
  "Diabetic Retinopathy",                "^9b71\\.0",    NA_character_,   "Diabetic Retinopathy (9B71.0x)",
  "Hypertensive Retinopathy",            "^9b71\\.1$",   NA_character_,   "Hypertensive Retinopathy (9B71.1)",
  "Glaucoma",                            "^9c61",        "^9c61\\.4",     "Glaucoma, excl. Developmental/Congenital (9C61.x minus 9C61.4x)",
  "Cataract",                            "^9b10",        "^9b10\\.1",     "Cataract, excl. Infantile/Juvenile (9B10.x minus 9B10.1x)",
  "Albinism-related Visual Impairment",  "^ec23\\.2",    NA_character_,   "Oculocutaneous Albinism (EC23.2x)"
)

CONDITION_LEVELS <- CONDITIONS$condition

# Residual buckets explicitly excluded from the NCD/adult-vision story, kept
# only as a transparency diagnostic (section 5b) - NOT part of any DALY total.
EXCLUDED_RETINOPATHY_REGEX <- "^9b71\\.(2|3|4|5|y|z)"
EXCLUDED_GLAUCOMA_REGEX     <- "^9c61\\.4"
EXCLUDED_CATARACT_REGEX     <- "^9b10\\.1"
EXCLUDED_ALBINISM_REGEX     <- "^ec23\\.(0|1|y|z)$"

# Uniform proxy disability weight - see header note. GBD 2019 "Moderate
# distance vision impairment".
CONDITION_DW <- 0.031
CONDITION_DW_SOURCE <- "GBD 2019 - Moderate Distance Vision Impairment (uniform proxy; tracker lacks visual-acuity severity)"
CONDITION_RR <- 1.0
CONDITION_RR_SOURCE <- "GBD 2019 (no independent excess-mortality pathway assumed)"

YEAR_START <- 2022
YEAR_END <- 2025

CURRENT_SCOPE_AGE_BANDS <- c("0 - 1", "1-4", "5-9", "10-14", "15-19")
AGE_BAND_LEVELS <- c("Current Scope (0-19, banded)", "Proposed Expansion (20+, banded)")

# Exact-age split (tracker's own `Age years` field), independent of the
# 5-year-banded population lookup used for AGE_BAND_LEVELS above. Population
# data has no finer resolution than 5-year bands, so DALY/prevalence RATES
# still use the banded split; raw tracker CASE COUNTS (which carry exact
# age) use this instead, giving a true <18 / 18+ cut rather than a <20/20+
# proxy - see section 5c.
AGE_CAT_LEVELS <- c("0-17 years", "18+ years")

OUTPUT_CONFIG <- list(
  dir = "Outputs",
  prefix = "SHA_2026_04_0001_NCD_Chronic_Vision_Justification",
  date_stamp = format(Sys.Date(), "%Y%m%d")
)

if (!dir.exists(OUTPUT_CONFIG$dir)) dir.create(OUTPUT_CONFIG$dir, recursive = TRUE)

OUTPUT_FILE <- file.path(
  OUTPUT_CONFIG$dir,
  paste0(OUTPUT_CONFIG$prefix, "_", OUTPUT_CONFIG$date_stamp, ".xlsx")
)

# -----------------------------------------------------------------------------
# 3. HELPER FUNCTIONS
# -----------------------------------------------------------------------------

safe_div <- function(num, den) ifelse(is.na(den) | den == 0, 0, num / den)

poisson_ci <- function(n, alpha = 0.05) {
  if (n == 0) return(list(lo = 0, hi = qchisq(1 - alpha, 2) / 2))
  list(lo = qchisq(alpha / 2, 2 * n) / 2, hi = qchisq(1 - alpha / 2, 2 * (n + 1)) / 2)
}

levin_paf <- function(cases, pop, rr) {
  p <- safe_div(cases, pop)
  safe_div(p * (rr - 1), p * (rr - 1) + 1) * 100
}

classify_age_band <- function(age_col) {
  ifelse(age_col %in% CURRENT_SCOPE_AGE_BANDS, AGE_BAND_LEVELS[1], AGE_BAND_LEVELS[2])
}

classify_age_cat <- function(age_years) {
  case_when(
    is.na(age_years) ~ NA_character_,
    age_years < 18    ~ AGE_CAT_LEVELS[1],
    TRUE              ~ AGE_CAT_LEVELS[2]
  )
}

fmt_n <- function(x) formatC(round(x, 0), format = "f", digits = 0, big.mark = ",")
fmt_r <- function(x) formatC(round(x, 2), format = "f", digits = 2)
fmt_p <- function(x) paste0(formatC(round(x, 2), format = "f", digits = 2), "%")
fmt_ci <- function(est, lo, hi, fmt = fmt_r) paste0(fmt(est), " (", fmt(lo), " - ", fmt(hi), ")")
fmt_ci_p <- function(est, lo, hi) paste0(fmt_p(est), " (", fmt_p(lo), " - ", fmt_p(hi), ")")
fmt_ci_n <- function(est, lo, hi) paste0(fmt_n(est), " (", fmt_n(lo), " - ", fmt_n(hi), ")")

# -----------------------------------------------------------------------------
# 4. POPULATION LOOKUP
# -----------------------------------------------------------------------------

population <- copy(population)
population1 <- population %>%
  group_by(county, year_le, age_group, sex) %>%
  summarise(pop = sum(population, na.rm = TRUE), .groups = "drop") %>%
  mutate(county = case_when(
    county == "Elgeyo-\n Marakwet" ~ "Elgeyo Marakwet",
    TRUE ~ county
  )) |>
  ungroup()

STRATA_KEYS <- c("county", "Year", "gender", "Age years categorical",
                 "M&MCCoD  Reporting Mode", "condition")

POP_KEYS <- c(
  "county",
  "Year" = "year_le",
  "Age years categorical" = "age_group",
  "gender" = "sex"
)

POPULATION_BY_YEAR <- population1 %>%
  filter(year_le >= YEAR_START, year_le <= YEAR_END) %>%
  group_by(Year = year_le) %>%
  summarise(population = sum(pop, na.rm = TRUE), .groups = "drop")

TOTAL_STUDY_POPULATION <- sum(POPULATION_BY_YEAR$population, na.rm = TRUE)

population_grid <- population1 %>%
  filter(year_le >= YEAR_START, year_le <= YEAR_END) %>%
  transmute(county, Year = year_le, `Age years categorical` = age_group,
            gender = sex, population_total = pop) %>%
  mutate(age_band = factor(classify_age_band(`Age years categorical`), levels = AGE_BAND_LEVELS))

population_grid_by_condition <- population_grid %>%
  tidyr::crossing(condition = CONDITION_LEVELS)

POPULATION_BY_AGE_BAND <- population_grid %>%
  group_by(Year, age_band) %>%
  summarise(population = sum(population_total, na.rm = TRUE), .groups = "drop")

# -----------------------------------------------------------------------------
# 5. DATA PREPARATION - MULTI-CONDITION EXTRACTION
# -----------------------------------------------------------------------------

cat("\n", rep("=", 100), "\n", sep = "")
cat("INTERV-SHA-2026-04-0001 - NCD & Chronic Vision Conditions - JUSTIFICATION EVIDENCE BASE\n")
cat(rep("=", 100), "\n\n", sep = "")

cat("[1] Extracting condition-specific records from DHIS2 tracker...\n")

extract_condition <- function(cond, include_regex, exclude_regex, label) {
  d <- dfs_df %>% filter(grepl(include_regex, Final_Code, ignore.case = TRUE))
  if (!is.na(exclude_regex)) {
    d <- d %>% filter(!grepl(exclude_regex, Final_Code, ignore.case = TRUE))
  }
  d %>% mutate(condition = cond, condition_label = label)
}

NCD_raw <- CONDITIONS %>%
  purrr::pmap_dfr(function(condition, include_regex, exclude_regex, label) {
    extract_condition(condition, include_regex, exclude_regex, label)
  }) %>%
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
    county = fix_county_names(county)
  ) %>%
  filter(Year >= YEAR_START, Year <= YEAR_END) %>%
  mutate(
    condition = factor(condition, levels = CONDITION_LEVELS),
    age_band = factor(classify_age_band(`Age years categorical`), levels = AGE_BAND_LEVELS),
    # Exact-age split from the tracker's own `Age years` field - see
    # classify_age_cat() / AGE_CAT_LEVELS above. Used for tracker-derived
    # CASE COUNTS only (section 5c); age_band above (banded) still drives
    # population-linked prevalence/DALY rates.
    age_cat = classify_age_cat(`Age years`)
  )

cat("   Records found (5 justification conditions, after paediatric/non-NCD exclusions):", nrow(NCD_raw), "\n")

cat("\n[2] Records by condition:\n")
NCD_raw %>% count(condition, name = "Count") %>% arrange(desc(Count)) %>% print()

cat("\n[3] Age-band distribution by condition (Current Scope 0-19 vs Adults 20+):\n")
NCD_raw %>%
  count(condition, age_band) %>%
  group_by(condition) %>%
  mutate(Percentage = round(n / sum(n) * 100, 1)) %>%
  ungroup() %>%
  arrange(condition, age_band) %>%
  print(n = 20)

# -----------------------------------------------------------------------------
# 5c. AGE-BAND CASE SUMMARY (0-17 years vs 18+ years) - EXACT AGE, TRACKER-ONLY
# -----------------------------------------------------------------------------
# Raw tracker record counts by condition x exact age_cat (`Age years` < 18
# vs >= 18) - no population denominator involved, so this sidesteps the
# 5-year-band population limitation entirely and gives a true <18/18+ cut
# rather than the <20/20+ proxy that age_band (banded) uses everywhere else
# in this script.

cat("\n[3b] Age-band distribution by condition, exact age (<18 years vs 18+ years):\n")

age_cat_by_condition <- NCD_raw %>%
  filter(!is.na(age_cat)) %>%
  count(condition, age_cat, name = "Cases_Unadjusted") %>%
  group_by(condition) %>%
  mutate(`Share_(%)` = round(Cases_Unadjusted / sum(Cases_Unadjusted) * 100, 1)) %>%
  ungroup() %>%
  arrange(condition, age_cat)

print(age_cat_by_condition, n = 20)

age_cat_totals <- NCD_raw %>%
  filter(!is.na(age_cat)) %>%
  count(age_cat, name = "Cases_Unadjusted") %>%
  mutate(`Share_(%)` = round(Cases_Unadjusted / sum(Cases_Unadjusted) * 100, 1))

cat("\n[3c] All 5 conditions combined, exact age (<18 years vs 18+ years):\n")
print(age_cat_totals)

# -----------------------------------------------------------------------------
# 5b. EXCLUSION DIAGNOSTIC - what was screened out, and why (transparency only)
# -----------------------------------------------------------------------------

cat("\n[4] Exclusion diagnostic (paediatric / non-NCD subcodes screened OUT):\n")

exclusion_diagnostic <- bind_rows(
  dfs_df %>% filter(grepl(EXCLUDED_RETINOPATHY_REGEX, Final_Code, ignore.case = TRUE)) %>%
    mutate(excluded_group = "Retinopathy - Radiation/ROP/Paraneoplastic/Autoimmune/Other (not diabetic or hypertensive)"),
  dfs_df %>% filter(grepl(EXCLUDED_GLAUCOMA_REGEX, Final_Code, ignore.case = TRUE)) %>%
    mutate(excluded_group = "Glaucoma - Developmental/Congenital (paediatric)"),
  dfs_df %>% filter(grepl(EXCLUDED_CATARACT_REGEX, Final_Code, ignore.case = TRUE)) %>%
    mutate(excluded_group = "Cataract - Infantile/Juvenile (paediatric)"),
  dfs_df %>% filter(grepl(EXCLUDED_ALBINISM_REGEX, Final_Code, ignore.case = TRUE)) %>%
    mutate(excluded_group = "Skin pigmentation disorder - not Oculocutaneous Albinism (incl. hypermelanosis, the opposite condition)")
) %>%
  count(excluded_group, Final_Code, name = "Records_Excluded") %>%
  arrange(excluded_group, desc(Records_Excluded))

print(exclusion_diagnostic, n = 40)

# -----------------------------------------------------------------------------
# 6. CASE ESTIMATION METHODS (1, 2, 3, 1b, 5 - no Method 0, see header)
# -----------------------------------------------------------------------------

cat("\n[5] Computing case estimates using Methods 1, 2, 3, 1b, 5...\n")

aggregate_cases <- function(df) {
  df %>%
    group_by(county, Year, gender, keph_level_name,
             `Age years categorical`, `M&MCCoD  Reporting Mode`, condition) %>%
    summarise(cases = n(), .groups = "drop") %>%
    mutate(
      `M&MCCoD  Reporting Mode` = case_when(
        `M&MCCoD  Reporting Mode` %in% c("Mortality", "Bid", "Unknown") ~ "Mortality",
        TRUE ~ `M&MCCoD  Reporting Mode`
      )
    )
}

# 6a. Method 1 - Facility weighting
mtd1 <- NCD_raw %>%
  aggregate_cases() %>%
  left_join(
    weightings %>% dplyr::select(county, `Keph level`, weights_by_facility),
    by = c("county", "keph_level_name" = "Keph level")
  ) %>%
  mutate(cases_weighted = round(safe_div(cases, weights_by_facility), 0)) %>%
  group_by(county, gender, `Age years categorical`, Year, `M&MCCoD  Reporting Mode`, condition) %>%
  summarise(
    cases_total = sum(cases, na.rm = TRUE),
    estimated_cases_total = sum(cases_weighted, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  left_join(population1, by = POP_KEYS)

# 6b. Method 2 - Catchment population
mtd2 <- NCD_raw %>%
  aggregate_cases() %>%
  left_join(
    weightings %>%
      dplyr::select(county, `Keph level`, weight_by_catchment_pop) %>%
      filter(!is.na(weight_by_catchment_pop)),
    by = c("county", "keph_level_name" = "Keph level")
  ) %>%
  mutate(cases_weighted = round(safe_div(cases, weight_by_catchment_pop), 0)) %>%
  group_by(county, gender, `Age years categorical`, Year, `M&MCCoD  Reporting Mode`, condition) %>%
  summarise(
    cases_total = sum(cases, na.rm = TRUE),
    estimated_cases_total = sum(cases_weighted, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  left_join(population1, by = POP_KEYS)

# 6c. Method 3 - Bed capacity
mtd3 <- NCD_raw %>%
  aggregate_cases() %>%
  left_join(
    weightings %>%
      dplyr::select(county, weght_by_bedcapacity) %>%
      filter(!is.na(weght_by_bedcapacity)),
    by = "county"
  ) %>%
  mutate(cases_weighted = round(safe_div(cases, weght_by_bedcapacity), 0)) %>%
  group_by(county, gender, `Age years categorical`, Year, `M&MCCoD  Reporting Mode`, condition) %>%
  summarise(
    cases_total = sum(cases, na.rm = TRUE),
    estimated_cases_total = sum(cases_weighted, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  left_join(population1, by = POP_KEYS)

# 6d. Method 1b - Level 4-6 reporting rate
mtd1b <- NCD_raw %>%
  aggregate_cases() %>%
  left_join(
    weightings %>%
      dplyr::select(county, `weights by_level_4_6`) %>%
      filter(!is.na(`weights by_level_4_6`)),
    by = "county"
  ) %>%
  mutate(cases_weighted = round(safe_div(cases, `weights by_level_4_6`), 0)) %>%
  group_by(county, gender, `Age years categorical`, Year, `M&MCCoD  Reporting Mode`, condition) %>%
  summarise(
    cases_total = sum(cases, na.rm = TRUE),
    estimated_cases_total = sum(cases_weighted, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  left_join(population1, by = POP_KEYS) %>%
  rename(level4_level6_method = estimated_cases_total)

# 6e. Method 5 - MOH 718 reporting rate
mtd5 <- NCD_raw %>%
  aggregate_cases() %>%
  left_join(moh_718_rate, by = c("Year" = "year", "county")) %>%
  mutate(cases_weighted = round(safe_div(cases, rate1 / 100), 0)) %>%
  group_by(county, gender, `Age years categorical`, Year, `M&MCCoD  Reporting Mode`, condition) %>%
  summarise(
    cases_total = sum(cases, na.rm = TRUE),
    estimated_cases_total = sum(cases_weighted, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  left_join(population1, by = POP_KEYS) %>%
  rename(MOH_718_reporting_rate = estimated_cases_total)

# 6f. Combine all methods (no Method 0)
combined_data <- mtd1 %>%
  full_join(
    mtd2 %>% dplyr::select(-cases_total, -pop) %>% rename(mtd2 = estimated_cases_total),
    by = STRATA_KEYS
  ) %>%
  full_join(
    mtd3 %>% dplyr::select(-cases_total, -pop) %>% rename(mtd3 = estimated_cases_total),
    by = STRATA_KEYS
  ) %>%
  full_join(mtd1b %>% dplyr::select(-cases_total, -pop), by = STRATA_KEYS) %>%
  full_join(mtd5 %>% dplyr::select(-cases_total, -pop), by = STRATA_KEYS) %>%
  left_join(population1 %>% rename(pop_fallback = pop), by = POP_KEYS) %>%
  mutate(
    pop = coalesce(pop, pop_fallback),
    across(c(cases_total, estimated_cases_total, mtd2, mtd3,
             level4_level6_method, MOH_718_reporting_rate),
           ~ replace_na(.x, 0))
  ) %>%
  dplyr::select(-pop_fallback)

cat("\n[6] Annual case totals by method, all 5 conditions combined:\n")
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
# 6g. METHOD KHIS_NCD (Literature x KHIS Aggregate) - Diabetic Retinopathy &
#     Hypertensive Retinopathy ONLY
# -----------------------------------------------------------------------------
# Unlike disorders of refraction, there is no eye-specific KHIS aggregate for
# these 5 conditions (see header). KHIS DOES publish a national NCD
# chronic-disease registry - cumulative diabetes/hypertension patients "in
# care", by county x Year (diabetes_htn/county-summary-data.csv). Applying a
# literature retinopathy-prevalence rate to that registry gives an
# independent, population-grounded case estimate for these two conditions:
#   Diabetic Retinopathy cases     = diabetes patients in care     x DR_RATE
#   Hypertensive Retinopathy cases = hypertension patients in care x HR_RATE
# DR_RATE = 36% (Kenya midpoint, range 24.8%-41%): Mathenge et al.,
#   Prevalence and Correlates of Diabetic Retinopathy, Nakuru Kenya (PubMed
#   24758280); Kitale Diabetic Retinopathy Study (IAPB 2018).
# HR_RATE = 57.47%: Northwest Ethiopia multicentre hospital study (PMC
#   11834681) - no Kenya-specific population study found; used as the best
#   available East African regional proxy.
# This is an EPIDEMIOLOGICAL CEILING (prevalence among the diagnosed
# registry population), NOT a utilization/demand forecast - reported
# alongside, not in place of, Methods 1/2/3/1b/5. Each county-Year registry
# total is distributed across the tracker's pooled NATIONAL demographic
# shape per condition (same rationale as the optical script's Method 0 - the
# tracker is far too sparse to support a county-Year-specific split without
# dropping most of the registry-implied total in cells it never recorded).
# -----------------------------------------------------------------------------

cat("\n[6b] Computing Method KHIS_NCD (literature x KHIS aggregate) for Diabetic",
    "Retinopathy & Hypertensive Retinopathy...\n")

DR_RATE <- 0.36
DR_RATE_SOURCE <- "Kenya midpoint (24.8%-41% range): Mathenge et al., Prevalence and Correlates of Diabetic Retinopathy, Nakuru Kenya (PubMed 24758280); Kitale Diabetic Retinopathy Study (IAPB 2018)"
HR_RATE <- 0.5747
HR_RATE_SOURCE <- "Northwest Ethiopia multicentre hospital study (PMC 11834681) - no Kenya-specific population study found; regional East African proxy"

khis_ncd_county <- read_csv("diabetes_htn/county-summary-data.csv", show_col_types = FALSE) %>%
  filter(Data %in% c("NCD_Total cumulative diabetes in care",
                      "NCD_Total cumulative hypertension in care")) %>%
  mutate(county = fix_county_names(str_remove(`Organisation unit`, " County$"))) %>%
  filter(Period >= YEAR_START, Period <= YEAR_END) %>%
  transmute(
    county, Year = Period,
    condition = case_when(
      Data == "NCD_Total cumulative diabetes in care" ~ "Diabetic Retinopathy",
      Data == "NCD_Total cumulative hypertension in care" ~ "Hypertensive Retinopathy"
    ),
    registry_total = Value,
    khis_ncd_condition_total = round(if_else(
      condition == "Diabetic Retinopathy", registry_total * DR_RATE, registry_total * HR_RATE
    ), 0)
  )

national_shape_ncd <- NCD_raw %>%
  filter(condition %in% c("Diabetic Retinopathy", "Hypertensive Retinopathy")) %>%
  mutate(condition = as.character(condition)) %>%
  count(condition, gender, `Age years categorical`, `M&MCCoD  Reporting Mode`,
        name = "national_tracker_n") %>%
  group_by(condition) %>%
  mutate(
    condition_national_tracker_total = sum(national_tracker_n),
    shape_proportion = safe_div(national_tracker_n, condition_national_tracker_total)
  ) %>%
  ungroup()

khis_ncd_est <- khis_ncd_county %>%
  dplyr::select(county, Year, condition, khis_ncd_condition_total) %>%
  inner_join(national_shape_ncd, by = "condition", relationship = "many-to-many") %>%
  mutate(khis_ncd_cases = round(khis_ncd_condition_total * shape_proportion, 0))

cat("   Method KHIS_NCD national totals by condition/Year (should reconcile",
    "to sum of registry-implied condition totals):\n")
khis_ncd_est %>%
  group_by(condition, Year) %>%
  summarise(khis_ncd_cases = sum(khis_ncd_cases, na.rm = TRUE), .groups = "drop") %>%
  print(n = 20)

# full_join (not left_join): khis_ncd_est's row-space (every county-Year x
# the tracker's pooled national demographic shape) is broader than
# combined_data's (only strata the sparse tracker actually recorded locally)
# - a left_join anchored on combined_data would silently drop every
# KHIS_NCD-only cell, losing most of the registry-implied total (same
# rationale as the optical script's Method 0 full_join). Population and the
# other method columns are re-backfilled afterward for the rows this
# introduces, exactly as Method 0 does there.
combined_data <- combined_data %>%
  full_join(
    khis_ncd_est %>%
      dplyr::select(county, Year, gender, `Age years categorical`,
                    `M&MCCoD  Reporting Mode`, condition, khis_ncd_cases) %>%
      # combined_data$condition is a factor (inherited from NCD_raw); match
      # type/levels so the join doesn't hit a factor-vs-character mismatch.
      mutate(condition = factor(condition, levels = CONDITION_LEVELS)),
    by = STRATA_KEYS
  ) %>%
  left_join(population1 %>% rename(pop_fallback2 = pop), by = POP_KEYS) %>%
  mutate(
    pop = coalesce(pop, pop_fallback2),
    across(c(cases_total, estimated_cases_total, mtd2, mtd3,
             level4_level6_method, MOH_718_reporting_rate, khis_ncd_cases),
           ~ replace_na(.x, 0))
  ) %>%
  dplyr::select(-pop_fallback2)

cat("   Method KHIS_NCD totals after merge into combined_data (should still",
    "reconcile to the pre-merge totals above):\n")
combined_data %>%
  filter(condition %in% c("Diabetic Retinopathy", "Hypertensive Retinopathy")) %>%
  group_by(condition, Year) %>%
  summarise(khis_ncd_cases = sum(khis_ncd_cases, na.rm = TRUE), .groups = "drop") %>%
  print(n = 20)

# -----------------------------------------------------------------------------
# 6h. METHOD LITERATURE_PREVALENCE - Albinism-related Visual Impairment ONLY
# -----------------------------------------------------------------------------
# No KHIS registry proxy exists for albinism (unlike diabetes/hypertension -
# albinism is not a chronic-disease-programme reportable condition). The
# tracker count (9 records nationally, adults, 2025) is not a usable
# population estimate on its own - too sparse. Applying an African
# population-prevalence rate to Kenya's adult population gives an
# independent estimate instead:
#   Albinism cases = adult population (20+, banded) x ALBINISM_RATE
# ALBINISM_RATE = 1/4,264 - Hong, Zeeb & Repacholi (2006), Albinism in
#   Africa as a public health issue, BMC Public Health - mean prevalence
#   across 4 African countries (range 1/1,755-1/7,900), PMC1584235. NOT
#   using Tanzania's 1/1,400 - a documented genetic founder-effect outlier,
#   not representative of Kenya.
# Distributed across the tracker's national demographic shape for Albinism,
# same rationale as Method 0 / KHIS_NCD above.
# -----------------------------------------------------------------------------

cat("\n[6c] Computing Method Literature_Prevalence (African prevalence rate x",
    "adult population) for Albinism-related Visual Impairment...\n")

ALBINISM_RATE <- 1 / 4264
ALBINISM_RATE_SOURCE <- "Hong, Zeeb & Repacholi (2006), Albinism in Africa as a public health issue, BMC Public Health - mean prevalence across 4 African countries, range 1/1,755-1/7,900 (PMC1584235)"

adult_population_county_year <- population_grid %>%
  filter(age_band == AGE_BAND_LEVELS[2]) %>%
  group_by(county, Year) %>%
  summarise(adult_population = sum(population_total, na.rm = TRUE), .groups = "drop")

lit_prevalence_county <- adult_population_county_year %>%
  transmute(
    county, Year,
    condition = "Albinism-related Visual Impairment",
    lit_prevalence_condition_total = round(adult_population * ALBINISM_RATE, 0)
  )

national_shape_albinism <- NCD_raw %>%
  filter(condition == "Albinism-related Visual Impairment") %>%
  mutate(condition = as.character(condition)) %>%
  count(condition, gender, `Age years categorical`, `M&MCCoD  Reporting Mode`,
        name = "national_tracker_n") %>%
  group_by(condition) %>%
  mutate(
    condition_national_tracker_total = sum(national_tracker_n),
    shape_proportion = safe_div(national_tracker_n, condition_national_tracker_total)
  ) %>%
  ungroup()

lit_prevalence_est <- lit_prevalence_county %>%
  dplyr::select(county, Year, condition, lit_prevalence_condition_total) %>%
  inner_join(national_shape_albinism, by = "condition", relationship = "many-to-many") %>%
  mutate(lit_prevalence_cases = round(lit_prevalence_condition_total * shape_proportion, 0))

cat("   Method Literature_Prevalence national totals by Year (should reconcile",
    "to adult population x", ALBINISM_RATE, "):\n")
lit_prevalence_est %>%
  group_by(Year) %>%
  summarise(lit_prevalence_cases = sum(lit_prevalence_cases, na.rm = TRUE), .groups = "drop") %>%
  print(n = 10)

combined_data <- combined_data %>%
  full_join(
    lit_prevalence_est %>%
      dplyr::select(county, Year, gender, `Age years categorical`,
                    `M&MCCoD  Reporting Mode`, condition, lit_prevalence_cases) %>%
      mutate(condition = factor(condition, levels = CONDITION_LEVELS)),
    by = STRATA_KEYS
  ) %>%
  left_join(population1 %>% rename(pop_fallback3 = pop), by = POP_KEYS) %>%
  mutate(
    pop = coalesce(pop, pop_fallback3),
    across(c(cases_total, estimated_cases_total, mtd2, mtd3,
             level4_level6_method, MOH_718_reporting_rate, khis_ncd_cases,
             lit_prevalence_cases),
           ~ replace_na(.x, 0))
  ) %>%
  dplyr::select(-pop_fallback3)

cat("   Method Literature_Prevalence totals after merge into combined_data",
    "(should still reconcile to the pre-merge totals above):\n")
combined_data %>%
  filter(condition == "Albinism-related Visual Impairment") %>%
  group_by(Year) %>%
  summarise(lit_prevalence_cases = sum(lit_prevalence_cases, na.rm = TRUE), .groups = "drop") %>%
  print(n = 10)

# -----------------------------------------------------------------------------
# 6i. FIRST-VISIT vs REVISIT SUMMARY, ADULTS 18+, LATEST YEAR - ALL 5 CONDITIONS
# -----------------------------------------------------------------------------
# Two methods, since the two data sources support different things:
#  - Diabetic/Hypertensive Retinopathy: registry-delta - split the latest
#    year's KHIS diabetes/hypertension "in care" registry into NEW
#    enrollees (this year's cumulative minus last year's = first visit) and
#    CARRIED-OVER enrollees (last year's cumulative = revisit), then apply
#    the same retinopathy-prevalence rates as Method KHIS_NCD.
#  - Cataract/Glaucoma: no registry series exists; apply a 1:2 first:revisit
#    ratio from published follow-up-visit schedules to the Method 5 annual
#    case count (adults 20+, banded). Cataract - NPCB/Vision 2020 post-op
#    protocol: mandatory Day-1 + Day 7-10 review = 2 revisits per new
#    surgical patient (PMC10502588). Glaucoma - NICE/EGS: newly diagnosed
#    monitored every 2-6 months, ~2 follow-ups in the first year on top of
#    the diagnosing visit.
#  - Albinism: same 1:2 ratio (chronic low-vision monitoring assumption, no
#    condition-specific incidence data), applied to Method Literature_Prevalence.
# -----------------------------------------------------------------------------

cat("\n[6d] First-visit vs revisit summary, adults 18+, latest year...\n")

LATEST_YEAR <- max(khis_ncd_county$Year)
PRIOR_YEAR <- LATEST_YEAR - 1

registry_delta <- khis_ncd_county %>%
  filter(Year %in% c(PRIOR_YEAR, LATEST_YEAR)) %>%
  group_by(condition, Year) %>%
  summarise(registry_total = sum(registry_total, na.rm = TRUE), .groups = "drop") %>%
  tidyr::pivot_wider(names_from = Year, values_from = registry_total, names_prefix = "yr_") %>%
  mutate(
    rate = if_else(condition == "Diabetic Retinopathy", DR_RATE, HR_RATE),
    new_enrollees = .data[[paste0("yr_", LATEST_YEAR)]] - .data[[paste0("yr_", PRIOR_YEAR)]],
    carried_over = .data[[paste0("yr_", PRIOR_YEAR)]],
    First_Visit = round(new_enrollees * rate, 0),
    Revisit = round(carried_over * rate, 0)
  ) %>%
  dplyr::select(condition, First_Visit, Revisit)

combined_data_with_ageband <- combined_data %>%
  mutate(age_band = classify_age_band(`Age years categorical`))

cataract_glaucoma_totals <- combined_data_with_ageband %>%
  filter(condition %in% c("Cataract", "Glaucoma"),
         age_band == AGE_BAND_LEVELS[2],
         `M&MCCoD  Reporting Mode` == "Morbidity",
         Year == LATEST_YEAR) %>%
  group_by(condition) %>%
  summarise(cases_method5 = sum(MOH_718_reporting_rate, na.rm = TRUE), .groups = "drop") %>%
  mutate(condition = as.character(condition),
         First_Visit = round(cases_method5 / 3, 0),
         Revisit = round(cases_method5 * 2 / 3, 0)) %>%
  dplyr::select(condition, First_Visit, Revisit)

albinism_total <- lit_prevalence_est %>%
  filter(Year == LATEST_YEAR) %>%
  summarise(lit_prevalence_cases = sum(lit_prevalence_cases, na.rm = TRUE)) %>%
  mutate(
    condition = "Albinism-related Visual Impairment",
    First_Visit = round(lit_prevalence_cases / 3, 0),
    Revisit = round(lit_prevalence_cases * 2 / 3, 0)
  ) %>%
  dplyr::select(condition, First_Visit, Revisit)

first_visit_revisit_summary <- bind_rows(registry_delta, cataract_glaucoma_totals, albinism_total) %>%
  mutate(
    Total = First_Visit + Revisit,
    Year = LATEST_YEAR,
    Basis = case_when(
      condition == "Diabetic Retinopathy" ~
        paste0("Registry-delta: new vs carried-over KHIS diabetics in care x ", DR_RATE * 100, "% DR prevalence"),
      condition == "Hypertensive Retinopathy" ~
        paste0("Registry-delta: new vs carried-over KHIS hypertensives in care x ", HR_RATE * 100, "% HR prevalence"),
      condition %in% c("Cataract", "Glaucoma") ~
        "1 first : 2 revisits (published post-op/monitoring schedule) x Method 5 annual cases",
      TRUE ~ "1 first : 2 revisits (chronic monitoring assumption) x Method Literature_Prevalence"
    ),
    Citation = case_when(
      condition == "Diabetic Retinopathy" ~ DR_RATE_SOURCE,
      condition == "Hypertensive Retinopathy" ~ HR_RATE_SOURCE,
      condition == "Cataract" ~
        "Post-op schedule: National Programme for Control of Blindness / Vision 2020 protocol, Day-1 + Day 7-10 review - PMC10502588 (ncbi.nlm.nih.gov/pmc/articles/PMC10502588/)",
      condition == "Glaucoma" ~
        "Monitoring interval: NICE guideline (newly diagnosed q2-6mo) - Acta Ophthalmologica 2024, doi.org/10.1111/aos.16599; EGS 6 visual-field tests in first 2 years - IOVS, iovs.arvojournals.org/article.aspx?articleid=2127544",
      TRUE ~ paste0(ALBINISM_RATE_SOURCE, "; revisit ratio is an unvalidated assumption (no albinism-specific follow-up-interval study found)")
    )
  ) %>%
  dplyr::select(condition, Year, First_Visit, Revisit, Total, Basis, Citation) %>%
  arrange(desc(Total))

cat("\n=== FIRST-VISIT vs REVISIT SUMMARY, ADULTS 18+,", LATEST_YEAR, "===\n")
print(first_visit_revisit_summary, n = 10)

# -----------------------------------------------------------------------------
# 7. MORBIDITY (YLD) AND MORTALITY (YLL), BY CONDITION
# -----------------------------------------------------------------------------

cat("\n[7] Computing morbidity (YLD) and mortality (YLL) by condition...\n")

morbidity_cases_by_condition <- combined_data %>%
  filter(`M&MCCoD  Reporting Mode` == "Morbidity") %>%
  group_by(county, Year, gender, `Age years categorical`, condition) %>%
  summarise(
    cases_unadjusted = sum(cases_total, na.rm = TRUE),
    method1_cases = sum(estimated_cases_total, na.rm = TRUE),
    method2_cases = sum(mtd2, na.rm = TRUE),
    method3_cases = sum(mtd3, na.rm = TRUE),
    method1b_cases = sum(level4_level6_method, na.rm = TRUE),
    method5_cases = sum(MOH_718_reporting_rate, na.rm = TRUE),
    method_khis_ncd_cases = sum(khis_ncd_cases, na.rm = TRUE),
    method_lit_prevalence_cases = sum(lit_prevalence_cases, na.rm = TRUE),
    .groups = "drop"
  )

morbidity_data_by_condition <- population_grid_by_condition %>%
  left_join(morbidity_cases_by_condition,
            by = c("county", "Year", "gender", "Age years categorical", "condition")) %>%
  mutate(across(c(cases_unadjusted, method1_cases, method2_cases, method3_cases,
                  method1b_cases, method5_cases, method_khis_ncd_cases,
                  method_lit_prevalence_cases), ~ replace_na(.x, 0))) %>%
  mutate(
    prev_unadjusted = round(safe_div(cases_unadjusted, population_total) * 1e5, 3),
    prev_method1 = round(safe_div(method1_cases, population_total) * 1e5, 3),
    prev_method2 = round(safe_div(method2_cases, population_total) * 1e5, 3),
    prev_method3 = round(safe_div(method3_cases, population_total) * 1e5, 3),
    prev_method1b = round(safe_div(method1b_cases, population_total) * 1e5, 3),
    prev_method5 = round(safe_div(method5_cases, population_total) * 1e5, 3),
    prev_khis_ncd = round(safe_div(method_khis_ncd_cases, population_total) * 1e5, 3),
    prev_lit_prevalence = round(safe_div(method_lit_prevalence_cases, population_total) * 1e5, 3),

    yld_unadjusted = prev_unadjusted * CONDITION_DW,
    yld_method1 = prev_method1 * CONDITION_DW,
    yld_method2 = prev_method2 * CONDITION_DW,
    yld_method3 = prev_method3 * CONDITION_DW,
    yld_method1b = prev_method1b * CONDITION_DW,
    yld_method5 = prev_method5 * CONDITION_DW,
    # KHIS_NCD / Literature_Prevalence DALYs = YLD only (prevalence x
    # disability weight) - these methods have no independent deaths/YLL
    # side; mortality still comes from the tracker-based methods above.
    yld_khis_ncd = prev_khis_ncd * CONDITION_DW,
    yld_lit_prevalence = prev_lit_prevalence * CONDITION_DW
  )

life_expectancy_lookup <- population %>%
  mutate(age_group = case_when(
    age_group == "4-Jan" ~ "1-4",
    age_group == "9-May" ~ "5-9",
    age_group == "14-Oct" ~ "10-14",
    TRUE ~ age_group
  )) %>%
  distinct(age_group, county, sex, year_le, .keep_all = TRUE) %>%
  dplyr::select(county, sex, age_group, year_le, life_expectancy)

mortality_cases_by_condition <- combined_data %>%
  filter(`M&MCCoD  Reporting Mode` == "Mortality") %>%
  group_by(county, Year, gender, `Age years categorical`, condition) %>%
  summarise(
    deaths_unadjusted = sum(cases_total, na.rm = TRUE),
    deaths_method1 = sum(estimated_cases_total, na.rm = TRUE),
    deaths_method2 = sum(mtd2, na.rm = TRUE),
    deaths_method3 = sum(mtd3, na.rm = TRUE),
    deaths_method1b = sum(level4_level6_method, na.rm = TRUE),
    deaths_method5 = sum(MOH_718_reporting_rate, na.rm = TRUE),
    .groups = "drop"
  )

mortality_data_by_condition <- population_grid_by_condition %>%
  left_join(mortality_cases_by_condition,
            by = c("county", "Year", "gender", "Age years categorical", "condition")) %>%
  mutate(across(starts_with("deaths_"), ~ replace_na(.x, 0))) %>%
  left_join(
    life_expectancy_lookup,
    by = c("county", "gender" = "sex", "Age years categorical" = "age_group", "Year" = "year_le")
  ) %>%
  mutate(
    yll_unadjusted = safe_div(deaths_unadjusted, population_total) * 1e5 * life_expectancy,
    yll_method1 = safe_div(deaths_method1, population_total) * 1e5 * life_expectancy,
    yll_method2 = safe_div(deaths_method2, population_total) * 1e5 * life_expectancy,
    yll_method3 = safe_div(deaths_method3, population_total) * 1e5 * life_expectancy,
    yll_method1b = safe_div(deaths_method1b, population_total) * 1e5 * life_expectancy,
    yll_method5 = safe_div(deaths_method5, population_total) * 1e5 * life_expectancy
  ) %>%
  dplyr::select(-population_total, -age_band)

# -----------------------------------------------------------------------------
# 8. COMPLETE DATAFRAME (DALYs), BY CONDITION
# -----------------------------------------------------------------------------

cat("\n[8] Building complete dataframe with DALYs, by condition...\n")

NCD_complete_by_condition <- morbidity_data_by_condition %>%
  full_join(
    mortality_data_by_condition,
    by = c("county", "Year", "gender", "Age years categorical", "condition")
  ) %>%
  mutate(
    across(where(is.numeric), ~ replace_na(.x, 0)),

    dalys_unadjusted = yll_unadjusted + yld_unadjusted,
    dalys_method1 = yll_method1 + yld_method1,
    dalys_method2 = yll_method2 + yld_method2,
    dalys_method3 = yll_method3 + yld_method3,
    dalys_method1b = yll_method1b + yld_method1b,
    dalys_method5 = yll_method5 + yld_method5,
    dalys_khis_ncd = yld_khis_ncd,
    dalys_lit_prevalence = yld_lit_prevalence
  ) %>%
  filter(!is.na(county))

cat("   Complete by-condition dataset rows:", nrow(NCD_complete_by_condition), "\n")

# -----------------------------------------------------------------------------
# 9. AGE-BAND SUMMARY BY CONDITION - THE JUSTIFICATION DELIVERABLE
# -----------------------------------------------------------------------------

cat("\n[9] Generating age-band summary by condition (Current Scope vs Proposed Expansion)...\n")

age_band_summary_by_condition <- NCD_complete_by_condition %>%
  filter(!is.na(gender), !is.na(`Age years categorical`)) %>%
  group_by(Year, condition, age_band) %>%
  summarise(
    population_total = sum(population_total, na.rm = TRUE),
    cases_unadjusted = sum(cases_unadjusted, na.rm = TRUE),
    cases_method1 = sum(method1_cases, na.rm = TRUE),
    cases_method2 = sum(method2_cases, na.rm = TRUE),
    cases_method3 = sum(method3_cases, na.rm = TRUE),
    cases_method1b = sum(method1b_cases, na.rm = TRUE),
    cases_method5 = sum(method5_cases, na.rm = TRUE),
    cases_khis_ncd = sum(method_khis_ncd_cases, na.rm = TRUE),
    deaths_unadjusted = sum(deaths_unadjusted, na.rm = TRUE),
    dalys_unadjusted = round(sum(dalys_unadjusted, na.rm = TRUE), 2),
    dalys_method1 = round(sum(dalys_method1, na.rm = TRUE), 2),
    dalys_method2 = round(sum(dalys_method2, na.rm = TRUE), 2),
    dalys_method3 = round(sum(dalys_method3, na.rm = TRUE), 2),
    dalys_method1b = round(sum(dalys_method1b, na.rm = TRUE), 2),
    dalys_method5 = round(sum(dalys_method5, na.rm = TRUE), 2),
    dalys_khis_ncd = round(sum(dalys_khis_ncd, na.rm = TRUE), 2),
    .groups = "drop"
  ) %>%
  arrange(condition, Year, age_band)

# Study-period totals by condition x age band - the primary costing/
# justification numbers.
condition_age_band_totals <- age_band_summary_by_condition %>%
  group_by(condition, age_band) %>%
  summarise(
    Population_avg_annual = round(mean(population_total, na.rm = TRUE), 0),
    Cases_Unadjusted_total = sum(cases_unadjusted, na.rm = TRUE),
    Cases_Method1_Facility_total = sum(cases_method1, na.rm = TRUE),
    Cases_Method5_MOH718_total = sum(cases_method5, na.rm = TRUE),
    Cases_KHIS_NCD_total = sum(cases_khis_ncd, na.rm = TRUE),
    DALYs_Unadjusted_total = round(sum(dalys_unadjusted, na.rm = TRUE), 1),
    DALYs_Method1_total = round(sum(dalys_method1, na.rm = TRUE), 1),
    DALYs_Method5_total = round(sum(dalys_method5, na.rm = TRUE), 1),
    DALYs_KHIS_NCD_total = round(sum(dalys_khis_ncd, na.rm = TRUE), 1),
    .groups = "drop"
  ) %>%
  group_by(condition) %>%
  mutate(
    Share_of_Cases_Unadjusted = round(Cases_Unadjusted_total / sum(Cases_Unadjusted_total) * 100, 1),
    Share_of_DALYs_Method5 = round(DALYs_Method5_total / sum(DALYs_Method5_total) * 100, 1),
    Share_of_Cases_KHIS_NCD = round(Cases_KHIS_NCD_total / sum(Cases_KHIS_NCD_total) * 100, 1)
  ) %>%
  ungroup()

cat("\n=== Condition x Age-Band Totals (", YEAR_START, "-", YEAR_END, ") ===\n", sep = "")
print(condition_age_band_totals, n = 20)

# All-5-conditions-combined age-band total - the single headline number for
# "the growing NCD-related visual impairment burden... predominantly affects
# adults" claim.
combined_age_band_totals <- age_band_summary_by_condition %>%
  group_by(age_band) %>%
  summarise(
    Population_avg_annual = round(mean(population_total, na.rm = TRUE) / n_distinct(age_band_summary_by_condition$condition) * n_distinct(age_band_summary_by_condition$condition), 0),
    Cases_Unadjusted_total = sum(cases_unadjusted, na.rm = TRUE),
    Cases_Method5_MOH718_total = sum(cases_method5, na.rm = TRUE),
    Cases_KHIS_NCD_total = sum(cases_khis_ncd, na.rm = TRUE),
    DALYs_Unadjusted_total = round(sum(dalys_unadjusted, na.rm = TRUE), 1),
    DALYs_Method5_total = round(sum(dalys_method5, na.rm = TRUE), 1),
    DALYs_KHIS_NCD_total = round(sum(dalys_khis_ncd, na.rm = TRUE), 1),
    .groups = "drop"
  ) %>%
  mutate(
    Share_of_Cases_Unadjusted = round(Cases_Unadjusted_total / sum(Cases_Unadjusted_total) * 100, 1),
    Share_of_DALYs_Method5 = round(DALYs_Method5_total / sum(DALYs_Method5_total) * 100, 1),
    Share_of_Cases_KHIS_NCD = round(Cases_KHIS_NCD_total / sum(Cases_KHIS_NCD_total) * 100, 1)
  )

# Population_avg_annual above double-counts across conditions (each condition
# shares the same national population grid) - replace with the correct
# single population-by-age-band figure.
combined_age_band_totals <- combined_age_band_totals %>%
  dplyr::select(-Population_avg_annual) %>%
  left_join(
    POPULATION_BY_AGE_BAND %>% group_by(age_band) %>%
      summarise(Population_avg_annual = round(mean(population), 0), .groups = "drop"),
    by = "age_band"
  ) %>%
  relocate(Population_avg_annual, .after = age_band)

cat("\n=== ALL 5 CONDITIONS COMBINED - Age-Band Totals (", YEAR_START, "-", YEAR_END, ") ===\n", sep = "")
print(combined_age_band_totals)

# County x condition x age-band - phased-rollout prioritisation
county_condition_age_band <- NCD_complete_by_condition %>%
  group_by(county, condition, age_band) %>%
  summarise(
    Population = sum(population_total, na.rm = TRUE),
    Cases_Unadjusted = sum(cases_unadjusted, na.rm = TRUE),
    DALYs_Unadjusted = round(sum(dalys_unadjusted, na.rm = TRUE), 2),
    .groups = "drop"
  ) %>%
  arrange(county, condition, age_band)

# -----------------------------------------------------------------------------
# 9b. AGE-CAT x REPORTING MODE - EXACT AGE (0-17 years vs 18+ years),
#     TRACKER-DERIVED, MORBIDITY/MORTALITY SPLIT
# -----------------------------------------------------------------------------
# The plain condition x age_cat case counts are already in age_cat_by_condition
# / age_cat_totals (section 5c) - both computed straight off NCD_raw, which
# carries the exact `Age years` field. Method1/2/3/1b/5/KHIS_NCD are NOT
# split by age_cat here: those methods are estimated at the `Age years
# categorical` (5-year band) x condition level (STRATA_KEYS, section 6), and
# splitting a banded estimate down to an exact age_cat would need a further
# within-band distribution step this pass doesn't attempt - the age_band
# (banded) split in section 9/Condition_AgeBand_Totals is the method-level
# figure to use. This section adds the one thing NCD_raw alone doesn't
# already give: the age_cat split by reporting mode (cases vs deaths).

cat("\n[9b] Age-cat x reporting mode, exact age (0-17 years vs 18+ years)...\n")

age_cat_reporting_mode_summary <- NCD_raw %>%
  filter(!is.na(age_cat)) %>%
  count(condition, age_cat, `M&MCCoD  Reporting Mode`, name = "Records") %>%
  arrange(condition, age_cat, `M&MCCoD  Reporting Mode`)

print(age_cat_reporting_mode_summary, n = 30)

# -----------------------------------------------------------------------------
# 10. SUMMARY STATISTICS WITH 95% CI, BY CONDITION AND METHOD
# -----------------------------------------------------------------------------

cat("\n[10] Computing summary statistics with 95% CI, by condition and method...\n")

compute_method_summary <- function(data, pop_total,
                                   case_col, death_col, yld_col, yll_col,
                                   daly_col, method_name) {
  total_cases <- sum(data[[case_col]], na.rm = TRUE)
  total_deaths <- sum(data[[death_col]], na.rm = TRUE)
  total_yld <- sum(data[[yld_col]], na.rm = TRUE)
  total_yll <- sum(data[[yll_col]], na.rm = TRUE)
  total_dalys <- sum(data[[daly_col]], na.rm = TRUE)

  ci_cases <- poisson_ci(total_cases)
  ci_deaths <- poisson_ci(total_deaths)
  ci_dalys <- poisson_ci(round(total_dalys))
  ci_yld <- poisson_ci(round(total_yld))
  ci_yll <- poisson_ci(round(total_yll))

  crude_prev <- safe_div(total_cases, pop_total) * 1e5
  daly_rate <- safe_div(total_dalys, pop_total) * 1e5
  prev_lo <- safe_div(ci_cases$lo, pop_total) * 1e5
  prev_hi <- safe_div(ci_cases$hi, pop_total) * 1e5
  daly_rate_lo <- safe_div(ci_dalys$lo, pop_total) * 1e5
  daly_rate_hi <- safe_div(ci_dalys$hi, pop_total) * 1e5

  paf <- levin_paf(total_cases, pop_total, CONDITION_RR)

  tibble(
    Method = method_name,
    Cases = fmt_ci_n(total_cases, ci_cases$lo, ci_cases$hi),
    Deaths = fmt_ci_n(total_deaths, ci_deaths$lo, ci_deaths$hi),
    YLD = fmt_ci_n(total_yld, ci_yld$lo, ci_yld$hi),
    YLL = fmt_ci_n(total_yll, ci_yll$lo, ci_yll$hi),
    DALYs = fmt_ci_n(total_dalys, ci_dalys$lo, ci_dalys$hi),
    `DALY Rate (per 100k)` = fmt_ci(daly_rate, daly_rate_lo, daly_rate_hi),
    Prevalence = fmt_ci(crude_prev, prev_lo, prev_hi),
    PAF = fmt_ci_p(paf, levin_paf(ci_cases$lo, pop_total, CONDITION_RR), levin_paf(ci_cases$hi, pop_total, CONDITION_RR))
  )
}

compute_summary_grid <- function(cond, band) {
  d <- NCD_complete_by_condition %>% filter(condition == cond, age_band == band)
  band_pop <- sum(POPULATION_BY_AGE_BAND$population[POPULATION_BY_AGE_BAND$age_band == band], na.rm = TRUE)

  bind_rows(
    compute_method_summary(d, band_pop, "cases_unadjusted", "deaths_unadjusted", "yld_unadjusted", "yll_unadjusted", "dalys_unadjusted", "Unadjusted"),
    compute_method_summary(d, band_pop, "method1_cases", "deaths_method1", "yld_method1", "yll_method1", "dalys_method1", "Method 1 (Facility)"),
    compute_method_summary(d, band_pop, "method2_cases", "deaths_method2", "yld_method2", "yll_method2", "dalys_method2", "Method 2 (Catchment)"),
    compute_method_summary(d, band_pop, "method3_cases", "deaths_method3", "yld_method3", "yll_method3", "dalys_method3", "Method 3 (Bed Capacity)"),
    compute_method_summary(d, band_pop, "method1b_cases", "deaths_method1b", "yld_method1b", "yll_method1b", "dalys_method1b", "Method 1b (Level 4-6)"),
    compute_method_summary(d, band_pop, "method5_cases", "deaths_method5", "yld_method5", "yll_method5", "dalys_method5", "Method 5 (MOH 718)")
  ) |>
    mutate(condition = cond, age_band = band, .before = Method)
}

summary_grid <- tidyr::crossing(condition = CONDITION_LEVELS, age_band = AGE_BAND_LEVELS)
summary_by_method_condition_ageband <- purrr::map2_dfr(summary_grid$condition, summary_grid$age_band, compute_summary_grid)

cat("\n=== Summary by Condition, Age Band and Method (first 12 rows) ===\n")
print(head(summary_by_method_condition_ageband, 12))

# -----------------------------------------------------------------------------
# 11. EXPORT TO EXCEL
# -----------------------------------------------------------------------------

cat("\n[11] Exporting results to Excel...\n")

wb <- createWorkbook()

header_style <- createStyle(
  fgFill = "#1A3C5E", fontColour = "#FFFFFF", textDecoration = "bold",
  halign = "center", valign = "center", border = "Bottom",
  borderColour = "#FFFFFF", fontSize = 11, fontName = "Calibri", wrapText = TRUE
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

int_style <- createStyle(numFmt = "#,##0", halign = "center", fontName = "Calibri", fontSize = 10)
wrap_style <- createStyle(wrapText = TRUE, valign = "top", fontName = "Calibri", fontSize = 10)

# Dedicated writer for the headline first-visit/revisit deliverable - plain
# write_sheet()'s "auto" column widths blow the long Basis/Citation text out
# to unreadable widths; this fixes sensible widths, wraps that text, and
# comma-formats the case-count columns instead.
write_first_visit_revisit_sheet <- function(wb, sheet_name, data_df) {
  display_df <- data_df |>
    dplyr::rename(
      Condition = condition,
      `First Visit` = First_Visit,
      Revisit = Revisit,
      `Total People` = Total
    )
  addWorksheet(wb, sheetName = sheet_name, gridLines = FALSE)
  writeDataTable(wb, sheet = sheet_name, x = display_df, startRow = 1,
                 tableStyle = "TableStyleMedium2", headerStyle = header_style,
                 withFilter = TRUE, bandedRows = TRUE)
  n <- nrow(display_df)
  addStyle(wb, sheet_name, int_style, rows = 2:(n + 1), cols = 3:5, gridExpand = TRUE)
  addStyle(wb, sheet_name, wrap_style, rows = 2:(n + 1), cols = 6:7, gridExpand = TRUE, stack = TRUE)
  setColWidths(wb, sheet_name, cols = 1:8,
               widths = c(30, 8, 13, 13, 13, 55, 60, 20))
  setRowHeights(wb, sheet_name, rows = 2:(n + 1), heights = 45)
  freezePane(wb, sheet_name, firstRow = TRUE)
}

INTERV_NO <- "INTERV-SHA-2026-04-0001"

NCD_complete_by_condition <- NCD_complete_by_condition |> mutate(`Intervention No` = INTERV_NO)
age_band_summary_by_condition <- age_band_summary_by_condition |> mutate(`Intervention No` = INTERV_NO)
condition_age_band_totals <- condition_age_band_totals |> mutate(`Intervention No` = INTERV_NO)
combined_age_band_totals <- combined_age_band_totals |> mutate(`Intervention No` = INTERV_NO)
county_condition_age_band <- county_condition_age_band |> mutate(`Intervention No` = INTERV_NO)
summary_by_method_condition_ageband <- summary_by_method_condition_ageband |> mutate(`Intervention No` = INTERV_NO)
exclusion_diagnostic <- exclusion_diagnostic |> mutate(`Intervention No` = INTERV_NO)
age_cat_by_condition <- age_cat_by_condition |> mutate(`Intervention No` = INTERV_NO)
age_cat_totals <- age_cat_totals |> mutate(`Intervention No` = INTERV_NO)
age_cat_reporting_mode_summary <- age_cat_reporting_mode_summary |> mutate(`Intervention No` = INTERV_NO)
khis_ncd_est_export <- khis_ncd_est |>
  dplyr::select(county, Year, condition, gender, `Age years categorical`,
                `M&MCCoD  Reporting Mode`, registry_condition_total = khis_ncd_condition_total,
                national_tracker_n, shape_proportion, khis_ncd_cases) |>
  mutate(`Intervention No` = INTERV_NO)

lit_prevalence_est_export <- lit_prevalence_est |>
  dplyr::select(county, Year, condition, gender, `Age years categorical`,
                `M&MCCoD  Reporting Mode`, adult_population_condition_total = lit_prevalence_condition_total,
                national_tracker_n, shape_proportion, lit_prevalence_cases) |>
  mutate(`Intervention No` = INTERV_NO)

first_visit_revisit_summary <- first_visit_revisit_summary |>
  mutate(`Intervention No` = INTERV_NO)

# 11.1a First-visit vs revisit, adults 18+, latest year - THE headline
# deliverable, placed first so it's the sheet that opens by default.
write_first_visit_revisit_sheet(wb, "FirstVisit_Revisit_Summary", first_visit_revisit_summary)

# 11.1 The justification deliverable
write_sheet(wb, "Combined_AgeBand_Totals", combined_age_band_totals)
write_sheet(wb, "Condition_AgeBand_Totals", condition_age_band_totals)
write_sheet(wb, "AgeBand_Summary_by_Condition", age_band_summary_by_condition)
write_sheet(wb, "Summary_by_Method_Cond_AgeBand", summary_by_method_condition_ageband)
write_sheet(wb, "County_Condition_AgeBand", county_condition_age_band)

# 11.1b Exact-age (0-17 years vs 18+ years) results - tracker `Age years`
write_sheet(wb, "AgeCat_by_Condition", age_cat_by_condition)
write_sheet(wb, "AgeCat_Totals_Combined", age_cat_totals)
write_sheet(wb, "AgeCat_ReportingMode", age_cat_reporting_mode_summary)

# 11.1c Method KHIS_NCD / Literature_Prevalence detail (DR & HTN: literature
# retinopathy-prevalence rate x KHIS diabetes/hypertension in-care registry;
# Albinism: African prevalence rate x adult population)
write_sheet(wb, "KHIS_NCD_Method_Detail", khis_ncd_est_export)
write_sheet(wb, "Literature_Prevalence_Detail", lit_prevalence_est_export)

# 11.2 Full dataset and transparency diagnostics
write_sheet(wb, "NCD_Vision_complete", NCD_complete_by_condition)
write_sheet(wb, "Exclusion_Diagnostic", exclusion_diagnostic)
write_sheet(wb, "Condition_Scope_Definitions", CONDITIONS |> mutate(`Intervention No` = INTERV_NO))

# 11.3 Metadata
metadata <- tibble(
  Parameter = c(
    "Intervention No",
    "Intervention Name",
    "Benefit Package",
    "Justification Being Tested",
    "Conditions Included",
    "Key ICD-11 Scoping Exclusions",
    "Disability Weight (uniform proxy)",
    "DW Source / Caveat",
    "Relative Risk (RR)",
    "RR Source",
    "Time Period",
    "Data Source",
    "Methods Applied",
    "Method 0 (KHIS Aggregate)",
    "Method KHIS_NCD (Literature x KHIS Registry)",
    "Age-Band Definition (banded, rate/DALY basis)",
    "Age-Band Boundary Caveat",
    "Age-Cat Definition (exact, case-count basis)",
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
    paste(
      "Visual impairment burden associated with NCDs (diabetes, hypertension) predominantly affects adults and the elderly.",
      "Persons with albinism and those with chronic visual conditions represent high-need, vulnerable groups currently excluded.",
      "Expanding to adults aligns with UHC principles and responds to the growing NCD-related visual impairment burden."
    ),
    paste(CONDITIONS$label, collapse = "; "),
    "Retinopathy of Prematurity (9B71.3, paediatric) excluded from Retinopathy; Developmental/Congenital Glaucoma (9C61.4x) excluded from Glaucoma; Infantile/Juvenile Cataract (9B10.1x) excluded from Cataract; only Oculocutaneous Albinism (EC23.2x) counted as Albinism (EC23.1 Syndromic Hypermelanosis - the opposite condition - and generic EC23.0/.y/.z pigmentation codes excluded)",
    as.character(CONDITION_DW),
    CONDITION_DW_SOURCE,
    as.character(CONDITION_RR),
    CONDITION_RR_SOURCE,
    paste(YEAR_START, "-", YEAR_END),
    "DHIS2 M&M Tracker (facility-level case records)",
    "Unadjusted, Method 1 (Facility), Method 2 (Catchment), Method 3 (Bed Capacity), Method 1b (Level 4-6), Method 5 (MOH 718), Method KHIS_NCD (Diabetic Retinopathy & Hypertensive Retinopathy only)",
    "Not applicable to the tracker-based methods - no condition-specific eye-care KHIS aggregate exists for these conditions (unlike disorders of refraction, which has a named MOH 735 Presbyopia line item); eye_clinic_data.csv only carries an undifferentiated 'Other Eye Conditions' total. Method KHIS_NCD (added below) uses the separate national NCD chronic-disease registry instead.",
    paste0(
      "Diabetic Retinopathy cases = KHIS cumulative diabetes-in-care (diabetes_htn/county-summary-data.csv, county x Year) x ",
      DR_RATE * 100, "% DR prevalence (", DR_RATE_SOURCE, "). ",
      "Hypertensive Retinopathy cases = KHIS cumulative hypertension-in-care x ",
      HR_RATE * 100, "% HR prevalence (", HR_RATE_SOURCE, "). ",
      "Each county-Year total is distributed across the tracker's pooled national demographic shape per condition (same rationale as the optical script's Method 0). ",
      "This is an EPIDEMIOLOGICAL CEILING (prevalence among the diagnosed registry population), not a utilization/demand forecast - report alongside, not in place of, the tracker-based methods. DALYs = YLD only (no independent deaths/YLL side)."
    ),
    paste0("Current Scope (0-19) = age bands ", paste(CURRENT_SCOPE_AGE_BANDS, collapse = ", "),
           "; Proposed Expansion (Adults 20+) = all remaining age bands. Drives population-linked prevalence/DALY rates, since population data has no finer resolution than 5-year bands."),
    "Tracker/population age data is banded in 5-year groups, so the exact <=18 cutoff falls inside the 15-19 band. Current Scope (0-19) is a conservative CEILING on the already-covered population; Proposed Expansion (Adults 20+) a conservative FLOOR on the newly-eligible population.",
    "age_cat: `Age years` (tracker's exact numeric age field) < 18 = '0-17 years', >= 18 = '18+ years'. Used for raw CASE COUNTS only (AgeCat_* sheets) - gives a true 18-year cut, unlike the banded age_band above. Cannot be used for rates/DALYs, since population data isn't available at single-year resolution.",
    paste0("Prevalence (per 100,000) x Disability Weight (", CONDITION_DW, ")"),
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

saveWorkbook(wb, file = OUTPUT_FILE, overwrite = TRUE)
cat("\nExcel file saved:\n  ", normalizePath(OUTPUT_FILE))

# -----------------------------------------------------------------------------
# 12. CONSOLE OUTPUT SUMMARY
# -----------------------------------------------------------------------------

cat("\n", rep("=", 100), "\n", sep = "")
cat("INTERV-SHA-2026-04-0001 - NCD & Chronic Vision Justification - FINAL SUMMARY\n")
cat(rep("=", 100), "\n\n", sep = "")

cat("CONDITIONS AND RECORD COUNTS:\n")
NCD_raw %>% count(condition, name = "Tracker Records") %>% print()

cat("\nCOMBINED AGE-BAND SPLIT (all 5 conditions, ", YEAR_START, "-", YEAR_END, "):\n", sep = "")
print(combined_age_band_totals)

cat("\nThis quantifies the 'growing NCD-related visual impairment burden' claim:\n")
cat("the Share_of_DALYs_Method5 column for 'Proposed Expansion (Adults 20+)'\n")
cat("is the share of diabetic/hypertensive retinopathy, glaucoma, cataract and\n")
cat("albinism-related visual-impairment burden currently EXCLUDED by the <=18\n")
cat("age cap.\n")

cat("\nEXACT-AGE (0-17 years vs 18+ years, tracker `Age years`) SPLIT, all 5 conditions:\n")
print(age_cat_totals)

cat("\nOUTPUT FILE:\n  ", normalizePath(OUTPUT_FILE), "\n\n")
cat("Excel Sheets:\n")
cat("  - Combined_AgeBand_Totals - headline: all 5 conditions, Current Scope (0-19, banded) vs Adults 20+ (incl. Method KHIS_NCD)\n")
cat("  - Condition_AgeBand_Totals - same split, broken out per condition (incl. Method KHIS_NCD)\n")
cat("  - AgeBand_Summary_by_Condition - condition x age band x Year\n")
cat("  - Summary_by_Method_Cond_AgeBand - method comparison with 95% CI\n")
cat("  - County_Condition_AgeBand - county-level breakdown\n")
cat("  - AgeCat_by_Condition - condition x exact age (0-17 years / 18+ years), tracker unadjusted\n")
cat("  - AgeCat_Totals_Combined - all 5 conditions, exact age (0-17 years / 18+ years), tracker unadjusted\n")
cat("  - AgeCat_ReportingMode - condition x exact age x reporting mode (cases vs deaths)\n")
cat("  - KHIS_NCD_Method_Detail - literature rate x KHIS diabetes/hypertension registry, per stratum\n")
cat("  - NCD_Vision_complete - full underlying dataset\n")
cat("  - Exclusion_Diagnostic - paediatric/non-NCD subcodes screened out, with counts\n")
cat("  - Condition_Scope_Definitions - exact ICD-11 include/exclude regex used\n")
cat("  - Metadata - justification text, DW/RR assumptions, methods\n")

cat("\n", rep("=", 100), "\n", sep = "")
cat("ANALYSIS COMPLETE - ", format(Sys.time(), "%Y-%m-%d %H:%M:%S"), "\n")
cat(rep("=", 100), "\n", sep = "")

# =============================================================================
# END OF ANALYSIS - INTERV-SHA-2026-04-0001 NCD & Chronic Vision Justification
# =============================================================================
