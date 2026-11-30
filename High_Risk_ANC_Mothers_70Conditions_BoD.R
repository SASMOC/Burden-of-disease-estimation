# =============================================================================
# High-Risk ANC Mothers - Full Condition List Burden of Disease
# =============================================================================
# Source condition list: output/high_risk_mothers_conditions.xlsx (70 clinical
# high-risk-ANC conditions/risk factors, WHO/MOH maternal health guidelines).
#
# METHOD: Method 0 (KHIS Aggregate) triangulation - the SAME logic already
# used in INTERV-RMNCAH-2026-04-0001-Preconception-care.R: for each
# county-year, the tracker's own case-mix (relative proportion of each
# condition among all matched high-risk-ANC tracker records) is preserved,
# then applied to the independent KHIS aggregate ANC population
# (First_ANC_Data.xls, "MOH 711 New ANC clients", summed across KEPH levels)
# to get the triangulated/estimated case count per condition.
#
# SCOPE NOTE (read before using): of the 70 listed items, only a subset are
# ICD-11-diagnosis-codeable and therefore extractable from the DHIS2 M&M
# tracker (df_dfs/dfs_df), which is an ICD-11-coded morbidity/mortality
# register - it has no field for demographic/historical risk factors (e.g.
# maternal age, BMI, parity, smoking, "previous X" obstetric history items).
# Every ICD-11 code below was verified against this project's own
# icd11_cleaned.xlsx reference table (not asserted from memory) before use.
# The full trackable/not-trackable breakdown, with reasons, is in the
# Condition_Coverage sheet of the output workbook - read it before treating
# any "missing" condition as an oversight.
# =============================================================================

suppressMessages({
  library(tidyverse); library(openxlsx); library(data.table); library(readxl)
})

colors_cema <- c("#27aae1", "#fe7501", "#084887", "#efca08", "#497048", "#006d77")

DISEASE_CONFIG <- list(
  label      = "High-Risk ANC Mothers (Full Condition List)",
  year_start = 2022,
  year_end   = 2025
)

# NOTE: a plain `ifelse(is.na(den)|den==0, 0, num/den)` is unsafe when `den`
# is a scalar and `num` is a vector - ifelse()'s output length matches its
# TEST argument, so a scalar den collapses the whole result to length 1 and
# R silently recycles that single value across every row of `num`. This bit
# us directly: national-level per-100k rate columns (denominator = one
# scalar total population) all came out identical across every condition
# row until this was fixed to index-assign instead.
safe_div <- function(num, den) {
  out <- num / den
  bad <- is.na(den) | den == 0
  if (length(bad) == 1 && length(out) > 1) bad <- rep(bad, length(out))
  out[bad] <- 0
  out
}
poisson_ci <- function(n, alpha = 0.05) {
  if (n == 0) return(list(lo = 0, hi = qchisq(1 - alpha, 2) / 2))
  list(lo = qchisq(alpha / 2, 2 * n) / 2, hi = qchisq(1 - alpha / 2, 2 * (n + 1)) / 2)
}
fmt_n    <- function(x) formatC(round(x, 0), format = "f", digits = 0, big.mark = ",")
fmt_ci_n <- function(est, lo, hi) paste0(fmt_n(est), " (", fmt_n(lo), " - ", fmt_n(hi), ")")

# -----------------------------------------------------------------------------
# 1. SOURCE MASTER CLEANING PIPELINE
# -----------------------------------------------------------------------------

source("master_cleaning.R")

# master_cleaning.R -> 01_helpers.R defines its OWN safe_div (the unsafe
# ifelse-based version) into the global environment, silently overwriting
# the fixed version defined above. Redefine it here, AFTER sourcing, so the
# fixed version actually wins.
safe_div <- function(num, den) {
  out <- num / den
  bad <- is.na(den) | den == 0
  if (length(bad) == 1 && length(out) > 1) bad <- rep(bad, length(out))
  out[bad] <- 0
  out
}

# -----------------------------------------------------------------------------
# 2. FULL 70-CONDITION LIST WITH ICD-11 MAPPING + TRACKABILITY
# -----------------------------------------------------------------------------
# `pattern` is NA for conditions with no ICD-11 diagnosis code (risk factors /
# obstetric history items) - these cannot be extracted from dfs_df at all.
# `dw` values are GBD 2019 proxies where no exact sequela match exists,
# following the same documented-proxy convention used throughout this
# project (see e.g. INTERV-2026-03-23-0005's dw case_when). Mechanical/
# risk-marker conditions (multiple pregnancy, malpresentation, poly/oligo-
# hydramnios, preterm labour) get dw = 0: they are not themselves disabling
# states with a GBD health-state match - they matter for delivery planning
# and fetal outcome, not maternal disability - so cases are still counted
# but contribute 0 to YLD/DALYs (documented, not silently dropped).

CONDITIONS_MASTER <- tribble(
  ~item_no, ~category, ~condition, ~pattern, ~dw, ~dw_source,

  1,  "Pre-existing maternal conditions", "Chronic hypertension", "^ja20", 0.133, "GBD 2019 - Hypertensive heart disease (proxy)",
  2,  "Pre-existing maternal conditions", "Pre-existing diabetes (Type 1 or 2)", "^ja63\\.0|^ja63\\.1", 0.049, "GBD 2019 - Diabetes mellitus (proxy)",
  3,  "Pre-existing maternal conditions", "Renal disease (CKD)", "^gb61", 0.104, "GBD 2019 - Chronic kidney disease, stage 3 (proxy)",
  4,  "Pre-existing maternal conditions", "Cardiac disease (incl. rheumatic heart disease, pulmonary hypertension)", "^ba60|^bb23|^bc40|^bc41", 0.070, "GBD 2019 - Heart failure, moderate (proxy)",
  5,  "Pre-existing maternal conditions", "Severe anaemia (Hb < 7 g/dL)", "^3a00", 0.052, "GBD 2019 - Anemia, moderate (proxy)",
  6,  "Pre-existing maternal conditions", "Epilepsy", "^8a60", 0.072, "GBD 2019 - Epilepsy, less severe, treated",
  7,  "Pre-existing maternal conditions", "Thyroid disease (hypo/hyperthyroidism)", "^5a00|^5a02", 0.050, "GBD 2019 - Generic uncomplicated disease (proxy, no exact thyroid GBD match)",
  8,  "Pre-existing maternal conditions", "Autoimmune disease (SLE)", "^4a40\\.0", 0.104, "GBD 2019 - Systemic lupus erythematosus, mild-moderate (proxy)",
  9,  "Pre-existing maternal conditions", "Antiphospholipid syndrome", "^4a45", 0.070, "GBD 2019 - Vascular disease, moderate (proxy, no exact APS GBD match)",
  10, "Pre-existing maternal conditions", "Thrombophilia (inherited or acquired)", "^3b61", 0.133, "GBD 2019 - Deep phlebothrombosis (proxy, shares thromboembolic risk profile)",
  11, "Pre-existing maternal conditions", "HIV", "^1c62", 0.221, "GBD 2019 - HIV/AIDS, symptomatic pre-AIDS (proxy)",
  12, "Pre-existing maternal conditions", "Previous caesarean section", NA, NA, "NOT TRACKABLE - obstetric history/risk factor, no ICD-11 diagnosis code exists for 'history of caesarean'; not present as a field in the M&M tracker",
  13, "Pre-existing maternal conditions", "Previous uterine surgery (e.g. myomectomy)", NA, NA, "NOT TRACKABLE - obstetric history item, no ICD-11 code found",

  14, "Obstetric history", "Previous stillbirth or neonatal death", NA, NA, "NOT TRACKABLE - obstetric history risk factor, not a current diagnosis code",
  15, "Obstetric history", "Previous preterm birth", NA, NA, "NOT TRACKABLE - obstetric history risk factor",
  16, "Obstetric history", "Previous IUGR/SGA baby", NA, NA, "NOT TRACKABLE - obstetric history risk factor",
  17, "Obstetric history", "Previous pre-eclampsia", NA, NA, "NOT TRACKABLE - history risk factor (current pre-eclampsia has its own ICD-11 code, JA24, but 'previous' as a risk marker for THIS pregnancy is not separately coded)",
  18, "Obstetric history", "Previous placental abruption", NA, NA, "NOT TRACKABLE - history risk factor (current abruption is JA8C, but 'previous' is not separately coded)",
  19, "Obstetric history", "Previous PPROM", NA, NA, "NOT TRACKABLE - history risk factor",
  20, "Obstetric history", "Cervical incompetence", "^ga15\\.6", 0, "No GBD disability weight assigned - mechanical/structural risk factor, not itself a disabling state (consistent with INTERV-2026-03-23-0005's treatment of this code)",
  21, "Obstetric history", "Previous cervical surgery (conization, LEEP)", NA, NA, "NOT TRACKABLE - obstetric history item, no ICD-11 code found",
  22, "Obstetric history", "Uterine anomalies (unicornuate, didelphys, septate)", NA, NA, "NOT TRACKABLE - no matching ICD-11 code found in this project's icd11_cleaned.xlsx reference table",
  23, "Obstetric history", "Previous PPH", NA, NA, "NOT TRACKABLE - history risk factor (current PPH is JA43, but 'previous' is not separately coded)",
  24, "Obstetric history", "Previous mid-cavity or failed instrumental delivery", NA, NA, "NOT TRACKABLE - obstetric history item, no ICD-11 code found",
  25, "Obstetric history", "Previous shoulder dystocia", NA, NA, "NOT TRACKABLE - history risk factor (current shoulder dystocia is JB06.0, but 'previous' is not separately coded)",
  26, "Obstetric history", "Recurrent pregnancy loss (>=3 miscarriages)", "^ga33", 0.05, "No exact GBD match - conservative low proxy for the reproductive/psychological morbidity of recurrent loss",

  27, "Maternal characteristics and comorbidities at booking", "Maternal age >= 35 years", NA, NA, "NOT TRACKABLE VIA ICD-11 - a demographic field, not a diagnosis; derivable directly from the tracker's own Age years field if a demographic (not condition-based) cut is wanted separately",
  28, "Maternal characteristics and comorbidities at booking", "Maternal age < 18 years", NA, NA, "NOT TRACKABLE VIA ICD-11 - demographic field, see note on row 27",
  29, "Maternal characteristics and comorbidities at booking", "BMI >= 30 (obesity)", NA, NA, "NOT TRACKABLE - no BMI field in the M&M tracker",
  30, "Maternal characteristics and comorbidities at booking", "BMI < 18.5 (underweight)", NA, NA, "NOT TRACKABLE - no BMI field in the M&M tracker",
  31, "Maternal characteristics and comorbidities at booking", "Short stature (< 150 cm)", NA, NA, "NOT TRACKABLE - no height field in the M&M tracker",
  32, "Maternal characteristics and comorbidities at booking", "Smoking", NA, NA, "NOT TRACKABLE - no smoking-status field in the M&M tracker",
  33, "Maternal characteristics and comorbidities at booking", "Substance use (alcohol, cocaine, heroin)", "^6c4[0-9a-f]", 0.235, "GBD 2019 - Drug use disorders, moderate (proxy)",
  34, "Maternal characteristics and comorbidities at booking", "Grand multiparity (>= 5)", NA, NA, "NOT TRACKABLE - no parity field in the M&M tracker, and no matching ICD-11 code found",
  35, "Maternal characteristics and comorbidities at booking", "Interpregnancy interval < 6 months", NA, NA, "NOT TRACKABLE - no interpregnancy-interval field in the M&M tracker",
  36, "Maternal characteristics and comorbidities at booking", "Interpregnancy interval > 60 months", NA, NA, "NOT TRACKABLE - no interpregnancy-interval field in the M&M tracker",
  37, "Maternal characteristics and comorbidities at booking", "Pre-existing anaemia (moderate)", "^3a00", 0.052, "Same code/dw as row 5 (Severe anaemia) - ICD-11 does not distinguish severity within this code, so the tracker cannot separate 'severe' from 'moderate' anaemia",
  38, "Maternal characteristics and comorbidities at booking", "Diabetes (pre-existing)", "^ja63\\.0|^ja63\\.1", 0.049, "Duplicate of row 2 (same code)",
  39, "Maternal characteristics and comorbidities at booking", "Cardiac disease - rheumatic", "^bc40|^bc41", 0.070, "Subset of row 4's pattern (rheumatic heart disease codes only)",
  40, "Maternal characteristics and comorbidities at booking", "Cardiac disease - congenital", NA, NA, "NOT TRACKABLE - no congenital cardiac malformation code found in this project's icd11_cleaned.xlsx reference table",
  41, "Maternal characteristics and comorbidities at booking", "Peripartum cardiomyopathy (previous or current)", "^jb44\\.3", 0.324, "GBD 2019 proxy (same tier used for placental complications in INTERV-2026-03-23-0005)",
  42, "Maternal characteristics and comorbidities at booking", "Chronic renal disease", "^gb61", 0.104, "Duplicate of row 3 (same code)",
  43, "Maternal characteristics and comorbidities at booking", "Autoimmune disease - SLE", "^4a40\\.0", 0.104, "Duplicate of row 8 (same code)",
  44, "Maternal characteristics and comorbidities at booking", "Epilepsy with pregnancy", "^8a60", 0.072, "Duplicate of row 6 (same code) - ICD-11's epilepsy chapter (8A60) does not carry a separate 'with pregnancy' subcode",
  45, "Maternal characteristics and comorbidities at booking", "Thyroid disease", "^5a00|^5a02", 0.050, "Duplicate of row 7 (same code)",
  46, "Maternal characteristics and comorbidities at booking", "Sickle cell disease", "^3a51", 0.149, "GBD 2019 - Anemia, severe (proxy for chronic haemolytic anaemia)",
  47, "Maternal characteristics and comorbidities at booking", "Sickle cell trait", "^3a51", 0.149, "NOT SEPARATELY TRACKABLE - ICD-11 code 3A51 covers sickle cell DISEASE; asymptomatic trait carriers are not a clinical diagnosis code and would not appear in a morbidity/mortality tracker. Reported under the same code as row 46 with this caveat, not as an independent estimate.",
  48, "Maternal characteristics and comorbidities at booking", "HIV", "^1c62", 0.221, "Duplicate of row 11 (same code)",
  49, "Maternal characteristics and comorbidities at booking", "Severe asthma", "^ca23", 0.133, "GBD 2019 - Asthma, uncontrolled (proxy)",
  50, "Maternal characteristics and comorbidities at booking", "Tuberculosis (active or on treatment)", "^1b1[0-4]", 0.333, "GBD 2019 - Tuberculosis without HIV, moderate (proxy)",
  69, "Maternal characteristics and comorbidities at booking", "Psychiatric disorder (severe mental illness)", NA, NA, "NOT MAPPED TO A SINGLE CODE - spans many distinct ICD-11 diagnoses (schizophrenia 6A20, bipolar 6A60, severe depression 6A70+); already covered condition-by-condition in this project's separate Mental Health Benefit / LAI Antipsychotic analyses - not re-extracted here to avoid double counting",

  51, "Pregnancy-specific and current-pregnancy risks", "Multiple pregnancy - twins", "^ja80", 0, "No GBD disability weight - multiple pregnancy is a delivery-planning risk marker, not itself a disabling maternal state",
  52, "Pregnancy-specific and current-pregnancy risks", "Multiple pregnancy - triplets or higher", "^ja80", 0, "Same code as row 51 - ICD-11's JA80 (multiple gestation) does not distinguish twin vs higher-order count",
  53, "Pregnancy-specific and current-pregnancy risks", "Placenta praevia", "^ja8b", 0.324, "GBD 2019 proxy (established elsewhere in this project)",
  54, "Pregnancy-specific and current-pregnancy risks", "Placental abruption", "^ja8c", 0.324, "GBD 2019 proxy (established elsewhere in this project)",
  55, "Pregnancy-specific and current-pregnancy risks", "Vasa praevia", "^jb08\\.3", 0.324, "GBD 2019 proxy (established elsewhere in this project)",
  56, "Pregnancy-specific and current-pregnancy risks", "Gestational diabetes", "^ja63\\.1", 0.049, "GBD 2019 - Diabetes mellitus (proxy)",
  57, "Pregnancy-specific and current-pregnancy risks", "Pre-eclampsia (developing)", "^ja24", 0.051, "GBD 2019 (established elsewhere in this project)",
  58, "Pregnancy-specific and current-pregnancy risks", "Polyhydramnios", "^ja87", 0, "No GBD disability weight - mechanical/fluid-volume risk marker, not itself disabling",
  59, "Pregnancy-specific and current-pregnancy risks", "Oligohydramnios", "^ja88\\.0", 0, "No GBD disability weight - mechanical/fluid-volume risk marker",
  60, "Pregnancy-specific and current-pregnancy risks", "Suspected fetal growth restriction (FGR)", "^ja86\\.4", 0, "Maternal-side code flags a fetal risk state; the disability burden falls on the fetus/newborn (tracked separately in neonatal analyses), not the mother directly",
  61, "Pregnancy-specific and current-pregnancy risks", "Breech presentation", "^ja82", 0, "No GBD disability weight - mechanical delivery-planning risk factor, not itself disabling",
  62, "Pregnancy-specific and current-pregnancy risks", "Transverse or unstable lie", "^ja82", 0, "Same code as row 61 - ICD-11's JA82 (malpresentation) covers both breech and unstable/transverse lie under one Level4 category",
  63, "Pregnancy-specific and current-pregnancy risks", "Previous caesarean + current pregnancy (scar pregnancy)", NA, NA, "NOT TRACKABLE - composite history+current risk factor, no matching ICD-11 code found",
  64, "Pregnancy-specific and current-pregnancy risks", "Grand multiparity with prior caesarean", NA, NA, "NOT TRACKABLE - composite risk factor, no ICD-11 code / no parity field",
  65, "Pregnancy-specific and current-pregnancy risks", "Advanced maternal age with comorbidity", NA, NA, "NOT TRACKABLE - composite derived category (age is demographic, not diagnostic; would require linking age + a separate diagnosis code, which the tracker's per-record structure does not support)",
  66, "Pregnancy-specific and current-pregnancy risks", "Multiple gestation + pre-existing hypertension", NA, NA, "NOT TRACKABLE - composite of two codes (JA80 + JA20); the tracker records one diagnosis per row, not linked co-occurrence within the same patient",
  67, "Pregnancy-specific and current-pregnancy risks", "Hyperemesis gravidarum (severe)", "^ja60\\.0|^ja60\\.1", 0.006, "GBD 2019 - Nausea and vomiting of pregnancy, mild (proxy)",
  68, "Pregnancy-specific and current-pregnancy risks", "Preterm labour (threatened or established)", "^jb00", 0, "No GBD disability weight - a labour-onset risk state; the disability burden of prematurity falls on the neonate (tracked separately), not a maternal disability state per se",
  70, "Pregnancy-specific and current-pregnancy risks", "Infection requiring treatment (malaria, UTI/pyelonephritis, syphilis)", "^1f4[0-5]|^gc08|^gb51|^jb40\\.3|^1a61|^1a62", 0.051, "Composite of 3 sub-infections (malaria 1F40-1F45, UTI/pyelonephritis GC08/GB51/JB40.3, acquired syphilis 1A61-1A62) - dw is a GBD 2019 moderate-infection proxy, not sequela-specific; see Condition_Coverage sheet for the sub-condition breakdown"
)

cat("\n", rep("=", 100), "\n", sep = "")
cat("HIGH-RISK ANC MOTHERS - FULL 70-CONDITION LIST - BURDEN OF DISEASE ANALYSIS\n")
cat(rep("=", 100), "\n\n", sep = "")

n_trackable <- sum(!is.na(CONDITIONS_MASTER$pattern))
cat("[1] Condition coverage: ", n_trackable, " of ", nrow(CONDITIONS_MASTER),
    " listed items have an ICD-11 code trackable in the M&M tracker.\n", sep = "")

TRACKABLE <- CONDITIONS_MASTER %>% filter(!is.na(pattern))
# De-duplicate by unique (condition, pattern) - several item_no rows share the
# same underlying code (documented duplicates across categories, e.g. HIV
# appears as both item 11 and item 48). Burden of disease is computed ONCE
# per unique condition/code, not once per list item, to avoid double-counting.
UNIQUE_CONDITIONS <- TRACKABLE %>%
  distinct(condition, pattern, .keep_all = TRUE) %>%
  dplyr::select(condition, category, pattern, dw, dw_source)

cat("[2] Unique trackable conditions (after de-duplicating repeated list items):",
    nrow(UNIQUE_CONDITIONS), "\n")

ALL_PATTERN <- paste(UNIQUE_CONDITIONS$pattern, collapse = "|")

# -----------------------------------------------------------------------------
# 3. FIRST ANC DATA - KHIS AGGREGATE POPULATION DENOMINATOR
# -----------------------------------------------------------------------------

cat("\n[3] Loading First ANC KHIS aggregate data (First_ANC_Data.xls)...\n")

first_anc_raw <- read_excel("First_ANC_Data.xls", sheet = 1)
names(first_anc_raw) <- c("Year", "county", "keph_level", "new_anc_clients")

first_anc_pop <- first_anc_raw %>%
  mutate(
    Year = as.integer(Year),
    county = fix_county_names(str_remove(county, " County$"))
  ) %>%
  filter(Year >= DISEASE_CONFIG$year_start, Year <= DISEASE_CONFIG$year_end) %>%
  group_by(county, Year) %>%
  summarise(anc_population = sum(new_anc_clients, na.rm = TRUE), .groups = "drop")

cat("   County-year rows:", nrow(first_anc_pop), "| Counties:", n_distinct(first_anc_pop$county), "\n")
cat("   National annual total New ANC clients:\n")
first_anc_pop %>% group_by(Year) %>% summarise(total = sum(anc_population, na.rm = TRUE), .groups = "drop") %>% print()

# -----------------------------------------------------------------------------
# 4. DATA PREPARATION - EXTRACT TRACKABLE CONDITION RECORDS FROM dfs_df
# -----------------------------------------------------------------------------

cat("\n[4] Extracting high-risk ANC condition records from DHIS2 M&M tracker...\n")

df_dfs <- dfs_df %>%
  mutate(
    number = 1,
    `Organisation unit code` = as.character(`Organisation unit code`),
    `M&MCCoD  Reporting Mode` = case_when(
      `M&MCCoD  Reporting Mode` %in% c("Mortality", "Bid", "Unknown") ~ "Mortality",
      TRUE ~ `M&MCCoD  Reporting Mode`
    )
  ) %>%
  left_join(facilities_df, by = c("Organisation unit code" = "code")) %>%
  mutate(
    `Age years categorical` = fix_age_groups(`Age years categorical`),
    county = fix_county_names(county)
  )

raw <- df_dfs %>%
  filter(gender == "female", between(`Age years`, 15, 49)) %>%
  filter(Year >= DISEASE_CONFIG$year_start, Year <= DISEASE_CONFIG$year_end) %>%
  filter(str_detect(str_to_lower(Final_Code), ALL_PATTERN)) %>%
  mutate(final_code_lower = str_to_lower(Final_Code), condition = NA_character_)

# Vectorized condition tagging - one str_detect pass per unique pattern
# (~25-30 passes total), NOT per-row rowwise iteration (which would be
# O(n_rows x n_patterns) and prohibitively slow on a tracker this size).
# First match wins, same semantics as the case_when used elsewhere in this
# project.
for (i in seq_len(nrow(UNIQUE_CONDITIONS))) {
  unmatched <- is.na(raw$condition)
  hit <- unmatched & str_detect(raw$final_code_lower, UNIQUE_CONDITIONS$pattern[i])
  raw$condition[hit] <- UNIQUE_CONDITIONS$condition[i]
}

raw <- raw %>%
  dplyr::select(-final_code_lower) %>%
  filter(!is.na(condition)) %>%
  left_join(UNIQUE_CONDITIONS %>% dplyr::select(condition, category, dw, dw_source), by = "condition") %>%
  mutate(risk_classification = "HIGH RISK")

cat("   Records found:", nrow(raw), "\n")

cat("\n[5] Condition distribution (raw tracker records):\n")
raw %>%
  group_by(category, condition) %>%
  summarise(Count = n(), .groups = "drop") %>%
  arrange(desc(Count)) %>%
  print(n = 40)

# -----------------------------------------------------------------------------
# 5. CONDITION CHARACTERISTICS (age, county, ICD-11 code, reporting mode)
# -----------------------------------------------------------------------------
# This is the "df_dfs gives the characteristics of all the conditions and
# ICD-11" part of the request - literal tracker-record characteristics,
# separate from the triangulated case-estimate section below.

cat("\n[6] Building per-condition characteristics from tracker records...\n")

condition_icd_distribution <- raw %>%
  count(condition, category, Final_Code, name = "Records") %>%
  arrange(condition, desc(Records))

condition_age_distribution <- raw %>%
  count(condition, `Age years categorical`, name = "Records") %>%
  arrange(condition, `Age years categorical`)

condition_county_distribution <- raw %>%
  count(condition, county, name = "Records") %>%
  arrange(condition, desc(Records))

condition_reporting_mode <- raw %>%
  count(condition, `M&MCCoD  Reporting Mode`, name = "Records") %>%
  pivot_wider(names_from = `M&MCCoD  Reporting Mode`, values_from = Records, values_fill = 0)

cat("   Built ICD-11 code, age, county, and reporting-mode characteristics per condition.\n")

# -----------------------------------------------------------------------------
# 6. METHOD 0 (KHIS AGGREGATE) TRIANGULATION - NATIONAL-YEAR LEVEL
# -----------------------------------------------------------------------------
# IMPORTANT FIX: an earlier version of this script triangulated at
# COUNTY-YEAR granularity (matching INTERV-RMNCAH-2026-04-0001-Preconception-
# care.R Section 6e). That produced impossible results here (e.g. >100,000
# tracker-implied TB deaths among ANC mothers over 4 years, versus Kenya's
# entire national annual TB incidence of ~140,000 across all 55M people) -
# root cause: with 26 tracked conditions spread thinly across 47 counties x 4
# years, many county-year cells have only 1-3 total tracker records, so a
# single record's "proportion of that cell" swings to 50-100% and gets
# multiplied by that county's full ANC population, one wildly unstable cell
# at a time, summed across ~180 county-year cells.
#
# FIX: triangulate at NATIONAL-YEAR level instead - one proportion per
# condition per year, computed from the full national tracker volume for
# that year (thousands of records, not 1-3), applied to the national ANC
# total for that year. This is the same fix in spirit as the preconception
# script's own "allocate proportionally, not per fragile small cell" logic,
# adapted to this condition set's sparser per-county tracker volume.

cat("\n[7] Triangulating tracker case-mix (national-year level) against First ANC KHIS aggregate...\n")

national_anc_pop <- first_anc_pop %>%
  group_by(Year) %>%
  summarise(anc_population = sum(anc_population, na.rm = TRUE), .groups = "drop")

tracker_national_year <- raw %>%
  count(Year, condition, category, `M&MCCoD  Reporting Mode`, name = "tracker_cases")

# ONLY morbidity (cases) is triangulated against the ANC population. Deaths
# are NOT: First_ANC_Data.xls has no death information at all - it is a
# visit-count aggregate (like mental_health_outpatients.xls, whose sibling
# script - INTERV-SHA-2026-04-0011 - explicitly computes NO mortality/YLL
# for exactly this reason: there is no valid ANC-population-based scaling
# for deaths when the aggregate source itself carries no death counts).
# Rescaling a "share of tracker deaths" by the full ANC population would
# imply that share of ALL ANC clients died, which is not what the tracker's
# mortality-mode records represent (facility-reported deaths, a much rarer
# event) - producing impossible death counts (an earlier version of this
# script did exactly that and got >100,000 tracker-implied TB deaths).
# Deaths are reported as raw/Unadjusted tracker counts instead, with rates
# computed against the real ANC population denominator (a legitimate rate
# calculation, not a rescaled absolute count).
year_totals_morbidity <- tracker_national_year %>%
  filter(`M&MCCoD  Reporting Mode` == "Morbidity") %>%
  group_by(Year) %>%
  summarise(total_tracker_cases = sum(tracker_cases, na.rm = TRUE), .groups = "drop")

cat("   National tracker MORBIDITY records per year (denominator for case proportions):\n")
print(as.data.frame(year_totals_morbidity))

triangulated_cases <- tracker_national_year %>%
  filter(`M&MCCoD  Reporting Mode` == "Morbidity") %>%
  left_join(year_totals_morbidity, by = "Year") %>%
  mutate(proportion = safe_div(tracker_cases, total_tracker_cases)) %>%
  left_join(national_anc_pop, by = "Year") %>%
  mutate(estimated_cases = round(anc_population * proportion, 1))

cat("   Triangulated case rows:", nrow(triangulated_cases), "\n")

# -----------------------------------------------------------------------------
# 7. BURDEN OF DISEASE - MORBIDITY (YLD) AND MORTALITY (YLL)
# -----------------------------------------------------------------------------

cat("\n[8] Computing morbidity (YLD) and mortality (YLL)...\n")

life_expectancy_national <- fread("https://warehouse.cema.africa/api/v2/dataset/life-expenctancy/CKmbjJIQYe0?fmt=csv") %>%
  filter(sex == "female", age_group %in% c("15-19","20-24","25-29","30-34","35-39","40-44","45-49")) %>%
  group_by(year_le) %>%
  summarise(life_expectancy = weighted.mean(life_expectancy, w = population, na.rm = TRUE), .groups = "drop")

morbidity_by_condition <- triangulated_cases %>%
  left_join(UNIQUE_CONDITIONS %>% dplyr::select(condition, dw), by = "condition") %>%
  mutate(cases = estimated_cases, population = anc_population) %>%
  mutate(prevalence_per_100k = safe_div(cases, population) * 1e5, yld = cases * dw) %>%
  dplyr::select(condition, category, Year, cases, population, dw, prevalence_per_100k, yld)

mortality_by_condition <- tracker_national_year %>%
  filter(`M&MCCoD  Reporting Mode` == "Mortality") %>%
  left_join(national_anc_pop, by = "Year") %>%
  left_join(life_expectancy_national, by = c("Year" = "year_le")) %>%
  mutate(deaths = tracker_cases, population = anc_population) %>%
  mutate(mortality_per_100k = safe_div(deaths, population) * 1e5, yll = deaths * life_expectancy) %>%
  dplyr::select(condition, category, Year, deaths, population, life_expectancy, mortality_per_100k, yll)

# -----------------------------------------------------------------------------
# 8. COMPLETE PER-CONDITION BURDEN (pooled 2022-2025 + annual)
# -----------------------------------------------------------------------------

cat("\n[9] Building complete per-condition burden of disease with DALYs...\n")

total_anc_population <- first_anc_pop %>%
  distinct(county, Year, anc_population) %>%
  summarise(total = sum(anc_population, na.rm = TRUE)) %>% pull(total)

condition_burden <- morbidity_by_condition %>%
  group_by(condition, category) %>%
  summarise(cases = sum(cases, na.rm = TRUE), yld = sum(yld, na.rm = TRUE), .groups = "drop") %>%
  full_join(
    mortality_by_condition %>% group_by(condition, category) %>%
      summarise(deaths = sum(deaths, na.rm = TRUE), yll = sum(yll, na.rm = TRUE), .groups = "drop"),
    by = c("condition", "category")
  ) %>%
  right_join(UNIQUE_CONDITIONS %>% dplyr::select(condition, category, dw, dw_source), by = c("condition", "category")) %>%
  mutate(across(c(cases, yld, deaths, yll), ~ replace_na(.x, 0))) %>%
  mutate(
    dalys = yld + yll,
    prevalence_per_100k = round(safe_div(cases, total_anc_population) * 1e5, 2),
    mortality_per_100k = round(safe_div(deaths, total_anc_population) * 1e5, 2),
    daly_rate_per_100k = round(safe_div(dalys, total_anc_population) * 1e5, 2),
    cfr_pct = round(safe_div(deaths, cases + deaths) * 100, 2),
    pct_of_total_cases = round(safe_div(cases, sum(cases)) * 100, 2)
  ) %>%
  arrange(desc(cases))

condition_burden_ci <- condition_burden %>%
  rowwise() %>%
  mutate(
    ci_cases = list(poisson_ci(round(cases))),
    ci_deaths = list(poisson_ci(round(deaths))),
    ci_dalys = list(poisson_ci(round(dalys)))
  ) %>%
  ungroup() %>%
  mutate(
    Cases_CI = fmt_ci_n(cases, sapply(ci_cases, `[[`, "lo"), sapply(ci_cases, `[[`, "hi")),
    Deaths_CI = fmt_ci_n(deaths, sapply(ci_deaths, `[[`, "lo"), sapply(ci_deaths, `[[`, "hi")),
    DALYs_CI = fmt_ci_n(dalys, sapply(ci_dalys, `[[`, "lo"), sapply(ci_dalys, `[[`, "hi"))
  ) %>%
  dplyr::select(-ci_cases, -ci_deaths, -ci_dalys)

cat("\n=== Complete per-condition burden of disease (Method 0, KHIS Aggregate triangulated) ===\n")
print(as.data.frame(condition_burden %>%
  dplyr::select(condition, category, cases, deaths, yld, yll, dalys, prevalence_per_100k,
                mortality_per_100k, daly_rate_per_100k, pct_of_total_cases)))

# -----------------------------------------------------------------------------
# 9. ANNUAL (PER-YEAR) BURDEN BY CONDITION
# -----------------------------------------------------------------------------

cat("\n[10] Computing annual burden by condition...\n")

condition_burden_by_year <- morbidity_by_condition %>%
  dplyr::select(condition, category, Year, cases, yld) %>%
  full_join(
    mortality_by_condition %>% dplyr::select(condition, category, Year, deaths, yll),
    by = c("condition", "category", "Year")
  ) %>%
  mutate(across(where(is.numeric), ~ replace_na(.x, 0))) %>%
  mutate(dalys = round(yld + yll, 2)) %>%
  left_join(
    first_anc_pop %>% group_by(Year) %>% summarise(population_total = sum(anc_population, na.rm = TRUE), .groups = "drop"),
    by = "Year"
  ) %>%
  mutate(
    prevalence_per_100k = round(safe_div(cases, population_total) * 1e5, 2),
    mortality_per_100k = round(safe_div(deaths, population_total) * 1e5, 2),
    daly_rate_per_100k = round(safe_div(dalys, population_total) * 1e5, 2)
  ) %>%
  dplyr::select(condition, category, Year, cases, deaths, yld, yll, dalys,
                prevalence_per_100k, mortality_per_100k, daly_rate_per_100k) %>%
  arrange(condition, Year)

cat("\n=== Annual burden by condition (2022-2025), top 10 by pooled cases ===\n")
top10 <- condition_burden %>% arrange(desc(cases)) %>% dplyr::slice(1:10) %>% pull(condition)
print(as.data.frame(condition_burden_by_year %>% filter(condition %in% top10)))

# -----------------------------------------------------------------------------
# 10. CATEGORY-LEVEL SUMMARY
# -----------------------------------------------------------------------------

category_summary <- condition_burden %>%
  group_by(category) %>%
  summarise(
    n_conditions = n(),
    cases = sum(cases, na.rm = TRUE),
    deaths = sum(deaths, na.rm = TRUE),
    dalys = round(sum(dalys, na.rm = TRUE), 1),
    .groups = "drop"
  ) %>%
  arrange(desc(cases))

cat("\n=== Category-level summary ===\n")
print(as.data.frame(category_summary))

# -----------------------------------------------------------------------------
# 10b. EXPERT 9-CONDITION VIEW (+ "Other" for everything else)
# -----------------------------------------------------------------------------
# Regroups the 26 unique trackable conditions above into the original
# expert-identified 9-condition list for this package (Cardiovascular
# disease, Hypertensive disorder, Chronic asthma, Anaemia, Diabetes, Sickle
# Cell Disease, Deep Venous Thrombosis, Hyperthyroidism, Neurological
# Epilepsy - the same list behind INTERV-High-Risk-ANC-Comorbidities and
# output/expert conditions_listed anc -high-riskxlsx.xlsx), with every other
# trackable condition from the fuller 70-item list collapsed into "Other".
# Built on the SAME triangulated/corrected condition_burden data above - not
# a re-run with different methodology.

EXPERT9_MAP <- tribble(
  ~condition, ~expert9_group,
  "Cardiac disease (incl. rheumatic heart disease, pulmonary hypertension)", "Cardiovascular disease",
  "Cardiac disease - rheumatic",                                            "Cardiovascular disease",
  "Peripartum cardiomyopathy (previous or current)",                        "Cardiovascular disease",
  "Chronic hypertension",                                                   "Hypertensive disorder",
  "Severe asthma",                                                          "Chronic asthma",
  "Severe anaemia (Hb < 7 g/dL)",                                           "Anaemia",
  "Pre-existing anaemia (moderate)",                                        "Anaemia",
  "Pre-existing diabetes (Type 1 or 2)",                                    "Diabetes",
  "Diabetes (pre-existing)",                                                "Diabetes",
  "Gestational diabetes",                                                   "Diabetes",
  "Sickle cell disease",                                                    "Sicke Cell Disease",
  "Sickle cell trait",                                                      "Sicke Cell Disease",
  "Thrombophilia (inherited or acquired)",                                  "Deep Venous Thrombosis",
  "Antiphospholipid syndrome",                                              "Deep Venous Thrombosis",
  "Thyroid disease (hypo/hyperthyroidism)",                                 "Hyperthyroidism",
  "Thyroid disease",                                                        "Hyperthyroidism",
  "Epilepsy",                                                               "Neurological Epilepsy",
  "Epilepsy with pregnancy",                                                "Neurological Epilepsy"
)
# Note: no condition in the trackable 26 carries the general BD71 "Deep vein
# thrombosis" code itself (BD71 was not one of the 70 listed items) - the
# Deep Venous Thrombosis bucket here is populated by its two clinically
# related VTE-risk conditions that ARE on the 70-item list (thrombophilia,
# antiphospholipid syndrome). If a direct BD71-coded figure is needed, see
# INTERV-High-Risk-ANC-Comorbidities_Burden_of_Disease.R, which tracks BD71
# directly.

cat("\n[10b] Regrouping into the expert 9-condition list + Other...\n")

condition_burden_expert9 <- condition_burden %>%
  left_join(EXPERT9_MAP, by = "condition") %>%
  mutate(expert9_group = ifelse(is.na(expert9_group), "Other", expert9_group)) %>%
  group_by(expert9_group) %>%
  summarise(
    n_conditions_included = n(),
    cases = sum(cases, na.rm = TRUE),
    deaths = sum(deaths, na.rm = TRUE),
    yld = sum(yld, na.rm = TRUE),
    yll = sum(yll, na.rm = TRUE),
    dalys = sum(dalys, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(
    prevalence_per_100k = round(safe_div(cases, total_anc_population) * 1e5, 2),
    mortality_per_100k = round(safe_div(deaths, total_anc_population) * 1e5, 2),
    daly_rate_per_100k = round(safe_div(dalys, total_anc_population) * 1e5, 2),
    pct_of_total_cases = round(safe_div(cases, sum(cases)) * 100, 2)
  ) %>%
  mutate(expert9_group = factor(expert9_group,
    levels = c("Cardiovascular disease", "Hypertensive disorder", "Chronic asthma", "Anaemia",
               "Diabetes", "Sicke Cell Disease", "Deep Venous Thrombosis", "Hyperthyroidism",
               "Neurological Epilepsy", "Other"))) %>%
  arrange(expert9_group)

cat("\n=== Expert 9-condition + Other summary ===\n")
print(as.data.frame(condition_burden_expert9))

# Which of the 26 unique conditions fell into "Other" (for transparency)
other_conditions_detail <- condition_burden %>%
  left_join(EXPERT9_MAP, by = "condition") %>%
  filter(is.na(expert9_group)) %>%
  dplyr::select(condition, category, cases, deaths, dalys) %>%
  arrange(desc(cases))

cat("\n=== Conditions folded into 'Other' (", nrow(other_conditions_detail), " of ", nrow(condition_burden), ") ===\n", sep = "")
print(as.data.frame(other_conditions_detail))

# -----------------------------------------------------------------------------
# 11. VISUALIZATIONS
# -----------------------------------------------------------------------------

cat("\n[11] Generating visualizations (CEMA palette)...\n")

dir.create("Outputs/Plots/High_Risk_ANC_70Conditions", showWarnings = FALSE, recursive = TRUE)

# -----------------------------------------------------------------------------
# 10c. TOP 20 LEADING CAUSES OF HIGH-RISK ANC IN KENYA, NARROWED TO THE 9
# -----------------------------------------------------------------------------
# Two-panel view: (1) the top 20 conditions by estimated cases from the FULL
# trackable list (26 conditions), with the expert-identified 9 highlighted
# in the CEMA palette against everything else in grey - shows where the 9
# actually rank among all leading causes; (2) the same 9, narrowed down and
# shown on their own.

top20_leading <- condition_burden %>%
  filter(cases > 0) %>%
  arrange(desc(cases)) %>%
  dplyr::slice(1:20) %>%
  left_join(EXPERT9_MAP, by = "condition") %>%
  mutate(
    is_expert9 = !is.na(expert9_group),
    highlight_group = ifelse(is_expert9, condition, "Not in the expert 9")
  )

cat("\n[10c] Top 20 leading causes of high-risk ANC (national-year triangulated cases):\n")
print(as.data.frame(top20_leading %>% dplyr::select(condition, category, cases, is_expert9)))
cat("   Of the top 20, ", sum(top20_leading$is_expert9), " are among the expert 9.\n", sep = "")

p_top20_highlight <- ggplot(top20_leading, aes(x = reorder(condition, cases), y = cases, fill = is_expert9)) +
  geom_col() +
  coord_flip() +
  scale_fill_manual(values = c(`TRUE` = colors_cema[2], `FALSE` = "grey75"),
                     labels = c(`TRUE` = "One of the expert 9", `FALSE` = "Other leading cause"),
                     name = NULL) +
  labs(
    title = "Top 20 Leading Causes of High-Risk ANC in Kenya",
    subtitle = "Estimated cases (Method 0, KHIS Aggregate/First ANC triangulation), pooled 2022-2025 - expert 9 highlighted",
    x = NULL, y = "Estimated cases"
  ) +
  theme_minimal(base_size = 12) +
  theme(panel.grid.major.y = element_blank(), panel.grid.minor = element_blank(),
        plot.title = element_text(face = "bold", size = 15),
        plot.subtitle = element_text(size = 9, color = "grey40"),
        legend.position = "top")
ggsave("Outputs/Plots/High_Risk_ANC_70Conditions/Top20_Leading_Causes_Expert9_Highlighted.png",
       p_top20_highlight, width = 11, height = 9, dpi = 300)

p_narrowed_to_9 <- top20_leading %>%
  filter(is_expert9) %>%
  ggplot(aes(x = reorder(condition, cases), y = cases, fill = expert9_group)) +
  geom_col(show.legend = FALSE) +
  coord_flip() +
  scale_fill_manual(values = colors_cema) +
  labs(
    title = "Narrowed to the Expert 9: Which Made the Top 20?",
    subtitle = paste0(sum(top20_leading$is_expert9), " of the 9 expert-identified conditions rank in Kenya's top 20 leading causes of high-risk ANC"),
    x = NULL, y = "Estimated cases"
  ) +
  theme_minimal(base_size = 12) +
  theme(panel.grid.major.y = element_blank(), panel.grid.minor = element_blank(),
        plot.title = element_text(face = "bold", size = 15),
        plot.subtitle = element_text(size = 9, color = "grey40"))
ggsave("Outputs/Plots/High_Risk_ANC_70Conditions/Narrowed_to_Expert9_within_Top20.png",
       p_narrowed_to_9, width = 10, height = 5, dpi = 300)

p_cases_by_condition <- condition_burden %>%
  filter(cases > 0) %>%
  ggplot(aes(x = reorder(condition, cases), y = cases, fill = category)) +
  geom_col() +
  coord_flip() +
  scale_fill_manual(values = colors_cema, name = "Category") +
  labs(
    title = "High-Risk ANC Mothers - Estimated Cases by Condition",
    subtitle = "Method 0 (KHIS Aggregate/First ANC triangulation), pooled 2022-2025",
    x = NULL, y = "Estimated cases",
    caption = "Source: DHIS2 M&M tracker case-mix, rescaled to First ANC KHIS aggregate population."
  ) +
  theme_minimal(base_size = 11) +
  theme(panel.grid.major.y = element_blank(), panel.grid.minor = element_blank(),
        plot.title = element_text(face = "bold", size = 15),
        plot.subtitle = element_text(size = 10, color = "grey40"),
        plot.caption = element_text(size = 8, color = "grey50", hjust = 0),
        legend.position = "top")
ggsave("Outputs/Plots/High_Risk_ANC_70Conditions/Cases_by_Condition.png", p_cases_by_condition,
       width = 12, height = 14, dpi = 300)

p_category_cases <- ggplot(category_summary, aes(x = reorder(category, cases), y = cases, fill = category)) +
  geom_col(show.legend = FALSE) +
  coord_flip() +
  scale_fill_manual(values = colors_cema) +
  labs(
    title = "High-Risk ANC Mothers - Estimated Cases by Category",
    subtitle = "Method 0 (KHIS Aggregate/First ANC triangulation), pooled 2022-2025",
    x = NULL, y = "Estimated cases"
  ) +
  theme_minimal(base_size = 13) +
  theme(panel.grid.major.y = element_blank(), panel.grid.minor = element_blank(),
        plot.title = element_text(face = "bold", size = 16),
        plot.subtitle = element_text(size = 11, color = "grey40"))
ggsave("Outputs/Plots/High_Risk_ANC_70Conditions/Cases_by_Category.png", p_category_cases,
       width = 10, height = 6, dpi = 300)

expert9_colors <- setNames(rep(colors_cema, length.out = nlevels(condition_burden_expert9$expert9_group)),
                            levels(condition_burden_expert9$expert9_group))
expert9_colors["Other"] <- "grey60"

p_expert9_cases <- ggplot(condition_burden_expert9, aes(x = expert9_group, y = cases, fill = expert9_group)) +
  geom_col(show.legend = FALSE) +
  coord_flip() +
  scale_x_discrete(limits = rev(levels(condition_burden_expert9$expert9_group))) +
  scale_fill_manual(values = expert9_colors) +
  labs(
    title = "High-Risk ANC Mothers - Estimated Cases by Condition (Expert 9 + Other)",
    subtitle = "Method 0 (KHIS Aggregate/First ANC triangulation), pooled 2022-2025",
    x = NULL, y = "Estimated cases",
    caption = "'Other' = all remaining trackable conditions from the 70-item list not in the expert 9 (see Other_Conditions_Detail sheet)."
  ) +
  theme_minimal(base_size = 13) +
  theme(panel.grid.major.y = element_blank(), panel.grid.minor = element_blank(),
        plot.title = element_text(face = "bold", size = 15),
        plot.subtitle = element_text(size = 10, color = "grey40"),
        plot.caption = element_text(size = 8, color = "grey50", hjust = 0))
ggsave("Outputs/Plots/High_Risk_ANC_70Conditions/Cases_by_Expert9_Condition.png", p_expert9_cases,
       width = 11, height = 6, dpi = 300)

p_expert9_dalys <- ggplot(condition_burden_expert9, aes(x = expert9_group, y = dalys, fill = expert9_group)) +
  geom_col(show.legend = FALSE) +
  coord_flip() +
  scale_x_discrete(limits = rev(levels(condition_burden_expert9$expert9_group))) +
  scale_fill_manual(values = expert9_colors) +
  labs(
    title = "High-Risk ANC Mothers - Total DALYs by Condition (Expert 9 + Other)",
    subtitle = "Pooled 2022-2025",
    x = NULL, y = "DALYs"
  ) +
  theme_minimal(base_size = 13) +
  theme(panel.grid.major.y = element_blank(), panel.grid.minor = element_blank(),
        plot.title = element_text(face = "bold", size = 15),
        plot.subtitle = element_text(size = 10, color = "grey40"))
ggsave("Outputs/Plots/High_Risk_ANC_70Conditions/DALYs_by_Expert9_Condition.png", p_expert9_dalys,
       width = 11, height = 6, dpi = 300)

p_dalys <- condition_burden %>%
  filter(dalys > 0) %>%
  ggplot(aes(x = reorder(condition, dalys), y = dalys, fill = category)) +
  geom_col() +
  coord_flip() +
  scale_fill_manual(values = colors_cema, name = "Category") +
  labs(
    title = "High-Risk ANC Mothers - Total DALYs by Condition",
    subtitle = "Conditions with dw = 0 (mechanical/risk-marker states) excluded - see Metadata",
    x = NULL, y = "DALYs"
  ) +
  theme_minimal(base_size = 11) +
  theme(panel.grid.major.y = element_blank(), panel.grid.minor = element_blank(),
        plot.title = element_text(face = "bold", size = 15),
        plot.subtitle = element_text(size = 10, color = "grey40"),
        legend.position = "top")
ggsave("Outputs/Plots/High_Risk_ANC_70Conditions/DALYs_by_Condition.png", p_dalys,
       width = 12, height = 10, dpi = 300)

p_icd_records <- condition_icd_distribution %>%
  group_by(condition, category) %>%
  summarise(n_icd_codes = n_distinct(Final_Code), total_records = sum(Records), .groups = "drop") %>%
  filter(total_records > 0) %>%
  ggplot(aes(x = reorder(condition, total_records), y = total_records, fill = category)) +
  geom_col() +
  coord_flip() +
  scale_fill_manual(values = colors_cema, name = "Category") +
  labs(
    title = "High-Risk ANC Mothers - Raw Tracker Records by Condition",
    subtitle = "Unweighted DHIS2 M&M tracker record counts (before KHIS Aggregate triangulation), 2022-2025",
    x = NULL, y = "Tracker records"
  ) +
  theme_minimal(base_size = 11) +
  theme(panel.grid.major.y = element_blank(), panel.grid.minor = element_blank(),
        plot.title = element_text(face = "bold", size = 15),
        plot.subtitle = element_text(size = 9, color = "grey40"),
        legend.position = "top")
ggsave("Outputs/Plots/High_Risk_ANC_70Conditions/Raw_Tracker_Records_by_Condition.png", p_icd_records,
       width = 12, height = 14, dpi = 300)

p_coverage <- CONDITIONS_MASTER %>%
  mutate(trackable = ifelse(is.na(pattern), "Not trackable (risk factor/history, no ICD-11 code)", "Trackable (ICD-11 coded)")) %>%
  count(category, trackable) %>%
  ggplot(aes(x = category, y = n, fill = trackable)) +
  geom_col(position = "stack") +
  coord_flip() +
  scale_fill_manual(values = c(colors_cema[2], colors_cema[1]), name = NULL) +
  labs(
    title = "High-Risk ANC Mothers - Condition-List Coverage",
    subtitle = paste0(n_trackable, " of ", nrow(CONDITIONS_MASTER), " listed items are ICD-11-diagnosis-codeable and extractable from the M&M tracker"),
    x = NULL, y = "Number of listed items"
  ) +
  theme_minimal(base_size = 12) +
  theme(panel.grid.major.y = element_blank(), panel.grid.minor = element_blank(),
        plot.title = element_text(face = "bold", size = 15),
        plot.subtitle = element_text(size = 10, color = "grey40"),
        legend.position = "top")
ggsave("Outputs/Plots/High_Risk_ANC_70Conditions/Condition_List_Coverage.png", p_coverage,
       width = 11, height = 6, dpi = 300)

cat("   Saved 9 plots to Outputs/Plots/High_Risk_ANC_70Conditions/\n")

# -----------------------------------------------------------------------------
# 11b. KEPH LEVEL 4-6 FACILITIES ONLY - RE-TRIANGULATED
# -----------------------------------------------------------------------------
# Restricts BOTH sides of the triangulation to Level 4-6 facilities (hospitals
# and above, excluding dispensaries/health centres at Level 1-3): the tracker
# records (via keph_level_name, same classification logic used elsewhere in
# this project - e.g. the Bayesian section of INTERV-High-Risk-ANC-
# Comorbidities_Burden_of_Disease.R) AND the First ANC population denominator
# (First_ANC_Data.xls carries its own KEPH-level breakdown, so this is a
# genuine like-for-like restriction, not cases-restricted-but-population-not).

cat("\n[11b] Restricting to KEPH Level 4-6 facilities and re-triangulating...\n")

raw_l46 <- raw %>%
  mutate(
    keph_level_code = case_when(
      str_detect(keph_level_name, "6") ~ 6,
      str_detect(keph_level_name, "5") ~ 5,
      str_detect(keph_level_name, "4") ~ 4,
      TRUE ~ NA_real_
    )
  ) %>%
  filter(keph_level_code %in% c(4, 5, 6))

cat("   Records at Level 4-6:", nrow(raw_l46), "of", nrow(raw), "total (",
    round(nrow(raw_l46) / nrow(raw) * 100, 1), "%)\n")

national_anc_pop_l46 <- first_anc_raw %>%
  mutate(Year = as.integer(Year)) %>%
  filter(Year >= DISEASE_CONFIG$year_start, Year <= DISEASE_CONFIG$year_end,
         keph_level %in% c("KEPH Level 4", "KEPH Level 5", "KEPH Level 6")) %>%
  group_by(Year) %>%
  summarise(anc_population = sum(new_anc_clients, na.rm = TRUE), .groups = "drop")

cat("   First ANC (Level 4-6 only) population by year:\n")
print(as.data.frame(national_anc_pop_l46))

tracker_national_year_l46 <- raw_l46 %>%
  count(Year, condition, category, `M&MCCoD  Reporting Mode`, name = "tracker_cases")

year_totals_morbidity_l46 <- tracker_national_year_l46 %>%
  filter(`M&MCCoD  Reporting Mode` == "Morbidity") %>%
  group_by(Year) %>%
  summarise(total_tracker_cases = sum(tracker_cases, na.rm = TRUE), .groups = "drop")

triangulated_cases_l46 <- tracker_national_year_l46 %>%
  filter(`M&MCCoD  Reporting Mode` == "Morbidity") %>%
  left_join(year_totals_morbidity_l46, by = "Year") %>%
  mutate(proportion = safe_div(tracker_cases, total_tracker_cases)) %>%
  left_join(national_anc_pop_l46, by = "Year") %>%
  mutate(estimated_cases = round(anc_population * proportion, 1))

morbidity_by_condition_l46 <- triangulated_cases_l46 %>%
  left_join(UNIQUE_CONDITIONS %>% dplyr::select(condition, dw), by = "condition") %>%
  mutate(cases = estimated_cases) %>%
  dplyr::select(condition, category, Year, cases, dw)

mortality_by_condition_l46 <- tracker_national_year_l46 %>%
  filter(`M&MCCoD  Reporting Mode` == "Mortality") %>%
  left_join(national_anc_pop_l46, by = "Year") %>%
  left_join(life_expectancy_national, by = c("Year" = "year_le")) %>%
  mutate(deaths = tracker_cases) %>%
  dplyr::select(condition, category, Year, deaths, life_expectancy)

total_anc_population_l46 <- sum(national_anc_pop_l46$anc_population, na.rm = TRUE)

condition_burden_l46 <- morbidity_by_condition_l46 %>%
  group_by(condition, category) %>%
  summarise(cases = sum(cases, na.rm = TRUE), dw = first(dw), .groups = "drop") %>%
  mutate(yld = cases * dw) %>%
  full_join(
    mortality_by_condition_l46 %>% group_by(condition, category) %>%
      summarise(deaths = sum(deaths, na.rm = TRUE), life_expectancy = mean(life_expectancy, na.rm = TRUE), .groups = "drop") %>%
      mutate(yll = deaths * life_expectancy),
    by = c("condition", "category")
  ) %>%
  right_join(UNIQUE_CONDITIONS %>% dplyr::select(condition, category), by = c("condition", "category")) %>%
  mutate(across(c(cases, yld, deaths, yll), ~ replace_na(.x, 0))) %>%
  mutate(
    dalys = yld + yll,
    prevalence_per_100k = round(safe_div(cases, total_anc_population_l46) * 1e5, 2),
    mortality_per_100k = round(safe_div(deaths, total_anc_population_l46) * 1e5, 2),
    daly_rate_per_100k = round(safe_div(dalys, total_anc_population_l46) * 1e5, 2),
    cfr_pct = round(safe_div(deaths, cases + deaths) * 100, 2),
    pct_of_total_cases = round(safe_div(cases, sum(cases)) * 100, 2)
  ) %>%
  arrange(desc(cases))

condition_burden_l46_ci <- condition_burden_l46 %>%
  rowwise() %>%
  mutate(
    ci_cases = list(poisson_ci(round(cases))),
    ci_deaths = list(poisson_ci(round(deaths))),
    ci_dalys = list(poisson_ci(round(dalys)))
  ) %>%
  ungroup() %>%
  mutate(
    Cases_CI = fmt_ci_n(cases, sapply(ci_cases, `[[`, "lo"), sapply(ci_cases, `[[`, "hi")),
    Deaths_CI = fmt_ci_n(deaths, sapply(ci_deaths, `[[`, "lo"), sapply(ci_deaths, `[[`, "hi")),
    DALYs_CI = fmt_ci_n(dalys, sapply(ci_dalys, `[[`, "lo"), sapply(ci_dalys, `[[`, "hi"))
  ) %>%
  dplyr::select(-ci_cases, -ci_deaths, -ci_dalys)

cat("\n=== KEPH Level 4-6 ONLY: full per-condition burden of disease (all 26 conditions) ===\n")
print(as.data.frame(condition_burden_l46 %>%
  dplyr::select(condition, category, cases, deaths, yld, yll, dalys, prevalence_per_100k,
                mortality_per_100k, daly_rate_per_100k, cfr_pct, pct_of_total_cases)))

condition_burden_expert9_l46 <- condition_burden_l46 %>%
  left_join(EXPERT9_MAP, by = "condition") %>%
  mutate(expert9_group = ifelse(is.na(expert9_group), "Other", expert9_group)) %>%
  group_by(expert9_group) %>%
  summarise(cases = sum(cases, na.rm = TRUE), deaths = sum(deaths, na.rm = TRUE),
            dalys = round(sum(dalys, na.rm = TRUE), 1), .groups = "drop") %>%
  mutate(
    prevalence_per_100k = round(safe_div(cases, total_anc_population_l46) * 1e5, 2),
    mortality_per_100k = round(safe_div(deaths, total_anc_population_l46) * 1e5, 2),
    pct_of_total_cases = round(safe_div(cases, sum(cases)) * 100, 2),
    pct_of_total_deaths = round(safe_div(deaths, sum(deaths)) * 100, 2),
    pct_of_total_dalys = round(safe_div(dalys, sum(dalys)) * 100, 2)
  ) %>%
  mutate(expert9_group = factor(expert9_group,
    levels = c("Cardiovascular disease", "Hypertensive disorder", "Chronic asthma", "Anaemia",
               "Diabetes", "Sicke Cell Disease", "Deep Venous Thrombosis", "Hyperthyroidism",
               "Neurological Epilepsy", "Other"))) %>%
  arrange(expert9_group)

cat("\n=== KEPH Level 4-6 ONLY: Expert 9-condition + Other, with proportions ===\n")
print(as.data.frame(condition_burden_expert9_l46))

# -----------------------------------------------------------------------------
# 12. EXPORT TO EXCEL
# -----------------------------------------------------------------------------

cat("\n[12] Exporting results to Excel...\n")

OUTPUT_FILE <- file.path("Outputs", paste0("High_Risk_ANC_Mothers_70Conditions_BoD_",
                                            format(Sys.Date(), "%Y%m%d"), ".xlsx"))

wb <- createWorkbook()
header_style <- createStyle(fgFill = "#1A3C5E", fontColour = "#FFFFFF", textDecoration = "bold",
                             halign = "center", valign = "center", wrapText = TRUE,
                             fontSize = 11, fontName = "Calibri")

write_sheet <- function(wb, sheet_name, data_df) {
  addWorksheet(wb, sheetName = sheet_name, gridLines = FALSE)
  writeDataTable(wb, sheet = sheet_name, x = data_df, tableStyle = "TableStyleMedium2",
                 headerStyle = header_style, withFilter = TRUE, bandedRows = TRUE)
  setColWidths(wb, sheet_name, cols = seq_along(names(data_df)), widths = "auto")
  freezePane(wb, sheet_name, firstRow = TRUE)
}

write_sheet(wb, "Condition_Coverage", CONDITIONS_MASTER %>%
              mutate(trackable = ifelse(is.na(pattern), "NOT TRACKABLE", "TRACKABLE")) %>%
              dplyr::select(item_no, category, condition, trackable, icd11_pattern = pattern, dw, dw_source))
write_sheet(wb, "Condition_Burden", condition_burden)
write_sheet(wb, "Condition_Burden_with_CI", condition_burden_ci)
write_sheet(wb, "Condition_Burden_by_Year", condition_burden_by_year)
write_sheet(wb, "Category_Summary", category_summary)
write_sheet(wb, "Expert9_plus_Other", condition_burden_expert9 %>% mutate(expert9_group = as.character(expert9_group)))
write_sheet(wb, "Other_Conditions_Detail", other_conditions_detail)
write_sheet(wb, "Expert9_Mapping", EXPERT9_MAP)
write_sheet(wb, "Expert9_KEPH_L4-6_Only", condition_burden_expert9_l46 %>% mutate(expert9_group = as.character(expert9_group)))
write_sheet(wb, "Top20_Leading_Causes", top20_leading %>% dplyr::select(condition, category, cases, deaths, dalys, is_expert9, expert9_group))
write_sheet(wb, "Condition_Burden_KEPH_L4-6", condition_burden_l46)
write_sheet(wb, "Burden_KEPH_L4-6_with_CI", condition_burden_l46_ci)
write_sheet(wb, "Char_ICD11_Codes", condition_icd_distribution)
write_sheet(wb, "Char_Age_Distribution", condition_age_distribution)
write_sheet(wb, "Char_County_Distribution", condition_county_distribution)
write_sheet(wb, "Char_Reporting_Mode", condition_reporting_mode)
write_sheet(wb, "First_ANC_Population", first_anc_pop)

metadata <- tibble(
  Parameter = c("Package", "Source Condition List", "Target Population", "Risk Classification",
                "Case Estimation Method", "Mortality Method", "Population Denominator Source",
                "Conditions Trackable", "Data source (tracker)", "Time Period", "Date generated"),
  Value = c(
    "High-Risk ANC Mothers - Full Condition List Burden of Disease",
    "output/high_risk_mothers_conditions.xlsx (70 conditions, WHO/MOH maternal health guidelines)",
    "Women of reproductive age (15-49 years) at ANC",
    "HIGH RISK",
    "Method 0 (KHIS Aggregate/First ANC triangulation), NATIONAL-YEAR level - the tracker's national case-mix proportion for each condition-year is applied to the national First ANC population for that year. County-year-level triangulation was tried first and rejected: with 26 conditions spread across 47 counties, most county-year cells had only 1-3 tracker records, so a single record's 'share of that cell' swung to 50-100% and, multiplied by that county's full ANC population, produced impossible results (e.g. >100,000 tracker-implied TB deaths). National-year pooling uses thousands of records per denominator instead of 1-3, eliminating that instability.",
    "Deaths are Unadjusted (raw) tracker counts, NOT triangulated against the ANC population - First_ANC_Data.xls is a pure visit-count aggregate with no death information at all (same reasoning as INTERV-SHA-2026-04-0011's Outpatient Mental Health Benefit, which computes no mortality/YLL for the same kind of source). Rescaling a 'share of tracker deaths' by the full ANC population would imply that share of ALL ANC clients died, which the data does not support. Mortality rates ARE still computed (raw deaths / ANC population x 100k) - only the absolute death COUNT is left unscaled.",
    "First_ANC_Data.xls (KHIS aggregate, 'MOH 711 New ANC clients', summed across KEPH levels 1-6, by county-year)",
    paste0(n_trackable, " of ", nrow(CONDITIONS_MASTER), " listed items (", nrow(UNIQUE_CONDITIONS), " unique ICD-11 codes after de-duplication) - see Condition_Coverage sheet for the full list with reasons for exclusion"),
    "DHIS2 M&M tracker 2022-2025",
    paste(DISEASE_CONFIG$year_start, "-", DISEASE_CONFIG$year_end),
    format(Sys.Date(), "%d %B %Y")
  )
)
write_sheet(wb, "Metadata", metadata)

saveWorkbook(wb, OUTPUT_FILE, overwrite = TRUE)

cat("\n", rep("=", 100), "\n", sep = "")
cat("SAVED:", normalizePath(OUTPUT_FILE), "\n")
cat(rep("=", 100), "\n\n", sep = "")
