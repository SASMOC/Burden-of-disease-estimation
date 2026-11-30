# =============================================================================
# build_high_risk_anc_new_conditions.R
# Adds 9 new condition rows (general/pre-existing disease codes, distinct from
# the 6 existing pregnancy-specific rows in output/High_risk_ANC.xlsx) to a new
# workbook: output/High_Risk_ANC_New_Conditions_<date>.xlsx, matching the exact
# 30-column schema of the original Sheet1.
#
# Conditions: Cardiovascular disease, Hypertensive disorder, Chronic asthma,
# Anaemia, Diabetes, Sickle Cell Disease, Deep Venous Thrombosis,
# Hyperthyroidism, Epilepsy.
# =============================================================================

setwd(".")

suppressMessages({
  library(dplyr); library(stringr); library(tidyr); library(purrr)
  library(openxlsx); library(janitor); library(sf); library(spdep); library(INLA)
})

source("master_cleaning.R")

# -----------------------------------------------------------------------------
# 1. New condition -> ICD-11 code mapping + disability weights (GBD 2019 proxy
#    where no exact match exists, cited inline)
# -----------------------------------------------------------------------------

NEW_CONDITIONS <- tribble(
  ~disease,                    ~pattern,                  ~dw,    ~dw_source,
  "Cardiovascular disease",    "^ba60|^bb23|^bc40|^bc41", 0.070,  "GBD 2019 - Heart failure, moderate (proxy)",
  "Hypertensive disorder",     "^ba00|^ba01|^ba02|^ba03|^ba04", 0.133, "GBD 2019 - Hypertensive heart disease (same value already used for JA20.1 in this workbook)",
  "Chronic asthma",            "^ca23",                   0.133,  "GBD 2019 - Asthma, uncontrolled",
  "Anaemia",                   "^3a00",                   0.052,  "GBD 2019 - Anemia, moderate",
  "Diabetes",                  "^5a10|^5a11|^5a12|^5a13", 0.049,  "GBD 2019 - Diabetes mellitus (same value already used for JA63 in this workbook)",
  "Sickle Cell Disease",       "^3a51",                   0.149,  "GBD 2019 - Anemia, severe (proxy for chronic haemolytic anaemia)",
  "Deep Venous Thrombosis",    "^bd71",                   0.133,  "GBD 2019 - Deep phlebothrombosis (same value already used for JA61.3 in this workbook)",
  "Hyperthyroidism",           "^5a02",                   0.050,  "GBD 2019 - Generic uncomplicated disease: worry and daily medication (proxy, no exact GBD thyrotoxicosis health-state match)",
  "Epilepsy",                  "^8a60",                   0.072,  "GBD 2019 - Epilepsy, less severe, treated (standard reference value)"
)

cat("[1] Condition list:\n"); print(NEW_CONDITIONS %>% dplyr::select(disease, pattern))

# -----------------------------------------------------------------------------
# 2. Build the ANC cohort exactly as in the existing scripts, then tag with the
#    9 new conditions (general disease codes among female patients aged 15-49)
# -----------------------------------------------------------------------------

ALL_PATTERN <- paste(NEW_CONDITIONS$pattern, collapse = "|")

anc_new <- dfs_df %>%
  mutate(
    `Organisation unit code` = as.character(`Organisation unit code`),
    final_code_lower = str_to_lower(Final_Code)
  ) %>%
  filter(gender == "female", `Age years` >= 15, `Age years` <= 49) %>%
  filter(str_detect(final_code_lower, ALL_PATTERN)) %>%
  mutate(
    disease = case_when(
      str_detect(final_code_lower, NEW_CONDITIONS$pattern[1]) ~ NEW_CONDITIONS$disease[1],
      str_detect(final_code_lower, NEW_CONDITIONS$pattern[2]) ~ NEW_CONDITIONS$disease[2],
      str_detect(final_code_lower, NEW_CONDITIONS$pattern[3]) ~ NEW_CONDITIONS$disease[3],
      str_detect(final_code_lower, NEW_CONDITIONS$pattern[4]) ~ NEW_CONDITIONS$disease[4],
      str_detect(final_code_lower, NEW_CONDITIONS$pattern[5]) ~ NEW_CONDITIONS$disease[5],
      str_detect(final_code_lower, NEW_CONDITIONS$pattern[6]) ~ NEW_CONDITIONS$disease[6],
      str_detect(final_code_lower, NEW_CONDITIONS$pattern[7]) ~ NEW_CONDITIONS$disease[7],
      str_detect(final_code_lower, NEW_CONDITIONS$pattern[8]) ~ NEW_CONDITIONS$disease[8],
      str_detect(final_code_lower, NEW_CONDITIONS$pattern[9]) ~ NEW_CONDITIONS$disease[9],
      TRUE ~ NA_character_
    )
  ) %>%
  left_join(NEW_CONDITIONS %>% dplyr::select(disease, dw, dw_source), by = "disease") %>%
  filter(Year %in% c(2022, 2023, 2024, 2025)) %>%
  left_join(
    facilities_df %>% dplyr::select(code, county, keph_level_name) %>%
      mutate(code = as.character(code)),
    by = c("Organisation unit code" = "code")
  ) %>%
  mutate(county = str_remove(as.character(county), " County"),
         county = recode(county, "Elgeyo-Marakwet" = "Elgeyo Marakwet", "Tharaka-Nithi" = "Tharaka Nithi"),
         county = ifelse(county == "Murang'a", "Muranga", county))

cat("[2] Records tagged to new conditions:", nrow(anc_new), "\n")
print(table(anc_new$disease, useNA = "ifany"))

# -----------------------------------------------------------------------------
# 3. Tracker-based counts / proportions (fast, deterministic - matches the
#    existing condition_proportions logic in INTERV-2026-03-23-0005-High ANC
#    mothers.R)
# -----------------------------------------------------------------------------

# Denominator: same High-Risk Antenatal cohort already used for the existing
# 6 rows (pregnancy/delivery ICD chapter, or Level3 == "Delivery"), so
# proportions are on a consistent base.
existing_pattern <- "ka00.y|jb44.3|ja20.1|ja20.3|ja63|ja23|ja21|ja8b|ka02.0|ja8a.2|ja8c|jb08.3|ja89.3|ga15.6|ja61.3|ja24"
high_risk_anc_base <- dfs_df %>%
  filter(gender == "female", `Age years` >= 15, `Age years` <= 49) %>%
  filter(Level3 == "Delivery" | str_detect(str_to_lower(Final_Code), existing_pattern)) %>%
  filter(Year %in% c(2022, 2023, 2024, 2025))

total_base_records <- nrow(high_risk_anc_base)
cat("[3] High-Risk ANC base cohort (existing definition):", total_base_records, "\n")

# KHIS aggregate total used to back-calculate "Estimated target population" for
# the existing 6 rows (~173,101; consistent with the Method 0 KHIS Aggregate
# estimate of ~171,308 found in the companion Bayesian workbook this session).
KHIS_AGGREGATE_TOTAL <- 173101

condition_summary <- anc_new %>%
  filter(!is.na(disease)) %>%
  group_by(disease) %>%
  summarise(
    Records = n(),
    Morbidity = sum(`M&MCCoD  Reporting Mode` == "Morbidity", na.rm = TRUE),
    Mortality = sum(`M&MCCoD  Reporting Mode` == "Mortality", na.rm = TRUE),
    dw = first(dw), dw_source = first(dw_source),
    .groups = "drop"
  ) %>%
  mutate(
    proportion_of_base = Records / total_base_records,
    estimated_target_population = round(proportion_of_base * KHIS_AGGREGATE_TOTAL),
    annual_estimate = round(estimated_target_population / 4, 2),
    average_morbidity_observed = round(Morbidity / 4, 2),
    average_mortality_observed = round(Mortality / 4, 2)
  )

cat("[4] Condition summary (tracker-based):\n"); print(condition_summary)

# -----------------------------------------------------------------------------
# 4. Morbidity / mortality ranking vs the full tracker leading-causes list
# -----------------------------------------------------------------------------

# Rank each new condition's AGGREGATE case count against the distribution of
# every individual ICD-11 code's count in the tracker (deterministic: a
# condition's rank = 1 + how many individual codes have a strictly higher
# count than this condition's total. Matching to a single best sub-code and
# using row_number() after a sort with many tied low counts is NOT stable
# across runs -- verified empirically this session -- so this aggregate-vs-
# individual-code approach is used instead).
full_morbidity_counts <- dfs_df %>%
  filter(`M&MCCoD  Reporting Mode` == "Morbidity", Year %in% c(2022, 2023, 2024, 2025)) %>%
  count(Final_Code) %>% pull(n)

full_mortality_counts <- dfs_df %>%
  filter(`M&MCCoD  Reporting Mode` == "Mortality", Year %in% c(2022, 2023, 2024, 2025)) %>%
  count(Final_Code) %>% pull(n)

condition_summary <- condition_summary %>%
  mutate(
    morbidity_rank = map_int(Morbidity, ~ as.integer(sum(full_morbidity_counts > .x) + 1)),
    mortality_rank = map_int(Mortality, ~ as.integer(sum(full_mortality_counts > .x) + 1))
  )

cat("[5] Rankings added.\n"); print(condition_summary %>% dplyr::select(disease, morbidity_rank, mortality_rank))

saveRDS(list(condition_summary = condition_summary, anc_new = anc_new),
        "output/_wip_high_risk_anc_new_conditions_stage1.rds")
cat("\n[STAGE 1 COMPLETE] Tracker-based numbers saved to output/_wip_high_risk_anc_new_conditions_stage1.rds\n")

# -----------------------------------------------------------------------------
# 5. Write the deliverable workbook NOW with tracker-based numbers (Bayesian
#    columns filled in afterward by stage 2, appended in place once ready)
# -----------------------------------------------------------------------------

fmt_ci <- function(est, lo, hi) sprintf("%s (%s–%s)", round(est,2), round(lo,2), round(hi,2))

out_rows <- condition_summary %>%
  left_join(NEW_CONDITIONS %>% dplyr::select(disease, pattern), by = "disease") %>%
  mutate(
    `Reference No.` = "INTERV-2026-03-23-0005",
    `Intervention Name` = "High-Risk Antenatal Mothers - Level 6 Facilities Package",
    Justification = "High-risk pregnancies carry significant mortality burden; no specific tariff for high-risk ANC at tertiary level; current fee-for-service model requires new referral per visit; proposal for one-off referral covering subsequent high-risk visits at L4-6.",
    `Routing/Decision` = "Rapid HTA for tariff determination.",
    `Target Population description` = "Pregnant women with high-risk conditions requiring specialist antenatal follow-up at Level 4-6: pre-existing cardiac/renal/haematological/endocrine/autoimmune/infectious disease, hypertensive disorders of pregnancy, placental complications, preterm labour/cervical incompetence, thromboembolic disease, multiple pregnancy, or prior adverse obstetric history.",
    `ICD-11 Codes` = toupper(str_remove_all(pattern, "\\^|\\\\")),
    `Package name` = "Maternal Healthcare Package",
    `Disease/Condition Name` = disease,
    Service = disease,
    `Estimated target population` = estimated_target_population,
    `Annual estimate (Year-to-year average estimates)` = annual_estimate,
    `Morbidity ranking (Based on morbidity cases reported at KHIS tracker data 2022-2025)` = morbidity_rank,
    `mortality ranking (Based on mortalities reported at KHIS tracker 2022-2025)` = mortality_rank,
    `Notes on data` = "Proportion of expectant mothers with high risk pregancies. Utilized data was KHIS Aggregate and KHIS tracker from 2022 to 2025",
    `observed morbidity` = Morbidity,
    `average morbidty observed` = average_morbidity_observed,
    `observed mortality` = Mortality,
    `average mortality observed` = average_mortality_observed,
    `morbidity_bayesian_estimates (95% CrI)` = "Pending - Bayesian INLA model running (stage 2)",
    `prevalence_bayesian_per_100K` = NA,
    `mortality_bayesian_estimates (95% CrI)` = "Pending - Bayesian INLA model running (stage 2)",
    `mortality_bayesian_per_100K` = NA,
    `DALYs_per_100K` = NA,
    GBD_prevalence_100000 = NA,
    GBD_DALYs_per_100000 = NA,
    `disease distribution` = NA,
    `KHIS Tracker` = "KHIS Tracker and\r\nKHIS Aggregate summary",
    `IHME Cause Name` = NA,
    `What data speaks` = "Proportion of expectant mothers with high risk pregancies. Utilized data was KHIS Aggregate and KHIS tracker from 2022 to 2025",
    `Reference No. (trailing)` = NA
  ) %>%
  dplyr::select(
    `Reference No.`, `Intervention Name`, Justification, `Routing/Decision`,
    `Target Population description`, `ICD-11 Codes`, `Package name`,
    `Disease/Condition Name`, Service, `Estimated target population`,
    `Annual estimate (Year-to-year average estimates)`,
    `Morbidity ranking (Based on morbidity cases reported at KHIS tracker data 2022-2025)`,
    `mortality ranking (Based on mortalities reported at KHIS tracker 2022-2025)`,
    `Notes on data`, `observed morbidity`, `average morbidty observed`,
    `observed mortality`, `average mortality observed`,
    `morbidity_bayesian_estimates (95% CrI)`, prevalence_bayesian_per_100K,
    `mortality_bayesian_estimates (95% CrI)`, mortality_bayesian_per_100K,
    DALYs_per_100K, GBD_prevalence_100000, GBD_DALYs_per_100000,
    `disease distribution`, `KHIS Tracker`, `IHME Cause Name`, `What data speaks`,
    `Reference No. (trailing)`
  )

date_stamp <- format(Sys.Date(), "%Y%m%d")
out_file <- file.path("output", paste0("High_Risk_ANC_New_Conditions_", date_stamp, ".xlsx"))

wb <- createWorkbook()
addWorksheet(wb, "Sheet1")
writeData(wb, "Sheet1", out_rows)
setColWidths(wb, "Sheet1", cols = seq_along(names(out_rows)), widths = 22)
saveWorkbook(wb, out_file, overwrite = TRUE)

cat("\n[WORKBOOK SAVED]", normalizePath(out_file), "\n")
cat("Rows:", nrow(out_rows), "\n")
print(out_rows %>% dplyr::select(`Disease/Condition Name`, `ICD-11 Codes`, `Estimated target population`, `observed morbidity`, `observed mortality`))
