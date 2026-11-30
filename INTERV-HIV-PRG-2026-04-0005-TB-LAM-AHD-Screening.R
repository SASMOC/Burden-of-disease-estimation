# =============================================================================
# INTERV-HIV-PRG-2026-04-0005   TB-LAM Lateral Flow Assay for TB Screening in PLHIV with AHD
# BURDEN OF DISEASE ANALYSIS - COMPLETE IMPLEMENTATION (Multi-Condition)
# =============================================================================
# CONDITIONS COVERED:
#   1. HIV Disease (Advanced HIV Disease) - ICD-11: 1C62, 1C62.Z - PLWHIV registry-sourced (see below)
#   2. Tuberculosis (co-screened condition) - ICD-11: 1B10, 1B10.Z - DHIS2 M&M tracker-sourced
# DATA SOURCE: DHIS2 M&M Tracker (via master_cleaning.R / dfs_df) for Tuberculosis; PLWHIV cohort
# registry (HIV_data.zip) for HIV Disease - see below.
# METHODS: M0 (Unadjusted), M1 (Facility), M2 (Catchment), M3 (Bed Capacity),
#          M1b (Level 4-6), M5 (MOH 718)
#
# ICD-11 CODES NOT PROVIDED IN BRIEF: derived from Target Population description (PLHIV with
# Advanced HIV Disease being screened for TB) rather than a coded field in the source sheet.
#
# PLWHIV AS SOURCE OF DATA: for the "HIV Disease" condition, the DHIS2 M&M tracker is not used
# - it is a passive facility mortality/morbidity tracker and captures only a small fraction of
# the true PLHIV population. HIV_data.zip -> CT_Patient.csv (DateConfirmedHIVPositive = case
# date) and CT_PatientStatus.csv (ExitReason == "DEATH" = death date) are used directly as the
# case/death source instead (see Section 5b). SiteCode in HIV_data.zip matches the DHIS2
# facility coding scheme (99.8% overlap with facilities_df$code, verified), so these registry
# records are reshaped into the tracker's column layout and run through the SAME M1-M5
# facility-weighting methodology as every other condition in this project - only the underlying
# case/death source changes, not the method.
# =============================================================================

# -----------------------------------------------------------------------------
# 0. ENVIRONMENT SETUP & DEPENDENCIES
# -----------------------------------------------------------------------------

rm(list = ls())
gc()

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
# 2. INTERVENTION & CONDITION CONFIGURATION
# -----------------------------------------------------------------------------

INTERVENTION_ID <- "INTERV-HIV-PRG-2026-04-0005"
INTERVENTION_LABEL <- "TB-LAM Lateral Flow Assay for TB Screening in PLHIV with AHD"
INTERVENTION_RATIONALE <- paste(
  "Part of standardised AHD care package; unit cost USD15/test; ~240,000 patients (revised 2026-08, from ~45,000 - see TARGET_POPULATION note); cost figure below (USD675,000) still reflects the OLD ~45,000 base and needs re-derivation at the revised population - flagged, not silently recomputed."
)
TARGET_POPULATION <- paste(
  "Severely immunocompromised PLHIV with Advanced HIV Disease (CD4<200/WHO stage 3-4) at high risk of disseminated/sputum-scarce TB, needing urine-based TB-LAM screening - ~240,000 patients nationally (16% of PLHIV present with AHD per NSDCC/NASCOP Kenya AIDS Response Progress Report 2025, applied to a ~1.5M PLHIV planning base). Revised 2026-08 from an earlier ~45,000 estimate, which sized AHD as a new-diagnosis-only annual flow rather than the prevalent, treatment-failure-driven population WHO recommends TB-LAM for; see Target_Pop_Benchmark tab for full derivation. Note: this workbook's own TB_HIV_Priority_Estimate tab computes a related but narrower ~184,862 figure ('estimated TB cases among PLHIV', via a Kirinyaga-county HIV-positivity-among-TB-patients proxy, no Bayes correction per that tab's own caveat) - that is the co-prevalent TB+HIV population, not the broader AHD-screening-eligible population target here; the two are corroborating, not interchangeable."
)

YEAR_START <- 2022
YEAR_END   <- 2025
METHODS_LABEL <- c("Unadjusted", "M1_Facility", "M2_Catchment",
                    "M3_BedCapacity", "M1b_Level4-6", "M5_MOH718",
                    "M0_KHIS_Aggregate (Tuberculosis only)")

# One entry per condition. `sheet` is the abbreviated prefix used for that
# condition's tabs (kept short so "<sheet>_Summary_Method" etc. stay under
# Excel's 31-character sheet-name limit).
CONDITION_CONFIG <- list(
  hiv_disease = list(
    key            = "hiv_disease",
    label          = "HIV Disease (Advanced HIV Disease)",
    sheet          = "HIV",
    icd_pattern    = "1c62",
    icd_codes      = c("1C62" = "HIV disease",
                        "1C62.Z" = "HIV disease, unspecified"),
    dw             = 0.221,
    dw_source      = "GBD 2019 - HIV/AIDS, symptomatic pre-AIDS, moderate (representative of the Advanced HIV Disease target population)",
    rr             = 4.0,
    rr_source      = "Literature - immunocompromised/advanced-stage PLHIV (WHO stage 3/4 or CD4 <200) carry substantially elevated all-cause mortality risk vs. general population"
  ),
  tuberculosis = list(
    key            = "tuberculosis",
    label          = "Tuberculosis",
    sheet          = "TB",
    icd_pattern    = "1b10",
    icd_codes      = c("1B10" = "Tuberculosis",
                        "1B10.Z" = "Tuberculosis, unspecified"),
    dw             = 0.333,
    dw_source      = "Literature/GBD 2019 - symptomatic active pulmonary TB, moderate health state (commonly cited pooled estimate across active-TB sequelae)",
    rr             = 3.0,
    rr_source      = "Literature cohort estimate for active TB all-cause mortality risk relative to general population"
  )
)

# Output configuration
OUTPUT_CONFIG <- list(
  dir = "Outputs",
  prefix = paste0("INTERV-HIV-PRG-2026-04-0005", "_", "TB_LAM_AHD_Screening"),
  date_stamp = format(Sys.Date(), "%Y%m%d")
)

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

safe_div <- function(num, den) {
  ifelse(is.na(den) | den == 0, 0, num / den)
}

poisson_ci <- function(n, alpha = 0.05) {
  if (n == 0) {
    return(list(lo = 0, hi = qchisq(1 - alpha, 2) / 2))
  }
  list(
    lo = qchisq(alpha / 2, 2 * n) / 2,
    hi = qchisq(1 - alpha / 2, 2 * (n + 1)) / 2
  )
}

levin_paf <- function(cases, pop, rr) {
  p <- safe_div(cases, pop)
  safe_div(p * (rr - 1), p * (rr - 1) + 1) * 100
}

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

#' Comprehensive method summary (cases, deaths, DALYs, rates, CI, PAF, ASR)
compute_method_summary <- function(complete_df, morb_df, mort_df,
                                    case_col, death_col, yld_col, yll_col,
                                    daly_col, method_name, pop_total, rr_value) {

  total_cases  <- sum(complete_df[[case_col]],  na.rm = TRUE)
  total_deaths <- sum(complete_df[[death_col]], na.rm = TRUE)
  total_yld    <- sum(complete_df[[yld_col]],   na.rm = TRUE)
  total_yll    <- sum(complete_df[[yll_col]],   na.rm = TRUE)
  total_dalys  <- sum(complete_df[[daly_col]],  na.rm = TRUE)

  ci_cases  <- poisson_ci(total_cases)
  ci_deaths <- poisson_ci(total_deaths)
  ci_dalys  <- poisson_ci(round(total_dalys))
  ci_yld    <- poisson_ci(round(total_yld))
  ci_yll    <- poisson_ci(round(total_yll))

  crude_prev     <- safe_div(total_cases, pop_total) * 1e5
  mortality_rate <- safe_div(total_deaths, pop_total) * 1e5
  cfr            <- safe_div(total_deaths, total_cases + total_deaths) * 100
  daly_rate      <- safe_div(total_dalys, pop_total) * 1e5
  yld_rate       <- safe_div(total_yld, pop_total) * 1e5
  yll_rate       <- safe_div(total_yll, pop_total) * 1e5
  seroprev       <- safe_div(total_cases, pop_total) * 100

  prev_lo <- safe_div(ci_cases$lo, pop_total) * 1e5
  prev_hi <- safe_div(ci_cases$hi, pop_total) * 1e5
  mort_lo <- safe_div(ci_deaths$lo, pop_total) * 1e5
  mort_hi <- safe_div(ci_deaths$hi, pop_total) * 1e5
  daly_rate_lo <- safe_div(ci_dalys$lo, pop_total) * 1e5
  daly_rate_hi <- safe_div(ci_dalys$hi, pop_total) * 1e5
  yld_rate_lo  <- safe_div(ci_yld$lo, pop_total) * 1e5
  yld_rate_hi  <- safe_div(ci_yld$hi, pop_total) * 1e5
  yll_rate_lo  <- safe_div(ci_yll$lo, pop_total) * 1e5
  yll_rate_hi  <- safe_div(ci_yll$hi, pop_total) * 1e5
  cfr_lo <- safe_div(ci_deaths$lo, total_cases + total_deaths) * 100
  cfr_hi <- safe_div(ci_deaths$hi, total_cases + total_deaths) * 100
  sero_lo <- safe_div(ci_cases$lo, pop_total) * 100
  sero_hi <- safe_div(ci_cases$hi, pop_total) * 100

  paf    <- levin_paf(total_cases,   pop_total, rr_value)
  paf_lo <- levin_paf(ci_cases$lo,   pop_total, rr_value)
  paf_hi <- levin_paf(ci_cases$hi,   pop_total, rr_value)

  asr_prev <- asr_mort <- asr_prev_lo <- asr_prev_hi <- asr_mort_lo <- asr_mort_hi <- NA_real_
  if (!is.null(morb_df) && nrow(morb_df) > 0) {
    tryCatch({
      age_prev <- morb_df %>%
        group_by(`Age years categorical`) %>%
        summarise(cases = sum(.data[[case_col]], na.rm = TRUE),
                  pop = sum(population_total, na.rm = TRUE), .groups = "drop")
      if (sum(age_prev$pop, na.rm = TRUE) > 0) {
        asr_prev <- compute_asr(age_prev, "cases", "pop", "Age years categorical")
      }
    }, error = function(e) {})
  }
  if (!is.null(mort_df) && nrow(mort_df) > 0) {
    tryCatch({
      age_mort <- mort_df %>%
        group_by(`Age years categorical`) %>%
        summarise(deaths = sum(.data[[death_col]], na.rm = TRUE),
                  pop = sum(population_total_mort, na.rm = TRUE), .groups = "drop")
      if (sum(age_mort$pop, na.rm = TRUE) > 0) {
        asr_mort <- compute_asr(age_mort, "deaths", "pop", "Age years categorical")
      }
    }, error = function(e) {})
  }

  tibble(
    Method = method_name,
    Cases = fmt_ci_n(total_cases, ci_cases$lo, ci_cases$hi),
    Deaths = fmt_ci_n(total_deaths, ci_deaths$lo, ci_deaths$hi),
    DALYs = fmt_ci_n(total_dalys, ci_dalys$lo, ci_dalys$hi),
    `DALYs (Rate per 100k)` = fmt_ci(daly_rate, daly_rate_lo, daly_rate_hi),
    YLL = fmt_ci_n(total_yll, ci_yll$lo, ci_yll$hi),
    `YLL per 100k` = fmt_ci(yll_rate, yll_rate_lo, yll_rate_hi),
    YLD = fmt_ci_n(total_yld, ci_yld$lo, ci_yld$hi),
    `YLD per 100k` = fmt_ci(yld_rate, yld_rate_lo, yld_rate_hi),
    Prevalence = fmt_ci(crude_prev, prev_lo, prev_hi),
    Mortality = fmt_ci(mortality_rate, mort_lo, mort_hi),
    CFR = fmt_ci_p(cfr, cfr_lo, cfr_hi),
    `ASR Prevalence` = fmt_ci(asr_prev, asr_prev_lo, asr_prev_hi),
    `ASR Mortality` = fmt_ci(asr_mort, asr_mort_lo, asr_mort_hi),
    Seroprevalence = fmt_ci_p(seroprev, sero_lo, sero_hi),
    PAF = fmt_ci_p(paf, paf_lo, paf_hi)
  )
}

# -----------------------------------------------------------------------------
# 4. POPULATION LOOKUP & SHARED STRATA/JOIN KEYS
# -----------------------------------------------------------------------------

population <- copy(population)
population1 <- population %>%
  group_by(county, year_le, age_group, sex) %>%
  summarise(pop = sum(population, na.rm = TRUE), .groups = "drop") %>%
  mutate(
    county = case_when(
      county == "Elgeyo-\n Marakwet" ~ "Elgeyo Marakwet",
      TRUE ~ county
    )
  ) %>%
  ungroup()

STRATA_KEYS <- c("county", "Year", "gender", "Age years categorical",
                  "M&MCCoD  Reporting Mode")

POP_KEYS <- c(
  "county",
  "Year" = "year_le",
  "Age years categorical" = "age_group",
  "gender" = "sex"
)

life_exp <- population %>%
  mutate(
    age_group = case_when(
      age_group %in% c("4-Jan", "Jan-4") ~ "1-4",
      age_group %in% c("9-May", "May-9") ~ "5-9",
      age_group %in% c("14-Oct", "Oct-14") ~ "10-14",
      TRUE ~ age_group
    )
  ) %>%
  distinct(age_group, county, sex, year_le, .keep_all = TRUE)

# -----------------------------------------------------------------------------
# 5. STANDARDISED SOURCE DATAFRAME (DHIS2 M&M Tracker)
# -----------------------------------------------------------------------------

cat("\n", rep("=", 100), "\n", sep = "")
cat(INTERVENTION_ID, " ", INTERVENTION_LABEL, " - BURDEN OF DISEASE ANALYSIS\n", sep = "")
cat(rep("=", 100), "\n\n", sep = "")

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
  ) %>%
  filter(Year >= YEAR_START, Year <= YEAR_END)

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

# -----------------------------------------------------------------------------
# 5c. PLHIV BURDEN SOURCE (Proportion_PLHIV.csv) + TB KHIS AGGREGATE
# -----------------------------------------------------------------------------
# HIV Disease ("all people living with HIV"): Proportion_PLHIV.csv - a
# pre-computed county/age/sex/year PLHIV burden table (New_Cases, Deaths,
# YLL, YLD, DALYs, PLHIV point-prevalence, population) - is used as the MAIN
# source (confirmed choice), not a secondary Method-0 triangulation. It
# replaces the raw PLWHIV cohort registry (HIV_data.zip) + M1-M5 weighting
# entirely for this condition (see build_hiv_disease_from_plhiv() below):
# its point-prevalence total (~1.2-1.3M/year) matches Kenya's known ~1.4-1.5M
# PLHIV, whereas the raw EMR registry approach summed to ~2.7M (nearly
# double), most likely from unrecorded deaths / unresolved LTFU / facility
# transfers inflating a raw cumulative EMR headcount.
#
# Tuberculosis (the other condition in this script) keeps its normal DHIS2
# tracker Unadjusted/M1-M5 pipeline and additionally gets a genuine
# "Method 0 (KHIS Aggregate)" from khis_aggregates.csv's "Respiratory
# Tuberculosis" column (the same source used for the TB screening scripts
# elsewhere in this project), apportioned across strata via the tracker's
# within-county-year case share - the standard Method-0 mechanism.
# -----------------------------------------------------------------------------

cat("\n[5c] Loading PLHIV burden source (main, HIV Disease) and TB KHIS aggregate (Method 0)...\n")

plhiv_source <- read_csv("Proportion_PLHIV.csv", show_col_types = FALSE) %>%
  mutate(
    `Age years categorical` = case_when(
      `Age Group` == "01-Apr" ~ "1-4",
      `Age Group` == "Oct-14" ~ "10-14",
      `Age Group` == "<1"     ~ "0 - 1",
      TRUE ~ `Age Group`
    ),
    gender = str_to_lower(Sex),
    county = fix_county_names(gsub("Tharaka-Nithi", "Tharaka Nithi", County))
  ) %>%
  filter(Year >= YEAR_START, Year <= YEAR_END) %>%
  dplyr::select(county, Year, gender, `Age years categorical`,
                New_Cases, Deaths, DALYs, YLL, YLD, PLHIV, population)

cat("   PLHIV source rows (", YEAR_START, "-", YEAR_END, "):", nrow(plhiv_source), "\n")
cat("   National PLHIV point-prevalence by year:\n")
print(plhiv_source %>% group_by(Year) %>% summarise(PLHIV = sum(PLHIV, na.rm = TRUE), .groups = "drop"))

khis_tb_agg <- read_csv("khis_aggregates.csv", show_col_types = FALSE) %>%
  dplyr::select(organisationunitname, matches("^Respiratory Tuberculosis \\d{4}$")) %>%
  pivot_longer(-organisationunitname, names_to = "year_col", values_to = "khis_aggregate_cases") %>%
  mutate(
    Year = as.integer(str_extract(year_col, "\\d{4}$")),
    county = fix_county_names(gsub(" County$", "", organisationunitname)),
    khis_aggregate_cases = as.numeric(khis_aggregate_cases)
  ) %>%
  filter(Year >= YEAR_START, Year <= YEAR_END) %>%
  group_by(county, Year) %>%
  summarise(khis_aggregate_cases = sum(khis_aggregate_cases, na.rm = TRUE), .groups = "drop")

cat("   TB KHIS-aggregate county-year rows:", nrow(khis_tb_agg), "\n")

KHIS_AGG_BY_CONDITION <- list(tuberculosis = khis_tb_agg)

# -----------------------------------------------------------------------------
# 6. CORE PER-CONDITION BURDEN-OF-DISEASE PIPELINE
# -----------------------------------------------------------------------------

run_condition_burden <- function(cond, source_df = df_dfs, khis_agg = NULL) {

  cat("\n", rep("-", 100), "\n", sep = "")
  cat("[", cond$label, "] Extracting records (ICD-11: ",
      paste(names(cond$icd_codes), collapse = ", "), ")...\n", sep = "")

  data_raw <- source_df %>%
    filter(grepl(cond$icd_pattern, Final_Code, ignore.case = TRUE)) %>%
    mutate(
      icd_category = case_when(
        !is.na(Final_Code) ~ str_extract(str_to_upper(Final_Code),
                                          str_to_upper(paste(names(cond$icd_codes), collapse = "|"))),
        TRUE ~ NA_character_
      ),
      icd_category = ifelse(is.na(icd_category), "Other", icd_category)
    )

  cat("   Records found:", nrow(data_raw), "\n")

  if (nrow(data_raw) == 0) {
    warning(cond$label, ": no records matched ICD pattern '", cond$icd_pattern, "'.")
  }

  # ---- ICD category breakdown --------------------------------------------
  icd_category_summary <- data_raw %>%
    group_by(icd_category, Year) %>%
    summarise(
      Records = n(),
      Morbidity = sum(`M&MCCoD  Reporting Mode` == "Morbidity"),
      Mortality = sum(`M&MCCoD  Reporting Mode` == "Mortality"),
      .groups = "drop"
    ) %>%
    mutate(`Intervention No` = INTERVENTION_ID, Condition = cond$label)

  # ---- M0: KHIS Aggregate triangulation --------------------------------------
  has_khis <- !is.null(khis_agg)
  mtd0 <- NULL
  khis_diagnostic <- NULL
  if (has_khis) {
    tracker_morbidity <- aggregate_cases(data_raw) %>%
      filter(`M&MCCoD  Reporting Mode` == "Morbidity")

    county_year_totals <- tracker_morbidity %>%
      group_by(county, Year) %>%
      summarise(tracker_total = sum(cases, na.rm = TRUE), .groups = "drop")

    mtd0 <- tracker_morbidity %>%
      left_join(county_year_totals, by = c("county", "Year")) %>%
      left_join(khis_agg, by = c("county", "Year")) %>%
      mutate(
        proportion = safe_div(cases, tracker_total),
        estimated_cases_total = round(khis_aggregate_cases * proportion, 0)
      ) %>%
      group_by(county, gender, `Age years categorical`, Year) %>%
      summarise(method0_cases = sum(estimated_cases_total, na.rm = TRUE), .groups = "drop")

    khis_diagnostic <- county_year_totals %>%
      left_join(khis_agg, by = c("county", "Year")) %>%
      group_by(Year) %>%
      summarise(
        Tracker_Total = sum(tracker_total, na.rm = TRUE),
        KHIS_Aggregate_Total = sum(khis_aggregate_cases, na.rm = TRUE),
        .groups = "drop"
      ) %>%
      mutate(
        Ratio = round(safe_div(KHIS_Aggregate_Total, Tracker_Total), 2),
        `Intervention No` = INTERVENTION_ID, Condition = cond$label
      )
  }

  # ---- M1: Facility weighting ---------------------------------------------
  mtd1 <- data_raw %>%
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
    left_join(population1, by = POP_KEYS)

  # ---- M2: Catchment population --------------------------------------------
  mtd2 <- data_raw %>%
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
    left_join(population1, by = POP_KEYS)

  # ---- M3: Bed capacity -----------------------------------------------------
  mtd3 <- data_raw %>%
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
    left_join(population1, by = POP_KEYS)

  # ---- M1b: Level 4-6 reporting rate ----------------------------------------
  mtd1b <- data_raw %>%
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
    left_join(population1, by = POP_KEYS) %>%
    rename(level4_level6_method = estimated_cases_total)

  # ---- M5: MOH 718 reporting rate --------------------------------------------
  mtd5 <- data_raw %>%
    aggregate_cases() %>%
    left_join(moh_718_rate, by = c("Year" = "year", "county")) %>%
    mutate(cases_weighted = round(safe_div(cases, rate1 / 100), 0)) %>%
    group_by(county, gender, `Age years categorical`, Year, `M&MCCoD  Reporting Mode`) %>%
    summarise(
      cases_total = sum(cases, na.rm = TRUE),
      estimated_cases_total = sum(cases_weighted, na.rm = TRUE),
      .groups = "drop"
    ) %>%
    left_join(population1, by = POP_KEYS) %>%
    rename(MOH_718_reporting_rate = estimated_cases_total)

  # ---- Combine methods --------------------------------------------------------
  combined_data <- mtd1 %>%
    left_join(mtd2 %>% dplyr::select(-cases_total, -pop) %>% rename(mtd2 = estimated_cases_total),
              by = STRATA_KEYS) %>%
    left_join(mtd3 %>% dplyr::select(-cases_total, -pop) %>% rename(mtd3 = estimated_cases_total),
              by = STRATA_KEYS) %>%
    left_join(mtd1b %>% dplyr::select(-cases_total, -pop), by = STRATA_KEYS) %>%
    left_join(mtd5 %>% dplyr::select(-cases_total, -pop), by = STRATA_KEYS)

  # ---- Morbidity (YLD) ---------------------------------------------------------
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
    )

  if (has_khis) {
    morbidity_data <- morbidity_data %>%
      left_join(mtd0, by = c("county", "Year", "gender", "Age years categorical")) %>%
      mutate(method0_cases = replace_na(method0_cases, 0))
  } else {
    morbidity_data <- morbidity_data %>%
      mutate(method0_cases = NA_real_)
  }

  morbidity_data <- morbidity_data %>%
    mutate(
      prev_unadjusted = round(safe_div(cases_unadjusted, population_total) * 1e5, 3),
      prev_method1 = round(safe_div(method1_cases, population_total) * 1e5, 3),
      prev_method2 = round(safe_div(method2_cases, population_total) * 1e5, 3),
      prev_method3 = round(safe_div(method3_cases, population_total) * 1e5, 3),
      prev_method1b = round(safe_div(method1b_cases, population_total) * 1e5, 3),
      prev_method5 = round(safe_div(method5_cases, population_total) * 1e5, 3),
      prev_method0 = round(safe_div(method0_cases, population_total) * 1e5, 3),

      yld_unadjusted_crude = cases_unadjusted * cond$dw,
      yld_method1_crude = method1_cases * cond$dw,
      yld_method2_crude = method2_cases * cond$dw,
      yld_method3_crude = method3_cases * cond$dw,
      yld_method1b_crude = method1b_cases * cond$dw,
      yld_method5_crude = method5_cases * cond$dw,
      yld_method0_crude = method0_cases * cond$dw,

      yld_unadjusted = prev_unadjusted * cond$dw,
      yld_method1 = prev_method1 * cond$dw,
      yld_method2 = prev_method2 * cond$dw,
      yld_method3 = prev_method3 * cond$dw,
      yld_method1b = prev_method1b * cond$dw,
      yld_method5 = prev_method5 * cond$dw,
      yld_method0 = prev_method0 * cond$dw
    )

  # ---- Mortality (YLL) ----------------------------------------------------------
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
      life_exp,
      by = c("county", "gender" = "sex",
             "Age years categorical" = "age_group", "Year" = "year_le")
    ) %>%
    mutate(
      deaths_method0 = deaths_unadjusted,

      yll_unadjusted_crude = deaths_unadjusted * life_expectancy,
      yll_method1_crude = deaths_method1 * life_expectancy,
      yll_method2_crude = deaths_method2 * life_expectancy,
      yll_method3_crude = deaths_method3 * life_expectancy,
      yll_method1b_crude = deaths_method1b * life_expectancy,
      yll_method5_crude = deaths_method5 * life_expectancy,
      yll_method0_crude = deaths_method0 * life_expectancy,

      yll_unadjusted = safe_div(deaths_unadjusted, population) * 1e5 * life_expectancy,
      yll_method1 = safe_div(deaths_method1, population) * 1e5 * life_expectancy,
      yll_method2 = safe_div(deaths_method2, population) * 1e5 * life_expectancy,
      yll_method3 = safe_div(deaths_method3, population) * 1e5 * life_expectancy,
      yll_method1b = safe_div(deaths_method1b, population) * 1e5 * life_expectancy,
      yll_method5 = safe_div(deaths_method5, population) * 1e5 * life_expectancy,
      yll_method0 = safe_div(deaths_method0, population) * 1e5 * life_expectancy
    ) %>%
    rename(population_total_mort = population)

  # ---- Complete dataframe (DALYs) -------------------------------------------------
  complete <- morbidity_data %>%
    full_join(mortality_data, by = c("county", "Year", "gender", "Age years categorical")) %>%
    mutate(
      population_total = coalesce(population_total, population_total_mort),
      across(where(is.numeric), ~ replace_na(.x, 0)),

      dalys_unadjusted_crude = yll_unadjusted_crude + yld_unadjusted_crude,
      dalys_method1_crude = yll_method1_crude + yld_method1_crude,
      dalys_method2_crude = yll_method2_crude + yld_method2_crude,
      dalys_method3_crude = yll_method3_crude + yld_method3_crude,
      dalys_method1b_crude = yll_method1b_crude + yld_method1b_crude,
      dalys_method5_crude = yll_method5_crude + yld_method5_crude,
      dalys_method0_crude = yll_method0_crude + yld_method0_crude,

      dalys_unadjusted = yll_unadjusted + yld_unadjusted,
      dalys_method1 = yll_method1 + yld_method1,
      dalys_method2 = yll_method2 + yld_method2,
      dalys_method3 = yll_method3 + yld_method3,
      dalys_method1b = yll_method1b + yld_method1b,
      dalys_method5 = yll_method5 + yld_method5,
      dalys_method0 = yll_method0 + yld_method0,

      daly_rate_unadjusted = dalys_unadjusted,
      daly_rate_method1 = dalys_method1,
      daly_rate_method2 = dalys_method2,
      daly_rate_method3 = dalys_method3,
      daly_rate_method1b = dalys_method1b,
      daly_rate_method5 = dalys_method5,
      daly_rate_method0 = dalys_method0
    ) %>%
    dplyr::select(-population_total_mort) %>%
    filter(!is.na(county)) %>%
    mutate(`Intervention No` = INTERVENTION_ID, Condition = cond$label)

  cat("   Complete dataset rows:", nrow(complete), "\n")

  # ---- Population base (distinct demographic cells, not double counted) ----------
  pop_cells <- complete %>%
    distinct(county, Year, gender, `Age years categorical`, population_total)
  pop_total <- sum(pop_cells$population_total, na.rm = TRUE)

  # ---- National summary -----------------------------------------------------------
  national_summary <- complete %>%
    filter(!is.na(gender), !is.na(`Age years categorical`)) %>%
    group_by(Year, gender, `Age years categorical`) %>%
    summarise(
      population_total = sum(population_total, na.rm = TRUE),
      cases_unadjusted = sum(cases_unadjusted, na.rm = TRUE),
      cases_method1 = sum(method1_cases, na.rm = TRUE),
      cases_method2 = sum(method2_cases, na.rm = TRUE),
      cases_method3 = sum(method3_cases, na.rm = TRUE),
      cases_method1b = sum(method1b_cases, na.rm = TRUE),
      cases_method5 = sum(method5_cases, na.rm = TRUE),
      cases_method0 = sum(method0_cases, na.rm = TRUE),
      deaths_unadjusted = sum(deaths_unadjusted, na.rm = TRUE),
      deaths_method1 = sum(deaths_method1, na.rm = TRUE),
      deaths_method2 = sum(deaths_method2, na.rm = TRUE),
      deaths_method3 = sum(deaths_method3, na.rm = TRUE),
      deaths_method1b = sum(deaths_method1b, na.rm = TRUE),
      deaths_method5 = sum(deaths_method5, na.rm = TRUE),
      deaths_method0 = sum(deaths_method0, na.rm = TRUE),
      dalys_unadjusted = round(sum(dalys_unadjusted, na.rm = TRUE), 2),
      dalys_method1 = round(sum(dalys_method1, na.rm = TRUE), 2),
      dalys_method2 = round(sum(dalys_method2, na.rm = TRUE), 2),
      dalys_method3 = round(sum(dalys_method3, na.rm = TRUE), 2),
      dalys_method1b = round(sum(dalys_method1b, na.rm = TRUE), 2),
      dalys_method5 = round(sum(dalys_method5, na.rm = TRUE), 2),
      dalys_method0 = round(sum(dalys_method0, na.rm = TRUE), 2),
      daly_rate_unadjusted = round(sum(daly_rate_unadjusted, na.rm = TRUE), 2),
      daly_rate_method1 = round(sum(daly_rate_method1, na.rm = TRUE), 2),
      daly_rate_method2 = round(sum(daly_rate_method2, na.rm = TRUE), 2),
      daly_rate_method3 = round(sum(daly_rate_method3, na.rm = TRUE), 2),
      daly_rate_method1b = round(sum(daly_rate_method1b, na.rm = TRUE), 2),
      daly_rate_method5 = round(sum(daly_rate_method5, na.rm = TRUE), 2),
      daly_rate_method0 = round(sum(daly_rate_method0, na.rm = TRUE), 2),
      .groups = "drop"
    ) %>%
    mutate(`Intervention No` = INTERVENTION_ID, Condition = cond$label)

  # ---- Annual totals ------------------------------------------------------------
  annual_pop <- pop_cells %>%
    group_by(Year) %>%
    summarise(population = sum(population_total, na.rm = TRUE), .groups = "drop")

  annual_totals <- national_summary %>%
    group_by(Year) %>%
    summarise(
      cases_unadjusted = sum(cases_unadjusted),
      cases_method1 = sum(cases_method1),
      cases_method2 = sum(cases_method2),
      cases_method3 = sum(cases_method3),
      cases_method1b = sum(cases_method1b),
      cases_method5 = sum(cases_method5),
      cases_method0 = sum(cases_method0),
      deaths_unadjusted = sum(deaths_unadjusted),
      deaths_method1 = sum(deaths_method1),
      deaths_method2 = sum(deaths_method2),
      deaths_method3 = sum(deaths_method3),
      deaths_method1b = sum(deaths_method1b),
      deaths_method5 = sum(deaths_method5),
      deaths_method0 = sum(deaths_method0),
      dalys_unadjusted = round(sum(dalys_unadjusted), 2),
      dalys_method1 = round(sum(dalys_method1), 2),
      dalys_method2 = round(sum(dalys_method2), 2),
      dalys_method3 = round(sum(dalys_method3), 2),
      dalys_method1b = round(sum(dalys_method1b), 2),
      dalys_method5 = round(sum(dalys_method5), 2),
      dalys_method0 = round(sum(dalys_method0), 2),
      daly_rate_unadjusted = round(sum(daly_rate_unadjusted), 2),
      daly_rate_method1 = round(sum(daly_rate_method1), 2),
      daly_rate_method2 = round(sum(daly_rate_method2), 2),
      daly_rate_method3 = round(sum(daly_rate_method3), 2),
      daly_rate_method1b = round(sum(daly_rate_method1b), 2),
      daly_rate_method5 = round(sum(daly_rate_method5), 2),
      daly_rate_method0 = round(sum(daly_rate_method0), 2),
      .groups = "drop"
    ) %>%
    left_join(annual_pop, by = "Year") %>%
    dplyr::select(Year, population, everything()) %>%
    mutate(`Intervention No` = INTERVENTION_ID, Condition = cond$label)

  # ---- County summary -------------------------------------------------------------
  county_summary <- complete %>%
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
    arrange(desc(DALYs)) %>%
    mutate(`Intervention No` = INTERVENTION_ID, Condition = cond$label)

  # ---- Summary by method (with 95% CI, PAF, ASR) -----------------------------------
  summary_by_method <- bind_rows(
    compute_method_summary(complete, morbidity_data, mortality_data,
                            "cases_unadjusted", "deaths_unadjusted",
                            "yld_unadjusted", "yll_unadjusted", "dalys_unadjusted",
                            "Unadjusted", pop_total, cond$rr),
    compute_method_summary(complete, morbidity_data, mortality_data,
                            "method1_cases", "deaths_method1",
                            "yld_method1", "yll_method1", "dalys_method1",
                            "Method 1 (Facility)", pop_total, cond$rr),
    compute_method_summary(complete, morbidity_data, mortality_data,
                            "method2_cases", "deaths_method2",
                            "yld_method2", "yll_method2", "dalys_method2",
                            "Method 2 (Catchment)", pop_total, cond$rr),
    compute_method_summary(complete, morbidity_data, mortality_data,
                            "method3_cases", "deaths_method3",
                            "yld_method3", "yll_method3", "dalys_method3",
                            "Method 3 (Bed Capacity)", pop_total, cond$rr),
    compute_method_summary(complete, morbidity_data, mortality_data,
                            "method1b_cases", "deaths_method1b",
                            "yld_method1b", "yll_method1b", "dalys_method1b",
                            "Method 1b (Level 4-6)", pop_total, cond$rr),
    compute_method_summary(complete, morbidity_data, mortality_data,
                            "method5_cases", "deaths_method5",
                            "yld_method5", "yll_method5", "dalys_method5",
                            "Method 5 (MOH 718)", pop_total, cond$rr)
  )

  if (has_khis) {
    summary_by_method <- bind_rows(
      summary_by_method,
      compute_method_summary(complete, morbidity_data, mortality_data,
                              "method0_cases", "deaths_method0",
                              "yld_method0", "yll_method0", "dalys_method0",
                              "Method 0 (KHIS Aggregate)", pop_total, cond$rr)
    )
  }

  summary_by_method <- summary_by_method %>%
    mutate(`Intervention No` = INTERVENTION_ID, Condition = cond$label) %>%
    dplyr::select(`Intervention No`, Condition, Method, everything())

  # ---- Age-standardised rates ------------------------------------------------------
  compute_asr_all_methods <- function(data, case_col, death_col, pop_col) {
    asr_cases <- data %>%
      group_by(`Age years categorical`) %>%
      summarise(cases = sum(.data[[case_col]], na.rm = TRUE),
                pop = sum(.data[[pop_col]], na.rm = TRUE), .groups = "drop") %>%
      compute_asr("cases", "pop", "Age years categorical")

    asr_deaths <- data %>%
      group_by(`Age years categorical`) %>%
      summarise(deaths = sum(.data[[death_col]], na.rm = TRUE),
                pop = sum(.data[[pop_col]], na.rm = TRUE), .groups = "drop") %>%
      compute_asr("deaths", "pop", "Age years categorical")

    list(asr_cases = asr_cases, asr_deaths = asr_deaths)
  }

  asr_results <- list(
    Unadjusted = compute_asr_all_methods(complete, "cases_unadjusted", "deaths_unadjusted", "population_total"),
    Method1 = compute_asr_all_methods(complete, "method1_cases", "deaths_method1", "population_total"),
    Method2 = compute_asr_all_methods(complete, "method2_cases", "deaths_method2", "population_total"),
    Method3 = compute_asr_all_methods(complete, "method3_cases", "deaths_method3", "population_total"),
    Method1b = compute_asr_all_methods(complete, "method1b_cases", "deaths_method1b", "population_total"),
    Method5 = compute_asr_all_methods(complete, "method5_cases", "deaths_method5", "population_total")
  )

  asr_summary <- tibble(
    Method = names(asr_results),
    `ASR Prevalence` = map_dbl(asr_results, ~ .x$asr_cases),
    `ASR Mortality` = map_dbl(asr_results, ~ .x$asr_deaths)
  ) %>%
    mutate(`Intervention No` = INTERVENTION_ID, Condition = cond$label)

  list(
    data_raw = data_raw,
    icd_category_summary = icd_category_summary,
    complete = complete,
    national_summary = national_summary,
    annual_totals = annual_totals,
    county_summary = county_summary,
    summary_by_method = summary_by_method,
    asr_summary = asr_summary,
    khis_diagnostic = khis_diagnostic,
    pop_total = pop_total
  )
}

# -----------------------------------------------------------------------------
# 6b. "HIV Disease" CONDITION FROM THE PLHIV BURDEN SOURCE (Section 5c)
# -----------------------------------------------------------------------------
# Returns the exact same list shape as run_condition_burden() so it can be
# dropped into the same results/combined-tables/Excel-export machinery below,
# but computes every field directly from Proportion_PLHIV.csv (the confirmed
# MAIN source for this condition) instead of running tracker/EMR-based M1-M5
# weighting. Unadjusted and Method 1-5 are identical by design here - there
# is nothing to adjust for under-reporting in an already-modeled estimate.
# -----------------------------------------------------------------------------

build_hiv_disease_from_plhiv <- function(cond, source_df) {

  cat("\n", rep("-", 100), "\n", sep = "")
  cat("[", cond$label, "] Using PLHIV burden source (Proportion_PLHIV.csv, main source)...\n", sep = "")
  cat("   Source rows:", nrow(source_df), "\n")

  icd_category_summary <- source_df %>%
    group_by(Year) %>%
    summarise(
      Records = sum(New_Cases, na.rm = TRUE) + sum(Deaths, na.rm = TRUE),
      Morbidity = sum(New_Cases, na.rm = TRUE),
      Mortality = sum(Deaths, na.rm = TRUE),
      .groups = "drop"
    ) %>%
    mutate(icd_category = "1C62 (PLHIV-modeled, Proportion_PLHIV.csv)",
           `Intervention No` = INTERVENTION_ID, Condition = cond$label) %>%
    dplyr::select(icd_category, Year, everything())

  complete <- source_df %>%
    mutate(
      population_total = population,
      cases_unadjusted = New_Cases, method1_cases = New_Cases, method2_cases = New_Cases,
      method3_cases = New_Cases, method1b_cases = New_Cases, method5_cases = New_Cases,
      deaths_unadjusted = Deaths, deaths_method1 = Deaths, deaths_method2 = Deaths,
      deaths_method3 = Deaths, deaths_method1b = Deaths, deaths_method5 = Deaths,
      yld_unadjusted = YLD, yld_method1 = YLD, yld_method2 = YLD, yld_method3 = YLD,
      yld_method1b = YLD, yld_method5 = YLD,
      yll_unadjusted = YLL, yll_method1 = YLL, yll_method2 = YLL, yll_method3 = YLL,
      yll_method1b = YLL, yll_method5 = YLL,
      dalys_unadjusted = DALYs, dalys_method1 = DALYs, dalys_method2 = DALYs,
      dalys_method3 = DALYs, dalys_method1b = DALYs, dalys_method5 = DALYs,
      daly_rate_unadjusted = DALYs, daly_rate_method1 = DALYs, daly_rate_method2 = DALYs,
      daly_rate_method3 = DALYs, daly_rate_method1b = DALYs, daly_rate_method5 = DALYs,
      `Intervention No` = INTERVENTION_ID, Condition = cond$label
    )

  pop_cells <- complete %>% distinct(county, Year, gender, `Age years categorical`, population_total)
  pop_total <- sum(pop_cells$population_total, na.rm = TRUE)

  national_summary <- complete %>%
    group_by(Year, gender, `Age years categorical`) %>%
    summarise(
      population_total = sum(population_total, na.rm = TRUE),
      PLHIV_Point_Prevalence = sum(PLHIV, na.rm = TRUE),
      cases_unadjusted = sum(cases_unadjusted, na.rm = TRUE),
      cases_method1 = sum(method1_cases, na.rm = TRUE), cases_method2 = sum(method2_cases, na.rm = TRUE),
      cases_method3 = sum(method3_cases, na.rm = TRUE), cases_method1b = sum(method1b_cases, na.rm = TRUE),
      cases_method5 = sum(method5_cases, na.rm = TRUE),
      deaths_unadjusted = sum(deaths_unadjusted, na.rm = TRUE),
      deaths_method1 = sum(deaths_method1, na.rm = TRUE), deaths_method2 = sum(deaths_method2, na.rm = TRUE),
      deaths_method3 = sum(deaths_method3, na.rm = TRUE), deaths_method1b = sum(deaths_method1b, na.rm = TRUE),
      deaths_method5 = sum(deaths_method5, na.rm = TRUE),
      dalys_unadjusted = round(sum(dalys_unadjusted, na.rm = TRUE), 2),
      dalys_method1 = round(sum(dalys_method1, na.rm = TRUE), 2), dalys_method2 = round(sum(dalys_method2, na.rm = TRUE), 2),
      dalys_method3 = round(sum(dalys_method3, na.rm = TRUE), 2), dalys_method1b = round(sum(dalys_method1b, na.rm = TRUE), 2),
      dalys_method5 = round(sum(dalys_method5, na.rm = TRUE), 2),
      daly_rate_unadjusted = round(sum(daly_rate_unadjusted, na.rm = TRUE), 2),
      daly_rate_method1 = round(sum(daly_rate_method1, na.rm = TRUE), 2), daly_rate_method2 = round(sum(daly_rate_method2, na.rm = TRUE), 2),
      daly_rate_method3 = round(sum(daly_rate_method3, na.rm = TRUE), 2), daly_rate_method1b = round(sum(daly_rate_method1b, na.rm = TRUE), 2),
      daly_rate_method5 = round(sum(daly_rate_method5, na.rm = TRUE), 2),
      .groups = "drop"
    ) %>%
    mutate(`Intervention No` = INTERVENTION_ID, Condition = cond$label)

  annual_pop <- pop_cells %>% group_by(Year) %>% summarise(population = sum(population_total, na.rm = TRUE), .groups = "drop")

  annual_totals <- national_summary %>%
    group_by(Year) %>%
    summarise(
      PLHIV_Point_Prevalence = sum(PLHIV_Point_Prevalence),
      cases_unadjusted = sum(cases_unadjusted), cases_method1 = sum(cases_method1), cases_method2 = sum(cases_method2),
      cases_method3 = sum(cases_method3), cases_method1b = sum(cases_method1b), cases_method5 = sum(cases_method5),
      deaths_unadjusted = sum(deaths_unadjusted), deaths_method1 = sum(deaths_method1), deaths_method2 = sum(deaths_method2),
      deaths_method3 = sum(deaths_method3), deaths_method1b = sum(deaths_method1b), deaths_method5 = sum(deaths_method5),
      dalys_unadjusted = round(sum(dalys_unadjusted), 2), dalys_method1 = round(sum(dalys_method1), 2), dalys_method2 = round(sum(dalys_method2), 2),
      dalys_method3 = round(sum(dalys_method3), 2), dalys_method1b = round(sum(dalys_method1b), 2), dalys_method5 = round(sum(dalys_method5), 2),
      daly_rate_unadjusted = round(sum(daly_rate_unadjusted), 2), daly_rate_method1 = round(sum(daly_rate_method1), 2), daly_rate_method2 = round(sum(daly_rate_method2), 2),
      daly_rate_method3 = round(sum(daly_rate_method3), 2), daly_rate_method1b = round(sum(daly_rate_method1b), 2), daly_rate_method5 = round(sum(daly_rate_method5), 2),
      .groups = "drop"
    ) %>%
    left_join(annual_pop, by = "Year") %>%
    dplyr::select(Year, population, PLHIV_Point_Prevalence, everything()) %>%
    mutate(`Intervention No` = INTERVENTION_ID, Condition = cond$label)

  county_summary <- complete %>%
    group_by(county) %>%
    summarise(
      Population = sum(population_total, na.rm = TRUE),
      PLHIV_Point_Prevalence = sum(PLHIV, na.rm = TRUE),
      Cases = sum(cases_unadjusted, na.rm = TRUE),
      Deaths = sum(deaths_unadjusted, na.rm = TRUE),
      DALYs = round(sum(dalys_unadjusted, na.rm = TRUE), 2),
      `DALY Rate` = round(safe_div(sum(dalys_unadjusted, na.rm = TRUE),
                                    sum(population_total, na.rm = TRUE)) * 1e5, 2),
      .groups = "drop"
    ) %>%
    arrange(desc(DALYs)) %>%
    mutate(`Intervention No` = INTERVENTION_ID, Condition = cond$label)

  summary_by_method <- bind_rows(
    compute_method_summary(complete, national_summary, national_summary,
                            "cases_unadjusted", "deaths_unadjusted",
                            "yld_unadjusted", "yll_unadjusted", "dalys_unadjusted",
                            "Unadjusted", pop_total, cond$rr),
    compute_method_summary(complete, national_summary, national_summary,
                            "method1_cases", "deaths_method1",
                            "yld_method1", "yll_method1", "dalys_method1",
                            "Method 1 (Facility)", pop_total, cond$rr),
    compute_method_summary(complete, national_summary, national_summary,
                            "method2_cases", "deaths_method2",
                            "yld_method2", "yll_method2", "dalys_method2",
                            "Method 2 (Catchment)", pop_total, cond$rr),
    compute_method_summary(complete, national_summary, national_summary,
                            "method3_cases", "deaths_method3",
                            "yld_method3", "yll_method3", "dalys_method3",
                            "Method 3 (Bed Capacity)", pop_total, cond$rr),
    compute_method_summary(complete, national_summary, national_summary,
                            "method1b_cases", "deaths_method1b",
                            "yld_method1b", "yll_method1b", "dalys_method1b",
                            "Method 1b (Level 4-6)", pop_total, cond$rr),
    compute_method_summary(complete, national_summary, national_summary,
                            "method5_cases", "deaths_method5",
                            "yld_method5", "yll_method5", "dalys_method5",
                            "Method 5 (MOH 718)", pop_total, cond$rr)
  ) %>%
    mutate(
      Note = "PLHIV-modeled source (Proportion_PLHIV.csv) has no under-reporting to adjust for - all methods are identical by design",
      `Intervention No` = INTERVENTION_ID, Condition = cond$label
    ) %>%
    dplyr::select(`Intervention No`, Condition, Method, everything())

  age_prev <- national_summary %>%
    group_by(`Age years categorical`) %>%
    summarise(cases = sum(cases_unadjusted, na.rm = TRUE), pop = sum(population_total, na.rm = TRUE), .groups = "drop")
  age_mort <- national_summary %>%
    group_by(`Age years categorical`) %>%
    summarise(deaths = sum(deaths_unadjusted, na.rm = TRUE), pop = sum(population_total, na.rm = TRUE), .groups = "drop")

  asr_summary <- tibble(
    Method = c("Unadjusted", "Method1", "Method2", "Method3", "Method1b", "Method5"),
    `ASR Prevalence` = compute_asr(age_prev, "cases", "pop", "Age years categorical"),
    `ASR Mortality` = compute_asr(age_mort, "deaths", "pop", "Age years categorical")
  ) %>%
    mutate(`Intervention No` = INTERVENTION_ID, Condition = cond$label)

  list(
    data_raw = source_df,
    icd_category_summary = icd_category_summary,
    complete = complete,
    national_summary = national_summary,
    annual_totals = annual_totals,
    county_summary = county_summary,
    summary_by_method = summary_by_method,
    asr_summary = asr_summary,
    khis_diagnostic = NULL,
    pop_total = pop_total
  )
}

# -----------------------------------------------------------------------------
# 7. RUN THE PIPELINE FOR EACH CONDITION
# -----------------------------------------------------------------------------

results <- imap(CONDITION_CONFIG, function(cond, key) {
  if (key == "hiv_disease") {
    build_hiv_disease_from_plhiv(cond, source_df = plhiv_source)
  } else {
    run_condition_burden(cond, source_df = df_dfs, khis_agg = KHIS_AGG_BY_CONDITION[[key]])
  }
})

# -----------------------------------------------------------------------------
# 7b. TB-HIV COINFECTION PROXY (Kirinyaga DSTB Register)
# -----------------------------------------------------------------------------
# Direct-proxy method (confirmed): the percentage of TB patients who test
# HIV-positive in Kirinyaga county's DSTB register is applied AS-IS to this
# script's own PLWHIV "HIV Disease" case count (Section 5b/6) as the estimated
# share of PLHIV who likely also have TB - i.e. P(TB|HIV+) is approximated by
# P(HIV+|TB) directly, with no population-prevalence (Bayes) correction. This
# is a Kirinyaga-county-only proxy rate, NOT a national estimate - no national
# tracker field captures HIV-testing-result-among-TB-patients the way the
# DSTB register does, so this is presented as a county-level pilot rate
# applied nationally, and should be read as directional (for prioritising
# TB-LAM screening among PLHIV, especially those at advanced HIV disease
# stages), not a precise national count.
# -----------------------------------------------------------------------------

cat("\n[7b] Building TB-HIV coinfection proxy (Kirinyaga DSTB register)...\n")

dstb_register <- readxl::read_excel("DSTB_Register_20260219_No_Patient_Name.xlsx") %>%
  mutate(Year = as.integer(Year)) %>%
  filter(Year >= YEAR_START, Year <= YEAR_END)

tb_hiv_coinfection_kirinyaga <- dstb_register %>%
  filter(!is.na(`HIV Testing Result`)) %>%
  count(Year, `HIV Testing Result`, name = "Cases") %>%
  group_by(Year) %>%
  mutate(
    Total_Tested = sum(Cases),
    Pct = round(safe_div(Cases, Total_Tested) * 100, 1)
  ) %>%
  ungroup() %>%
  mutate(`Intervention No` = INTERVENTION_ID) %>%
  arrange(Year, desc(Cases))

cat("   Kirinyaga DSTB register HIV-testing-result breakdown among TB patients:\n")
print(tb_hiv_coinfection_kirinyaga)

tb_hiv_coinfection_rate <- tb_hiv_coinfection_kirinyaga %>%
  filter(`HIV Testing Result` == "Positive") %>%
  dplyr::select(Year, TB_Patients_HIV_Positive = Cases, Total_TB_Patients_Tested = Total_Tested,
                Pct_TB_Patients_HIV_Positive = Pct)

# Apply directly (direct-proxy method) to the true PLHIV point-prevalence
# (from results$hiv_disease$annual_totals, Section 6b/5c) as the estimated
# number/share of the standing PLHIV population likely to also have TB, to
# help prioritise TB-LAM screening.
tb_hiv_priority_estimate <- results$hiv_disease$annual_totals %>%
  dplyr::select(Year, PLHIV_Point_Prevalence) %>%
  left_join(tb_hiv_coinfection_rate, by = "Year") %>%
  mutate(
    Estimated_TB_Cases_Among_PLHIV = round(safe_div(PLHIV_Point_Prevalence * Pct_TB_Patients_HIV_Positive, 100), 0),
    `Intervention No` = INTERVENTION_ID,
    Method_Note = "Direct-proxy: Kirinyaga DSTB-register TB-patients-HIV+ rate applied directly to the national PLHIV point-prevalence total from Proportion_PLHIV.csv (no Bayes correction; Kirinyaga-only rate, not a national coinfection survey)"
  ) %>%
  arrange(Year)

cat("\n   TB-in-PLHIV priority estimate (direct proxy - Kirinyaga rate x PLHIV cases):\n")
print(tb_hiv_priority_estimate %>% dplyr::select(-Method_Note))

# -----------------------------------------------------------------------------
# 8. COMBINED (INTERVENTION-LEVEL) TABLES ACROSS ALL CONDITIONS
# -----------------------------------------------------------------------------

cat("\n", rep("-", 100), "\n", sep = "")
cat("Building combined intervention-level tables across all conditions...\n")

combined_complete <- bind_rows(map(results, "complete"))
combined_national <- bind_rows(map(results, "national_summary"))
combined_annual_by_condition <- bind_rows(map(results, "annual_totals"))
combined_county <- bind_rows(map(results, "county_summary"))
combined_summary_by_method <- bind_rows(map(results, "summary_by_method"))
combined_asr <- bind_rows(map(results, "asr_summary"))
combined_icd_category <- bind_rows(map(results, "icd_category_summary"))

# Overall annual totals across ALL conditions combined (cases/deaths/DALYs sum;
# population re-derived from distinct county/year/gender/age cells across the
# union of all four conditions' complete data, to avoid quadruple-counting the
# general population when the same demographic cell reports more than one
# condition).
combined_pop_cells <- combined_complete %>%
  distinct(county, Year, gender, `Age years categorical`, population_total)

overall_annual_pop <- combined_pop_cells %>%
  group_by(Year) %>%
  summarise(population = sum(population_total, na.rm = TRUE), .groups = "drop")

overall_annual_totals <- combined_annual_by_condition %>%
  group_by(Year) %>%
  summarise(
    cases_unadjusted = sum(cases_unadjusted),
    deaths_unadjusted = sum(deaths_unadjusted),
    dalys_unadjusted = round(sum(dalys_unadjusted), 2),
    dalys_method1 = round(sum(dalys_method1), 2),
    dalys_method2 = round(sum(dalys_method2), 2),
    dalys_method3 = round(sum(dalys_method3), 2),
    dalys_method1b = round(sum(dalys_method1b), 2),
    dalys_method5 = round(sum(dalys_method5), 2),
    .groups = "drop"
  ) %>%
  left_join(overall_annual_pop, by = "Year") %>%
  mutate(
    daly_rate_unadjusted = round(safe_div(dalys_unadjusted, population) * 1e5, 2),
    daly_rate_method1 = round(safe_div(dalys_method1, population) * 1e5, 2),
    daly_rate_method2 = round(safe_div(dalys_method2, population) * 1e5, 2),
    daly_rate_method3 = round(safe_div(dalys_method3, population) * 1e5, 2),
    daly_rate_method1b = round(safe_div(dalys_method1b, population) * 1e5, 2),
    daly_rate_method5 = round(safe_div(dalys_method5, population) * 1e5, 2),
    `Intervention No` = INTERVENTION_ID,
    Condition = "All Conditions Combined"
  ) %>%
  dplyr::select(Year, population, everything())

# Overall pooled county summary (across all four conditions)
overall_county_summary <- combined_complete %>%
  group_by(county) %>%
  summarise(
    Population = sum(population_total, na.rm = TRUE),
    Cases = sum(cases_unadjusted, na.rm = TRUE),
    Deaths = sum(deaths_unadjusted, na.rm = TRUE),
    DALYs = round(sum(dalys_unadjusted, na.rm = TRUE), 2),
    .groups = "drop"
  ) %>%
  arrange(desc(DALYs)) %>%
  mutate(
    `DALY Rate` = round(safe_div(DALYs, Population) * 1e5, 2),
    `Intervention No` = INTERVENTION_ID,
    Condition = "All Conditions Combined"
  )

# Overall pooled summary-by-method (across all four conditions, unadjusted +
# each adjustment method), giving the intervention's total expected burden.
overall_pop_total <- sum(combined_pop_cells$population_total, na.rm = TRUE)
overall_rr <- mean(map_dbl(CONDITION_CONFIG, "rr"))  # blended RR across conditions (see Metadata)

overall_morb <- combined_complete %>%
  mutate(cases_unadjusted = cases_unadjusted, method1_cases = method1_cases,
         method2_cases = method2_cases, method3_cases = method3_cases,
         method1b_cases = method1b_cases, method5_cases = method5_cases,
         population_total = population_total)
overall_mort <- combined_complete %>%
  mutate(deaths_unadjusted = deaths_unadjusted, deaths_method1 = deaths_method1,
         deaths_method2 = deaths_method2, deaths_method3 = deaths_method3,
         deaths_method1b = deaths_method1b, deaths_method5 = deaths_method5,
         population_total_mort = population_total)

overall_summary_by_method <- bind_rows(
  compute_method_summary(combined_complete, overall_morb, overall_mort,
                          "cases_unadjusted", "deaths_unadjusted",
                          "yld_unadjusted", "yll_unadjusted", "dalys_unadjusted",
                          "Unadjusted", overall_pop_total, overall_rr),
  compute_method_summary(combined_complete, overall_morb, overall_mort,
                          "method1_cases", "deaths_method1",
                          "yld_method1", "yll_method1", "dalys_method1",
                          "Method 1 (Facility)", overall_pop_total, overall_rr),
  compute_method_summary(combined_complete, overall_morb, overall_mort,
                          "method2_cases", "deaths_method2",
                          "yld_method2", "yll_method2", "dalys_method2",
                          "Method 2 (Catchment)", overall_pop_total, overall_rr),
  compute_method_summary(combined_complete, overall_morb, overall_mort,
                          "method3_cases", "deaths_method3",
                          "yld_method3", "yll_method3", "dalys_method3",
                          "Method 3 (Bed Capacity)", overall_pop_total, overall_rr),
  compute_method_summary(combined_complete, overall_morb, overall_mort,
                          "method1b_cases", "deaths_method1b",
                          "yld_method1b", "yll_method1b", "dalys_method1b",
                          "Method 1b (Level 4-6)", overall_pop_total, overall_rr),
  compute_method_summary(combined_complete, overall_morb, overall_mort,
                          "method5_cases", "deaths_method5",
                          "yld_method5", "yll_method5", "dalys_method5",
                          "Method 5 (MOH 718)", overall_pop_total, overall_rr)
) %>%
  mutate(`Intervention No` = INTERVENTION_ID, Condition = "All Conditions Combined") %>%
  dplyr::select(`Intervention No`, Condition, Method, everything())

# Condition-level DALY share (which condition drives most of the intervention burden)
condition_daly_share <- combined_annual_by_condition %>%
  group_by(Condition) %>%
  summarise(Total_DALYs_Unadjusted = round(sum(dalys_unadjusted), 2), .groups = "drop") %>%
  mutate(
    Share_Pct = round(safe_div(Total_DALYs_Unadjusted, sum(Total_DALYs_Unadjusted)) * 100, 1),
    `Intervention No` = INTERVENTION_ID
  ) %>%
  arrange(desc(Total_DALYs_Unadjusted))

# -----------------------------------------------------------------------------
# 9. EXPORT TO EXCEL
# -----------------------------------------------------------------------------

cat("\n[Export] Writing workbook to Excel...\n")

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

write_sheet <- function(wb, sheet_name, data_df) {
  addWorksheet(wb, sheetName = sheet_name, gridLines = FALSE)
  writeDataTable(wb, sheet = sheet_name, x = data_df, startRow = 1,
                 tableStyle = "TableStyleMedium2", headerStyle = header_style,
                 withFilter = TRUE, bandedRows = TRUE)
  setColWidths(wb, sheet_name, cols = seq_along(names(data_df)), widths = "auto")
  freezePane(wb, sheet_name, firstRow = TRUE)
}

# ---- 9.1 Per-condition tabs (all four conditions, each with a full set) --------
for (cond_key in names(CONDITION_CONFIG)) {
  cond <- CONDITION_CONFIG[[cond_key]]
  res  <- results[[cond_key]]
  sp   <- cond$sheet

  write_sheet(wb, paste0(sp, "_Complete"), res$complete)
  write_sheet(wb, paste0(sp, "_National"), res$national_summary)
  write_sheet(wb, paste0(sp, "_Annual"), res$annual_totals)
  write_sheet(wb, paste0(sp, "_County"), res$county_summary)
  write_sheet(wb, paste0(sp, "_Summary_Method"), res$summary_by_method)
  write_sheet(wb, paste0(sp, "_ASR"), res$asr_summary)
  write_sheet(wb, paste0(sp, "_ICD_Category"), res$icd_category_summary)
  if (!is.null(res$khis_diagnostic)) {
    write_sheet(wb, paste0(sp, "_KHIS_Diagnostic"), res$khis_diagnostic)
  }
}

# ---- 9.2 Combined (intervention-level) tabs --------------------------------------
write_sheet(wb, "Combined_Complete", combined_complete)
write_sheet(wb, "Combined_National", combined_national)
write_sheet(wb, "Combined_Annual_ByCondition", combined_annual_by_condition)
write_sheet(wb, "Combined_Annual_Total", overall_annual_totals)
write_sheet(wb, "Combined_County", combined_county)
write_sheet(wb, "Combined_County_Overall", overall_county_summary)
write_sheet(wb, "Combined_Summary_Method", combined_summary_by_method)
write_sheet(wb, "Combined_Summary_Overall", overall_summary_by_method)
write_sheet(wb, "Combined_ASR", combined_asr)
write_sheet(wb, "Combined_ICD_Category", combined_icd_category)
write_sheet(wb, "Condition_DALY_Share", condition_daly_share)

# ---- 9.2b TB-HIV coinfection proxy tabs (Section 7b) -----------------------------
write_sheet(wb, "TB_HIV_Coinfection_Kirinyaga", tb_hiv_coinfection_kirinyaga)
write_sheet(wb, "TB_HIV_Priority_Estimate", tb_hiv_priority_estimate)

# ---- 9.3 Metadata -----------------------------------------------------------------
condition_meta_rows <- map_dfr(CONDITION_CONFIG, function(cond) {
  tibble(
    Condition = cond$label,
    `ICD-11 Codes` = paste(names(cond$icd_codes), collapse = "; "),
    `ICD-11 Descriptions` = paste(cond$icd_codes, collapse = "; "),
    `Disability Weight` = cond$dw,
    `DW Source` = cond$dw_source,
    `Relative Risk (RR)` = cond$rr,
    `RR Source` = cond$rr_source
  )
})

metadata <- tibble(
  Parameter = c(
    "Intervention No",
    "Intervention Label",
    "Rationale",
    "Target Population",
    "Conditions Covered",
    "Time Period",
    "Data Source",
    "Methods Applied",
    "YLD Formula (Crude)",
    "YLL Formula (Crude)",
    "DALYs Formula (Crude)",
    "YLD Formula (Rate-based)",
    "YLL Formula (Rate-based)",
    "DALYs Formula (Rate-based)",
    "CI Method",
    "PAF Method",
    "Standardization",
    "Note on ICD Codes",
    "HIV Disease Data Source (PLHIV Burden Table)",
    "TB-HIV Coinfection Proxy Method",
    "Date Generated",
    "R Version",
    "Platform"
  ),
  Value = c(
    INTERVENTION_ID,
    INTERVENTION_LABEL,
    INTERVENTION_RATIONALE,
    TARGET_POPULATION,
    paste(map_chr(CONDITION_CONFIG, "label"), collapse = "; "),
    paste(YEAR_START, "-", YEAR_END),
    "DHIS2 M&M Tracker + Method 0 KHIS Aggregate (Tuberculosis); Proportion_PLHIV.csv pre-computed PLHIV burden table as MAIN source (HIV Disease) - see 'HIV Disease Data Source' row below",
    paste(METHODS_LABEL, collapse = ", "),
    "Cases x Disability Weight (condition-specific)",
    "Deaths x Life Expectancy (KNBS)",
    "YLL + YLD (Crude counts)",
    "Prevalence (per 100,000) x Disability Weight",
    "Death Rate (per 100,000) x Life Expectancy",
    "YLL Rate + YLD Rate (per 100,000)",
    "Exact Mid-P Poisson (95% CI)",
    "Levin's Formula: P(RR-1)/[P(RR-1)+1]",
    "Direct Age-Standardization (population reference)",
"ICD-11 Codes and Disease/Condition Name were both 'Not provided' in the intervention brief for this HIV programme row. The condition mapping below (HIV Disease, ICD-11 1C62/1C62.Z, plus Tuberculosis where the service specifically screens for TB in PLHIV) was derived from the Target Population description rather than a coded field in the source sheet. Confirm against clinical/programme scope before costing use.",
"For HIV Disease only: Proportion_PLHIV.csv, a pre-computed county/age/sex/year PLHIV burden table (New_Cases, Deaths, YLL, YLD, DALYs, PLHIV point-prevalence, population), used directly - NOT the DHIS2 M&M tracker and NOT the raw HIV_data.zip PLWHIV registry run through M1-M5 weighting (an earlier version of this script did the latter; its point-prevalence total came to ~2.7M, nearly double Kenya's known ~1.4-1.5M PLHIV, most likely from unrecorded deaths / unresolved LTFU / facility transfers inflating a raw cumulative EMR headcount - Proportion_PLHIV.csv's ~1.2-1.3M/year total is a much closer match). Since this source has no separate under-reporting-adjustment variant, Unadjusted and Method 1-5 are identical by design for this condition. CD4-test-specific EMR analysis (a different intervention/script) still uses the raw HIV_data.zip registry directly, per programme guidance.",
"Direct-proxy method: the % of TB patients testing HIV-positive in Kirinyaga county's DSTB register (DSTB_Register_20260219_No_Patient_Name.xlsx) is applied AS-IS to the national PLHIV point-prevalence total (Proportion_PLHIV.csv, see 'HIV Disease Data Source' row) as the estimated share of the standing PLHIV population who likely also have TB - i.e. P(TB|HIV+) is approximated directly by P(HIV+|TB), with no Bayes correction. This is a Kirinyaga-county-only proxy rate applied nationally (no national tracker field captures HIV-testing-result-among-TB-patients the way the DSTB register does), so treat as directional for prioritising TB-LAM screening among PLHIV - not a precise national count. See TB_HIV_Coinfection_Kirinyaga / TB_HIV_Priority_Estimate sheets.",
    format(Sys.Date(), "%d %B %Y"),
    as.character(getRversion()),
    ifelse(.Platform$OS.type == "windows", "Windows", "Unix/Linux")
  )
)

write_sheet(wb, "Metadata", metadata)
write_sheet(wb, "Condition_Config", condition_meta_rows)

# ---- 9.4 Save workbook --------------------------------------------------------------
saveWorkbook(wb, file = OUTPUT_FILE, overwrite = TRUE)
cat("\nExcel file saved:\n  ", normalizePath(OUTPUT_FILE), "\n")

# -----------------------------------------------------------------------------
# 10. CONSOLE OUTPUT SUMMARY
# -----------------------------------------------------------------------------

cat("\n", rep("=", 100), "\n", sep = "")
cat(INTERVENTION_ID, " - ", INTERVENTION_LABEL, " - FINAL SUMMARY\n", sep = "")
cat(rep("=", 100), "\n\n", sep = "")

cat("KEY FINDINGS BY CONDITION:\n")
for (cond_key in names(CONDITION_CONFIG)) {
  cond <- CONDITION_CONFIG[[cond_key]]
  res  <- results[[cond_key]]
  cat("  -", cond$label, "\n")
  cat("      Records:", nrow(res$data_raw), " | Population base:", fmt_n(res$pop_total), "\n")
}

cat("\nCONDITION DALY SHARE (Unadjusted):\n")
print(condition_daly_share)

cat("\nOVERALL ANNUAL TOTALS (All Conditions Combined):\n")
print(overall_annual_totals %>% dplyr::select(Year, population, cases_unadjusted,
                                               deaths_unadjusted, dalys_unadjusted,
                                               daly_rate_unadjusted))

cat("\nOUTPUT FILE:\n  ", normalizePath(OUTPUT_FILE), "\n\n")
cat("  Excel Sheets:\n")
for (cond_key in names(CONDITION_CONFIG)) {
  sp <- CONDITION_CONFIG[[cond_key]]$sheet
  cat("    -", sp, "_Complete / _National / _Annual / _County / _Summary_Method / _ASR / _ICD_Category\n")
}
cat("    - Combined_Complete / _National / _Annual_ByCondition / _Annual_Total\n")
cat("    - Combined_County / _County_Overall / _Summary_Method / _Summary_Overall\n")
cat("    - Combined_ASR / _ICD_Category / Condition_DALY_Share\n")
cat("    - Metadata / Condition_Config\n")

cat("\n", rep("=", 100), "\n", sep = "")
cat("ANALYSIS COMPLETE - ", format(Sys.time(), "%Y-%m-%d %H:%M:%S"), "\n")
cat(rep("=", 100), "\n", sep = "")

# =============================================================================
# END OF ANALYSIS - INTERV-HIV-PRG-2026-04-0005 TB-LAM Lateral Flow Assay for TB Screening in PLHIV with AHD
# =============================================================================
