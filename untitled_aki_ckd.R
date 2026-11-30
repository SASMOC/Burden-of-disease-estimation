# =============================================================================
# AKI & CKD BURDEN OF DISEASE ANALYSIS - COMPLETE IMPLEMENTATION (FIXED)
# =============================================================================
# DISEASES: Acute Kidney Injury (AKI) & Chronic Kidney Disease (CKD)
# ICD-11: GB60 (AKI) & GB61 (CKD)
# DISABILITY WEIGHTS: AKI = 0.051, CKD Stage 5 = 0.571, CKD Stage 4 = 0.104, 
#                     CKD Stages 1-3 = 0.069 (GBD 2019)
# RR FOR MORTALITY: AKI = 2.8, CKD = 2.2 (GBD 2019)
# DATA SOURCE: DHIS2 M&M Tracker
# METHODS: M0 (Unadjusted), M1 (Facility), M2 (Catchment), M3 (Bed Capacity),
#          M1b (Level 4-6), M5 (MOH 718)
# INTERVENTIONS: Multiple intervention IDs for CKD, single for AKI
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
  "stringdist", "fuzzyjoin", "here", "data.table"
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
# 2. DEFINE MISSING FUNCTIONS
# -----------------------------------------------------------------------------

## Cleaning the population age groups 
population <- population |>
  mutate(
    age_group = case_when(
      age_group %in% c("4-Jan", "Jan-4") ~ "1-4",
      age_group %in% c("9-May", "May-9") ~ "5-9",
      age_group %in% c("14-Oct", "Oct-14") ~ "10-14",
      TRUE ~ age_group
    )
  )

#' Standardise reporting mode
standardise_reporting_mode <- function(x) {
  case_when(
    x %in% c("Mortality", "Bid", "Unknown") ~ "Mortality",
    TRUE ~ "Morbidity"
  )
}

# -----------------------------------------------------------------------------
# 3. INTERVENTION IDs DEFINITION
# -----------------------------------------------------------------------------

# AKI Intervention ID (single)
AKI_INTERVENTION_ID <- "INTERV-2026-03-04-0001"

# CKD Intervention IDs (multiple - will be repeated for each row)
CKD_INTERVENTION_IDS <- c(
  "INTERV-2025-12-15-0001",
  "INTERV-2025-11-05-0002",
  "INTERV-NRFH-2026-04-0007",
  "INTERV-NRFH-2026-04-0008",
  "INTERV-2025-11-04-0008",
  "INTERV-NRFH-2026-04-0009",
  "INTERV-SHA-2026-04-0006",
  "INTERV-2025-11-04-0002"
)

# -----------------------------------------------------------------------------
# 3b. INTERVENTION No -> SERVICE REFERENCE LOOKUP (documentation only)
# -----------------------------------------------------------------------------
# Reference only - not joined into the crossing()/distribution logic below.
# NOTE: INTERV-2025-11-04-0002 is in CKD_INTERVENTION_IDS above but was not
# part of the service list supplied for this table, so it has no row here.

intervention_groups <- tribble(
  ~group,                     ~`Intervention No`,          ~Title,
  "ckd_haemodialysis",        "INTERV-NRFH-2026-04-0007",  "Renal - Haemodialysis Tariff",
  "ckd_haemodialysis",        "INTERV-2025-11-05-0002",    "Increase Number of Covered Dialysis Sessions to Three Per Week and Provide Medication",
  "ckd_haemodialysis",        "INTERV-2025-12-15-0001",    "Updating SHA Input in Chronic Kidney Disease Treatments and Management",
  "ckd_peritoneal_dialysis",  "INTERV-NRFH-2026-04-0008",  "Renal - Peritoneal Dialysis (PD)",
  "ckd_peritoneal_dialysis",  "INTERV-2025-12-15-0001",    "Updating SHA Input in Chronic Kidney Disease Treatments and Management",
  "aki_benefit_package",      "INTERV-2026-03-04-0001",    "Acute Kidney Injury (AKI) Benefit Package",
  "kidney_transplant",        "INTERV-NRFH-2026-04-0009",  "Transplant Services",
  "kidney_transplant",        "INTERV-2025-11-04-0008",    "Drug Allocation: Immunosuppressants for Renal Transplant Patients",
  "post_kidney_transplant",   "INTERV-SHA-2026-04-0006",   "Post-Kidney Transplant Scope"
)

intervention_services <- tribble(
  ~group,                     ~`Service Name`,
  "ckd_haemodialysis",        "Chronic Haemodialysis - Child (maintenance)",
  "ckd_haemodialysis",        "Chronic Haemodialysis - Child (start)",
  "ckd_haemodialysis",        "Chronic Haemodialysis - Adult (maintenance)",
  "ckd_haemodialysis",        "Chronic Haemodialysis - Adult (start)",
  "ckd_peritoneal_dialysis",  "Chronic Peritoneal Dialysis - Child (maintenance)",
  "ckd_peritoneal_dialysis",  "Chronic Peritoneal Dialysis - Child (start)",
  "ckd_peritoneal_dialysis",  "Chronic Peritoneal Dialysis - Adult (maintenance)",
  "ckd_peritoneal_dialysis",  "Chronic Peritoneal Dialysis - Adult (start)",
  "aki_benefit_package",      "Acute Haemodialysis - Child",
  "aki_benefit_package",      "Acute Haemodialysis - Adult",
  "aki_benefit_package",      "Acute Peritoneal Dialysis - Child",
  "aki_benefit_package",      "Acute Peritoneal Dialysis - Adult",
  "kidney_transplant",        "Kidney transplant - living donor evaluation",
  "kidney_transplant",        "Kidney transplant - recipient evaluation",
  "kidney_transplant",        "Kidney transplant - recipient surgery - perfect match",
  "kidney_transplant",        "Kidney transplant - recipient surgery - High Mismatch (HLA 0-2/6)",
  "kidney_transplant",        "Kidney transplant - recipient surgery - Highly Immunized (PRA>50%)",
  "kidney_transplant",        "Kidney transplant - Pediatric Transplant",
  "kidney_transplant",        "Kidney Donation Surgery (nephrectomy)",
  "kidney_transplant",        "Deceased Kidney Donation",
  "post_kidney_transplant",   "Post-Kidney Transplant Follow-Up",
  "post_kidney_transplant",   "Post-Kidney Donation Follow-Up"
)

INTERVENTION_SERVICE_REFERENCE <- intervention_groups |>
  left_join(intervention_services, by = "group", relationship = "many-to-many") |>
  dplyr::select(`Intervention No`, Title, `Service Name`, group) |>
  arrange(group, `Intervention No`, `Service Name`)

cat("\n   Intervention -> Service reference table:", nrow(INTERVENTION_SERVICE_REFERENCE), "rows\n")
print(INTERVENTION_SERVICE_REFERENCE)

# -----------------------------------------------------------------------------
# 4. HELPER FUNCTIONS
# -----------------------------------------------------------------------------

#' Safe Division - Handles NA/zero denominators
safe_div <- function(num, den) {
  ifelse(is.na(den) | den == 0, 0, num / den)
}

#' Exact Poisson 95% Confidence Intervals - Handles both single values and vectors
poisson_ci <- function(n, alpha = 0.05) {
  if (length(n) > 1) {
    result_lo <- numeric(length(n))
    result_hi <- numeric(length(n))
    for (i in seq_along(n)) {
      if (n[i] == 0) {
        result_lo[i] <- 0
        result_hi[i] <- qchisq(1 - alpha, 2) / 2
      } else {
        result_lo[i] <- qchisq(alpha / 2, 2 * n[i]) / 2
        result_hi[i] <- qchisq(1 - alpha / 2, 2 * (n[i] + 1)) / 2
      }
    }
    return(list(lo = result_lo, hi = result_hi))
  }
  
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

# -----------------------------------------------------------------------------
# 5. FORMATTING HELPERS
# -----------------------------------------------------------------------------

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
# 6. COMPLETE compute_method_summary FUNCTION
# -----------------------------------------------------------------------------

compute_method_summary <- function(df, 
                                   case_col, 
                                   death_col, 
                                   yld_col, 
                                   yll_col, 
                                   daly_col,
                                   method_name,
                                   pop_total,
                                   rr_value,
                                   morb_df = NULL,
                                   mort_df = NULL) {
  
  total_cases <- sum(df[[case_col]], na.rm = TRUE)
  total_deaths <- sum(df[[death_col]], na.rm = TRUE)
  total_yld <- sum(df[[yld_col]], na.rm = TRUE)
  total_yll <- sum(df[[yll_col]], na.rm = TRUE)
  total_dalys <- sum(df[[daly_col]], na.rm = TRUE)
  
  ci_cases <- poisson_ci(total_cases)
  ci_deaths <- poisson_ci(total_deaths)
  ci_dalys <- poisson_ci(round(total_dalys))
  ci_yll <- poisson_ci(round(total_yll))
  ci_yld <- poisson_ci(round(total_yld))
  
  cfr <- safe_div(total_deaths, total_cases + total_deaths) * 100
  crude_prev <- safe_div(total_cases, pop_total) * 1e5
  mortality_rate <- safe_div(total_deaths, pop_total) * 1e5
  seroprev <- safe_div(total_cases, pop_total) * 100
  daly_rate <- safe_div(total_dalys, pop_total) * 1e5
  yll_rate <- safe_div(total_yll, pop_total) * 1e5
  yld_rate <- safe_div(total_yld, pop_total) * 1e5
  
  prev_lo <- safe_div(ci_cases$lo, pop_total) * 1e5
  prev_hi <- safe_div(ci_cases$hi, pop_total) * 1e5
  mort_lo <- safe_div(ci_deaths$lo, pop_total) * 1e5
  mort_hi <- safe_div(ci_deaths$hi, pop_total) * 1e5
  sero_lo <- safe_div(ci_cases$lo, pop_total) * 100
  sero_hi <- safe_div(ci_cases$hi, pop_total) * 100
  daly_rate_lo <- safe_div(ci_dalys$lo, pop_total) * 1e5
  daly_rate_hi <- safe_div(ci_dalys$hi, pop_total) * 1e5
  yll_rate_lo <- safe_div(ci_yll$lo, pop_total) * 1e5
  yll_rate_hi <- safe_div(ci_yll$hi, pop_total) * 1e5
  yld_rate_lo <- safe_div(ci_yld$lo, pop_total) * 1e5
  yld_rate_hi <- safe_div(ci_yld$hi, pop_total) * 1e5
  
  cfr_denom <- total_cases + total_deaths
  cfr_lo <- safe_div(ci_deaths$lo, cfr_denom) * 100
  cfr_hi <- safe_div(ci_deaths$hi, cfr_denom) * 100
  
  paf <- levin_paf(total_cases, pop_total, rr_value)
  paf_lo <- levin_paf(ci_cases$lo, pop_total, rr_value)
  paf_hi <- levin_paf(ci_cases$hi, pop_total, rr_value)
  
  asr_prev <- NA
  asr_mort <- NA
  asr_prev_lo <- NA
  asr_prev_hi <- NA
  asr_mort_lo <- NA
  asr_mort_hi <- NA
  
  if (!is.null(morb_df) && !is.null(mort_df) && nrow(morb_df) > 0 && nrow(mort_df) > 0) {
    tryCatch({
      age_prev <- morb_df |>
        group_by(`Age years categorical`) |>
        summarise(
          cases = sum(.data[[case_col]], na.rm = TRUE),
          pop = sum(population_total, na.rm = TRUE),
          .groups = "drop"
        )
      
      age_mort <- mort_df |>
        group_by(`Age years categorical`) |>
        summarise(
          deaths = sum(.data[[death_col]], na.rm = TRUE),
          pop = sum(population_total, na.rm = TRUE),
          .groups = "drop"
        )
      
      if (nrow(age_prev) > 0 && sum(age_prev$pop, na.rm = TRUE) > 0) {
        asr_prev <- compute_asr(age_prev, "cases", "pop", "Age years categorical")
        
        age_prev_ci <- age_prev |>
          rowwise() |>
          mutate(
            ci_lo = if (cases == 0) 0 else qchisq(0.025, 2 * cases) / 2,
            ci_hi = if (cases == 0) qchisq(0.975, 2) / 2 else qchisq(0.975, 2 * (cases + 1)) / 2
          ) |>
          ungroup()
        
        asr_prev_lo <- compute_asr(age_prev_ci, "ci_lo", "pop", "Age years categorical")
        asr_prev_hi <- compute_asr(age_prev_ci, "ci_hi", "pop", "Age years categorical")
      }
      
      if (nrow(age_mort) > 0 && sum(age_mort$pop, na.rm = TRUE) > 0) {
        asr_mort <- compute_asr(age_mort, "deaths", "pop", "Age years categorical")
        
        age_mort_ci <- age_mort |>
          rowwise() |>
          mutate(
            ci_lo = if (deaths == 0) 0 else qchisq(0.025, 2 * deaths) / 2,
            ci_hi = if (deaths == 0) qchisq(0.975, 2) / 2 else qchisq(0.975, 2 * (deaths + 1)) / 2
          ) |>
          ungroup()
        
        asr_mort_lo <- compute_asr(age_mort_ci, "ci_lo", "pop", "Age years categorical")
        asr_mort_hi <- compute_asr(age_mort_ci, "ci_hi", "pop", "Age years categorical")
      }
    }, error = function(e) {})
  }
  
  list(
    method = method_name,
    total_cases = total_cases,
    total_deaths = total_deaths,
    total_pop = pop_total,
    total_dalys = total_dalys,
    total_yll = total_yll,
    total_yld = total_yld,
    daly_rate = daly_rate,
    yll_rate = yll_rate,
    yld_rate = yld_rate,
    crude_prev = crude_prev,
    mortality_rate = mortality_rate,
    cfr = cfr,
    seroprev = seroprev,
    paf = paf,
    asr_prev = asr_prev,
    asr_mort = asr_mort,
    ci_cases_lo = ci_cases$lo,
    ci_cases_hi = ci_cases$hi,
    ci_deaths_lo = ci_deaths$lo,
    ci_deaths_hi = ci_deaths$hi,
    ci_dalys_lo = ci_dalys$lo,
    ci_dalys_hi = ci_dalys$hi,
    prev_lo = prev_lo,
    prev_hi = prev_hi,
    mort_lo = mort_lo,
    mort_hi = mort_hi,
    daly_rate_lo = daly_rate_lo,
    daly_rate_hi = daly_rate_hi,
    yll_rate_lo = yll_rate_lo,
    yll_rate_hi = yll_rate_hi,
    yld_rate_lo = yld_rate_lo,
    yld_rate_hi = yld_rate_hi,
    cfr_lo = cfr_lo,
    cfr_hi = cfr_hi,
    paf_lo = paf_lo,
    paf_hi = paf_hi,
    yll_ci_lo = ci_yll$lo,
    yll_ci_hi = ci_yll$hi,
    yld_ci_lo = ci_yld$lo,
    yld_ci_hi = ci_yld$hi,
    asr_prev_lo = asr_prev_lo,
    asr_prev_hi = asr_prev_hi,
    asr_mort_lo = asr_mort_lo,
    asr_mort_hi = asr_mort_hi,
    sero_lo = sero_lo,
    sero_hi = sero_hi
  )
}

#' Extract formatted summary row
extract_summary_row <- function(s) {
  tibble(
    Cases = fmt_ci_n(s$total_cases, s$ci_cases_lo, s$ci_cases_hi),
    Deaths = fmt_ci_n(s$total_deaths, s$ci_deaths_lo, s$ci_deaths_hi),
    DALYs = fmt_ci_n(s$total_dalys, s$ci_dalys_lo, s$ci_dalys_hi),
    YLL = fmt_ci_n(s$total_yll, s$yll_ci_lo, s$yll_ci_hi),
    YLD = fmt_ci_n(s$total_yld, s$yld_ci_lo, s$yld_ci_hi),
    `DALYs per 100k` = fmt_ci(s$daly_rate, s$daly_rate_lo, s$daly_rate_hi),
    `YLL per 100k` = fmt_ci(s$yll_rate, s$yll_rate_lo, s$yll_rate_hi),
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
# 7. DISEASE-SPECIFIC CONSTANTS
# -----------------------------------------------------------------------------

DISEASE_CONFIG <- list(
  aki = list(
    code = "gb60",
    label = "Acute Kidney Injury",
    icd11 = "GB60",
    dw = 0.051,
    rr = 2.8,
    dw_source = "Salomon et al. (GBD 2019)"
  ),
  ckd = list(
    code = "gb61",
    label = "Chronic Kidney Disease",
    icd11 = "GB61",
    dw_stage5 = 0.571,
    dw_stage4 = 0.104,
    dw_stages1_3 = 0.069,
    rr = 2.2,
    dw_source = "GBD ckd_dw.csv"
  ),
  year_start = 2022,
  year_end = 2025,
  methods = c("Unadjusted", "M1_Facility", "M2_Catchment", 
              "M3_BedCapacity", "M1b_Level4-6", "M5_MOH718")
)

# Output configuration
OUTPUT_CONFIG <- list(
  dir = "Outputs",
  prefix = "AKI_CKD_Burden_of_Disease",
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
# 8. POPULATION LOOKUP
# -----------------------------------------------------------------------------

pop_lookup <- population %>%
  group_by(county, year_le, age_group, sex) %>%
  summarise(pop = sum(population, na.rm = TRUE), .groups = "drop") %>%
  mutate(
    county = case_when(
      county == "Elgeyo-\n Marakwet" ~ "Elgeyo Marakwet",
      TRUE ~ county
    ),
    age_group = case_when(
      age_group %in% c("4-Jan", "Jan-4") ~ "1-4",
      age_group %in% c("9-May", "May-9") ~ "5-9",
      age_group %in% c("14-Oct", "Oct-14") ~ "10-14",
      TRUE ~ age_group
    )
  )

STRATA_KEYS <- c("county", "Year", "gender", "Age years categorical",
                 "M&MCCoD  Reporting Mode")

POP_KEYS <- c(
  "county",
  "Year" = "year_le",
  "Age years categorical" = "age_group",
  "gender" = "sex"
)

# -----------------------------------------------------------------------------
# 9. DATA EXTRACTION - AKI (GB60)
# -----------------------------------------------------------------------------

cat("\n", rep("=", 100), "\n", sep = "")
cat("AKI & CKD BURDEN OF DISEASE ANALYSIS\n")
cat(rep("=", 100), "\n\n", sep = "")

cat("[1] Extracting AKI records (GB60)...\n")

aki_raw <- dfs_df %>%
  filter(grepl(DISEASE_CONFIG$aki$code, Final_Code, ignore.case = TRUE)) %>%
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
      mutate(
        keph_level_name = case_when(
          code == 13939 ~ "Level 6",
          TRUE ~ keph_level_name
        )
      ),
    by = c("Organisation unit code" = "code")
  ) %>%
  mutate(
    `Age years categorical` = fix_age_groups(`Age years categorical`),
    county = fix_county_names(county)
  ) %>%
  filter(Year >= DISEASE_CONFIG$year_start & Year <= DISEASE_CONFIG$year_end)

cat("   Records found:", nrow(aki_raw), "\n")

# -----------------------------------------------------------------------------
# 10. DATA EXTRACTION - CKD (GB61) with Stage Mapping
# -----------------------------------------------------------------------------

cat("\n[2] Extracting CKD records (GB61)...\n")

ckd_stage_mapping <- read_csv("Data for analysis HBTAP/ckd_dw.csv", 
                              show_col_types = FALSE)

ckd_raw <- dfs_df %>%
  filter(grepl(DISEASE_CONFIG$ckd$code, Final_Code, ignore.case = TRUE)) %>%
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
      mutate(
        keph_level_name = case_when(
          code == 13939 ~ "Level 6",
          TRUE ~ keph_level_name
        )
      ),
    by = c("Organisation unit code" = "code")
  ) %>%
  mutate(
    `Age years categorical` = fix_age_groups(`Age years categorical`),
    county = fix_county_names(county)
  ) %>%
  filter(Year >= DISEASE_CONFIG$year_start & Year <= DISEASE_CONFIG$year_end)

cat("   Records found:", nrow(ckd_raw), "\n")

# CKD Stage Mapping
cat("[3] Mapping CKD stages using fuzzy matching...\n")

ckd_with_stage <- ckd_raw %>%
  unite(
    col = "secondary_causes",
    Level6,
    `M&MCCoD Other significant conditions contributing to death (time interval can be included in brackets after the condition`,
    `M&MCCoD_Alive_Other Diagnosis A`,
    `M&MCCoD_Alive_Other Diagnosis B`,
    `M&MCCoD Report chain of events 'due to' (b) in order  (Cause of death)`,
    `M&MCCoD Report chain of events 'due to' (c) in order (if applicable) (Cause of death)`,
    sep = " ; ",
    na.rm = TRUE,
    remove = FALSE
  ) %>%
  mutate(row_id = row_number())

ckd_with_stage <- ckd_with_stage %>%
  stringdist_left_join(
    ckd_stage_mapping,
    by = c("secondary_causes" = "sequela_name"),
    method = "jw",
    max_dist = 0.33,
    distance_col = "dist"
  ) %>%
  group_by(row_id) %>%
  slice_min(order_by = dist, n = 1, with_ties = FALSE) %>%
  ungroup() %>%
  dplyr::select(-row_id, -dist) %>%
  mutate(
    ckd_dw = case_when(
      Level6 == "Chronic kidney disease, stage 5" ~ 0.571,
      Level6 == "Chronic kidney disease, stage 4" ~ 0.104,
      TRUE ~ mean
    ),
    ckd_dw = case_when(
      is.na(ckd_dw) & Level6 %in% c("Chronic kidney disease, stage 1",
                                    "Chronic kidney disease, stage 2",
                                    "Chronic kidney disease, stage 3a",
                                    "Chronic kidney disease, stage 3b",
                                    "Chronic kidney disease, stage unspecified")
      ~ DISEASE_CONFIG$ckd$dw_stages1_3,
      is.na(ckd_dw) & is.na(Level6) & Level5 == "Chronic kidney disease"
      ~ DISEASE_CONFIG$ckd$dw_stages1_3,
      TRUE ~ ckd_dw
    ),
    ckd_stage = case_when(
      grepl("stage 5", Level6, ignore.case = TRUE) ~ "Stage 5",
      grepl("stage 4", Level6, ignore.case = TRUE) ~ "Stage 4",
      grepl("stage 3", Level6, ignore.case = TRUE) ~ "Stage 3",
      grepl("stage 2", Level6, ignore.case = TRUE) ~ "Stage 2",
      grepl("stage 1", Level6, ignore.case = TRUE) ~ "Stage 1",
      TRUE ~ "Unspecified"
    ),
    county = fix_county_names(county)
  )

cat("   CKD stages mapped:", nrow(ckd_with_stage), "records\n")

cat("\n   CKD stage distribution:\n")
ckd_with_stage %>%
  group_by(ckd_stage) %>%
  summarise(Count = n(), .groups = "drop") %>%
  print()

# -----------------------------------------------------------------------------
# 10b. CKD TREATMENT MODALITY (HEMODIALYSIS / PERITONEAL DIALYSIS / TRANSPLANT)
# -----------------------------------------------------------------------------
# Modality is not coded as a discrete field in the DHIS2 M&M tracker, so it is
# recovered by keyword search across the free-text diagnosis/procedure fields
# already consolidated in `secondary_causes`, plus the surgery/procedure fields
# (which is where most dialysis/transplant procedures are actually recorded).

cat("\n[3b] Classifying CKD treatment modality (dialysis/transplant)...\n")

MODALITY_PATTERNS <- list(
  hemodialysis         = "haemodial|hemodial|hemidialysis|extracorporeal dialysis",
  peritoneal_dialysis  = "peritoneal dialysis|\\bcapd\\b|\\bapd\\b",
  transplant           = "kidney transplant|renal transplant|transplanted kidney|pre[- ]?(renal )?transplant workup|pretransplant workup",
  dialysis_unspecified = "\\bdialysis\\b|dependence on renal dialysis|care involving dialysis"
)

ckd_with_stage <- ckd_with_stage %>%
  mutate(
    modality_text = paste(
      secondary_causes,
      `M&MCCoD_Alive_Other Diagnosis C`,
      `M&MCCoD_Alive_Surgery Procedure Done A`,
      `M&MCCoD_Alive_Surgery Procedure Done B`,
      sep = " ; "
    ),
    modality_hemodialysis = grepl(MODALITY_PATTERNS$hemodialysis, modality_text, ignore.case = TRUE),
    modality_peritoneal_dialysis = grepl(MODALITY_PATTERNS$peritoneal_dialysis, modality_text, ignore.case = TRUE),
    modality_transplant = grepl(MODALITY_PATTERNS$transplant, modality_text, ignore.case = TRUE),
    modality_dialysis_unspecified = grepl(MODALITY_PATTERNS$dialysis_unspecified, modality_text, ignore.case = TRUE) &
      !modality_hemodialysis & !modality_peritoneal_dialysis,
    # Mutually-exclusive category (priority order below) so it can be run through
    # apply_ckd_methods() exactly like ckd_stage further below.
    ckd_modality = case_when(
      modality_transplant ~ "Transplant",
      modality_hemodialysis ~ "Hemodialysis",
      modality_peritoneal_dialysis ~ "Peritoneal Dialysis",
      modality_dialysis_unspecified ~ "Dialysis (Unspecified)",
      TRUE ~ "Not Documented"
    )
  ) %>%
  dplyr::select(-modality_text)

cat("\n   CKD modality distribution (raw, unadjusted):\n")
ckd_with_stage %>%
  count(ckd_modality, name = "Count") %>%
  print()

# -----------------------------------------------------------------------------
# 11. CASE ESTIMATION METHODS - AKI
# -----------------------------------------------------------------------------

cat("\n[4] Computing AKI case estimates using all methods...\n")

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

# Method 1 - Facility weighting
aki_m1 <- aki_raw %>%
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
  left_join(pop_lookup, by = POP_KEYS)

# Method 2 - Catchment population
aki_m2 <- aki_raw %>%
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
  left_join(pop_lookup, by = POP_KEYS)

# Method 3 - Bed capacity
aki_m3 <- aki_raw %>%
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
  left_join(pop_lookup, by = POP_KEYS)

# Method 1b - Level 4-6 reporting rate
aki_m1b <- aki_raw %>%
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
  left_join(pop_lookup, by = POP_KEYS) %>%
  rename(level4_level6_method = estimated_cases_total)

# Method 5 - MOH 718 reporting rate
aki_m5 <- aki_raw %>%
  aggregate_cases() %>%
  left_join(
    moh_718_rate,
    by = c("Year" = "year", "county")
  ) %>%
  mutate(cases_weighted = round(safe_div(cases, rate1 / 100), 0)) %>%
  group_by(county, gender, `Age years categorical`, Year, `M&MCCoD  Reporting Mode`) %>%
  summarise(
    cases_total = sum(cases, na.rm = TRUE),
    estimated_cases_total = sum(cases_weighted, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  left_join(pop_lookup, by = POP_KEYS) %>%
  rename(MOH_718_reporting_rate = estimated_cases_total)

# Combine AKI methods
aki_combined <- aki_m1 %>%
  left_join(
    aki_m2 %>% dplyr::select(-cases_total, -pop) %>% rename(mtd2 = estimated_cases_total),
    by = STRATA_KEYS
  ) %>%
  left_join(
    aki_m3 %>% dplyr::select(-cases_total, -pop) %>% rename(mtd3 = estimated_cases_total),
    by = STRATA_KEYS
  ) %>%
  left_join(
    aki_m1b %>% dplyr::select(-cases_total, -pop),
    by = STRATA_KEYS
  ) %>%
  left_join(
    aki_m5 %>% dplyr::select(-cases_total, -pop),
    by = STRATA_KEYS
  )

# -----------------------------------------------------------------------------
# 12. CASE ESTIMATION METHODS - CKD
# -----------------------------------------------------------------------------

cat("\n[5] Computing CKD case estimates by stage...\n")

apply_ckd_methods <- function(ckd_data, stage_col) {
  
  ckd_agg <- ckd_data %>%
    group_by(county, Year, gender, keph_level_name,
             `Age years categorical`, `M&MCCoD  Reporting Mode`,
             .data[[stage_col]]) %>%
    summarise(cases = sum(number), .groups = "drop") %>%
    mutate(
      `M&MCCoD  Reporting Mode` = case_when(
        `M&MCCoD  Reporting Mode` %in% c("Mortality", "Bid", "Unknown") ~ "Mortality",
        TRUE ~ `M&MCCoD  Reporting Mode`
      )
    )
  
  m1 <- ckd_agg %>%
    left_join(
      weightings %>% dplyr::select(county, `Keph level`, weights_by_facility),
      by = c("county", "keph_level_name" = "Keph level")
    ) %>%
    mutate(cases_weighted = round(safe_div(cases, weights_by_facility), 0)) %>%
    group_by(county, gender, `Age years categorical`, Year, 
             `M&MCCoD  Reporting Mode`, .data[[stage_col]]) %>%
    summarise(
      cases_total = sum(cases, na.rm = TRUE),
      estimated_cases_total = sum(cases_weighted, na.rm = TRUE),
      .groups = "drop"
    ) %>%
    left_join(pop_lookup, by = POP_KEYS)
  
  m2 <- ckd_agg %>%
    left_join(
      weightings %>%
        dplyr::select(county, `Keph level`, weight_by_catchment_pop) %>%
        filter(!is.na(weight_by_catchment_pop)),
      by = c("county", "keph_level_name" = "Keph level")
    ) %>%
    mutate(cases_weighted = round(safe_div(cases, weight_by_catchment_pop), 0)) %>%
    group_by(county, gender, `Age years categorical`, Year, 
             `M&MCCoD  Reporting Mode`, .data[[stage_col]]) %>%
    summarise(
      cases_total = sum(cases, na.rm = TRUE),
      estimated_cases_total = sum(cases_weighted, na.rm = TRUE),
      .groups = "drop"
    ) %>%
    left_join(pop_lookup, by = POP_KEYS)
  
  m3 <- ckd_agg %>%
    left_join(
      weightings %>%
        dplyr::select(county, weght_by_bedcapacity) %>%
        filter(!is.na(weght_by_bedcapacity)),
      by = "county"
    ) %>%
    mutate(cases_weighted = round(safe_div(cases, weght_by_bedcapacity), 0)) %>%
    group_by(county, gender, `Age years categorical`, Year, 
             `M&MCCoD  Reporting Mode`, .data[[stage_col]]) %>%
    summarise(
      cases_total = sum(cases, na.rm = TRUE),
      estimated_cases_total = sum(cases_weighted, na.rm = TRUE),
      .groups = "drop"
    ) %>%
    left_join(pop_lookup, by = POP_KEYS)
  
  m1b <- ckd_agg %>%
    left_join(
      weightings %>%
        dplyr::select(county, `weights by_level_4_6`) %>%
        filter(!is.na(`weights by_level_4_6`)),
      by = "county"
    ) %>%
    mutate(cases_weighted = round(safe_div(cases, `weights by_level_4_6`), 0)) %>%
    group_by(county, gender, `Age years categorical`, Year, 
             `M&MCCoD  Reporting Mode`, .data[[stage_col]]) %>%
    summarise(
      cases_total = sum(cases, na.rm = TRUE),
      estimated_cases_total = sum(cases_weighted, na.rm = TRUE),
      .groups = "drop"
    ) %>%
    left_join(pop_lookup, by = POP_KEYS) %>%
    rename(level4_level6_method = estimated_cases_total)
  
  m5 <- ckd_agg %>%
    left_join(
      moh_718_rate,
      by = c("Year" = "year", "county")
    ) %>%
    mutate(cases_weighted = round(safe_div(cases, rate1 / 100), 0)) %>%
    group_by(county, gender, `Age years categorical`, Year, 
             `M&MCCoD  Reporting Mode`, .data[[stage_col]]) %>%
    summarise(
      cases_total = sum(cases, na.rm = TRUE),
      estimated_cases_total = sum(cases_weighted, na.rm = TRUE),
      .groups = "drop"
    ) %>%
    left_join(pop_lookup, by = POP_KEYS) %>%
    rename(MOH_718_reporting_rate = estimated_cases_total)
  
  combined <- m1 %>%
    left_join(
      m2 %>% dplyr::select(-cases_total, -pop) %>% rename(mtd2 = estimated_cases_total),
      by = c(STRATA_KEYS, stage_col)
    ) %>%
    left_join(
      m3 %>% dplyr::select(-cases_total, -pop) %>% rename(mtd3 = estimated_cases_total),
      by = c(STRATA_KEYS, stage_col)
    ) %>%
    left_join(
      m1b %>% dplyr::select(-cases_total, -pop),
      by = c(STRATA_KEYS, stage_col)
    ) %>%
    left_join(
      m5 %>% dplyr::select(-cases_total, -pop),
      by = c(STRATA_KEYS, stage_col)
    )
  
  return(combined)
}

ckd_combined <- apply_ckd_methods(ckd_with_stage, "ckd_stage")

# -----------------------------------------------------------------------------
# 12b. CKD MODALITY PROPORTIONS BY METHOD (M0-M5)
# -----------------------------------------------------------------------------
# Same under-reporting adjustment methods used for ckd_stage (facility, catchment,
# bed capacity, level 4-6 reporting rate, MOH 718 reporting rate) applied to the
# modality category, so the hemodialysis/peritoneal dialysis/transplant proportions
# are on the same adjusted basis as the rest of the burden estimates - not raw counts.

cat("\n[5b] Computing CKD modality case estimates by method...\n")

ckd_modality_combined <- apply_ckd_methods(ckd_with_stage, "ckd_modality")

METHOD_LABELS <- c(
  cases_total = "Unadjusted",
  estimated_cases_total = "M1_Facility",
  mtd2 = "M2_Catchment",
  mtd3 = "M3_BedCapacity",
  level4_level6_method = "M1b_Level4-6",
  MOH_718_reporting_rate = "M5_MOH718"
)

ckd_modality_cases_by_method <- ckd_modality_combined %>%
  group_by(ckd_modality) %>%
  summarise(
    Unadjusted = sum(cases_total, na.rm = TRUE),
    M1_Facility = sum(estimated_cases_total, na.rm = TRUE),
    M2_Catchment = sum(mtd2, na.rm = TRUE),
    M3_BedCapacity = sum(mtd3, na.rm = TRUE),
    `M1b_Level4-6` = sum(level4_level6_method, na.rm = TRUE),
    M5_MOH718 = sum(MOH_718_reporting_rate, na.rm = TRUE),
    .groups = "drop"
  )

ckd_modality_pct_by_method <- ckd_modality_cases_by_method %>%
  # NOTE: safe_div() is not used here - its ifelse() only vectorizes over its
  # first argument, so a scalar denominator like sum(.x) would silently recycle
  # a single ratio across every row. sum(.x) is guaranteed > 0 whenever any CKD
  # cases exist, so plain division is safe.
  mutate(across(-ckd_modality, ~ round(.x / sum(.x) * 100, 3)))

cat("\n   CKD modality cases by method:\n")
print(ckd_modality_cases_by_method)
cat("\n   CKD modality proportion of all CKD cases, by method (%):\n")
print(ckd_modality_pct_by_method)

# CKD modality proportions restricted to the Hemodialysis / Peritoneal Dialysis
# / Transplant subset only - i.e. denominator excludes "Not Documented" and
# "Dialysis (Unspecified)", so the percentages reflect the split among cases
# with a known treatment modality rather than all CKD cases.
ckd_modality_3cat_cases_by_method <- ckd_modality_cases_by_method %>%
  filter(ckd_modality %in% c("Hemodialysis", "Peritoneal Dialysis", "Transplant"))

ckd_modality_3cat_pct_by_method <- ckd_modality_3cat_cases_by_method %>%
  mutate(across(-ckd_modality, ~ round(.x / sum(.x) * 100, 3)))

cat("\n   CKD modality cases, restricted to Hemodialysis/Peritoneal Dialysis/Transplant subset:\n")
print(ckd_modality_3cat_cases_by_method)
cat("\n   CKD modality proportion (%) WITHIN the Hemodialysis/Peritoneal Dialysis/Transplant subset, by method:\n")
print(ckd_modality_3cat_pct_by_method)

# -----------------------------------------------------------------------------
# 12c. AGE BAND (ADULTS vs CHILDREN) PROPORTIONS BY METHOD - AKI & CKD
# -----------------------------------------------------------------------------
# Requested cutoff: Children <=13y, Adults >13y. Age here is only available in
# 5-year bands, and "10-14" is the finest band spanning that cutoff - it cannot
# be split into 10-13 vs 14. The nearest achievable boundary is therefore
# Children = 0-14y (0-1, 1-4, 5-9, 10-14), Adults = 15y+, which differs from
# the requested split by at most 1 year at the edge (the 14-year-olds).
# Derived from aki_combined / ckd_combined / ckd_modality_combined, which
# already carry `Age years categorical` and the per-method estimates - no
# need to re-run the weighting methods.

cat("\n[5c] Computing AKI/CKD case estimates by age band (adults vs children)...\n")

CHILD_AGE_GROUPS <- c("0 - 1", "1-4", "5-9", "10-14")

age_band_of <- function(age_col) {
  case_when(
    age_col %in% CHILD_AGE_GROUPS ~ "Children (0-14y)",
    !is.na(age_col) ~ "Adults (15y+)",
    TRUE ~ NA_character_
  )
}

METHOD_COLS <- c("Unadjusted", "M1_Facility", "M2_Catchment", "M3_BedCapacity",
                  "M1b_Level4-6", "M5_MOH718")

sum_cases_by_method <- function(df, ...) {
  df %>%
    group_by(...) %>%
    summarise(
      Unadjusted = sum(cases_total, na.rm = TRUE),
      M1_Facility = sum(estimated_cases_total, na.rm = TRUE),
      M2_Catchment = sum(mtd2, na.rm = TRUE),
      M3_BedCapacity = sum(mtd3, na.rm = TRUE),
      `M1b_Level4-6` = sum(level4_level6_method, na.rm = TRUE),
      M5_MOH718 = sum(MOH_718_reporting_rate, na.rm = TRUE),
      .groups = "drop"
    )
}

aki_combined <- aki_combined %>% mutate(age_band = age_band_of(`Age years categorical`))
ckd_combined <- ckd_combined %>% mutate(age_band = age_band_of(`Age years categorical`))
ckd_modality_combined <- ckd_modality_combined %>% mutate(age_band = age_band_of(`Age years categorical`))

# AKI: cases and % of all AKI cases, by age band, by method
aki_age_band_cases_by_method <- sum_cases_by_method(aki_combined %>% filter(!is.na(age_band)), age_band)
aki_age_band_pct_by_method <- aki_age_band_cases_by_method %>%
  mutate(across(all_of(METHOD_COLS), ~ round(.x / sum(.x) * 100, 3)))

# CKD: cases and % of all CKD cases, by age band, by method
ckd_age_band_cases_by_method <- sum_cases_by_method(ckd_combined %>% filter(!is.na(age_band)), age_band)
ckd_age_band_pct_by_method <- ckd_age_band_cases_by_method %>%
  mutate(across(all_of(METHOD_COLS), ~ round(.x / sum(.x) * 100, 3)))

# CKD treatment modality x age band: cases, % of ALL CKD cases, and % within
# each age band (i.e. "of children with CKD, what share are on hemodialysis?")
ckd_modality_by_age_band_cases_by_method <- sum_cases_by_method(
  ckd_modality_combined %>% filter(!is.na(age_band)), age_band, ckd_modality
)
ckd_modality_by_age_band_pct_of_all_ckd <- ckd_modality_by_age_band_cases_by_method %>%
  mutate(across(all_of(METHOD_COLS), ~ round(.x / sum(.x) * 100, 3)))
ckd_modality_by_age_band_pct_within_age <- ckd_modality_by_age_band_cases_by_method %>%
  group_by(age_band) %>%
  mutate(across(all_of(METHOD_COLS), ~ round(.x / sum(.x) * 100, 3))) %>%
  ungroup()

cat("\n   AKI cases by age band, by method:\n"); print(aki_age_band_cases_by_method)
cat("\n   AKI proportion (%) of all AKI cases, by age band, by method:\n"); print(aki_age_band_pct_by_method)
cat("\n   CKD cases by age band, by method:\n"); print(ckd_age_band_cases_by_method)
cat("\n   CKD proportion (%) of all CKD cases, by age band, by method:\n"); print(ckd_age_band_pct_by_method)
cat("\n   CKD modality x age band, proportion (%) of all CKD cases, by method:\n"); print(ckd_modality_by_age_band_pct_of_all_ckd)
cat("\n   CKD modality distribution WITHIN each age band (%), by method:\n"); print(ckd_modality_by_age_band_pct_within_age)

# -----------------------------------------------------------------------------
# 12d. CKD MODALITY PROPORTIONS (HEMODIALYSIS / TRANSPLANT / PERITONEAL DIALYSIS)
#      BY CHILD/ADULT AGE BAND, LINKED TO THE INTERVENTION REFERENCE TABLE
# -----------------------------------------------------------------------------
# Same age-band cutoff as 12c (nearest achievable to Children <=13y / Adults
# >13y given 5-year age bands: Children = 0-14y, Adults = 15y+). Restricted to
# the three modalities with a defined intervention mapping (excludes "Dialysis
# (Unspecified)" and "Not Documented"); proportions are of THIS 3-modality
# total per age band, not of all CKD cases. Joined to intervention_groups
# (section 3b) to attach the relevant Intervention No / Title per modality.

cat("\n[5d] CKD modality proportions (Hemodialysis/Peritoneal Dialysis/Transplant) by age band...\n")

MODALITY_TO_GROUP <- c(
  "Hemodialysis"        = "ckd_haemodialysis",
  "Peritoneal Dialysis" = "ckd_peritoneal_dialysis",
  "Transplant"          = "kidney_transplant"
)

ckd_modality_3cat_by_age_band <- ckd_modality_by_age_band_cases_by_method %>%
  filter(ckd_modality %in% names(MODALITY_TO_GROUP)) %>%
  mutate(group = unname(MODALITY_TO_GROUP[ckd_modality])) %>%
  group_by(age_band) %>%
  mutate(across(all_of(METHOD_COLS), ~ round(.x / sum(.x) * 100, 3), .names = "pct_{.col}")) %>%
  ungroup() %>%
  left_join(
    intervention_groups %>% distinct(group, `Intervention No`, Title),
    by = "group", relationship = "many-to-many"
  ) %>%
  dplyr::select(age_band, ckd_modality, group, `Intervention No`, Title,
                all_of(METHOD_COLS), starts_with("pct_")) %>%
  arrange(age_band, ckd_modality, `Intervention No`)

cat("\n   CKD modality (Hemodialysis/Peritoneal Dialysis/Transplant) proportions by age band,\n")
cat("   linked to intervention IDs:\n")
print(ckd_modality_3cat_by_age_band)

# -----------------------------------------------------------------------------
# 13. MORBIDITY ANALYSIS - AKI
# -----------------------------------------------------------------------------

cat("\n[6] Computing AKI morbidity (YLD)...\n")

aki_morb <- aki_combined %>%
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
    prev_unadjusted = round(safe_div(cases_unadjusted, population_total) * 1e5, 3),
    prev_method1 = round(safe_div(method1_cases, population_total) * 1e5, 3),
    prev_method2 = round(safe_div(method2_cases, population_total) * 1e5, 3),
    prev_method3 = round(safe_div(method3_cases, population_total) * 1e5, 3),
    prev_method1b = round(safe_div(method1b_cases, population_total) * 1e5, 3),
    prev_method5 = round(safe_div(method5_cases, population_total) * 1e5, 3),
    
    yld_unadjusted = cases_unadjusted * DISEASE_CONFIG$aki$dw,
    yld_method1 = method1_cases * DISEASE_CONFIG$aki$dw,
    yld_method2 = method2_cases * DISEASE_CONFIG$aki$dw,
    yld_method3 = method3_cases * DISEASE_CONFIG$aki$dw,
    yld_method1b = method1b_cases * DISEASE_CONFIG$aki$dw,
    yld_method5 = method5_cases * DISEASE_CONFIG$aki$dw,
    
    yld_unadjusted_rate = prev_unadjusted * DISEASE_CONFIG$aki$dw,
    yld_method1_rate = prev_method1 * DISEASE_CONFIG$aki$dw,
    yld_method2_rate = prev_method2 * DISEASE_CONFIG$aki$dw,
    yld_method3_rate = prev_method3 * DISEASE_CONFIG$aki$dw,
    yld_method1b_rate = prev_method1b * DISEASE_CONFIG$aki$dw,
    yld_method5_rate = prev_method5 * DISEASE_CONFIG$aki$dw
  )|>
  dplyr::select(everything()) |>
  mutate(`Intervention No` = AKI_INTERVENTION_ID) |>
  dplyr::select(`Intervention No`, everything())

# -----------------------------------------------------------------------------
# 14. MORTALITY ANALYSIS - AKI
# -----------------------------------------------------------------------------

cat("\n[7] Computing AKI mortality (YLL)...\n")

aki_mort <- aki_combined %>%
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
        age_group %in% c("4-Jan", "Jan-4") ~ "1-4",
        age_group %in% c("9-May", "May-9") ~ "5-9",
        age_group %in% c("14-Oct", "Oct-14") ~ "10-14",
        TRUE ~ age_group
      )) %>%
      distinct(age_group, county, sex, year_le, .keep_all = TRUE),
    by = c("county", "gender" = "sex", 
           "Age years categorical" = "age_group", 
           "Year" = "year_le")
  ) %>%
  mutate(
    yll_unadjusted = deaths_unadjusted * life_expectancy,
    yll_method1 = deaths_method1 * life_expectancy,
    yll_method2 = deaths_method2 * life_expectancy,
    yll_method3 = deaths_method3 * life_expectancy,
    yll_method1b = deaths_method1b * life_expectancy,
    yll_method5 = deaths_method5 * life_expectancy,
    
    yll_rate_unadjusted = safe_div(deaths_unadjusted, population) * 1e5 * life_expectancy,
    yll_rate_method1 = safe_div(deaths_method1, population) * 1e5 * life_expectancy,
    yll_rate_method2 = safe_div(deaths_method2, population) * 1e5 * life_expectancy,
    yll_rate_method3 = safe_div(deaths_method3, population) * 1e5 * life_expectancy,
    yll_rate_method1b = safe_div(deaths_method1b, population) * 1e5 * life_expectancy,
    yll_rate_method5 = safe_div(deaths_method5, population) * 1e5 * life_expectancy
  ) %>%
  rename(population_total = population)|>
  dplyr::select( everything()) |>
  mutate(`Intervention No` = AKI_INTERVENTION_ID) |>
  dplyr::select(`Intervention No`,  everything())

# -----------------------------------------------------------------------------
# 15. MORBIDITY ANALYSIS - CKD
# -----------------------------------------------------------------------------

cat("\n[8] Computing CKD morbidity by stage...\n")

ckd_morb <- ckd_combined %>%
  filter(`M&MCCoD  Reporting Mode` == "Morbidity") %>%
  group_by(county, Year, gender, `Age years categorical`, ckd_stage) %>%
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
  left_join(
    ckd_with_stage %>%
      dplyr::select(ckd_stage, ckd_dw) %>%
      distinct() |>
      group_by(ckd_stage) %>%
      summarise(ckd_dw = mean(ckd_dw, na.rm = TRUE)) |>
      ungroup(),
    by = "ckd_stage"
  ) %>%
  mutate(
    prev_unadjusted = round(safe_div(cases_unadjusted, population_total) * 1e5, 3),
    prev_method1 = round(safe_div(method1_cases, population_total) * 1e5, 3),
    prev_method2 = round(safe_div(method2_cases, population_total) * 1e5, 3),
    prev_method3 = round(safe_div(method3_cases, population_total) * 1e5, 3),
    prev_method1b = round(safe_div(method1b_cases, population_total) * 1e5, 3),
    prev_method5 = round(safe_div(method5_cases, population_total) * 1e5, 3),
    
    yld_unadjusted = cases_unadjusted * ckd_dw,
    yld_method1 = method1_cases * ckd_dw,
    yld_method2 = method2_cases * ckd_dw,
    yld_method3 = method3_cases * ckd_dw,
    yld_method1b = method1b_cases * ckd_dw,
    yld_method5 = method5_cases * ckd_dw,
    
    yld_unadjusted_rate = prev_unadjusted * ckd_dw,
    yld_method1_rate = prev_method1 * ckd_dw,
    yld_method2_rate = prev_method2 * ckd_dw,
    yld_method3_rate = prev_method3 * ckd_dw,
    yld_method1b_rate = prev_method1b * ckd_dw,
    yld_method5_rate = prev_method5 * ckd_dw
  )|>
  crossing(`Intervention No` = CKD_INTERVENTION_IDS) |>   # This creates the cross product
  arrange(`Intervention No`,) |> 
  dplyr::select(`Intervention No`, everything())

# -----------------------------------------------------------------------------
# 16. MORTALITY ANALYSIS - CKD
# -----------------------------------------------------------------------------

cat("\n[9] Computing CKD mortality by stage...\n")

ckd_mort <- ckd_combined %>%
  filter(`M&MCCoD  Reporting Mode` == "Mortality") %>%
  group_by(county, Year, gender, `Age years categorical`, ckd_stage) %>%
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
        age_group %in% c("4-Jan", "Jan-4") ~ "1-4",
        age_group %in% c("9-May", "May-9") ~ "5-9",
        age_group %in% c("14-Oct", "Oct-14") ~ "10-14",
        TRUE ~ age_group
      )) %>%
      distinct(age_group, county, sex, year_le, .keep_all = TRUE),
    by = c("county", "gender" = "sex", 
           "Age years categorical" = "age_group", 
           "Year" = "year_le")
  ) %>%
  mutate(
    yll_unadjusted = deaths_unadjusted * life_expectancy,
    yll_method1 = deaths_method1 * life_expectancy,
    yll_method2 = deaths_method2 * life_expectancy,
    yll_method3 = deaths_method3 * life_expectancy,
    yll_method1b = deaths_method1b * life_expectancy,
    yll_method5 = deaths_method5 * life_expectancy,
    
    yll_rate_unadjusted = safe_div(deaths_unadjusted, population) * 1e5 * life_expectancy,
    yll_rate_method1 = safe_div(deaths_method1, population) * 1e5 * life_expectancy,
    yll_rate_method2 = safe_div(deaths_method2, population) * 1e5 * life_expectancy,
    yll_rate_method3 = safe_div(deaths_method3, population) * 1e5 * life_expectancy,
    yll_rate_method1b = safe_div(deaths_method1b, population) * 1e5 * life_expectancy,
    yll_rate_method5 = safe_div(deaths_method5, population) * 1e5 * life_expectancy
  ) %>%
  rename(population_total = population)|>
  crossing(`Intervention No` = CKD_INTERVENTION_IDS) |>   # This creates the cross product
  arrange(`Intervention No`) |> 
  dplyr::select(`Intervention No`, everything())

# -----------------------------------------------------------------------------
# 17. COMPLETE AKI DATAFRAME
# -----------------------------------------------------------------------------

cat("\n[10] Building complete AKI dataframe...\n")

aki_df <- aki_morb %>%
  full_join(
    aki_mort,
    by = c("county", "Year", "gender", "Age years categorical")
  ) %>%
  mutate(
    across(where(is.numeric), ~ replace_na(.x, 0)),
    
    dalys_unadjusted = yll_unadjusted + yld_unadjusted,
    dalys_method1 = yll_method1 + yld_method1,
    dalys_method2 = yll_method2 + yld_method2,
    dalys_method3 = yll_method3 + yld_method3,
    dalys_method1b = yll_method1b + yld_method1b,
    dalys_method5 = yll_method5 + yld_method5,
    
    daly_rate_unadjusted = yll_rate_unadjusted + yld_unadjusted_rate,
    daly_rate_method1 = yll_rate_method1 + yld_method1_rate,
    daly_rate_method2 = yll_rate_method2 + yld_method2_rate,
    daly_rate_method3 = yll_rate_method3 + yld_method3_rate,
    daly_rate_method1b = yll_rate_method1b + yld_method1b_rate,
    daly_rate_method5 = yll_rate_method5 + yld_method5_rate
  ) %>%
  filter(!is.na(county))|>
  dplyr::select(everything()) |>
  mutate(`Intervention No` = AKI_INTERVENTION_ID) |>
  dplyr::select(`Intervention No`,everything())
  

cat("   AKI rows:", nrow(aki_df), "\n")

# -----------------------------------------------------------------------------
# 18. COMPLETE CKD DATAFRAME
# -----------------------------------------------------------------------------

cat("\n[11] Building complete CKD dataframe by stage...\n")

ckd_df <- ckd_morb %>%
  full_join(
    ckd_mort,
    by = c("county", "Year", "gender", "Age years categorical", "ckd_stage")
  ) %>%
  mutate(
    across(where(is.numeric), ~ replace_na(.x, 0)),
    
    dalys_unadjusted = yll_unadjusted + yld_unadjusted,
    dalys_method1 = yll_method1 + yld_method1,
    dalys_method2 = yll_method2 + yld_method2,
    dalys_method3 = yll_method3 + yld_method3,
    dalys_method1b = yll_method1b + yld_method1b,
    dalys_method5 = yll_method5 + yld_method5,
    
    daly_rate_unadjusted = yll_rate_unadjusted + yld_unadjusted_rate,
    daly_rate_method1 = yll_rate_method1 + yld_method1_rate,
    daly_rate_method2 = yll_rate_method2 + yld_method2_rate,
    daly_rate_method3 = yll_rate_method3 + yld_method3_rate,
    daly_rate_method1b = yll_rate_method1b + yld_method1b_rate,
    daly_rate_method5 = yll_rate_method5 + yld_method5_rate
  ) %>%
  filter(!is.na(county))

cat("   CKD rows:", nrow(ckd_df), "\n")

# -----------------------------------------------------------------------------
# 19. NATIONAL SUMMARIES
# -----------------------------------------------------------------------------

cat("\n[12] Generating national summaries...\n")

aki_national <- aki_df %>%
  filter(!is.na(gender), !is.na(`Age years categorical`)) %>%
  group_by(Year, gender, `Age years categorical`) %>%
  summarise(
    population_total = sum(population_total.y, na.rm = TRUE),
    cases_unadjusted = sum(cases_unadjusted, na.rm = TRUE),
    deaths_unadjusted = sum(deaths_unadjusted, na.rm = TRUE),
    dalys_unadjusted = round(sum(dalys_unadjusted, na.rm = TRUE), 2),
    dalys_method1 = round(sum(dalys_method1, na.rm = TRUE), 2),
    dalys_method2 = round(sum(dalys_method2, na.rm = TRUE), 2),
    dalys_method3 = round(sum(dalys_method3, na.rm = TRUE), 2),
    dalys_method1b = round(sum(dalys_method1b, na.rm = TRUE), 2),
    dalys_method5 = round(sum(dalys_method5, na.rm = TRUE), 2),
    daly_rate_unadjusted = round(sum(daly_rate_unadjusted, na.rm = TRUE), 2),
    .groups = "drop"
  )|>
  dplyr::select(everything()) |>
  mutate(`Intervention No` = AKI_INTERVENTION_ID) |>
  dplyr::select(`Intervention No`,everything())

ckd_national <- ckd_df %>%
  filter(!is.na(gender), !is.na(`Age years categorical`)) %>%
  group_by(Year, gender, `Age years categorical`, ckd_stage) %>%
  summarise(
    population_total = sum(population_total.y, na.rm = TRUE),
    cases_unadjusted = sum(cases_unadjusted, na.rm = TRUE),
    deaths_unadjusted = sum(deaths_unadjusted, na.rm = TRUE),
    dalys_unadjusted = round(sum(dalys_unadjusted, na.rm = TRUE), 2),
    dalys_method1 = round(sum(dalys_method1, na.rm = TRUE), 2),
    dalys_method2 = round(sum(dalys_method2, na.rm = TRUE), 2),
    dalys_method3 = round(sum(dalys_method3, na.rm = TRUE), 2),
    dalys_method1b = round(sum(dalys_method1b, na.rm = TRUE), 2),
    dalys_method5 = round(sum(dalys_method5, na.rm = TRUE), 2),
    daly_rate_unadjusted = round(sum(daly_rate_unadjusted, na.rm = TRUE), 2),
    .groups = "drop"
  )

aki_annual <- aki_national %>%
  group_by(Year) %>%
  summarise(
    population = sum(population_total),
    cases = sum(cases_unadjusted),
    deaths = sum(deaths_unadjusted),
    dalys_unadjusted = round(sum(dalys_unadjusted), 2),
    dalys_method1 = round(sum(dalys_method1), 2),
    dalys_method2 = round(sum(dalys_method2), 2),
    dalys_method3 = round(sum(dalys_method3), 2),
    dalys_method1b = round(sum(dalys_method1b), 2),
    dalys_method5 = round(sum(dalys_method5), 2),
    .groups = "drop"
  )|>
  mutate(`Intervention No` = AKI_INTERVENTION_ID) |>
  dplyr::select(`Intervention No`, everything())
  

ckd_annual <- ckd_national %>%
  group_by(Year) %>%
  summarise(
    population = sum(population_total),
    cases = sum(cases_unadjusted),
    deaths = sum(deaths_unadjusted),
    dalys_unadjusted = round(sum(dalys_unadjusted), 2),
    dalys_method1 = round(sum(dalys_method1), 2),
    dalys_method2 = round(sum(dalys_method2), 2),
    dalys_method3 = round(sum(dalys_method3), 2),
    dalys_method1b = round(sum(dalys_method1b), 2),
    dalys_method5 = round(sum(dalys_method5), 2),
    .groups = "drop"
  )

ckd_annual_by_stage <- ckd_national %>%
  group_by(Year, ckd_stage) %>%
  summarise(
    cases = sum(cases_unadjusted),
    deaths = sum(deaths_unadjusted),
    dalys = round(sum(dalys_unadjusted), 2),
    .groups = "drop"
  ) %>%
  pivot_wider(
    names_from = ckd_stage,
    values_from = c(cases, deaths, dalys),
    values_fill = 0
  )

# -----------------------------------------------------------------------------
# 20. SUMMARY STATISTICS - AKI (with Intervention No)
# -----------------------------------------------------------------------------

cat("\n[13] Computing AKI summary statistics with 95% CI...\n")

aki_pop_total <- aki_df %>%
  pull(population_total.y) %>%
  sum(na.rm = TRUE)

# Compute method summaries for AKI
aki_unadj <- compute_method_summary(
  df = aki_df,
  case_col = "cases_unadjusted",
  death_col = "deaths_unadjusted",
  yld_col = "yld_unadjusted",
  yll_col = "yll_unadjusted",
  daly_col = "dalys_unadjusted",
  method_name = "Unadjusted",
  pop_total = aki_pop_total,
  rr_value = DISEASE_CONFIG$aki$rr,
  morb_df = aki_morb,
  mort_df = aki_mort
)

aki_m1_summary <- compute_method_summary(
  df = aki_df,
  case_col = "method1_cases",
  death_col = "deaths_method1",
  yld_col = "yld_method1",
  yll_col = "yll_method1",
  daly_col = "dalys_method1",
  method_name = "Method 1 (Facility weighting)",
  pop_total = aki_pop_total,
  rr_value = DISEASE_CONFIG$aki$rr,
  morb_df = aki_morb |> rename(method1_cases = method1_cases),
  mort_df = aki_mort |> rename(method1_deaths = deaths_method1)
)

aki_m1b_summary <- compute_method_summary(
  df = aki_df,
  case_col = "method1b_cases",
  death_col = "deaths_method1b",
  yld_col = "yld_method1b",
  yll_col = "yll_method1b",
  daly_col = "dalys_method1b",
  method_name = "Method 1b (Level 4-6 reporting rate)",
  pop_total = aki_pop_total,
  rr_value = DISEASE_CONFIG$aki$rr,
  morb_df = aki_morb |> rename(method1b_cases = method1b_cases),
  mort_df = aki_mort |> rename(method1b_deaths = deaths_method1b)
)

aki_m2_summary <- compute_method_summary(
  df = aki_df,
  case_col = "method2_cases",
  death_col = "deaths_method2",
  yld_col = "yld_method2",
  yll_col = "yll_method2",
  daly_col = "dalys_method2",
  method_name = "Method 2 (Catchment population)",
  pop_total = aki_pop_total,
  rr_value = DISEASE_CONFIG$aki$rr,
  morb_df = aki_morb |> rename(method2_cases = method2_cases),
  mort_df = aki_mort |> rename(method2_deaths = deaths_method2)
)

aki_m3_summary <- compute_method_summary(
  df = aki_df,
  case_col = "method3_cases",
  death_col = "deaths_method3",
  yld_col = "yld_method3",
  yll_col = "yll_method3",
  daly_col = "dalys_method3",
  method_name = "Method 3 (Bed capacity)",
  pop_total = aki_pop_total,
  rr_value = DISEASE_CONFIG$aki$rr,
  morb_df = aki_morb |> rename(method3_cases = method3_cases),
  mort_df = aki_mort |> rename(method3_deaths = deaths_method3)
)

aki_m5_summary <- compute_method_summary(
  df = aki_df,
  case_col = "method5_cases",
  death_col = "deaths_method5",
  yld_col = "yld_method5",
  yll_col = "yll_method5",
  daly_col = "dalys_method5",
  method_name = "Method 5 (MOH 718 inpatient reporting rate)",
  pop_total = aki_pop_total,
  rr_value = DISEASE_CONFIG$aki$rr,
  morb_df = aki_morb |> rename(method5_cases = method5_cases),
  mort_df = aki_mort |> rename(method5_deaths = deaths_method5)
)

# Combine AKI summaries with Intervention No (single ID for all rows)
aki_summary_rows <- bind_rows(
  extract_summary_row(aki_unadj) |> mutate(Method = "Unadjusted"),
  extract_summary_row(aki_m1_summary) |> mutate(Method = "Method 1 (Facility weighting)"),
  extract_summary_row(aki_m1b_summary) |> mutate(Method = "Method 1b (Level 4-6 reporting rate)"),
  extract_summary_row(aki_m2_summary) |> mutate(Method = "Method 2 (Catchment population)"),
  extract_summary_row(aki_m3_summary) |> mutate(Method = "Method 3 (Bed capacity)"),
  extract_summary_row(aki_m5_summary) |> mutate(Method = "Method 5 (MOH 718 inpatient reporting rate)")
) |> 
  dplyr::select(Method, everything()) |>
  mutate(`Intervention No` = AKI_INTERVENTION_ID) |>
  dplyr::select(`Intervention No`, Method, everything())

# -----------------------------------------------------------------------------
# 21. SUMMARY STATISTICS - CKD (with Intervention No repeated for each row)
# -----------------------------------------------------------------------------

cat("\n[14] Computing CKD summary statistics with 95% CI...\n")

ckd_pop_total <- ckd_df %>%
  pull(population_total.y) %>%
  sum(na.rm = TRUE)

# Compute method summaries for CKD
ckd_unadj <- compute_method_summary(
  df = ckd_df,
  case_col = "cases_unadjusted",
  death_col = "deaths_unadjusted",
  yld_col = "yld_unadjusted",
  yll_col = "yll_unadjusted",
  daly_col = "dalys_unadjusted",
  method_name = "Unadjusted",
  pop_total = ckd_pop_total,
  rr_value = DISEASE_CONFIG$ckd$rr,
  morb_df = ckd_morb,
  mort_df = ckd_mort
)

ckd_m1_summary <- compute_method_summary(
  df = ckd_df,
  case_col = "method1_cases",
  death_col = "deaths_method1",
  yld_col = "yld_method1",
  yll_col = "yll_method1",
  daly_col = "dalys_method1",
  method_name = "Method 1 (Facility weighting)",
  pop_total = ckd_pop_total,
  rr_value = DISEASE_CONFIG$ckd$rr,
  morb_df = ckd_morb |> rename(method1_cases = method1_cases),
  mort_df = ckd_mort |> rename(method1_deaths = deaths_method1)
)

ckd_m1b_summary <- compute_method_summary(
  df = ckd_df,
  case_col = "method1b_cases",
  death_col = "deaths_method1b",
  yld_col = "yld_method1b",
  yll_col = "yll_method1b",
  daly_col = "dalys_method1b",
  method_name = "Method 1b (Level 4-6 reporting rate)",
  pop_total = ckd_pop_total,
  rr_value = DISEASE_CONFIG$ckd$rr,
  morb_df = ckd_morb |> rename(method1b_cases = method1b_cases),
  mort_df = ckd_mort |> rename(method1b_deaths = deaths_method1b)
)

ckd_m2_summary <- compute_method_summary(
  df = ckd_df,
  case_col = "method2_cases",
  death_col = "deaths_method2",
  yld_col = "yld_method2",
  yll_col = "yll_method2",
  daly_col = "dalys_method2",
  method_name = "Method 2 (Catchment population)",
  pop_total = ckd_pop_total,
  rr_value = DISEASE_CONFIG$ckd$rr,
  morb_df = ckd_morb |> rename(method2_cases = method2_cases),
  mort_df = ckd_mort |> rename(method2_deaths = deaths_method2)
)

ckd_m3_summary <- compute_method_summary(
  df = ckd_df,
  case_col = "method3_cases",
  death_col = "deaths_method3",
  yld_col = "yld_method3",
  yll_col = "yll_method3",
  daly_col = "dalys_method3",
  method_name = "Method 3 (Bed capacity)",
  pop_total = ckd_pop_total,
  rr_value = DISEASE_CONFIG$ckd$rr,
  morb_df = ckd_morb |> rename(method3_cases = method3_cases),
  mort_df = ckd_mort |> rename(method3_deaths = deaths_method3)
)

ckd_m5_summary <- compute_method_summary(
  df = ckd_df,
  case_col = "method5_cases",
  death_col = "deaths_method5",
  yld_col = "yld_method5",
  yll_col = "yll_method5",
  daly_col = "dalys_method5",
  method_name = "Method 5 (MOH 718 inpatient reporting rate)",
  pop_total = ckd_pop_total,
  rr_value = DISEASE_CONFIG$ckd$rr,
  morb_df = ckd_morb |> rename(method5_cases = method5_cases),
  mort_df = ckd_mort |> rename(method5_deaths = deaths_method5)
)

ckd_summary_rows <- bind_rows(
  extract_summary_row(ckd_unadj) |> mutate(Method = "Unadjusted"),
  extract_summary_row(ckd_m1_summary) |> mutate(Method = "Method 1 (Facility weighting)"),
  extract_summary_row(ckd_m1b_summary) |> mutate(Method = "Method 1b (Level 4-6 reporting rate)"),
  extract_summary_row(ckd_m2_summary) |> mutate(Method = "Method 2 (Catchment population)"),
  extract_summary_row(ckd_m3_summary) |> mutate(Method = "Method 3 (Bed capacity)"),
  extract_summary_row(ckd_m5_summary) |> mutate(Method = "Method 5 (MOH 718 inpatient reporting rate)")
) |> 
  dplyr::select(Method, everything()) |>

  crossing(`Intervention No` = CKD_INTERVENTION_IDS) |>   # This creates the cross product
  arrange(`Intervention No`, Method) |> 
  dplyr::select(`Intervention No`,Method, everything())


n_rows_comb <- nrow(ckd_summary_rows)
ckd_summary_rows<-ckd_summary_rows|>
  mutate(
    # Repeat the Intervention IDs for each row
    `Intervention No` = rep(CKD_INTERVENTION_IDS, length.out = n_rows_comb)
  ) |>
  dplyr::select(`Intervention No`, Method, everything())
if (interactive()) View(ckd_summary_rows)
# -----------------------------------------------------------------------------
# 22. COMBINED AKI + CKD SUMMARY (with Intervention No)
# -----------------------------------------------------------------------------

cat("\n[15] Computing combined AKI + CKD summary...\n")

comb_pop_total <- (aki_pop_total + ckd_pop_total) / 2

# Function to combine two summaries
combine_summaries <- function(aki_s, ckd_s, method_name) {
  total_cases <- aki_s$total_cases + ckd_s$total_cases
  total_deaths <- aki_s$total_deaths + ckd_s$total_deaths
  total_dalys <- aki_s$total_dalys + ckd_s$total_dalys
  total_yll <- aki_s$total_yll + ckd_s$total_yll
  total_yld <- aki_s$total_yld + ckd_s$total_yld
  
  ci_cases <- poisson_ci(total_cases)
  ci_deaths <- poisson_ci(total_deaths)
  ci_dalys <- poisson_ci(round(total_dalys))
  
  rr_combined <- (aki_s$total_cases * DISEASE_CONFIG$aki$rr + 
                    ckd_s$total_cases * DISEASE_CONFIG$ckd$rr) / 
    (aki_s$total_cases + ckd_s$total_cases + 0.001)
  
  list(
    method = method_name,
    total_cases = total_cases,
    total_deaths = total_deaths,
    total_pop = comb_pop_total,
    total_dalys = total_dalys,
    total_yll = total_yll,
    total_yld = total_yld,
    daly_rate = safe_div(total_dalys, comb_pop_total) * 1e5,
    yll_rate = safe_div(total_yll, comb_pop_total) * 1e5,
    yld_rate = safe_div(total_yld, comb_pop_total) * 1e5,
    crude_prev = safe_div(total_cases, comb_pop_total) * 1e5,
    mortality_rate = safe_div(total_deaths, comb_pop_total) * 1e5,
    cfr = safe_div(total_deaths, total_cases + total_deaths) * 100,
    asr_prev = NA,
    asr_mort = NA,
    seroprev = safe_div(total_cases, comb_pop_total) * 100,
    paf = levin_paf(total_cases, comb_pop_total, rr_combined),
    ci_cases_lo = ci_cases$lo,
    ci_cases_hi = ci_cases$hi,
    ci_deaths_lo = ci_deaths$lo,
    ci_deaths_hi = ci_deaths$hi,
    ci_dalys_lo = ci_dalys$lo,
    ci_dalys_hi = ci_dalys$hi,
    prev_lo = safe_div(ci_cases$lo, comb_pop_total) * 1e5,
    prev_hi = safe_div(ci_cases$hi, comb_pop_total) * 1e5,
    mort_lo = safe_div(ci_deaths$lo, comb_pop_total) * 1e5,
    mort_hi = safe_div(ci_deaths$hi, comb_pop_total) * 1e5,
    cfr_lo = safe_div(ci_deaths$lo, total_cases + total_deaths) * 100,
    cfr_hi = safe_div(ci_deaths$hi, total_cases + total_deaths) * 100,
    paf_lo = levin_paf(ci_cases$lo, comb_pop_total, rr_combined),
    paf_hi = levin_paf(ci_cases$hi, comb_pop_total, rr_combined),
    daly_rate_lo = safe_div(ci_dalys$lo, comb_pop_total) * 1e5,
    daly_rate_hi = safe_div(ci_dalys$hi, comb_pop_total) * 1e5,
    yll_ci_lo = poisson_ci(round(total_yll))$lo,
    yll_ci_hi = poisson_ci(round(total_yll))$hi,
    yll_rate_lo = safe_div(poisson_ci(round(total_yll))$lo, comb_pop_total) * 1e5,
    yll_rate_hi = safe_div(poisson_ci(round(total_yll))$hi, comb_pop_total) * 1e5,
    yld_ci_lo = poisson_ci(round(total_yld))$lo,
    yld_ci_hi = poisson_ci(round(total_yld))$hi,
    yld_rate_lo = safe_div(poisson_ci(round(total_yld))$lo, comb_pop_total) * 1e5,
    yld_rate_hi = safe_div(poisson_ci(round(total_yld))$hi, comb_pop_total) * 1e5,
    asr_prev_lo = NA,
    asr_prev_hi = NA,
    asr_mort_lo = NA,
    asr_mort_hi = NA,
    sero_lo = safe_div(ci_cases$lo, comb_pop_total) * 100,
    sero_hi = safe_div(ci_cases$hi, comb_pop_total) * 100
  )
}

# Combine all methods
comb_unadj <- combine_summaries(aki_unadj, ckd_unadj, "Unadjusted")
comb_m1 <- combine_summaries(aki_m1_summary, ckd_m1_summary, "Method 1 (Facility weighting)")
comb_m1b <- combine_summaries(aki_m1b_summary, ckd_m1b_summary, "Method 1b (Level 4-6 reporting rate)")
comb_m2 <- combine_summaries(aki_m2_summary, ckd_m2_summary, "Method 2 (Catchment population)")
comb_m3 <- combine_summaries(aki_m3_summary, ckd_m3_summary, "Method 3 (Bed capacity)")
comb_m5 <- combine_summaries(aki_m5_summary, ckd_m5_summary, "Method 5 (MOH 718 inpatient reporting rate)")

# Combined summary rows with Intervention No

comb_summary_rows <- bind_rows(
  extract_summary_row(comb_unadj) |> mutate(Method = "Unadjusted"),
  extract_summary_row(comb_m1) |> mutate(Method = "Method 1 (Facility weighting)"),
  extract_summary_row(comb_m1b) |> mutate(Method = "Method 1b (Level 4-6 reporting rate)"),
  extract_summary_row(comb_m2) |> mutate(Method = "Method 2 (Catchment population)"),
  extract_summary_row(comb_m3) |> mutate(Method = "Method 3 (Bed capacity)"),
  extract_summary_row(comb_m5) |> mutate(Method = "Method 5 (MOH 718 inpatient reporting rate)")
) |> 
  crossing(`Intervention No` = CKD_INTERVENTION_IDS) |>   # This creates the cross product
  arrange(`Intervention No`, Method) |> 
  dplyr::select(`Intervention No`,Method, everything())
  
  


# -----------------------------------------------------------------------------
# 23. DETAILED SUMMARY (with Disease and Intervention No)
# -----------------------------------------------------------------------------

detailed_rows <- bind_rows(
  aki_summary_rows |> mutate(Disease = "AKI (GB60)")
    ,
  ckd_summary_rows |> mutate(Disease = "CKD (GB61)"),
  comb_summary_rows |> mutate(Disease = "AKI + CKD Combined")
  )
# |> 
#   crossing(`Intervention No` = CKD_INTERVENTION_IDS) |>   # This creates the cross product
#   arrange(`Intervention No`) |> 
#   dplyr::select(`Intervention No`, everything())
  


## 
# Annual totals
aki_annual <- aki_national %>%
  group_by(Year) %>%
  summarise(
    population = sum(population_total),
    cases = sum(cases_unadjusted),
    deaths = sum(deaths_unadjusted),
    dalys_unadjusted = round(sum(dalys_unadjusted), 2),
    dalys_method1 = round(sum(dalys_method1), 2),
    dalys_method2 = round(sum(dalys_method2), 2),
    dalys_method3 = round(sum(dalys_method3), 2),
    dalys_method1b = round(sum(dalys_method1b), 2),
    dalys_method5 = round(sum(dalys_method5), 2),
    .groups = "drop"
  )|>
  dplyr::select(everything()) |>
  mutate(`Intervention No` = AKI_INTERVENTION_ID) |>
  dplyr::select(`Intervention No`,everything())

ckd_annual <- ckd_national %>%
  group_by(Year) %>%
  summarise(
    population = sum(population_total),
    cases = sum(cases_unadjusted),
    deaths = sum(deaths_unadjusted),
    dalys_unadjusted = round(sum(dalys_unadjusted), 2),
    dalys_method1 = round(sum(dalys_method1), 2),
    dalys_method2 = round(sum(dalys_method2), 2),
    dalys_method3 = round(sum(dalys_method3), 2),
    dalys_method1b = round(sum(dalys_method1b), 2),
    dalys_method5 = round(sum(dalys_method5), 2),
    .groups = "drop"
  )|>
  crossing(`Intervention No` = CKD_INTERVENTION_IDS) |>   # This creates the cross product
   arrange(`Intervention No`) |> 
  dplyr::select(`Intervention No`, everything())

# CKD annual by stage
ckd_annual_by_stage <- ckd_national %>%
  group_by(Year, ckd_stage) %>%
  summarise(
    cases = sum(cases_unadjusted),
    deaths = sum(deaths_unadjusted),
    dalys = round(sum(dalys_unadjusted), 2),
    .groups = "drop"
  ) %>%
  pivot_wider(
    names_from = ckd_stage,
    values_from = c(cases, deaths, dalys),
    values_fill = 0
  )|>
  crossing(`Intervention No` = CKD_INTERVENTION_IDS) |>   # This creates the cross product
  arrange(`Intervention No`) |> 
  dplyr::select(`Intervention No`, everything())

# -----------------------------------------------------------------------------
# 24. EXPORT TO EXCEL
# -----------------------------------------------------------------------------

cat("\n[16] Exporting results to Excel...\n")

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

# Write sheets
write_sheet(wb, "AKI_Complete", aki_df)
write_sheet(wb, "AKI_National", aki_national)
write_sheet(wb, "AKI_Annual", aki_annual)
write_sheet(wb, "CKD_Complete", ckd_df)
write_sheet(wb, "CKD_National", ckd_national|>
              dplyr::select(everything()) |>
              mutate(`Intervention No` = AKI_INTERVENTION_ID) |>
              dplyr::select(`Intervention No`,everything()))
write_sheet(wb, "CKD_Annual", ckd_annual)
write_sheet(wb, "CKD_Annual_by_Stage", ckd_annual_by_stage)
write_sheet(wb, "CKD_Modality_Cases_by_Method", ckd_modality_cases_by_method)
write_sheet(wb, "CKD_Modality_Pct_by_Method", ckd_modality_pct_by_method)
write_sheet(wb, "CKD_Mod3_Cases_by_Method", ckd_modality_3cat_cases_by_method)
write_sheet(wb, "CKD_Mod3_Pct_by_Method", ckd_modality_3cat_pct_by_method)
write_sheet(wb, "AKI_AgeBand_Cases_by_Method", aki_age_band_cases_by_method)
write_sheet(wb, "AKI_AgeBand_Pct_by_Method", aki_age_band_pct_by_method)
write_sheet(wb, "CKD_AgeBand_Cases_by_Method", ckd_age_band_cases_by_method)
write_sheet(wb, "CKD_AgeBand_Pct_by_Method", ckd_age_band_pct_by_method)
write_sheet(wb, "CKD_Modality_x_AgeBand_Cases", ckd_modality_by_age_band_cases_by_method)
write_sheet(wb, "CKD_Mod_x_Age_PctAllCKD", ckd_modality_by_age_band_pct_of_all_ckd)
write_sheet(wb, "CKD_Mod_x_Age_PctWithinAge", ckd_modality_by_age_band_pct_within_age)
write_sheet(wb, "CKD_Mod3_AgeBand_Intervention", ckd_modality_3cat_by_age_band)

# Summary sheets with Intervention No
write_sheet(wb, "AKI_Summary_by_Method", aki_summary_rows)
write_sheet(wb, "CKD_Summary_by_Method", ckd_summary_rows)
write_sheet(wb, "Combined_Summary", comb_summary_rows)
write_sheet(wb, "Detailed_Summary", detailed_rows)

# County summaries
aki_county <- aki_df %>%
  group_by(county) %>%
  summarise(
    Population = sum(population_total.y, na.rm = TRUE),
    Cases = sum(cases_unadjusted, na.rm = TRUE),
    Deaths = sum(deaths_unadjusted, na.rm = TRUE),
    DALYs = round(sum(dalys_unadjusted, na.rm = TRUE), 2),
    .groups = "drop"
  ) %>%
  arrange(desc(DALYs))|>
  mutate(`Intervention No` = AKI_INTERVENTION_ID) |>
  dplyr::select(`Intervention No`, everything())

ckd_county <- ckd_df %>%
  group_by(county) %>%
  summarise(
    Population = sum(population_total.y, na.rm = TRUE),
    Cases = sum(cases_unadjusted, na.rm = TRUE),
    Deaths = sum(deaths_unadjusted, na.rm = TRUE),
    DALYs = round(sum(dalys_unadjusted, na.rm = TRUE), 2),
    .groups = "drop"
  ) %>%
  arrange(desc(DALYs))

write_sheet(wb, "AKI_County_Summary", aki_county)
write_sheet(wb, "CKD_County_Summary", ckd_county)

# Metadata
metadata <- tibble(
  Parameter = c(
    "AKI Disease",
    "AKI ICD-11",
    "AKI Disability Weight",
    "AKI RR",
    "AKI Intervention ID",
    "CKD Disease",
    "CKD ICD-11",
    "CKD Stage 5 DW",
    "CKD Stage 4 DW",
    "CKD Stages 1-3 DW",
    "CKD RR",
    "CKD Intervention IDs",
    "Time Period",
    "Data Source",
    "Methods Applied",
    "CKD Stage Mapping",
    "CKD Modality Classification",
    "Age Band Definition",
    "YLD Formula",
    "YLL Formula",
    "DALYs Formula",
    "CI Method",
    "PAF Method",
    "Date Generated",
    "R Version"
  ),
  Value = c(
    DISEASE_CONFIG$aki$label,
    DISEASE_CONFIG$aki$icd11,
    as.character(DISEASE_CONFIG$aki$dw),
    as.character(DISEASE_CONFIG$aki$rr),
    AKI_INTERVENTION_ID,
    DISEASE_CONFIG$ckd$label,
    DISEASE_CONFIG$ckd$icd11,
    as.character(DISEASE_CONFIG$ckd$dw_stage5),
    as.character(DISEASE_CONFIG$ckd$dw_stage4),
    as.character(DISEASE_CONFIG$ckd$dw_stages1_3),
    as.character(DISEASE_CONFIG$ckd$rr),
    paste(CKD_INTERVENTION_IDS, collapse = ", "),
    paste(DISEASE_CONFIG$year_start, "-", DISEASE_CONFIG$year_end),
    "DHIS2 M&M Tracker",
    paste(DISEASE_CONFIG$methods, collapse = ", "),
    "Fuzzy join (Jaro-Winkler, max_dist = 0.33) on secondary causes",
    "Keyword search for hemodialysis/peritoneal dialysis/transplant across diagnosis and procedure free-text fields, then proportions computed by method M0-M5 (see CKD_Modality_Cases_by_Method / CKD_Modality_Pct_by_Method)",
    "Requested: Children <=13y / Adults >13y. Nearest achievable with 5-year age bands: Children = 0-14y (0-1, 1-4, 5-9, 10-14), Adults = 15y+ (the 10-14 band cannot be split at 13/14) (see AKI/CKD _AgeBand_ sheets and CKD_Modality_x_AgeBand_ sheets)",
    "Prevalence (per 100,000) × Disability Weight",
    "Deaths × Remaining Life Expectancy (KNBS)",
    "YLL + YLD",
    "Exact Mid-P Poisson (95% CI)",
    "Levin's Formula: P(RR-1)/[P(RR-1)+1]",
    format(Sys.Date(), "%d %B %Y"),
    as.character(getRversion())
  )
)

write_sheet(wb, "Metadata", metadata)

# Save workbook
saveWorkbook(wb, file = OUTPUT_FILE, overwrite = TRUE)
cat("\n✅ Excel file saved:\n  ", normalizePath(OUTPUT_FILE))

# -----------------------------------------------------------------------------
# 25. CONSOLE OUTPUT SUMMARY
# -----------------------------------------------------------------------------

cat("\n", rep("=", 100), "\n", sep = "")
cat("AKI & CKD BURDEN OF DISEASE - FINAL SUMMARY\n")
cat(rep("=", 100), "\n\n", sep = "")

cat("📊 KEY FINDINGS:\n")
cat("  AKI Records:", nrow(aki_raw), "\n")
cat("  CKD Records:", nrow(ckd_raw), "\n")
cat("  AKI Population:", fmt_n(aki_pop_total), "\n")
cat("  CKD Population:", fmt_n(ckd_pop_total), "\n\n")

cat("📈 ANNUAL AVERAGES:\n")
aki_avg <- aki_annual %>%
  summarise(
    avg_cases = mean(cases, na.rm = TRUE),
    avg_deaths = mean(deaths, na.rm = TRUE),
    avg_dalys = mean(dalys_unadjusted, na.rm = TRUE)
  )

ckd_avg <- ckd_annual %>%
  summarise(
    avg_cases = mean(cases, na.rm = TRUE),
    avg_deaths = mean(deaths, na.rm = TRUE),
    avg_dalys = mean(dalys_unadjusted, na.rm = TRUE)
  )

cat("  AKI - Avg Cases:", fmt_n(round(aki_avg$avg_cases)), 
    "| Avg Deaths:", fmt_n(round(aki_avg$avg_deaths)),
    "| Avg DALYs:", fmt_n(round(aki_avg$avg_dalys)), "\n")
cat("  CKD - Avg Cases:", fmt_n(round(ckd_avg$avg_cases)),
    "| Avg Deaths:", fmt_n(round(ckd_avg$avg_deaths)),
    "| Avg DALYs:", fmt_n(round(ckd_avg$avg_dalys)), "\n\n")

cat("📊 METHOD COMPARISON (DALYs - Latest Year):\n")
latest_year <- max(aki_annual$Year)
cat("  Year:", latest_year, "\n")
aki_annual %>%
  filter(Year == latest_year) %>%
  dplyr::select(starts_with("dalys")) %>%
  pivot_longer(everything(), names_to = "Method", values_to = "DALYs") %>%
  mutate(Method = str_replace(Method, "dalys_", "")) %>%
  arrange(desc(DALYs)) %>%
  mutate(Rank = row_number()) %>%
  print()

cat("\n📁 OUTPUT FILES:\n")
cat("  ", normalizePath(OUTPUT_FILE), "\n\n")
cat("  Excel Sheets:\n")
cat("    ✓ AKI_Complete - Full AKI dataset\n")
cat("    ✓ AKI_National - AKI national stratified\n")
cat("    ✓ AKI_Annual - AKI yearly totals\n")
cat("    ✓ CKD_Complete - Full CKD dataset by stage\n")
cat("    ✓ CKD_National - CKD national by stage\n")
cat("    ✓ CKD_Annual - CKD yearly totals\n")
cat("    ✓ CKD_Annual_by_Stage - CKD stage breakdown\n")
cat("    ✓ AKI_Summary_by_Method - AKI methods comparison (with Intervention No)\n")
cat("    ✓ CKD_Summary_by_Method - CKD methods comparison (with Intervention No)\n")
cat("    ✓ Combined_Summary - AKI + CKD combined (with Intervention No)\n")
cat("    ✓ Detailed_Summary - All methods side-by-side (with Intervention No)\n")
cat("    ✓ AKI_County_Summary - AKI county results\n")
cat("    ✓ CKD_County_Summary - CKD county results\n")
cat("    ✓ Metadata - Analysis documentation\n")

cat("\n", rep("=", 100), "\n", sep = "")
cat("✅ ANALYSIS COMPLETE - ", format(Sys.time(), "%Y-%m-%d %H:%M:%S"), "\n")
cat(rep("=", 100), "\n", sep = "")

if (interactive()) {
  cat("\n🔍 Interactive view available:\n")
  View(aki_df)
  View(ckd_df)
  View(aki_summary_rows)
  View(ckd_summary_rows)
  View(comb_summary_rows)
}

# =============================================================================
# END OF ANALYSIS - AKI & CKD BURDEN OF DISEASE
# =============================================================================

