# =============================================================================
# AKI & CKD BURDEN OF DISEASE - INTERVENTION-SPECIFIC CASCADE ANALYSIS
# =============================================================================
#
# PURPOSE:
#   For each intervention (1 AKI + 8 CKD), this script:
#     1. Extracts the relevant patient subset using a clinical cascade:
#        - AKI (ICD‑11 GB60)
#        - CKD (GB61) → advanced stages (3‑5) → modality (HD/PD/transplant)
#        - Transplant is identified by ICD‑11 QB63.0.
#     2. Runs a standardised burden‑of‑disease estimation (methods M0–M5).
#     3. Produces a dedicated Excel workbook and a set of PNG plots per intervention.
#     4. Includes age‑modality cross‑tabulation (Excel + plot) for CKD.
#     5. NEW: Target population summary (annual + mean + total) in Excel.
#
# DATA REQUIREMENTS:
#   - master_cleaning.R and master_aki_ckd.R (provide dfs_df, facilities_df,
#     weightings, moh_718_rate)
#   - ckd_dw.csv in "Data for analysis HBTAP/" (for CKD stage mapping)
#
# OUTPUTS:
#   - One folder per intervention under "Outputs/Interventions/"
#   - Each folder contains:
#       * <Intervention_ID>_Burden.xlsx (Complete, National, Annual, County,
#         Summary_by_Method, Age_Band, Age_Modality (CKD only),
#         Target_Population, Metadata)
#       * Plots/ (1_Time_Series.png, 2_Method_Comparison.png,
#         3_Age_Distribution.png, 4_Modality_Pie.png (CKD only),
#         5_Age_Modality_Bars.png (CKD only), Combined_Overview.png)
#
# AGE DEFINITION:
#   - Child: age in years ≤ 12
#   - Adult: age in years > 12
#
# =============================================================================

rm(list = ls())
gc()

# -----------------------------------------------------------------------------
# 0. Load required libraries (install if missing)
# -----------------------------------------------------------------------------
required_packages <- c(
  "tidyverse", "openxlsx", "lubridate", "janitor", "scales",
  "knitr", "kableExtra", "ggplot2", "patchwork",
  "stringdist", "fuzzyjoin", "here", "data.table"
)

for (pkg in required_packages) {
  if (!require(pkg, character.only = TRUE)) {
    install.packages(pkg, dependencies = TRUE)
    library(pkg, character.only = TRUE)
  }
}
options(scipen = 999, digits = 4, stringsAsFactors = FALSE, width = 120)

# -----------------------------------------------------------------------------
# 1. Source master cleaning pipelines (provided in the working directory)
# -----------------------------------------------------------------------------
source("master_cleaning.R")
# NOTE: master_aki_ckd.R used to also be sourced here, but it redundantly
# reloads and re-cleans the raw CSVs from scratch (its own dfs_df,
# facilities_df, icd_11, moh_718_rate, weightings, population - all of which
# master_cleaning.R already provides from cache), then overwrites the fast
# cached objects with the freshly-rebuilt ones. That reload is what was
# spiking memory and getting the process OOM-killed. Nothing downstream in
# this script uses anything unique to master_aki_ckd.R.

# -----------------------------------------------------------------------------
# 2. Define intervention IDs
# -----------------------------------------------------------------------------
AKI_INTERVENTION_ID <- "INTERV-2026-03-04-0001"
CKD_INTERVENTION_IDS <- c(
  "INTERV-2025-12-15-0001",   # SHA update (all advanced CKD)
  "INTERV-2025-11-05-0002",   # Dialysis sessions (all dialysis patients)
  "INTERV-NRFH-2026-04-0007", # Haemodialysis tariff (HD only)
  "INTERV-NRFH-2026-04-0008", # Peritoneal Dialysis tariff (PD only)
  "INTERV-2025-11-04-0008",   # Immunosuppressants (all transplant)
  "INTERV-NRFH-2026-04-0009", # Transplant services (all transplant) - replaces old INTERV-2026-03-23-0005
  "INTERV-SHA-2026-04-0006"   # Post-transplant scope
  # INTERV-2025-11-04-0002 (ABO-incompatible/retransplants) removed - not in
  # the current authoritative intervention list provided 2026-08-13.
)
ALL_INTERVENTION_IDS <- c(AKI_INTERVENTION_ID, CKD_INTERVENTION_IDS)

# -----------------------------------------------------------------------------
# 2b. Intervention package / service-line documentation (as provided 2026-08-13)
# -----------------------------------------------------------------------------
INTERVENTION_INFO <- list(
  "INTERV-2026-03-04-0001" = list(
    package = "Acute Kidney Injury (AKI) Benefit Package",
    services = c(
      "Acute Haemodialysis - Child (<13 years)",
      "Acute Haemodialysis - Adult (13 and above)",
      "Acute Peritoneal Dialysis - Child",
      "Acute Peritoneal Dialysis - Adult"
    )
  ),
  "INTERV-2025-12-15-0001" = list(
    package = "Updating SHA Input in Chronic Kidney Disease Treatments and Management",
    services = c(
      "Chronic Haemodialysis - Child (maintenance) (<13 years)",
      "Chronic Haemodialysis - Child (start) (<13 years)",
      "Chronic Haemodialysis - Adult (maintenance)",
      "Chronic Haemodialysis - Adult (start)",
      "Chronic Peritoneal Dialysis - Child (maintenance)",
      "Chronic Peritoneal Dialysis - Child (start)",
      "Chronic Peritoneal Dialysis - Adult (maintenance)",
      "Chronic Peritoneal Dialysis - Adult (start)"
    )
  ),
  "INTERV-2025-11-05-0002" = list(
    package = "Increase Number of Covered Dialysis Sessions to Three Per Week and Provide Medication",
    services = c(
      "Chronic Haemodialysis - Child (maintenance) (<13 years)",
      "Chronic Haemodialysis - Child (start) (<13 years)",
      "Chronic Haemodialysis - Adult (maintenance)",
      "Chronic Haemodialysis - Adult (start)"
    )
  ),
  "INTERV-NRFH-2026-04-0007" = list(
    package = "Renal - Haemodialysis Tariff",
    services = c(
      "Chronic Haemodialysis - Child (maintenance) (<13 years)",
      "Chronic Haemodialysis - Child (start) (<13 years)",
      "Chronic Haemodialysis - Adult (maintenance)",
      "Chronic Haemodialysis - Adult (start)"
    )
  ),
  "INTERV-NRFH-2026-04-0008" = list(
    package = "Renal - Peritoneal Dialysis (PD)",
    services = c(
      "Chronic Peritoneal Dialysis - Child (maintenance)",
      "Chronic Peritoneal Dialysis - Child (start)",
      "Chronic Peritoneal Dialysis - Adult (maintenance)",
      "Chronic Peritoneal Dialysis - Adult (start)"
    )
  ),
  "INTERV-2025-11-04-0008" = list(
    package = "Drug Allocation: Immunosuppressants for Renal Transplant Patients",
    services = c(
      "Kidney transplant - living donor evaluation",
      "Kidney transplant - recipient evaluation",
      "Kidney transplant - recipient surgery - perfect match",
      "Kidney transplant - recipient surgery - High Mismatch (HLA 0-2/6)",
      "Kidney transplant - recipient surgery - Highly Immunized (PRA>50%)",
      "Kidney transplant - Pediatric Transplant",
      "Kidney Donation Surgery (nephrectomy)",
      "Deceased Kidney Donation"
    )
  ),
  "INTERV-NRFH-2026-04-0009" = list(
    package = "Transplant Services",
    services = c(
      "Kidney transplant - living donor evaluation",
      "Kidney transplant - recipient evaluation",
      "Kidney transplant - recipient surgery - perfect match",
      "Kidney transplant - recipient surgery - High Mismatch (HLA 0-2/6)",
      "Kidney transplant - recipient surgery - Highly Immunized (PRA>50%)",
      "Kidney transplant - Pediatric Transplant",
      "Kidney Donation Surgery (nephrectomy)",
      "Deceased Kidney Donation"
    )
  ),
  "INTERV-SHA-2026-04-0006" = list(
    package = "Post-Kidney Transplant Scope",
    services = c(
      "Post-Kidney Transplant Follow-Up",
      "Post-Kidney Donation Follow-Up"
    )
  )
)

# -----------------------------------------------------------------------------
# 3. Disease configuration (constants used throughout)
# -----------------------------------------------------------------------------
DISEASE_CONFIG <- list(
  aki = list(
    code = "gb60",
    label = "Acute Kidney Injury",
    icd11 = "GB60",
    dw = 0.051,
    rr = 2.8,
    dw_source = "GBD 2019"
  ),
  ckd = list(
    code = "gb61",
    label = "Chronic Kidney Disease",
    icd11 = "GB61",
    dw_stage5 = 0.571,
    dw_stage4 = 0.104,
    dw_stages1_3 = 0.069,
    rr = 2.2,
    dw_source = "GBD 2019"
  ),
  year_start = 2022,
  year_end = 2025,
  methods = c("Unadjusted", "M1_Facility", "M2_Catchment",
              "M3_BedCapacity", "M1b_Level4-6", "M5_MOH718")
)

# -----------------------------------------------------------------------------
# 4. Helper functions (calculations, formatting, CI)
# -----------------------------------------------------------------------------

safe_div <- function(num, den) {
  ifelse(is.na(den) | den == 0, 0, num / den)
}

poisson_ci <- function(n, alpha = 0.05) {
  if (length(n) > 1) {
    lo <- hi <- numeric(length(n))
    for (i in seq_along(n)) {
      if (n[i] == 0) {
        lo[i] <- 0
        hi[i] <- qchisq(1 - alpha, 2) / 2
      } else {
        lo[i] <- qchisq(alpha / 2, 2 * n[i]) / 2
        hi[i] <- qchisq(1 - alpha / 2, 2 * (n[i] + 1)) / 2
      }
    }
    return(list(lo = lo, hi = hi))
  }
  if (n == 0) return(list(lo = 0, hi = qchisq(1 - alpha, 2) / 2))
  list(lo = qchisq(alpha / 2, 2 * n) / 2,
       hi = qchisq(1 - alpha / 2, 2 * (n + 1)) / 2)
}

levin_paf <- function(cases, pop, rr) {
  p <- safe_div(cases, pop)
  safe_div(p * (rr - 1), p * (rr - 1) + 1) * 100
}

compute_asr <- function(data, event_col, pop_col, age_col) {
  data %>%
    filter(!is.na(.data[[age_col]]), !is.na(.data[[pop_col]]),
           .data[[pop_col]] > 0) %>%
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
  paste0(fmt(est), " (", fmt(lo), " – ", fmt(hi), ")")
}
fmt_ci_p <- function(est, lo, hi) paste0(fmt_p(est), " (", fmt_p(lo), " – ", fmt_p(hi), ")")
fmt_ci_n <- function(est, lo, hi) paste0(fmt_n(est), " (", fmt_n(lo), " – ", fmt_n(hi), ")")

compute_method_summary <- function(df, case_col, death_col, yld_col, yll_col, daly_col,
                                   method_name, pop_total, rr_value,
                                   morb_df = NULL, mort_df = NULL) {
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
  cfr_lo <- safe_div(ci_deaths$lo, total_cases + total_deaths) * 100
  cfr_hi <- safe_div(ci_deaths$hi, total_cases + total_deaths) * 100
  paf <- levin_paf(total_cases, pop_total, rr_value)
  paf_lo <- levin_paf(ci_cases$lo, pop_total, rr_value)
  paf_hi <- levin_paf(ci_cases$hi, pop_total, rr_value)
  
  asr_prev <- asr_mort <- asr_prev_lo <- asr_prev_hi <- asr_mort_lo <- asr_mort_hi <- NA
  if (!is.null(morb_df) && !is.null(mort_df)) {
    tryCatch({
      # `mort_df` names its population column population_total_mort (not
      # population_total, which only exists on morb_df) - referencing
      # population_total here always errored, silently swallowed by the
      # tryCatch below, which is why ASR Prevalence/Mortality were NA for
      # every method on every intervention. Cases/deaths are summed from
      # every row (correct, additive across strata); population is summed
      # only from DISTINCT (county,Year,gender,age) cells, for the same
      # double-counting reason documented at pop_cells above.
      age_prev <- morb_df %>%
        group_by(`Age years categorical`) %>%
        summarise(cases = sum(.data[[case_col]], na.rm = TRUE), .groups = "drop") %>%
        left_join(
          morb_df %>%
            distinct(county, Year, gender, `Age years categorical`, population_total) %>%
            group_by(`Age years categorical`) %>%
            summarise(pop = sum(population_total, na.rm = TRUE), .groups = "drop"),
          by = "Age years categorical"
        )
      age_mort <- mort_df %>%
        group_by(`Age years categorical`) %>%
        summarise(deaths = sum(.data[[death_col]], na.rm = TRUE), .groups = "drop") %>%
        left_join(
          mort_df %>%
            distinct(county, Year, gender, `Age years categorical`, population_total_mort) %>%
            group_by(`Age years categorical`) %>%
            summarise(pop = sum(population_total_mort, na.rm = TRUE), .groups = "drop"),
          by = "Age years categorical"
        )
      if (nrow(age_prev) > 0 && sum(age_prev$pop, na.rm = TRUE) > 0) {
        asr_prev <- compute_asr(age_prev, "cases", "pop", "Age years categorical")
        age_prev_ci <- age_prev %>%
          rowwise() %>%
          mutate(ci_lo = if (cases == 0) 0 else qchisq(0.025, 2 * cases) / 2,
                 ci_hi = if (cases == 0) qchisq(0.975, 2) / 2 else qchisq(0.975, 2 * (cases + 1)) / 2) %>%
          ungroup()
        asr_prev_lo <- compute_asr(age_prev_ci, "ci_lo", "pop", "Age years categorical")
        asr_prev_hi <- compute_asr(age_prev_ci, "ci_hi", "pop", "Age years categorical")
      }
      if (nrow(age_mort) > 0 && sum(age_mort$pop, na.rm = TRUE) > 0) {
        asr_mort <- compute_asr(age_mort, "deaths", "pop", "Age years categorical")
        age_mort_ci <- age_mort %>%
          rowwise() %>%
          mutate(ci_lo = if (deaths == 0) 0 else qchisq(0.025, 2 * deaths) / 2,
                 ci_hi = if (deaths == 0) qchisq(0.975, 2) / 2 else qchisq(0.975, 2 * (deaths + 1)) / 2) %>%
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
# 5. Population data (KNBS life‑expectancy data)
# -----------------------------------------------------------------------------
# `population` is already loaded by master_cleaning.R (via load_reference_data()),
# which fetches the same URL. Re-fetching here cost ~90s in testing for no benefit,
# so we reuse the in-memory object instead of hitting the slow API a second time.

pop_lookup <- population %>%
  group_by(county, year_le, age_group, sex) %>%
  summarise(pop = sum(population, na.rm = TRUE), .groups = "drop") %>%
  mutate(
    county = ifelse(county == "Elgeyo-\n Marakwet", "Elgeyo Marakwet", county),
    age_group = case_when(
      age_group %in% c("4-Jan", "Jan-4") ~ "1-4",
      age_group %in% c("9-May", "May-9") ~ "5-9",
      age_group %in% c("14-Oct", "Oct-14") ~ "10-14",
      TRUE ~ age_group
    )
  )

# -----------------------------------------------------------------------------
# 6. Prepare the main data frame (from DHIS2 M&M tracker)
# -----------------------------------------------------------------------------
df_dfs <- dfs_df %>%
  mutate(
    number = 1,
    `Organisation unit code` = as.character(`Organisation unit code`),
    `M&MCCoD  Reporting Mode` = ifelse(
      `M&MCCoD  Reporting Mode` %in% c("Mortality", "Bid", "Unknown"),
      "Mortality", "Morbidity"
    )
  ) %>%
  left_join(
    facilities_df %>%
      mutate(keph_level_name = ifelse(code == 13939, "Level 6", keph_level_name)),
    by = c("Organisation unit code" = "code")
  ) %>%
  mutate(
    `Age years categorical` = fix_age_groups(`Age years categorical`),
    county = fix_county_names(county)
  ) %>%
  filter(Year >= DISEASE_CONFIG$year_start & Year <= DISEASE_CONFIG$year_end)

# -----------------------------------------------------------------------------
# 7. Extract AKI (GB60) and CKD (GB61 / QB63.0) records
# -----------------------------------------------------------------------------
aki_raw <- df_dfs %>%
  filter(grepl(DISEASE_CONFIG$aki$code, Final_Code, ignore.case = TRUE))

ckd_stage_mapping <- read_csv("Data for analysis HBTAP/ckd_dw.csv", show_col_types = FALSE)

ckd_raw <- df_dfs %>%
  filter(grepl("gb61|qb63", Final_Code, ignore.case = TRUE))

transplant_records <- ckd_raw %>% filter(grepl("qb63", Final_Code, ignore.case = TRUE))
non_transplant_ckd <- ckd_raw %>% filter(!grepl("qb63", Final_Code, ignore.case = TRUE))

ckd_mapped <- non_transplant_ckd %>%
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
  mutate(row_id = row_number()) %>%
  stringdist_left_join(
    ckd_stage_mapping,
    by = c("secondary_causes" = "sequela_name"),
    method = "jw",
    max_dist = 0.33,
    distance_col = "dist"
  ) %>%
  group_by(row_id) %>%
  slice_min(dist, n = 1, with_ties = FALSE) %>%
  ungroup() %>%
  dplyr::select(-row_id, -dist) %>%
  mutate(
    ckd_dw = case_when(
      Level6 == "Chronic kidney disease, stage 5" ~ 0.571,
      Level6 == "Chronic kidney disease, stage 4" ~ 0.104,
      TRUE ~ mean
    ),
    ckd_dw = case_when(
      is.na(ckd_dw) & Level6 %in% c(
        "Chronic kidney disease, stage 1",
        "Chronic kidney disease, stage 2",
        "Chronic kidney disease, stage 3a",
        "Chronic kidney disease, stage 3b",
        "Chronic kidney disease, stage unspecified"
      ) ~ 0.069,
      is.na(ckd_dw) & is.na(Level6) & Level5 == "Chronic kidney disease"
      ~ 0.069,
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

transplant_mapped <- transplant_records %>%
  mutate(
    ckd_stage = "Transplant",
    ckd_dw = 0.571,
    secondary_causes = NA_character_
  )

ckd_with_stage <- bind_rows(ckd_mapped, transplant_mapped)

# -----------------------------------------------------------------------------
# 8. Classify treatment modality and post‑transplant status
# -----------------------------------------------------------------------------
MODALITY_PATTERNS <- list(
  hemodialysis = "haemodial|hemodial|hemidialysis|extracorporeal dialysis",
  peritoneal_dialysis = "peritoneal dialysis|\\bcapd\\b|\\bapd\\b",
  transplant = "kidney transplant|renal transplant|transplanted kidney|pre[- ]?(renal )?transplant workup|pretransplant workup",
  dialysis_unspecified = "\\bdialysis\\b|dependence on renal dialysis|care involving dialysis"
)

ckd_with_stage <- ckd_with_stage %>%
  mutate(
    modality_text = paste(
      ifelse(is.na(secondary_causes), "", secondary_causes),
      `M&MCCoD_Alive_Other Diagnosis C`,
      `M&MCCoD_Alive_Surgery Procedure Done A`,
      `M&MCCoD_Alive_Surgery Procedure Done B`,
      sep = " ; "
    ),
    transplant_by_code = grepl("qb63", Final_Code, ignore.case = TRUE),
    modality_hemodialysis = grepl(MODALITY_PATTERNS$hemodialysis, modality_text, ignore.case = TRUE),
    modality_peritoneal_dialysis = grepl(MODALITY_PATTERNS$peritoneal_dialysis, modality_text, ignore.case = TRUE),
    modality_transplant = grepl(MODALITY_PATTERNS$transplant, modality_text, ignore.case = TRUE),
    modality_dialysis_unspecified = grepl(MODALITY_PATTERNS$dialysis_unspecified, modality_text, ignore.case = TRUE) &
      !modality_hemodialysis & !modality_peritoneal_dialysis,
    ckd_modality = case_when(
      transplant_by_code | modality_transplant ~ "Transplant",
      modality_hemodialysis ~ "Hemodialysis",
      modality_peritoneal_dialysis ~ "Peritoneal Dialysis",
      modality_dialysis_unspecified ~ "Dialysis (Unspecified)",
      TRUE ~ "Not Documented"
    )
  ) %>%
  dplyr::select(-modality_text)

POST_TRANSPLANT_KEYWORDS <- c(
  "post[- ]?transplant", "follow[- ]?up", "graft surveillance",
  "immunosuppression maintenance", "transplant maintenance",
  "post[- ]?kidney", "post[- ]?renal", "graft function monitoring",
  "presence of transplanted kidney"
)

ckd_with_stage <- ckd_with_stage %>%
  mutate(
    post_transplant_text = paste(
      ifelse(is.na(secondary_causes), "", secondary_causes),
      `M&MCCoD_Alive_Other Diagnosis A`,
      `M&MCCoD_Alive_Other Diagnosis B`,
      `M&MCCoD_Alive_Other Diagnosis C`,
      sep = " ; "
    ),
    post_transplant_flag = grepl(
      paste(POST_TRANSPLANT_KEYWORDS, collapse = "|"),
      post_transplant_text,
      ignore.case = TRUE
    )
  ) %>%
  dplyr::select(-post_transplant_text)

ckd_with_stage <- ckd_with_stage %>%
  mutate(
    advanced_ckd = ckd_stage %in% c("Stage 3", "Stage 4", "Stage 5") |
      ckd_modality == "Transplant" |
      grepl("qb63", Final_Code, ignore.case = TRUE)
  )

# -----------------------------------------------------------------------------
# 9. Define cascade filters (each returns a subset of the CKD data)
# -----------------------------------------------------------------------------
cascade_filters <- list(
  all_ckd = function(df) df,
  advanced_ckd = function(df) df %>% filter(advanced_ckd == TRUE),
  haemodialysis = function(df) df %>% filter(advanced_ckd == TRUE & ckd_modality == "Hemodialysis"),
  peritoneal_dialysis = function(df) df %>% filter(advanced_ckd == TRUE & ckd_modality == "Peritoneal Dialysis"),
  transplant_all = function(df) df %>% filter(advanced_ckd == TRUE & ckd_modality == "Transplant"),
  post_transplant = function(df) df %>% filter(advanced_ckd == TRUE & ckd_modality == "Transplant" & post_transplant_flag == TRUE),
  abo_incompatible = function(df) df %>%
    filter(
      advanced_ckd == TRUE &
        ckd_modality == "Transplant" &
        grepl(
          "abo[- ]?incompatible|retransplant|re[- ]?transplant",
          ifelse(is.na(secondary_causes), "", secondary_causes),
          ignore.case = TRUE
        )
    )
)

intervention_subset <- list(
  "INTERV-2025-12-15-0001"   = "advanced_ckd",
  "INTERV-2025-11-05-0002"   = "advanced_ckd",
  "INTERV-NRFH-2026-04-0007" = "haemodialysis",
  "INTERV-NRFH-2026-04-0008" = "peritoneal_dialysis",
  "INTERV-2025-11-04-0008"   = "transplant_all",
  "INTERV-NRFH-2026-04-0009" = "transplant_all",
  "INTERV-SHA-2026-04-0006"  = "post_transplant"
)

dialysis_combined_filter <- function(df) {
  df %>% filter(advanced_ckd == TRUE & ckd_modality %in% c("Hemodialysis", "Peritoneal Dialysis"))
}

# -----------------------------------------------------------------------------
# 10. Core burden analysis function
# -----------------------------------------------------------------------------
run_burden_analysis <- function(df, disease_label, intervention_id,
                                dw_value = NULL, rr_value = NULL,
                                stage_col = NULL, extra_group = NULL) {
  
  # ---- 10a. Aggregate cases by strata ----
  agg <- df %>%
    group_by(
      county, Year, gender, keph_level_name,
      `Age years categorical`, `M&MCCoD  Reporting Mode`,
      !!!syms(c(stage_col, extra_group))
    ) %>%
    summarise(cases = sum(number), .groups = "drop") %>%
    mutate(
      `M&MCCoD  Reporting Mode` = ifelse(
        `M&MCCoD  Reporting Mode` %in% c("Mortality", "Bid", "Unknown"),
        "Mortality", "Morbidity"
      )
    )
  
  # ---- 10b. Adjustment methods M1‑M5 (full code) ----
  # M1: Facility weighting
  m1 <- agg %>%
    left_join(
      weightings %>% dplyr::select(county, `Keph level`, weights_by_facility),
      by = c("county", "keph_level_name" = "Keph level")
    ) %>%
    mutate(cases_weighted = round(safe_div(cases, weights_by_facility), 0)) %>%
    group_by(
      county, gender, `Age years categorical`, Year, `M&MCCoD  Reporting Mode`,
      !!!syms(c(stage_col, extra_group))
    ) %>%
    summarise(
      cases_total = sum(cases, na.rm = TRUE),
      estimated_cases_total = sum(cases_weighted, na.rm = TRUE),
      .groups = "drop"
    ) %>%
    left_join(
      pop_lookup,
      by = c("county", "Year" = "year_le",
             "Age years categorical" = "age_group", "gender" = "sex")
    )
  
  # M2: Catchment population
  m2 <- agg %>%
    left_join(
      weightings %>%
        dplyr::select(county, `Keph level`, weight_by_catchment_pop) %>%
        filter(!is.na(weight_by_catchment_pop)),
      by = c("county", "keph_level_name" = "Keph level")
    ) %>%
    mutate(cases_weighted = round(safe_div(cases, weight_by_catchment_pop), 0)) %>%
    group_by(
      county, gender, `Age years categorical`, Year, `M&MCCoD  Reporting Mode`,
      !!!syms(c(stage_col, extra_group))
    ) %>%
    summarise(
      cases_total = sum(cases, na.rm = TRUE),
      estimated_cases_total = sum(cases_weighted, na.rm = TRUE),
      .groups = "drop"
    ) %>%
    left_join(
      pop_lookup,
      by = c("county", "Year" = "year_le",
             "Age years categorical" = "age_group", "gender" = "sex")
    )
  
  # M3: Bed capacity
  m3 <- agg %>%
    left_join(
      weightings %>%
        dplyr::select(county, weght_by_bedcapacity) %>%
        filter(!is.na(weght_by_bedcapacity)),
      by = "county"
    ) %>%
    mutate(cases_weighted = round(safe_div(cases, weght_by_bedcapacity), 0)) %>%
    group_by(
      county, gender, `Age years categorical`, Year, `M&MCCoD  Reporting Mode`,
      !!!syms(c(stage_col, extra_group))
    ) %>%
    summarise(
      cases_total = sum(cases, na.rm = TRUE),
      estimated_cases_total = sum(cases_weighted, na.rm = TRUE),
      .groups = "drop"
    ) %>%
    left_join(
      pop_lookup,
      by = c("county", "Year" = "year_le",
             "Age years categorical" = "age_group", "gender" = "sex")
    )
  
  # M1b: Level 4‑6 reporting rate
  m1b <- agg %>%
    left_join(
      weightings %>%
        dplyr::select(county, `weights by_level_4_6`) %>%
        filter(!is.na(`weights by_level_4_6`)),
      by = "county"
    ) %>%
    mutate(cases_weighted = round(safe_div(cases, `weights by_level_4_6`), 0)) %>%
    group_by(
      county, gender, `Age years categorical`, Year, `M&MCCoD  Reporting Mode`,
      !!!syms(c(stage_col, extra_group))
    ) %>%
    summarise(
      cases_total = sum(cases, na.rm = TRUE),
      estimated_cases_total = sum(cases_weighted, na.rm = TRUE),
      .groups = "drop"
    ) %>%
    left_join(
      pop_lookup,
      by = c("county", "Year" = "year_le",
             "Age years categorical" = "age_group", "gender" = "sex")
    ) %>%
    rename(level4_level6_method = estimated_cases_total)
  
  # M5: MOH 718 reporting rate
  m5 <- agg %>%
    left_join(
      moh_718_rate,
      by = c("Year" = "year", "county")
    ) %>%
    mutate(cases_weighted = round(safe_div(cases, rate1 / 100), 0)) %>%
    group_by(
      county, gender, `Age years categorical`, Year, `M&MCCoD  Reporting Mode`,
      !!!syms(c(stage_col, extra_group))
    ) %>%
    summarise(
      cases_total = sum(cases, na.rm = TRUE),
      estimated_cases_total = sum(cases_weighted, na.rm = TRUE),
      .groups = "drop"
    ) %>%
    left_join(
      pop_lookup,
      by = c("county", "Year" = "year_le",
             "Age years categorical" = "age_group", "gender" = "sex")
    ) %>%
    rename(MOH_718_reporting_rate = estimated_cases_total)
  
  # ---- 10c. Combine all methods ----
  combined <- m1 %>%
    left_join(
      m2 %>% dplyr::select(-cases_total, -pop) %>% rename(mtd2 = estimated_cases_total),
      by = c("county", "Year", "gender", "Age years categorical",
             "M&MCCoD  Reporting Mode", stage_col, extra_group)
    ) %>%
    left_join(
      m3 %>% dplyr::select(-cases_total, -pop) %>% rename(mtd3 = estimated_cases_total),
      by = c("county", "Year", "gender", "Age years categorical",
             "M&MCCoD  Reporting Mode", stage_col, extra_group)
    ) %>%
    left_join(
      m1b %>% dplyr::select(-cases_total, -pop),
      by = c("county", "Year", "gender", "Age years categorical",
             "M&MCCoD  Reporting Mode", stage_col, extra_group)
    ) %>%
    left_join(
      m5 %>% dplyr::select(-cases_total, -pop),
      by = c("county", "Year", "gender", "Age years categorical",
             "M&MCCoD  Reporting Mode", stage_col, extra_group)
    )
  
  # ---- 10d. Disability weight and relative risk ----
  if (disease_label == "AKI") {
    dw_val <- DISEASE_CONFIG$aki$dw
    rr_val <- DISEASE_CONFIG$aki$rr
  } else {
    dw_val <- NULL
    rr_val <- DISEASE_CONFIG$ckd$rr
  }
  
  # ---- 10e. Morbidity (YLD) ----
  if (disease_label == "AKI") {
    morb <- combined %>%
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
        prev_method1   = round(safe_div(method1_cases, population_total) * 1e5, 3),
        prev_method2   = round(safe_div(method2_cases, population_total) * 1e5, 3),
        prev_method3   = round(safe_div(method3_cases, population_total) * 1e5, 3),
        prev_method1b  = round(safe_div(method1b_cases, population_total) * 1e5, 3),
        prev_method5   = round(safe_div(method5_cases, population_total) * 1e5, 3),
        yld_unadjusted = cases_unadjusted * dw_val,
        yld_method1    = method1_cases * dw_val,
        yld_method2    = method2_cases * dw_val,
        yld_method3    = method3_cases * dw_val,
        yld_method1b   = method1b_cases * dw_val,
        yld_method5    = method5_cases * dw_val,
        yld_unadjusted_rate = prev_unadjusted * dw_val,
        yld_method1_rate    = prev_method1 * dw_val,
        yld_method2_rate    = prev_method2 * dw_val,
        yld_method3_rate    = prev_method3 * dw_val,
        yld_method1b_rate   = prev_method1b * dw_val,
        yld_method5_rate    = prev_method5 * dw_val
      )
  } else {
    morb <- combined %>%
      filter(`M&MCCoD  Reporting Mode` == "Morbidity") %>%
      group_by(county, Year, gender, `Age years categorical`, ckd_stage, !!!syms(extra_group)) %>%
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
          distinct(ckd_stage, ckd_dw) %>%
          group_by(ckd_stage) %>%
          summarise(ckd_dw = mean(ckd_dw, na.rm = TRUE), .groups = "drop"),
        by = "ckd_stage"
      ) %>%
      mutate(
        prev_unadjusted = round(safe_div(cases_unadjusted, population_total) * 1e5, 3),
        prev_method1   = round(safe_div(method1_cases, population_total) * 1e5, 3),
        prev_method2   = round(safe_div(method2_cases, population_total) * 1e5, 3),
        prev_method3   = round(safe_div(method3_cases, population_total) * 1e5, 3),
        prev_method1b  = round(safe_div(method1b_cases, population_total) * 1e5, 3),
        prev_method5   = round(safe_div(method5_cases, population_total) * 1e5, 3),
        yld_unadjusted = cases_unadjusted * ckd_dw,
        yld_method1    = method1_cases * ckd_dw,
        yld_method2    = method2_cases * ckd_dw,
        yld_method3    = method3_cases * ckd_dw,
        yld_method1b   = method1b_cases * ckd_dw,
        yld_method5    = method5_cases * ckd_dw,
        yld_unadjusted_rate = prev_unadjusted * ckd_dw,
        yld_method1_rate    = prev_method1 * ckd_dw,
        yld_method2_rate    = prev_method2 * ckd_dw,
        yld_method3_rate    = prev_method3 * ckd_dw,
        yld_method1b_rate   = prev_method1b * ckd_dw,
        yld_method5_rate    = prev_method5 * ckd_dw
      )
  }
  
  # ---- 10f. Mortality (YLL) ----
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
  
  if (disease_label == "AKI") {
    mort <- combined %>%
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
        yll_unadjusted = deaths_unadjusted * life_expectancy,
        yll_method1    = deaths_method1 * life_expectancy,
        yll_method2    = deaths_method2 * life_expectancy,
        yll_method3    = deaths_method3 * life_expectancy,
        yll_method1b   = deaths_method1b * life_expectancy,
        yll_method5    = deaths_method5 * life_expectancy,
        yll_rate_unadjusted = safe_div(deaths_unadjusted, population) * 1e5 * life_expectancy,
        yll_rate_method1    = safe_div(deaths_method1, population) * 1e5 * life_expectancy,
        yll_rate_method2    = safe_div(deaths_method2, population) * 1e5 * life_expectancy,
        yll_rate_method3    = safe_div(deaths_method3, population) * 1e5 * life_expectancy,
        yll_rate_method1b   = safe_div(deaths_method1b, population) * 1e5 * life_expectancy,
        yll_rate_method5    = safe_div(deaths_method5, population) * 1e5 * life_expectancy
      ) %>%
      rename(population_total_mort = population)
  } else {
    mort <- combined %>%
      filter(`M&MCCoD  Reporting Mode` == "Mortality") %>%
      group_by(county, Year, gender, `Age years categorical`, ckd_stage, !!!syms(extra_group)) %>%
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
        yll_unadjusted = deaths_unadjusted * life_expectancy,
        yll_method1    = deaths_method1 * life_expectancy,
        yll_method2    = deaths_method2 * life_expectancy,
        yll_method3    = deaths_method3 * life_expectancy,
        yll_method1b   = deaths_method1b * life_expectancy,
        yll_method5    = deaths_method5 * life_expectancy,
        yll_rate_unadjusted = safe_div(deaths_unadjusted, population) * 1e5 * life_expectancy,
        yll_rate_method1    = safe_div(deaths_method1, population) * 1e5 * life_expectancy,
        yll_rate_method2    = safe_div(deaths_method2, population) * 1e5 * life_expectancy,
        yll_rate_method3    = safe_div(deaths_method3, population) * 1e5 * life_expectancy,
        yll_rate_method1b   = safe_div(deaths_method1b, population) * 1e5 * life_expectancy,
        yll_rate_method5    = safe_div(deaths_method5, population) * 1e5 * life_expectancy
      ) %>%
      rename(population_total_mort = population)
  }

  # ---- 10g. Complete dataset (DALYs) ----
  complete <- morb %>%
    full_join(
      mort,
      by = c("county", "Year", "gender", "Age years categorical",
             if (disease_label == "CKD") c("ckd_stage", extra_group) else NULL)
    ) %>%
    mutate(
      # morb and mort each independently compute a population denominator for
      # their strata (from pop_lookup and life_exp respectively, same source
      # data); coalesce so strata present in only one side still get a real
      # population figure instead of NA.
      population_total = coalesce(population_total, population_total_mort)
    ) %>%
    dplyr::select(-population_total_mort) %>%
    mutate(
      across(where(is.numeric), ~ replace_na(.x, 0)),
      dalys_unadjusted = yll_unadjusted + yld_unadjusted,
      dalys_method1    = yll_method1 + yld_method1,
      dalys_method2    = yll_method2 + yld_method2,
      dalys_method3    = yll_method3 + yld_method3,
      dalys_method1b   = yll_method1b + yld_method1b,
      dalys_method5    = yll_method5 + yld_method5,
      daly_rate_unadjusted = yll_rate_unadjusted + yld_unadjusted_rate,
      daly_rate_method1    = yll_rate_method1 + yld_method1_rate,
      daly_rate_method2    = yll_rate_method2 + yld_method2_rate,
      daly_rate_method3    = yll_rate_method3 + yld_method3_rate,
      daly_rate_method1b   = yll_rate_method1b + yld_method1b_rate,
      daly_rate_method5    = yll_rate_method5 + yld_method5_rate
    ) %>%
    filter(!is.na(county)) %>%
    mutate(`Intervention No` = intervention_id)
  
  # ---- 10h. Summary statistics ----
  # Population must come from DISTINCT (county, Year, gender, age) demographic
  # cells, not summed straight off `complete`'s population_total column: that
  # column repeats the same cell's population on every ckd_stage x ckd_modality
  # row sharing the cell (population isn't stage/modality-specific), so a naive
  # sum() double- (or N-times-) counts it whenever a cell has >1 stratum. This
  # only bites CKD subsets that span multiple stages/modalities (e.g.
  # advanced_ckd, dialysis_combined); AKI and single-modality CKD subsets have
  # exactly one row per cell already, so pop_cells is a no-op for those.
  pop_cells <- complete %>%
    distinct(county, Year, gender, `Age years categorical`, population_total)
  pop_total <- sum(pop_cells$population_total, na.rm = TRUE)

  unadj <- compute_method_summary(
    complete, "cases_unadjusted", "deaths_unadjusted",
    "yld_unadjusted", "yll_unadjusted", "dalys_unadjusted",
    "Unadjusted", pop_total, rr_val, morb, mort
  )
  m1s <- compute_method_summary(
    complete, "method1_cases", "deaths_method1",
    "yld_method1", "yll_method1", "dalys_method1",
    "Method 1 (Facility)", pop_total, rr_val, morb, mort
  )
  m1bs <- compute_method_summary(
    complete, "method1b_cases", "deaths_method1b",
    "yld_method1b", "yll_method1b", "dalys_method1b",
    "Method 1b (Level 4-6)", pop_total, rr_val, morb, mort
  )
  m2s <- compute_method_summary(
    complete, "method2_cases", "deaths_method2",
    "yld_method2", "yll_method2", "dalys_method2",
    "Method 2 (Catchment)", pop_total, rr_val, morb, mort
  )
  m3s <- compute_method_summary(
    complete, "method3_cases", "deaths_method3",
    "yld_method3", "yll_method3", "dalys_method3",
    "Method 3 (Bed capacity)", pop_total, rr_val, morb, mort
  )
  m5s <- compute_method_summary(
    complete, "method5_cases", "deaths_method5",
    "yld_method5", "yll_method5", "dalys_method5",
    "Method 5 (MOH 718)", pop_total, rr_val, morb, mort
  )
  
  summary_rows <- bind_rows(
    extract_summary_row(unadj) %>% mutate(Method = "Unadjusted"),
    extract_summary_row(m1s)  %>% mutate(Method = "Method 1 (Facility)"),
    extract_summary_row(m1bs) %>% mutate(Method = "Method 1b (Level 4-6)"),
    extract_summary_row(m2s)  %>% mutate(Method = "Method 2 (Catchment)"),
    extract_summary_row(m3s)  %>% mutate(Method = "Method 3 (Bed capacity)"),
    extract_summary_row(m5s)  %>% mutate(Method = "Method 5 (MOH 718)")
  ) %>%
    mutate(`Intervention No` = intervention_id) %>%
    dplyr::select(`Intervention No`, Method, everything())
  
  # ---- 10i. National summary ----
  # population_total here is deliberately the general (year,gender,age) cell
  # population REPEATED against every stage row (population isn't
  # stage-specific) rather than summed across stages - that's what makes
  # stage-specific prevalence (cases_stage_X / population_total) valid. It
  # must NOT be summed further across stage/modality when rolling up (see
  # pop_cells note above) - annual/county below re-derive population from
  # pop_cells instead of from this column.
  national_pop <- pop_cells %>%
    group_by(Year, gender, `Age years categorical`) %>%
    summarise(population_total = sum(population_total, na.rm = TRUE), .groups = "drop")

  national <- complete %>%
    filter(!is.na(gender), !is.na(`Age years categorical`)) %>%
    group_by(
      Year, gender, `Age years categorical`, !!!syms(stage_col)
    ) %>%
    summarise(
      cases_unadjusted = sum(cases_unadjusted, na.rm = TRUE),
      deaths_unadjusted = sum(deaths_unadjusted, na.rm = TRUE),
      dalys_unadjusted = round(sum(dalys_unadjusted, na.rm = TRUE), 2),
      dalys_method1 = round(sum(dalys_method1, na.rm = TRUE), 2),
      dalys_method2 = round(sum(dalys_method2, na.rm = TRUE), 2),
      dalys_method3 = round(sum(dalys_method3, na.rm = TRUE), 2),
      dalys_method1b = round(sum(dalys_method1b, na.rm = TRUE), 2),
      dalys_method5 = round(sum(dalys_method5, na.rm = TRUE), 2),
      .groups = "drop"
    ) %>%
    left_join(national_pop, by = c("Year", "gender", "Age years categorical")) %>%
    dplyr::select(Year, gender, `Age years categorical`, population_total, everything()) %>%
    mutate(`Intervention No` = intervention_id)

  # ---- 10j. Annual totals ----
  # population re-derived from pop_cells (one row per county/year/gender/age),
  # NOT from national$population_total, which repeats per stage row and would
  # re-introduce the double-counting if summed directly.
  annual_pop <- pop_cells %>%
    group_by(Year) %>%
    summarise(population = sum(population_total, na.rm = TRUE), .groups = "drop")

  annual <- national %>%
    group_by(Year) %>%
    summarise(
      cases = sum(cases_unadjusted),
      deaths = sum(deaths_unadjusted),
      dalys_unadjusted = round(sum(dalys_unadjusted), 2),
      dalys_method1 = round(sum(dalys_method1), 2),
      dalys_method2 = round(sum(dalys_method2), 2),
      dalys_method3 = round(sum(dalys_method3), 2),
      dalys_method1b = round(sum(dalys_method1b), 2),
      dalys_method5 = round(sum(dalys_method5), 2),
      .groups = "drop"
    ) %>%
    left_join(annual_pop, by = "Year") %>%
    dplyr::select(Year, population, everything()) %>%
    mutate(`Intervention No` = intervention_id)

  # ---- 10k. County summary ----
  county_pop <- pop_cells %>%
    group_by(county) %>%
    summarise(Population = sum(population_total, na.rm = TRUE), .groups = "drop")

  county <- complete %>%
    group_by(county) %>%
    summarise(
      Cases = sum(cases_unadjusted, na.rm = TRUE),
      Deaths = sum(deaths_unadjusted, na.rm = TRUE),
      DALYs = round(sum(dalys_unadjusted, na.rm = TRUE), 2),
      .groups = "drop"
    ) %>%
    left_join(county_pop, by = "county") %>%
    dplyr::select(county, Population, everything()) %>%
    arrange(desc(DALYs)) %>%
    mutate(`Intervention No` = intervention_id)
  
  # ---- 10l. Age band (Child <= 12 years) ----
  complete <- complete %>%
    mutate(
      age_numeric = as.numeric(str_extract(`Age years categorical`, "^\\d+"))
    ) %>%
    mutate(
      age_band = ifelse(age_numeric < 13, "Child (<13y)", "Adult (13y and above)")
    )
  
  age_band_summary <- complete %>%
    group_by(age_band) %>%
    summarise(
      Cases = sum(cases_unadjusted, na.rm = TRUE),
      Deaths = sum(deaths_unadjusted, na.rm = TRUE),
      DALYs = round(sum(dalys_unadjusted, na.rm = TRUE), 2),
      .groups = "drop"
    ) %>%
    mutate(`Intervention No` = intervention_id)
  
  # ---- 10m. Age-Modality cross-tabulation (CKD only) ----
  if (disease_label == "CKD") {
    age_modality_summary <- complete %>%
      group_by(age_band, ckd_modality) %>%
      summarise(
        Cases = sum(cases_unadjusted, na.rm = TRUE),
        Deaths = sum(deaths_unadjusted, na.rm = TRUE),
        DALYs = round(sum(dalys_unadjusted, na.rm = TRUE), 2),
        .groups = "drop"
      ) %>%
      mutate(`Intervention No` = intervention_id)
  } else {
    age_modality_summary <- NULL
  }
  
  # ---- 10n. Return results ----
  list(
    complete = complete,
    national = national,
    annual = annual,
    county = county,
    summary = summary_rows,
    age_band = age_band_summary,
    age_modality = age_modality_summary,
    pop_total = pop_total
  )
}

# -----------------------------------------------------------------------------
# 11. Plotting function (generates PNG files per intervention)
# -----------------------------------------------------------------------------
generate_plots <- function(results, out_dir, disease_label, intervention_id) {
  
  # 11a. Time series
  ts_data <- results$annual %>%
    dplyr::select(Year, cases, deaths, dalys_unadjusted) %>%
    pivot_longer(
      cols = c(cases, deaths, dalys_unadjusted),
      names_to = "Metric",
      values_to = "Count"
    ) %>%
    mutate(Metric = case_when(
      Metric == "cases" ~ "Cases",
      Metric == "deaths" ~ "Deaths",
      TRUE ~ "DALYs"
    ))
  
  p1 <- ggplot(ts_data, aes(x = Year, y = Count, color = Metric, group = Metric)) +
    geom_line(size = 1.2) +
    geom_point(size = 2.5) +
    scale_y_continuous(labels = comma) +
    labs(
      title = paste(disease_label, "Burden Trends (Unadjusted)"),
      x = "Year",
      y = "Count"
    ) +
    theme_minimal() +
    theme(legend.position = "bottom")
  
  ggsave(file.path(out_dir, "1_Time_Series.png"), p1, width = 8, height = 5, dpi = 300)
  
  # 11b. Method comparison
  latest <- max(results$annual$Year)
  
  method_comp <- results$annual %>%
    filter(Year == latest) %>%
    dplyr::select(starts_with("dalys")) %>%
    pivot_longer(everything(), names_to = "Method", values_to = "DALYs") %>%
    mutate(Method = str_replace(Method, "dalys_", ""))
  
  p2 <- ggplot(method_comp, aes(x = reorder(Method, -DALYs), y = DALYs, fill = Method)) +
    geom_col() +
    geom_text(aes(label = comma(DALYs)), vjust = -0.3, size = 3) +
    scale_y_continuous(labels = comma) +
    labs(
      title = paste("DALYs by Method (", latest, ")", sep = ""),
      x = "Method",
      y = "DALYs"
    ) +
    theme_minimal() +
    theme(
      legend.position = "none",
      axis.text.x = element_text(angle = 45, hjust = 1)
    )
  
  ggsave(file.path(out_dir, "2_Method_Comparison.png"), p2, width = 8, height = 5, dpi = 300)
  
  # 11c. Age distribution
  age_data <- results$age_band
  
  p3 <- ggplot(age_data, aes(x = age_band, y = Cases, fill = age_band)) +
    geom_col() +
    geom_text(aes(label = comma(Cases)), vjust = -0.3, size = 3.5) +
    scale_y_continuous(labels = comma) +
    labs(
      title = "Age Band Distribution (Child <13y, Adult 13y and above)",
      x = "Age Band",
      y = "Cases"
    ) +
    theme_minimal() +
    theme(legend.position = "none")
  
  ggsave(file.path(out_dir, "3_Age_Distribution.png"), p3, width = 6, height = 5, dpi = 300)
  
  # 11d. Modality pie (CKD only)
  if (disease_label == "CKD") {
    mod_data <- results$complete %>%
      distinct(ckd_modality, .keep_all = TRUE) %>%
      group_by(ckd_modality) %>%
      summarise(Cases = sum(cases_unadjusted, na.rm = TRUE), .groups = "drop") %>%
      mutate(Percentage = Cases / sum(Cases) * 100)
    
    if (nrow(mod_data) > 1) {
      p4 <- ggplot(mod_data, aes(x = "", y = Percentage, fill = ckd_modality)) +
        geom_bar(stat = "identity", width = 1) +
        coord_polar(theta = "y") +
        geom_text(
          aes(label = paste0(round(Percentage, 1), "%")),
          position = position_stack(vjust = 0.5),
          size = 3.5
        ) +
        labs(
          title = paste("Modality Distribution –", intervention_id),
          fill = "Modality"
        ) +
        theme_void() +
        theme(legend.position = "bottom")
      
      ggsave(file.path(out_dir, "4_Modality_Pie.png"), p4, width = 7, height = 7, dpi = 300)
    }
  }
  
  # 11e. Age-Modality stacked bar (CKD only)
  if (disease_label == "CKD" && !is.null(results$age_modality)) {
    am_data <- results$age_modality %>%
      filter(!is.na(ckd_modality))
    if (nrow(am_data) > 0) {
      p5 <- ggplot(am_data, aes(x = age_band, y = Cases, fill = ckd_modality)) +
        geom_col(position = "stack") +
        geom_text(
          aes(label = comma(Cases)),
          position = position_stack(vjust = 0.5),
          size = 3
        ) +
        scale_y_continuous(labels = comma) +
        labs(
          title = paste("Modality Distribution by Age Band –", intervention_id),
          x = "Age Band",
          y = "Cases",
          fill = "Modality"
        ) +
        theme_minimal() +
        theme(legend.position = "bottom")
      ggsave(file.path(out_dir, "5_Age_Modality_Bars.png"), p5, width = 7, height = 5, dpi = 300)
    }
  }
  
  # 11f. Combined overview
  plot_list <- list(p1, p2, p3)
  if (exists("p4")) plot_list <- c(plot_list, list(p4))
  if (exists("p5")) plot_list <- c(plot_list, list(p5))
  
  n_cols <- if (length(plot_list) >= 4) 2 else 1
  n_rows <- ceiling(length(plot_list) / n_cols)
  
  combined <- wrap_plots(plot_list, ncol = n_cols) +
    plot_annotation(
      title = paste(disease_label, "Overview"),
      subtitle = paste("Intervention:", intervention_id)
    )
  
  ggsave(
    file.path(out_dir, "Combined_Overview.png"),
    combined,
    width = n_cols * 7,
    height = n_rows * 5,
    dpi = 300
  )
}

# -----------------------------------------------------------------------------
# 12. Main execution: loop over all interventions
# -----------------------------------------------------------------------------

base_out <- file.path("Outputs", "Interventions")
if (!dir.exists(base_out)) dir.create(base_out, recursive = TRUE)

# ---- Excel writer helper ----
header_style <- createStyle(
  fgFill = "#1A3C5E",
  fontColour = "#FFFFFF",
  textDecoration = "bold",
  halign = "center",
  valign = "center",
  border = "Bottom",
  fontSize = 11,
  fontName = "Calibri",
  wrapText = TRUE
)

write_sheet <- function(wb, sheet_name, data_df) {
  addWorksheet(wb, sheetName = sheet_name, gridLines = FALSE)
  writeDataTable(
    wb,
    sheet = sheet_name,
    x = data_df,
    startRow = 1,
    tableStyle = "TableStyleMedium2",
    headerStyle = header_style,
    withFilter = TRUE,
    bandedRows = TRUE
  )
  setColWidths(wb, sheet_name, cols = seq_along(names(data_df)), widths = "auto")
  freezePane(wb, sheet_name, firstRow = TRUE)
}

# ---- AKI ----
cat("\nProcessing AKI intervention:", AKI_INTERVENTION_ID, "\n")

aki_results <- run_burden_analysis(
  df = aki_raw,
  disease_label = "AKI",
  intervention_id = AKI_INTERVENTION_ID,
  dw_value = DISEASE_CONFIG$aki$dw,
  rr_value = DISEASE_CONFIG$aki$rr,
  stage_col = NULL
)

out_dir <- file.path(base_out, AKI_INTERVENTION_ID)
if (!dir.exists(out_dir)) dir.create(out_dir, recursive = TRUE)
plots_dir <- file.path(out_dir, "Plots")
if (!dir.exists(plots_dir)) dir.create(plots_dir, recursive = TRUE)

generate_plots(aki_results, plots_dir, "Acute Kidney Injury", AKI_INTERVENTION_ID)

# Save AKI Excel workbook
wb <- createWorkbook()
write_sheet(wb, "Complete", aki_results$complete)
write_sheet(wb, "National", aki_results$national)
write_sheet(wb, "Annual", aki_results$annual)
write_sheet(wb, "County", aki_results$county)
write_sheet(wb, "Summary_by_Method", aki_results$summary)
write_sheet(wb, "Age_Band", aki_results$age_band)

# ---- Target Population sheet for AKI ----
target_pop_aki <- aki_results$annual %>%
  dplyr::select(Year, population, cases) %>%
  dplyr::rename(population_denominator = population, estimated_cases_unadjusted = cases) %>%
  mutate(Year = as.character(Year)) %>%
  bind_rows(
    tibble(Year = "Mean (2022-2025)",
           population_denominator = round(mean(aki_results$annual$population, na.rm = TRUE), 0),
           estimated_cases_unadjusted = round(mean(aki_results$annual$cases, na.rm = TRUE), 0)),
    tibble(Year = "Total (2022-2025)",
           population_denominator = round(sum(aki_results$annual$population, na.rm = TRUE), 0),
           estimated_cases_unadjusted = round(sum(aki_results$annual$cases, na.rm = TRUE), 0))
  ) %>%
  mutate(population_denominator = as.integer(population_denominator),
         estimated_cases_unadjusted = as.integer(estimated_cases_unadjusted))
write_sheet(wb, "Population_Denominator", target_pop_aki)

metadata <- tibble(
  Parameter = c("Disease", "ICD-11", "Intervention ID", "Package", "Services Covered",
                "Time Period", "Age Definition", "Target Population Source"),
  Value = c(
    "Acute Kidney Injury",
    "GB60",
    AKI_INTERVENTION_ID,
    INTERVENTION_INFO[[AKI_INTERVENTION_ID]]$package,
    paste(INTERVENTION_INFO[[AKI_INTERVENTION_ID]]$services, collapse = "; "),
    paste(2022, "-", 2025),
    "Child <13y, Adult 13y and above",
    "Population_Denominator sheet reports the rate denominator (catchment/reference population) alongside the raw unadjusted case count -- it is NOT a patient/procedure count. For adjusted case estimates by method (Unadjusted, M1-M5), see the Summary_by_Method and Annual sheets."
  )
)
write_sheet(wb, "Metadata", metadata)

saveWorkbook(wb, file = file.path(out_dir, paste0(AKI_INTERVENTION_ID, "_Burden.xlsx")), overwrite = TRUE)
cat("✅ AKI output saved to", out_dir, "\n")

# ---- CKD loop ----
for (int_id in CKD_INTERVENTION_IDS) {
  cat("\nProcessing CKD intervention:", int_id, "\n")
  
  subset_name <- intervention_subset[[int_id]]
  if (is.null(subset_name)) {
    warning("No subset defined for ", int_id, " – using all CKD.")
    df_subset <- ckd_with_stage
  } else if (int_id == "INTERV-2025-11-05-0002") {
    df_subset <- dialysis_combined_filter(ckd_with_stage)
  } else {
    df_subset <- cascade_filters[[subset_name]](ckd_with_stage)
  }
  
  cat("   Subset rows:", nrow(df_subset), "\n")
  
  results <- run_burden_analysis(
    df = df_subset,
    disease_label = "CKD",
    intervention_id = int_id,
    rr_value = DISEASE_CONFIG$ckd$rr,
    stage_col = "ckd_stage",
    extra_group = "ckd_modality"
  )
  
  out_dir <- file.path(base_out, int_id)
  if (!dir.exists(out_dir)) dir.create(out_dir, recursive = TRUE)
  plots_dir <- file.path(out_dir, "Plots")
  if (!dir.exists(plots_dir)) dir.create(plots_dir, recursive = TRUE)
  
  generate_plots(results, plots_dir, "Chronic Kidney Disease", int_id)
  
  # Save Excel workbook
  wb <- createWorkbook()
  write_sheet(wb, "Complete", results$complete)
  write_sheet(wb, "National", results$national)
  write_sheet(wb, "Annual", results$annual)
  write_sheet(wb, "County", results$county)
  write_sheet(wb, "Summary_by_Method", results$summary)
  write_sheet(wb, "Age_Band", results$age_band)
  if (!is.null(results$age_modality)) {
    write_sheet(wb, "Age_Modality", results$age_modality)
  }
  
  # ---- Target Population sheet for CKD ----
  target_pop_ckd <- results$annual %>%
    dplyr::select(Year, population, cases) %>%
    dplyr::rename(population_denominator = population, estimated_cases_unadjusted = cases) %>%
    mutate(Year = as.character(Year)) %>%
    bind_rows(
      tibble(Year = "Mean (2022-2025)",
             population_denominator = round(mean(results$annual$population, na.rm = TRUE), 0),
             estimated_cases_unadjusted = round(mean(results$annual$cases, na.rm = TRUE), 0)),
      tibble(Year = "Total (2022-2025)",
             population_denominator = round(sum(results$annual$population, na.rm = TRUE), 0),
             estimated_cases_unadjusted = round(sum(results$annual$cases, na.rm = TRUE), 0))
    ) %>%
    mutate(population_denominator = as.integer(population_denominator),
           estimated_cases_unadjusted = as.integer(estimated_cases_unadjusted))
  write_sheet(wb, "Population_Denominator", target_pop_ckd)
  
  metadata <- tibble(
    Parameter = c("Disease", "ICD-11", "Intervention ID", "Package", "Services Covered",
                  "Time Period", "Age Definition", "Cascade Subset", "Target Population Source"),
    Value = c(
      "Chronic Kidney Disease",
      "GB61 / QB63.0",
      int_id,
      INTERVENTION_INFO[[int_id]]$package,
      paste(INTERVENTION_INFO[[int_id]]$services, collapse = "; "),
      paste(2022, "-", 2025),
      "Child <13y, Adult 13y and above",
      subset_name,
      "Population_Denominator sheet reports the rate denominator (catchment/reference population) alongside the raw unadjusted case count -- it is NOT a patient/procedure count. For adjusted case estimates by method (Unadjusted, M1-M5), see the Summary_by_Method and Annual sheets."
    )
  )
  write_sheet(wb, "Metadata", metadata)
  
  saveWorkbook(wb, file = file.path(out_dir, paste0(int_id, "_Burden.xlsx")), overwrite = TRUE)
  cat("✅ CKD output saved to", out_dir, "\n")
}

cat("\n", rep("=", 80), "\n", sep = "")
cat("All interventions processed. Outputs are in:", normalizePath(base_out), "\n")
cat(rep("=", 80), "\n", sep = "")