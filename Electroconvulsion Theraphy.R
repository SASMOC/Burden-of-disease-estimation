# =============================================================================
# INTERV-2026-03-25-0005 BURDEN OF DISEASE ANALYSIS - COMPLETE IMPLEMENTATION _Electroconvulsion Theraphy
# =============================================================================
# DISEASE: Electroconvulsion Theraphy
# ICD-11: "6a70,6a70.4,6a71,6a71.4,6a72,6a73,6a7y,6a7z6a80.4,6a80.5,6a21,6a20,6a40,6a41,6a60,6a61,6a62,6a6y,6a67"
# DISABILITY WEIGHT:  0.658
# RR FOR MORTALITY:  2.8(GBD 2019)
# DATA SOURCE: DHIS2 M&M Tracker only
# METHODS: M0 (Unadjusted), M1 (Facility), M2 (Catchment), M3 (Bed Capacity),
#          M1b (Level 4-6), M5 (MOH 718)
# =============================================================================
# -----------------------------------------------------------------------------
# 0. ENVIRONMENT SETUP & DEPENDENCIES
# -----------------------------------------------------------------------------
rm(list = ls())
gc()
Sys.setenv('R_MAX_VSIZE' = 64000000000)

required_packages <- c(
  "tidyverse", "openxlsx", "lubridate", "janitor",
  "scales", "knitr", "kableExtra", "ggplot2", "patchwork",
  "stringr", "here", "data.table", "readxl", "readr"
)
for (pkg in required_packages) {
  if (!require(pkg, character.only = TRUE)) {
    install.packages(pkg, dependencies = TRUE)
    library(pkg, character.only = TRUE)
  }
}

options(scipen = 999, digits = 4, stringsAsFactors = FALSE, width = 120)
# -----------------------------------------------------------------------------
# 1. SOURCE MASTER CLEANING PIPELINE
# -----------------------------------------------------------------------------
source("master_cleaning.R")


# -----------------------------------------------------------------------------
# 2. DISEASE-SPECIFIC CONSTANTS
# -----------------------------------------------------------------------------
DISEASE_CONFIG <- list(
  code_pattern = "6a7",
  label = "Electroconvulsion Theraphy",
  intervention = "Electroconvulsion Theraphy",
  icd11        = "6a7",
  dw           = 0.658, 
  rr           = 2.8,
  year_start   = 2022,
  year_end     = 2025,
  dw_source    = "GBD 2021",
  rr_source    = "GBD 2021",
  methods      = c("Unadjusted", "M1_Facility", "M2_Catchment",
                   "M3_BedCapacity", "M1b_Level5-6", "M5_MOH718")
)

OUTPUT_CONFIG <- list(
  dir        = "Outputs",
  prefix     = "Electroconvulsion Theraphys",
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

compute_asr <- function(data, event_col, pop_col, age_col) {
  data %>%
    filter(!is.na(.data[[age_col]]), !is.na(.data[[pop_col]]), .data[[pop_col]] > 0) %>%
    mutate(
      std_weight    = safe_div(.data[[pop_col]], sum(.data[[pop_col]], na.rm = TRUE)),
      age_spec_rate = safe_div(.data[[event_col]], .data[[pop_col]]) * 1e5,
      weighted_rate = age_spec_rate * std_weight
    ) %>%
    summarise(asr = sum(weighted_rate, na.rm = TRUE)) %>%
    pull(asr)
}

fmt_n <- function(x) formatC(round(x, 0), format = "f", digits = 0, big.mark = ",")
fmt_r <- function(x) formatC(round(x, 2), format = "f", digits = 2)
fmt_p <- function(x) paste0(formatC(round(x, 2), format = "f", digits = 2), "%")
fmt_ci   <- function(est, lo, hi, fmt = fmt_r) paste0(fmt(est), " (", fmt(lo), " - ", fmt(hi), ")")
fmt_ci_p <- function(est, lo, hi) paste0(fmt_p(est), " (", fmt_p(lo), " - ", fmt_p(hi), ")")
fmt_ci_n <- function(est, lo, hi) paste0(fmt_n(est), " (", fmt_n(lo), " - ", fmt_n(hi), ")")

# -----------------------------------------------------------------------------
# 4. POPULATION LOOKUP
# -----------------------------------------------------------------------------

population1 <- population %>%
  group_by(county, year_le, age_group, sex) %>%
  summarise(
    pop = sum(population, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(county = case_when(county == "Elgeyo-\n Marakwet" ~ "Elgeyo Marakwet", TRUE ~ county)) %>%
  ungroup() %>%
  filter(year_le >= 2022 & year_le <= 2025) 

STRATA_KEYS <- c("county", "Year", "gender", "Age years categorical", "M&MCCoD  Reporting Mode")
POP_KEYS <- c("county", "Year" = "year_le", "Age years categorical" = "age_group", "gender" = "sex")


# -----------------------------------------------------------------------------
# 5. DATA PREPARATION - ECT_Theraphy
# -----------------------------------------------------------------------------

# Define clean_county
clean_county <- function(x) {
  x %>%
    stringr::str_replace_all("['’]", "") %>%
    stringr::str_trim() %>%
    stringr::str_to_title() %>%
    # Handle special cases
    stringr::str_replace_all("Elgeyo Marakwet", "Elgeyo-Marakwet") %>%
    stringr::str_replace_all("Trans Nzoia", "Trans-Nzoia") %>%
    stringr::str_replace_all("Tharaka Nithi", "Tharaka-Nithi") %>%
    stringr::str_replace_all("Taita Taveta", "Taita-Taveta")
}

# Prepare base data
df_dfs <- dfs_df %>%
  mutate(
    number = 1,
    `Organisation unit code` = as.character(`Organisation unit code`),
    `M&MCCoD  Reporting Mode` = case_when(
      `M&MCCoD  Reporting Mode` %in% c("Mortality", "Bid", "Unknown") ~ "Mortality",
      TRUE ~ `M&MCCoD  Reporting Mode`
    )
  )
###############
# ==========================================================================
# STEP 1 — FETCH + COERCE
# ==========================================================================
dw <- fread("https://warehouse.cema.africa/api/v2/dataset/gbd-disability-weights/YYSaORHH384?fmt=csv") %>%
  janitor::clean_names()

DW_FALLBACK_YEAR <- 2023L

dw_all <- as_tibble(dw) %>%
  mutate(across(c(mean, lower, upper), as.numeric),
         year = as.integer(year))

# ==========================================================================
# STEP 2 — EXACT EXTRACTION (using confirmed real sequela_name strings)
# ==========================================================================
extract_exact_dw <- function(data, exact_name, year_pref = DW_FALLBACK_YEAR) {
  data %>%
    filter(sequela_name == exact_name) %>%
    arrange(desc(year == year_pref), desc(year)) %>%
    slice(1) %>%
    pull(mean)
}

dw_schizophrenia_acute    <- extract_exact_dw(dw_all, "Schizophrenia acute state")
dw_schizophrenia_residual <- extract_exact_dw(dw_all, "Schizophrenia residual state")

dw_depression_mild        <- extract_exact_dw(dw_all, "Mild major depressive disorder")
dw_depression_moderate    <- extract_exact_dw(dw_all, "Moderate major depressive disorder")
dw_depression_severe      <- extract_exact_dw(dw_all, "Severe major depressive disorder")
dw_depression_remission   <- extract_exact_dw(dw_all, "Major depressive disorder, currently without symptoms")

dw_bipolar_manic          <- extract_exact_dw(dw_all, "Bipolar disorder manic state")
dw_bipolar_depressive     <- extract_exact_dw(dw_all, "Bipolar disorder depressive state")
dw_bipolar_residual       <- extract_exact_dw(dw_all, "Bipolar disorder residual state")

dw_dysthymia_symptomatic  <- extract_exact_dw(dw_all, "Symptomatic dysthymia")
dw_dysthymia_remission    <- extract_exact_dw(dw_all, "Dysthymia, currently without symptoms")

# ----- CONFIRMED NOT IN DATASET — manual placeholders, flagged explicitly -----
dw_catatonia       <- 0.1156   # NOT GBD-sourced. No "catatonia" sequela exists in this dataset.
dw_cyclothymic     <- 0.145    # NOT GBD-sourced. No "cyclothymic" sequela exists. Using mild-depression
# weight as nearest clinical proxy — flag for review.
dw_mixed_dep_anx   <- 0.133    # NOT GBD-sourced. No "mixed anxiety and depressive" sequela exists.
# Placeholder based on moderate-anxiety-adjacent severity — flag for review.

cat("\n=== DW Extraction Verification ===\n")
verification <- tibble(
  variable = c("dw_schizophrenia_acute","dw_schizophrenia_residual",
               "dw_depression_mild","dw_depression_moderate","dw_depression_severe","dw_depression_remission",
               "dw_bipolar_manic","dw_bipolar_depressive","dw_bipolar_residual",
               "dw_dysthymia_symptomatic","dw_dysthymia_remission",
               "dw_catatonia","dw_cyclothymic","dw_mixed_dep_anx"),
  value = c(dw_schizophrenia_acute, dw_schizophrenia_residual,
            dw_depression_mild, dw_depression_moderate, dw_depression_severe, dw_depression_remission,
            dw_bipolar_manic, dw_bipolar_depressive, dw_bipolar_residual,
            dw_dysthymia_symptomatic, dw_dysthymia_remission,
            dw_catatonia, dw_cyclothymic, dw_mixed_dep_anx),
  source = c(rep("GBD dataset", 11), rep("MANUAL PLACEHOLDER — not in dataset", 3))
)
print(verification, n = 20)

# ==========================================================================
# STEP 3 — ECT_Raw PIPELINE
# ==========================================================================
ECT_Raw <- df_dfs %>% 
  filter(grepl("6a70|6a70.4|6a71|6a71.4|6a72|6a73|6a7y|6a7z|6a80.4|6a80.5|6a21|6a20|6a40|6a41|6a60|6a61|6a62|6a6y|6a6z|6a80.3", 
               Final_Code, ignore.case = TRUE)) %>% 
  mutate(
    `Organisation unit code` = as.character(`Organisation unit code`),
    
    icd_category = case_when(
      grepl("6a70.4", Final_Code, ignore.case = TRUE) ~ "Depressive disorder, current episode severe",
      grepl("6a70", Final_Code, ignore.case = TRUE)   ~ "Single episode depressive disorder",
      grepl("6a71.4", Final_Code, ignore.case = TRUE) ~ "Recurrent depressive disorder, current episode severe",
      grepl("6a71", Final_Code, ignore.case = TRUE)   ~ "Recurrent depressive disorder",
      grepl("6a72", Final_Code, ignore.case = TRUE)   ~ "Dysthymic disorder",
      grepl("6a73", Final_Code, ignore.case = TRUE)   ~ "Mixed depressive and anxiety disorder",
      grepl("6a7y", Final_Code, ignore.case = TRUE)   ~ "Other specified depressive disorders",
      grepl("6a7z", Final_Code, ignore.case = TRUE)   ~ "Depressive disorders, unspecified",
      grepl("6a60", Final_Code, ignore.case = TRUE)   ~ "Bipolar type I disorder",
      grepl("6a61", Final_Code, ignore.case = TRUE)   ~ "Bipolar type II disorder",
      grepl("6a62", Final_Code, ignore.case = TRUE)   ~ "Cyclothymic disorder",
      grepl("6a6y", Final_Code, ignore.case = TRUE)   ~ "Other specified bipolar or related disorders",
      grepl("6a6z", Final_Code, ignore.case = TRUE)   ~ "Bipolar or related disorders, unspecified",
      grepl("6a80.3", Final_Code, ignore.case = TRUE) ~ "Current depressive episode with melancholia",
      grepl("6a80.4", Final_Code, ignore.case = TRUE) ~ "Seasonal pattern of mood episode onset",
      grepl("6a80.5", Final_Code, ignore.case = TRUE) ~ "Rapid cycling",
      grepl("6a21", Final_Code, ignore.case = TRUE)   ~ "Schizoaffective disorder",
      grepl("6a20", Final_Code, ignore.case = TRUE)   ~ "Schizophrenia",
      grepl("6a40", Final_Code, ignore.case = TRUE)   ~ "Catatonia associated with another mental disorder",
      grepl("6a41", Final_Code, ignore.case = TRUE)   ~ "Catatonia induced by substances or medications",
      TRUE ~ NA_character_
    ),
    
    `M&MCCoD  Reporting Mode` = case_when(
      `M&MCCoD  Reporting Mode` %in% c("Mortality", "Bid", "Unknown") ~ "Mortality",
      TRUE ~ `M&MCCoD  Reporting Mode`
    )
  ) %>%
  left_join(
    facilities_df %>% 
      mutate(keph_level_name = case_when(code == 13939 ~ "Level 6", TRUE ~ keph_level_name)),
    by = c("Organisation unit code" = "code")
  ) %>%
  filter(Year >= DISEASE_CONFIG$year_start, Year <= DISEASE_CONFIG$year_end) %>%
  mutate(
    dw = case_when(
      # ----- SCHIZOPHRENIA -----
      str_detect(Final_Code, "6a20")     ~ dw_schizophrenia_acute,
      str_detect(Final_Code, "6a21")     ~ dw_schizophrenia_acute,
      
      # ----- DEPRESSION: severe sub-codes checked before parent codes -----
      str_detect(Final_Code, "6a70\\.4") ~ dw_depression_severe,
      str_detect(Final_Code, "6a71\\.4") ~ dw_depression_severe,
      str_detect(Final_Code, "6a70")     ~ dw_depression_moderate,   # per decision: default to moderate
      str_detect(Final_Code, "6a71")     ~ dw_depression_moderate,   # per decision: default to moderate
      str_detect(Final_Code, "6a7z")     ~ dw_depression_moderate,
      str_detect(Final_Code, "6a7y")     ~ dw_depression_moderate,
      
      # ----- DYSTHYMIA -----
      str_detect(Final_Code, "6a72")     ~ dw_dysthymia_symptomatic,
      
      # ----- MIXED DEPRESSIVE/ANXIETY (not in GBD dataset) -----
      str_detect(Final_Code, "6a73")     ~ dw_mixed_dep_anx,
      
      # ----- BIPOLAR: all mapped to manic state per decision (flagged as likely overstatement) -----
      str_detect(Final_Code, "6a60")     ~ dw_bipolar_manic,
      str_detect(Final_Code, "6a61")     ~ dw_bipolar_manic,
      str_detect(Final_Code, "6a6y")     ~ dw_bipolar_manic,
      str_detect(Final_Code, "6a6z")     ~ dw_bipolar_manic,
      
      # ----- CYCLOTHYMIC (not in GBD dataset) -----
      str_detect(Final_Code, "6a62")     ~ dw_cyclothymic,
      
      # ----- MOOD EPISODE SPECIFIERS -----
      str_detect(Final_Code, "6a80\\.4") ~ dw_depression_moderate,
      str_detect(Final_Code, "6a80\\.5") ~ dw_depression_severe,
      
      # ----- CATATONIA (not in GBD dataset) -----
      str_detect(Final_Code, "6a40")     ~ dw_catatonia,
      str_detect(Final_Code, "6a41")     ~ dw_catatonia,
      
      TRUE ~ NA_real_
    ),
    county = clean_county(county)
  ) %>%
  mutate(yld = number * dw)

# ==========================================================================
# STEP 4 — VALIDATION
# ==========================================================================
cat("\nDisability Weight Distribution by ICD Category:\n")
ECT_Raw %>%
  group_by(Level6) %>%
  summarise(n = n(), mean_dw = mean(dw, na.rm = TRUE),
            min_dw = min(dw, na.rm = TRUE), max_dw = max(dw, na.rm = TRUE), .groups = "drop") %>%View(
              
            )
  print(n = 20)

cat("\nRecords with missing DW:\n")
ECT_Raw %>% filter(is.na(dw)) %>% count(icd_category) %>% print()

# -----------------------------------------------------------------------------
# 6. KHIS AGGREGATE DATA TRIANGULATION
# -----------------------------------------------------------------------------


## County summary
ECT_cases <- ECT_Raw %>%
  count(Year, county, gender, `Age years categorical`,
        `M&MCCoD  Reporting Mode`, Level5, dw) %>%
  ungroup() %>%
  arrange(`M&MCCoD  Reporting Mode`)

#------------------------------------------------------------------------------
# County totals (used only for KHIS reporting comparison)
#------------------------------------------------------------------------------
county_totals <- ECT_cases %>%
  group_by(Year, county) %>%
  summarise(Tracker_Total_County = sum(n), .groups = "drop")

###==============khis aggregate
cat("\n[3] Loading KHIS aggregate data for triangulation...\n")

# -----------------------------------------------------------------------------
# 6a. LOAD REPORTING RATES (MOH 711 / Mental Health / MOH 750/MOH 744)
# -----------------------------------------------------------------------------
report_rate_raw <- read_csv('Reporting rates 711,Mental health and MOH 750.csv')


  moh_744_rate <- read_csv("moh_744_rate.csv")|>
    rename(rate=reporting_rate)|>
    mutate(
      dataname="rate_moh744"
    )

report_rate <- report_rate_raw %>%
  # wide (2017..2026) -> long
  pivot_longer(
    cols = matches("^20[0-9]{2}$"),
    names_to  = "year",
    values_to = "rate"
  ) %>%
  mutate(
    year = as.numeric(year),
    county = clean_county(county),
    dataname = case_when(
      str_detect(dataname, "Mental Health") ~ "rate_mental_health",
      str_detect(dataname, "MOH 711")       ~ "rate_moh711",
      str_detect(dataname, "MOH 750")       ~ "rate_moh750",
      TRUE ~ NA_character_
    )
  )
# %>%
#   filter(!is.na(dataname), year >= DISEASE_CONFIG$year_start, year <= DISEASE_CONFIG$year_end) %>%
#   pivot_wider(
#     id_cols = c(county, year),
#     names_from = dataname,
#     values_from = rate
#   ) %>%
#   dplyr::select(county, year, rate_mental_health)   # keep only what's needed downstream


rates<-bind_rows(report_rate, moh_744_rate
  
)

## Electroconvulsive disorders Therapy data 
population_denominator <- readr::read_csv("ECT_data_KHIS_aggregate.csv")|>
  dplyr::select(
    -periodname, -periodcode, -organisationunitid, -orgunitlevel1, -orgunitlevel2,-organisationunitcode
  )|>
  rename(
    county=organisationunitname,
    Year=periodid
  )|>
  mutate(
    county=gsub(
      " County","",
      county
    ),
    county=case_when(county=="Muranga"~"Murang'a",TRUE~county)
  )


View(population_denominator)


denominator <- population_denominator %>%
  filter(between(Year,2022,2025)) |>
  mutate(
    bipolar=case_when(
      is.na(`Mental_Bipolar disorders`)~coalesce(
        `MOH 711 Rev 2020_Bipolar Disorders`,0
      )+
        coalesce(
          `MOH 744 Bipolar Mood Disorder`,0
        )+
      coalesce(
        `Mental_Bipolar disorders_New Visit`,0
          
      )+
        coalesce(
          `Mental_Bipolar disorders_Revisit...39`,0
        )+
        coalesce(
          `Mental_Bipolar disorders_Revisit...38`,0
        ),
      TRUE~`Mental_Bipolar disorders`
    ),
    schizophrenia=case_when(
      is.na(`Mental_Schizophrenia spectrum disorders_1`)~
       
        coalesce(`Mental_Schizophrenia spectrum disorders_New`,0)+
        coalesce(`Mental_Schizophrenia spectrum disorders_Revisit...29`,0)+
        coalesce(
          `Mental_Schizophrenia spectrum disorders_Revisit...30`,0
        )|
        coalesce(`Schizophrenia New Cases`,0

        )+
        coalesce(
          `MOH 711 Rev 2020-Schizophrenia and Pyschotic Disorder`,0
        )+
        coalesce(
          `Schizophrenia Old Cases`,0
        ), 
      TRUE~`Mental_Schizophrenia spectrum disorders_1`
    ),
    
    Depressive=case_when(
      is.na(`Mental_Depressive disorders`)~
        coalesce(
          `Mental_Depressive disorders_New`,0
        )+
        coalesce(
          `Mental_Depressive disorders_Revisit...12`,0
        )+
        coalesce(
          `Mental_Depressive disorders_New Visits`,0
        )+
        coalesce(
          `Mental_Depressive disorders_Revisit...13`,0
        ),
      TRUE~`Mental_Depressive disorders`
    ),
    anxiety=case_when(
      is.na(
        `Mental_Anxiety disorders`
      )~
        coalesce(
          `MOH 744 Anxiety Disorder`,0
        )+
        coalesce(
          `Mental_Anxiety disorders_New`,0
          )+
       coalesce(
         `Mental_Anxiety disorders_New Visit_Male`,0
       ) +
        
        coalesce(
          `Mental_Anxiety disorders_Revisit...22`,0
        )+
        coalesce(
          `Mental_Anxiety disorders_Revisit...23`,0
        ),
      TRUE~`Mental_Anxiety disorders`
    ),
    psychotic=case_when(
      is.na(
        `Mental_Other Psychotic disorders_1`
      )~
        coalesce(`Mental_Other Psychotic disorders_New Visit`,0)+
        coalesce(`Mental_Other Psychotic disorders_New`,0)+
        coalesce(`Mental_Other Psychotic disorders_Revisit`,0),
      TRUE~  `Mental_Other Psychotic disorders_1`
    ),
    ECT_cases= psychotic+ anxiety+  Depressive+schizophrenia+bipolar
      
  )
View(denominator)

## We can adjust by reporting rates for moh 744 ()


## 

khis_agg <- denominator|>
  left_join(
    rates|>
      pivot_wider(
        names_from = dataname,
        values_from = rate
      )
      ,
    by=c(
      "county","Year"="year"
    )
  )
fwrite(rates,"reporting_rates.csv")
#------------------------------------------------------------------------------
# Create ONE unique KHIS row per county-year
#------------------------------------------------------------------------------

ECT_data_unique <- county_totals %>%
  dplyr::left_join(khis_agg, by = c("county", "Year" = "year")) %>%
  dplyr::mutate(
    alcohol_pop = as.numeric(alcohol_pop),
    multiplying_factor = safe_div(alcohol_pop, Tracker_Total_County)
  ) %>%
  dplyr::select(Year, county, alcohol_pop, adjusted_khis_cases, Tracker_Total_County, multiplying_factor)

mtd0_est <- ECT_cases %>%
  dplyr::mutate(
    total = sum(n),
    proportion = safe_div(n, total),
    .by = c(Year, county)
  ) %>%
  dplyr::ungroup() %>%
  dplyr::left_join(ECT_data_unique, by = c("county", "Year")) %>%
  dplyr::mutate(estimated_cases = round(alcohol_pop * proportion, 0)) %>%
  dplyr::select(
    Year, county, gender, `Age years categorical`,
    `M&MCCoD  Reporting Mode`, Level5, dw,
    KHIS_Tracker = n, KHIS_Aggregate = alcohol_pop,
    multiplying_factor, estimated_cases
  ) %>%
  dplyr::mutate(multiplying_factor = round(multiplying_factor, 2))

mtd0_est %>% dplyr::summarise(matched = sum(!is.na(KHIS_Aggregate)), total = n())

cat("   KHIS triangulation complete\n")

#------------------------------------------------------------------------------
# KHIS reporting diagnostic
#------------------------------------------------------------------------------

khis_reporting_diagnostic <- ECT_data_unique %>%
  group_by(Year) %>%
  summarise(
    KHIS_Total = sum(alcohol_pop, na.rm = TRUE),
    Tracker_Total = sum(Tracker_Total_County, na.rm = TRUE),
    Ratio = round(
      safe_div(KHIS_Total, Tracker_Total),
      2
    ),
    .groups = "drop"
  )

cat("\n[3b] KHIS reporting-completeness diagnostic:\n")
print(khis_reporting_diagnostic)
# -----------------------------------------------------------------------------
# 7. CASE ESTIMATION METHODS
# -----------------------------------------------------------------------------
cat("\n[6] Computing case estimates using all methods...\n")

aggregate_cases_pop <- function(df) {
  df %>%
    group_by(county, Year, gender, keph_level_name, Level5,dw,
             `Age years categorical`, `M&MCCoD  Reporting Mode`) %>%
    summarise(cases = sum(number), .groups = "drop") %>%
    mutate(
      `M&MCCoD  Reporting Mode` = case_when(
        `M&MCCoD  Reporting Mode` %in% c("Mortality", "Bid", "Unknown") ~ "Mortality",
        TRUE ~ `M&MCCoD  Reporting Mode`
      )
    )
}

mtd1 <- ECT_Raw %>%
  aggregate_cases_pop() %>%
  left_join(weightings %>% dplyr::select(county, `Keph level`, weights_by_facility),
            by = c("county", "keph_level_name" = "Keph level")) %>%
  mutate(cases_weighted = round(safe_div(cases, weights_by_facility), 0)) %>%
  group_by(county, gender, `Age years categorical`, Year, `M&MCCoD  Reporting Mode`, Level5,dw) %>%
  summarise(cases_total = sum(cases, na.rm = TRUE), estimated_cases_total = sum(cases_weighted, na.rm = TRUE), .groups = "drop") %>%
  left_join(khis_agg|>
              dplyr::mutate(year =as.numeric(year)),
            by = c("Year" = "year", "county"))


mtd2 <- ECT_Raw %>%
  aggregate_cases_pop() %>%
  left_join(weightings %>% dplyr::select(county, `Keph level`, weight_by_catchment_pop) %>% filter(!is.na(weight_by_catchment_pop)),
            by = c("county", "keph_level_name" = "Keph level")) %>%
  mutate(cases_weighted = round(safe_div(cases, weight_by_catchment_pop), 0)) %>%
  group_by(county, gender, `Age years categorical`, Year, `M&MCCoD  Reporting Mode`, Level5,dw) %>%
  summarise(cases_total = sum(cases, na.rm = TRUE), estimated_cases_total = sum(cases_weighted, na.rm = TRUE), .groups = "drop") %>%
  left_join(khis_agg|>
              dplyr::mutate(year =as.numeric(year)),
            by = c("Year" = "year", "county"))

mtd3 <- ECT_Raw %>%
  aggregate_cases_pop() %>%
  left_join(weightings %>% dplyr::select(county, weght_by_bedcapacity) %>% filter(!is.na(weght_by_bedcapacity)), by = "county") %>%
  mutate(cases_weighted = round(safe_div(cases, weght_by_bedcapacity), 0)) %>%
  group_by(county, gender, `Age years categorical`, Year, `M&MCCoD  Reporting Mode`, Level5,dw) %>%
  summarise(cases_total = sum(cases, na.rm = TRUE), estimated_cases_total = sum(cases_weighted, na.rm = TRUE), .groups = "drop") %>%
  left_join(khis_agg|>
              dplyr::mutate(year =as.numeric(year)),
            by = c("Year" = "year", "county"))

mtd1b <- ECT_Raw %>%
  aggregate_cases_pop() %>%
  left_join(weightings %>% dplyr::select(county, `weights by_level_4_6`) %>% filter(!is.na(`weights by_level_4_6`)), by = "county") %>%
  mutate(cases_weighted = round(safe_div(cases, `weights by_level_4_6`), 0)) %>%
  group_by(county, gender, `Age years categorical`, Year, `M&MCCoD  Reporting Mode`, Level5,dw) %>%
  summarise(cases_total = sum(cases, na.rm = TRUE), estimated_cases_total = sum(cases_weighted, na.rm = TRUE), .groups = "drop") %>%
  left_join(khis_agg|>
              dplyr::mutate(year =as.numeric(year)),
            by = c("Year" = "year", "county")) %>%
  rename(Level5_Level5_method = estimated_cases_total)

mtd5 <- ECT_Raw %>%
  aggregate_cases_pop() %>%
  left_join(moh_718_rate, by = c("Year" = "year", "county")) %>%
  mutate(cases_weighted = round(safe_div(cases, rate1 / 100), 0)) %>%
  group_by(county, gender, `Age years categorical`, Year, `M&MCCoD  Reporting Mode`, Level5,dw) %>%
  summarise(cases_total = sum(cases, na.rm = TRUE), estimated_cases_total = sum(cases_weighted, na.rm = TRUE), .groups = "drop") %>%
  left_join(khis_agg|>
              dplyr::mutate(year =as.numeric(year)),
            by = c("Year" = "year", "county")) %>%
  rename(MOH_718_reporting_rate = estimated_cases_total)

combined_data <- mtd1 %>%
  left_join(mtd2 %>% dplyr::select(-cases_total, -alcohol_pop) %>% rename(mtd2 = estimated_cases_total),
            by = c("county","Year","gender","Age years categorical","M&MCCoD  Reporting Mode","Level5","dw")) %>%
  left_join(mtd3 %>% dplyr::select(-cases_total, -alcohol_pop) %>% rename(mtd3 = estimated_cases_total),
            by = c("county","Year","gender","Age years categorical","M&MCCoD  Reporting Mode","Level5","dw")) %>%
  left_join(mtd1b %>% dplyr::select(-cases_total, -alcohol_pop),
            by = c("county","Year","gender","Age years categorical","M&MCCoD  Reporting Mode","Level5","dw")) %>%
  left_join(mtd5 %>% dplyr::select(-cases_total, -alcohol_pop),
            by = c("county","Year","gender","Age years categorical","M&MCCoD  Reporting Mode","Level5","dw")) %>%
  left_join(mtd0_est, by = c("county","Year","gender","Age years categorical","M&MCCoD  Reporting Mode","Level5","dw"))|>
  dplyr::select(-contains(".x"), -contains(".y"))

cat("\n[5] Annual case totals by method:\n")
combined_data %>%
  group_by(Year, Level5,dw,gender,`Age years categorical`) %>%
  summarise(
    Unadjusted = sum(cases_total, na.rm = TRUE), Method1 = sum(estimated_cases_total, na.rm = TRUE),
    Method2 = sum(mtd2, na.rm = TRUE), Method3 = sum(mtd3, na.rm = TRUE),
    Method1b = sum(Level5_Level5_method, na.rm = TRUE), Method5 = sum(MOH_718_reporting_rate, na.rm = TRUE),
    KHIS = sum(estimated_cases, na.rm = TRUE), .groups = "drop"
  ) %>%
  print()

# -----------------------------------------------------------------------------
# 8. MORBIDITY ANALYSIS (YLD) -- row-wise dw, not a flat mean
# -----------------------------------------------------------------------------
cat("\n[6] Computing morbidity (YLD)...\n")
morbidity_data <- denominator %>%
  rename(Year = year) %>%
  left_join(
    combined_data %>%
      filter(`M&MCCoD  Reporting Mode` == "Morbidity") %>%
      group_by(county, Year, Level5, dw,gender,`Age years categorical` ) %>%
      summarise(
        cases_unadjusted = sum(cases_total, na.rm = TRUE),
        method1_cases = sum(estimated_cases_total, na.rm = TRUE),
        method2_cases = sum(mtd2, na.rm = TRUE),
        method3_cases = sum(mtd3, na.rm = TRUE),
        method1b_cases = sum(Level5_Level5_method, na.rm = TRUE),
        method5_cases = sum(MOH_718_reporting_rate, na.rm = TRUE),
        method0_cases = sum(estimated_cases, na.rm = TRUE),
        .groups = "drop"
      ),
    by = c("county", "Year")
  ) %>%
  mutate(
    # Replace NA cases with 0
    across(c(cases_unadjusted, method1_cases, method2_cases, method3_cases,
             method1b_cases, method5_cases, method0_cases),
           ~ replace_na(.x, 0)),
    dw = ifelse(is.na(dw), DISEASE_CONFIG$dw, dw),
    
    # Calculate rates using alcohol_pop from denominator
    prev_unadjusted = round(safe_div(cases_unadjusted, alcohol_pop) * 1e5, 3),
    prev_method1    = round(safe_div(method1_cases, alcohol_pop) * 1e5, 3),
    prev_method2    = round(safe_div(method2_cases, alcohol_pop) * 1e5, 3),
    prev_method3    = round(safe_div(method3_cases, alcohol_pop) * 1e5, 3),
    prev_method1b   = round(safe_div(method1b_cases, alcohol_pop) * 1e5, 3),
    prev_method5    = round(safe_div(method5_cases, alcohol_pop) * 1e5, 3),
    prev_method0    = round(safe_div(method0_cases, alcohol_pop) * 1e5, 3),
    
    # Calculate YLDs
    yld_unadjusted = cases_unadjusted * dw,
    yld_method1    = method1_cases * dw,
    yld_method2    = method2_cases * dw,
    yld_method3    = method3_cases * dw,
    yld_method1b   = method1b_cases * dw,
    yld_method5    = method5_cases * dw,
    yld_method0    = method0_cases * dw,
    
    # Calculate YLD rates
    yld_unadjusted_rate = prev_unadjusted * dw,
    yld_method1_rate    = prev_method1 * dw,
    yld_method2_rate    = prev_method2 * dw,
    yld_method3_rate    = prev_method3 * dw,
    yld_method1b_rate   = prev_method1b * dw,
    yld_method5_rate    = prev_method5 * dw,
    yld_method0_rate    = prev_method0 * dw
  ) %>%
  rename(
    population_total = alcohol_pop
  )
# -----------------------------------------------------------------------------
# 9. MORTALITY ANALYSIS (YLL)
# -----------------------------------------------------------------------------
cat("\n[7] Computing mortality (YLL)...\n")

life_expectancy <- fread("https://warehouse.cema.africa/api/v2/dataset/life-expenctancy/CKmbjJIQYe0?fmt=csv")|>
  filter(year_le>=2022 &year_le<=2025)

mortality_data <- combined_data %>%
  filter(`M&MCCoD  Reporting Mode` == "Mortality") %>%
  group_by(county, Year, gender, `Age years categorical`, Level5) %>%
  summarise(
    deaths_unadjusted = sum(cases_total, na.rm = TRUE),
    deaths_method1 = sum(estimated_cases_total, na.rm = TRUE),
    deaths_method2 = sum(mtd2, na.rm = TRUE),
    deaths_method3 = sum(mtd3, na.rm = TRUE),
    deaths_method1b = sum(Level5_Level5_method, na.rm = TRUE),
    deaths_method5 = sum(MOH_718_reporting_rate, na.rm = TRUE),
    deaths_method0 = sum(estimated_cases, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  left_join(
    life_expectancy %>%
      dplyr::select(county, sex, age_group, year_le, life_expectancy) %>%
      mutate(year_le = as.numeric(year_le)),
    by = c("county", "gender" = "sex", "Age years categorical" = "age_group", "Year" = "year_le")
  ) %>%
  mutate(
    # Rows from life_expectancy with no matching death counts get 0 deaths (a
    # real zero -- no deaths recorded in that stratum).
    across(c(deaths_unadjusted, deaths_method1, deaths_method2, deaths_method3,
             deaths_method1b, deaths_method5, deaths_method0),
           ~ replace_na(.x, 0)),
    
    # Flag rows where a death was recorded but no life_expectancy value matched --
    # a real data gap, not a legitimate zero. DO NOT replace_na(life_expectancy, 0),
    # that would silently zero out YLL for those deaths instead of flagging the gap.
    unmatched_life_expectancy = is.na(life_expectancy) & deaths_unadjusted > 0,
    
    yll_unadjusted = deaths_unadjusted * life_expectancy,
    yll_method1 = deaths_method1 * life_expectancy,
    yll_method2 = deaths_method2 * life_expectancy,
    yll_method3 = deaths_method3 * life_expectancy,
    yll_method1b = deaths_method1b * life_expectancy,
    yll_method5 = deaths_method5 * life_expectancy,
    yll_method0 = deaths_method0 * life_expectancy
  )
# -----------------------------------------------------------------------------
# 10. FIXED: COMPLETE DATAFRAME (DALYs) - USE LEFT_JOIN
# -----------------------------------------------------------------------------
cat("\n[8] Building complete dataframe with DALYs (FIXED - left_join)...\n")

ECT_complete <- morbidity_data %>%
  left_join(
    mortality_data,
    by = c("county","Year","gender","Age years categorical","Level5")
  ) %>%
  mutate(
    across(where(is.numeric), ~ replace_na(.x, 0)),
    
    yll_unadjusted = deaths_unadjusted * life_expectancy,
    yll_method1 = deaths_method1 * life_expectancy,
    yll_method2 = deaths_method2 * life_expectancy,
    yll_method3 = deaths_method3 * life_expectancy,
    yll_method1b = deaths_method1b * life_expectancy,
    yll_method5 = deaths_method5 * life_expectancy,
    yll_method0 = deaths_method0 * life_expectancy,
    
    yll_rate_unadjusted = safe_div(deaths_unadjusted, population_total) * 1e5 * life_expectancy,
    yll_rate_method1 = safe_div(deaths_method1, population_total) * 1e5 * life_expectancy,
    yll_rate_method2 = safe_div(deaths_method2, population_total) * 1e5 * life_expectancy,
    yll_rate_method3 = safe_div(deaths_method3, population_total) * 1e5 * life_expectancy,
    yll_rate_method1b = safe_div(deaths_method1b, population_total) * 1e5 * life_expectancy,
    yll_rate_method5 = safe_div(deaths_method5, population_total) * 1e5 * life_expectancy,
    yll_rate_method0 = safe_div(deaths_method0, population_total) * 1e5 * life_expectancy,
    
    dalys_unadjusted = yll_unadjusted + yld_unadjusted,
    dalys_method1     = yll_method1 + yld_method1,
    dalys_method2     = yll_method2 + yld_method2,
    dalys_method3     = yll_method3 + yld_method3,
    dalys_method1b    = yll_method1b + yld_method1b,
    dalys_method5     = yll_method5 + yld_method5,
    dalys_method0     = yll_method0 + yld_method0,
    
    daly_rate_unadjusted = yll_rate_unadjusted + yld_unadjusted_rate,
    daly_rate_method1     = yll_rate_method1 + yld_method1_rate,
    daly_rate_method2     = yll_rate_method2 + yld_method2_rate,
    daly_rate_method3     = yll_rate_method3 + yld_method3_rate,
    daly_rate_method1b    = yll_rate_method1b + yld_method1b_rate,
    daly_rate_method5     = yll_rate_method5 + yld_method5_rate,
    daly_rate_method0     = yll_rate_method0 + yld_method0_rate
  ) %>%
  filter(!is.na(county))

# -----------------------------------------------------------------------------
# 11. NATIONAL SUMMARY
# -----------------------------------------------------------------------------
cat("\n[9] Generating national summary...\n")

pop_data <- ECT_complete  %>%
  distinct(Year, county, .keep_all = TRUE) %>%
  dplyr::select(county, Year, population_total) %>%
  group_by(Year) %>%
  summarise(tt = sum(population_total))

national_summary <- ECT_complete  %>%
  group_by(Year, gender, `Age years categorical`, Level5) %>%
  summarise(
    population_total = sum(unique(population_total), na.rm = TRUE),
    cases_unadjusted = sum(cases_unadjusted, na.rm = TRUE),
    cases_method1 = sum(method1_cases, na.rm = TRUE),
    cases_method2 = sum(method2_cases, na.rm = TRUE),
    cases_method3 = sum(method3_cases, na.rm = TRUE),
    cases_method1b = sum(method1b_cases, na.rm = TRUE),
    cases_method5 = sum(method5_cases, na.rm = TRUE),
    cases_method0 = sum(method0_cases),
    
    prev_unadjusted = round(safe_div(cases_unadjusted, population_total) * 1e5, 3),
    prev_method1 = round(safe_div(cases_method1, population_total) * 1e5, 3),
    prev_method2 = round(safe_div(cases_method2, population_total) * 1e5, 3),
    prev_method3 = round(safe_div(cases_method3, population_total) * 1e5, 3),
    prev_method1b = round(safe_div(cases_method1b, population_total) * 1e5, 3),
    prev_method5 = round(safe_div(cases_method5, population_total) * 1e5, 3),
    prev_method0 = round(safe_div(cases_method0, population_total) * 1e5, 3),
    
    deaths_unadjusted = sum(deaths_unadjusted, na.rm = TRUE),
    deaths_method1 = sum(deaths_method1, na.rm = TRUE),
    deaths_method2 = sum(deaths_method2, na.rm = TRUE),
    deaths_method3 = sum(deaths_method3, na.rm = TRUE),
    deaths_method1b = sum(deaths_method1b, na.rm = TRUE),
    deaths_method5 = sum(deaths_method5, na.rm = TRUE),
    deaths_method0 = sum(deaths_method0, na.rm = TRUE),
    
    yld_unadjusted = sum(yld_unadjusted, na.rm = TRUE),
    yld_method1 = sum(yld_method1, na.rm = TRUE),
    yld_method2 = sum(yld_method2, na.rm = TRUE),
    yld_method3 = sum(yld_method3, na.rm = TRUE),
    yld_method1b = sum(yld_method1b, na.rm = TRUE),
    yld_method5 = sum(yld_method5, na.rm = TRUE),
    yld_method0 = sum(yld_method0, na.rm = TRUE),
    
    yll_unadjusted = sum(yll_unadjusted, na.rm = TRUE),
    yll_method1 = sum(yll_method1, na.rm = TRUE),
    yll_method2 = sum(yll_method2, na.rm = TRUE),
    yll_method3 = sum(yll_method3, na.rm = TRUE),
    yll_method1b = sum(yll_method1b, na.rm = TRUE),
    yll_method5 = sum(yll_method5, na.rm = TRUE),
    yll_method0 = sum(yll_method0, na.rm = TRUE),
    
    dalys_unadjusted = sum(dalys_unadjusted, na.rm = TRUE),
    dalys_method1 = sum(dalys_method1, na.rm = TRUE),
    dalys_method2 = sum(dalys_method2, na.rm = TRUE),
    dalys_method3 = sum(dalys_method3, na.rm = TRUE),
    dalys_method1b = sum(dalys_method1b, na.rm = TRUE),
    dalys_method5 = sum(dalys_method5, na.rm = TRUE),
    dalys_method0 = sum(dalys_method0, na.rm = TRUE),
    
    daly_rate_unadjusted = sum(daly_rate_unadjusted, na.rm = TRUE),
    daly_rate_method1 = sum(daly_rate_method1, na.rm = TRUE),
    daly_rate_method2 = sum(daly_rate_method2, na.rm = TRUE),
    daly_rate_method3 = sum(daly_rate_method3, na.rm = TRUE),
    daly_rate_method1b = sum(daly_rate_method1b, na.rm = TRUE),
    daly_rate_method5 = sum(daly_rate_method5, na.rm = TRUE),
    daly_rate_method0 = sum(daly_rate_method0, na.rm = TRUE),
    .groups = "drop"
  )

# -----------------------------------------------------------------------------
# 12. ANNUAL TOTALS
# -----------------------------------------------------------------------------
cat("\n[10] Computing annual totals...\n")

annual_totals <- national_summary %>%
  group_by(Year) %>%
  summarise(
    cases_unadjusted = sum(cases_unadjusted), cases_method1 = sum(cases_method1),
    cases_method2 = sum(cases_method2), cases_method3 = sum(cases_method3),
    cases_method1b = sum(cases_method1b), cases_method5 = sum(cases_method5),
    cases_method0 = sum(cases_method0),
    
    deaths_unadjusted = sum(deaths_unadjusted), deaths_method1 = sum(deaths_method1),
    deaths_method2 = sum(deaths_method2), deaths_method3 = sum(deaths_method3),
    deaths_method1b = sum(deaths_method1b), deaths_method5 = sum(deaths_method5),
    deaths_method0 = sum(deaths_method0),
    
    dalys_unadjusted = round(sum(dalys_unadjusted), 2), dalys_method1 = round(sum(dalys_method1), 2),
    dalys_method2 = round(sum(dalys_method2), 2), dalys_method3 = round(sum(dalys_method3), 2),
    dalys_method1b = round(sum(dalys_method1b), 2), dalys_method5 = round(sum(dalys_method5), 2),
    dalys_method0 = round(sum(dalys_method0), 2),
    
    daly_rate_unadjusted = round(sum(daly_rate_unadjusted), 2), daly_rate_method1 = round(sum(daly_rate_method1), 2),
    daly_rate_method2 = round(sum(daly_rate_method2), 2), daly_rate_method3 = round(sum(daly_rate_method3), 2),
    daly_rate_method1b = round(sum(daly_rate_method1b), 2), daly_rate_method5 = round(sum(daly_rate_method5), 2),
    daly_rate_method0 = round(sum(daly_rate_method0), 2),
    .groups = "drop"
  ) %>%
  left_join(
    ECT_complete  %>%
      group_by(Year) %>%
      summarise(population = sum(unique(population_total))),
    by = "Year"
  )

cat("\n=== Naltrexone Annual Totals ===\n")
print(annual_totals)

ECT_Annual_totals <- annual_totals %>%
  mutate(ECT_totals = cases_unadjusted + deaths_unadjusted)

ECT_to_cases <- ECT_Annual_totals %>%
  dplyr::select(Year, ECT_totals, population, deaths_unadjusted, cases_unadjusted) %>%
  mutate(
    proportions_cases = ECT_totals / population,
    prop_deaths_to_cases = deaths_unadjusted / ECT_totals,
    deaths_to_cases_overall = deaths_unadjusted / population
  ) %>%
  ungroup() %>%
  dplyr::select(Year, proportions_cases, prop_deaths_to_cases, deaths_to_cases_overall)

# -----------------------------------------------------------------------------
# 13. SUMMARY STATISTICS WITH 95% CI
# -----------------------------------------------------------------------------
cat("\n[11] Computing summary statistics with 95% CI...\n")

# FIX 5: labelled explicitly as a POOLED 2022-2025 population figure, used
# only for summary_by_method's rates -- NOT the same denominator as
# annual_totals$population (which is per-year).
total_population_pooled_2022_2025 <- ECT_complete  %>%
  filter(!is.na(Level5)) %>%
  distinct(county, Year, population_total) %>%
  summarise(total = sum(population_total, na.rm = TRUE)) %>%
  pull(total)


total_population <- total_population_pooled_2022_2025  # kept for compatibility with existing calls below

compute_method_summary <- function(data, case_col, death_col, yld_col, yll_col, daly_col, daly_rate_col, method_name) {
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
  
  crude_prev <- safe_div(total_cases, total_population) * 1e5
  mortality_rate <- safe_div(total_deaths, total_population) * 1e5
  cfr <- safe_div(total_deaths, total_cases + total_deaths) * 100
  daly_rate <- safe_div(total_dalys, total_population)
  
  prev_lo <- safe_div(ci_cases$lo, total_population) * 1e5
  prev_hi <- safe_div(ci_cases$hi, total_population) * 1e5
  mort_lo <- safe_div(ci_deaths$lo, total_population) * 1e5
  mort_hi <- safe_div(ci_deaths$hi, total_population) * 1e5
  daly_rate_lo <- safe_div(ci_dalys$lo, total_population) * 1e5
  daly_rate_hi <- safe_div(ci_dalys$hi, total_population) * 1e5
  
  paf <- levin_paf(total_cases, total_population, DISEASE_CONFIG$rr)
  paf_lo <- levin_paf(ci_cases$lo, total_population, DISEASE_CONFIG$rr)
  paf_hi <- levin_paf(ci_cases$hi, total_population, DISEASE_CONFIG$rr)
  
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

ECT_only <- ECT_complete  %>%
  filter(!is.na(Level5) )

# FIX 3: "Unadjusted" computed once, not twice
summary_by_method <- bind_rows(
  compute_method_summary(ECT_only, "cases_unadjusted", "deaths_unadjusted",
                         "yld_unadjusted", "yll_unadjusted", "dalys_unadjusted", "daly_rate_unadjusted", "Unadjusted"),
  compute_method_summary(ECT_only, "method1_cases", "deaths_method1",
                         "yld_method1", "yll_method1", "dalys_method1", "daly_rate_method1", "Method 1 (Facility)"),
  compute_method_summary(ECT_only, "method2_cases", "deaths_method2",
                         "yld_method2", "yll_method2", "dalys_method2", "daly_rate_method2", "Method 2 (Catchment)"),
  compute_method_summary(ECT_only, "method3_cases", "deaths_method3",
                         "yld_method3", "yll_method3", "dalys_method3", "daly_rate_method3", "Method 3 (Bed Capacity)"),
  compute_method_summary(ECT_only, "method1b_cases", "deaths_method1b",
                         "yld_method1b", "yll_method1b", "dalys_method1b", "daly_rate_method1b", "Method 1b (Level 4-6)"),
  compute_method_summary(ECT_only, "method5_cases", "deaths_method5",
                         "yld_method5", "yll_method5", "dalys_method5", "daly_rate_method5", "Method 5 (MOH 718)"),
  compute_method_summary(ECT_only, "method0_cases", "deaths_method0",
                         "yld_method0", "yll_method0", "dalys_method0", "daly_rate_method0", "Method 0 KHIS Aggregate")
)

# -----------------------------------------------------------------------------
# 14. AGE-STANDARDIZED RATES
# -----------------------------------------------------------------------------
cat("\n[12] Computing age-standardized rates...\n")

compute_asr_all_methods <- function(data, case_col, death_col, pop_col) {
  asr_cases <- data %>%
    group_by(`Age years categorical`) %>%
    summarise(cases = sum(.data[[case_col]], na.rm = TRUE), pop = sum(.data[[pop_col]], na.rm = TRUE), .groups = "drop") %>%
    compute_asr("cases", "pop", "Age years categorical")
  asr_deaths <- data %>%
    group_by(`Age years categorical`) %>%
    summarise(deaths = sum(.data[[death_col]], na.rm = TRUE), pop = sum(.data[[pop_col]], na.rm = TRUE), .groups = "drop") %>%
    compute_asr("deaths", "pop", "Age years categorical")
  list(asr_cases = asr_cases, asr_deaths = asr_deaths)
}

asr_results <- list(
  Unadjusted = compute_asr_all_methods(ECT_only, "cases_unadjusted", "deaths_unadjusted", "population_total"),
  Method1    = compute_asr_all_methods(ECT_only, "method1_cases", "deaths_method1", "population_total"),
  Method2    = compute_asr_all_methods(ECT_only, "method2_cases", "deaths_method2", "population_total"),
  Method3    = compute_asr_all_methods(ECT_only, "method3_cases", "deaths_method3", "population_total"),
  Method1b   = compute_asr_all_methods(ECT_only, "method1b_cases", "deaths_method1b", "population_total"),
  Method5    = compute_asr_all_methods(ECT_only, "method5_cases", "deaths_method5", "population_total"),
  Method0    = compute_asr_all_methods(ECT_only, "method0_cases", "deaths_method0", "population_total")
)

asr_summary <- tibble(
  Method = names(asr_results),
  `ASR Prevalence` = map_dbl(asr_results, ~ .x$asr_cases),
  `ASR Mortality`   = map_dbl(asr_results, ~ .x$asr_deaths)
)
# -----------------------------------------------------------------------------
# 15. EXPORT TO EXCEL
# -----------------------------------------------------------------------------
cat("\n[13] Exporting results to Excel...\n")


## Define the function of saving the High risk ANC women 
library(stringr)

rename_burden<-function(df){
  
  df|>
    rename_with(
      ~str_replace(
        .x,"unadjusted","observed"),
      contains("unadjusted"))|>
    rename_with(
      ~str_replace_all(
        
        .x,c(
          
          "method1"="facility_weighting_level2_6_method",
          "method1b"="facility_weighting_Level5_6_method",
          "method2"="weighting_by_probable_facility_catchment_method",
          "method3"="weighting_by_probable_bedcapacity",
          "method5"="MOH718_reporting_rate",
          "method0"="KHIS_Aggregate"
        )
        
      )
    )
  
}

## Define the workbook for saving the data

wb <- createWorkbook()

header_style <- createStyle(
  fgFill = "#1A3C5E", fontColour = "#FFFFFF", textDecoration = "bold",
  halign = "center", valign = "center", border = "Bottom", borderColour = "#FFFFFF",
  fontSize = 11, fontName = "Calibri", wrapText = TRUE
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

intervention <- tribble(
  ~intervention_name, ~`Intervention No`,
  "Electroconvulsion Theraphy ","INTERV-2026-03-25-0005"
  
)

add_intervention <- function(df) {
  df %>% crossing(intervention) %>% arrange(`Intervention No`) %>%
    dplyr::select(`Intervention No`, intervention_name, everything())
}

ECT_complete1 <- ECT_only %>% add_intervention()
national_summary1  <- national_summary %>% add_intervention()
annual_totals1      <- annual_totals %>% add_intervention()
summary_by_method1  <- summary_by_method %>% add_intervention()
asr_summary1        <- asr_summary %>% add_intervention()


## rename the calumns
ECT_complete1<-rename_burden(ECT_complete1)
national_summary1<-rename_burden(national_summary1)
annual_totals1 <-rename_burden(annual_totals1 )
summary_by_method1<-rename_burden(summary_by_method1)
asr_summary1<-rename_burden( asr_summary1)


## Save the outputs
write_sheet(wb, "ECT_complete", ECT_complete1)
write_sheet(wb, "National_Summary", national_summary1)
write_sheet(wb, "Annual_Totals", annual_totals1)
write_sheet(wb, "Summary_by_Method", summary_by_method1)
write_sheet(wb, "ASR_Summary", asr_summary1)

# 15.2 County-level summaries
county_summary <- ECT_complete1 %>%
  group_by(county, Year) %>%
  summarise(
    population_total = first(population_total, na.rm = TRUE),
    Cases = sum(cases_observed, na.rm = TRUE),
    Deaths = sum(deaths_observed, na.rm = TRUE),
    DALYs = round(sum(dalys_observed, na.rm = TRUE), 2),
    `DALY Rate` = round(safe_div(sum(dalys_observed, na.rm = TRUE),
                                 sum(population_total, na.rm = TRUE)) * 1e5, 2),
    .groups = "drop"
  ) %>%
  arrange(desc(DALYs)) %>%
  add_intervention()
county_summary <-rename_burden(county_summary )
write_sheet(wb, "County_Summary", county_summary)

# 15.3 Method comparison  -- FIX 2a: unique() added to Population
method_comparison <- ECT_complete %>%
  filter(!is.na(Level5)) %>%
  group_by(Year) %>%
  summarise(
    Population = sum(unique(population_total), na.rm = TRUE),
    morbidity_unadjusted = sum(cases_unadjusted),
    morbidity_KHIS_Agg_cases = sum(method0_cases, na.rm = TRUE),
    mortality_unadjusted = sum(deaths_unadjusted),
    mortality_KHIS_Agg_cases = sum(deaths_method0, na.rm = TRUE),
    DALYs_Unadjusted = round(sum(dalys_unadjusted, na.rm = TRUE), 0),
    DALYs_Method1 = round(sum(dalys_method1, na.rm = TRUE), 0),
    DALYs_Method2 = round(sum(dalys_method2, na.rm = TRUE), 0),
    DALYs_Method3 = round(sum(dalys_method3, na.rm = TRUE), 0),
    DALYs_Method1b = round(sum(dalys_method1b, na.rm = TRUE), 0),
    DALYs_Method5 = round(sum(dalys_method5, na.rm = TRUE), 0),
    `DALYs_KHIS Aggregate` = round(sum(dalys_method0, na.rm = TRUE), 0),
    .groups = "drop"
  ) %>%
  add_intervention()
method_comparison<-rename_burden(method_comparison)
write_sheet(wb, "Method_Comparison", method_comparison)

# 15.4 KHIS triangulation results  -- FIX 4: write mtd0_est1 once, correct name
mtd0_est_export <- mtd0_est %>% add_intervention()

mtd0_est_export<-rename_burden(mtd0_est_export)

write_sheet(wb, "KHIS_Triangulation", mtd0_est_export)

mtd0_est1 <- mtd0_est %>% filter(!is.na(Level5))
khis_diagnostic_export <- khis_reporting_diagnostic %>% add_intervention()
khis_diagnostic_export<-rename_burden(khis_diagnostic_export)
write_sheet(wb, "KHIS_Reporting_Diagnostic", khis_diagnostic_export)

# 15.5 Metadata  -- FIX 6: standardization wording corrected
metadata <- tibble(
  Parameter = c(
    "Disease","ICD-11 Code","Disability Weight","DW Source","Relative Risk (RR)","RR Source",
    "Time Period","Data Source","Methods Applied","YLD Formula","YLL Formula","DALYs Formula",
    "CI Method","PAF Method","Standardization","Rate Population Basis","KHIS Data Used",
    "Date Generated","R Version","Platform"
  ),
  Value = c(
    DISEASE_CONFIG$label, DISEASE_CONFIG$icd11, as.character(DISEASE_CONFIG$dw), DISEASE_CONFIG$dw_source,
    as.character(DISEASE_CONFIG$rr), DISEASE_CONFIG$rr_source,
    paste(DISEASE_CONFIG$year_start, "-", DISEASE_CONFIG$year_end),
    "DHIS2 M&M Tracker + KHIS Aggregate",
    paste(DISEASE_CONFIG$methods, collapse = ", "),
    "Prevalence (per 100,000) x Disability Weight",
    "Deaths x Remaining Life Expectancy (KNBS)",
    "YLL + YLD",
    "Exact Mid-P Poisson (95% CI)",
    "Levin's Formula: P(RR-1)/[P(RR-1)+1]",
    "Direct Age-Standardization (weighted against this dataset's own observed county-year population, not an external reference population)",
    "Summary_by_Method rates use a POOLED 2022-2025 population denominator; Annual_Totals uses per-year population",
    "Yes - MOH 705 A & B Outpatient summaries",
    format(Sys.Date(), "%d %B %Y"), as.character(getRversion()),
    ifelse(.Platform$OS.type == "windows", "Windows", "Unix/Linux")
  )
)
write_sheet(wb, "Metadata", metadata)

saveWorkbook(wb, file = OUTPUT_FILE, overwrite = TRUE)
cat("\n✅ Excel file saved:\n  ", normalizePath(OUTPUT_FILE), "\n")

cat("\n", rep("=", 100), "\n", sep = "")
cat("Alcohol - BURDEN OF DISEASE - FINAL SUMMARY\n")
cat(rep("=", 100), "\n\n", sep = "")
##############
# -----------------------------------------------------------------------------
# 16. VERIFICATION OF CASE COUNTS
# -----------------------------------------------------------------------------
cat("\n", rep("=", 100), "\n", sep = "")
cat("CASE COUNT VERIFICATION\n")
cat(rep("=", 100), "\n\n", sep = "")

# Total from raw
cat("ECT_Raw records:", nrow(ECT_Raw), "\n")

# Total from combined_data
cat("combined_data cases_total sum:", 
    sum(combined_data$cases_total, na.rm = TRUE), "\n")

# Total from ECT_complete (morbidity only)
cat("ECT_complete cases_unadjusted sum:", 
    sum(ECT_complete$cases_unadjusted, na.rm = TRUE), "\n")

# Total from ECT_complete (deaths only)
cat("ECT_complete deaths_unadjusted sum:", 
    sum(ECT_complete$deaths_unadjusted, na.rm = TRUE), "\n")

# Combined total
cat("Total (cases + deaths):", 
    sum(ECT_complete$cases_unadjusted, na.rm = TRUE) + 
      sum(ECT_complete$deaths_unadjusted, na.rm = TRUE), "\n")

# By year
cat("\nBy year:\n")
ECT_complete %>%
  group_by(Year) %>%
  summarise(
    Morbidity = sum(cases_unadjusted, na.rm = TRUE),
    Mortality = sum(deaths_unadjusted, na.rm = TRUE),
    Total = Morbidity + Mortality,
    .groups = "drop"
  ) %>%
  print()


