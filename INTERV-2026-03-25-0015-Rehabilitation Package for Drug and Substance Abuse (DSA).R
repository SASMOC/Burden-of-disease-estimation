# =============================================================================
# INTERV-2026-03-23-0005 BURDEN OF DISEASE ANALYSIS - COMPLETE IMPLEMENTATION _Rehabilitation Package for Drug and Substance Abuse (DSA)
# =============================================================================
# DISEASE: Rehabilitation Package for Drug and Substance Abuse (DSA)
# ICD-11: 6c40,6c41,6c42,6c43,6c44,6c45,6c46,6c47,6c48,6c49,6c4a,6c4b,6c4c,6c4d,6c4e,6c4f,6c40.2,6c43.2,6c46.2"
# DISABILITY WEIGHT:  (GBD 2019)
# RR FOR MORTALITY: (GBD 2019)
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
# source("R/04_load_reference.R")

# -----------------------------------------------------------------------------
# 2. DISEASE-SPECIFIC CONSTANTS
# -----------------------------------------------------------------------------
DISEASE_CONFIG <- list(
  code_pattern = "6c40,6c41,6c42,6c43,6c44,6c45,6c46,6c47,6c48,6c49,6c4a,6c4b,6c4c,6c4d,6c4e,6c4f,6c40.2,6c43.2,6c46.2",
  label        = "Rehabilitation_DSA",
  icd11        = "6c40,6c41,6c42,6c43,6c44,6c45,6c46,6c47,6c48,6c49,6c4a,6c4b,6c4c,6c4d,6c4e,6c4f,6c40.2,6c43.2,6c46.2",
  dw = "Code-specific GBD disability weights",    
  year_start   = 2022,
  year_end     = 2025,
  dw_source    = "GBD 2021",
  rr   = 2.8,
  methods      = c("Unadjusted", "M1_Facility", "M2_Catchment",
                   "M3_BedCapacity", "M1b_Level4-6", "M5_MOH718")
)

OUTPUT_CONFIG <- list(
  dir        = "Outputs",
  prefix     = "Rehabilitation_DSA",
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
# -----------------------------------------------------------------------------
# 4. POPULATION LOOKUP  (FIXED: same county cleaner as the case data)
# -----------------------------------------------------------------------------
population <- read_csv("~/Downloads/Life_Expenctancy (1).csv", show_col_types = FALSE)

population1 <- population %>%
  group_by(county, year_le, age_group, sex) %>%
  summarise(
    pop = sum(population, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(county = clean_county(county)) %>%   # <-- replaces the old one-off case_when fix
  ungroup() %>%
  filter(year_le >= 2022 & year_le <= 2025)

# -----------------------------------------------------------------------------
# 5. DATA PREPARATION - rehabilitation
# -----------------------------------------------------------------------------
# -----------------------------------------------------------------------------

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
    county = fix_county_names(county)
  )

Rehabilitation_raw <- df_dfs %>%
  filter(grepl("6c4",
               Final_Code, ignore.case = TRUE)) %>%
  mutate(
    `Organisation unit code` = as.character(`Organisation unit code`),
    icd_category = case_when(
      # ---- Most specific FIRST: .2 dependence subcodes ----
      str_detect(Final_Code, regex("6c40\\.2", ignore_case = TRUE)) ~ "Alcohol dependence",
      str_detect(Final_Code, regex("6c43\\.2", ignore_case = TRUE)) ~ "Opioid dependence",
      str_detect(Final_Code, regex("6c46\\.2", ignore_case = TRUE)) ~ "Stimulant dependence (including amphetamines)",
      
      # ---- Then general per-substance categories ----
      str_detect(Final_Code, regex("6c40", ignore_case = TRUE)) ~ "Disorders due to use of alcohol",
      str_detect(Final_Code, regex("6c41", ignore_case = TRUE)) ~ "Disorders due to use of cannabis",
      str_detect(Final_Code, regex("6c42", ignore_case = TRUE)) ~ "Disorders due to use of synthetic cannabinoids",
      str_detect(Final_Code, regex("6c43", ignore_case = TRUE)) ~ "Disorders due to use of opioids",
      str_detect(Final_Code, regex("6c44", ignore_case = TRUE)) ~ "Disorders due to use of sedatives, hypnotics or anxiolytics",
      str_detect(Final_Code, regex("6c45", ignore_case = TRUE)) ~ "Disorders due to use of cocaine",
      str_detect(Final_Code, regex("6c46", ignore_case = TRUE)) ~ "Disorders due to use of stimulants including amphetamines, methamphetamine or methcathinone",
      str_detect(Final_Code, regex("6c47", ignore_case = TRUE)) ~ "Disorders due to use of synthetic cathinones",
      str_detect(Final_Code, regex("6c48", ignore_case = TRUE)) ~ "Disorders due to use of caffeine",
      str_detect(Final_Code, regex("6c49", ignore_case = TRUE)) ~ "Disorders due to use of hallucinogens",
      str_detect(Final_Code, regex("6c4a", ignore_case = TRUE)) ~ "Disorders due to use of nicotine",
      str_detect(Final_Code, regex("6c4b", ignore_case = TRUE)) ~ "Disorders due to use of volatile inhalants",
      str_detect(Final_Code, regex("6c4c", ignore_case = TRUE)) ~ "Disorders due to use of methylene-dioxymethamphetamine [MDMA] or related drugs, including methylene-dioxymethamphetamine [MDA]",
      str_detect(Final_Code, regex("6c4d", ignore_case = TRUE)) ~ "Disorders due to use of dissociative drugs including ketamine or phencyclidine (PCP)",
      str_detect(Final_Code, regex("6c4e", ignore_case = TRUE)) ~ "Disorders due to use of other specified psychoactive substances, including medications",
      str_detect(Final_Code, regex("6c4f", ignore_case = TRUE)) ~ "Disorders due to use of multiple specified psychoactive substances, including medications",
      
      # ---- Broad catch-all LAST, as true fallback ----
      str_detect(Final_Code, regex("6c4", ignore_case = TRUE)) ~ "Substance_disorders",
      
      TRUE ~ "Other rehabilitation condition"
    ),
    `M&MCCoD  Reporting Mode` = case_when(
      `M&MCCoD  Reporting Mode` %in% c("Mortality", "Bid", "Unknown") ~ "Mortality",
      TRUE ~ `M&MCCoD  Reporting Mode`
    )
  ) %>%
  left_join(
    facilities_df %>% mutate(keph_level_name = case_when(code == 13939 ~ "Level 4", TRUE ~ keph_level_name)),
    by = c("Organisation unit code" = "code")
  ) %>%
  filter(Year >= DISEASE_CONFIG$year_start, Year <= DISEASE_CONFIG$year_end) %>%
  mutate(
    dw = case_when(
      # ---- Most specific (subcodes) FIRST ----
      str_detect(Final_Code, "6c40\\.2") ~ 0.5696,   # Severe alcohol dependence (GBD 2021)
      str_detect(Final_Code, "6c43\\.2") ~ 0.6966,   # Severe opioid dependence (GBD 2021)
      str_detect(Final_Code, "6c46\\.2") ~ 0.4859,   # Severe amphetamine dependence (GBD 2021)
      str_detect(Final_Code, "6c40") ~ 0.2353,   # Mild alcohol dependence (GBD 2021)
      str_detect(Final_Code, "6c41") ~ 0.0394,   # Mild cannabis dependence (GBD 2021)
      str_detect(Final_Code, "6c42") ~ 0.2656,   # Use cannabis dependence weight
      str_detect(Final_Code, "6c43") ~ 0.3352,   # Mild opioid dependence (GBD 2021)
      str_detect(Final_Code, "6c44") ~ 0.1156,   # Use cocaine dependence weight
      str_detect(Final_Code, "6c45") ~ 0.1156,   # Mild cocaine dependence (GBD 2021)
      str_detect(Final_Code, "6c46") ~ 0.0791,   # Mild amphetamine dependence (GBD 2021)
      str_detect(Final_Code, "6c47") ~ 0.0791,   # Use amphetamine dependence weight
      str_detect(Final_Code, "6c48") ~ 0.0037,   # Mild anemia weight (lowest available)
      str_detect(Final_Code, "6c49") ~ 0.1156,   # Use cocaine dependence weight
      str_detect(Final_Code, "6c4a") ~ 0.0394,   # Use cannabis dependence weight
      str_detect(Final_Code, "6c4b") ~ 0.1156,   # Use cocaine dependence weight
      str_detect(Final_Code, "6c4c") ~ 0.0791,   # Use amphetamine dependence weight
      
      # Disorders due to use of dissociative drugs
      str_detect(Final_Code, "6c4d") ~ 0.1156,   # Use cocaine dependence weight
      
      # Disorders due to use of other substances
      str_detect(Final_Code, "6c4e") ~ 0.1156,   # Other drug use disorders (GBD uses cocaine weight)
      
      # Disorders due to use of multiple substances
      str_detect(Final_Code, "6c4f") ~ 0.1156,   # Other drug use disorders weight
      
      # Mental and behavioural disorders due to substance use, unspecified
      str_detect(Final_Code, "6c4") ~ 0.1156,   # Other drug use disorders weight
      
      TRUE ~ NA_real_
    )
  ) %>%
  # ---- NEW: Compute YLD per record using the per‑code DW ----
mutate(yld = number * dw) %>%   # number is 1 per row; this is the record‑level YLD
  rename(
    keph_level_name = keph_level_name.x, 
    county = county.x
  )

cat("   Records found:", nrow(Rehabilitation_raw), "\n")
# -----------------------------------------------------------------------------
# 6. KHIS AGGREGATE DATA TRIANGULATION
# -----------------------------------------------------------------------------

Rehabilitation_cases <- Rehabilitation_raw %>%
  count(
    Year,
    county,
    gender,
    `Age years categorical`,
    `M&MCCoD  Reporting Mode`,
    Level5,
    dw
  ) %>%
  ungroup() %>%
  arrange(`M&MCCoD  Reporting Mode`)

#------------------------------------------------------------------------------
# County totals (used only for KHIS reporting comparison)
#------------------------------------------------------------------------------

county_totals <- Rehabilitation_cases %>%
  group_by(Year, county) %>%
  summarise(
    Tracker_Total_County = sum(n),
    .groups = "drop"
  )
county_totals <- county_totals %>%
  mutate(county = case_when(
    county == "Murang'a" ~ "Muranga",
    county == "Elgeyo- Marakwet" ~ "Elgeyo Marakwet",
    TRUE ~ county
  ))
######
#khis aggregate
cat("\n[3] Loading KHIS aggregate data for triangulation...\n")

rehabilitation <- readr::read_csv('substance abuse data.csv') %>%
  rename(
    year = periodid,
    county = organisationunitname
  ) %>%
  filter(year >= 2022 & year <= 2025) %>%
  mutate(
    county = case_when(
      county == "Elgeyo-\n Marakwet" ~ "Elgeyo_Marakwet",
      county == "Murang'a" ~ "Muranga",
      
      TRUE ~ county
    ),
    county = stringr::str_replace(county, " County$", ""),
    substance_use = coalesce(`MOH 711 Alcohol and Drug Abuse`,0)+
      coalesce(`MOH 744 Substance Use Disorder`,0)+
      coalesce(`Mental_Other Disorders due to substance use`,0)+
      coalesce(`Mental and behavioural disorders due to psychoactive substance use`,0)+
      coalesce(`Drug induced psychosis New Cases`+`Drug induced psychosis Old Cases`,0),
    reporting_rate_pct = as.numeric(
      `MOH 711 Integrated Summary Report: Reproductive & Child Health, Medical & Rehabilitation Services Rev 2020  - Reporting rate`
    )
  )
khis_adjusted <- rehabilitation


# Rebuild khis_adjusted fresh from rehabilitation, since county was dropped earlier
khis_adjusted <- rehabilitation %>%
  mutate(
    across(
      substance_use,
      ~ ifelse(
        is.na(.x) | is.na(reporting_rate_pct) | reporting_rate_pct == 0,
        NA_real_,
        .x / (reporting_rate_pct / 100)
      ),
      .names = "{.col}_adjusted"
    )
  )

# Now safe to normalize
normalize_county <- function(x) {
  x %>%
    stringr::str_replace_all("[-_]", " ") %>%
    stringr::str_squish() %>%
    stringr::str_to_lower()
}

county_totals <- county_totals %>%
  dplyr::mutate(county_key = normalize_county(county))

khis_adjusted <- khis_adjusted %>%
  dplyr::mutate(county_key = normalize_county(county))   

khis_for_join <- khis_adjusted %>%
  dplyr::select(-county)

rehab_data_unique <- county_totals %>%
  dplyr::left_join(
    khis_for_join,
    by = c("county_key" = "county_key", "Year" = "year")
  ) %>%
  dplyr::mutate(
    substance_use_adjusted = as.numeric(substance_use_adjusted),
    multiplying_factor = safe_div(substance_use_adjusted, Tracker_Total_County)
  ) %>%
  dplyr::select(
    Year,
    county,
    substance_use_adjusted,
    Tracker_Total_County,
    multiplying_factor
  )
#------------------------------------------------------------------------------
# Method 0: KHIS proportional redistribution
#------------------------------------------------------------------------------

mtd0_est <- Rehabilitation_cases %>%
  dplyr::mutate(
    total = sum(n),
    proportion = safe_div(n, total),
    .by = c(Year, county)
  ) %>%
  ungroup() %>%
  dplyr::left_join(
    rehab_data_unique,
    by = c("county", "Year")
  ) %>%
  dplyr::mutate(
    estimated_cases = round(substance_use_adjusted * proportion, 0)
  ) %>%
  dplyr::select(
    Year,
    county,
    gender,
    `Age years categorical`,
    `M&MCCoD  Reporting Mode`,
    Level5,
    dw,
    KHIS_Tracker = n,
    khis_adjustedregate = substance_use_adjusted,
    multiplying_factor,
    estimated_cases
  ) %>%
  mutate(
    multiplying_factor = round(multiplying_factor, 2)
  )

cat("   KHIS triangulation complete\n")

#------------------------------------------------------------------------------
# KHIS reporting diagnostic
#------------------------------------------------------------------------------

khis_reporting_diagnostic <- rehab_data_unique %>%
  group_by(Year) %>%
  summarise(
    KHIS_Total = sum(substance_use_adjusted, na.rm = TRUE),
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

mtd1 <- Rehabilitation_raw %>%
  aggregate_cases_pop() %>%
  left_join(weightings %>% dplyr::select(county, `Keph level`, weights_by_facility),
            by = c("county", "keph_level_name" = "Keph level")) %>%
  mutate(cases_weighted = round(safe_div(cases, weights_by_facility), 0)) %>%
  group_by(county, gender, `Age years categorical`, Year, `M&MCCoD  Reporting Mode`, Level5,dw) %>%
  summarise(cases_total = sum(cases, na.rm = TRUE), estimated_cases_total = sum(cases_weighted, na.rm = TRUE), .groups = "drop") %>%
  left_join(khis_adjusted|>
              dplyr::mutate(year =as.numeric(year)),
            by = c("Year" = "year", "county"))


mtd2 <- Rehabilitation_raw %>%
  aggregate_cases_pop() %>%
  left_join(weightings %>% dplyr::select(county, `Keph level`, weight_by_catchment_pop) %>% filter(!is.na(weight_by_catchment_pop)),
            by = c("county", "keph_level_name" = "Keph level")) %>%
  mutate(cases_weighted = round(safe_div(cases, weight_by_catchment_pop), 0)) %>%
  group_by(county, gender, `Age years categorical`, Year, `M&MCCoD  Reporting Mode`, Level5,dw) %>%
  summarise(cases_total = sum(cases, na.rm = TRUE), estimated_cases_total = sum(cases_weighted, na.rm = TRUE), .groups = "drop") %>%
  left_join(khis_adjusted|>
              dplyr::mutate(year =as.numeric(year)),
            by = c("Year" = "year", "county"))

mtd3 <- Rehabilitation_raw %>%
  aggregate_cases_pop() %>%
  left_join(weightings %>% dplyr::select(county, weght_by_bedcapacity) %>% filter(!is.na(weght_by_bedcapacity)), by = "county") %>%
  mutate(cases_weighted = round(safe_div(cases, weght_by_bedcapacity), 0)) %>%
  group_by(county, gender, `Age years categorical`, Year, `M&MCCoD  Reporting Mode`, Level5,dw) %>%
  summarise(cases_total = sum(cases, na.rm = TRUE), estimated_cases_total = sum(cases_weighted, na.rm = TRUE), .groups = "drop") %>%
  left_join(khis_adjusted|>
              dplyr::mutate(year =as.numeric(year)),
            by = c("Year" = "year", "county"))

mtd1b <- Rehabilitation_raw %>%
  aggregate_cases_pop() %>%
  left_join(weightings %>% dplyr::select(county, `weights by_level_4_6`) %>% filter(!is.na(`weights by_level_4_6`)), by = "county") %>%
  mutate(cases_weighted = round(safe_div(cases, `weights by_level_4_6`), 0)) %>%
  group_by(county, gender, `Age years categorical`, Year, `M&MCCoD  Reporting Mode`, Level5,dw) %>%
  summarise(cases_total = sum(cases, na.rm = TRUE), estimated_cases_total = sum(cases_weighted, na.rm = TRUE), .groups = "drop") %>%
  left_join(khis_adjusted|>
              dplyr::mutate(year =as.numeric(year)),
            by = c("Year" = "year", "county")) %>%
  rename(Level4_Level6_method = estimated_cases_total)

mtd5 <- Rehabilitation_raw %>%
  aggregate_cases_pop() %>%
  left_join(moh_718_rate, by = c("Year" = "year", "county")) %>%
  mutate(cases_weighted = round(safe_div(cases, rate1 / 100), 0)) %>%
  group_by(county, gender, `Age years categorical`, Year, `M&MCCoD  Reporting Mode`, Level5,dw) %>%
  summarise(cases_total = sum(cases, na.rm = TRUE), estimated_cases_total = sum(cases_weighted, na.rm = TRUE), .groups = "drop") %>%
  left_join(khis_adjusted|>
              dplyr::mutate(year =as.numeric(year)),
            by = c("Year" = "year", "county")) %>%
  rename(MOH_718_reporting_rate = estimated_cases_total)

combined_data <- mtd1 %>%
  left_join(mtd2 %>% dplyr::select(-cases_total, -substance_use_adjusted) %>% rename(mtd2 = estimated_cases_total),
            by = c("county","Year","gender","Age years categorical","M&MCCoD  Reporting Mode","Level5","dw")) %>%
  left_join(mtd3 %>% dplyr::select(-cases_total, -substance_use_adjusted) %>% rename(mtd3 = estimated_cases_total),
            by = c("county","Year","gender","Age years categorical","M&MCCoD  Reporting Mode","Level5","dw")) %>%
  left_join(mtd1b %>% dplyr::select(-cases_total, -substance_use_adjusted),
            by = c("county","Year","gender","Age years categorical","M&MCCoD  Reporting Mode","Level5","dw")) %>%
  left_join(mtd5 %>% dplyr::select(-cases_total, -substance_use_adjusted),
            by = c("county","Year","gender","Age years categorical","M&MCCoD  Reporting Mode","Level5","dw")) %>%
  left_join(mtd0_est, by = c("county","Year","gender","Age years categorical","M&MCCoD  Reporting Mode","Level5","dw"))|>
  dplyr::select(-contains(".x"), -contains(".y"))

cat("\n[5] Annual case totals by method:\n")
combined_data %>%
  group_by(Year, Level5,dw,gender,`Age years categorical`) %>%
  summarise(
    Unadjusted = sum(cases_total, na.rm = TRUE), Method1 = sum(estimated_cases_total, na.rm = TRUE),
    Method2 = sum(mtd2, na.rm = TRUE), Method3 = sum(mtd3, na.rm = TRUE),
    Method1b = sum(Level4_Level6_method, na.rm = TRUE), Method5 = sum(MOH_718_reporting_rate, na.rm = TRUE),
    KHIS = sum(estimated_cases, na.rm = TRUE), .groups = "drop"
  ) %>%
  print()

# -----------------------------------------------------------------------------
# 8. MORBIDITY ANALYSIS (YLD) -- row-wise dw, not a flat mean
# -----------------------------------------------------------------------------
cat("\n[6] Computing morbidity (YLD)...\n")

morbidity_data <- combined_data %>%
  filter(`M&MCCoD  Reporting Mode` == "Morbidity") %>%
  group_by(county, Year, gender, `Age years categorical`, Level5, dw) %>%
  summarise(
    cases_unadjusted = sum(cases_total, na.rm = TRUE),
    method1_cases = sum(estimated_cases_total, na.rm = TRUE),
    method2_cases = sum(mtd2, na.rm = TRUE),
    method3_cases = sum(mtd3, na.rm = TRUE),
    method1b_cases = sum(Level4_Level6_method, na.rm = TRUE),
    method5_cases = sum(MOH_718_reporting_rate, na.rm = TRUE),
    method0_cases = sum(estimated_cases, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  left_join(
    population1 %>%
      group_by(county, year_le) %>%
      summarise(population_total = sum(pop, na.rm = TRUE), .groups = "drop"),
    by = c("county", "Year" = "year_le")
  ) %>%
  mutate(
    prev_unadjusted = round(safe_div(cases_unadjusted, population_total) * 1e5, 3),
    prev_method1 = round(safe_div(method1_cases, population_total) * 1e5, 3),
    prev_method2 = round(safe_div(method2_cases, population_total) * 1e5, 3),
    prev_method3 = round(safe_div(method3_cases, population_total) * 1e5, 3),
    prev_method1b = round(safe_div(method1b_cases, population_total) * 1e5, 3),
    prev_method5 = round(safe_div(method5_cases, population_total) * 1e5, 3),
    prev_method0 = round(safe_div(method0_cases, population_total) * 1e5, 3),
    
    yld_unadjusted = cases_unadjusted * dw,
    yld_method1 = method1_cases * dw,
    yld_method2 = method2_cases * dw,
    yld_method3 = method3_cases * dw,
    yld_method1b = method1b_cases * dw,
    yld_method5 = method5_cases * dw,
    yld_method0 = method0_cases * dw,
    
    yld_unadjusted_rate = prev_unadjusted * dw,
    yld_method1_rate = prev_method1 * dw,
    yld_method2_rate = prev_method2 * dw,
    yld_method3_rate = prev_method3 * dw,
    yld_method1b_rate = prev_method1b * dw,
    yld_method5_rate = prev_method5 * dw,
    yld_method0_rate = prev_method0 * dw
  )
# -----------------------------------------------------------------------------
# 9. MORTALITY ANALYSIS (YLL)
# -----------------------------------------------------------------------------
cat("\n[7] Computing mortality (YLL)...\n")

life_expectancy <- fread("https://warehouse.cema.africa/api/v2/dataset/life-expenctancy/CKmbjJIQYe0?fmt=csv")|>
  filter(year_le>=2022 &year_le<=2025)

mortality_data <- combined_data %>%
  filter(`M&MCCoD  Reporting Mode` == "Mortality") %>%
  group_by(county, Year, gender, `Age years categorical`, Level5) %>%   # drop .keep_all, invalid arg
  summarise(
    deaths_unadjusted = sum(cases_total, na.rm = TRUE),
    deaths_method1 = sum(estimated_cases_total, na.rm = TRUE),
    deaths_method2 = sum(mtd2, na.rm = TRUE),
    deaths_method3 = sum(mtd3, na.rm = TRUE),
    deaths_method1b = sum(Level4_Level6_method, na.rm = TRUE),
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
    yll_unadjusted = deaths_unadjusted * life_expectancy,
    yll_method1 = deaths_method1 * life_expectancy,
    yll_method2 = deaths_method2 * life_expectancy,
    yll_method3 = deaths_method3 * life_expectancy,
    yll_method1b = deaths_method1b * life_expectancy,
    yll_method5 = deaths_method5 * life_expectancy,
    yll_method0 = deaths_method0 * life_expectancy,
  )

# -----------------------------------------------------------------------------
# 10. FIXED: COMPLETE DATAFRAME (DALYs) - USE LEFT_JOIN
# -----------------------------------------------------------------------------
cat("\n[8] Building complete dataframe with DALYs (FIXED - left_join)...\n")

Rehabilitation_complete <- morbidity_data %>%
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

pop_data <- Rehabilitation_complete  %>%
  distinct(Year, county, .keep_all = TRUE) %>%
  dplyr::select(county, Year, population_total) %>%
  group_by(Year) %>%
  summarise(tt = sum(population_total))

national_summary <- Rehabilitation_complete  %>%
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
  group_by(Year, Level5) %>%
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
    Rehabilitation_complete  %>%
      group_by(Year) %>%
      summarise(population = sum(unique(population_total))),
    by = "Year"
  )

cat("\n=== Rehabilitation Annual Totals ===\n")
print(annual_totals)

Rehabilitation_annual_totals <- annual_totals %>%
  mutate(Rehab_totals = cases_unadjusted + deaths_unadjusted)

Rehab_to_cases <- Rehabilitation_annual_totals %>%
  dplyr::select(Year, Rehab_totals, population, deaths_unadjusted, cases_unadjusted) %>%
  mutate(
    proportions_cases = Rehab_totals / population,
    prop_deaths_to_cases = deaths_unadjusted / Rehab_totals,
    deaths_to_cases_overall = deaths_unadjusted / population
  ) %>%
  ungroup() %>%
  dplyr::select(Year, proportions_cases, prop_deaths_to_cases, deaths_to_cases_overall)

# -----------------------------------------------------------------------------
# 13. SUMMARY STATISTICS WITH 95% CI
# -----------------------------------------------------------------------------
cat("\n[11] Computing summary statistics with 95% CI...\n")

total_population_pooled_2022_2025 <- Rehabilitation_complete  %>%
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
  daly_rate <- safe_div(total_dalys, total_population)*1e5
  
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

Rehab_only <- Rehabilitation_complete  %>%
  filter(!is.na(Level5) )

# FIX 3: "Unadjusted" computed once, not twice
compute_all_methods_summary <- function(data) {
  bind_rows(
    compute_method_summary(data, "cases_unadjusted", "deaths_unadjusted",
                           "yld_unadjusted", "yll_unadjusted", "dalys_unadjusted", "daly_rate_unadjusted", "Unadjusted"),
    compute_method_summary(data, "method1_cases", "deaths_method1",
                           "yld_method1", "yll_method1", "dalys_method1", "daly_rate_method1", "Method 1 (Facility)"),
    compute_method_summary(data, "method2_cases", "deaths_method2",
                           "yld_method2", "yll_method2", "dalys_method2", "daly_rate_method2", "Method 2 (Catchment)"),
    compute_method_summary(data, "method3_cases", "deaths_method3",
                           "yld_method3", "yll_method3", "dalys_method3", "daly_rate_method3", "Method 3 (Bed Capacity)"),
    compute_method_summary(data, "method1b_cases", "deaths_method1b",
                           "yld_method1b", "yll_method1b", "dalys_method1b", "daly_rate_method1b", "Method 1b (Level 4-6)"),
    compute_method_summary(data, "method5_cases", "deaths_method5",
                           "yld_method5", "yll_method5", "dalys_method5", "daly_rate_method5", "Method 5 (MOH 718)"),
    compute_method_summary(data, "method0_cases", "deaths_method0",
                           "yld_method0", "yll_method0", "dalys_method0", "daly_rate_method0", "Method 0 KHIS Aggregate")
  )
}

summary_by_method <- compute_all_methods_summary(Rehab_only)

# 13a. SAME SUMMARY, BROKEN OUT PER CONDITION -----------------------------
# Level5 carries the substance-specific condition label for this package
# (e.g. "Disorders due to use of alcohol", "...cannabis", "...opioids"), so
# it is the natural "by condition" grouping - Level4 collapses to a single
# value ("Disorders due to substance use") for every 6c4x code and is not
# usable for a condition-level breakdown.
cat("\n[12a] Computing summary-by-method for each condition (Level5)...\n")

summary_by_method_by_condition <- Rehab_only %>%
  group_split(Level5) %>%
  map_dfr(~ compute_all_methods_summary(.x) %>%
            mutate(Condition = unique(.x$Level5), .before = Method))

# -----------------------------------------------------------------------------
# 14. AGE-STANDARDIZED RATES
# -----------------------------------------------------------------------------
cat("\n[12] Computing age-standardized rates...\n")

compute_asr_all_methods <- function(data, case_col, death_col, pop_col) {
  asr_cases <- data %>%
    group_by(`Age years categorical`, Level5) %>%
    summarise(cases = sum(.data[[case_col]], na.rm = TRUE), pop = sum(.data[[pop_col]], na.rm = TRUE), .groups = "drop") %>%
    compute_asr("cases", "pop", "Age years categorical")
  asr_deaths <- data %>%
    group_by(`Age years categorical`, Level5) %>%
    summarise(deaths = sum(.data[[death_col]], na.rm = TRUE), pop = sum(.data[[pop_col]], na.rm = TRUE), .groups = "drop") %>%
    compute_asr("deaths", "pop", "Age years categorical")
  list(asr_cases = asr_cases, asr_deaths = asr_deaths)
}

asr_results <- list(
  Unadjusted = compute_asr_all_methods(Rehab_only, "cases_unadjusted", "deaths_unadjusted", "population_total"),
  Method1    = compute_asr_all_methods(Rehab_only, "method1_cases", "deaths_method1", "population_total"),
  Method2    = compute_asr_all_methods(Rehab_only, "method2_cases", "deaths_method2", "population_total"),
  Method3    = compute_asr_all_methods(Rehab_only, "method3_cases", "deaths_method3", "population_total"),
  Method1b   = compute_asr_all_methods(Rehab_only, "method1b_cases", "deaths_method1b", "population_total"),
  Method5    = compute_asr_all_methods(Rehab_only, "method5_cases", "deaths_method5", "population_total"),
  Method0    = compute_asr_all_methods(Rehab_only, "method0_cases", "deaths_method0", "population_total")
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

rename_burden <- function(df) {
  df |>
    rename_with(~str_replace(.x, "unadjusted", "observed"), contains("unadjusted")) |>
    rename_with(
      ~str_replace_all(
        .x,
        c(
          "method1b" = "facility_weighting_Level4_6_method",   # longer pattern FIRST
          "method1"  = "facility_weighting_level2_6_method",
          "method2"  = "weighting_by_probable_facility_catchment_method",
          "method3"  = "weighting_by_probable_bedcapacity",
          "method5"  = "MOH718_reporting_rate",
          "method0"  = "khis_adjustedregate"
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
  "Rehabilitation Package for Drug and Substance Abuse (DSA)","INTERV-2026-03-25_0015"
  
)

add_intervention <- function(df) {
  df %>% crossing(intervention) %>% arrange(`Intervention No`) %>%
    dplyr::select(`Intervention No`, intervention_name, everything())
}

Rehabilitation_complete1 <- Rehab_only %>% add_intervention()
national_summary1  <- national_summary %>% add_intervention()
annual_totals1      <- annual_totals %>% add_intervention()
summary_by_method1  <- summary_by_method %>% add_intervention()
summary_by_method_by_condition1 <- summary_by_method_by_condition %>% add_intervention()
asr_summary1        <- asr_summary %>% add_intervention()


## rename the calumns
Rehabilitation_complete1<-rename_burden(Rehabilitation_complete1)
national_summary1<-rename_burden(national_summary1)
annual_totals1 <-rename_burden(annual_totals1 )
summary_by_method1<-rename_burden(summary_by_method1)
summary_by_method_by_condition1<-rename_burden(summary_by_method_by_condition1)
asr_summary1<-rename_burden( asr_summary1)


## Save the outputs
write_sheet(wb, "Rehabilitation_complete", Rehabilitation_complete1)
write_sheet(wb, "National_Summary", national_summary1)
write_sheet(wb, "Annual_Totals", annual_totals1)
write_sheet(wb, "Summary_by_Method", summary_by_method1)
write_sheet(wb, "Summary_by_Method_by_Condition", summary_by_method_by_condition1)
write_sheet(wb, "ASR_Summary", asr_summary1)

# 15.2 County-level summaries
county_summary <- Rehabilitation_complete1 %>%
  group_by(county, Year, Level5) %>%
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
method_comparison <- Rehabilitation_complete %>%
  filter(!is.na(Level5)) %>%
  group_by(Year, Level5) %>%
  summarise(
    Population = sum(unique(population_total), na.rm = TRUE),
    morbidity_unadjusted = sum(cases_unadjusted),
    morbidity_khis_adjusted_cases = sum(method0_cases, na.rm = TRUE),
    mortality_unadjusted = sum(deaths_unadjusted),
    mortality_khis_adjusted_cases = sum(deaths_method0, na.rm = TRUE),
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

metadata <- tribble(
  ~Parameter, ~Value,
  "Disease", DISEASE_CONFIG$label,
  "ICD-11 Code", DISEASE_CONFIG$icd11,
  "Disability Weight", as.character(DISEASE_CONFIG$dw),
  "DW Source", DISEASE_CONFIG$dw_source,
  "Relative Risk (RR)", as.character(DISEASE_CONFIG$rr),
  "RR Source", DISEASE_CONFIG$rr_source,
  "Time Period", paste(DISEASE_CONFIG$year_start, "-", DISEASE_CONFIG$year_end),
  "Data Source", "DHIS2 M&M Tracker + KHIS Aggregate",
  "Methods Applied", paste(DISEASE_CONFIG$methods, collapse = ", "),
  "YLD Formula", "Prevalence (per 100,000) x Disability Weight",
  "YLL Formula", "Deaths x Remaining Life Expectancy (KNBS)",
  "DALYs Formula", "YLL + YLD",
  "CI Method", "Exact Mid-P Poisson (95% CI)",
  "PAF Method", "Levin's Formula: P(RR-1)/[P(RR-1)+1]",
  "Standardization", "Direct Age-Standardization (weighted against this dataset's own observed county-year population, not an external reference population)",
  "Rate Population Basis", "Summary_by_Method rates use a POOLED 2022-2025 population denominator; Annual_Totals uses per-year population",
  "KHIS Data Used", "Yes - MOH 705 A & B Outpatient summaries",
  "Date Generated", format(Sys.Date(), "%d %B %Y"),
  "R Version", as.character(getRversion()),
  "Platform", ifelse(.Platform$OS.type == "windows", "Windows", "Unix/Linux")
)
write_sheet(wb, "Metadata", metadata)


saveWorkbook(wb, file = OUTPUT_FILE, overwrite = TRUE)
cat("\n✅ Excel file saved:\n  ", normalizePath(OUTPUT_FILE), "\n")

cat("\n", rep("=", 100), "\n", sep = "")
cat("Rehabilitation - BURDEN OF DISEASE - FINAL SUMMARY\n")
cat(rep("=", 100), "\n\n", sep = "")
##############
# -----------------------------------------------------------------------------
# 16. VERIFICATION OF CASE COUNTS
# -----------------------------------------------------------------------------
cat("\n", rep("=", 100), "\n", sep = "")
cat("CASE COUNT VERIFICATION\n")
cat(rep("=", 100), "\n\n", sep = "")

# Total from raw
cat("Rehabilitation_raw records:", nrow(Rehabilitation_raw), "\n")

# Total from combined_data
cat("combined_data cases_total sum:", 
    sum(combined_data$cases_total, na.rm = TRUE), "\n")

# Total from Rehabilitation_complete (morbidity only)
cat("Rehabilitation_complete cases_unadjusted sum:", 
    sum(Rehabilitation_complete$cases_unadjusted, na.rm = TRUE), "\n")

# Total from Rehabilitation_complete (deaths only)
cat("Rehabilitation_complete deaths_unadjusted sum:", 
    sum(Rehabilitation_complete$deaths_unadjusted, na.rm = TRUE), "\n")

# Combined total
cat("Total (cases + deaths):", 
    sum(Rehabilitation_complete$cases_unadjusted, na.rm = TRUE) + 
      sum(Rehabilitation_complete$deaths_unadjusted, na.rm = TRUE), "\n")

# By year
cat("\nBy year:\n")
Rehabilitation_complete %>%
  group_by(Year, Level5
           ) %>%
  summarise(
    Morbidity = sum(cases_unadjusted, na.rm = TRUE),
    Mortality = sum(deaths_unadjusted, na.rm = TRUE),
    Total = Morbidity + Mortality,
    .groups = "drop"
  ) %>%
  print()

## Add all the plots here for visualizations


