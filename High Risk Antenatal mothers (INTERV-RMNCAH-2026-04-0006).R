# =============================================================================
# INTERV-2026-03-23-0005 BURDEN OF DISEASE ANALYSIS - COMPLETE IMPLEMENTATION High-Risk Antenatal Mothers - Level 6 Facilities Package
# =============================================================================
# DISEASE: High-Risk Antenatal Mothers – Level 6 Facilities Package
# ICD-11: ka00.y,jb44.3,ja20.1,ja20.3,ja63,ja23,ja21,ja8b,ka02.0,ja8a.2,ja8c,jb08.3,ja89.3,ga15.6,ja61.3
# DISABILITY WEIGHT: 0.051 (GBD 2019)
# RR FOR MORTALITY: 3.0 (GBD 2019)
# DATA SOURCE: DHIS2 M&M Tracker only (NO KHIS Aggregate)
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
  code_pattern = "ka00.y,jb44.3,ja20.1,ja20.3,ja63,ja23,ja21,ja8b,ka02.0,ja8a.2,ja8c,jb08.3,ja89.3,ga15.6,ja61.3|Ja24",
  label        = "High-Risk Antenatal Mothers",
  icd11        = "ka00.y,jb44.3,ja20.1,ja20.3,ja63,ja23,ja21,ja8b,ka02.0,ja8a.2,ja8c,jb08.3,ja89.3,ga15.6,ja61.3",
  dw           = 0.324,    
  rr           = 1.0,
  year_start   = 2022,
  year_end     = 2025,
  dw_source    = "GBD 2019",
  rr_source    = "GBD 2019",
  methods      = c("Unadjusted", "M1_Facility", "M2_Catchment",
                   "M3_BedCapacity", "M1b_Level4-6", "M5_MOH718")
)

OUTPUT_CONFIG <- list(
  dir        = "Outputs",
  prefix     = "High-Risk Antenatal Mothers",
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
# population <-readxl:: read_excel("Life_Expenctancy (1).xlsx")

population1 <- population %>%
  group_by(county, year_le, age_group, sex) %>%
  summarise(
    pop             = sum(population, na.rm = TRUE),
    life_expectancy = first(life_expectancy),
    .groups = "drop"
  ) %>%
  mutate(county = case_when(county == "Elgeyo-\n Marakwet" ~ "Elgeyo Marakwet", TRUE ~ county)) %>%
  ungroup()

STRATA_KEYS <- c("county", "Year", "gender", "Age years categorical", "M&MCCoD  Reporting Mode")
POP_KEYS <- c("county", "Year" = "year_le", "Age years categorical" = "age_group", "gender" = "sex")

# -----------------------------------------------------------------------------
# 5. DATA PREPARATION - High-Risk Antenatal Mothers
# -----------------------------------------------------------------------------
cat("[1] High-Risk Antenatal Mothers records from DHIS2...\n")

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
  )|>
  mutate(
    ## Replace NAs on level6 with what is level 5 or level 4
    Level6a=case_when(is.na(Level6)~Level5,
                      is.na(Level5)~Level4, 
                      TRUE~Level6))

High_Risk_Antenatal_raw <- df_dfs %>%
  filter(Level3=="Delivery"|grepl("ka00.y|jb44.3|ja20.1|ja20.3|ja63|ja23|ja21|ja8b|ka02.0|ja8a.2|ja8c|jb08.3|ja89.3|ga15.6|ja61.3|ja24",
  Final_Code, ignore.case = TRUE)) %>%
  mutate(
    `Organisation unit code` = as.character(`Organisation unit code`),
    icd_category = case_when(
      grepl("jb2", Final_Code, ignore.case = TRUE)~ "not high risk",
      grepl("ka00.y",    Final_Code, ignore.case = TRUE) ~ "ka00.y    - Fetus or newborn affected by other specified maternal condition", #0.178
      grepl("jb44.3",  Final_Code, ignore.case = TRUE)  ~ "jb44.3  - Cardiomyopathy in the puerperium",     #0.138                      
      grepl("ja20.1",    Final_Code, ignore.case = TRUE) ~ "ja20.1    - Pre-existing hypertensive heart disease",      #0.312
      grepl("ja20.3",    Final_Code, ignore.case = TRUE) ~ "ja20.3    - Pre-existing hypertensive heart and renal disease",   #0.051 
      grepl("ja63",    Final_Code, ignore.case = TRUE)   ~ "ja63    - Diabetes mellitus in pregnancy",   #0.051
      grepl("ja23",    Final_Code, ignore.case = TRUE) ~ "ja23    - Gestational hypertension",   #0.051
      grepl("ja24",    Final_Code, ignore.case = TRUE) ~ "ja24    - Pre-eclampsia",   #0.051
      grepl("ja21",    Final_Code, ignore.case = TRUE) ~ "ja21    - Pre-eclampsia superimposed on chronic hypertension",   #0.051
      grepl("ja8b",    Final_Code, ignore.case = TRUE) ~ "ja8b    - Maternal care related to placenta praevia or low lying placenta",   #0.051
      grepl("ka02.0",    Final_Code, ignore.case = TRUE) ~ "ka02.0    - Fetus or newborn affected by placenta praevia",   #0.051
      grepl("ja8a.2",    Final_Code, ignore.case = TRUE) ~ "ja8a.2    - Morbidly adherent placenta",   #0.051
      grepl("ja8c",    Final_Code, ignore.case = TRUE) ~ "ja8c    - Maternal care related to premature separation of placenta",   #0.051
      grepl("jb08.3",    Final_Code, ignore.case = TRUE) ~ "jb08.3    - Labour or delivery complicated by vasa praevia",   #0.051
      grepl("ja89.3",    Final_Code, ignore.case = TRUE) ~ "ja89.3    - Preterm premature rupture of membranes",   #0.051
      grepl("ga15.6",    Final_Code, ignore.case = TRUE) ~ "ga15.6    - Incompetence of cervix uteri",   #0.051
      grepl("ja61.3",    Final_Code, ignore.case = TRUE) ~ "ja61.3    - Deep phlebothrombosis in pregnancy",   #0.051
      TRUE ~ "High_Risk_Antenatal_Mothers"
    ),
    group_icd_category = case_when(
      grepl("jb22|jb20", Final_Code, ignore.case = TRUE) ~ "Total_deliveries",
      TRUE ~ "High_risk_cases"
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
  mutate(`Age years categorical` = fix_age_groups(`Age years categorical`)) %>%
  filter(`Age years categorical` %in% c("15-19","20-24","25-29","30-34","35-39","40-44","45-49")) %>%
  filter(gender == "female") %>%
  filter(Year >= DISEASE_CONFIG$year_start, Year <= DISEASE_CONFIG$year_end) %>%
  mutate(
    dw = case_when(
      str_detect(Final_Code, "ka00.y")   ~ 0.178,  # Fetus/newborn affected by other maternal condition
      str_detect(Final_Code, "jb44.3")   ~ 0.138,  # Cardiomyopathy in the puerperium
      str_detect(Final_Code, "ja20.1")   ~ 0.312,  # Pre-existing hypertensive heart disease
      str_detect(Final_Code, "ja20.3")   ~ 0.051,  # Pre-existing hypertensive heart + renal disease
      str_detect(Final_Code, "ja63")     ~ 0.051,  # Diabetes mellitus in pregnancy
      str_detect(Final_Code, "ja23")     ~ 0.058,  # Gestational hypertension
      str_detect(Final_Code, "ja24")     ~ 0.178,  # Pre-eclampsia
      str_detect(Final_Code, "ja21")     ~ 0.051,  # Pre-eclampsia superimposed on chronic HTN
      str_detect(Final_Code, "ja8b")     ~ 0.051,  # Placenta praevia / low-lying placenta
      str_detect(Final_Code, "ka02.0")   ~ 0.051,  # Fetus/newborn affected by placenta praevia
      str_detect(Final_Code, "ja8a.2")   ~ 0.051,  # Morbidly adherent placenta
      str_detect(Final_Code, "ja8c")     ~ 0.051,  # Premature separation of placenta
      str_detect(Final_Code, "jb08.3")   ~ 0.051,  # Vasa praevia
      str_detect(Final_Code, "ja89.3")   ~ 0.051,  # Preterm premature rupture of membranes
      str_detect(Final_Code, "ga15.6")   ~ 0.051,  # Incompetence of cervix uteri
      str_detect(Final_Code, "ja61.3")   ~ 0.051,  # Deep phlebothrombosis in pregnancy
      TRUE ~ NA_real_
    )
  ) %>%
  rename(keph_level_name = keph_level_name.x, county = county.x)

cat("   Records found:", nrow(High_Risk_Antenatal_raw ), "\n")

# -----------------------------------------------------------------------------
# 6. KHIS AGGREGATE DATA TRIANGULATION
# -----------------------------------------------------------------------------
summary_High_Risk_Antenatal_complication <- High_Risk_Antenatal_raw %>%
  count(Year, county, gender, `Age years categorical`, `M&MCCoD  Reporting Mode`, group_icd_category,Level6a) %>%
  ungroup() %>%
  arrange(`M&MCCoD  Reporting Mode`)

county_summary <- summary_High_Risk_Antenatal_complication %>%
  group_by(Year, county, group_icd_category) %>%
  summarise(cases = sum(n), .groups = "drop") %>%
  pivot_wider(names_from = group_icd_category, values_from = cases, values_fill = 0)
cat("\n[3] Loading KHIS aggregate data for triangulation...\n")

population_denominator <- readr::read_csv("Outputs/skilled deliveries.csv")

# NOTE (2026-08-15): use Total Skilled Deliveries only - do not add Skilled
# Deliveries Missed Opportunities on top of it.
denominator <- population_denominator %>%
  mutate(
    estimated_pregnant = `Total Skilled Deliveries`
  ) %>%
  dplyr::select(
    county,
    year = Year, 
    High_Risk_Antenatal_pop = estimated_pregnant,
    #total_deliveries = `Total deliveries`  # Rename to avoid conflicts
  )

khis_agg <- denominator

# Now the join and mutate should work
High_Risk_Antenatal_data <- county_summary %>%
  left_join(khis_agg, by = c("county", "Year" = "year")) %>%
  mutate(
    mult_fac = safe_div(High_risk_cases, (Total_deliveries + High_risk_cases))
  )

# View the first few rows to verify
print(head(High_Risk_Antenatal_data))
mtd0_est <- summary_High_Risk_Antenatal_complication %>%
  mutate(total = sum(n), proportion = safe_div(n, total), .by = c(Year, county)) %>%
  ungroup() %>%
  left_join(High_Risk_Antenatal_data, by = c("county", "Year")) %>%
  mutate(estimated_cases = round(High_Risk_Antenatal_pop * proportion, 0)) %>%
  ungroup() %>%
  dplyr::select(
    Year, county, gender, `Age years categorical`, `M&MCCoD  Reporting Mode`, group_icd_category,Level6a,
    KHIS_Tracker = n, KHIS_Aggregate = High_Risk_Antenatal_pop,
    KHIS_Aggregate_adjusted_cases = High_Risk_Antenatal_pop,
    multiplying_factor = mult_fac,
    estimated_cases
  ) %>%
  mutate(multiplying_factor = round(multiplying_factor, 2))

cat("   KHIS triangulation complete\n")

# FIX 2b: deduplicated county-year KHIS diagnostic (real reporting ratio,
# not the same value re-summed across every age/reporting-mode row).
khis_reporting_diagnostic <- mtd0_est %>%
  distinct(Year, county, KHIS_Aggregate) %>%
  left_join(
    summary_High_Risk_Antenatal_complication %>%
      group_by(Year, county) %>%
      summarise(Tracker_Total_County = sum(n), .groups = "drop"),
    by = c("Year", "county")
  ) %>%
  group_by(Year) %>%
  summarise(
    KHIS_Total = sum(KHIS_Aggregate, na.rm = TRUE),
    Tracker_Total = sum(Tracker_Total_County, na.rm = TRUE),
    Ratio = round(safe_div(KHIS_Total, Tracker_Total), 2),
    .groups = "drop"
  )

cat("\n[3b] KHIS reporting-completeness diagnostic (deduplicated):\n")
print(khis_reporting_diagnostic)

# -----------------------------------------------------------------------------
# 7. CASE ESTIMATION METHODS
# -----------------------------------------------------------------------------
cat("\n[6] Computing case estimates using all methods...\n")

aggregate_cases_pop <- function(df) {
  df %>%
    group_by(county, Year, gender, keph_level_name, group_icd_category,
             `Age years categorical`, `M&MCCoD  Reporting Mode`, Level6a) %>%
    summarise(cases = sum(number), .groups = "drop",
              dw=mean(dw,na.rm=T)) %>%
    mutate(
      `M&MCCoD  Reporting Mode` = case_when(
        `M&MCCoD  Reporting Mode` %in% c("Mortality", "Bid", "Unknown") ~ "Mortality",
        TRUE ~ `M&MCCoD  Reporting Mode`
      )
    )
}

mtd1 <- High_Risk_Antenatal_raw %>%
  aggregate_cases_pop() %>%
  left_join(weightings %>% dplyr::select(county, `Keph level`, weights_by_facility),
            by = c("county", "keph_level_name" = "Keph level")) %>%
  mutate(cases_weighted = round(safe_div(cases, weights_by_facility), 0)) %>%
  group_by(county, gender, `Age years categorical`, Year, `M&MCCoD  Reporting Mode`, group_icd_category, Level6a) %>%
  summarise(cases_total = sum(cases, na.rm = TRUE), estimated_cases_total = sum(cases_weighted, na.rm = TRUE),
            dw=mean(dw,na.rm=TRUE),.groups = "drop") %>%
  left_join(khis_agg, by = c("Year" = "year", "county"))

mtd2 <- High_Risk_Antenatal_raw %>%
  aggregate_cases_pop() %>%
  left_join(weightings %>% dplyr::select(county, `Keph level`, weight_by_catchment_pop) %>% filter(!is.na(weight_by_catchment_pop)),
            by = c("county", "keph_level_name" = "Keph level")) %>%
  mutate(cases_weighted = round(safe_div(cases, weight_by_catchment_pop), 0)) %>%
  group_by(county, gender, `Age years categorical`, Year, `M&MCCoD  Reporting Mode`, group_icd_category,Level6a) %>%
  summarise(cases_total = sum(cases, na.rm = TRUE), estimated_cases_total = sum(cases_weighted, na.rm = TRUE),dw=mean(dw,na.rm=TRUE), .groups = "drop") %>%
  left_join(khis_agg, by = c("Year" = "year", "county"))

mtd3 <- High_Risk_Antenatal_raw %>%
  aggregate_cases_pop() %>%
  left_join(weightings %>% dplyr::select(county, weght_by_bedcapacity) %>% filter(!is.na(weght_by_bedcapacity)), by = "county") %>%
  mutate(cases_weighted = round(safe_div(cases, weght_by_bedcapacity), 0)) %>%
  group_by(county, gender, `Age years categorical`, Year, `M&MCCoD  Reporting Mode`, group_icd_category,Level6a) %>%
  summarise(cases_total = sum(cases, na.rm = TRUE), estimated_cases_total = sum(cases_weighted, na.rm = TRUE),dw=mean(dw,na.rm=TRUE), .groups = "drop") %>%
  left_join(khis_agg, by = c("Year" = "year", "county"))


mtd1b <- High_Risk_Antenatal_raw %>%
  aggregate_cases_pop() %>%
  left_join(weightings %>% dplyr::select(county, `weights by_level_4_6`) %>% filter(!is.na(`weights by_level_4_6`)), by = "county") %>%
  mutate(cases_weighted = round(safe_div(cases, `weights by_level_4_6`), 0)) %>%
  group_by(county, gender, `Age years categorical`, Year, `M&MCCoD  Reporting Mode`, group_icd_category,Level6a) %>%
  summarise(cases_total = sum(cases, na.rm = TRUE), estimated_cases_total = sum(cases_weighted, na.rm = TRUE),dw=mean(dw,na.rm=TRUE), .groups = "drop") %>%
  left_join(khis_agg, by = c("Year" = "year", "county")) %>%
  rename(group_icd_category_level6_method = estimated_cases_total)

mtd5 <- High_Risk_Antenatal_raw %>%
  aggregate_cases_pop() %>%
  left_join(moh_718_rate, by = c("Year" = "year", "county")) %>%
  mutate(cases_weighted = round(safe_div(cases, rate1 / 100), 0)) %>%
  group_by(county, gender, `Age years categorical`, Year, `M&MCCoD  Reporting Mode`, group_icd_category,Level6a) %>%
  summarise(cases_total = sum(cases, na.rm = TRUE), estimated_cases_total = sum(cases_weighted, na.rm = TRUE),dw=mean(dw,na.rm=TRUE), .groups = "drop") %>%
  left_join(khis_agg, by = c("Year" = "year", "county")) %>%
  rename(MOH_718_reporting_rate = estimated_cases_total)

combined_data <- mtd1 %>%
  left_join(mtd2 %>% dplyr::select(-cases_total, -High_Risk_Antenatal_pop) %>% rename(mtd2 = estimated_cases_total),
            by = c("county","Year","gender","Age years categorical","M&MCCoD  Reporting Mode","group_icd_category","Level6a")) %>%
  left_join(mtd3 %>% dplyr::select(-cases_total, -High_Risk_Antenatal_pop) %>% rename(mtd3 = estimated_cases_total),
            by = c("county","Year","gender","Age years categorical","M&MCCoD  Reporting Mode","group_icd_category","Level6a")) %>%
  left_join(mtd1b %>% dplyr::select(-cases_total, -High_Risk_Antenatal_pop),
            by = c("county","Year","gender","Age years categorical","M&MCCoD  Reporting Mode","group_icd_category","Level6a")) %>%
  left_join(mtd5 %>% dplyr::select(-cases_total, -High_Risk_Antenatal_pop),
            by = c("county","Year","gender","Age years categorical","M&MCCoD  Reporting Mode","group_icd_category","Level6a")) %>%
  left_join(mtd0_est, by = c("county","Year","gender","Age years categorical","M&MCCoD  Reporting Mode","group_icd_category","Level6a"))

cat("\n[5] Annual case totals by method:\n")
combined_data %>%
  group_by(Year, group_icd_category,Level6a) %>%
  summarise(
    Unadjusted = sum(cases_total, na.rm = TRUE), Method1 = sum(estimated_cases_total, na.rm = TRUE),
    Method2 = sum(mtd2, na.rm = TRUE), Method3 = sum(mtd3, na.rm = TRUE),
    Method1b = sum(group_icd_category_level6_method, na.rm = TRUE), Method5 = sum(MOH_718_reporting_rate, na.rm = TRUE),
    KHIS = sum(estimated_cases, na.rm = TRUE), .groups = "drop"
  ) %>%
  print()

# -----------------------------------------------------------------------------
# 8. MORBIDITY ANALYSIS (YLD)  -- FIX 1: uses DISEASE_CONFIG$dw, not 0.051
# -----------------------------------------------------------------------------
cat("\n[6] Computing morbidity (YLD)...\n")

DW <- DISEASE_CONFIG$dw

morbidity_data <- combined_data %>%
  filter(`M&MCCoD  Reporting Mode` == "Morbidity") %>%
  group_by(county, Year, gender, `Age years categorical`, group_icd_category, Level6a) %>%
  summarise(
    population_total = first(High_Risk_Antenatal_pop, na.rm = TRUE),
    cases_unadjusted = sum(cases_total, na.rm = TRUE),
    method1_cases = sum(estimated_cases_total, na.rm = TRUE),
    method2_cases = sum(mtd2, na.rm = TRUE),
    method3_cases = sum(mtd3, na.rm = TRUE),
    method1b_cases = sum(group_icd_category_level6_method, na.rm = TRUE),
    method5_cases = sum(MOH_718_reporting_rate, na.rm = TRUE),
    method0_cases = sum(estimated_cases, na.rm = TRUE),
    DW=mean(dw,na.rm=TRUE),
    .groups = "drop"
  ) %>%
  mutate(
    prev_unadjusted = round(safe_div(cases_unadjusted, population_total) * 1e5, 3),
    prev_method1 = round(safe_div(method1_cases, population_total) * 1e5, 3),
    prev_method2 = round(safe_div(method2_cases, population_total) * 1e5, 3),
    prev_method3 = round(safe_div(method3_cases, population_total) * 1e5, 3),
    prev_method1b = round(safe_div(method1b_cases, population_total) * 1e5, 3),
    prev_method5 = round(safe_div(method5_cases, population_total) * 1e5, 3),
    prev_method0 = round(safe_div(method0_cases, population_total) * 1e5, 3),
    
    # FIX 1: DISEASE_CONFIG$dw (0.324) instead of hardcoded 0.051
    yld_unadjusted = cases_unadjusted * DW,
    yld_method1     = method1_cases * DW,
    yld_method2     = method2_cases * DW,
    yld_method3     = method3_cases * DW,
    yld_method1b    = method1b_cases * DW,
    yld_method5     = method5_cases * DW,
    yld_method0     = method0_cases * DW,
    
    yld_unadjusted_rate = prev_unadjusted * DW,
    yld_method1_rate    = prev_method1 * DW,
    yld_method2_rate    = prev_method2 * DW,
    yld_method3_rate    = prev_method3 * DW,
    yld_method1b_rate   = prev_method1b * DW,
    yld_method5_rate    = prev_method5 * DW,
    yld_method0_rate    = prev_method0 * DW
  )

# -----------------------------------------------------------------------------
# 9. MORTALITY ANALYSIS (YLL)
# -----------------------------------------------------------------------------
cat("\n[7] Computing mortality (YLL)...\n")

life_expectancy <- fread("https://warehouse.cema.africa/api/v2/dataset/life-expenctancy/CKmbjJIQYe0?fmt=csv") %>%
  filter(sex == "female")
if (interactive()) View(life_expectancy)
mortality_data <- combined_data %>%
  filter(`M&MCCoD  Reporting Mode` == "Mortality") %>%
  group_by(county, Year, gender, `Age years categorical`, group_icd_category, Level6a) %>%
  summarise(
    deaths_unadjusted = sum(cases_total, na.rm = TRUE),
    deaths_method1 = sum(estimated_cases_total, na.rm = TRUE),
    deaths_method2 = sum(mtd2, na.rm = TRUE),
    deaths_method3 = sum(mtd3, na.rm = TRUE),
    deaths_method1b = sum(group_icd_category_level6_method, na.rm = TRUE),
    deaths_method5 = sum(MOH_718_reporting_rate, na.rm = TRUE),
    population = first(High_Risk_Antenatal_pop, na.rm = TRUE),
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
    
    yll_rate_unadjusted = safe_div(deaths_unadjusted, population) * 1e5 * life_expectancy,
    yll_rate_method1 = safe_div(deaths_method1, population) * 1e5 * life_expectancy,
    yll_rate_method2 = safe_div(deaths_method2, population) * 1e5 * life_expectancy,
    yll_rate_method3 = safe_div(deaths_method3, population) * 1e5 * life_expectancy,
    yll_rate_method1b = safe_div(deaths_method1b, population) * 1e5 * life_expectancy,
    yll_rate_method5 = safe_div(deaths_method5, population) * 1e5 * life_expectancy,
    yll_rate_method0 = safe_div(deaths_method0, population) * 1e5 * life_expectancy
  )

# -----------------------------------------------------------------------------
# 10. COMPLETE High-Risk Antenatal Mothers DATAFRAME (DALYs)
# -----------------------------------------------------------------------------
cat("\n[8] Building complete High-Risk Antenatal Mothers dataframe with DALYs...\n")

High_Risk_Antenatal_complete <- morbidity_data %>%
  full_join(
    mortality_data,
    by = c("county","Year","gender","Age years categorical","group_icd_category","population_total"="population","Level6a")
  ) %>%
  mutate(
    across(where(is.numeric), ~ replace_na(.x, 0)),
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

cat("   Complete dataset rows:", nrow(High_Risk_Antenatal_complete), "\n")

# -----------------------------------------------------------------------------
# 11. NATIONAL SUMMARY
# -----------------------------------------------------------------------------
cat("\n[9] Generating national summary...\n")

pop_data <- High_Risk_Antenatal_complete %>%
  distinct(Year, county, .keep_all = TRUE) %>%
  dplyr::select(county, Year, population_total) %>%
  group_by(Year) %>%
  summarise(tt = sum(population_total))

national_summary <- High_Risk_Antenatal_complete %>%
  filter(!is.na(gender), !is.na(`Age years categorical`), group_icd_category != "Total_deliveries") %>%
  group_by(Year, gender, `Age years categorical`, group_icd_category) %>%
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
  group_by(Year, group_icd_category) %>%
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
    High_Risk_Antenatal_complete %>%
      group_by(Year) %>%
      summarise(population = sum(unique(population_total))),
    by = "Year"
  ) %>%
  dplyr::select(-group_icd_category)

cat("\n=== High-Risk Antenatal Mothers Annual Totals ===\n")
print(annual_totals)

Maternal__complications_annual_totals <- annual_totals %>%
  mutate(Maternal__complications_total = cases_unadjusted + deaths_unadjusted)

Maternal__complications_to_cases <- Maternal__complications_annual_totals %>%
  dplyr::select(Year, Maternal__complications_total, population, deaths_unadjusted, cases_unadjusted) %>%
  mutate(
    proportions_cases = Maternal__complications_total / population,
    prop_deaths_to_cases = deaths_unadjusted / Maternal__complications_total,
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
total_population_pooled_2022_2025 <- High_Risk_Antenatal_complete %>%
  filter(!is.na(group_icd_category)) %>%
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

High_Risk_Antenatal_Mothers_only <- High_Risk_Antenatal_complete %>%
  filter(!is.na(group_icd_category) & group_icd_category != "Total_deliveries")

# FIX 3: "Unadjusted" computed once, not twice
summary_by_method <- bind_rows(
  compute_method_summary(High_Risk_Antenatal_Mothers_only, "cases_unadjusted", "deaths_unadjusted",
                         "yld_unadjusted", "yll_unadjusted", "dalys_unadjusted", "daly_rate_unadjusted", "Unadjusted"),
  compute_method_summary(High_Risk_Antenatal_Mothers_only, "method1_cases", "deaths_method1",
                         "yld_method1", "yll_method1", "dalys_method1", "daly_rate_method1", "Method 1 (Facility)"),
  compute_method_summary(High_Risk_Antenatal_Mothers_only, "method2_cases", "deaths_method2",
                         "yld_method2", "yll_method2", "dalys_method2", "daly_rate_method2", "Method 2 (Catchment)"),
  compute_method_summary(High_Risk_Antenatal_Mothers_only, "method3_cases", "deaths_method3",
                         "yld_method3", "yll_method3", "dalys_method3", "daly_rate_method3", "Method 3 (Bed Capacity)"),
  compute_method_summary(High_Risk_Antenatal_Mothers_only, "method1b_cases", "deaths_method1b",
                         "yld_method1b", "yll_method1b", "dalys_method1b", "daly_rate_method1b", "Method 1b (Level 4-6)"),
  compute_method_summary(High_Risk_Antenatal_Mothers_only, "method5_cases", "deaths_method5",
                         "yld_method5", "yll_method5", "dalys_method5", "daly_rate_method5", "Method 5 (MOH 718)"),
  compute_method_summary(High_Risk_Antenatal_Mothers_only, "method0_cases", "deaths_method0",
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
  Unadjusted = compute_asr_all_methods(High_Risk_Antenatal_Mothers_only, "cases_unadjusted", "deaths_unadjusted", "population_total"),
  Method1    = compute_asr_all_methods(High_Risk_Antenatal_Mothers_only, "method1_cases", "deaths_method1", "population_total"),
  Method2    = compute_asr_all_methods(High_Risk_Antenatal_Mothers_only, "method2_cases", "deaths_method2", "population_total"),
  Method3    = compute_asr_all_methods(High_Risk_Antenatal_Mothers_only, "method3_cases", "deaths_method3", "population_total"),
  Method1b   = compute_asr_all_methods(High_Risk_Antenatal_Mothers_only, "method1b_cases", "deaths_method1b", "population_total"),
  Method5    = compute_asr_all_methods(High_Risk_Antenatal_Mothers_only, "method5_cases", "deaths_method5", "population_total"),
  Method0    = compute_asr_all_methods(High_Risk_Antenatal_Mothers_only, "method0_cases", "deaths_method0", "population_total")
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
          "method1b"="facility_weighting_level4_6_method",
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
  "High-Risk Antenatal Mothers - Level 6 Facilities Package","INTERV-2026-03-23-0005"

)

add_intervention <- function(df) {
  df %>% crossing(intervention) %>% arrange(`Intervention No`) %>%
    dplyr::select(`Intervention No`, intervention_name, everything())
}

High_Risk_Antenatal_complete1 <- High_Risk_Antenatal_Mothers_only %>% add_intervention()
national_summary1  <- national_summary %>% add_intervention()
annual_totals1      <- annual_totals %>% add_intervention()
summary_by_method1  <- summary_by_method %>% add_intervention()
asr_summary1        <- asr_summary %>% add_intervention()


## rename the calumns
High_Risk_Antenatal_complete1<-rename_burden(High_Risk_Antenatal_complete1)
national_summary1<-rename_burden(national_summary1)
annual_totals1 <-rename_burden(annual_totals1 )
summary_by_method1<-rename_burden(summary_by_method1)
asr_summary1<-rename_burden( asr_summary1)


## Save the outputs
write_sheet(wb, "High_Risk_Antenatal_complete", High_Risk_Antenatal_complete1)
write_sheet(wb, "National_Summary", national_summary1)
write_sheet(wb, "Annual_Totals", annual_totals1)
write_sheet(wb, "Summary_by_Method", summary_by_method1)
write_sheet(wb, "ASR_Summary", asr_summary1)

# 15.2 County-level summaries
county_summary <- High_Risk_Antenatal_complete1 %>%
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

# 15.2b Overall summary by Level6a, broken out by method (high-risk cases only).
# Built from the same rows as Summary_by_Method, at the same granularity minus
# Level6a -- so summing any method's column across all Level6a rows reproduces
# that method's point estimate in Summary_by_Method exactly.
level6a_summary <- High_Risk_Antenatal_Mothers_only %>%
  group_by(Level6a) %>%
  summarise(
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
    .groups = "drop"
  ) %>%
  arrange(desc(dalys_unadjusted)) %>%
  add_intervention()
level6a_summary <- rename_burden(level6a_summary)
write_sheet(wb, "Overall_Summary_by_Level6a", level6a_summary)

# 15.3 Method comparison  -- FIX 2a: unique() added to Population
method_comparison <- High_Risk_Antenatal_complete %>%
  filter(!is.na(group_icd_category), group_icd_category != "Total_deliveries") %>%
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
mtd0_est_export <- mtd0_est %>%
  filter(!is.na(group_icd_category), group_icd_category != "Total_deliveries") %>%
  add_intervention()

mtd0_est_export<-rename_burden(mtd0_est_export)

write_sheet(wb, "KHIS_Triangulation", mtd0_est_export)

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
cat("High-Risk Antenatal Mothers - BURDEN OF DISEASE - FINAL SUMMARY\n")
cat(rep("=", 100), "\n\n", sep = "")
print(annual_totals)
print(khis_reporting_diagnostic)

