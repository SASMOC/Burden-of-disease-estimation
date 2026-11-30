# =============================================================================
# INTERV-2026-03-23-0003	Caffeine Citrate - Daily Charge for Preterm Babies  BURDEN OF DISEASE ANALYSIS - COMPLETE IMPLEMENTATION 
# DISEASE: Apnoea of prematurity (AOP) for in preterm neonates (Various ICD-11 Codes)
# ICD-11: kb23
# DISABILITY WEIGHT: 0.552 (GBD 2019)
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

# Load required libraries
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

# -----------------------------------------------------------------------------
# 2. DISEASE-SPECIFIC CONSTANTS
# -----------------------------------------------------------------------------

DISEASE_CONFIG <- list(
  code_pattern = "KB2A|KA21",
  label = "INTERV-2026-03-23-0003	Caffeine Citrate - Daily Charge for Preterm Babies",
  icd11 = "KB2A",
  dw = 0.197,## Mild to severe respiratory distress syndrome of newborn (GBD 2019) is 0.051 - 0.408
  rr = 1.0,
  year_start = 2022,
  year_end = 2025,
  dw_source = "GBD 2019",
  rr_source = "GBD 2019",
  methods = c("Unadjusted", "M1_Facility", "M2_Catchment", 
              "M3_BedCapacity", "M1b_Level4-6", "M5_MOH718", "KHIS Aggregate"),
  icd_categories = c(
    "kb23" = "Respiratory distress syndrome of newborn"
  ))

# Output configuration
OUTPUT_CONFIG <- list(
  dir = "Outputs",
  prefix = "INTERV-2026-03-23-0003	Caffeine Citrate - Daily Charge for Preterm Babies",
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
STRATA_KEYS <- c("county", "Year", "gender",
                 "M&MCCoD  Reporting Mode","icd_category")

POP_KEYS <- c(
  "county",
  "Year" = "year_le",
  
  "gender" = "sex"
)

# -----------------------------------------------------------------------------
# 5. DATA PREPARATION - caffeine_citrate RECORDS
# -----------------------------------------------------------------------------

cat("\n", rep("=", 100), "\n", sep = "")
cat("INTERV-2026-03-23-0003	Caffeine Citrate - Daily Charge for Preterm Babiess - BURDEN OF DISEASE ANALYSIS\n")
cat(rep("=", 100), "\n\n", sep = "")

cat("[1] Extracting INTERV-2026-03-23-0003	Caffeine Citrate - Daily Charge for Preterm Babies records from DHIS2...\n")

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

# Extract caffeine_citrate records
caffeine_citrate_data_raw<- df_dfs %>%
  filter(grepl("kb2a|ka21.4|ka21.3", Final_Code, ignore.case = TRUE)) %>%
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
    `Age years categorical` = fix_age_groups(`Age years categorical`)
    # county = fix_county_names(county)
  ) %>%
  filter(
    Year >= DISEASE_CONFIG$year_start,
    Year <= DISEASE_CONFIG$year_end
  )|>
  mutate(
    # Categorize by ICD code
    icd_category = case_when(
      grepl("kb2a", Final_Code, ignore.case = TRUE) ~ "kb2a -apnoea",
      grepl("ka21", Final_Code, ignore.case = TRUE) ~ "ka21 -preterm newborn",
      TRUE ~ "Other conditions for preterm babies"
    )
  )|>
  rename(keph_level_name=keph_level_name.y,
         county=county.y)|>
  mutate(
    ## Replace NAs on level6 with what is level 5 or level 4
    Level6a=case_when(is.na(Level6)~Level5,
                      is.na(Level5)~Level4, 
                      TRUE~Level6))
# |>
#   filter(`Age years categorical`=="0 - 1")

cat("   Records found:", nrow(caffeine_citrate_data_raw), "\n")

## Get the summary at  national and county

table(caffeine_citrate_data_raw$Final_Code)
View(caffeine_citrate_data_raw)


# Display ICD code distribution
cat("\n[2] ICD-11 code distribution:\n")
caffeine_citrate_data_raw%>%
  group_by(icd_category) %>%
  summarise(Count = n(), .groups = "drop") %>%
  arrange(desc(Count)) %>%
  print()

# Display age distribution
cat("\n[3] Age distribution:\n")
caffeine_citrate_data_raw%>%
  group_by(`Age years categorical`) %>%## Notes age should not be considered 
  summarise(Count = n(), .groups = "drop") %>%
  print()

# Display gender distribution
cat("\n[4] Gender distribution:\n")
caffeine_citrate_data_raw%>%
  group_by(gender) %>%
  summarise(Count = n(), .groups = "drop") %>%
  print()

# Display reporting mode distribution
cat("\n[5] Reporting mode distribution:\n")
caffeine_citrate_data_raw%>%
  group_by(`M&MCCoD  Reporting Mode`) %>%
  summarise(Count = n(), .groups = "drop") %>%
  print()


sum(caffeine_citrate_data_raw$number)


## KHIS AGGREGATE
# -----------------------------------------------------------------------------
# 6. KHIS AGGREGATE DATA TRIANGULATION
# -----------------------------------------------------------------------------

cat("\n[3] Loading KHIS aggregate data for triangulation...\n")

# 6a. Tracker summary by strata
summary_caffeine <- caffeine_citrate_data_raw|>
  
  mutate(
    ## Replace NAs on level6 with what is level 5 or level 4
    Level6a=case_when(is.na(Level6)~Level5,
                    is.na(Level5)~Level4, 
                    TRUE~Level6))|>
  count(Year, county, gender, `Age years categorical`, `M&MCCoD  Reporting Mode`,Level6a, icd_category) %>%
  ungroup() %>%
  arrange(`M&MCCoD  Reporting Mode`)

# 6b. County-level totals (2022 onwards)
county_summary <- summary_caffeine%>%
  group_by(Year, county) %>%
  summarise(cases = sum(n), .groups = "drop") %>%
  ungroup()

# 6c. KHIS aggregate with reporting rate
cat("   Reading KHIS kb23 data...\n")

## KHIS Aggregate summary for preterm babies

khis_ag<-fread("preterm-births-total-deliveries.csv")

khis_agg<-khis_ag|>
  dplyr::select(
    year=periodid,
    county=organisationunitname,
    preterm_babies=`MOH 711 Pre-term babies`,
    rate=`MOH 711 Integrated Summary Report: Reproductive & Child Health, Medical & Rehabilitation Services Rev 2020  - Reporting rate`
  )|>
  mutate(
    county= gsub(" County","",county),
    county=case_when(county=="Muranga"~"Murang'a", 
                     TRUE~county),
    
    ## Adjust the reporting rate for each county to imply the true cases in the county
    
    khis_adj_case=round(preterm_babies/(rate/100))
  )|>
  filter(
    between(year,2022,2025)
  )

### Get the total cases
sum(khis_agg$preterm_babies)
sum(khis_agg$khis_adj_case)


# 6d. Merge tracker with aggregate to derive multiplying factor
caffeine_data <- county_summary %>%
  left_join(khis_agg, by = c("county","Year"= "year")) %>%
  mutate(
    mult_fac = safe_div(khis_adj_case, cases)
  )

# 6e. Distribute aggregate cases using tracker proportions
mtd0_est <- summary_caffeine %>%
  mutate(
    total=sum(n),
    proportion=safe_div(n,total),
    .by=c(Year,county)
  ) %>%
  ungroup() %>%
  left_join(caffeine_data, by = c("county", "Year")) %>%
  mutate(estimated_cases = round(khis_adj_case * proportion, 0)) %>%
  ungroup() %>%
  dplyr::select(
    Year, county, gender,`M&MCCoD  Reporting Mode`,Level6a,icd_category,
    KHIS_Tracker = n,
    KHIS_Aggregate = preterm_babies,
    KHIS_Aggregate_reporting_rate = rate,
    KHIS_Aggregate_adjusted_cases = khis_adj_case,
    multiplying_factor = mult_fac,
    estimated_cases
  ) %>%
  mutate(
    KHIS_Aggregate_reporting_rate = paste0(KHIS_Aggregate_reporting_rate, "%"),
    multiplying_factor = round(multiplying_factor, 2)
  )|>
  mutate(
    KHIS_Aggregate_adjusted_cases=round(KHIS_Tracker/sum(KHIS_Tracker)*KHIS_Aggregate,0),
    .by=c(Year,county)
  )
cat("   KHIS triangulation complete\n") # ======================================


View(mtd0_est)

# -----------------------------------------------------------------------------
# 6. CASE ESTIMATION METHODS
# -----------------------------------------------------------------------------

cat("\n[6] Computing case estimates using all methods...\n")

# Helper to aggregate cases
aggregate_cases <- function(df) {
  df %>%
    group_by(county, Year, gender, keph_level_name,
             `M&MCCoD  Reporting Mode`, Level6a, icd_category) %>%
    summarise(cases = sum(number), .groups = "drop") %>%
    mutate(
      `M&MCCoD  Reporting Mode` = case_when(
        `M&MCCoD  Reporting Mode` %in% c("Mortality", "Bid", "Unknown") ~ "Mortality",
        TRUE ~ `M&MCCoD  Reporting Mode`
      )
    )
}

# 6a. Method 1 - Facility weighting
mtd1 <- caffeine_citrate_data_raw|>
  aggregate_cases() %>%
  left_join(
    weightings %>% dplyr::select(county, `Keph level`, weights_by_facility),
    by = c("county", "keph_level_name" = "Keph level")
  ) %>%
  mutate(cases_weighted = round(safe_div(cases, weights_by_facility), 0)) |>
  group_by(county, gender, Year, `M&MCCoD  Reporting Mode`, icd_category) %>%
  summarise(
    cases_total = sum(cases, na.rm = TRUE),
    estimated_cases_total = sum(cases_weighted, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  left_join(population1|>
               filter(age_group=="0 - 1")|>
               dplyr::select(-age_group), by = POP_KEYS)

# 6b. Method 2 - Catchment population
mtd2 <- caffeine_citrate_data_raw%>%
  aggregate_cases() %>%
  left_join(
    weightings %>%
      dplyr::select(county, `Keph level`, weight_by_catchment_pop) %>%
      filter(!is.na(weight_by_catchment_pop)),
    by = c("county", "keph_level_name" = "Keph level")
  ) %>%
  mutate(cases_weighted = round(safe_div(cases, weight_by_catchment_pop), 0)) %>%
  group_by(county, gender, Year, `M&MCCoD  Reporting Mode`,icd_category) %>%
  summarise(
    cases_total = sum(cases, na.rm = TRUE),
    estimated_cases_total = sum(cases_weighted, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  left_join(population1|>
               filter(age_group=="0 - 1")|>
               dplyr::select(-age_group), by = POP_KEYS)

# 6c. Method 3 - Bed capacity
mtd3 <- caffeine_citrate_data_raw%>%
  aggregate_cases() %>%
  left_join(
    weightings %>%
      dplyr::select(county, weght_by_bedcapacity) %>%
      filter(!is.na(weght_by_bedcapacity)),
    by = "county"
  ) %>%
  mutate(cases_weighted = round(safe_div(cases, weght_by_bedcapacity), 0)) %>%
  group_by(county, gender,  Year, `M&MCCoD  Reporting Mode`,icd_category) %>%
  summarise(
    cases_total = sum(cases, na.rm = TRUE),
    estimated_cases_total = sum(cases_weighted, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  left_join(population1|>
               filter(age_group=="0 - 1")|>
               dplyr::select(-age_group), by = POP_KEYS)

# 6d. Method 1b - Level 4-6 reporting rate
mtd1b <- caffeine_citrate_data_raw%>%
  aggregate_cases() %>%
  left_join(
    weightings %>%
      dplyr::select(county, `weights by_level_4_6`) %>%
      filter(!is.na(`weights by_level_4_6`)),
    by = "county"
  ) %>%
  mutate(cases_weighted = round(safe_div(cases, `weights by_level_4_6`), 0)) %>%
  group_by(county, gender, Year, `M&MCCoD  Reporting Mode`,icd_category) %>%
  summarise(
    cases_total = sum(cases, na.rm = TRUE),
    estimated_cases_total = sum(cases_weighted, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  left_join(population1|>
              filter(age_group=="0 - 1")|>
              dplyr::select(-age_group), by = POP_KEYS) %>%
  rename(level4_level6_method = estimated_cases_total)

# 6e. Method 5 - MOH 718 reporting rate
mtd5 <- caffeine_citrate_data_raw%>%
  aggregate_cases() %>%
  left_join(
    moh_718_rate,
    by = c("Year" = "year", "county")
  ) %>%
  mutate(cases_weighted = round(safe_div(cases, rate1 / 100), 0)) %>%
  group_by(county, gender, Year, `M&MCCoD  Reporting Mode`,icd_category) %>%
  summarise(
    cases_total = sum(cases, na.rm = TRUE),
    estimated_cases_total = sum(cases_weighted, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  left_join(population1|>
               filter(age_group=="0 - 1")|>
               dplyr::select(-age_group), by = POP_KEYS) %>%
  rename(MOH_718_reporting_rate = estimated_cases_total)

# 6f. Combine all methods
combined_data <- mtd1 %>%
  left_join(
    mtd2 %>% dplyr::select(-cases_total, -pop) %>%
      rename(mtd2 = estimated_cases_total),
    by = STRATA_KEYS
  ) %>%
  left_join(
    mtd3 %>% dplyr::select(-cases_total, -pop) %>%
      rename(mtd3 = estimated_cases_total),
    by = STRATA_KEYS
  ) %>%
  left_join(
    mtd1b %>% dplyr::select(-cases_total, -pop),
    by = STRATA_KEYS
  ) %>%
  left_join(
    mtd5 %>% dplyr::select(-cases_total, -pop),
    by = STRATA_KEYS
  )|>
  
  left_join(
    mtd0_est,
    by=STRATA_KEYS
    
  )
names(combined_data
      )

# 6g. Annual totals by method
cat("\n[7] Annual case totals by method:\n")
combined_data %>%
  group_by(Year) %>%
  summarise(
    method0=sum(estimated_cases,na.rm = T),
    Unadjusted = sum(cases_total, na.rm = TRUE),
    Method1 = sum(estimated_cases_total, na.rm = TRUE),
    Method2 = sum(mtd2, na.rm = TRUE),
    Method3 = sum(mtd3, na.rm = TRUE),
    Method1b = sum(level4_level6_method, na.rm = TRUE),
    Method5 = sum(MOH_718_reporting_rate, na.rm = TRUE),
    # population_total = sum(pop, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  print()

# -----------------------------------------------------------------------------
# 7. ICD CATEGORY-SPECIFIC SUMMARY
# -----------------------------------------------------------------------------

cat("\n[8] Generating ICD category-specific summary...\n")

icd_category_summary <- caffeine_citrate_data_raw%>%
  group_by(icd_category, Year) %>%
  summarise(
    Records = n(),
    Morbidity = sum(`M&MCCoD  Reporting Mode` == "Morbidity"),
    Mortality = sum(`M&MCCoD  Reporting Mode` == "Mortality"),
    .groups = "drop"
  )

cat("\nICD category summary:\n")
print(icd_category_summary)

# -----------------------------------------------------------------------------
# 8. MORBIDITY ANALYSIS (YLD) WITH RATES
# -----------------------------------------------------------------------------

cat("\n[9] Computing morbidity (YLD) with rates...\n")

morbidity_data <- combined_data %>%
  filter(`M&MCCoD  Reporting Mode` == "Morbidity") %>%
  group_by(county, Year, gender,icd_category) %>%
  summarise(
    population_total = sum(estimated_cases, na.rm = TRUE),
    
    method0_cases=sum(estimated_cases, na.rm = TRUE),
    cases_unadjusted = sum(cases_total, na.rm = TRUE),
    method1_cases = sum(estimated_cases_total, na.rm = TRUE),
    method2_cases = sum(mtd2, na.rm = TRUE),
    method3_cases = sum(mtd3, na.rm = TRUE),
    method1b_cases = sum(level4_level6_method, na.rm = TRUE),
    method5_cases = sum(MOH_718_reporting_rate, na.rm = TRUE),
    .groups = "drop"
       ) %>%
  mutate(
    # Prevalence rates (per 100,000)
    
    prev_method0=round(safe_div(method0_cases,population_total)*1e5,3),
    prev_unadjusted = round(safe_div(cases_unadjusted, population_total) * 1e5, 3),
    prev_method1 = round(safe_div(method1_cases, population_total) * 1e5, 3),
    prev_method2 = round(safe_div(method2_cases, population_total) * 1e5, 3),
    prev_method3 = round(safe_div(method3_cases, population_total) * 1e5, 3),
    prev_method1b = round(safe_div(method1b_cases, population_total) * 1e5, 3),
    prev_method5 = round(safe_div(method5_cases, population_total) * 1e5, 3),
    
    # YLD = Prevalence × Disability Weight (crude counts)
    yld_method0_crude=method0_cases*.133,
    yld_unadjusted_crude = cases_unadjusted *0.133,
    yld_method1_crude = method1_cases *0.133,
    yld_method2_crude = method2_cases * 0.133,
    yld_method3_crude = method3_cases * 0.133,
    yld_method1b_crude = method1b_cases *0.133,
    yld_method5_crude = method5_cases * 0.133,
    
    # YLD = Prevalence × Disability Weight (rate-based)
    yld_method0=prev_method0*0.133,
    yld_unadjusted = prev_unadjusted * 0.133,
    yld_method1 = prev_method1 * 0.133,
    yld_method2 = prev_method2 * 0.133,
    yld_method3 = prev_method3 * 0.133,
    yld_method1b = prev_method1b * 0.133,
    yld_method5 = prev_method5 * 0.133
  )

combined_data|> group_by(Year)|>reframe(mm=sum(estimated_cases,na.rm = T))

# -----------------------------------------------------------------------------
# 9. MORTALITY ANALYSIS (YLL) WITH RATES
# -----------------------------------------------------------------------------

cat("\n[10] Computing mortality (YLL) with rates...\n")

mortality_data <- combined_data %>%
  filter(`M&MCCoD  Reporting Mode` == "Mortality") %>%
  group_by(county, Year, gender,icd_category) %>%
  summarise(
    deaths_method0=sum(estimated_cases,na.rm = T),
    deaths_unadjusted = sum(cases_total, na.rm = TRUE),
    deaths_method1 = sum(estimated_cases_total, na.rm = TRUE),
    deaths_method2 = sum(mtd2, na.rm = TRUE),
    deaths_method3 = sum(mtd3, na.rm = TRUE),
    deaths_method1b = sum(level4_level6_method, na.rm = TRUE),
    deaths_method5 = sum(MOH_718_reporting_rate, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  left_join(
    population %>%filter(age_group=="0 - 1")|>
      mutate(age_group = case_when(
        age_group == "4-Jan" ~ "1-4",
        age_group == "9-May" ~ "5-9",
        age_group == "14-Oct" ~ "10-14",
        TRUE ~ age_group
      )) %>%
      distinct(age_group, county, sex, year_le, .keep_all = TRUE),
    by = c("county", "gender" = "sex", 
          
           "Year" = "year_le")
  ) %>%
  mutate(
    # YLL = Deaths × Life Expectancy (crude)
    yll_method0_crude=deaths_method0*life_expectancy,
    yll_unadjusted_crude = deaths_unadjusted * life_expectancy,
    yll_method1_crude = deaths_method1 * life_expectancy,
    yll_method2_crude = deaths_method2 * life_expectancy,
    yll_method3_crude = deaths_method3 * life_expectancy,
    yll_method1b_crude = deaths_method1b * life_expectancy,
    yll_method5_crude = deaths_method5 * life_expectancy,
    
    # YLL = Deaths × Life Expectancy (rate-based)
    
    yll_method0=safe_div(deaths_method0,population)*1e5*life_expectancy,
    yll_unadjusted = safe_div(deaths_unadjusted, population) * 1e5 * life_expectancy,
    yll_method1 = safe_div(deaths_method1, population) * 1e5 * life_expectancy,
    yll_method2 = safe_div(deaths_method2, population) * 1e5 * life_expectancy,
    yll_method3 = safe_div(deaths_method3,population) * 1e5 * life_expectancy,
    yll_method1b = safe_div(deaths_method1b, population) * 1e5 * life_expectancy,
    yll_method5 = safe_div(deaths_method5, population) * 1e5 * life_expectancy
  )

# -----------------------------------------------------------------------------
# 10. COMPLETE caffeine_citrate DATAFRAME (DALYs)
# -----------------------------------------------------------------------------

cat("\n[11] Building complete caffeine_citrate dataframe with DALYs...\n")

caffeine_citrate_complete <- morbidity_data %>%
  full_join(
    mortality_data,
    by = c("county", "Year", "gender","icd_category")
  ) %>%
  mutate(
    # Replace NAs with zeros
    across(where(is.numeric), ~ replace_na(.x, 0)),
    
    # Crude DALYs (YLL_crude + YLD_crude)
    dalys_method0_crude=yll_method0_crude+yld_method0_crude,
    dalys_unadjusted_crude = yll_unadjusted_crude + yld_unadjusted_crude,
    dalys_method1_crude = yll_method1_crude + yld_method1_crude,
    dalys_method2_crude = yll_method2_crude + yld_method2_crude,
    dalys_method3_crude = yll_method3_crude + yld_method3_crude,
    dalys_method1b_crude = yll_method1b_crude + yld_method1b_crude,
    dalys_method5_crude = yll_method5_crude + yld_method5_crude,
    
    # Rate-based DALYs (YLL_rate + YLD_rate)
    dalys_method0=yll_method0+yld_method0,
    dalys_unadjusted = yll_unadjusted + yld_unadjusted,
    dalys_method1 = yll_method1 + yld_method1,
    dalys_method2 = yll_method2 + yld_method2,
    dalys_method3 = yll_method3 + yld_method3,
    dalys_method1b = yll_method1b + yld_method1b,
    dalys_method5 = yll_method5 + yld_method5,
    
    # DALY rates (per 100,000) - already rate-based
    daly_rate_method0=dalys_method0,
    daly_rate_unadjusted = dalys_unadjusted,
    daly_rate_method1 = dalys_method1,
    daly_rate_method2 = dalys_method2,
    daly_rate_method3 = dalys_method3,
    daly_rate_method1b = dalys_method1b,
    daly_rate_method5 = dalys_method5
  ) %>%
  filter(!is.na(county))

cat("   Complete dataset rows:", nrow(caffeine_citrate_complete), "\n")

# -----------------------------------------------------------------------------
# 11. NATIONAL SUMMARY WITH RATE-BASED DALYs
# -----------------------------------------------------------------------------

cat("\n[12] Generating national summary with rate-based DALYs...\n")

national_summary <- caffeine_citrate_complete %>%
  filter(!is.na(gender)) %>%
  group_by(Year, gender,icd_category) %>%
  summarise(
    # Population
    population_total = sum(population_total, na.rm = TRUE),
    
    # Cases
    cases_method0=sum(method0_cases),
    cases_unadjusted = sum(cases_unadjusted, na.rm = TRUE),
    cases_method1 = sum(method1_cases, na.rm = TRUE),
    cases_method2 = sum(method2_cases, na.rm = TRUE),
    cases_method3 = sum(method3_cases, na.rm = TRUE),
    cases_method1b = sum(method1b_cases, na.rm = TRUE),
    cases_method5 = sum(method5_cases, na.rm = TRUE),
    
    # Prevalence rates
    prev_method0=round(safe_div(method0_cases,population_total)*1e5,3),
    prev_unadjusted = round(safe_div(cases_unadjusted, population_total) * 1e5, 3),
    prev_method1 = round(safe_div(cases_method1, population_total) * 1e5, 3),
    prev_method2 = round(safe_div(cases_method2, population_total) * 1e5, 3),
    prev_method3 = round(safe_div(cases_method3, population_total) * 1e5, 3),
    prev_method1b = round(safe_div(cases_method1b, population_total) * 1e5, 3),
    prev_method5 = round(safe_div(cases_method5, population_total) * 1e5, 3),
    
    # Deaths
    deaths_method0=sum(deaths_method0,na.rm = T),
    deaths_unadjusted = sum(deaths_unadjusted, na.rm = TRUE),
    deaths_method1 = sum(deaths_method1, na.rm = TRUE),
    deaths_method2 = sum(deaths_method2, na.rm = TRUE),
    deaths_method3 = sum(deaths_method3, na.rm = TRUE),
    deaths_method1b = sum(deaths_method1b, na.rm = TRUE),
    deaths_method5 = sum(deaths_method5, na.rm = TRUE),
    
    # Crude YLD
    yld_method0_crude=sum(yld_method0_crude,na.rm = T),
    yld_unadjusted_crude = sum(yld_unadjusted_crude, na.rm = TRUE),
    yld_method1_crude = sum(yld_method1_crude, na.rm = TRUE),
    yld_method2_crude = sum(yld_method2_crude, na.rm = TRUE),
    yld_method3_crude = sum(yld_method3_crude, na.rm = TRUE),
    yld_method1b_crude = sum(yld_method1b_crude, na.rm = TRUE),
    yld_method5_crude = sum(yld_method5_crude, na.rm = TRUE),
    
    # Rate-based YLD
    yld_method0=sum(yld_method0_crude,na.rm = T),
    yld_unadjusted = sum(yld_unadjusted, na.rm = TRUE),
    yld_method1 = sum(yld_method1, na.rm = TRUE),
    yld_method2 = sum(yld_method2, na.rm = TRUE),
    yld_method3 = sum(yld_method3, na.rm = TRUE),
    yld_method1b = sum(yld_method1b, na.rm = TRUE),
    yld_method5 = sum(yld_method5, na.rm = TRUE),
    
    # Crude YLL
    yll_method0_crude=sum(yll_method0_crude,na.rm = T),
    yll_unadjusted_crude = sum(yll_unadjusted_crude, na.rm = TRUE),
    yll_method1_crude = sum(yll_method1_crude, na.rm = TRUE),
    yll_method2_crude = sum(yll_method2_crude, na.rm = TRUE),
    yll_method3_crude = sum(yll_method3_crude, na.rm = TRUE),
    yll_method1b_crude = sum(yll_method1b_crude, na.rm = TRUE),
    yll_method5_crude = sum(yll_method5_crude, na.rm = TRUE),
    
    # Rate-based YLL
    yll_method0=sum(yll_method0,na.rm = T),
    yll_unadjusted = sum(yll_unadjusted, na.rm = TRUE),
    yll_method1 = sum(yll_method1, na.rm = TRUE),
    yll_method2 = sum(yll_method2, na.rm = TRUE),
    yll_method3 = sum(yll_method3, na.rm = TRUE),
    yll_method1b = sum(yll_method1b, na.rm = TRUE),
    yll_method5 = sum(yll_method5, na.rm = TRUE),
    
    # Crude DALYs
    dalys_method0=sum(dalys_method0_crude, na.rm = T),
    dalys_unadjusted_crude = sum(dalys_unadjusted_crude, na.rm = TRUE),
    dalys_method1_crude = sum(dalys_method1_crude, na.rm = TRUE),
    dalys_method2_crude = sum(dalys_method2_crude, na.rm = TRUE),
    dalys_method3_crude = sum(dalys_method3_crude, na.rm = TRUE),
    dalys_method1b_crude = sum(dalys_method1b_crude, na.rm = TRUE),
    dalys_method5_crude = sum(dalys_method5_crude, na.rm = TRUE),
    
    # Rate-based DALYs
    dalys_method0=sum(dalys_method0,na.rm = T),
    dalys_unadjusted = sum(dalys_unadjusted, na.rm = TRUE),
    dalys_method1 = sum(dalys_method1, na.rm = TRUE),
    dalys_method2 = sum(dalys_method2, na.rm = TRUE),
    dalys_method3 = sum(dalys_method3, na.rm = TRUE),
    dalys_method1b = sum(dalys_method1b, na.rm = TRUE),
    dalys_method5 = sum(dalys_method5, na.rm = TRUE),
    
    # DALY rates (per 100,000)
    daly_rate_method0=sum(daly_rate_method0,na.rm = T),
    daly_rate_unadjusted = sum(daly_rate_unadjusted, na.rm = TRUE),
    daly_rate_method1 = sum(daly_rate_method1, na.rm = TRUE),
    daly_rate_method2 = sum(daly_rate_method2, na.rm = TRUE),
    daly_rate_method3 = sum(daly_rate_method3, na.rm = TRUE),
    daly_rate_method1b = sum(daly_rate_method1b, na.rm = TRUE),
    daly_rate_method5 = sum(daly_rate_method5, na.rm = TRUE),
    
    .groups = "drop"
  )


View(national_summary
     )
# -----------------------------------------------------------------------------
# 12. ANNUAL TOTALS WITH RATE-BASED DALYs
# -----------------------------------------------------------------------------

cat("\n[13] Computing annual totals with rate-based DALYs...\n")

annual_totals <- national_summary %>%
  filter(icd_category=="kb2a -apnoea")|>
  group_by(Year) %>%
  summarise(
    # Population
    population = sum(population_total),
    
    # Cases
    cases_method0=sum(cases_method0),
    cases_unadjusted = sum(cases_unadjusted),
    cases_method1 = sum(cases_method1),
    cases_method2 = sum(cases_method2),
    cases_method3 = sum(cases_method3),
    cases_method1b = sum(cases_method1b),
    cases_method5 = sum(cases_method5),
    
    # Deaths
    deaths_method0=sum(deaths_method0),
    deaths_unadjusted = sum(deaths_unadjusted),
    deaths_method1 = sum(deaths_method1),
    deaths_method2 = sum(deaths_method2),
    deaths_method3 = sum(deaths_method3),
    deaths_method1b = sum(deaths_method1b),
    deaths_method5 = sum(deaths_method5),
    
    # Crude DALYs
   
    dalys_unadjusted_crude = round(sum(dalys_unadjusted_crude), 2),
    dalys_method1_crude = round(sum(dalys_method1_crude), 2),
    dalys_method2_crude = round(sum(dalys_method2_crude), 2),
    dalys_method3_crude = round(sum(dalys_method3_crude), 2),
    dalys_method1b_crude = round(sum(dalys_method1b_crude), 2),
    dalys_method5_crude = round(sum(dalys_method5_crude), 2),
    
    # Rate-based DALYs
    dalys_method0=round(sum(dalys_method0),2),
    dalys_unadjusted = round(sum(dalys_unadjusted), 2),
    dalys_method1 = round(sum(dalys_method1), 2),
    dalys_method2 = round(sum(dalys_method2), 2),
    dalys_method3 = round(sum(dalys_method3), 2),
    dalys_method1b = round(sum(dalys_method1b), 2),
    dalys_method5 = round(sum(dalys_method5), 2),
    
    # DALY rates (per 100,000)
    daly_rate_method0=round(sum(daly_rate_method0),0),
    daly_rate_unadjusted = round(sum(daly_rate_unadjusted), 2),
    daly_rate_method1 = round(sum(daly_rate_method1), 2),
    daly_rate_method2 = round(sum(daly_rate_method2), 2),
    daly_rate_method3 = round(sum(daly_rate_method3), 2),
    daly_rate_method1b = round(sum(daly_rate_method1b), 2),
    daly_rate_method5 = round(sum(daly_rate_method5), 2),
    
    .groups = "drop"
  ) %>%
  mutate(
    # Add clear labels for rate-based columns
    `DALYs_Method0_per100k` = daly_rate_method0,
    `DALYs_Unadjusted_per100k` = daly_rate_unadjusted,
    `DALYs_Method1_per100k` = daly_rate_method1,
    `DALYs_Method2_per100k` = daly_rate_method2,
    `DALYs_Method3_per100k` = daly_rate_method3,
    `DALYs_Method1b_per100k` = daly_rate_method1b,
    `DALYs_Method5_per100k` = daly_rate_method5
  )

cat("\n=== caffeine_citrate Annual Totals ===\n")
print(annual_totals)

# -----------------------------------------------------------------------------
# 13. SUMMARY STATISTICS WITH 95% CI AND RATE-BASED DALYs
# -----------------------------------------------------------------------------

cat("\n[14] Computing summary statistics with 95% CI and rate-based DALYs...\n")

# Get total population
total_population <- caffeine_citrate_complete %>%
  filter(icd_category=="kb2a -apnoea")%>%
  distinct(county,Year,gender, population_total)%>%
  pull(population_total) %>%
  sum(na.rm = TRUE)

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
  
  
  compute_method_summary(caffeine_citrate_complete|>
                           filter(icd_category=="kb2a -apnoea"), 
                         "method0_cases", "deaths_method0",
                         "yld_method0", "yll_method0", 
                         "dalys_method0", "daly_rate_method0", 
                         "Method 0 (KHIS Aggregate 718)"),
  compute_method_summary(caffeine_citrate_complete|>
                           filter(icd_category=="kb2a -apnoea"), 
                         "cases_unadjusted", "deaths_unadjusted",
                         "yld_unadjusted", "yll_unadjusted", 
                         "dalys_unadjusted", "daly_rate_unadjusted", 
                         "Unadjusted"),
  compute_method_summary(caffeine_citrate_complete|>
                           filter(icd_category=="kb2a -apnoea"), 
                         "method1_cases", "deaths_method1",
                         "yld_method1", "yll_method1", 
                         "dalys_method1", "daly_rate_method1", 
                         "Method 1 (Facility)"),
  compute_method_summary(caffeine_citrate_complete|>
                           filter(icd_category=="kb2a -apnoea"), 
                         "method2_cases", "deaths_method2",
                         "yld_method2", "yll_method2", 
                         "dalys_method2", "daly_rate_method2", 
                         "Method 2 (Catchment)"),
  compute_method_summary(caffeine_citrate_complete|>
                           filter(icd_category=="kb2a -apnoea"), 
                         "method3_cases", "deaths_method3",
                         "yld_method3", "yll_method3", 
                         "dalys_method3", "daly_rate_method3", 
                         "Method 3 (Bed Capacity)"),
  compute_method_summary(caffeine_citrate_complete|>
                           filter(icd_category=="kb2a -apnoea"), 
                         "method1b_cases", "deaths_method1b",
                         "yld_method1b", "yll_method1b", 
                         "dalys_method1b", "daly_rate_method1b", 
                         "Method 1b (Level 4-6)"),
  compute_method_summary(caffeine_citrate_complete|>
                           filter(icd_category=="kb2a -apnoea"), 
                         "method5_cases", "deaths_method5",
                         "yld_method5", "yll_method5", 
                         "dalys_method5", "daly_rate_method5", 
                         "Method 5 (MOH 718)")
)

# -----------------------------------------------------------------------------
# 14. AGE-STANDARDIZED RATES
# -----------------------------------------------------------------------------

#' cat("\n[15] Computing age-standardized rates...\n")
#' 
#' #' Compute ASR for all methods
#' compute_asr_all_methods <- function(data, case_col, death_col, pop_col) {
#'   
#'   # ASR for cases
#'   asr_cases <- data %>%
#'     group_by(`Age years categorical`) %>%
#'     summarise(
#'       cases = sum(.data[[case_col]], na.rm = TRUE),
#'       pop = sum(.data[[pop_col]], na.rm = TRUE),
#'       .groups = "drop"
#'     ) %>%
#'     compute_asr("cases", "pop")
#'   
#'   # ASR for deaths
#'   asr_deaths <- data %>%
#'     group_by() %>%
#'     summarise(
#'       deaths = sum(.data[[death_col]], na.rm = TRUE),
#'       pop = sum(.data[[pop_col]], na.rm = TRUE),
#'       .groups = "drop"
#'     ) %>%
#'     compute_asr("deaths", "pop", "Age years categorical")
#'   
#'   return(list(asr_cases = asr_cases, asr_deaths = asr_deaths))
#' }
#' 
#' # Compute ASR for all methods
#' asr_results <- list(
#'   Unadjusted = compute_asr_all_methods(caffeine_citrate_complete, 
#'                                        "cases_unadjusted", "deaths_unadjusted", 
#'                                        "population_total"),
#'   Method1 = compute_asr_all_methods(caffeine_citrate_complete, 
#'                                     "method1_cases", "deaths_method1", 
#'                                     "population_total"),
#'   Method2 = compute_asr_all_methods(caffeine_citrate_complete, 
#'                                     "method2_cases", "deaths_method2", 
#'                                     "population_total"),
#'   Method3 = compute_asr_all_methods(caffeine_citrate_complete, 
#'                                     "method3_cases", "deaths_method3", 
#'                                     "population_total"),
#'   Method1b = compute_asr_all_methods(caffeine_citrate_complete, 
#'                                      "method1b_cases", "deaths_method1b", 
#'                                      "population_total"),
#'   Method5 = compute_asr_all_methods(caffeine_citrate_complete, 
#'                                     "method5_cases", "deaths_method5", 
#'                                     "population_total")
#' )
#' 
#' # Format ASR results
#' asr_summary <- tibble(
#'   Method = names(asr_results),
#'   `ASR Prevalence` = map_dbl(asr_results, ~ .x$asr_cases),
#'   `ASR Mortality` = map_dbl(asr_results, ~ .x$asr_deaths)
#' )

# -----------------------------------------------------------------------------
# 15. RATE-BASED DALY SUMMARY
# -----------------------------------------------------------------------------

cat("\n[16] Creating rate-based DALY summary...\n")

rate_daly_summary <- caffeine_citrate_complete %>%
  filter(icd_category=="kb2a -apnoea") %>%
  group_by(Year) %>%
  summarise(
    Population = sum(population_total, na.rm = TRUE),
    `DALY Rate (Method 0)`=sum(daly_rate_method0,na.rm = T),
    `DALY Rate (Unadjusted)` = sum(daly_rate_unadjusted, na.rm = TRUE),
    `DALY Rate (Method 1)` = sum(daly_rate_method1, na.rm = TRUE),
    `DALY Rate (Method 2)` = sum(daly_rate_method2, na.rm = TRUE),
    `DALY Rate (Method 3)` = sum(daly_rate_method3, na.rm = TRUE),
    `DALY Rate (Method 1b)` = sum(daly_rate_method1b, na.rm = TRUE),
    `DALY Rate (Method 5)` = sum(daly_rate_method5, na.rm = TRUE),
    .groups = "drop"
  )

# -----------------------------------------------------------------------------
# 16. EXPORT TO EXCEL
# -----------------------------------------------------------------------------

cat("\n[17] Exporting results to Excel...\n")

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

## Add the interveention code for each of the rows
## We add the intervention code and 
intervention <- tribble(
  ~intervention_name, ~`Intervention No`,
  "Caffeine Citrate - Daily Charge for Preterm Babies","INTERV-2026-03-23-0003"
)


caffeine_citrate_complete1<- caffeine_citrate_complete|>
  filter(icd_category=="kb2a -apnoea")|>
  dplyr::select(everything()) |>
  crossing(intervention) |>
  arrange(`Intervention No`) |>
  dplyr::select(`Intervention No`, intervention_name, everything())|>
  mutate(
    population_total=round(population_total*(method0_cases/sum(method0_cases, na.rm = T)),0),
    .by= c(Year,county)
  )




national_summary1 <- national_summary |> 
  filter(icd_category=="kb2a -apnoea")|>
  # filter(group_icd_category != "Maternal deliveries") |>
  dplyr::select(everything()) |>
  crossing(intervention) |>
  arrange() |>
  dplyr::select(`Intervention No`, intervention_name, everything())|>
  mutate(
    population_total=round(population_total*(cases_method0/sum(cases_method0, na.rm = T)),0),
    .by= c(Year)
  )

annual_totals<-annual_totals|>
  dplyr::select(everything()) |>
  crossing(intervention) |>
  arrange() |>
  dplyr::select(`Intervention No`, intervention_name, everything())|>
  mutate(
    population_total=round(population*(cases_method0/sum(cases_method0, na.rm = T)),0),
    .by= c(Year)
  )


summary_by_method<-summary_by_method|>
  
  dplyr::select(everything()) |>
  crossing(intervention) |>
  arrange() |>
  dplyr::select(`Intervention No`, intervention_name, everything())
 

rate_daly_summary<-rate_daly_summary|>
  dplyr::select(everything()) |>
  crossing(intervention) |>
  arrange() |>
  dplyr::select(`Intervention No`, intervention_name, everything())

icd_category_summary<-icd_category_summary|>
  dplyr::select(everything()) |>
  crossing(intervention) |>
  arrange() |>
  dplyr::select(`Intervention No`, intervention_name, everything())


## rename the columns well

library(dplyr)
library(stringr)

rename_burden <- function(df) {
  df %>%
    rename_with(~ str_replace(.x, "unadjusted", "observed"), contains("unadjusted")) %>%
    rename_with(~ str_replace_all(.x, c(
      "method1b" = "facility_weighting_level4_6_method",
      "method1"  = "facility_weighting_level2_6_method",
      "method2"  = "probable_catchment_population_method",
      "method3"  = "bed_capacity_weighting_method",
      "method5"  = "MOH718_reporting_rate_method",
      "method0"  = "KHIS_aggregate"
    )))
}




# 16.1 Main results
write_sheet(wb, "caffeine_citrate_complete", caffeine_citrate_complete2<-rename_burden(caffeine_citrate_complete1))
write_sheet(wb, "National_Summary", national_summary2<-rename_burden(national_summary1))
write_sheet(wb, "Annual_Totals", annual_totals2<-rename_burden(annual_totals))
write_sheet(wb, "Summary_by_Method", summary_by_method2<-rename_burden(summary_by_method))
# write_sheet(wb, "ASR_Summary", asr_summary)
write_sheet(wb, "Rate_DALY_Summary", rate_daly_summary<-rename_burden(rate_daly_summary))

# 16.2 ICD category-specific results
write_sheet(wb, "ICD_Category_Summary", icd_category_summary<-rename_burden(rate_daly_summary))

# 16.3 County-level summaries
county_summary <- caffeine_citrate_complete %>%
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
  dplyr::select(everything()) |>
  crossing(intervention) |>
  arrange() |>
  dplyr::select(`Intervention No`, intervention_name, everything())

write_sheet(wb, "County_Summary", county_summary1<-rename_burden(county_summary))

# 16.4 Method comparison with rates
method_comparison <- caffeine_citrate_complete %>%
  group_by(Year) %>%
  summarise(
    Population = sum(population_total, na.rm = TRUE),
    `DALYs_Unadjusted` = round(sum(dalys_unadjusted, na.rm = TRUE), 0),
    `DALYs_Method1` = round(sum(dalys_method1, na.rm = TRUE), 0),
    `DALYs_Method2` = round(sum(dalys_method2, na.rm = TRUE), 0),
    `DALYs_Method3` = round(sum(dalys_method3, na.rm = TRUE), 0),
    `DALYs_Method1b` = round(sum(dalys_method1b, na.rm = TRUE), 0),
    `DALYs_Method5` = round(sum(dalys_method5, na.rm = TRUE), 0),
    `DALY_Rate_Unadjusted` = round(sum(daly_rate_unadjusted, na.rm = TRUE), 2),
    `DALY_Rate_Method1` = round(sum(daly_rate_method1, na.rm = TRUE), 2),
    `DALY_Rate_Method2` = round(sum(daly_rate_method2, na.rm = TRUE), 2),
    `DALY_Rate_Method3` = round(sum(daly_rate_method3, na.rm = TRUE), 2),
    `DALY_Rate_Method1b` = round(sum(daly_rate_method1b, na.rm = TRUE), 2),
    `DALY_Rate_Method5` = round(sum(daly_rate_method5, na.rm = TRUE), 2),
    .groups = "drop"
  )|>
  dplyr::select(everything()) |>
  crossing(intervention) |>
  arrange() |>
  dplyr::select(`Intervention No`, intervention_name, everything())
write_sheet(wb, "Method_Comparison", method_comparison1<-rename_burden(method_comparison))

# 16.5 Metadata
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
    "YLD Formula (Crude)",
    "YLL Formula (Crude)",
    "DALYs Formula (Crude)",
    "YLD Formula (Rate-based)",
    "YLL Formula (Rate-based)",
    "DALYs Formula (Rate-based)",
    "CI Method",
    "PAF Method",
    "Standardization",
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
    "DHIS2 M&M Tracker (No KHIS Aggregate)",
    paste(DISEASE_CONFIG$methods, collapse = ", "),
    paste(names(DISEASE_CONFIG$icd_categories), collapse = ", "),
    "Cases × Disability Weight (0.324)",
    "Deaths × Life Expectancy (KNBS)",
    "YLL + YLD (Crude counts)",
    "Prevalence (per 100,000) × Disability Weight (0.324)",
    "Death Rate (per 100,000) × Life Expectancy",
    "YLL Rate + YLD Rate (per 100,000)",
    "Exact Mid-P Poisson (95% CI)",
    "Levin's Formula: P(RR-1)/[P(RR-1)+1]",
    "Direct Age-Standardization (population reference)",
    format(Sys.Date(), "%d %B %Y"),
    as.character(getRversion()),
    ifelse(.Platform$OS.type == "windows", "Windows", "Unix/Linux")
  )
)

write_sheet(wb, "Metadata", metadata)

# 16.6 Save workbook
saveWorkbook(wb, file = OUTPUT_FILE, overwrite = TRUE)
cat("\n✅ Excel file saved:\n  ", normalizePath(OUTPUT_FILE))

# -----------------------------------------------------------------------------
# 17. CONSOLE OUTPUT SUMMARY
# -----------------------------------------------------------------------------

cat("\n", rep("=", 100), "\n", sep = "")
cat("Surfactant Therapy (One-Off Charge) for Preterm Infants - BURDEN OF DISEASE - FINAL SUMMARY\n")
cat(rep("=", 100), "\n\n", sep = "")

# Key findings
cat("📊 KEY FINDINGS:\n")
cat("  Disease:", DISEASE_CONFIG$label, "\n")
cat("  ICD-11:", DISEASE_CONFIG$icd11, "\n")
cat("  Disability Weight:", DISEASE_CONFIG$dw, "\n")
cat("  Total Records:", nrow(caffeine_citrate_data_raw), "\n")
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

cat("\n📁 OUTPUT FILES:\n")
cat("  ", normalizePath(OUTPUT_FILE), "\n\n")
cat("  Excel Sheets:\n")
cat("    ✓ caffeine_citrate_Complete - Full dataset with rates\n")
cat("    ✓ National_Summary - National stratified results\n")
cat("    ✓ Annual_Totals - Yearly summary with rates\n")
cat("    ✓ Summary_by_Method - Methods comparison with CI and rates\n")
cat("    ✓ ASR_Summary - Age-standardized rates\n")
cat("    ✓ Rate_DALY_Summary - Rate-based DALY summary\n")
cat("    ✓ ICD_Category_Summary - ICD-11 category breakdown\n")
cat("    ✓ County_Summary - County-level results\n")
cat("    ✓ Method_Comparison - Yearly method comparison with rates\n")
cat("    ✓ Metadata - Analysis documentation\n")

cat("\n", rep("=", 100), "\n", sep = "")
cat("✅ ANALYSIS COMPLETE - ", format(Sys.time(), "%Y-%m-%d %H:%M:%S"), "\n")
cat(rep("=", 100), "\n", sep = "")

# -----------------------------------------------------------------------------
# 18. OPTIONAL: INTERACTIVE VIEW
# -----------------------------------------------------------------------------

if (interactive()) {
  cat("\n🔍 Interactive view available:\n")
  View(caffeine_citrate_complete)
  View(national_summary)
  View(summary_by_method)
  View(rate_daly_summary)
  View(county_summary)
  View(icd_category_summary)
}

# -----------------------------------------------------------------------------
# 19. SAVE R ENVIRONMENT (Optional)
# -----------------------------------------------------------------------------

# Uncomment to save workspace
# save.image(file.path(OUTPUT_CONFIG$dir, 
#                      paste0("caffeine_citrate_Workspace_", OUTPUT_CONFIG$date_stamp, ".RData")))

# =============================================================================
# END OF ANALYSIS - caffeine_citrate BURDEN OF DISEASE
# =============================================================================

