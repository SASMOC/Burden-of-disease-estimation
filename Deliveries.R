# =============================================================================
# INTERV-RMNCAH-2026-03-23-0005 BURDEN OF DISEASE ANALYSIS - COMPLETE IMPLEMENTATION Maternal deliveries - Level 6 Facilities Package
# =============================================================================
# DISEASE: Maternal deliveries - Level 6 Facilities Package (Various ICD-11 Codes)
# ICD-11: dc11, dc12, db10.0, dd51, dd56, dd5Z, da22, 2b93, dd00
# DISABILITY WEIGHT: 0.324 (GBD 2019)
# RR FOR MORTALITY: 3.0 (GBD 2019)
# DATA SOURCE: DHIS2 M&M Tracker only (NO KHIS Aggregate)
# METHODS: M0 (Unadjusted), M1 (Facility), M2 (Catchment), M3 (Bed Capacity),
#          M1b (Level 4-6), M5 (MOH 718)
# =============================================================================
## INTERV-RMNCAH-2026-04-0005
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
  code_pattern = "jb20|jb22",
  label = "Maternal deliveries - Level 6 Facilities Package",
  icd11 = "jb20.1|jb20.2|jb20.3|jb20.4|jb20.5|jb20.6|jb20.7|jb20.8|jb20.9|jb22.0|jb22.1|jb22.2",
  # dw = 0.324,
  rr = 1.0,
  year_start = 2022,
  year_end = 2025,
  dw_source = "GBD 2019",
  rr_source = "GBD 2019",
  methods = c("Unadjusted", "M1_Facility", "M2_Catchment", 
              "M3_BedCapacity", "M1b_Level4-6", "M5_MOH718","KHIS_aggregate"),
  icd_categories = c(
    "jb20" = "Normal delivery",
    "jb22" = "Ceasarean section"
    
  )
)

# Output configuration
OUTPUT_CONFIG <- list(
  dir = "Outputs",
  prefix = "maternal_delivery_data",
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
    # Morbidity=fmt_ci(s$morbidity_rate, s$morb_lo, s$morb_hi),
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
STRATA_KEYS <- c("county", "Year", "gender", "Age years categorical",
                 "M&MCCoD  Reporting Mode")

POP_KEYS <- c(
  "county",
  "Year" = "year_le",
  "Age years categorical" = "age_group",
  "gender" = "sex"
)

# -----------------------------------------------------------------------------
# 5. DATA PREPARATION - maternal_delivery RECORDS
# -----------------------------------------------------------------------------

cat("\n", rep("=", 100), "\n", sep = "")
cat("Maternal deliveries - Level 6 Facilities Package - BURDEN OF DISEASE ANALYSIS\n")
cat(rep("=", 100), "\n\n", sep = "")

cat("[1] Extracting maternal_delivery records from DHIS2...\n")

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

# Extract maternal_delivery records
maternal_delivery_raw <- df_dfs %>%
  filter(Level3 =="Delivery"|grepl("jb03.0|jb05|jb06|ja43", Final_Code, ignore.case = TRUE)) %>%
  mutate(
    `Organisation unit code` = as.character(`Organisation unit code`),
    # Categorize by ICD code
    icd_category = case_when(
      grepl("jb03.0", Final_Code, ignore.case = TRUE) ~ "JB03.0- Prolonged first stage of labour (primary entity, parent JB03 Prolonged labour)",
      grepl("jb05", Final_Code, ignore.case = TRUE) ~ "JB05 -Obstructed labour due to maternal pelvic abnormality",
      grepl("jb06", Final_Code, ignore.case = TRUE) ~ "JB06 - Obstructed labour due to other causes",
      grepl("ja43", Final_Code, ignore.case = TRUE) ~ "JA43 Postpartum haemorrhage",
      
      
      
      TRUE ~ "Deliveries"
    ),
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
  
  rename(keph_level_name=keph_level_name.x,
         county=county.x)|>
  filter(
    between(`Age years`,15,49)& gender=="female"
  )

cat("   Records found:", nrow(maternal_delivery_raw), "\n")

# Display ICD code distribution
cat("\n[2] ICD-11 code distribution:\n")
maternal_delivery_raw %>%
  group_by(icd_category,Level4) %>%
  summarise(Count = n(), .groups = "drop") %>%
  arrange(desc(Count)) %>%
  print()

# Display age distribution
cat("\n[3] Age distribution:\n")
maternal_delivery_raw %>%
  group_by(`Age years categorical`) %>%
  summarise(Count = n(), .groups = "drop") %>%
  print()

# Display gender distribution
cat("\n[4] Gender distribution:\n")
maternal_delivery_raw %>%
  group_by(gender) %>%
  summarise(Count = n(), .groups = "drop") %>%
  print()

# Display reporting mode distribution
cat("\n[5] Reporting mode distribution:\n")
maternal_delivery_raw %>%
  group_by(`M&MCCoD  Reporting Mode`) %>%
  summarise(Count = n(), .groups = "drop") %>%
  print()

# -----------------------------------------------------------------------------
# 6. KHIS AGGREGATE DATA TRIANGULATION
# -----------------------------------------------------------------------------

cat("\n[3] Loading KHIS aggregate data for triangulation...\n")

# 6a. Tracker summary by strata
summary_maternal_delivery <- maternal_delivery_raw %>%
  count(Year, county, gender, `Age years categorical`, `M&MCCoD  Reporting Mode`,Level4) %>%
  ungroup() %>%
  arrange(`M&MCCoD  Reporting Mode`)
View(summary_maternal_delivery)
# 6b. County-level totals (2022 onwards)
county_summary <- summary_maternal_delivery %>%
  group_by(Year, county) %>%
  summarise(cases = sum(n), .groups = "drop") %>%
  ungroup()

# 6c. KHIS aggregate with reporting rate
cat("   Reading KHIS maternal_delivery data...\n")

## Reading the KHIS data to get the maternal_delivery babies and their reporting rate for data

population_denominator<-readr::read_csv("Outputs/skilled deliveries.csv")
names(population_denominator)

## Subset the maternal_delivery population in the country
## NOTE (2026-08-15): use Total Skilled Deliveries only - do not add Skilled
## Deliveries Missed Opportunities on top of it.
denominator<-population_denominator|>
  mutate(estimated_pregnant=`Total Skilled Deliveries`)|>
  dplyr::select(county,year=Year,maternal_delivery_pop=estimated_pregnant)

khis_agg <- copy(denominator)

# 6d. Merge tracker with aggregate to derive multiplying factor
maternal_delivery_data <- county_summary %>%
  left_join(khis_agg, by = c("county","Year"= "year")) %>%
  mutate(
    mult_fac = safe_div(maternal_delivery_pop, cases)
  )

# 6e. Distribute aggregate cases using tracker proportions
mtd0_est <- summary_maternal_delivery %>%
  mutate(
    total=sum(n),
    proportion=safe_div(n,total),
    .by=c(Year,county)
  ) %>%
  ungroup() %>%
  left_join(maternal_delivery_data, by = c("county", "Year")) %>%
  mutate(estimated_cases = round(maternal_delivery_pop * proportion, 0)) %>%
  ungroup() %>%
  dplyr::select(
    Year, county, gender, `Age years categorical`, `M&MCCoD  Reporting Mode`,Level4,
    KHIS_Tracker = n,
    KHIS_Aggregate = maternal_delivery_pop,
    
    KHIS_Aggregate_adjusted_cases = maternal_delivery_pop,
    multiplying_factor = mult_fac,
    estimated_cases
  ) %>%
  mutate(
    
    multiplying_factor = round(multiplying_factor, 2)
  )

View(mtd0_est)
cat("   KHIS triangulation complete\n")


`get the total deliveries`<- maternal_delivery_data |>
  group_by(Year)|>
  summarise(
    n=sum(maternal_delivery_pop, na.rm = T)
  )|>
  mutate(nn=n/0.89)

# -----------------------------------------------------------------------------
# 7. CASE ESTIMATION METHODS
# -----------------------------------------------------------------------------

cat("\n[4] Computing case estimates using all methods...\n")

# Internal helper: aggregate cases by strata
aggregate_cases_pop <- function(df) {
  df %>%
    group_by(county, Year, gender, keph_level_name,
             Level4,
             `Age years categorical`, `M&MCCoD  Reporting Mode`) %>%
    summarise(cases = sum(number), .groups = "drop") %>%
    mutate(
      `M&MCCoD  Reporting Mode` = case_when(
        `M&MCCoD  Reporting Mode` %in% c("Mortality", "Bid", "Unknown") ~ "Mortality",
        TRUE ~ `M&MCCoD  Reporting Mode`
      )
    )
}

# 7a. Method 1 — Facility-level weighting
mtd1 <- maternal_delivery_raw %>%
  aggregate_cases_pop() %>%
  left_join(
    weightings %>%
      dplyr::select(county, `Keph level`, weights_by_facility),
    by = c("county", "keph_level_name" = "Keph level")
  ) %>%
  mutate(
    cases_weighted = round(safe_div(cases, weights_by_facility), 0)
  ) %>%
  group_by(county, gender, `Age years categorical`, Year, `M&MCCoD  Reporting Mode`, Level4) %>%
  summarise(
    cases_total = sum(cases, na.rm = TRUE),
    estimated_cases_total = sum(cases_weighted, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  left_join(khis_agg, by =c("Year"="year","county"))

# 7b. Method 2 — Catchment population weighting
mtd2 <- maternal_delivery_raw %>%
  aggregate_cases_pop() %>%
  left_join(
    weightings %>%
      dplyr::select(county, `Keph level`, weight_by_catchment_pop) %>%
      filter(!is.na(weight_by_catchment_pop)),
    by = c("county", "keph_level_name" = "Keph level")
  ) %>%
  mutate(
    cases_weighted = round(safe_div(cases, weight_by_catchment_pop), 0)
  ) %>%
  group_by(county, gender, `Age years categorical`, Year, `M&MCCoD  Reporting Mode`, Level4) %>%
  summarise(
    cases_total = sum(cases, na.rm = TRUE),
    estimated_cases_total = sum(cases_weighted, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  left_join(khis_agg, by =c("Year"="year","county"))

# 7c. Method 3 — Bed capacity weighting
mtd3 <- maternal_delivery_raw %>%
  aggregate_cases_pop() %>%
  left_join(
    weightings %>%
      dplyr::select(county, weght_by_bedcapacity) %>%
      filter(!is.na(weght_by_bedcapacity)),
    by = "county"
  ) %>%
  mutate(
    cases_weighted = round(safe_div(cases, weght_by_bedcapacity), 0)
  ) %>%
  group_by(county, gender, `Age years categorical`, Year, `M&MCCoD  Reporting Mode`,Level4) %>%
  summarise(
    cases_total = sum(cases, na.rm = TRUE),
    estimated_cases_total = sum(cases_weighted, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  left_join(khis_agg, by =c("Year"="year","county"))

# 7d. Method 1b — Level 4-6 reporting rate
mtd1b <- maternal_delivery_raw %>%
  aggregate_cases_pop() %>%
  left_join(
    weightings %>%
      dplyr::select(county, `weights by_level_4_6`) %>%
      filter(!is.na(`weights by_level_4_6`)),
    by = "county"
  ) %>%
  mutate(
    cases_weighted = round(safe_div(cases, `weights by_level_4_6`), 0)
  ) %>%
  group_by(county, gender, `Age years categorical`, Year, `M&MCCoD  Reporting Mode`,Level4) %>%
  summarise(
    cases_total = sum(cases, na.rm = TRUE),
    estimated_cases_total = sum(cases_weighted, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  left_join(khis_agg, by =c("Year"="year","county")) %>%
  rename(level4_level6_method = estimated_cases_total)

# 7e. Method 5 — MOH 718 reporting rate
mtd5 <- maternal_delivery_raw %>%
  aggregate_cases_pop() %>%
  left_join(
    moh_718_rate,
    by = c("Year" = "year", "county")
  ) %>%
  mutate(
    cases_weighted = round(safe_div(cases, rate1 / 100), 0)
  ) %>%
  group_by(county, gender, `Age years categorical`, Year, `M&MCCoD  Reporting Mode`,Level4) %>%
  summarise(
    cases_total = sum(cases, na.rm = TRUE),
    estimated_cases_total = sum(cases_weighted, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  left_join(khis_agg, by =c("Year"="year","county")) %>%
  rename(MOH_718_reporting_rate = estimated_cases_total)

# 7f. Combine all methods
combined_data <- mtd1 %>%
  left_join(
    mtd2 %>% dplyr::select(-cases_total, -maternal_delivery_pop,-maternal_delivery_pop) %>%
      rename(mtd2 = estimated_cases_total),
    by = c("county" ,                 "Year"   ,                 "gender"  ,                "Age years categorical"  ,
           "M&MCCoD  Reporting Mode","Level4")
  ) %>%
  left_join(
    mtd3 %>% dplyr::select(-cases_total, -maternal_delivery_pop,-maternal_delivery_pop) %>% rename(mtd3 = estimated_cases_total),
    by = c("county" ,                 "Year"   ,                 "gender"  ,                "Age years categorical"  ,
           "M&MCCoD  Reporting Mode","Level4")
  ) %>%
  left_join(
    mtd1b %>% dplyr::select(-cases_total, -maternal_delivery_pop,-maternal_delivery_pop),
    by = c("county" ,                 "Year"   ,                 "gender"  ,                "Age years categorical"  ,
           "M&MCCoD  Reporting Mode","Level4")
  ) %>%
  left_join(
    mtd5 %>% dplyr::select(-cases_total, -maternal_delivery_pop,-maternal_delivery_pop),
    by = c("county" ,                 "Year"   ,                 "gender"  ,                "Age years categorical"  ,
           "M&MCCoD  Reporting Mode","Level4")
  ) %>%
  left_join(mtd0_est, by = c("county" ,                 "Year"   ,                 "gender"  ,                "Age years categorical"  ,
                             "M&MCCoD  Reporting Mode","Level4"))

# 7g. Annual totals by method
cat("\n[5] Annual case totals by method:\n")
combined_data %>%
  group_by(Year,Level4) %>%
  summarise(
    Unadjusted = sum(cases_total, na.rm = TRUE),
    Method1 = sum(estimated_cases_total, na.rm = TRUE),
    Method2 = sum(mtd2, na.rm = TRUE),
    Method3 = sum(mtd3, na.rm = TRUE),
    Method1b = sum(level4_level6_method, na.rm = TRUE),
    Method5 = sum(MOH_718_reporting_rate, na.rm = TRUE),
    KHIS = sum(estimated_cases, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  print()

# -----------------------------------------------------------------------------
# 8. MORBIDITY ANALYSIS (YLD)
# -----------------------------------------------------------------------------

cat("\n[6] Computing morbidity (YLD)...\n")

morbidity_data <- combined_data %>%
  filter(`M&MCCoD  Reporting Mode` == "Morbidity") %>%
  group_by(county, Year, gender, `Age years categorical`,Level4) %>%
  summarise(
    population_total = sum(maternal_delivery_pop, na.rm = TRUE),
    cases_unadjusted = sum(cases_total, na.rm = TRUE),
    method1_cases = sum(estimated_cases_total, na.rm = TRUE),
    method2_cases = sum(mtd2, na.rm = TRUE),
    method3_cases = sum(mtd3, na.rm = TRUE),
    method1b_cases = sum(level4_level6_method, na.rm = TRUE),
    
    method5_cases=sum(MOH_718_reporting_rate, na.rm = T),
    
    method0_cases=sum(estimated_cases,na.rm=T),
    .groups = "drop"
  ) %>%
  mutate(
    # Prevalence rates (per 100,000)
    prev_unadjusted = round(safe_div(cases_unadjusted, population_total) * 1e5, 3),
    prev_method1 = round(safe_div(method1_cases, population_total) * 1e5, 3),
    prev_method2 = round(safe_div(method2_cases, population_total) * 1e5, 3),
    prev_method3 = round(safe_div(method3_cases, population_total) * 1e5, 3),
    prev_method1b = round(safe_div(method1b_cases, population_total) * 1e5, 3),
    prev_method5 = round(safe_div(method5_cases, population_total) * 1e5, 3),
    prev_method0 = round(safe_div(method0_cases, population_total) * 1e5, 3)
    ,
    # YLD = Prevalence × Disability Weight
    yld_unadjusted = cases_unadjusted * 0.00051,
    yld_method1 = method1_cases * 0.00051,
    yld_method2 = method2_cases * 0.0051,
    yld_method3 = prev_method3 * 0.0051,
    yld_method1b = method1b_cases * 0.0051,
    yld_method5 = method5_cases * 0.0051,
    yld_method0=method0_cases*0.0051,
    ## YLD prevalence rate
    yld_unadjusted_rate=prev_unadjusted*0.0051,
    yld_method1_rate=prev_method1*0.0051,
    yld_method2_rate=prev_method2*0.0051,
    yld_method3_rate=prev_method3*0.0051,
    yld_method1b_rate=prev_method1b*0.0051,
    yld_method5_rate=prev_method5*0.0051,
    yld_method0_rate=prev_method0*0.0051
  )




# -----------------------------------------------------------------------------
# 9. MORTALITY ANALYSIS (YLL)
# -----------------------------------------------------------------------------

cat("\n[7] Computing mortality (YLL)...\n")

## Read the life expectancy data and get the columns for computing the yll
library(readr)


life_expectancy <-   fread("https://warehouse.cema.africa/api/v2/dataset/life-expenctancy/CKmbjJIQYe0?fmt=csv" )|>
  filter(sex=="female")
## Get the mortality data and compute the yll
mortality_data <- combined_data %>%
  filter(`M&MCCoD  Reporting Mode` == "Mortality") %>%
  group_by(county, Year, gender, `Age years categorical`,Level4) %>%
  summarise(
    deaths_unadjusted = sum(cases_total, na.rm = TRUE),
    deaths_method1 = sum(estimated_cases_total, na.rm = TRUE),
    deaths_method2 = sum(mtd2, na.rm = TRUE),
    deaths_method3 = sum(mtd3, na.rm = TRUE),
    deaths_method1b = sum(level4_level6_method, na.rm = TRUE),
    deaths_method5 = sum(MOH_718_reporting_rate, na.rm = TRUE),
    population=sum(maternal_delivery_pop),
    deaths_method0=sum(estimated_cases,na.rm=T),
    
    .groups = "drop"
  ) %>%
  left_join(
    life_expectancy|>
      dplyr::select(county, sex, age_group, year_le, life_expectancy)|>
      mutate(year_le=as.numeric(year_le)),
    by = c("county", "gender" = "sex", 
           "Age years categorical" = "age_group", 
           "Year" = "year_le")
  ) %>%
  mutate(
    # YLL = Deaths × Life Expectancy
    yll_unadjusted = deaths_unadjusted * life_expectancy,
    yll_method1 = deaths_method1 * life_expectancy,
    yll_method2 = deaths_method2 * life_expectancy,
    yll_method3 = deaths_method3 * life_expectancy,
    yll_method1b = deaths_method1b * life_expectancy,
    yll_method5 = deaths_method5 * life_expectancy,
    yll_method0=deaths_method0*life_expectancy,
    
    # YLL rates (per 100,000)
    yll_rate_unadjusted = safe_div(deaths_unadjusted, population) * 1e5 * life_expectancy,
    yll_rate_method1 = safe_div(deaths_method1, population) * 1e5 * life_expectancy,
    yll_rate_method2 = safe_div(deaths_method2, population) * 1e5 * life_expectancy,
    yll_rate_method3 = safe_div(deaths_method3, population) * 1e5 * life_expectancy,
    yll_rate_method1b = safe_div(deaths_method1b, population) * 1e5 * life_expectancy,
    yll_rate_method5 = safe_div(deaths_method5, population) * 1e5 * life_expectancy,
    yll_rate_method0=safe_div(deaths_method0,population)*1e5*life_expectancy
  )

# -----------------------------------------------------------------------------
# 10. COMPLETE maternal_delivery DATAFRAME (DALYs)
# -----------------------------------------------------------------------------

cat("\n[8] Building complete maternal_delivery dataframe with DALYs...\n")

maternal_delivery_complete <- morbidity_data %>%
  full_join(
    mortality_data,
    by = c("county", "Year", "gender", "Age years categorical","Level4")
  ) %>%
  mutate(
    # Replace NAs with zeros
    across(where(is.numeric), ~ replace_na(.x, 0)),
    
    # Crude DALYs (YLL + YLD)
    dalys_unadjusted = yll_unadjusted + yld_unadjusted,
    dalys_method1 = yll_method1 + yld_method1,
    dalys_method2 = yll_method2 + yld_method2,
    dalys_method3 = yll_method3 + yld_method3,
    dalys_method1b = yll_method1b + yld_method1b,
    dalys_method5 = yll_method5 + yld_method5,
    dalys_method0=yll_method0+yld_method0,
    
    # DALY rates (per 100,000)
    daly_rate_unadjusted = yll_rate_unadjusted + yld_unadjusted_rate,
    daly_rate_method1 = yll_rate_method1 + yld_method1_rate,
    daly_rate_method2 = yll_rate_method2 + yld_method2_rate,
    daly_rate_method3 = yll_rate_method3 + yld_method3_rate,
    daly_rate_method1b = yll_rate_method1b + yld_method1b_rate,
    daly_rate_method5 = yll_rate_method5 + yld_method5_rate,
    daly_rate_method0=yll_rate_method0+yld_method0_rate
  ) %>%
  filter(!is.na(county))

cat("   Complete dataset rows:", nrow(maternal_delivery_complete), "\n")

unique(maternal_delivery_complete$Level4)
# -----------------------------------------------------------------------------
# 11. NATIONAL SUMMARY
# -----------------------------------------------------------------------------

cat("\n[9] Generating national summary...\n")

national_summary <- maternal_delivery_complete %>%
  filter(!is.na(gender), !is.na(`Age years categorical`)) %>%
  group_by(Year,county, gender, `Age years categorical`, Level4) %>%
  summarise(
    # Population
    population_total = sum(unique(population_total), na.rm = TRUE),
    
    # Cases
    cases_unadjusted = sum(cases_unadjusted, na.rm = TRUE),
    cases_method1 = sum(method1_cases, na.rm = TRUE),
    cases_method2 = sum(method2_cases, na.rm = TRUE),
    cases_method3 = sum(method3_cases, na.rm = TRUE),
    cases_method1b = sum(method1b_cases, na.rm = TRUE),
    cases_method5 = sum(method5_cases, na.rm = TRUE),
    cases_method0=sum(method0_cases),
    
    # Prevalence rates
    prev_unadjusted = round(safe_div(cases_unadjusted, population_total) * 1e5, 3),
    prev_method1 = round(safe_div(cases_method1, population_total) * 1e5, 3),
    prev_method2 = round(safe_div(cases_method2, population_total) * 1e5, 3),
    prev_method3 = round(safe_div(cases_method3, population_total) * 1e5, 3),
    prev_method1b = round(safe_div(cases_method1b, population_total) * 1e5, 3),
    prev_method5 = round(safe_div(cases_method5, population_total) * 1e5, 3),
    prev_method0=round(safe_div(cases_method0, population_total)*1e5,3),
    
    # Deaths
    deaths_unadjusted = sum(deaths_unadjusted, na.rm = TRUE),
    deaths_method1 = sum(deaths_method1, na.rm = TRUE),
    deaths_method2 = sum(deaths_method2, na.rm = TRUE),
    deaths_method3 = sum(deaths_method3, na.rm = TRUE),
    deaths_method1b = sum(deaths_method1b, na.rm = TRUE),
    deaths_method5 = sum(deaths_method5, na.rm = TRUE),
    deaths_method0=sum(deaths_method0, na.rm = T),
    
    # YLD
    yld_unadjusted = sum(yld_unadjusted, na.rm = TRUE),
    yld_method1 = sum(yld_method1, na.rm = TRUE),
    yld_method2 = sum(yld_method2, na.rm = TRUE),
    yld_method3 = sum(yld_method3, na.rm = TRUE),
    yld_method1b = sum(yld_method1b, na.rm = TRUE),
    yld_method5 = sum(yld_method5, na.rm = TRUE),
    yld_method0=sum(yld_method0, na.rm = T),
    
    # YLL
    yll_unadjusted = sum(yll_unadjusted, na.rm = TRUE),
    yll_method1 = sum(yll_method1, na.rm = TRUE),
    yll_method2 = sum(yll_method2, na.rm = TRUE),
    yll_method3 = sum(yll_method3, na.rm = TRUE),
    yll_method1b = sum(yll_method1b, na.rm = TRUE),
    yll_method5 = sum(yll_method5, na.rm = TRUE),
    yll_method0=sum(yll_method0, na.rm = T),
    
    # Crude DALYs
    dalys_unadjusted = sum(dalys_unadjusted, na.rm = TRUE),
    dalys_method1 = sum(dalys_method1, na.rm = TRUE),
    dalys_method2 = sum(dalys_method2, na.rm = TRUE),
    dalys_method3 = sum(dalys_method3, na.rm = TRUE),
    dalys_method1b = sum(dalys_method1b, na.rm = TRUE),
    dalys_method5 = sum(dalys_method5, na.rm = TRUE),
    dalys_method0=sum(dalys_method0, na.rm = T),
    
    # DALY rates
    daly_rate_unadjusted = sum(daly_rate_unadjusted, na.rm = TRUE),
    daly_rate_method1 = sum(daly_rate_method1, na.rm = TRUE),
    daly_rate_method2 = sum(daly_rate_method2, na.rm = TRUE),
    daly_rate_method3 = sum(daly_rate_method3, na.rm = TRUE),
    daly_rate_method1b = sum(daly_rate_method1b, na.rm = TRUE),
    daly_rate_method5 = sum(daly_rate_method5, na.rm = TRUE),
    daly_rate_method0=sum(daly_rate_method0, na.rm = T),
    .groups = "drop"
  )|>
  filter(
    
    Level4%in%c("Long labour" ,"Postpartum haemorrhage" ,"Long labour","Obstructed labour due to maternal pelvic abnormality" ,"Obstructed labour due to other causes"  
    )
  )

# -----------------------------------------------------------------------------
# 12. ANNUAL TOTALS
# -----------------------------------------------------------------------------

cat("\n[10] Computing annual totals...\n")

annual_totals <- national_summary %>%
  group_by(Year,Level4) %>%
  summarise(
    # Population
    population = sum(unique(population_total)),
    
    # Cases
    cases_unadjusted = sum(cases_unadjusted),
    cases_method1 = sum(cases_method1),
    cases_method2 = sum(cases_method2),
    cases_method3 = sum(cases_method3),
    cases_method1b = sum(cases_method1b),
    cases_method5 = sum(cases_method5),
    cases_method0=sum(cases_method0),
    
    # Deaths
    deaths_unadjusted = sum(deaths_unadjusted),
    deaths_method1 = sum(deaths_method1),
    deaths_method2 = sum(deaths_method2),
    deaths_method3 = sum(deaths_method3),
    deaths_method1b = sum(deaths_method1b),
    deaths_method5 = sum(deaths_method5),
    deaths_method0=sum(deaths_method0),
    
    # Crude DALYs
    dalys_unadjusted = round(sum(dalys_unadjusted), 2),
    dalys_method1 = round(sum(dalys_method1), 2),
    dalys_method2 = round(sum(dalys_method2), 2),
    dalys_method3 = round(sum(dalys_method3), 2),
    dalys_method1b = round(sum(dalys_method1b), 2),
    dalys_method5 = round(sum(dalys_method5), 2),
    dalys_method0=round(sum(dalys_method0),2),
    
    # DALY rates (per 100,000)
    daly_rate_unadjusted = round(sum(daly_rate_unadjusted), 2),
    daly_rate_method1 = round(sum(daly_rate_method1), 2),
    daly_rate_method2 = round(sum(daly_rate_method2), 2),
    daly_rate_method3 = round(sum(daly_rate_method3), 2),
    daly_rate_method1b = round(sum(daly_rate_method1b), 2),
    daly_rate_method5 = round(sum(daly_rate_method5), 2),
    daly_rate_method0=round(sum(daly_rate_method0),2),
    
    .groups = "drop"
  )

## filter for the maternal_delivery  Respiratory distress of newborn totals for the year
cat("\n=== maternal_delivery Annual Totals ===\n")


## Annula totals for the maternal_delivery  
maternal_delivery_annual_totals<-annual_totals|>
  filter(!is.na(Level4))|>
  mutate(maternal_delivery_total=cases_unadjusted+deaths_unadjusted)|>
  
  filter(
    
    Level4%in%c("Long labour" ,"Postpartum haemorrhage" ,"Long labour","Obstructed labour due to maternal pelvic abnormality" ,"Obstructed labour due to other causes"  
    )
  )




maternal_delivery_to_cases<-maternal_delivery_annual_totals|>
  
  filter(
    
    Level4%in%c("Long labour" ,"Postpartum haemorrhage" ,"Long labour","Obstructed labour due to maternal pelvic abnormality" ,"Obstructed labour due to other causes"  
    )
  )|>
  
  dplyr::select(Year,maternal_delivery_total,population,Level4, deaths_unadjusted,cases_unadjusted)|>
  mutate(
    proportions_cases=maternal_delivery_total/population,
    prop_deaths_to_cases=deaths_unadjusted/maternal_delivery_total,
    deaths_to_cases_overall=deaths_unadjusted/population
  )|>
  ungroup()|>
  dplyr::select(
    Year,
    proportions_cases,
    prop_deaths_to_cases,
    deaths_to_cases_overall
  )

# -----------------------------------------------------------------------------
# 13. SUMMARY STATISTICS WITH 95% CI
# -----------------------------------------------------------------------------

cat("\n[11] Computing summary statistics with 95% CI...\n")

# Get total population
# total_population <- maternal_delivery_complete %>%
#   filter(!is.na(Level4)) %>%
#   group_by(Year) %>%
#   pull(population_total) %>%
#   sum(na.rm = TRUE)*0.5

## Total population across all years
total_population <- maternal_delivery_complete |>
  filter(
    
    Level4%in%c("Long labour" ,"Postpartum haemorrhage" ,"Long labour","Obstructed labour due to maternal pelvic abnormality" ,"Obstructed labour due to other causes"  
    )
  )|>
  
  filter(!is.na(Level4)) %>%
  distinct(county,Year, population_total) %>%
  summarise(total = sum(population_total, na.rm = TRUE)) %>%
  pull(total)

#' Compute comprehensive summary for a method
compute_method_summary <- function(data, 
                                   case_col, death_col, yld_col, yll_col, 
                                   daly_col, daly_rate_col, method_name) {
  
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
  daly_rate <- safe_div(total_dalys, total_population)
  
  # CI for rates
  prev_lo <- safe_div(ci_cases$lo, total_population) * 1e5
  prev_hi <- safe_div(ci_cases$hi, total_population) * 1e5
  mort_lo <- safe_div(ci_deaths$lo, total_population) * 1e5
  mort_hi <- safe_div(ci_deaths$hi, total_population) * 1e5
  daly_rate_lo <- safe_div(ci_dalys$lo, total_population) * 1e5
  daly_rate_hi <- safe_div(ci_dalys$hi, total_population) * 1e5
  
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
    Prevalence = fmt_ci(crude_prev, prev_lo, prev_hi),
    # Morbidity=fmt_c1(morbidity_rate, morb_lo,morb_hi),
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
  
  compute_method_summary(maternal_delivery_complete|>
                           filter(!is.na(Level4)), "cases_unadjusted", "deaths_unadjusted",
                         "yld_unadjusted", "yll_unadjusted", "dalys_unadjusted",
                         "daly_rate_unadjusted", "Unadjusted"),
  
  compute_method_summary(maternal_delivery_complete|>
                           filter(!is.na(Level4)), "cases_unadjusted", "deaths_unadjusted",
                         "yld_unadjusted", "yll_unadjusted", "dalys_unadjusted",
                         "daly_rate_unadjusted", "Unadjusted"),
  compute_method_summary(maternal_delivery_complete|>
                           filter(!is.na(Level4)), "method1_cases", "deaths_method1",
                         "yld_method1", "yll_method1", "dalys_method1",
                         "daly_rate_method1", "Method 1 (Facility)"),
  compute_method_summary(maternal_delivery_complete|>
                           filter(!is.na(Level4)), "method2_cases", "deaths_method2",
                         "yld_method2", "yll_method2", "dalys_method2",
                         "daly_rate_method2", "Method 2 (Catchment)"),
  compute_method_summary(maternal_delivery_complete|>
                           filter(!is.na(Level4)), "method3_cases", "deaths_method3",
                         "yld_method3", "yll_method3", "dalys_method3",
                         "daly_rate_method3", "Method 3 (Bed Capacity)"),
  compute_method_summary(maternal_delivery_complete|>
                           filter(!is.na(Level4)), "method1b_cases", "deaths_method1b",
                         "yld_method1b", "yll_method1b", "dalys_method1b",
                         "daly_rate_method1b", "Method 1b (Level 4-6)"),
  compute_method_summary(maternal_delivery_complete|>
                           filter(!is.na(Level4)), "method5_cases", "deaths_method5",
                         "yld_method5", "yll_method5", "dalys_method5",
                         "daly_rate_method5", "Method 5 (MOH 718)"),
  compute_method_summary(maternal_delivery_complete|>
                           filter(!is.na(Level4)), "method0_cases", "deaths_method0",
                         "yld_method0", "yll_method0", "dalys_method0",
                         "daly_rate_method0", "Method 0 KHIS Aggregate")
)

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
unboundling_only <- maternal_delivery_complete %>%
  filter(!is.na(Level4) )
summary_by_method <- compute_all_methods_summary(unboundling_only)

# 13a. SAME SUMMARY, BROKEN OUT PER CONDITION -----------------------------
# Level5 carries the substance-specific condition label for this package
# (e.g. "Disorders due to use of alcohol", "...cannabis", "...opioids"), so
# it is the natural "by condition" grouping - Level4 collapses to a single
# value ("Disorders due to substance use") for every 6c4x code and is not
# usable for a condition-level breakdown.
cat("\n[12a] Computing summary-by-method for each condition (Level5)...\n")

summary_by_method_by_condition <- unboundling_only%>%
  group_split(Level4) %>%
  map_dfr(~ compute_all_methods_summary(.x) %>%
            mutate(Condition = unique(.x$Level4), .before = Method))

# -----------------------------------------------------------------------------




# -----------------------------------------------------------------------------
# 14. AGE-STANDARDIZED RATES
# -----------------------------------------------------------------------------

cat("\n[12] Computing age-standardized rates...\n")

#' Compute ASR for all methods
compute_asr_all_methods <- function(data, case_col, death_col, pop_col) {
  
  # ASR for cases
  asr_cases <- data %>%
    group_by(`Age years categorical`) %>%
    summarise(
      cases = sum(.data[[case_col]], na.rm = TRUE),
      pop = sum(.data[[pop_col]], na.rm = TRUE),
      .groups = "drop"
    ) %>%
    compute_asr("cases", "pop", "Age years categorical")
  
  # ASR for deaths
  asr_deaths <- data %>%
    group_by(`Age years categorical`) %>%
    summarise(
      deaths = sum(.data[[death_col]], na.rm = TRUE),
      pop = sum(.data[[pop_col]], na.rm = TRUE),
      .groups = "drop"
    ) %>%
    compute_asr("deaths", "pop", "Age years categorical")
  
  return(list(asr_cases = asr_cases, asr_deaths = asr_deaths))
}

# Compute ASR for all methods
asr_results <- list(
  Unadjusted = compute_asr_all_methods(maternal_delivery_complete|>
                                         filter(!is.na(Level4)), "cases_unadjusted", "deaths_unadjusted", "population_total"),
  Method1 = compute_asr_all_methods(maternal_delivery_complete|>
                                      filter(!is.na(Level4)), "method1_cases", "deaths_method1", "population_total"),
  Method2 = compute_asr_all_methods(maternal_delivery_complete|>
                                      filter(!is.na(Level4)), "method2_cases", "deaths_method2", "population_total"),
  Method3 = compute_asr_all_methods(maternal_delivery_complete|>
                                      filter(!is.na(Level4)), "method3_cases", "deaths_method3", "population_total"),
  Method1b = compute_asr_all_methods(maternal_delivery_complete|>
                                       filter(!is.na(Level4)), "method1b_cases", "deaths_method1b", "population_total"),
  Method5 = compute_asr_all_methods(maternal_delivery_complete|>
                                      filter(!is.na(Level4)), "method5_cases", "deaths_method5", "population_total"),
  Method0 = compute_asr_all_methods(maternal_delivery_complete|>
                                      filter(!is.na(Level4)), "method0_cases", "deaths_method0", "population_total")
)

# Format ASR results
asr_summary <- tibble(
  Method = names(asr_results),
  `ASR Prevalence` = map_dbl(asr_results, ~ .x$asr_cases),
  `ASR Mortality` = map_dbl(asr_results, ~ .x$asr_deaths)
)

# -----------------------------------------------------------------------------
# 15. EXPORT TO EXCEL
# -----------------------------------------------------------------------------

cat("\n[13] Exporting results to Excel...\n")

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

## We add the intervention code

intervention <- tribble(
  ~intervention_name, ~`Intervention No`,
  # "Maternity - Delivery Tariffs (Level 6)", "INTERV-NRFH-2026-04-0006",
  "Delivery Tariff Revision and Unbundling of Labour Monitoring from Delivery", "INTERV-RMNCAH-2026-04-0005"
)


# ---- RENAME BEFORE WRITE ----------------------------------------------------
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
    )))|>
    rename_with(
      ~str_replace(.x,
                   "population_total","Estimated expectant women")
    )
}


# -----------------------------------------------------------------------------

maternal_delivery_complete1<-maternal_delivery_complete|>
  filter(!is.na(Level4))|>
  dplyr::select( everything()) |>
  crossing( intervention) |>   # This creates the cross product
  arrange(`Intervention No`) |>
  dplyr::select(`Intervention No`, intervention_name, everything())
national_summary1<-national_summary|>
  dplyr::select( everything()) |>
  crossing(intervention) |>   # This creates the cross product
  arrange() |>
  dplyr::select(`Intervention No`, intervention_name, everything())

annual_totals1<-annual_totals|>
  dplyr::select( everything()) |>
  crossing(intervention) |>   # This creates the cross product
  arrange(`Intervention No`) |>
  dplyr::select(`Intervention No`, intervention_name, everything())

summary_by_method1<-summary_by_method|>
  dplyr::select( everything()) |>
  crossing(intervention) |>   # This creates the cross product
  arrange(`Intervention No`) |>
  dplyr::select(`Intervention No`, intervention_name, everything())
asr_summary1<-asr_summary|>
  dplyr::select( everything()) |>
  crossing(intervention) |>   # This creates the cross product
  arrange(`Intervention No`) |>
  dplyr::select(`Intervention No`, intervention_name, everything())

summary_by_method_by_condition1<-summary_by_method_by_condition|> 
  dplyr::select( everything()) |>
  crossing(intervention) |>   # This creates the cross product
  arrange(`Intervention No`) |>
  dplyr::select(`Intervention No`, intervention_name, everything())

# 15.1 Main results ============================================================

## Rename the columns

maternal_delivery_complete1 <- rename_burden(maternal_delivery_complete1)
national_summary1            <- rename_burden(national_summary1)
annual_totals1               <- rename_burden(annual_totals1)
summary_by_method1           <- rename_burden(summary_by_method1)
asr_summary1                 <- rename_burden(asr_summary1)
summary_by_method_by_condition1<-rename_burden(summary_by_method_by_condition1)


### save ---------------------------------------------------------

write_sheet(wb, "maternal_delivery_Complete", maternal_delivery_complete1)

write_sheet(wb, "National_Summary", national_summary1)
write_sheet(wb, "Annual_Totals", annual_totals1)
write_sheet(wb, "Summary_by_Method", summary_by_method1)
write_sheet(wb, "Summary_by_Method_by_condition", summary_by_method_by_condition1)
write_sheet(wb, "ASR_Summary", asr_summary1)

# 15.2 County-level summaries --------------------------------------------------
county_summary <- maternal_delivery_complete1 %>%
  
  group_by(county) %>%
  summarise(
    Population = sum(`Estimated expectant women`, na.rm = TRUE),
    Cases = sum(cases_observed, na.rm = TRUE),
    Deaths = sum(deaths_observed, na.rm = TRUE),
    DALYs = round(sum(dalys_observed, na.rm = TRUE), 2),
    `DALY Rate` = round(safe_div(sum(dalys_observed, na.rm = TRUE), 
                                 sum(`Estimated expectant women`, na.rm = TRUE)) * 1e5, 2),
    .groups = "drop"
  ) %>%
  arrange(desc(DALYs))|>
  dplyr::select( everything()) |>
  crossing(intervention) |>   # This creates the cross product
  arrange(`Intervention No`) |>
  dplyr::select(`Intervention No`, intervention_name, everything())

## Rename and save -------------------------------------------------------------
county_summary               <- rename_burden(county_summary)

write_sheet(wb, "County_Summary", county_summary)

# 15.3 Method comparison -------------------------------------------------------
method_comparison <- maternal_delivery_complete %>%
  filter(!is.na(Level4))|>
  group_by(Year, Level4) %>%
  summarise(
    Population = sum(unique(population_total), na.rm = TRUE),
    morbidity_unadjusted=sum(cases_unadjusted),
    morbidity_KHIS_Agg_cases=sum(method0_cases,na.rm=T),
    mortality_unadjusted=sum(deaths_unadjusted),
    mortality_KHIS_Agg_cases=sum(deaths_method0,na.rm=T),
    `DALYs_Unadjusted` = round(sum(dalys_unadjusted, na.rm = TRUE), 0),
    `DALYs_Method1` = round(sum(dalys_method1, na.rm = TRUE), 0),
    `DALYs_Method2` = round(sum(dalys_method2, na.rm = TRUE), 0),
    `DALYs_Method3` = round(sum(dalys_method3, na.rm = TRUE), 0),
    `DALYs_Method1b` = round(sum(dalys_method1b, na.rm = TRUE), 0),
    `DALYs_Method5` = round(sum(dalys_method5, na.rm = TRUE), 0),
    `DALYs_KHIS Aggregate` = round(sum(dalys_method0, na.rm = TRUE), 0),
    .groups = "drop"
  )
method_comparison<-method_comparison|>
  dplyr::select( everything()) |>
  crossing(intervention) |>   # This creates the cross product
  arrange(`Intervention No`) |>
  dplyr::select(`Intervention No`, intervention_name, everything())


## Rename and save ============================================================ 
method_comparison            <- rename_burden(method_comparison)
## save to excel
write_sheet(wb, "Method_Comparison", method_comparison)

# 15.4 KHIS triangulation results ----------------------------------------------
mtd0_est<-mtd0_est|>
  dplyr::select( everything()) |>
  crossing(intervention) |>   # This creates the cross product
  arrange(`Intervention No`) |>
  dplyr::select(`Intervention No`, intervention_name, everything())
write_sheet(wb, "KHIS_Triangulation_DATA", mtd0_est)

## Subset for the maternal_delivery 
mtd0_est1<-mtd0_est|>
  filter(!is.na(Level4))
## Rename and save to excel workbook
mtd0_est1<-rename_burden(mtd0_est1)

write_sheet(wb, "KHIS_Triangulation1", mtd0_est)


# 15.5 Metadata for the description of the analysis ----------------------------
metadata <- tibble(
  Parameter = c(
    "Disease",
    "ICD-11 Code",
    "Disability Weight",
    "DW Source",
    "Relative Risk (RR)",
    "RR Source",
    "Time Period",
    "Data Source",
    "Methods Applied",
    "YLD Formula",
    "YLL Formula",
    "DALYs Formula",
    "CI Method",
    "PAF Method",
    "Standardization",
    "KHIS Data Used",
    "Date Generated",
    "R Version",
    "Platform"
  ),
  Value = c(
    DISEASE_CONFIG$label,
    DISEASE_CONFIG$icd11,
    as.character(0.0051),
    0.0051,
    as.character(DISEASE_CONFIG$rr),
    DISEASE_CONFIG$rr_source,
    paste(DISEASE_CONFIG$year_start, "-", DISEASE_CONFIG$year_end),
    "DHIS2 M&M Tracker + KHIS Aggregate",
    paste(DISEASE_CONFIG$methods, collapse = ", "),
    "Prevalence (per 100,000) × Disability Weight",
    "Deaths × Remaining Life Expectancy (KNBS)",
    "YLL + YLD",
    "Exact Mid-P Poisson (95% CI)",
    "Levin's Formula: P(RR-1)/[P(RR-1)+1]",
    "Direct Age-Standardization (pop_lookup reference)",
    "Yes - MOH 705 A & B Outpatient summaries",
    format(Sys.Date(), "%d %B %Y"),
    as.character(getRversion()),
    ifelse(.Platform$OS.type == "windows", "Windows", "Unix/Linux")
  )
)

write_sheet(wb, "Metadata", metadata)

# 15.6 Save workbook
saveWorkbook(wb, file = OUTPUT_FILE, overwrite = TRUE)
cat("\n✅ Excel file saved:\n  ", normalizePath(OUTPUT_FILE))

# -----------------------------------------------------------------------------
# 16. CONSOLE OUTPUT SUMMARY
# -----------------------------------------------------------------------------

cat("\n", rep("=", 100), "\n", sep = "")
cat("maternal_delivery - BURDEN OF DISEASE - FINAL SUMMARY\n")
cat(rep("=", 100), "\n\n", sep = "")

# Key findings
cat("📊 KEY FINDINGS:\n")
cat("  Disease:", DISEASE_CONFIG$label, "\n")
cat("  ICD-11:", DISEASE_CONFIG$icd11, "\n")
cat("  Disability Weight:", 0.0051, "\n")
cat("  Total Records:", nrow(maternal_delivery_raw), "\n")
cat("  Total Population:", fmt_n(total_population), "\n")
cat("  Time Period:", DISEASE_CONFIG$year_start, "-", DISEASE_CONFIG$year_end, "\n\n")

# Annual averages
annual_avg <- annual_totals %>%
  summarise(
    avg_cases = mean(cases_unadjusted, na.rm = TRUE),
    avg_deaths = mean(deaths_unadjusted, na.rm = TRUE),
    avg_dalys = mean(dalys_unadjusted, na.rm = TRUE)
  )

cat("📈 ANNUAL AVERAGES (", DISEASE_CONFIG$year_start, "-", DISEASE_CONFIG$year_end, "):\n", sep = "")
cat("  Avg Cases/Year:", fmt_n(round(annual_avg$avg_cases)), "\n")
cat("  Avg Deaths/Year:", fmt_n(round(annual_avg$avg_deaths)), "\n")
cat("  Avg DALYs/Year:", fmt_n(round(annual_avg$avg_dalys)), "\n\n")

# Method comparison
cat("📊 METHOD COMPARISON (DALYs - Latest Year):\n")
method_comparison %>%
  filter(Year == max(Year)) %>%
  pivot_longer(cols = starts_with("DALYs_Method"), 
               names_to = "Method", 
               values_to = "DALYs") %>%
  mutate(Method = str_replace(Method, "DALYs_", "")) %>%
  arrange(desc(DALYs)) %>%
  mutate(Rank = row_number()) %>%
  print()

# KHIS triangulation summary
cat("\n📊 KHIS TRIANGULATION SUMMARY:\n")
mtd0_est1 %>%
  group_by(Year) %>%
  summarise(
    KHIS_Total = sum(KHIS_Aggregate_adjusted_cases, na.rm = TRUE),
    Tracker_Total = sum(KHIS_Tracker, na.rm = TRUE),
    Ratio = round(KHIS_Total / Tracker_Total, 2),
    .groups = "drop"
  ) %>%
  print()

cat("\n📁 OUTPUT FILES:\n")
cat("  ", normalizePath(OUTPUT_FILE), "\n\n")
cat("  Excel Sheets:\n")
cat("    ✓ maternal_delivery_Complete - Full dataset\n")
cat("    ✓ National_Summary - National stratified results\n")
cat("    ✓ Annual_Totals - Yearly summary\n")
cat("    ✓ Summary_by_Method - Methods comparison with CI\n")
cat("    ✓ ASR_Summary - Age-standardized rates\n")
cat("    ✓ County_Summary - County-level results\n")
cat("    ✓ Method_Comparison - Yearly method comparison\n")
cat("    ✓ KHIS_Triangulation - KHIS aggregate comparison\n")
cat("    ✓ Metadata - Analysis documentation\n")

cat("\n", rep("=", 100), "\n", sep = "")
cat("✅ ANALYSIS COMPLETE - ", format(Sys.time(), "%Y-%m-%d %H:%M:%S"), "\n")
cat(rep("=", 100), "\n", sep = "")

# -----------------------------------------------------------------------------
# 17. OPTIONAL: INTERACTIVE VIEW
# -----------------------------------------------------------------------------

if (interactive()) {
  cat("\n🔍 Interactive view available:\n")
  View(maternal_delivery_complete)
  View(national_summary)
  View(summary_by_method)
  View(county_summary)
  View(mtd0_est)
}

# -----------------------------------------------------------------------------
# 18. SAVE R ENVIRONMENT (Optional)
# -----------------------------------------------------------------------------

# Uncomment to save workspace
# save.image(file.path(OUTPUT_CONFIG$dir, 
#                      paste0("maternal_delivery_Workspace_", OUTPUT_CONFIG$date_stamp, ".RData")))

# -----------------------------------------------------------------------------
# 16. SAVE R ENVIRONMENT (Optional)
# -----------------------------------------------------------------------------

# Uncomment to save workspace
# save.image(file.path(OUTPUT_CONFIG$dir, 
#                      paste0("maternal_delivery_Workspace_", OUTPUT_CONFIG$date_stamp, ".RData")))

# =============================================================================
# END OF ANALYSIS
# =============================================================================

