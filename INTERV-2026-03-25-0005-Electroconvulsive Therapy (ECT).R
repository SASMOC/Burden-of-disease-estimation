# INTERV-2026-03-25-0005 	Electroconvulsive Therapy (ECT)
# =============================================================================

# =============================================================================
# DISEASE: Mental health condition for the s
# ICD-11: 6a70, 6a71, 6a72, 6a73, 6a80 (.3 -.5), 6a20, 6a21, 6a22,
#         6a41, 6a60, 6a61, 6a62, 6a6y, 6a6z, 6a7y, 6a7z
# DISABILITY WEIGHT: extracted dynamically from the GBD disability-weights
#   warehouse dataset (mild/moderate/severe depressive, schizophrenia and
#   bipolar states), case-weighted by the observed ECT severity mix. See
#   DISEASE_CONFIG$dw, set after ECT_raw is built in Section 5.
# RR FOR MORTALITY: 3.0 (GBD 2019)
# DATA SOURCE: DHIS2 M&M Tracker only (NO KHIS Aggregate)
# METHODS: M0 (Unadjusted), M1 (Facility), M2 (Catchment), M3 (Bed Capacity),
#          M1b (Level 4-6), M5 (MOH 718), method0 is the KHIS aggregate values
# =============================================================================

# -----------------------------------------------------------------------------
# 0. ENVIRONMENT SETUP & DEPENDENCIES
# -----------------------------------------------------------------------------

rm(list = ls())
gc()
Sys.setenv('R_MAX_VSIZE' =64000000000)  
system("vm_stat")  # macOS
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
getwd()
source("master_cleaning.R")

# -----------------------------------------------------------------------------
# 2. DISEASE-SPECIFIC CONSTANTS
# -----------------------------------------------------------------------------

DISEASE_CONFIG <- list(
  code_pattern = c("6a70, 6a71, 6a72, 6a73, 6a80 (.3-.5), 6a20, 6a21, 6a22, 6a41, 6a60, 6a61, 6a62, 6a6y, 6a6z, 6a7y, 6a7z"),
  label = "Electroconvulsive Therapy",
  icd11 = c("6a70, 6a71, 6a72, 6a73, 6a80 (.3-.5), 6a20, 6a21, 6a22, 6a41, 6a60, 6a61, 6a62, 6a6y, 6a6z, 6a7y, 6a7z"),
  dw = NA_real_,  # set below from the GBD disability-weights warehouse extraction (see Section 5)
  rr = 1,
  year_start = 2022,
  year_end = 2025,
  dw_source = "GBD disability-weights warehouse dataset (case-weighted mean, mild/moderate/severe)",
  rr_source = "GBD 2021",
  methods = c("Unadjusted", "M1_Facility", "M2_Catchment", 
              "M3_BedCapacity", "M1b_Level4-6", "M5_MOH718","M0_KHIS_aggregate")
  
)

# Output configuration
OUTPUT_CONFIG <- list(
  dir = "Outputs",
  prefix = "Electroconvulsive Therapy",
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


# Shared join keys
STRATA_KEYS <- c("county", "Year", "gender", "Age years categorical",
                 "M&MCCoD  Reporting Mode","icd_category")

POP_KEYS <- c(
  "county",
  "Year" = "year_le",
  "Age years categorical" = "age_group",
  "gender" = "sex"
)


# -----------------------------------------------------------------------------
# 4. POPULATION LOOKUP
# -----------------------------------------------------------------------------

# Shared population lookup
# =============================================================================
# SECTION 2: PREPARE MAIN DATAFRAME WITH STANDARDIZED STRUCTURE
# =============================================================================


population<-population|>
  mutate(
    age_group = case_when(
      age_group %in%c( "4-Jan","Jan-4") ~ "1-4",
      age_group %in%c( "9-May","May-9") ~ "5-9",
      age_group %in%c( "14-Oct","Oct-14" )~ "10-14",
      TRUE ~ age_group

    )
  )
cat("\n[Mental health] Preparing data...\n")

population<-population

## Real demographic population denominator (adults 18+, both sexes, matching
## this disease's PICO scope), one figure per county-year. Replaces the
## KHIS-caseload-based "ECT_pop" everywhere population_total is used, so
## prevalence/mortality/DALY rates are cases-over-population instead of
## cases-over-cases.
pop_lookup_ect <- population |>
  filter(!age_group %in% c("<1", "1-4", "5-9", "10-14")) |>
  group_by(county, year_le) |>
  summarise(real_population = sum(population, na.rm = TRUE), .groups = "drop")

# Create standardized data frame with all required columns


# -----------------------------------------------------------------------------
# 5. DATA PREPARATION - ECT mental health disorders
# -----------------------------------------------------------------------------

## read the disability weights from warehouse
dw<- fread("https://warehouse.cema.africa/api/v2/dataset/gbd-disability-weights/CKmbjJIQYe0?fmt=csv")|>
  janitor::clean_names()

cat("Electroconvulsive Therapy mental health - BURDEN OF DISEASE ANALYSIS\n")

DW_FALLBACK_YEAR <- 2023L

dw_electroconvulsive_therapy <- as_tibble(dw) %>%
  mutate(across(c(mean, lower, upper), as.numeric),
         year = as.integer(year)) %>%
  filter(grepl("depressive disorder|schizo|bipolar", health_state_name, ignore.case = TRUE)) %>%
  mutate(
    gbd_state = case_when(
      # grepl("")
      grepl("mild",   sequela_name, ignore.case = TRUE) ~ "mild",
      grepl("moderate",sequela_name, ignore.case = TRUE) ~ "moderate",
      grepl("severe", sequela_name, ignore.case = TRUE) ~ "severe")
    ) %>%
  group_by(gbd_state) %>%
  arrange(gbd_state, desc(year)) %>%
  summarise(
    dw        = first(mean),
    dw_lower  = first(lower),
    dw_upper  = first(upper),
    dw_year   = first(year),
    .groups   = "drop"
  )|>na.omit()

cat(rep("=", 100), "\n\n", sep = "")

cat("[1] ECT Complications & Emergency Obs Care records from DHIS2...\n")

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
    facilities_df,
    by = c("Organisation unit code" = "code")
  ) %>%
  mutate(
    `Age years categorical` = fix_age_groups(`Age years categorical`),
    county = fix_county_names(county)
  )

# Extract ECT records
ECT_raw <- df_dfs %>%
  filter(grepl(
    "6a70|6a71|6a72|6a73|6a80.3|6a80.4|6a80.5|6a20|6a21|6a22|6a41|6a60|6a61|6a62|6a6y|6a6z|6a7y|6a7z|mb26.",
    Final_Code,
    ignore.case = TRUE
  )) %>%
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
        code == 13939 ~ "Level 4",
        TRUE ~ keph_level_name
      )),
    by = c("Organisation unit code" = "code")
  ) %>%
  mutate(
    `Age years categorical` = fix_age_groups(`Age years categorical`),
    
    group_icd_category=case_when(
      grepl("6a70|6a7z", Final_Code, ignore.case = TRUE) ~ "6a70 - Single episode depressive disorder",
      grepl("6a71", Final_Code, ignore.case = TRUE) ~ "6a71 - Recurrent depressive disorder",
      grepl("6a72", Final_Code, ignore.case = TRUE) ~ "6a72 - Persistent mood disorder",
      grepl("6a73", Final_Code, ignore.case = TRUE) ~ "6a73 - Other specified mood disorder",
      grepl("6a80", Final_Code, ignore.case = TRUE) ~ "6a80 - Rapid cycling disorder",
      grepl("6a20", Final_Code, ignore.case = TRUE) ~ "6a20 - Schizophrenia",
      grepl("6a21", Final_Code, ignore.case = TRUE) ~ "6a21 - Schizoaffective disorder",
      grepl("6a22", Final_Code, ignore.case = TRUE) ~ "6a22 - Schizotypal disorder",
      grepl("6a41", Final_Code, ignore.case = TRUE) ~ "6a41 - Delusional disorder",
      grepl("6a60", Final_Code, ignore.case = TRUE) ~ "6a60 - Bipolar type I disorder",
      grepl("6a61", Final_Code, ignore.case = TRUE) ~ "6a61 - Bipolar type II disorder",
      grepl("mb26.a",Final_Code, ignore.case = "TRUE")~"MB26.A- Suicide ideation",
      TRUE ~ "Other"
    ),
   Level6a=case_when(is.na(Level6)~coalesce(
      Level5,Level4
    ),
    TRUE~Level6),
    gbd_state=case_when(
      grepl("mild",   Level6a, ignore.case = TRUE) ~ "mild",
      grepl("moderate",Level6a, ignore.case = TRUE) ~ "moderate",
      grepl("severe", Level6a, ignore.case = TRUE) ~ "severe",
    )
    
    
  ) %>%
  filter(
    Year >= DISEASE_CONFIG$year_start,
    Year <= DISEASE_CONFIG$year_end
  ) %>%

left_join(dw_electroconvulsive_therapy, by = c("gbd_state"))|>
  rename(
    keph_level_name = keph_level_name.x,
    county          = county.x
  )
# |>
  
  ## PICO population of interest is Adults where we consider 18 years and above as adults
  # filter(`Age years`>=18)

cat("   Records found:", nrow(ECT_raw), "\n")

## Derive a single disease-level disability weight from the warehouse
## extraction, case-weighted by the observed mild/moderate/severe mix among
## actual ECT records (each row in ECT_raw = 1 case, so a plain mean is
## already case-weighted).
DISEASE_CONFIG$dw       <- mean(ECT_raw$dw, na.rm = TRUE)
DISEASE_CONFIG$dw_lower <- mean(ECT_raw$dw_lower, na.rm = TRUE)
DISEASE_CONFIG$dw_upper <- mean(ECT_raw$dw_upper, na.rm = TRUE)

cat("   Disability weight (case-weighted, from warehouse extraction):",
    round(DISEASE_CONFIG$dw, 4),
    "(", round(DISEASE_CONFIG$dw_lower, 4), "-", round(DISEASE_CONFIG$dw_upper, 4), ")\n")


# Display ICD code distribution
cat("\n[2] ICD-11 code distribution:\n")
ECT_raw %>%
  group_by(gbd_state) %>%
  summarise(Count = n(), .groups = "drop") %>%
  arrange(desc(Count)) %>%
  pivot_wider(names_from = gbd_state, values_from = Count)

# Display age distribution
cat("\n[3] Age distribution:\n")
ECT_raw %>%
  group_by(`Age years categorical`) %>%
  summarise(Count = n(), .groups = "drop") %>%
  print()

# Display gender distribution
cat("\n[4] Gender distribution:\n")
ECT_raw %>%
  group_by(Level4) %>%
  summarise(Count = n(), .groups = "drop") %>%
  print()

# Display reporting mode distribution
cat("\n[5] Reporting mode distribution:\n")
ECT_raw %>%
  group_by(`M&MCCoD  Reporting Mode`,Level4) %>%
  summarise(Count = n(), .groups = "drop") %>%
  print()

# -----------------------------------------------------------------------------
# 6. CASE ESTIMATION METHODS
# -----------------------------------------------------------------------------


# -----------------------------------------------------------------------------
# 6. KHIS AGGREGATE DATA TRIANGULATION
# -----------------------------------------------------------------------------

cat("\n[3] Loading KHIS aggregate data for triangulation...\n")

# 6a. Tracker summary by strata
summary_ECT <-ECT_raw %>%
  count(Year, county, gender, `Age years categorical`, `M&MCCoD  Reporting Mode`,gbd_state,
        group_icd_category, Level4) %>%
  ungroup() %>%
  arrange(`M&MCCoD  Reporting Mode`)

# 6b. County-level totals (2022 onwards)
county_summary <- summary_ECT %>%
  group_by(Year, county,gbd_state) %>%
  summarise(cases = sum(n), .groups = "drop") %>%
  ungroup()|>
  pivot_wider(names_from =gbd_state, values_from = cases, values_fill = 0)|>
  ungroup()
# 6c. KHIS aggregate with reporting rate
cat("   Reading KHIS ECT data...\n")


# population_1 <- population1 %>%
#   full_join(deliveries_clean, by = c("year_le" = "year", "county" = "county"))

## ECT is delivered for depressive, schizophrenia-spectrum, and bipolar
## disorders (see DISEASE_CONFIG$icd11), so the KHIS denominator is the sum
## of those three MOH mental-health categories (no dedicated "ECT" KHIS
## indicator exists).
population_denominator<-readr::read_csv("ECT_data_KHIS_aggregate.csv")|>
  dplyr::select(
    -periodname, -periodcode, -organisationunitid, -orgunitlevel1,
    -orgunitlevel2, -organisationunitcode
  )|>
  filter(between(periodid,2022,2025))|>
  rename(Year=periodid,
         county=organisationunitname)|>
  ungroup()|>
  mutate(
    county=gsub(" County","",county),
    county=case_when(county=="Muranga"~"Murang'a",TRUE~county),

    ## Depressive disorders (6a70-6a73)
    depressive = case_when(
      is.na(`Mental_Depressive disorders`) ~
        coalesce(`Mental_Depressive disorders_New`, 0) +
        coalesce(`Mental_Depressive disorders_New Visits`, 0) +
        coalesce(`Mental_Depressive disorders_Revisit...12`, 0) +
        coalesce(`Mental_Depressive disorders_Revisit...13`, 0),
      TRUE ~ `Mental_Depressive disorders`
    ),

    ## Schizophrenia-spectrum disorders (6a20, 6a21, 6a22, 6a41)
    schizophrenia = case_when(
      is.na(`Mental_Schizophrenia spectrum disorders_1`) ~
        coalesce(`Mental_Schizophrenia spectrum disorders_New`, 0) +
        coalesce(`Mental_Schizophrenia spectrum disorders_Revisit...29`, 0) +
        coalesce(`Mental_Schizophrenia spectrum disorders_Revisit...30`, 0) +
        coalesce(`Schizophrenia New Cases`, 0) +
        coalesce(`Schizophrenia Old Cases`, 0) +
        coalesce(`MOH 711 Rev 2020-Schizophrenia and Pyschotic Disorder`, 0) +
        coalesce(`MOH 744 Schizophrenia`, 0),
      TRUE ~ `Mental_Schizophrenia spectrum disorders_1`
    ),

    ## Bipolar disorders (6a60, 6a61, 6a80 rapid cycling)
    bipolar = case_when(
      is.na(`Mental_Bipolar disorders`) ~
        coalesce(`MOH 711 Rev 2020_Bipolar Disorders`, 0) +
        coalesce(`MOH 744 Bipolar Mood Disorder`, 0) +
        coalesce(`Mental_Bipolar disorders_New`, 0) +
        coalesce(`Mental_Bipolar disorders_New Visit`, 0) +
        coalesce(`Mental_Bipolar disorders_Revisit...38`, 0) +
        coalesce(`Mental_Bipolar disorders_Revisit...39`, 0),
      TRUE ~ `Mental_Bipolar disorders`
    ),

    khis_cases_agg = depressive + schizophrenia + bipolar
  )

## Subset the ECT population in the country

denominator<-population_denominator|>

                  group_by(Year,county)|>
                  reframe(ECT_pop=sum(khis_cases_agg,na.rm = T))|>
  mutate(
    county=gsub(" County", "", county)
  )
if (interactive()) {
  denominator|>
    group_by(Year,county)|>
    reframe(total=sum(ECT_pop))|>
    pivot_wider(names_from = Year,
                values_from = total)|>View()
}
khis_agg <- copy(denominator)

# 6d. Merge tracker with aggregate to derive multiplying factor
ECT_data <- county_summary %>%
  filter(Year>2022)|>
  left_join(khis_agg, by = c("county","Year")) %>%
  mutate(
    mult_fac = safe_div(ECT_pop, (mild + moderate + severe))
  )

# 6e. Distribute aggregate cases using tracker proportions

mtd0_est <- summary_ECT %>%
  # filter(group_icd_category!="Total deliveries")|>
  mutate(
    total=sum(n),
    proportion=safe_div(n,total),
    .by=c(Year,county)
  ) %>%
  ungroup() %>%
  left_join(ECT_data, by = c("county", "Year")) %>%
  mutate(estimated_cases = round(ECT_pop * proportion, 0)) %>%
  ungroup() %>%
  dplyr::select(
    Year, county, gender, `Age years categorical`, `M&MCCoD  Reporting Mode`,group_icd_category,Level4,
    KHIS_Tracker = n,
    KHIS_Aggregate = ECT_pop,
    # preconception_cases=` ECT`,
    KHIS_Aggregate_adjusted_cases = ECT_pop,
    multiplying_factor = mult_fac,
    estimated_cases
  ) %>%
  mutate(
    
    multiplying_factor = round(multiplying_factor, 2),
    cases_adjusted=round(KHIS_Tracker*multiplying_factor)
  )

if (interactive()) View(mtd0_est)
cat("   KHIS triangulation complete\n")

##### =======================================================================================

cat("\n[6] Computing case estimates using all methods...\n")

# Helper to aggregate cases
# Internal helper: aggregate cases by strata
aggregate_cases_pop <- function(df) {
  df %>%
    group_by(county, Year, gender, keph_level_name,
             group_icd_category,
             `Age years categorical`, `M&MCCoD  Reporting Mode`, Level4) %>%
    summarise(cases = sum(number), .groups = "drop") %>%
    mutate(
      `M&MCCoD  Reporting Mode` = case_when(
        `M&MCCoD  Reporting Mode` %in% c("Mortality", "Bid", "Unknown") ~ "Mortality",
        TRUE ~ `M&MCCoD  Reporting Mode`
      )
    )
}

## methods

# 7a. Method 1 — Facility-level weighting
mtd1 <- ECT_raw %>%
  aggregate_cases_pop() %>%
  left_join(
    weightings %>%
      dplyr::select(county, `Keph level`, weights_by_facility),
    by = c("county", "keph_level_name" = "Keph level")
  ) %>%
  mutate(
    cases_weighted = round(safe_div(cases, weights_by_facility), 0)
  ) %>%
  group_by(county, gender, `Age years categorical`, Year, `M&MCCoD  Reporting Mode`, group_icd_category,Level4) %>%
  summarise(
    cases_total = sum(cases, na.rm = TRUE),
    estimated_cases_total = sum(cases_weighted, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  left_join(khis_agg, by = c("Year","county"))

# 7b. Method 2 — Catchment population weighting
mtd2 <- ECT_raw %>%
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
  group_by(county, gender, `Age years categorical`, Year, `M&MCCoD  Reporting Mode`, group_icd_category,Level4) %>%
  summarise(
    cases_total = sum(cases, na.rm = TRUE),
    estimated_cases_total = sum(cases_weighted, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  left_join(khis_agg, by = c("Year","county"))

# 7c. Method 3 — Bed capacity weighting
mtd3 <- ECT_raw %>%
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
  group_by(county, gender, `Age years categorical`, Year, `M&MCCoD  Reporting Mode`,group_icd_category,Level4) %>%
  summarise(
    cases_total = sum(cases, na.rm = TRUE),
    estimated_cases_total = sum(cases_weighted, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  left_join(khis_agg, by = c("Year","county"))

# 7d. Method 1b — Level 4-6 reporting rate
mtd1b <- ECT_raw %>%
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
  group_by(county, gender, `Age years categorical`, Year, `M&MCCoD  Reporting Mode`,group_icd_category,Level4) %>%
  summarise(
    cases_total = sum(cases, na.rm = TRUE),
    estimated_cases_total = sum(cases_weighted, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  left_join(khis_agg, by = c("Year","county")) %>%
  rename(group_icd_category_level6_method = estimated_cases_total)

# 7e. Method 5 — MOH 718 reporting rate
mtd5 <- ECT_raw %>%
  aggregate_cases_pop() %>%
  left_join(
    moh_718_rate,
    by = c("Year" = "year", "county")
  ) %>%
  mutate(
    cases_weighted = round(safe_div(cases, rate1 / 100), 0)
  ) %>%
  group_by(county, gender, `Age years categorical`, Year, `M&MCCoD  Reporting Mode`,group_icd_category,Level4) %>%
  summarise(
    cases_total = sum(cases, na.rm = TRUE),
    estimated_cases_total = sum(cases_weighted, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  left_join(khis_agg, by = c("Year","county")) %>%
  rename(MOH_718_reporting_rate = estimated_cases_total)

# 7f. Combine all methods
combined_data <- mtd1 %>%
  left_join(
    mtd2 %>% dplyr::select(-cases_total, -ECT_pop,-ECT_pop) %>%
      rename(mtd2 = estimated_cases_total),
    by = c("county" ,
           "Year"   ,
           "gender"  ,
           "Age years categorical"  ,
           "M&MCCoD  Reporting Mode",
           "group_icd_category",
           "Level4"
    )
  ) %>%
  left_join(
    mtd3 %>% dplyr::select(-cases_total, -ECT_pop,-ECT_pop) %>% rename(mtd3 = estimated_cases_total),
    by = c("county" ,
           "Year"   ,
           "gender"  , 
           "Age years categorical"  ,
           "M&MCCoD  Reporting Mode",
           "group_icd_category",
           "Level4"
    )
  ) %>%
  left_join(
    mtd1b %>% dplyr::select(-cases_total, -ECT_pop,-ECT_pop),
    by = c("county" ,
           "Year"   ,
           "gender"  , 
           "Age years categorical"  ,
           "M&MCCoD  Reporting Mode",
           "group_icd_category",
           "Level4")
  ) %>%
  left_join(
    mtd5 %>% dplyr::select(-cases_total, -ECT_pop,-ECT_pop),
    by = c("county" , 
           "Year"   ,
           "gender"  ,
           "Age years categorical"  ,
           "M&MCCoD  Reporting Mode",
           "group_icd_category",
           "Level4")
  ) %>%
  left_join(mtd0_est, by = c("county" ,
                             "Year"   ,
                             "gender"  ,
                             "Age years categorical"  ,
                             "M&MCCoD  Reporting Mode",
                             "group_icd_category",
                             "Level4"
  )) |>
  left_join(pop_lookup_ect, by = c("county", "Year" = "year_le"))

# 7g. Annual totals by method
cat("\n[5] Annual case totals by method:\n")
combined_data %>%
  group_by(Year,group_icd_category,Level4
  ) %>%
  summarise(
    Unadjusted = sum(cases_total, na.rm = TRUE),
    Method1 = sum(estimated_cases_total, na.rm = TRUE),
    Method2 = sum(mtd2, na.rm = TRUE),
    Method3 = sum(mtd3, na.rm = TRUE),
    Method1b = sum(group_icd_category_level6_method, na.rm = TRUE),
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
  group_by(county, Year, gender, `Age years categorical`,group_icd_category,Level4) %>%
  summarise(
    # Real demographic population (adults 18+, both sexes) for this
    # county-year -- constant across strata, so first() is safe here.
    population_total = first(real_population, na.rm = TRUE),
    cases_unadjusted = sum(cases_total, na.rm = TRUE),
    method1_cases = sum(estimated_cases_total, na.rm = TRUE),
    method2_cases = sum(mtd2, na.rm = TRUE),
    method3_cases = sum(mtd3, na.rm = TRUE),
    method1b_cases = sum(group_icd_category_level6_method, na.rm = TRUE),
    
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
    prev_method0 = round(safe_div(method0_cases, population_total) * 1e5, 3),
    # YLD = Cases × Disability Weight (DW extracted from the warehouse, see Section 5)
    yld_unadjusted = cases_unadjusted * DISEASE_CONFIG$dw,
    yld_method1 = method1_cases * DISEASE_CONFIG$dw,
    yld_method2 = method2_cases * DISEASE_CONFIG$dw,
    yld_method3 = method3_cases * DISEASE_CONFIG$dw,
    yld_method1b = method1b_cases * DISEASE_CONFIG$dw,
    yld_method5 = method5_cases * DISEASE_CONFIG$dw,
    yld_method0=method0_cases*DISEASE_CONFIG$dw,
    ## YLD prevalence rate
    yld_unadjusted_rate=prev_unadjusted*DISEASE_CONFIG$dw,
    yld_method1_rate=prev_method1*DISEASE_CONFIG$dw,
    yld_method2_rate=prev_method2*DISEASE_CONFIG$dw,
    yld_method3_rate=prev_method3*DISEASE_CONFIG$dw,
    yld_method1b_rate=prev_method1b*DISEASE_CONFIG$dw,
    yld_method5_rate=prev_method5*DISEASE_CONFIG$dw,
    yld_method0_rate=prev_method0*DISEASE_CONFIG$dw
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
  group_by(county, Year, gender, `Age years categorical`,group_icd_category,Level4) %>%
  summarise(
    deaths_unadjusted = sum(cases_total, na.rm = TRUE),
    deaths_method1 = sum(estimated_cases_total, na.rm = TRUE),
    deaths_method2 = sum(mtd2, na.rm = TRUE),
    deaths_method3 = sum(mtd3, na.rm = TRUE),
    deaths_method1b = sum(group_icd_category_level6_method, na.rm = TRUE),
    deaths_method5 = sum(MOH_718_reporting_rate, na.rm = TRUE),
    
    # Real demographic population (adults 18+, both sexes) for this
    # county-year -- constant across strata, so first() is safe here.
    population = first(real_population, na.rm = TRUE),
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
# 10. COMPLETE ECTs DATAFRAME (DALYs)
# -----------------------------------------------------------------------------

cat("\n[8] Building complete ECTs dataframe with DALYs...\n")

ECTs_complete <- morbidity_data %>%
  full_join(
    mortality_data,
    by = c("county", "Year", "gender", "Age years categorical","group_icd_category","population_total"="population","Level4")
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

cat("   Complete dataset rows:", nrow(ECTs_complete), "\n")

# -----------------------------------------------------------------------------
# 11. NATIONAL SUMMARY
# -----------------------------------------------------------------------------

cat("\n[9] Generating national summary...\n")
pop_data<-ECTs_complete|>
  distinct(
    Year,county, population_total,.keep_all = T)|>
  dplyr::select(
    county,
    Year,
    population_total
  )|>
  group_by(Year)|>
  summarise(tt=sum(unique(population_total)))


national_summary <- ECTs_complete %>%
  filter(!is.na(gender), !is.na(`Age years categorical`) & group_icd_category!="Total_deliveries") %>%
  left_join(pop_data,by=c("Year"))|>
  
  group_by(Year, gender, `Age years categorical`, group_icd_category,Level4) %>%
  summarise(
    ## population
    population_total =sum(unique(tt)) ,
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
  mutate(
    population=round(population_total*(cases_unadjusted/sum(cases_unadjusted)),0),.by=Year
  )
if (interactive()) View(national_summary)
# -----------------------------------------------------------------------------
# 12. ANNUAL TOTALS
# -----------------------------------------------------------------------------

cat("\n[10] Computing annual totals...\n")

annual_totals <- national_summary %>%
  
  group_by(Year,group_icd_category,Level4) %>%
  summarise(
    # Population
    population = sum(unique(population)),
    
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

## filter for the ECTs  Respiratory distress of newborn totals for the year
cat("\n=== ECTs Annual Totals ===\n")


## Annula totals for the ECTs  
ECTs_annual_totals<-annual_totals|>
  filter(!is.na(group_icd_category))|>
  mutate(ECTs_total=cases_unadjusted+deaths_unadjusted)



ECTs_to_cases<-ECTs_annual_totals|>
  dplyr::select(Year,group_icd_category,ECTs_total,population, deaths_unadjusted,cases_unadjusted)|>
  mutate(
    proportions_cases=ECTs_total/population,
    prop_deaths_to_cases=deaths_unadjusted/ECTs_total,
    deaths_to_cases_overall=deaths_unadjusted/population
  )|>
  ungroup()|>
  dplyr::select(
    group_icd_category,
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
# total_population <- ECTs_complete %>%
#   filter(!is.na(group_icd_category)) %>%
#   group_by(Year) %>%
#   pull(population_total) %>%
#   sum(na.rm = TRUE)*0.5

## Total population across all years
total_population <- ECTs_complete %>%
  filter(!is.na(group_icd_category)) %>%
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
  
  compute_method_summary(ECTs_complete|>
                           filter(!is.na(group_icd_category) & group_icd_category!="Total deliveries"), "cases_unadjusted", "deaths_unadjusted",
                         "yld_unadjusted", "yll_unadjusted", "dalys_unadjusted",
                         "daly_rate_unadjusted", "Unadjusted"),
  
  compute_method_summary(ECTs_complete|>
                           filter(!is.na(group_icd_category) & group_icd_category!="Total deliveries"), "cases_unadjusted", "deaths_unadjusted",
                         "yld_unadjusted", "yll_unadjusted", "dalys_unadjusted",
                         "daly_rate_unadjusted", "Unadjusted"),
  compute_method_summary(ECTs_complete|>
                           filter(!is.na(group_icd_category) & group_icd_category!="Total deliveries"), "method1_cases", "deaths_method1",
                         "yld_method1", "yll_method1", "dalys_method1",
                         "daly_rate_method1", "Method 1 (Facility)"),
  compute_method_summary(ECTs_complete|>
                           filter(!is.na(group_icd_category) & group_icd_category!="Total deliveries"), "method2_cases", "deaths_method2",
                         "yld_method2", "yll_method2", "dalys_method2",
                         "daly_rate_method2", "Method 2 (Catchment)"),
  compute_method_summary(ECTs_complete|>
                           filter(!is.na(group_icd_category) & group_icd_category!="Total deliveries"), "method3_cases", "deaths_method3",
                         "yld_method3", "yll_method3", "dalys_method3",
                         "daly_rate_method3", "Method 3 (Bed Capacity)"),
  compute_method_summary(ECTs_complete|>
                           filter(!is.na(group_icd_category) & group_icd_category!="Total deliveries"), "method1b_cases", "deaths_method1b",
                         "yld_method1b", "yll_method1b", "dalys_method1b",
                         "daly_rate_method1b", "Method 1b (Level 4-6)"),
  compute_method_summary(ECTs_complete|>
                           filter(!is.na(group_icd_category) & group_icd_category!="Total deliveries"), "method5_cases", "deaths_method5",
                         "yld_method5", "yll_method5", "dalys_method5",
                         "daly_rate_method5", "Method 5 (MOH 718)"),
  compute_method_summary(ECTs_complete|>
                           filter(!is.na(group_icd_category) & group_icd_category!="Total deliveries"), "method0_cases", "deaths_method0",
                         "yld_method0", "yll_method0", "dalys_method0",
                         "daly_rate_method0", "Method 0 KHIS Aggregate")
)

# -----------------------------------------------------------------------------
# 14. AGE-STANDARDIZED RATES
# -----------------------------------------------------------------------------

cat("\n[12] Computing age-standardized rates...\n")

#' Compute ASR for all methods
compute_asr_all_methods <- function(data, case_col, death_col, pop_col) {
  
  # ASR for cases
  asr_cases <- data %>%
    group_by(`Age years categorical`,Level4,group_icd_category) %>%
    summarise(
      cases = sum(.data[[case_col]], na.rm = TRUE),
      pop = sum(.data[[pop_col]], na.rm = TRUE),
      .groups = "drop"
    ) %>%
    compute_asr("cases", "pop", "Age years categorical")
  
  # ASR for deaths
  asr_deaths <- data %>%
    group_by(`Age years categorical`,Level4,group_icd_category) %>%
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
  Unadjusted = compute_asr_all_methods(ECTs_complete|>
                                         filter(!is.na(group_icd_category) & group_icd_category!="Total deliveries"), "cases_unadjusted", "deaths_unadjusted", "population_total"),
  Method1 = compute_asr_all_methods(ECTs_complete|>
                                      filter(!is.na(group_icd_category) & group_icd_category!="Total deliveries"), "method1_cases", "deaths_method1", "population_total"),
  Method2 = compute_asr_all_methods(ECTs_complete|>
                                      filter(!is.na(group_icd_category) & group_icd_category!="Total deliveries"), "method2_cases", "deaths_method2", "population_total"),
  Method3 = compute_asr_all_methods(ECTs_complete|>
                                      filter(!is.na(group_icd_category) & group_icd_category!="Total deliveries"), "method3_cases", "deaths_method3", "population_total"),
  Method1b = compute_asr_all_methods(ECTs_complete|>
                                       filter(!is.na(group_icd_category) & group_icd_category!="Total deliveries"), "method1b_cases", "deaths_method1b", "population_total"),
  Method5 = compute_asr_all_methods(ECTs_complete|>
                                      filter(!is.na(group_icd_category) & group_icd_category!="Total deliveries"), "method5_cases", "deaths_method5", "population_total"),
  Method0 = compute_asr_all_methods(ECTs_complete|>
                                      filter(!is.na(group_icd_category) & group_icd_category!="Total deliveries"), "method0_cases", "deaths_method0", "population_total")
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
  "Electroconvulsive Therapy (ECT)", "INTERV-2026-03-25-0005"
)
ECTs_complete1<-ECTs_complete|>
  filter(!is.na(group_icd_category)&group_icd_category!="Total deliveries")|>
  dplyr::select( everything()) |>
  crossing( intervention) |>   # This creates the cross product
  arrange(`Intervention No`) |>
  dplyr::select(`Intervention No`, intervention_name, everything())|>
  mutate(
    prop=cases_unadjusted/sum(cases_unadjusted),
    .by = c(Year,county),
    population_complications=round(population_total * prop)
  )
national_summary1<-national_summary|>filter(group_icd_category!="Total deliveries")|>
  dplyr::select( everything()) |>
  crossing(intervention) |>   # This creates the cross product
  arrange() |>
  dplyr::select(`Intervention No`, intervention_name, everything())|>
  dplyr::select(-population_total)

annual_totals1<-annual_totals|>
  # filter(
  # group_icd_category!="Total deliveries"
  # )|>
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

## add the renaming function for the cleaning for all names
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
## rename all the data

# 15.1 Main results
write_sheet(wb, "ECT_comp_Complete", ECTs_complete2<-rename_burden(ECTs_complete1))
write_sheet(wb, "National_Summary", national_summary1<-rename_burden( national_summary1))
write_sheet(wb, "Annual_Totals", annual_totals1<-rename_burden(annual_totals1))
write_sheet(wb, "Summary_by_Method", summary_by_method1<-rename_burden(summary_by_method1))
write_sheet(wb, "ASR_Summary", asr_summary1<-rename_burden(asr_summary1))

# 15.2 County-level summaries
county_summary <- ECTs_complete1 %>%
  
  group_by(county,Year) %>%
  summarise(
    # Population
    # Use distinct population - take the first value since it's repeated
    population_total = first(population_total, na.rm = TRUE),
    Cases = sum(cases_unadjusted, na.rm = TRUE),
    Deaths = sum(deaths_unadjusted, na.rm = TRUE),
    DALYs = round(sum(dalys_unadjusted, na.rm = TRUE), 2),
    `DALY Rate` = round(safe_div(sum(dalys_unadjusted, na.rm = TRUE), 
                                 sum(population_total, na.rm = TRUE)) * 1e5, 2),
    .groups = "drop"
  ) %>%
  arrange(desc(DALYs))|>
  dplyr::select( everything()) |>
  crossing(intervention) |>   # This creates the cross product
  arrange(`Intervention No`) |>
  dplyr::select(`Intervention No`, intervention_name, everything())

## Rename the columns well 
write_sheet(wb, "County_Summary", county_summary<-rename_burden(county_summary))

# 15.3 Method comparison
method_comparison <- ECTs_complete %>%
  filter(!is.na(group_icd_category))|>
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


## rename the column names and save
write_sheet(wb, "Method_Comparison", method_comparison<-rename_burden(method_comparison))

# 15.4 KHIS triangulation results
mtd0_est<-mtd0_est|>
  dplyr::select( everything()) |>
  crossing(intervention) |>   # This creates the cross product
  arrange(`Intervention No`) |>
  dplyr::select(`Intervention No`, intervention_name, everything())
write_sheet(wb, "KHIS_Triangulation", mtd0_est0<-rename_burden(mtd0_est))

## Subset for the ECTs 
mtd0_est1<-mtd0_est|>
  filter(!is.na(group_icd_category))
write_sheet(wb, "KHIS_Triangulation_data", mtd0_est<-rename_burden(mtd0_est))
# 15.5 Metadata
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
    paste0(round(DISEASE_CONFIG$dw, 4), " (", round(DISEASE_CONFIG$dw_lower, 4), "-", round(DISEASE_CONFIG$dw_upper, 4), ")"),
    DISEASE_CONFIG$dw_source,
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

# 15.6 Save workbook === mandatory to save


saveWorkbook(wb, file = OUTPUT_FILE, overwrite = TRUE)

cat("\n✅ Excel file saved:\n  ", normalizePath(OUTPUT_FILE))

# -----------------------------------------------------------------------------
# 16. CONSOLE OUTPUT SUMMARY
# -----------------------------------------------------------------------------

cat("\n", rep("=", 100), "\n", sep = "")
cat("ECTs - BURDEN OF DISEASE - FINAL SUMMARY\n")
cat(rep("=", 100), "\n\n", sep = "")

# Key findings
cat("📊 KEY FINDINGS:\n")
cat("  Disease:", DISEASE_CONFIG$label, "\n")
cat("  ICD-11:", DISEASE_CONFIG$icd11, "\n")
cat("  Disability Weight:", round(DISEASE_CONFIG$dw, 4), "\n")
cat("  Total Records:", nrow(summary_ECT), "\n")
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
    KHIS_Total = sum(unique(KHIS_Aggregate), na.rm = TRUE),
    Tracker_Total = sum(KHIS_Tracker, na.rm = TRUE),
    Ratio = round(KHIS_Total / Tracker_Total, 2),
    .groups = "drop"
  ) %>%
  print()

cat("\n📁 OUTPUT FILES:\n")
cat("  ", normalizePath(OUTPUT_FILE), "\n\n")
cat("  Excel Sheets:\n")
cat("    ✓ ECTs_Complete - Full dataset\n")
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
  View(ECTs_complete)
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
#                      paste0("ECTs_Workspace_", OUTPUT_CONFIG$date_stamp, ".RData")))

# -----------------------------------------------------------------------------
# 16. SAVE R ENVIRONMENT (Optional)
# -----------------------------------------------------------------------------

# Uncomment to save workspace
# save.image(file.path(OUTPUT_CONFIG$dir, 
#                      paste0("ECTs_Workspace_", OUTPUT_CONFIG$date_stamp, ".RData")))

# =============================================================================
# END OF ANALYSIS
# ===================================================mtd0_est1==========================

