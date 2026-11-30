# =============================================================================
# BURDEN OF DISEASE ANALYSIS
# Intervention: INTERV-2026-03-25-0012
# Name        : Outpatient Long-Acting Injectable (LAI) - 1st Generation
#               Monthly Antipsychotic
# ICD-11      : 6A20; 6A21; 6A22; 6A23; 6A24; 6A25
# DW          : 0.588 (GBD 2019 – Schizophrenia residual state)
# Period      : 2022–2025
# =============================================================================

# =============================================================================
# SECTION 0: ENVIRONMENT SETUP
# =============================================================================

gc()

required_pkgs <- c(
  "tidyverse", "openxlsx", "lubridate", "janitor", "scales",
  "knitr", "kableExtra", "ggplot2", "patchwork", "stringr",
  "here", "data.table"
)
for (pkg in required_pkgs) {
  if (!requireNamespace(pkg, quietly = TRUE)) {
    install.packages(pkg, dependencies = TRUE)
  }
  suppressPackageStartupMessages(library(pkg, character.only = TRUE))
}

options(
  scipen          = 999,
  digits          = 4,
  stringsAsFactors = FALSE,
  width           = 120
)

cat("=== Environment setup complete ===\n")

# =============================================================================
# SECTION 1: SOURCE MASTER CLEANING PIPELINE
# =============================================================================
cat("\n=== Sourcing master_cleaning.R ===\n")
source("master_cleaning.R")
cat("=== master_cleaning.R sourced successfully ===\n")

# =============================================================================
# SECTION 2: DISEASE-SPECIFIC CONSTANTS
# =============================================================================
DISEASE_CONFIG <- list(
  code_pattern  = "6a20|6a21|6a22|6a23|6a24|6a25",
  label         = paste0(
    "INTERV-2026-03-25-0012\t",
    "Outpatient Long-Acting Injectable (LAI) - 1st Generation Monthly Antipsychotic"
  ),
  icd11         = "6A20; 6A21; 6A22; 6A23; 6A24; 6A25",
  dw            = 0.588,
  dw_lower      = 0.411,
  dw_upper      = 0.754,
  rr            = 1.0,
  year_start    = 2022,
  year_end      = 2025,
  dw_source     = "GBD 2019 - Schizophrenia residual state",
  rr_source     = "GBD 2019",
  methods       = c(
    "Unadjusted", "M1_Facility", "M2_Catchment",
    "M3_BedCapacity", "M1b_Level4-6", "M5_MOH718", "KHIS Aggregate"
  ),
  icd_categories = c(
    "6a20" = "6A20 - Schizophrenia",
    "6a21" = "6A21 - Schizoaffective disorder",
    "6a22" = "6A22 - Schizotypal disorder",
    "6a23" = "6A23 - Acute and transient psychotic disorder",
    "6a24" = "6A24 - Delusional disorder",
    "6a25" = "6A25 - Other specified primary psychotic disorders"
  )
)

OUTPUT_CONFIG <- list(
  dir        = "Outputs",
  prefix     = "INTERV-2026-03-25-0012_LAI_1st_Gen_Antipsychotic",
  date_stamp = format(Sys.Date(), "%Y%m%d")
)

# Create outputs directory
if (!dir.exists(OUTPUT_CONFIG$dir)) {
  dir.create(OUTPUT_CONFIG$dir, recursive = TRUE)
  cat("Created directory:", OUTPUT_CONFIG$dir, "\n")
}

cat("=== Disease constants configured ===\n")
cat("  DW          :", DISEASE_CONFIG$dw, "\n")
cat("  ICD-11      :", DISEASE_CONFIG$icd11, "\n")
cat("  Period      :", DISEASE_CONFIG$year_start, "-", DISEASE_CONFIG$year_end, "\n")

# =============================================================================
# SECTION 3: HELPER FUNCTIONS
# =============================================================================

## --- safe division -----------------------------------------------------------
safe_div <- function(num, den) {
  ifelse(is.na(den) | den == 0, NA_real_, num / den)
}

## --- Poisson 95% CI ----------------------------------------------------------
poisson_ci <- function(n, alpha = 0.05) {
  n   <- as.numeric(n)
  lo  <- ifelse(n == 0, 0, qchisq(alpha / 2,     2 * n)       / 2)
  hi  <-                   qchisq(1 - alpha / 2,  2 * (n + 1)) / 2
  list(lo = lo, hi = hi)
}

## --- Levin's PAF -------------------------------------------------------------
levin_paf <- function(cases, pop, rr) {
  p   <- safe_div(cases, pop)
  paf <- safe_div(p * (rr - 1), 1 + p * (rr - 1))
  paf
}

## --- Age-standardised rate ---------------------------------------------------
compute_asr <- function(data, event_col, pop_col, age_col) {
  # Placeholder – full implementation requires WHO standard population weights
  data %>%
    group_by(.data[[age_col]]) %>%
    summarise(
      events = sum(.data[[event_col]], na.rm = TRUE),
      pop    = sum(.data[[pop_col]],   na.rm = TRUE),
      .groups = "drop"
    ) %>%
    mutate(rate = safe_div(events, pop) * 1e5) %>%
    summarise(asr = mean(rate, na.rm = TRUE)) %>%
    pull(asr)
}

## --- Formatting helpers ------------------------------------------------------
fmt_n  <- function(x) formatC(round(x, 0),  format = "f", digits = 0, big.mark = ",")
fmt_r  <- function(x) formatC(round(x, 2),  format = "f", digits = 2)
fmt_p  <- function(x) formatC(round(x, 4),  format = "f", digits = 4)
fmt_ci <- function(lo, hi) paste0("(", fmt_r(lo), " – ", fmt_r(hi), ")")
fmt_ci_p <- function(lo, hi) paste0("(", fmt_p(lo), " – ", fmt_p(hi), ")")
fmt_ci_n <- function(lo, hi) paste0("(", fmt_n(lo), " – ", fmt_n(hi), ")")

## --- Extract summary row from summary() output ------------------------------
extract_summary_row <- function(s) {
  data.frame(
    Min    = s["Min."],
    Q1     = s["1st Qu."],
    Median = s["Median"],
    Mean   = s["Mean"],
    Q3     = s["3rd Qu."],
    Max    = s["Max."],
    stringsAsFactors = FALSE
  )
}

## --- Aggregate cases ---------------------------------------------------------
aggregate_cases <- function(df) {
  df %>%
    group_by(
      county,
      Year,
      gender,
      keph_level_name,
      `M&MCCoD  Reporting Mode`,
      Level6a,
      icd_category
    ) %>%
    summarise(cases = sum(number, na.rm = TRUE), .groups = "drop") %>%
    mutate(
      `M&MCCoD  Reporting Mode` = case_when(
        `M&MCCoD  Reporting Mode` %in% c("Mortality", "Bid", "Unknown") ~ "Mortality",
        TRUE ~ `M&MCCoD  Reporting Mode`
      )
    )
}

## --- Rename burden columns (tracker → readable) -----------------------------
rename_burden <- function(df) {
  df %>%
    rename_with(~ case_when(
      .x == "unadjusted"    ~ "observed",
      .x == "method1b"      ~ "facility_weighting_level4_6_method",
      .x == "method1"       ~ "facility_weighting_level2_6_method",
      .x == "method2"       ~ "probable_catchment_population_method",
      .x == "method3"       ~ "bed_capacity_weighting_method",
      .x == "method5"       ~ "MOH718_reporting_rate_method",
      .x == "method0"       ~ "KHIS_aggregate",
      TRUE                  ~ .x
    ))
}

cat("=== Helper functions defined ===\n")

# =============================================================================
# SECTION 4: POPULATION LOOKUP
# =============================================================================
cat("\n=== Preparing population data ===\n")

population <- copy(population)   # data.table copy if population is a DT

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

# NOTE: No age_group filter here – intervention is for all ages.

STRATA_KEYS <- c("county", "Year", "gender", "M&MCCoD  Reporting Mode", "icd_category")
POP_KEYS    <- c("county", "Year" = "year_le", "gender" = "sex")

cat("  Population rows (all ages):", nrow(population1), "\n")

# =============================================================================
# SECTION 5: DATA PREPARATION
# =============================================================================
cat("\n=== Preparing LAI-specific data ===\n")

# --- Build df_dfs from dfs_df (produced by master_cleaning.R) ----------------
df_dfs <- dfs_df %>%
  mutate(
    number                    = 1L,
    `Organisation unit code`  = as.character(`Organisation unit code`),
    `M&MCCoD  Reporting Mode` = case_when(
      `M&MCCoD  Reporting Mode` %in% c("Mortality", "Bid", "Unknown") ~ "Mortality",
      TRUE ~ `M&MCCoD  Reporting Mode`
    )
  ) %>%
  # Join facility reference
  left_join(
    facilities_df %>%
      mutate(code = as.character(code)) %>%
      rename(keph_level_name = keph_level_name),
    by = c("Organisation unit code" = "code")
  ) %>%
  # Fix known facility code
  mutate(
    keph_level_name = case_when(
      `Organisation unit code` == "13939" ~ "Level 6",
      TRUE ~ keph_level_name
    )
  ) %>%
  # Fix age-group labels
  mutate(
    age_group = case_when(
      age_group == "4-Jan"   ~ "1-4",
      age_group == "9-May"   ~ "5-9",
      age_group == "14-Oct"  ~ "10-14",
      TRUE ~ age_group
    )
  ) %>%
  # Harmonise county names
  mutate(
    county = case_when(
      county.y == "Elgeyo-\n Marakwet" ~ "Elgeyo Marakwet",
      !is.na(county.y)                 ~ county.y,
      TRUE                             ~ county.x
    )
  ) %>%
  rename(
    keph_level_name = keph_level_name,
    county          = county
  )

# --- Subset to ICD-11 codes for psychotic disorders --------------------------
lai_data_raw <- df_dfs %>%
  filter(grepl(DISEASE_CONFIG$code_pattern, Final_Code, ignore.case = TRUE))

# --- Filter by year range ----------------------------------------------------
lai_data_raw <- lai_data_raw %>%
  filter(Year >= DISEASE_CONFIG$year_start, Year <= DISEASE_CONFIG$year_end)

# --- Assign ICD category label -----------------------------------------------
lai_data_raw <- lai_data_raw %>%
  mutate(
    icd_category = case_when(
      grepl("6a20", Final_Code, ignore.case = TRUE) ~ "6A20 - Schizophrenia",
      grepl("6a21", Final_Code, ignore.case = TRUE) ~ "6A21 - Schizoaffective disorder",
      grepl("6a22", Final_Code, ignore.case = TRUE) ~ "6A22 - Schizotypal disorder",
      grepl("6a23", Final_Code, ignore.case = TRUE) ~ "6A23 - Acute and transient psychotic disorder",
      grepl("6a24", Final_Code, ignore.case = TRUE) ~ "6A24 - Delusional disorder",
      grepl("6a25", Final_Code, ignore.case = TRUE) ~ "6A25 - Other specified primary psychotic disorders",
      TRUE                                           ~ "Other psychotic conditions"
    )
  )

# --- Tidy column names from join suffixes ------------------------------------
if ("keph_level_name.y" %in% names(lai_data_raw)) {
  lai_data_raw <- lai_data_raw %>%
    mutate(keph_level_name = keph_level_name.y) %>%
    select(-keph_level_name.x, -keph_level_name.y)
}
if ("county.y" %in% names(lai_data_raw)) {
  lai_data_raw <- lai_data_raw %>%
    mutate(county = county.y) %>%
    select(-county.x, -county.y)
}

# --- Create Level6a composite ------------------------------------------------
lai_data_raw <- lai_data_raw %>%
  mutate(
    Level6a = case_when(
      !is.na(Level6) ~ Level6,
      !is.na(Level5) ~ Level5,
      !is.na(Level4) ~ Level4,
      TRUE           ~ NA_character_
    )
  )

# --- Print diagnostics -------------------------------------------------------
cat("\n  Total records (post-filter):", nrow(lai_data_raw), "\n")
cat("\n  ICD code distribution:\n")
print(table(lai_data_raw$icd_category, useNA = "always"))
cat("\n  Age group distribution:\n")
print(table(lai_data_raw$age_group, useNA = "always"))
cat("\n  Gender distribution:\n")
print(table(lai_data_raw$gender, useNA = "always"))
cat("\n  Reporting mode distribution:\n")
print(table(lai_data_raw$`M&MCCoD  Reporting Mode`, useNA = "always"))
cat("\n  Year distribution:\n")
print(table(lai_data_raw$Year, useNA = "always"))

# =============================================================================
# SECTION 6: KHIS AGGREGATE DATA TRIANGULATION (OPTIONAL)
# =============================================================================
cat("\n=== KHIS Aggregate Triangulation (optional) ===\n")

mtd0_est <- tryCatch({
  khis_file <- "khis_aggregate_mental_health.csv"
  if (!file.exists(khis_file)) stop("KHIS aggregate file not found")
  
  khis_agg <- data.table::fread(khis_file) %>%
    as_tibble() %>%
    clean_names() %>%
    filter(
      year >= DISEASE_CONFIG$year_start,
      year <= DISEASE_CONFIG$year_end
    )
  
  required_cols <- c("year", "county", "cases")
  missing_cols  <- setdiff(required_cols, names(khis_agg))
  if (length(missing_cols) > 0) {
    stop("KHIS aggregate file missing columns: ", paste(missing_cols, collapse = ", "))
  }
  
  # Derive adjusted cases if rate column present
  if ("rate" %in% names(khis_agg)) {
    khis_agg <- khis_agg %>%
      mutate(khis_adj_case = round(safe_div(cases, rate / 100)))
  } else {
    khis_agg <- khis_agg %>% mutate(khis_adj_case = cases)
  }
  
  # County-level tracker totals (proportions for distributing aggregate)
  county_summary <- lai_data_raw %>%
    group_by(county, Year) %>%
    summarise(tracker_cases = sum(number, na.rm = TRUE), .groups = "drop")
  
  # County totals from KHIS agg
  khis_county <- khis_agg %>%
    rename(Year = year) %>%
    select(county, Year, khis_adj_case)
  
  # Merge and compute multiplication factor
  merged_khis <- county_summary %>%
    left_join(khis_county, by = c("county", "Year")) %>%
    mutate(
      mult_fac = safe_div(khis_adj_case, tracker_cases)
    )
  
  # Distribute aggregate estimates using tracker proportions
  mtd0_out <- lai_data_raw %>%
    aggregate_cases() %>%
    left_join(merged_khis %>% select(county, Year, mult_fac),
              by = c("county", "Year")) %>%
    mutate(method0 = round(cases * replace_na(mult_fac, 1))) %>%
    group_by(county, Year, gender, `M&MCCoD  Reporting Mode`, icd_category) %>%
    summarise(method0 = sum(method0, na.rm = TRUE), .groups = "drop")
  
  cat("  KHIS aggregate triangulation: SUCCESS\n")
  cat("  KHIS aggregate rows:", nrow(mtd0_out), "\n")
  mtd0_out
  
}, error = function(e) {
  cat("  KHIS aggregate triangulation SKIPPED:", conditionMessage(e), "\n")
  NULL
})

# =============================================================================
# SECTION 7: CASE ESTIMATION METHODS
# =============================================================================
cat("\n=== Computing case estimation methods ===\n")

## --- Aggregate cases across all strata --------------------------------------
agg_cases <- aggregate_cases(lai_data_raw)

## -- Population denominator (all ages, summed across age_group) --------------
pop_denom <- population1 %>%
  group_by(county, year_le, sex) %>%
  summarise(population = sum(pop, na.rm = TRUE), .groups = "drop")

## --- Unadjusted (observed counts) ------------------------------------------
mtd_unadj <- agg_cases %>%
  group_by(county, Year, gender, `M&MCCoD  Reporting Mode`, icd_category) %>%
  summarise(unadjusted = sum(cases, na.rm = TRUE), .groups = "drop") %>%
  left_join(
    pop_denom,
    by = c("county", "Year" = "year_le", "gender" = "sex")
  )

## --- Method 1: Facility weighting (Level 2–6) -------------------------------
mtd1 <- agg_cases %>%
  left_join(
    weightings %>% select(county, Keph_level = `Keph level`, weights_by_facility),
    by = c("county", "keph_level_name" = "Keph_level")
  ) %>%
  mutate(cases_weighted = round(safe_div(cases, weights_by_facility))) %>%
  group_by(county, Year, gender, `M&MCCoD  Reporting Mode`, icd_category) %>%
  summarise(
    cases_raw = sum(cases,          na.rm = TRUE),
    method1   = sum(cases_weighted, na.rm = TRUE),
    .groups   = "drop"
  ) %>%
  left_join(
    pop_denom,
    by = c("county", "Year" = "year_le", "gender" = "sex")
  )

## --- Method 2: Catchment population weighting --------------------------------
mtd2 <- agg_cases %>%
  left_join(
    weightings %>%
      filter(!is.na(weight_by_catchment_pop)) %>%
      select(county, Keph_level = `Keph level`, weight_by_catchment_pop),
    by = c("county", "keph_level_name" = "Keph_level")
  ) %>%
  mutate(cases_weighted = round(safe_div(cases, weight_by_catchment_pop))) %>%
  group_by(county, Year, gender, `M&MCCoD  Reporting Mode`, icd_category) %>%
  summarise(method2 = sum(cases_weighted, na.rm = TRUE), .groups = "drop")

## --- Method 3: Bed-capacity weighting ----------------------------------------
mtd3 <- agg_cases %>%
  left_join(
    weightings %>% select(county, weght_by_bedcapacity),
    by = "county"
  ) %>%
  mutate(cases_weighted = round(safe_div(cases, weght_by_bedcapacity))) %>%
  group_by(county, Year, gender, `M&MCCoD  Reporting Mode`, icd_category) %>%
  summarise(method3 = sum(cases_weighted, na.rm = TRUE), .groups = "drop")

## --- Method 1b: Level 4–6 facility weighting ---------------------------------
mtd1b <- agg_cases %>%
  left_join(
    weightings %>% select(county, Keph_level = `Keph level`, `weights_by_level_4_6`),
    by = c("county", "keph_level_name" = "Keph_level")
  ) %>%
  mutate(cases_weighted = round(safe_div(cases, `weights_by_level_4_6`))) %>%
  group_by(county, Year, gender, `M&MCCoD  Reporting Mode`, icd_category) %>%
  summarise(method1b = sum(cases_weighted, na.rm = TRUE), .groups = "drop")

## --- Method 5: MOH 718 reporting rate ----------------------------------------
mtd5 <- agg_cases %>%
  left_join(
    moh_718_rate %>% rename(Year = year),
    by = c("county", "Year")
  ) %>%
  mutate(cases_weighted = round(safe_div(cases, rate1 / 100))) %>%
  group_by(county, Year, gender, `M&MCCoD  Reporting Mode`, icd_category) %>%
  summarise(method5 = sum(cases_weighted, na.rm = TRUE), .groups = "drop")

## --- Combine all methods -----------------------------------------------------
combined_data <- mtd_unadj %>%
  left_join(
    mtd1 %>% select(county, Year, gender, `M&MCCoD  Reporting Mode`, icd_category, method1),
    by = STRATA_KEYS
  ) %>%
  left_join(mtd2, by = STRATA_KEYS) %>%
  left_join(mtd3, by = STRATA_KEYS) %>%
  left_join(mtd1b, by = STRATA_KEYS) %>%
  left_join(mtd5,  by = STRATA_KEYS)

if (!is.null(mtd0_est)) {
  combined_data <- combined_data %>%
    left_join(mtd0_est, by = STRATA_KEYS)
} else {
  combined_data <- combined_data %>% mutate(method0 = NA_real_)
}

## --- Annual case totals by method -------------------------------------------
cat("\n  Annual case totals by method:\n")
annual_check <- combined_data %>%
  group_by(Year) %>%
  summarise(
    Unadjusted = sum(unadjusted, na.rm = TRUE),
    M1_Facility = sum(method1,   na.rm = TRUE),
    M2_Catchment = sum(method2,  na.rm = TRUE),
    M3_BedCap   = sum(method3,   na.rm = TRUE),
    M1b_L46     = sum(method1b,  na.rm = TRUE),
    M5_MOH718   = sum(method5,   na.rm = TRUE),
    M0_KHIS     = sum(method0,   na.rm = TRUE),
    .groups = "drop"
  )
print(annual_check)

# =============================================================================
# SECTION 8: ICD CATEGORY-SPECIFIC SUMMARY
# =============================================================================
cat("\n=== ICD Category-Specific Summary ===\n")

icd_summary <- combined_data %>%
  group_by(icd_category, Year) %>%
  summarise(
    Unadjusted   = sum(unadjusted, na.rm = TRUE),
    M1_Facility  = sum(method1,    na.rm = TRUE),
    M2_Catchment = sum(method2,    na.rm = TRUE),
    M3_BedCap    = sum(method3,    na.rm = TRUE),
    M1b_L46      = sum(method1b,   na.rm = TRUE),
    M5_MOH718    = sum(method5,    na.rm = TRUE),
    M0_KHIS      = sum(method0,    na.rm = TRUE),
    .groups      = "drop"
  )
print(icd_summary)

# =============================================================================
# SECTION 9: MORBIDITY ANALYSIS (YLD) WITH RATES
# =============================================================================
cat("\n=== Computing YLD (morbidity) ===\n")

DW <- DISEASE_CONFIG$dw   # 0.588

morbidity_data <- combined_data %>%
  filter(`M&MCCoD  Reporting Mode` != "Mortality") %>%
  group_by(county, Year, gender, icd_category) %>%
  summarise(
    population   = max(population,  na.rm = TRUE),
    unadjusted   = sum(unadjusted,  na.rm = TRUE),
    method1      = sum(method1,     na.rm = TRUE),
    method2      = sum(method2,     na.rm = TRUE),
    method3      = sum(method3,     na.rm = TRUE),
    method1b     = sum(method1b,    na.rm = TRUE),
    method5      = sum(method5,     na.rm = TRUE),
    method0      = sum(method0,     na.rm = TRUE),
    .groups      = "drop"
  ) %>%
  mutate(
    # Prevalence per 100 000
    prev_unadj   = safe_div(unadjusted, population) * 1e5,
    prev_method1  = safe_div(method1,  population) * 1e5,
    prev_method2  = safe_div(method2,  population) * 1e5,
    prev_method3  = safe_div(method3,  population) * 1e5,
    prev_method1b = safe_div(method1b, population) * 1e5,
    prev_method5  = safe_div(method5,  population) * 1e5,
    prev_method0  = safe_div(method0,  population) * 1e5,
    
    # YLD (crude) = cases × DW
    yld_unadj    = unadjusted * DW,
    yld_method1  = method1    * DW,
    yld_method2  = method2    * DW,
    yld_method3  = method3    * DW,
    yld_method1b = method1b   * DW,
    yld_method5  = method5    * DW,
    yld_method0  = method0    * DW,
    
    # YLD rate = prevalence per 100 000 × DW
    yld_rate_unadj   = prev_unadj   * DW,
    yld_rate_method1  = prev_method1  * DW,
    yld_rate_method2  = prev_method2  * DW,
    yld_rate_method3  = prev_method3  * DW,
    yld_rate_method1b = prev_method1b * DW,
    yld_rate_method5  = prev_method5  * DW,
    yld_rate_method0  = prev_method0  * DW
  )

cat("  Morbidity rows:", nrow(morbidity_data), "\n")
cat("  Total YLD (unadjusted):", fmt_n(sum(morbidity_data$yld_unadj, na.rm = TRUE)), "\n")

# =============================================================================
# SECTION 10: MORTALITY ANALYSIS (YLL) WITH RATES
# =============================================================================
cat("\n=== Computing YLL (mortality) ===\n")

mortality_data <- combined_data %>%
  filter(`M&MCCoD  Reporting Mode` == "Mortality") %>%
  group_by(county, Year, gender, icd_category) %>%
  summarise(
    population    = max(population,  na.rm = TRUE),
    deaths_unadj  = sum(unadjusted,  na.rm = TRUE),
    deaths_m1     = sum(method1,     na.rm = TRUE),
    deaths_m2     = sum(method2,     na.rm = TRUE),
    deaths_m3     = sum(method3,     na.rm = TRUE),
    deaths_m1b    = sum(method1b,    na.rm = TRUE),
    deaths_m5     = sum(method5,     na.rm = TRUE),
    deaths_m0     = sum(method0,     na.rm = TRUE),
    .groups       = "drop"
  ) %>%
  # Join life expectancy
  left_join(
    population1 %>%
      mutate(
        age_group = case_when(
          age_group == "4-Jan"  ~ "1-4",
          age_group == "9-May"  ~ "5-9",
          age_group == "14-Oct" ~ "10-14",
          TRUE ~ age_group
        )
      ) %>%
      distinct(county, year_le, sex, age_group) %>%
      left_join(
        life_expectancy_df,           # assumed available from master_cleaning.R
        by = "age_group"
      ) %>%
      group_by(county, year_le, sex) %>%
      summarise(life_expectancy = mean(life_expectancy, na.rm = TRUE), .groups = "drop"),
    by = c("county", "Year" = "year_le", "gender" = "sex")
  ) %>%
  mutate(
    life_expectancy = replace_na(life_expectancy, 0),
    
    # YLL crude = deaths × life_expectancy
    yll_unadj   = deaths_unadj * life_expectancy,
    yll_method1 = deaths_m1    * life_expectancy,
    yll_method2 = deaths_m2    * life_expectancy,
    yll_method3 = deaths_m3    * life_expectancy,
    yll_method1b = deaths_m1b  * life_expectancy,
    yll_method5  = deaths_m5   * life_expectancy,
    yll_method0  = deaths_m0   * life_expectancy,
    
    # YLL rate = (deaths / population) × 100 000 × life_expectancy
    yll_rate_unadj   = safe_div(deaths_unadj, population) * 1e5 * life_expectancy,
    yll_rate_method1  = safe_div(deaths_m1,   population) * 1e5 * life_expectancy,
    yll_rate_method2  = safe_div(deaths_m2,   population) * 1e5 * life_expectancy,
    yll_rate_method3  = safe_div(deaths_m3,   population) * 1e5 * life_expectancy,
    yll_rate_method1b = safe_div(deaths_m1b,  population) * 1e5 * life_expectancy,
    yll_rate_method5  = safe_div(deaths_m5,   population) * 1e5 * life_expectancy,
    yll_rate_method0  = safe_div(deaths_m0,   population) * 1e5 * life_expectancy
  )

cat("  Mortality rows:", nrow(mortality_data), "\n")
cat("  Total YLL (unadjusted):", fmt_n(sum(mortality_data$yll_unadj, na.rm = TRUE)), "\n")

# =============================================================================
# SECTION 11: COMPLETE DATAFRAME (DALYs)
# =============================================================================
cat("\n=== Computing DALYs ===\n")

lai_complete <- full_join(
  morbidity_data,
  mortality_data,
  by = c("county", "Year", "gender", "icd_category"),
  suffix = c("_morb", "_mort")
) %>%
  # Resolve duplicate population columns
  mutate(
    population = coalesce(population_morb, population_mort)
  ) %>%
  select(-population_morb, -population_mort) %>%
  # Replace NA with 0 for numeric burden columns
  mutate(across(
    c(
      starts_with("unadj"), starts_with("method"), starts_with("deaths_"),
      starts_with("yld_"), starts_with("yll_"),
      starts_with("prev_"), starts_with("life_")
    ),
    ~ replace_na(.x, 0)
  )) %>%
  mutate(
    # Crude DALYs = YLL + YLD
    daly_unadj    = yll_unadj    + yld_unadj,
    daly_method1  = yll_method1  + yld_method1,
    daly_method2  = yll_method2  + yld_method2,
    daly_method3  = yll_method3  + yld_method3,
    daly_method1b = yll_method1b + yld_method1b,
    daly_method5  = yll_method5  + yld_method5,
    daly_method0  = yll_method0  + yld_method0,
    
    # Rate-based DALYs (per 100 000)
    daly_rate_unadj   = yll_rate_unadj   + yld_rate_unadj,
    daly_rate_method1  = yll_rate_method1  + yld_rate_method1,
    daly_rate_method2  = yll_rate_method2  + yld_rate_method2,
    daly_rate_method3  = yll_rate_method3  + yld_rate_method3,
    daly_rate_method1b = yll_rate_method1b + yld_rate_method1b,
    daly_rate_method5  = yll_rate_method5  + yld_rate_method5,
    daly_rate_method0  = yll_rate_method0  + yld_rate_method0
  ) %>%
  filter(!is.na(county))

cat("  Complete dataset rows:", nrow(lai_complete), "\n")
cat("  Total crude DALYs (unadjusted):",
    fmt_n(sum(lai_complete$daly_unadj, na.rm = TRUE)), "\n")

# =============================================================================
# SECTION 12: NATIONAL SUMMARY
# =============================================================================
cat("\n=== Computing national summary ===\n")

national_summary <- lai_complete %>%
  group_by(Year, gender, icd_category) %>%
  summarise(
    population    = sum(population,    na.rm = TRUE),
    # Morbidity cases
    cases_unadj   = sum(unadjusted,    na.rm = TRUE),
    cases_m1      = sum(method1,       na.rm = TRUE),
    cases_m2      = sum(method2,       na.rm = TRUE),
    cases_m3      = sum(method3,       na.rm = TRUE),
    cases_m1b     = sum(method1b,      na.rm = TRUE),
    cases_m5      = sum(method5,       na.rm = TRUE),
    cases_m0      = sum(method0,       na.rm = TRUE),
    # YLD
    yld_unadj     = sum(yld_unadj,     na.rm = TRUE),
    yld_method1   = sum(yld_method1,   na.rm = TRUE),
    yld_method2   = sum(yld_method2,   na.rm = TRUE),
    yld_method3   = sum(yld_method3,   na.rm = TRUE),
    yld_method1b  = sum(yld_method1b,  na.rm = TRUE),
    yld_method5   = sum(yld_method5,   na.rm = TRUE),
    yld_method0   = sum(yld_method0,   na.rm = TRUE),
    # YLL
    yll_unadj     = sum(yll_unadj,     na.rm = TRUE),
    yll_method1   = sum(yll_method1,   na.rm = TRUE),
    yll_method2   = sum(yll_method2,   na.rm = TRUE),
    yll_method3   = sum(yll_method3,   na.rm = TRUE),
    yll_method1b  = sum(yll_method1b,  na.rm = TRUE),
    yll_method5   = sum(yll_method5,   na.rm = TRUE),
    yll_method0   = sum(yll_method0,   na.rm = TRUE),
    # DALYs
    daly_unadj    = sum(daly_unadj,    na.rm = TRUE),
    daly_method1  = sum(daly_method1,  na.rm = TRUE),
    daly_method2  = sum(daly_method2,  na.rm = TRUE),
    daly_method3  = sum(daly_method3,  na.rm = TRUE),
    daly_method1b = sum(daly_method1b, na.rm = TRUE),
    daly_method5  = sum(daly_method5,  na.rm = TRUE),
    daly_method0  = sum(daly_method0,  na.rm = TRUE),
    .groups       = "drop"
  ) %>%
  mutate(
    # Recompute rates per 100 000
    across(
      c(daly_unadj, daly_method1, daly_method2, daly_method3,
        daly_method1b, daly_method5, daly_method0),
      list(rate = ~ safe_div(.x, population) * 1e5),
      .names = "{.col}_rate"
    )
  )

cat("  National summary rows:", nrow(national_summary), "\n")

# =============================================================================
# SECTION 13: ANNUAL TOTALS
# =============================================================================
cat("\n=== Computing annual totals ===\n")

# Include ALL ICD categories (6A20–6A25); no single-category filter.
annual_totals <- lai_complete %>%
  filter(icd_category %in% DISEASE_CONFIG$icd_categories) %>%
  group_by(Year) %>%
  summarise(
    population    = sum(population,    na.rm = TRUE),
    cases_unadj   = sum(unadjusted,    na.rm = TRUE),
    cases_m1      = sum(method1,       na.rm = TRUE),
    cases_m2      = sum(method2,       na.rm = TRUE),
    cases_m3      = sum(method3,       na.rm = TRUE),
    cases_m1b     = sum(method1b,      na.rm = TRUE),
    cases_m5      = sum(method5,       na.rm = TRUE),
    cases_m0      = sum(method0,       na.rm = TRUE),
    yld_unadj     = sum(yld_unadj,     na.rm = TRUE),
    yld_method1   = sum(yld_method1,   na.rm = TRUE),
    yld_method2   = sum(yld_method2,   na.rm = TRUE),
    yld_method3   = sum(yld_method3,   na.rm = TRUE),
    yld_method1b  = sum(yld_method1b,  na.rm = TRUE),
    yld_method5   = sum(yld_method5,   na.rm = TRUE),
    yld_method0   = sum(yld_method0,   na.rm = TRUE),
    yll_unadj     = sum(yll_unadj,     na.rm = TRUE),
    yll_method1   = sum(yll_method1,   na.rm = TRUE),
    yll_method2   = sum(yll_method2,   na.rm = TRUE),
    yll_method3   = sum(yll_method3,   na.rm = TRUE),
    yll_method1b  = sum(yll_method1b,  na.rm = TRUE),
    yll_method5   = sum(yll_method5,   na.rm = TRUE),
    yll_method0   = sum(yll_method0,   na.rm = TRUE),
    daly_unadj    = sum(daly_unadj,    na.rm = TRUE),
    daly_method1  = sum(daly_method1,  na.rm = TRUE),
    daly_method2  = sum(daly_method2,  na.rm = TRUE),
    daly_method3  = sum(daly_method3,  na.rm = TRUE),
    daly_method1b = sum(daly_method1b, na.rm = TRUE),
    daly_method5  = sum(daly_method5,  na.rm = TRUE),
    daly_method0  = sum(daly_method0,  na.rm = TRUE),
    .groups       = "drop"
  ) %>%
  mutate(
    daly_rate_unadj   = safe_div(daly_unadj,    population) * 1e5,
    daly_rate_method1  = safe_div(daly_method1,  population) * 1e5,
    daly_rate_method2  = safe_div(daly_method2,  population) * 1e5,
    daly_rate_method3  = safe_div(daly_method3,  population) * 1e5,
    daly_rate_method1b = safe_div(daly_method1b, population) * 1e5,
    daly_rate_method5  = safe_div(daly_method5,  population) * 1e5,
    daly_rate_method0  = safe_div(daly_method0,  population) * 1e5
  )

cat("  Annual totals:\n")
print(annual_totals %>% select(Year, starts_with("daly")))

# =============================================================================
# SECTION 14: SUMMARY STATISTICS WITH 95% CI
# =============================================================================
cat("\n=== Computing summary statistics with 95% CI ===\n")

compute_method_summary <- function(data, cases_col, pop_col = "population") {
  data_filtered <- data %>%
    filter(!is.na(.data[[cases_col]]), !is.na(.data[[pop_col]]),
           .data[[pop_col]] > 0)
  
  if (nrow(data_filtered) == 0) {
    return(data.frame(
      Method        = cases_col,
      Total_Cases   = NA,
      Mean_Cases    = NA,
      Median_Cases  = NA,
      Rate_per_100K = NA,
      CI_Lower      = NA,
      CI_Upper      = NA,
      PAF           = NA
    ))
  }
  
  total_cases <- sum(data_filtered[[cases_col]], na.rm = TRUE)
  total_pop   <- sum(data_filtered[[pop_col]],   na.rm = TRUE)
  rate        <- safe_div(total_cases, total_pop) * 1e5
  ci          <- poisson_ci(total_cases)
  ci_lo_rate  <- safe_div(ci$lo, total_pop) * 1e5
  ci_hi_rate  <- safe_div(ci$hi, total_pop) * 1e5
  paf         <- levin_paf(total_cases, total_pop, DISEASE_CONFIG$rr)
  
  data.frame(
    Method         = cases_col,
    Total_Cases    = total_cases,
    Mean_Cases     = mean(data_filtered[[cases_col]], na.rm = TRUE),
    Median_Cases   = median(data_filtered[[cases_col]], na.rm = TRUE),
    Rate_per_100K  = rate,
    CI_Lower_Rate  = ci_lo_rate,
    CI_Upper_Rate  = ci_hi_rate,
    PAF            = paf,
    stringsAsFactors = FALSE
  )
}

# Apply to all methods – no single-icd_category filter; all categories included
method_cols <- c(
  "unadjusted", "method1", "method2", "method3", "method1b", "method5", "method0"
)

summary_by_method <- purrr::map_dfr(method_cols, function(col) {
  compute_method_summary(lai_complete, col)
}) %>%
  mutate(
    Method_Label = case_when(
      Method == "unadjusted" ~ "Unadjusted (Observed)",
      Method == "method1"    ~ "M1 – Facility Weighting (L2-6)",
      Method == "method2"    ~ "M2 – Catchment Population",
      Method == "method3"    ~ "M3 – Bed Capacity",
      Method == "method1b"   ~ "M1b – Facility Weighting (L4-6)",
      Method == "method5"    ~ "M5 – MOH 718 Reporting Rate",
      Method == "method0"    ~ "M0 – KHIS Aggregate",
      TRUE ~ Method
    )
  )

cat("  Summary by method:\n")
print(summary_by_method %>%
        select(Method_Label, Total_Cases, Rate_per_100K, CI_Lower_Rate, CI_Upper_Rate))

# =============================================================================
# SECTION 15: RATE-BASED DALY SUMMARY
# =============================================================================
cat("\n=== Rate-based DALY summary ===\n")

rate_daly_summary <- purrr::map_dfr(method_cols, function(col) {
  daly_col <- paste0("daly_", col)
  rate_col <- paste0("daly_rate_", col)
  
  if (!daly_col %in% names(lai_complete)) return(NULL)
  
  data_f <- lai_complete %>%
    filter(!is.na(.data[[daly_col]]), population > 0)
  
  total_dalys <- sum(data_f[[daly_col]], na.rm = TRUE)
  total_pop   <- sum(data_f$population,  na.rm = TRUE)
  daly_rate   <- safe_div(total_dalys, total_pop) * 1e5
  ci          <- poisson_ci(round(total_dalys))
  ci_lo       <- safe_div(ci$lo, total_pop) * 1e5
  ci_hi       <- safe_div(ci$hi, total_pop) * 1e5
  
  data.frame(
    Method          = col,
    Total_DALYs     = total_dalys,
    DALY_Rate       = daly_rate,
    CI_Lower        = ci_lo,
    CI_Upper        = ci_hi,
    stringsAsFactors = FALSE
  )
})

cat("  Rate-based DALY summary:\n")
print(rate_daly_summary)

# =============================================================================
# SECTION 16: EXPORT TO EXCEL
# =============================================================================
cat("\n=== Exporting results to Excel ===\n")

wb <- createWorkbook()

## --- Define styles -----------------------------------------------------------
header_style <- createStyle(
  fontName    = "Calibri",
  fontSize    = 11,
  fontColour  = "#FFFFFF",
  fgFill      = "#1F4E79",
  halign      = "CENTER",
  valign      = "CENTER",
  textDecoration = "bold",
  border      = "TopBottomLeftRight",
  borderColour = "#FFFFFF",
  wrapText    = TRUE
)
num_style <- createStyle(
  fontName = "Calibri",
  fontSize = 10,
  numFmt   = "0.00",
  border   = "TopBottomLeftRight",
  borderColour = "#D6DCE4"
)
int_style <- createStyle(
  fontName = "Calibri",
  fontSize = 10,
  numFmt   = "#,##0",
  border   = "TopBottomLeftRight",
  borderColour = "#D6DCE4"
)
alt_row_style <- createStyle(fgFill = "#EBF3FB")

## --- write_sheet helper ------------------------------------------------------
write_sheet <- function(wb, sheet_name, data, freeze_row = 1, freeze_col = 1) {
  addWorksheet(wb, sheet_name)
  writeData(wb, sheet_name, data, headerStyle = header_style)
  addStyle(wb, sheet_name, header_style, rows = 1, cols = seq_len(ncol(data)), gridExpand = TRUE)
  
  # Alternate row shading
  if (nrow(data) > 1) {
    even_rows <- seq(3, nrow(data) + 1, by = 2)
    if (length(even_rows) > 0) {
      addStyle(wb, sheet_name, alt_row_style, rows = even_rows,
               cols = seq_len(ncol(data)), gridExpand = TRUE, stack = TRUE)
    }
  }
  
  # Freeze panes
  freezePane(wb, sheet_name, firstActiveRow = freeze_row + 1,
             firstActiveCol = freeze_col + 1)
  
  # Auto-fit columns (approximate)
  setColWidths(wb, sheet_name, cols = seq_len(ncol(data)), widths = "auto")
  
  invisible(wb)
}

## --- Intervention metadata to prepend to all sheets -------------------------
intervention_meta <- tibble::tribble(
  ~intervention_name,                                              ~intervention_no,
  "LAI 1st Gen Antipsychotic",  "INTERV-2026-03-25-0012"
)

prepend_meta <- function(df) {
  tidyr::crossing(intervention_meta, df)
}

## --- Apply rename_burden to data frames before export -----------------------
lai_complete_exp    <- lai_complete    %>% prepend_meta() %>% rename_burden()
national_exp        <- national_summary %>% prepend_meta() %>% rename_burden()
annual_exp          <- annual_totals   %>% prepend_meta() %>% rename_burden()
summary_method_exp  <- summary_by_method %>% prepend_meta() %>% rename_burden()
rate_daly_exp       <- rate_daly_summary %>% prepend_meta() %>% rename_burden()
icd_summary_exp     <- icd_summary     %>% prepend_meta() %>% rename_burden()

# County-level summary
county_summary_exp <- lai_complete %>%
  group_by(county, Year, icd_category) %>%
  summarise(
    population   = sum(population,  na.rm = TRUE),
    cases_obs    = sum(unadjusted,  na.rm = TRUE),
    daly_obs     = sum(daly_unadj,  na.rm = TRUE),
    daly_m1      = sum(daly_method1, na.rm = TRUE),
    daly_m2      = sum(daly_method2, na.rm = TRUE),
    daly_m3      = sum(daly_method3, na.rm = TRUE),
    daly_m1b     = sum(daly_method1b,na.rm = TRUE),
    daly_m5      = sum(daly_method5, na.rm = TRUE),
    daly_m0      = sum(daly_method0, na.rm = TRUE),
    .groups      = "drop"
  ) %>%
  prepend_meta() %>%
  rename_burden()

# Method comparison (latest year)
latest_year <- max(lai_complete$Year, na.rm = TRUE)
method_comparison_exp <- lai_complete %>%
  filter(Year == latest_year) %>%
  group_by(icd_category) %>%
  summarise(
    Unadjusted   = sum(unadjusted,  na.rm = TRUE),
    M1_Facility  = sum(method1,     na.rm = TRUE),
    M2_Catchment = sum(method2,     na.rm = TRUE),
    M3_BedCap    = sum(method3,     na.rm = TRUE),
    M1b_L46      = sum(method1b,    na.rm = TRUE),
    M5_MOH718    = sum(method5,     na.rm = TRUE),
    M0_KHIS      = sum(method0,     na.rm = TRUE),
    .groups      = "drop"
  ) %>%
  mutate(Year = latest_year) %>%
  prepend_meta() %>%
  rename_burden()

## --- Metadata sheet ----------------------------------------------------------
metadata_df <- tibble::tribble(
  ~Parameter,               ~Value,
  "Disease",                "Schizophrenia and other primary psychotic disorders",
  "ICD-11 Codes",           DISEASE_CONFIG$icd11,
  "Disability Weight (DW)", as.character(DISEASE_CONFIG$dw),
  "DW Source",              DISEASE_CONFIG$dw_source,
  "DW Lower (95% UI)",      as.character(DISEASE_CONFIG$dw_lower),
  "DW Upper (95% UI)",      as.character(DISEASE_CONFIG$dw_upper),
  "Relative Risk (RR)",     as.character(DISEASE_CONFIG$rr),
  "RR Source",              DISEASE_CONFIG$rr_source,
  "Time Period",            paste(DISEASE_CONFIG$year_start, DISEASE_CONFIG$year_end, sep = "–"),
  "Data Source",            "KHIS Tracker & KHIS Aggregate",
  "Methods",                paste(DISEASE_CONFIG$methods, collapse = "; "),
  "ICD Categories",         paste(DISEASE_CONFIG$icd_categories, collapse = "; "),
  "YLD Formula",            "Cases × DW (0.588); Rate = Prevalence per 100K × DW",
  "YLL Formula",            "Deaths × Life Expectancy; Rate = (Deaths/Pop) × 100K × LE",
  "DALYs Formula",          "DALYs = YLL + YLD",
  "CI Method",              "Poisson exact (Garwood) 95% CI",
  "PAF Method",             "Levin's attributable fraction",
  "Age Group Filter",       "None – all ages included",
  "Date Generated",         format(Sys.Date(), "%Y-%m-%d"),
  "R Version",              R.version$version.string,
  "Platform",               R.version$platform
)

## --- Write sheets ------------------------------------------------------------
write_sheet(wb, "Complete",           lai_complete_exp,       freeze_row = 1, freeze_col = 4)
write_sheet(wb, "National_Summary",   national_exp,           freeze_row = 1, freeze_col = 3)
write_sheet(wb, "Annual_Totals",      annual_exp,             freeze_row = 1, freeze_col = 1)
write_sheet(wb, "Summary_by_Method",  summary_method_exp,     freeze_row = 1, freeze_col = 1)
write_sheet(wb, "Rate_DALY_Summary",  rate_daly_exp,          freeze_row = 1, freeze_col = 1)
write_sheet(wb, "ICD_Category_Summary", icd_summary_exp,      freeze_row = 1, freeze_col = 2)
write_sheet(wb, "County_Summary",     county_summary_exp,     freeze_row = 1, freeze_col = 3)
write_sheet(wb, "Method_Comparison",  method_comparison_exp,  freeze_row = 1, freeze_col = 2)
write_sheet(wb, "Metadata",           metadata_df,            freeze_row = 1, freeze_col = 1)

## --- Save workbook -----------------------------------------------------------
output_file <- file.path(
  OUTPUT_CONFIG$dir,
  paste0(OUTPUT_CONFIG$prefix, "_", OUTPUT_CONFIG$date_stamp, ".xlsx")
)
saveWorkbook(wb, output_file, overwrite = TRUE)
cat("  Excel workbook saved to:", output_file, "\n")

# =============================================================================
# SECTION 17: CONSOLE OUTPUT SUMMARY
# =============================================================================
cat("\n")
cat(strrep("=", 80), "\n")
cat("BURDEN OF DISEASE ANALYSIS — KEY FINDINGS\n")
cat("Intervention : INTERV-2026-03-25-0012\n")
cat("Name         : Outpatient LAI – 1st Generation Monthly Antipsychotic\n")
cat("ICD-11       :", DISEASE_CONFIG$icd11, "\n")
cat("DW           :", DISEASE_CONFIG$dw, "(", DISEASE_CONFIG$dw_source, ")\n")
cat("Period       :", DISEASE_CONFIG$year_start, "–", DISEASE_CONFIG$year_end, "\n")
cat(strrep("=", 80), "\n")

cat("\n--- Total Records ---\n")
cat("  LAI tracker records (2022-2025):", nrow(lai_data_raw), "\n")

cat("\n--- ICD Category Distribution ---\n")
icd_dist <- lai_data_raw %>%
  count(icd_category) %>%
  mutate(pct = round(safe_div(n, sum(n)) * 100, 1))
print(icd_dist)

cat("\n--- Annual Averages (Unadjusted Observed) ---\n")
annual_avg <- annual_totals %>%
  summarise(
    mean_cases  = mean(cases_unadj,  na.rm = TRUE),
    mean_yld    = mean(yld_unadj,    na.rm = TRUE),
    mean_yll    = mean(yll_unadj,    na.rm = TRUE),
    mean_dalys  = mean(daly_unadj,   na.rm = TRUE),
    mean_rate   = mean(daly_rate_unadj, na.rm = TRUE)
  )
cat("  Mean annual cases (observed) :", fmt_n(annual_avg$mean_cases), "\n")
cat("  Mean annual YLD  (observed)  :", fmt_n(annual_avg$mean_yld),   "\n")
cat("  Mean annual YLL  (observed)  :", fmt_n(annual_avg$mean_yll),   "\n")
cat("  Mean annual DALYs (observed) :", fmt_n(annual_avg$mean_dalys), "\n")
cat("  Mean DALY rate per 100K      :", fmt_r(annual_avg$mean_rate),  "\n")

cat("\n--- Method Comparison (Latest Year:", latest_year, ") ---\n")
mc_print <- method_comparison_exp %>%
  filter(Year == latest_year) %>%
  select(-intervention_name, -intervention_no, -Year) %>%
  group_by(icd_category) %>%
  summarise(across(everything(), ~ sum(.x, na.rm = TRUE)), .groups = "drop")
print(mc_print)

cat("\n--- Output Files ---\n")
cat("  Excel :", output_file, "\n")
cat(strrep("=", 80), "\n")

# =============================================================================
# SECTION 18: OPTIONAL INTERACTIVE VIEW
# =============================================================================
if (interactive()) {
  cat("\n=== Interactive mode: opening key tables ===\n")
  View(annual_totals,      title = "Annual Totals – All Methods")
  View(summary_by_method,  title = "Summary by Method")
  View(rate_daly_summary,  title = "Rate-Based DALY Summary")
  View(icd_summary,        title = "ICD Category Summary")
  View(lai_complete %>%
         arrange(desc(daly_unadj)) %>%
         head(500),
       title = "Top Records – Complete Dataset")
}

cat("\n=== Analysis complete for INTERV-2026-03-25-0012 ===\n")

