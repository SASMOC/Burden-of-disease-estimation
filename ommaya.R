# =============================================================================
# analyses/ommaya.R — Ommaya (Leptomeningitis & Neurological Disorders) INTERV-2025-12-27-0005
# =============================================================================
# Disease       : Leptomeningitis & Neurological Disorders (Ommaya Reservoir)
# ICD-11 Codes  : 1D01, 1D00, 1D0, NF0A, 8D6, 1B11, XH0324
# Disability Wt : 0.194 (GBD 2019 — Meningitis/Neurological disorders)
# Methods       : M1  Facility weighting
#                 M2  Catchment population
#                 M3  Bed capacity
#                 M1b Level 4-6 reporting rate
#                 M5  MOH 718 inpatient reporting rate
# Data Source   : DHIS2 M&M Tracker only (NO KHIS Aggregate)
# =============================================================================

# -----------------------------------------------------------------------------
# Source the entire cleaning pipeline + reference data with ONE call
# -----------------------------------------------------------------------------
source("master_cleaning.R")

# =============================================================================
# SECTION 0: HELPER FUNCTIONS
# =============================================================================

# Safe division — returns 0 instead of Inf/NaN when denominator is 0 or NA
safe_div <- function(numerator, denominator) {
  ifelse(is.na(denominator) | denominator == 0, 0, numerator / denominator)
}

# Exact Poisson 95% CI for a single count n
poi_ci <- function(n) {
  lo <- qchisq(0.025, 2 * n)      / 2
  hi <- qchisq(0.975, 2 * (n + 1)) / 2
  list(lo = lo, hi = hi)
}

# Levin PAF (returns %)
levin_paf <- function(cases, pop, rr) {
  p <- safe_div(cases, pop)
  safe_div(p * (rr - 1), p * (rr - 1) + 1) * 100
}

# Direct-standardised rate using population age distribution
compute_asr <- function(df, event_col, pop_col, age_col) {
  df |>
    filter(!is.na(.data[[age_col]]),
           !is.na(.data[[pop_col]]),
           .data[[pop_col]] > 0) |>
    mutate(
      std_weight    = safe_div(.data[[pop_col]], sum(.data[[pop_col]], na.rm = TRUE)),
      age_spec_rate = safe_div(.data[[event_col]], .data[[pop_col]]) * 1e5,
      weighted_rate = age_spec_rate * std_weight
    ) |>
    summarise(asr = sum(weighted_rate, na.rm = TRUE)) |>
    pull(asr)
}

# Formatting helpers
fmt_n  <- function(x) formatC(round(x, 0), format = "f", digits = 0, big.mark = ",")
fmt_r  <- function(x) formatC(round(x, 2), format = "f", digits = 2)
fmt_p  <- function(x) paste0(formatC(round(x, 2), format = "f", digits = 2), "%")
fmt_ci <- function(est, lo, hi, fmt = fmt_r)
  paste0(fmt(est), "  (", fmt(lo), " – ", fmt(hi), ")")
fmt_ci_p <- function(est, lo, hi)
  paste0(fmt_p(est), "  (", fmt_p(lo), " – ", fmt_p(hi), ")")
fmt_ci_n <- function(est, lo, hi)
  paste0(fmt_n(est), "  (", fmt_n(lo), " – ", fmt_n(hi), ")")

# =============================================================================
# SECTION 1: DISEASE-SPECIFIC CONSTANTS
# =============================================================================

DISEASE_CODE  <- c("1d01", "1d00", "1d0", "nf0a", "8d6", "1b11", "xh0324")
DISEASE_LABEL <- "Leptomeningitis & Neurological Disorders (Ommaya)"
DW_OMMAYA     <- 0.194
RR_OMMAYA     <- 2.8  # GBD 2019 mortality RR for meningitis/neurological disorders

OUTPUT_DIR  <- "Outputs"
OUTPUT_FILE <- file.path(
  OUTPUT_DIR,
  paste0("Ommaya_Neurological_BoD_", format(Sys.Date(), "%Y%m%d"), ".xlsx")
)

if (!dir.exists(OUTPUT_DIR)) dir.create(OUTPUT_DIR, recursive = TRUE)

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
cat("\n[Ommaya] Preparing data...\n")


population<-population
# Create standardized dataframe with all required columns
df_dfs <- dfs_df |>
  mutate(
    number = 1,
    `Organisation unit code` = as.character(`Organisation unit code`),
    `M&MCCoD  Reporting Mode` = case_when(
      `M&MCCoD  Reporting Mode` %in% c("Mortality", "Bid", "Unknown") ~ "Mortality",
      TRUE ~ `M&MCCoD  Reporting Mode`
    )
  ) |>
  left_join(
    facilities_df |>
      mutate(keph_level_name = case_when(code == 13939 ~ "Level 6",
                                         TRUE           ~ keph_level_name)),
    by = c("Organisation unit code" = "code")
  ) |>
  mutate(
    `Age years categorical` = fix_age_groups(`Age years categorical`),
    county = fix_county_names(county)
  )

# =============================================================================
# SECTION 3: FILTER OMMAYA RECORDS (Neurological Disorders)
# =============================================================================

cat("[Ommaya] Filtering Ommaya records (neurological disorders)...\n")

ommaya <- df_dfs |>
  filter(grepl(
    # "1d01.z|1d01.0|1d0y|1d00|nf0a.y|8d6y|1b11.0|xh0324"
    "XH8F29|XH1B20|XH50P3|8E40.0|8E40.2|2D51", Final_Code, ignore.case = TRUE)) |>
  mutate(
    `Organisation unit code` = as.character(`Organisation unit code`),
    # Standardize reporting mode
    `M&MCCoD  Reporting Mode` = case_when(
      `M&MCCoD  Reporting Mode` %in% c("Mortality", "Bid", "Unknown") ~ "Mortality",
      TRUE ~ `M&MCCoD  Reporting Mode`
    ),
    # Classify disorder type
    disorder_type = case_when(
      # grepl("1d01", Final_Code, ignore.case = TRUE) ~ "1D01 (Leptomeningitis)",
      # grepl("1d00", Final_Code, ignore.case = TRUE) ~ "1D00 (Ventriculitis)",
      # grepl("1d0y", Final_Code, ignore.case = TRUE) ~ "1D0Y Other specified non-viral or unspecified infections of the central nervous system*",
      # grepl("nf0a", Final_Code, ignore.case = TRUE) ~ "NF0A.Y (chronic traumatic leptomeningitis);",
      # grepl("8d6", Final_Code, ignore.case = TRUE) ~ "8D6Y (Leptomeningeal cyst)",
      # grepl("1b11", Final_Code, ignore.case = TRUE) ~ "1B11 (Tuberculous leptomeningitis)",
      # grepl("xh0324", Final_Code, ignore.case = TRUE) ~ "XH0324 (Leptomeningeal sarcoma)",
      
      grepl("2D51",Final_Code, ignore.case = TRUE) ~ "2D51- Malignant neoplasm metastasis in meninges",
      grepl("XH8F29",Final_Code, ignore.case = TRUE) ~ "XH8F29- Early T-cell precursor acute lymphoblastic leukemia",
      grepl("XH1B20",Final_Code, ignore.case = TRUE) ~ "XH1B20- Acute leukaemia, NOS",
      grepl("XH50P3",Final_Code, ignore.case = TRUE) ~ "XH50P3- Malignant lymphoma, non-Hodgkin, NOS",
      grepl("8E40.0",Final_Code, ignore.case = TRUE) ~ "8E40.0- Neoplastic meningitis",
      grepl("8E40.2",Final_Code, ignore.case = TRUE) ~ "8E40.2- Inflammatory meningitis",
      TRUE ~ "Other Neurological Disorders"
    
    )
  ) |>
  left_join(
    facilities_df |>
      mutate(keph_level_name = case_when(code == 13939 ~ "Level 6",
                                         TRUE           ~ keph_level_name)),
    by = c("Organisation unit code" = "code")
  ) |>
  mutate(
    `Age years categorical` = fix_age_groups(`Age years categorical`),
    county = fix_county_names(county.x),
    keph_level_name=keph_level_name.x
  ) |>
  filter(Year > 2021, Year < 2026)|>
  mutate(
    Level5a=case_when(is.na(Level5)~coalesce(Level4),
          
                      TRUE~Level5),
    Level6a=case_when(is.na(Level6)~coalesce(Level5a),
                      TRUE~Level6)
  )
  

cat("[Ommaya] Records found:", nrow(ommaya), "\n")

# Display breakdown by disorder type
cat("\n[Ommaya] Breakdown by disorder type:\n")
ommaya |>
  group_by(disorder_type) |>
  summarise(count = n(), .groups = "drop") |>
  print()
ommaya |>
  group_by(Level6a)|>tally()|>View()
# =============================================================================
# SECTION 4: AGGREGATE TO STRATA
# =============================================================================
# Helper to aggregate cases
aggregate_by_strata <- function(df) {
  df %>%
    group_by(county, Year, gender, keph_level_name,
             `Age years categorical`, `M&MCCoD  Reporting Mode`,
             disorder_type ) %>%
    summarise(cases = sum(number), .groups = "drop") %>%
    mutate(
      `M&MCCoD  Reporting Mode` = case_when(
        `M&MCCoD  Reporting Mode` %in% c("Mortality", "Bid", "Unknown") ~ "Mortality",
        TRUE ~ `M&MCCoD  Reporting Mode`
      )
    )
}



ommaya_strata <- aggregate_by_strata(ommaya)

cat("[Ommaya] Strata rows:", nrow(ommaya_strata), "\n")

# =============================================================================
# SECTION 5: METHOD 1 — Facility-Level Weighting
# =============================================================================

cat("[Ommaya] Method 1 — facility weighting...\n")

mtd1 <- ommaya_strata |>
  left_join(
    weightings |> dplyr::select(county, `Keph level`, weights_by_facility),
    by = c("county", "keph_level_name" = "Keph level")
  ) |>
  mutate(
    cases_weighted = round(safe_div(cases, weights_by_facility), 0)
  ) |>
  group_by(county, gender, `Age years categorical`, Year,
           `M&MCCoD  Reporting Mode`,
           disorder_type) |>
  summarise(
    cases_total           = sum(cases,         na.rm = TRUE),
    estimated_cases_total = sum(cases_weighted, na.rm = TRUE),
    .groups = "drop"
  ) |>
  left_join(population, by = POP_KEYS)

# =============================================================================
# SECTION 6: METHOD 2 — Catchment Population Weighting
# =============================================================================

cat("[Ommaya] Method 2 — catchment population...\n")

mtd2 <- ommaya_strata |>
  left_join(
    weightings |>
      dplyr::select(county, `Keph level`, weight_by_catchment_pop) |>
      filter(!is.na(weight_by_catchment_pop)),
    by = c("county", "keph_level_name" = "Keph level")
  ) |>
  mutate(
    cases_weighted = round(safe_div(cases, weight_by_catchment_pop), 0)
  ) |>
  group_by(county, gender, `Age years categorical`, Year,
           `M&MCCoD  Reporting Mode`,disorder_type) |>
  summarise(
    cases_total           = sum(cases,         na.rm = TRUE),
    estimated_cases_total = sum(cases_weighted, na.rm = TRUE),
    .groups = "drop"
  ) |>
  left_join(population, by = POP_KEYS)

# =============================================================================
# SECTION 7: METHOD 3 — Bed Capacity Weighting
# =============================================================================

cat("[Ommaya] Method 3 — bed capacity...\n")

mtd3 <- ommaya_strata |>
  left_join(
    weightings |>
      dplyr::select(county, weght_by_bedcapacity) |>
      filter(!is.na(weght_by_bedcapacity)),
    by = "county"
  ) |>
  mutate(
    cases_weighted = round(safe_div(cases, weght_by_bedcapacity), 0)
  ) |>
  group_by(county, gender, `Age years categorical`, Year,
           `M&MCCoD  Reporting Mode`,disorder_type) |>
  summarise(
    cases_total           = sum(cases,         na.rm = TRUE),
    estimated_cases_total = sum(cases_weighted, na.rm = TRUE),
    .groups = "drop"
  ) |>
  left_join(population, by = POP_KEYS)

# =============================================================================
# SECTION 8: METHOD 1b — Level 4-6 Reporting Rate
# =============================================================================

cat("[Ommaya] Method 1b — Level 4-6 facilities...\n")

mtd1b <- ommaya_strata |>
  left_join(
    weightings |>
      dplyr::select(county, `weights by_level_4_6`) |>
      filter(!is.na(`weights by_level_4_6`)),
    by = "county"
  ) |>
  mutate(
    cases_weighted = round(safe_div(cases, `weights by_level_4_6`), 0)
  ) |>
  group_by(county, gender, `Age years categorical`, Year,
           `M&MCCoD  Reporting Mode`,disorder_type) |>
  summarise(
    cases_total           = sum(cases,         na.rm = TRUE),
    estimated_cases_total = sum(cases_weighted, na.rm = TRUE),
    .groups = "drop"
  ) |>
  left_join(population, by = POP_KEYS) |>
  rename(level4_level6_method = estimated_cases_total)

# =============================================================================
# SECTION 9: METHOD 5 — MOH 718 Reporting Rate
# =============================================================================

cat("[Ommaya] Method 5 — MOH 718 reporting rate...\n")

mtd5 <- ommaya_strata |>
  left_join(moh_718_rate, by = c("Year" = "year", "county")) |>
  mutate(
    cases_weighted = round(safe_div(cases, rate1 / 100), 0)
  ) |>
  group_by(county, gender, `Age years categorical`, Year,
           `M&MCCoD  Reporting Mode`,disorder_type) |>
  summarise(
    cases_total           = sum(cases,         na.rm = TRUE),
    estimated_cases_total = sum(cases_weighted, na.rm = TRUE),
    .groups = "drop"
  ) |>
  left_join(population, by = POP_KEYS) |>
  rename(MOH_718_reporting_rate = estimated_cases_total)

# =============================================================================
# SECTION 10: COMBINE ALL METHODS
# =============================================================================

cat("[Ommaya] Combining all methods...\n")
collapse_to_keys <- function(df, keys) {
  # columns outside the key set
  rest <- setdiff(names(df), keys)
  
  # numeric vs non-numeric — predicate is applied to the COLUMN, not to its values
  num_cols <- rest[vapply(df[rest], is.numeric, logical(1))]
  cat_cols <- setdiff(rest, num_cols)
  
  grouped <- df |> dplyr::group_by(across(all_of(keys)))
  
  # helper that always returns one value: take first if single/constant, sum otherwise
  one_value <- function(.x) {
    if (length(.x) <= 1L) return(.x[1])
    if (length(.x) == 2L && is.na(.x[2])) return(.x[1])        # common join artefact
    if (isTRUE(sd(.x, na.rm = TRUE) == 0)) return(.x[1])
    sum(.x, na.rm = TRUE)
  }
  
  if (length(num_cols) > 0 && length(cat_cols) > 0) {
    grouped |>
      dplyr::summarise(
        dplyr::across(dplyr::all_of(num_cols), one_value),
        dplyr::across(dplyr::all_of(cat_cols), ~ .x[1]),
        .groups = "drop"
      )
  } else if (length(num_cols) > 0) {
    grouped |>
      dplyr::summarise(
        dplyr::across(dplyr::all_of(num_cols), one_value),
        .groups = "drop"
      )
  } else if (length(cat_cols) > 0) {
    grouped |>
      dplyr::summarise(
        dplyr::across(dplyr::all_of(cat_cols), ~ .x[1]),
        .groups = "drop"
      )
  } else {
    grouped |> dplyr::summarise(.groups = "drop")
  }
}


fold <- function(df, keys) collapse_to_keys(
  df |> distinct(across(all_of(keys))), keys) |> 
  left_join(df, by = keys)


STRATA_KEYS<-c("county",
               "gender" ,
               "Age years categorical",
               "Year" ,                  
                "M&MCCoD  Reporting Mode",
               "disorder_type"
               )
# Apply, then keep distinct
mtd1_unik  <- collapse_to_keys(mtd1,  STRATA_KEYS)
mtd2_unik  <- collapse_to_keys(mtd2,  STRATA_KEYS)
mtd3_unik  <- collapse_to_keys(mtd3,  STRATA_KEYS)
mtd1b_unik <- collapse_to_keys(mtd1b, STRATA_KEYS)
mtd5_unik  <- collapse_to_keys(mtd5,  STRATA_KEYS)

cat("[Ommaya] Combining all methods...\n")
comb_data <- mtd1_unik |>
  left_join(mtd2_unik |> dplyr::select(-cases_total, -population,-life_expectancy) |> rename(mtd2 = estimated_cases_total),
            by = STRATA_KEYS) |>
  left_join(mtd3_unik |> dplyr::select(-cases_total, -population,-life_expectancy) |> rename(mtd3 = estimated_cases_total),
            by = STRATA_KEYS) |>
  left_join(mtd1b_unik |> dplyr::select(-cases_total, -population,-life_expectancy), by = STRATA_KEYS) |>
  left_join(mtd5_unik  |> dplyr::select(-cases_total, -population,-life_expectancy), by = STRATA_KEYS)

stopifnot(nrow(comb_data) == nrow(mtd1_unik))   # sanity check

message("\n=== Ommaya Annual Case Totals by Method ===")
comb_data |>
  group_by(Year,disorder_type) |>
  reframe(
    unadjusted = sum(cases_total,             na.rm = TRUE),
    method1    = sum(estimated_cases_total,   na.rm = TRUE),
    method2    = sum(mtd2,                    na.rm = TRUE),
    method3    = sum(mtd3,                    na.rm = TRUE),
    method1b   = sum(level4_level6_method,    na.rm = TRUE),
    moh_718    = sum(MOH_718_reporting_rate,  na.rm = TRUE)
  ) |>
  print()

# =============================================================================
# SECTION 11: MORBIDITY — PREVALENCE & YLD
# =============================================================================

cat("[Ommaya] Computing prevalence and YLD...\n")

comb_data1 <- comb_data |>
  filter(`M&MCCoD  Reporting Mode` == "Morbidity") |>
  group_by(county, Year, gender, `Age years categorical`,disorder_type) |>
  summarise(
    pop_total     = sum(population,                   na.rm = TRUE),
    cases_unadjusted = sum(cases_total, na.rm = TRUE),
    method1_cases = sum(estimated_cases_total, na.rm = TRUE),
    method2_cases = sum(mtd2, na.rm = TRUE),
    method3_cases = sum(mtd3, na.rm = TRUE),
    method1b_cases = sum(level4_level6_method, na.rm = TRUE),
    method5_cases = sum(MOH_718_reporting_rate, na.rm = TRUE),

    .groups = "drop") %>%
 
   mutate(
    # Prevalence rates (per 100,000)
    prev_unadjusted = round(safe_div(cases_unadjusted, pop_total) * 1e5, 3),
    prev_method1 = round(safe_div(method1_cases, pop_total) * 1e5, 3),
    prev_method2 = round(safe_div(method2_cases, pop_total) * 1e5, 3),
    prev_method3 = round(safe_div(method3_cases, pop_total) * 1e5, 3),
    prev_method1b = round(safe_div(method1b_cases, pop_total) * 1e5, 3),
    prev_method5 = round(safe_div(method5_cases, pop_total) * 1e5, 3),
 
    # YLD = Prevalence × Disability Weight (crude counts)
    yld_unadjusted_crude = cases_unadjusted *DW_OMMAYA,
    yld_method1_crude = method1_cases *DW_OMMAYA,
    yld_method2_crude = method2_cases *DW_OMMAYA,
    yld_method3_crude = method3_cases *DW_OMMAYA,
    yld_method1b_crude = method1b_cases *DW_OMMAYA,
    yld_method5_crude = method5_cases *DW_OMMAYA,

    # YLD = Prevalence × Disability Weight (rate-based)
    yld_unadjusted = prev_unadjusted *DW_OMMAYA,
    yld_method1 = prev_method1 *DW_OMMAYA,
    yld_method2 = prev_method2 *DW_OMMAYA,
    yld_method3 = prev_method3 *DW_OMMAYA,
    yld_method1b = prev_method1b *DW_OMMAYA,
    yld_method5 = prev_method5 *DW_OMMAYA,
   
  )

# -----------------------------------------------------------------------------
# 9. MORTALITY ANALYSIS (YLL) WITH RATES
# -----------------------------------------------------------------------------

cat("\n[10] Computing mortality (YLL) with rates...\n")

mortality_data <- comb_data %>%
  filter(`M&MCCoD  Reporting Mode` == "Mortality") %>%
  group_by(county, Year, gender, `Age years categorical`,disorder_type) %>%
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
        age_group == "4-Jan" ~ "1-4",
        age_group == "9-May" ~ "5-9",
        age_group == "14-Oct" ~ "10-14",
        TRUE ~ age_group
      )) %>%
      distinct(age_group, county, sex, year_le, .keep_all = TRUE),
    by = c("county", "gender" = "sex", 
           "Age years categorical" = "age_group", 
           "Year" = "year_le")
  ) %>%
  mutate(
    # YLL = Deaths × Life Expectancy (crude)
    yll_unadjusted_crude = deaths_unadjusted * life_expectancy,
    yll_method1_crude = deaths_method1 * life_expectancy,
    yll_method2_crude = deaths_method2 * life_expectancy,
    yll_method3_crude = deaths_method3 * life_expectancy,
    yll_method1b_crude = deaths_method1b * life_expectancy,
    yll_method5_crude = deaths_method5 * life_expectancy,
 
    # YLL = Deaths × Life Expectancy (rate-based)
    yll_unadjusted = safe_div(deaths_unadjusted, population) * 1e5 * life_expectancy,
    yll_method1 = safe_div(deaths_method1, population) * 1e5 * life_expectancy,
    yll_method2 = safe_div(deaths_method2, population) * 1e5 * life_expectancy,
    yll_method3 = safe_div(deaths_method3, population) * 1e5 * life_expectancy,
    yll_method1b = safe_div(deaths_method1b, population) * 1e5 * life_expectancy,
    yll_method5 = safe_div(deaths_method5, population) * 1e5 * life_expectancy,
  
  )


# =============================================================================
# SECTION 13: BUILD OMMAYA_DF — DALYs
# =============================================================================

cat("[Ommaya] Building ommaya_df with DALYs...\n")

ommaya_df <- comb_data1 |>
  full_join(
    mortality_data,
    by = c("county", "Year", "gender", "Age years categorical","disorder_type")
  ) |>
  mutate(
    across(
      contains("yll_|yld_"),
      ~ replace_na(.x, 0)
    ),
    # DALYs = YLL + YLD
    DALYs_unadjusted_crude =  yll_unadjusted_crude          + yld_unadjusted_crude,
    DALYs_mtd1_crude      = yll_method1_crude  + yld_method1_crude,
    DALYs_mtd1b_crude      = yll_method1b_crude + yld_method1b_crude,
    DALYs_mtd2_crude       = yll_method2_crude  +yld_method2_crude,
    DALYs_mtd3_crude       = yll_method3_crude  + yld_method3_crude,
    DALYs_mtd5_crude       = yll_method5_crude  + yld_method5_crude,
    ## DALYs rate per 100000
    
    DALYs_unadjusted =yll_unadjusted + yld_unadjusted,
    DALYs_mtd1      = yll_method1  + yld_method1,
    DALYs_mtd1b      =yll_method1b  + yld_method1b,
    DALYs_mtd2      = yll_method2  +yld_method2,
    DALYs_mtd3      = yll_method3_crude  + yld_method3,
    DALYs_mtd5      = yll_method5  + yld_method5
    
    
     
    
     
    
    
  ) |>
  filter(Year != 2026 & !is.na(county))

check_no_inf_nan(ommaya_df, label = "ommaya_df")
cat("[Ommaya] ommaya_df rows:", nrow(ommaya_df), "\n")

# =============================================================================
# SECTION 14: NATIONAL SUMMARY
# =============================================================================

cat("[Ommaya] Building national summary...\n")

national_summary_ommaya <- ommaya_df |>
  filter(!is.na(gender), !is.na(`Age years categorical`)) |>
  group_by(Year, gender, `Age years categorical`, disorder_type) |>
  summarise(
    pop_total      = sum(pop_total,         na.rm = TRUE),
    cases_unadjusted      = sum(cases_unadjusted,              na.rm = TRUE),
    method1_cases         = sum(method1_cases,     na.rm = TRUE),
    method2_cases         = sum(method2_cases,     na.rm = TRUE),
    method3_cases         = sum(method3_cases,     na.rm = TRUE),
    method1b_cases        = sum(method1b_cases,         na.rm = TRUE),
    moh718_cases          = sum(method5_cases,      na.rm = TRUE),
    
    prevalence_unadjusted = round(safe_div(cases_unadjusted, pop_total) * 1e5, 3),
    prevalence_method1    = round(safe_div(method1_cases,    pop_total) * 1e5, 3),
    prevalence_method2    = round(safe_div(method2_cases,    pop_total) * 1e5, 3),
    prevalence_method3    = round(safe_div(method3_cases,    pop_total) * 1e5, 3),
    prevalence_method1b   = round(safe_div(method1b_cases,   pop_total) * 1e5, 3),
    prevalence_moh718     = round(safe_div(moh718_cases,     pop_total) * 1e5, 3),
    
    yld_unadjusted = sum(yld_unadjusted,        na.rm = TRUE),
    yld_method1    = sum(yld_method1,          na.rm = TRUE),
    yld_method1b   = sum(yld_method1b,        na.rm = TRUE),
    yld_method2    = sum(yld_method2,          na.rm = TRUE),
    yld_method3    = sum(yld_method3,          na.rm = TRUE),
    yld_moh718     = sum(yld_method5,   na.rm = TRUE),
    
    deaths_unadjusted = sum(deaths_unadjusted,           na.rm = TRUE),
    method1_deaths    = sum(deaths_method1,   na.rm = TRUE),
    method2_deaths    = sum(deaths_method2,   na.rm = TRUE),
    method3_deaths    = sum(deaths_method3,   na.rm = TRUE),
    method1b_deaths   = sum(deaths_method1b,  na.rm = TRUE),
    moh718_deaths     = sum(deaths_method5,    na.rm = TRUE),
    
    yll_unadjusted = sum(yll_unadjusted,          na.rm = TRUE),
    yll_method1    = sum(yll_method1,  na.rm = TRUE),
    yll_method1b   = sum(yll_method1b, na.rm = TRUE),
    yll_method2    = sum(yll_method2,  na.rm = TRUE),
    yll_method3    = sum(yll_method3,  na.rm = TRUE),
    yll_moh718     = sum(yll_method5,  na.rm = TRUE),
    
    DALYs_unadjusted = sum(DALYs_unadjusted, na.rm = TRUE),
    DALYs_method1    = sum(DALYs_mtd1,       na.rm = TRUE),
    DALYs_method1b   = sum(DALYs_mtd1b,      na.rm = TRUE),
    DALYs_method2    = sum(DALYs_mtd2,       na.rm = TRUE),
    DALYs_method3    = sum(DALYs_mtd3,       na.rm = TRUE),
    DALYs_moh718     = sum(DALYs_mtd5,       na.rm = TRUE),
    
    .groups = "drop"
  )

check_no_inf_nan(national_summary_ommaya, label = "national_summary_ommaya")
cat("[Ommaya] national_summary rows:", nrow(national_summary_ommaya), "\n")

# =============================================================================
# SECTION 15: ANNUAL TOTALS
# =============================================================================

annual_totals <- national_summary_ommaya |>
  group_by(Year,disorder_type) |>
  reframe(
    population        = sum(pop_total),
    cases_unadjusted  = sum(cases_unadjusted),
    deaths_unadjusted = sum(deaths_unadjusted),
    DALYs_unadjusted  = round(sum(DALYs_unadjusted), 2),
    DALYs_method1     = round(sum(DALYs_method1),    2),
    DALYs_method1b    = round(sum(DALYs_method1b),   2),
    DALYs_method2     = round(sum(DALYs_method2),    2),
    DALYs_method3     = round(sum(DALYs_method3),    2),
    DALYs_moh718      = round(sum(DALYs_moh718),     2)
  )

message("\n=== Ommaya Annual Totals ===")
print(annual_totals)

# =============================================================================
# SECTION 16: SUMMARY STATISTICS WITH 95% CI FOR ALL METHODS
# =============================================================================

cat("\n[Ommaya] Computing summary statistics for all methods...\n")

# Get population denominator
ommaya_pop_total <- comb_data1 |>
  distinct(county, Year, gender, `Age years categorical`, .keep_all = TRUE) |>
  pull(pop_total) |> sum(na.rm = TRUE)

# Helper function to compute summary stats
compute_ommaya_summary <- function(df, 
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
  
  total_cases  <- sum(df[[case_col]], na.rm = TRUE)
  total_deaths <- sum(df[[death_col]], na.rm = TRUE)
  total_yld    <- sum(df[[yld_col]],   na.rm = TRUE)
  total_yll    <- sum(df[[yll_col]],   na.rm = TRUE)
  total_dalys  <- sum(df[[daly_col]],  na.rm = TRUE)
  
  ci_cases  <- poi_ci(total_cases)
  ci_deaths <- poi_ci(total_deaths)
  ci_dalys  <- poi_ci(round(total_dalys))
  
  cfr            <- safe_div(total_deaths, total_cases + total_deaths) * 100
  crude_prev     <- safe_div(total_cases,  pop_total) * 1e5
  mortality_rate <- safe_div(total_deaths, pop_total) * 1e5
  seroprev       <- safe_div(total_cases,  pop_total) * 100
  paf            <- levin_paf(total_cases, pop_total, rr_value)
  daly_rate      <- safe_div(total_dalys,  pop_total) * 1e5
  
  prev_lo  <- safe_div(ci_cases$lo,  pop_total) * 1e5
  prev_hi  <- safe_div(ci_cases$hi,  pop_total) * 1e5
  mort_lo  <- safe_div(ci_deaths$lo, pop_total) * 1e5
  mort_hi  <- safe_div(ci_deaths$hi, pop_total) * 1e5
  sero_lo  <- safe_div(ci_cases$lo,  pop_total) * 100
  sero_hi  <- safe_div(ci_cases$hi,  pop_total) * 100
  
  cfr_denom <- total_cases + total_deaths
  cfr_lo    <- safe_div(ci_deaths$lo, cfr_denom) * 100
  cfr_hi    <- safe_div(ci_deaths$hi, cfr_denom) * 100
  
  paf_lo <- levin_paf(ci_cases$lo, pop_total, rr_value)
  paf_hi <- levin_paf(ci_cases$hi, pop_total, rr_value)
  
  daly_rate_lo <- safe_div(ci_dalys$lo, pop_total) * 1e5
  daly_rate_hi <- safe_div(ci_dalys$hi, pop_total) * 1e5
  
  yll_ci   <- poi_ci(round(total_yll))
  yll_rate     <- safe_div(total_yll, pop_total) * 1e5
  yll_rate_lo  <- safe_div(yll_ci$lo, pop_total) * 1e5
  yll_rate_hi  <- safe_div(yll_ci$hi, pop_total) * 1e5
  
  yld_ci   <- poi_ci(round(total_yld))
  yld_rate     <- safe_div(total_yld, pop_total) * 1e5
  yld_rate_lo  <- safe_div(yld_ci$lo, pop_total) * 1e5
  yld_rate_hi  <- safe_div(yld_ci$hi, pop_total) * 1e5
  
  asr_prev <- NA
  asr_mort <- NA
  asr_prev_lo <- NA
  asr_prev_hi <- NA
  asr_mort_lo <- NA
  asr_mort_hi <- NA
  
  if (!is.null(morb_df) && !is.null(mort_df)) {
    age_prev <- morb_df |>
      group_by(`Age years categorical`) |>
      summarise(
        cases = sum(.data[[case_col]], na.rm = TRUE),
        pop   = sum(pop_total, na.rm = TRUE), 
        .groups = "drop"
      )
    
    age_mort <- mort_df |>
      left_join(
        morb_df |>
          group_by(`Age years categorical`) |>
          summarise(pop = sum(pop_total, na.rm = TRUE), .groups = "drop"),
        by = "Age years categorical"
      ) |>
      group_by(`Age years categorical`) |>
      summarise(
        deaths = sum(.data[[death_col]], na.rm = TRUE),
        pop    = mean(pop, na.rm = TRUE), 
        .groups = "drop"
      )
    
    asr_prev <- compute_asr(age_prev, "cases",  "pop", "Age years categorical")
    asr_mort <- compute_asr(age_mort, "deaths", "pop", "Age years categorical")
    
    asr_prev_lo <- age_prev |>
      mutate(ci_lo = poi_ci(cases)$lo) |>
      compute_asr("ci_lo", "pop", "Age years categorical")
    asr_prev_hi <- age_prev |>
      mutate(ci_hi = poi_ci(cases)$hi) |>
      compute_asr("ci_hi", "pop", "Age years categorical")
    
    asr_mort_lo <- age_mort |>
      mutate(ci_lo = poi_ci(deaths)$lo) |>
      compute_asr("ci_lo", "pop", "Age years categorical")
    asr_mort_hi <- age_mort |>
      mutate(ci_hi = poi_ci(deaths)$hi) |>
      compute_asr("ci_hi", "pop", "Age years categorical")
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
    asr_prev = asr_prev,
    asr_mort = asr_mort,
    seroprev = seroprev,
    paf = paf,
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
    cfr_lo = cfr_lo,
    cfr_hi = cfr_hi,
    paf_lo = paf_lo,
    paf_hi = paf_hi,
    daly_rate_lo = daly_rate_lo,
    daly_rate_hi = daly_rate_hi,
    yll_ci_lo = yll_ci$lo,
    yll_ci_hi = yll_ci$hi,
    yll_rate_lo = yll_rate_lo,
    yll_rate_hi = yll_rate_hi,
    yld_ci_lo = yld_ci$lo,
    yld_ci_hi = yld_ci$hi,
    yld_rate_lo = yld_rate_lo,
    yld_rate_hi = yld_rate_hi,
    asr_prev_lo = asr_prev_lo,
    asr_prev_hi = asr_prev_hi,
    asr_mort_lo = asr_mort_lo,
    asr_mort_hi = asr_mort_hi,
    sero_lo = sero_lo,
    sero_hi = sero_hi
  )
}

# Compute summaries for all methods
ommaya_unadj <- compute_ommaya_summary(
  df = ommaya_df,
  case_col = "cases_unadjusted",
  death_col = "deaths_unadjusted",
  yld_col = "yld_unadjusted",
  yll_col = "yll_unadjusted",
  daly_col = "DALYs_unadjusted",
  method_name = "Unadjusted",
  pop_total = ommaya_pop_total,
  rr_value = RR_OMMAYA,
  morb_df = comb_data1,
  mort_df = mortality_data
)

ommaya_m1 <- compute_ommaya_summary(
  df = ommaya_df,
  case_col = "method1_cases",
  death_col = "method1_deaths",
  yld_col = "yld_mtd1",
  yll_col = "yll_method1",
  daly_col = "DALYs_mtd1",
  method_name = "Method 1 (Facility weighting)",
  pop_total = ommaya_pop_total,
  rr_value = RR_OMMAYA,
  morb_df = comb_data1 |> rename(method1_cases = method1_cases),
  mort_df = mortality_data |> rename(method1_deaths = deaths_method1)
)

ommaya_m1b <- compute_ommaya_summary(
  df = ommaya_df,
  case_col = "method1b_cases",
  death_col = "deaths_method1b",
  yld_col = "yld_method1b",
  yll_col = "yll_method1b",
  daly_col = "DALYs_mtd1b",
  method_name = "Method 1b (Level 4-6 reporting rate)",
  pop_total = ommaya_pop_total,
  rr_value = RR_OMMAYA,
  morb_df = comb_data1 |> rename(method1b_cases = method1b_cases),
  mort_df = mortality_data |> rename(deaths_method1b = deaths_method1b)
)

ommaya_m2 <- compute_ommaya_summary(
  df = ommaya_df,
  case_col = "method2_cases",
  death_col = "deaths_method2",
  yld_col = "yld_method2",
  yll_col = "yll_method2",
  daly_col = "DALYs_mtd2",
  method_name = "Method 2 (Catchment population)",
  pop_total = ommaya_pop_total,
  rr_value = RR_OMMAYA,
  morb_df = comb_data1 |> rename(method2_cases = method2_cases),
  mort_df = mortality_data |> rename(deaths_method2 = deaths_method2)
)

ommaya_m3 <- compute_ommaya_summary(
  df = ommaya_df,
  case_col = "method3_cases",
  death_col = "deaths_method3",
  yld_col = "yld_method3",
  yll_col = "yll_method3",
  daly_col = "DALYs_mtd3",
  method_name = "Method 3 (Bed capacity)",
  pop_total = ommaya_pop_total,
  rr_value = RR_OMMAYA,
  morb_df = comb_data1 |> rename(method3_cases = method3_cases),
  mort_df = mortality_data |> rename(deaths_method3 = deaths_method3)
)

ommaya_m5 <- compute_ommaya_summary(
  df = ommaya_df,
  case_col = "method5_cases",
  death_col = "deaths_method5",
  yld_col = "yld_method5",
  yll_col = "yll_method5",
  daly_col = "DALYs_mtd5",
  method_name = "Method 5 (MOH 718 inpatient reporting rate)",
  pop_total = ommaya_pop_total,
  rr_value = RR_OMMAYA,
  morb_df = comb_data1 |> rename(method5_cases = method5_cases),
  mort_df = mortality_data |> rename(deaths_method5 = deaths_method5)
)

extract_ommaya_row <- function(s) {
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

ommaya_summary_rows <- bind_rows(
  extract_ommaya_row(ommaya_unadj) |> mutate(Method = "Unadjusted"),
  extract_ommaya_row(ommaya_m1)    |> mutate(Method = "Method 1 (Facility weighting)"),
  extract_ommaya_row(ommaya_m1b)   |> mutate(Method = "Method 1b (Level 4-6 reporting rate)"),
  extract_ommaya_row(ommaya_m2)    |> mutate(Method = "Method 2 (Catchment population)"),
  extract_ommaya_row(ommaya_m3)    |> mutate(Method = "Method 3 (Bed capacity)"),
  extract_ommaya_row(ommaya_m5)    |> mutate(Method = "Method 5 (MOH 718 inpatient reporting rate)")
) |> dplyr::select(Method, everything())

# =============================================================================
# SECTION 17: EXPORT TO EXCEL
# =============================================================================

cat("\n[Ommaya] Exporting to Excel...\n")

wb <- createWorkbook()

header_style <- createStyle(
  fgFill = "#1A3C5E", fontColour = "#FFFFFF", textDecoration = "bold",
  halign = "center", valign = "center", border = "Bottom",
  borderColour = "#FFFFFF", fontSize = 11, fontName = "Calibri", wrapText = TRUE
)

num_style <- createStyle(numFmt = "0.000", halign = "center",
                         fontName = "Calibri", fontSize = 10)
int_style <- createStyle(numFmt = "#,##0", halign = "center",
                         fontName = "Calibri", fontSize = 10)

write_sheet <- function(wb, sheet_name, data_df) {
  addWorksheet(wb, sheetName = sheet_name, gridLines = FALSE)
  writeDataTable(wb, sheet = sheet_name, x = data_df, startRow = 1,
                 tableStyle = "TableStyleMedium2", headerStyle = header_style,
                 withFilter = TRUE, bandedRows = TRUE)
  num_cols <- grep("prevalence|yld|yll|DALYs|life_expectancy|rate|CFR|Seroprevalence|PAF|ASR",
                   names(data_df), ignore.case = TRUE)
  int_cols <- grep("case|death|method|population|pop_total|Cases|Deaths|YLL|YLD",
                   names(data_df), ignore.case = TRUE)
  n_rows <- nrow(data_df)
  if (length(num_cols) > 0)
    addStyle(wb, sheet_name, num_style,
             rows = seq_len(n_rows) + 1, cols = num_cols, gridExpand = TRUE)
  if (length(int_cols) > 0)
    addStyle(wb, sheet_name, int_style,
             rows = seq_len(n_rows) + 1, cols = int_cols, gridExpand = TRUE)
  setColWidths(wb, sheet_name, cols = seq_along(names(data_df)), widths = "auto")
  freezePane(wb, sheet_name, firstRow = TRUE)
}


## INTERV-2025-12-27-0005

ommaya_df<-ommaya_df|>
  mutate(
    `Intervention No`="INTERV-2025-12-27-0005",
    `Intervention names` ="Ommaya Reservoir Insertion"
  )

national_summary_ommaya<-national_summary_ommaya|>
  mutate(
    `Intervention No`="INTERV-2025-12-27-0005",
    `Intervention names` ="Ommaya Reservoir Insertion"
  )
annual_totals<- annual_totals|>
                  mutate(
                    `Intervention No`="INTERV-2025-12-27-0005",
                    `Intervention names` ="Ommaya Reservoir Insertion"
                  )
  


## Rename columns 
intervention <- tribble(
  ~intervention_name, ~`Intervention No`,
  "Ommaya Reservoir Insertion", "INTERV-2025-12-27-0005"
  
)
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
  
## Save the file as  
write_sheet(wb, "Ommaya BoD (County)", ommaya_df1<-rename_burden(ommaya_df))
write_sheet(wb, "National Summary", national_summary_ommaya1<-rename_burden(national_summary_ommaya))
write_sheet(wb, "Annual Totals", annual_totals1<-rename_burden(annual_totals))
write_sheet(wb,"Summary_by_method",ommaya_summary_rows)

# 15.2 County-level summaries
county_summary <- ommaya_df %>%
  
  group_by(county,Year,disorder_type) %>%
  summarise(
    # Population
    # Use distinct population - take the first value since it's repeated
    population_total = sum(unique(pop_total), na.rm = TRUE),
    Cases = sum(cases_unadjusted, na.rm = TRUE),
    Deaths = sum(deaths_unadjusted, na.rm = TRUE),
    DALYs = round(sum(DALYs_unadjusted, na.rm = TRUE), 2),
    `DALY Rate` = round(safe_div(sum(DALYs, na.rm = TRUE), 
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
method_comparison <-  ommaya_df %>%
  group_by(Year) %>%
  summarise(
    Population = sum(unique(pop_total), na.rm = TRUE),
    morbidity_unadjusted=sum(cases_unadjusted),
    mortality_unadjusted=sum(deaths_unadjusted),
    `DALYs_Unadjusted` = round(sum(DALYs_unadjusted, na.rm = TRUE), 0),
    `DALYs_Method1` = round(sum(DALYs_mtd1, na.rm = TRUE), 0),
    `DALYs_Method2` = round(sum(DALYs_mtd2, na.rm = TRUE), 0),
    `DALYs_Method3` = round(sum(DALYs_mtd3, na.rm = TRUE), 0),
    `DALYs_Method1b` = round(sum(DALYs_mtd1b, na.rm = TRUE), 0),
    `DALYs_Method5` = round(sum(DALYs_mtd5, na.rm = TRUE), 0),
    .groups = "drop"
  )
method_comparison<-method_comparison|>
  dplyr::select( everything()) |>
  crossing(intervention) |>   # This creates the cross product
  arrange(`Intervention No`) |>
  dplyr::select(`Intervention No`, intervention_name, everything())


## rename the column names and save
write_sheet(wb, "Method_Comparison1", method_comparison<-rename_burden(method_comparison))







SUMMARY_SHEET <- "Summary by Method"
addWorksheet(wb, sheetName = SUMMARY_SHEET, gridLines = FALSE)
writeDataTable(wb, sheet = SUMMARY_SHEET, x = ommaya_summary_rows, startRow = 1,
               tableStyle = "TableStyleMedium2", headerStyle = header_style,
               withFilter = TRUE, bandedRows = TRUE)
setColWidths(wb, SUMMARY_SHEET, cols = seq_along(ommaya_summary_rows), widths = "auto")
freezePane(wb, SUMMARY_SHEET, firstRow = TRUE)

addWorksheet(wb, sheetName = "Metadata", gridLines = FALSE)
metadata <- data.frame(
  Item = c(
    "Disease",
    "ICD-11 Codes",
    "Analysis Type",
    "Disability Weight",
    "DW Source",
    "RR for PAF",
    "Methods Applied",
    "Data Source",
    "YLD Formula",
    "YLL Formula",
    "DALYs Formula",
    "ASR Method",
    "CI Method",
    "PAF Method",
    "Seroprevalence Note",
    "Date Generated",
    "R Version",
    "Notes"
  ),
  Details = c(
    "Leptomeningitis & Neurological Disorders (Ommaya Reservoir)",
    "1D01, 1D00, 1D0, NF0A, 8D6, 1B11, XH0324",
    "Burden of Disease — Cases, Prevalence, YLD, YLL, DALYs, CFR, ASR, PAF with 95% CI",
    as.character(DW_OMMAYA),
    "GBD 2019 — Meningitis/Neurological Disorders",
    as.character(RR_OMMAYA),
    paste("M0: Unadjusted | M1: Facility weighting | M2: Catchment population |",
          "M3: Bed capacity | M1b: Level 4-6 reporting rate | M5: MOH 718 inpatient reporting rate"),
    "DHIS2 M&M Tracker only",
    "Prevalence (per 100,000) × Disability Weight (0.194)",
    "Deaths × Remaining Life Expectancy (KNBS life tables)",
    "YLL + YLD",
    "Direct standardisation using population age distribution as standard population",
    "Exact mid-p Poisson: lower=qchisq(0.025,2n)/2; upper=qchisq(0.975,2(n+1))/2",
    paste0("Levin formula: P(RR-1)/[P(RR-1)+1]; RR=", RR_OMMAYA, " (GBD 2019)"),
    "Facility-detected prevalence proportion used as proxy; no serological data available",
    format(Sys.Date(), "%d %B %Y"),
    as.character(getRversion()),
    "Inf/NaN replaced with 0 via safe_div(). Year 2026 excluded. NA gender/age excluded from national summary."
  ),
  stringsAsFactors = FALSE
)

writeDataTable(wb, sheet = "Metadata", x = metadata, startRow = 1,
               tableStyle = "TableStyleLight1", withFilter = FALSE,
               headerStyle = header_style)
setColWidths(wb, "Metadata", cols = 1:2, widths = c(38, 95))
freezePane(wb, "Metadata", firstRow = TRUE)

saveWorkbook(wb, file = OUTPUT_FILE, overwrite = TRUE)
message("\n[Ommaya] ✅ File saved:\n  ", normalizePath(OUTPUT_FILE))

# =============================================================================
# SECTION 18: CONSOLE SUMMARY
# =============================================================================

cat("\n", rep("=", 100), "\n", sep = "")
cat("OMMAYA - LEPTOMENINGITIS & NEUROLOGICAL DISORDERS - BURDEN OF DISEASE SUMMARY\n")
cat(rep("=", 100), "\n\n", sep = "")

cat("📊 KEY FINDINGS:\n\n")
cat("  Disease:         ", DISEASE_LABEL, "\n")
cat("  ICD-11 Codes:    1D01, 1D00, 1D0, NF0A, 8D6, 1B11, XH0324\n")
cat("  Disability Wt:   ", DW_OMMAYA, "\n")
cat("  Total Records:   ", nrow(ommaya), "\n")
cat("  Total Population:", fmt_n(ommaya_pop_total), "\n\n")

cat("📈 ANNUAL AVERAGES (2022-2025):\n\n")
annual_avg <- annual_totals |>
  filter(Year != 2026) |>
  summarise(
    avg_cases = mean(cases_unadjusted, na.rm = TRUE),
    avg_deaths = mean(deaths_unadjusted, na.rm = TRUE),
    avg_dalys = mean(DALYs_unadjusted, na.rm = TRUE)
  )

cat("  Avg Cases/Year:  ", fmt_n(round(annual_avg$avg_cases)), "\n")
cat("  Avg Deaths/Year: ", fmt_n(round(annual_avg$avg_deaths)), "\n")
cat("  Avg DALYs/Year:  ", fmt_n(round(annual_avg$avg_dalys)), "\n\n")

cat("📁 OUTPUT FILES:\n")
cat("  ", normalizePath(OUTPUT_FILE), "\n")
cat("  Sheets included:\n")
cat("    - Ommaya BoD (County)\n")
cat("    - National Summary\n")
cat("    - Annual Totals\n")
cat("    - Summary by Method\n")
cat("    - Metadata\n")

cat("\n✅ Analysis complete!\n")
cat(rep("=", 100), "\n", sep = "")

# =============================================================================
# SECTION 19: OPTIONAL — INTERACTIVE VIEW
# =============================================================================

if (interactive()) {
  View(ommaya_df)
  View(national_summary_ommaya)
  View(annual_totals)
  View(ommaya_summary_rows)
}

# =============================================================================
# END OF SCRIPT — analyses/ommaya.R
# =============================================================================



## Begin Visualizations ==============



# =============================================================================
# SECTION 20 — Ommaya Visualization Block
# INTERV-2025-12-27-0005 | Leptomeningitis & Neurological Disorders (Ommaya)

# Assumes all analysis objects from Sections 1–19 are already in memory.
# =============================================================================

# ── 1. PACKAGE LOADING ────────────────────────────────────────────────────────
suppressPackageStartupMessages({
  for (pkg in c("sf", "ggplot2", "dplyr", "tidyr", "tibble",
                "forcats", "stringr", "patchwork","sf")) {
    if (!requireNamespace(pkg, quietly = TRUE))
      install.packages(pkg, quiet = TRUE)
    library(pkg, character.only = TRUE)
  }
})

dir.create("plots", recursive = TRUE, showWarnings = FALSE)

INTERV_ID    <- "INTERV-2025-12-27-0005"
DISEASE_LABEL <- "Leptomeningitis & Neurological Disorders (Ommaya)"

# ── HELPER: resolve column names cleanly ─────────────────────────────────────
method_config <- list(
  unadjusted = list(case_col  = "case",           daly_col = "DALYs_unadjusted",
                    death_col = "deaths",          label    = "Unadjusted"),
  m1         = list(case_col  = "method1_cases",  daly_col = "DALYs_mtd1",
                    death_col = "method1_deaths",  label    = "Method 1 (Facility weighting)"),
  m1b        = list(case_col  = "method_1b",      daly_col = "DALYs_mtd1b",
                    death_col = "method_level4_6", label    = "Method 1b (Level 4-6)"),
  m2         = list(case_col  = "method2_cases",  daly_col = "DALYs_mtd2",
                    death_col = "method2_deaths",  label    = "Method 2 (Catchment population)"),
  m3         = list(case_col  = "method3_cases",  daly_col = "DALYs_mtd3",
                    death_col = "method3_deaths",  label    = "Method 3 (Bed capacity)"),
  m5         = list(case_col  = "moh718_cases",   daly_col = "DALYs_mtd5",
                    death_col = "moh718_deaths",   label    = "Method 5 (MOH 718 inpatient)")
)
colors_cema<-c( "#27aae1",
                "#fe7501",
                 "#084887",
               "#efca08",
                "#497048",
                "#006d77")
METHOD_PALETTE <- c(
  "Unadjusted"                      = "#27aae1",
  "Method 1 (Facility weighting)"   = "#fe7501",
  "Method 1b (Level 4-6)"           = "#084887",
  "Method 2 (Catchment population)" = "#efca08",
  "Method 3 (Bed capacity)"         = "#497048",
  "Method 5 (MOH 718 inpatient)"    = "#006d77"
)

safe_div <- function(x, y, fill = NA_real_) ifelse(is.na(y) | y == 0, fill, x / y)

YEARS <- 2022:2025

# ── 2. SHAPEFILE ──────────────────────────────────────────────────────────────

ken_shp   <- NULL

county_alias <- c(
  "Nairobi City"    = "Nairobi",
  "Muranga"         = "Murang'a",
  "Tharaka Nithi"   = "Tharaka-Nithi",
  "Taita Taveta"    = "Taita-Taveta",
  "Elgeyo Marakwet" = "Keiyo Marakwet"
)

tryCatch({
  raw_shp <- sf::t_read(
    "https://warehouse.cema.africa/api/v2/gis/shapefile/kenya-county-shapefiles/CKmbjJIQYe0", quiet = TRUE)
  raw_shp <- raw_shp %>%
    dplyr::mutate(
      county = County %>%
        stringr::str_replace_all("-", " ") %>%
        stringr::str_squish() %>%
        stringr::str_trim()
    ) %>%
    dplyr::mutate(county = dplyr::recode(county, !!!county_alias)) %>%
    dplyr::group_by(county) %>%
    dplyr::summarise(geometry = sf::st_union(geometry), .groups = "drop") %>%
    sf::st_as_sf() %>%
    sf::st_make_valid()
  ken_shp <- raw_shp
  message("✓ Kenya shapefile loaded (", nrow(ken_shp), " counties).")
}, error = function(e) {
  message("⚠ Shapefile not found or invalid — map panels will be skipped.\n  ", e$message)
})

# ── INTERNAL PLOT HELPERS ─────────────────────────────────────────────────────
map_theme <- function() {
  theme_void(base_size = 10) +
    theme(
      legend.position  = "right",
      plot.title       = element_text(face = "bold", size = 9),
      plot.subtitle    = element_text(size = 7),
      legend.key.width = unit(0.4, "cm")
    )
}
bar_theme <- function() {
  theme_minimal(base_size = 10) +
    theme(
      axis.text.x      = element_text(angle = 45, hjust = 1, size = 7),
      plot.title       = element_text(face = "bold", size = 9),
      legend.position  = "none"
    )
}

# Build one (bar | map) patchwork panel for a given metric
plot_panel <- function(shp, df_county, year_val, method_label,
                       value_col, cases_col,
                       fill_title  = "Rate per 100k",
                       color_scale = "viridis",
                       title_prefix = "Prevalence") {
  
  df_y <- df_county %>% dplyr::filter(Year == year_val)
  
  p_bar <- ggplot(
    df_y %>% dplyr::arrange(dplyr::desc(.data[[value_col]])),
    aes(
      x    = forcats::fct_reorder(county, .data[[value_col]]),
      y    = .data[[value_col]],
      fill = .data[[value_col]]
    )
  ) +
    geom_col(show.legend = FALSE) +
    scale_fill_viridis_c(option = color_scale) +
    coord_flip() +
    labs(
      title = paste0(method_label, " — ", year_val),
      x     = NULL,
      y     = fill_title
    ) +
    bar_theme()
  
  if (!is.null(shp)) {
    map_df <- shp %>%
      dplyr::left_join(df_y, by = "county")
    
    p_map <- ggplot(map_df) +
      geom_sf(aes(fill = .data[[value_col]]), colour = "white", linewidth = 0.2) +
      scale_fill_viridis_c(
        option   = color_scale,
        na.value = "grey85",
        name     = fill_title
      ) +
      labs(
        title    = paste0(title_prefix, " — ", year_val),
        subtitle = paste0(INTERV_ID, " | ", method_label)
      ) +
      map_theme()
    
    return(p_bar | p_map)
  } else {
    return(p_bar)
  }
}

ggsave_safe <- function(path, plot, width = 12, height = 15, dpi = 300, ...) {
  tryCatch(
    ggsave(path, plot = plot, width = width, height = height, dpi = dpi, ...),
    error = function(e) message("⚠ Could not save ", path, ": ", e$message)
  )
}

saved_files <- character(0)

# ── 3. PYRAMID PLOT ───────────────────────────────────────────────────────────
age_levels<-c(
  '0 - 1','1-4','5-9','10-14',"15-19", "20-24", "25-29", "30-34", "35-39", "40-44", "45-49","50-54",
  "55-59", "60-64", "65-69", "70-74", "75-79",   "80+"
)
pyramid_df <- ommaya_df %>%
  dplyr::filter(Year %in% YEARS) %>%
  dplyr::group_by(Year, gender, `Age years categorical`) %>%
  dplyr::summarise(cases = sum(cases_unadjusted, na.rm = TRUE), .groups = "drop") %>%
  dplyr::mutate(
    cases_plot = dplyr::if_else(
      stringr::str_to_lower(gender) %in% c("male", "m"),
      -cases, cases
    )
  )|>
  mutate(
    `Age years categorical`=factor(
      `Age years categorical`, levels =age_levels ,ordered = TRUE
    )
  )|>na.omit()

p_pyramid <- ggplot(
  pyramid_df|>filter(gender%in%c("male","female")),
  aes(
    x    = `Age years categorical`,
    y    = cases_plot,
    fill = gender
  )
) +
  geom_bar(stat = "identity") +
  coord_flip() +
  facet_wrap(~Year, scales = "free_x") +
  scale_y_continuous(
    labels = function(x) scales::comma(abs(x))
  ) +
  scale_fill_manual(values = c("#fe7501", "#27aae1")) +
  labs(
    title    = paste0(INTERV_ID, " — Ommaya: Distribution of cases by age & gender"),
    subtitle = DISEASE_LABEL,
    x        = "Age group",
    y        = "Cases  (← Male | Female →)",
    fill     = "Gender"
  ) +
  theme_minimal(base_size = 11) +
  theme_minimal(base_size = 12) +
  theme(
    strip.text   = element_text(face = "bold", size = 16),
    axis.title.x = element_text(size = 16, face = "bold"),
    axis.title.y = element_text(size = 16, face = "bold"),
    axis.text.x  = element_text(size = 14),
    axis.text.y  = element_text(size = 14),
    plot.margin  = margin(10, 20, 10, 20, "pt")
  )

f <- "plots/INTERV-2025-12-27-0005_pyramid_overall.png"
ggsave_safe(f, p_pyramid, width = 14, height = 10)
saved_files <- c(saved_files, f)

# ── 4. SUMMARY STATISTICS PANEL ───────────────────────────────────────────────
## A — Age distribution
age_df <- ommaya_df %>%
  dplyr::filter(Year %in% YEARS) %>%
  dplyr::group_by(`Age years categorical`,disorder_type) %>%
  dplyr::summarise(cases = sum(cases_unadjusted, na.rm = TRUE), .groups = "drop")|>
  mutate(
    `Age years categorical`=factor(
      `Age years categorical`,levels = age_levels, ordered = TRUE
    )
  )

pA0 <- ggplot(age_df,  
                      aes(x = `Age years categorical`, y = cases)) +
  geom_col(fill = "#4E79A7") +  
  coord_flip() +  
  scale_y_continuous(labels = scales::comma) +  
  labs(x = "Age group", y = "Cases", 
                title    = paste0(INTERV_ID, " — Distribution of Cases by Age Group"), 
                subtitle = DISEASE_LABEL) +  theme_minimal(base_size = 12) + 
                 theme(    strip.text   = element_text(face = "bold", size = 16), 
                     axis.title.x = element_text(size = 16, face = "bold"),
                     axis.title.y = element_text(size = 16, face = "bold"),
                     axis.text.x  = element_text(size = 14),
                     axis.text.y  = element_text(size = 14),
                     plot.margin  = margin(10, 20, 10, 20, "pt")  )




pA_stacked <- ggplot(age_df,  aes(x = `Age years categorical`, y = cases, fill = disorder_type)) +
  geom_col() +    # stacked by default on a discrete fill  
  coord_flip() + 
  scale_y_continuous(labels = scales::comma) +  
  labs(x = "Age group", y = "Cases",
                title= paste0("Distribution of Cases by Age Group"), 
                
       fill     = "Disorder type"
       ) +  
  theme_minimal(base_size = 12)  +
  theme(
    legend.position ="bottom",
    legend.text = element_text(size = 10),
    strip.text   = element_text(face = "bold", size = 16),
    axis.title.x = element_text(size = 16, face = "bold"),
    axis.title.y = element_text(size = 16, face = "bold"),
    axis.text.x  = element_text(size = 14),
    axis.text.y  = element_text(size = 14),
    plot.margin  = margin(10, 20, 10, 20, "pt")
  )+
  scale_fill_manual(values = colors_cema)

pA<-pA_stacked

pA_unstacked <- ggplot(age_df,  aes(x = `Age years categorical`, y = cases)) +
  geom_bar(stat = 'identity',fill= "#27aae1") +    # stacked by default on a discrete fill  
  coord_flip() + 
  scale_y_continuous(labels = scales::comma) +  
  labs(x = "Age group", y = "Cases",
       title= paste0(INTERV_ID,  " — Distribution of Cases by Age Group"), 
       subtitle = DISEASE_LABEL
       # fill     = "Disorder type"
       ) + 
  facet_wrap(~disorder_type, scales = "free_y",ncol=2)+
  theme_minimal(base_size = 12)  +
  theme(
    strip.text   = element_text(face = "bold", size = 16),
    axis.title.x = element_text(size = 16, face = "bold"),
    axis.title.y = element_text(size = 16, face = "bold"),
    axis.text.x  = element_text(size = 14),
    axis.text.y  = element_text(size = 14),
    plot.margin  = margin(10, 20, 10, 20, "pt")
  )


## B — Gender distribution
gender_levels <- c("male", "female", "intersex")
gender_df <- ommaya_df %>%
  dplyr::filter(Year %in% YEARS) %>%
  dplyr::group_by(gender, disorder_type) %>%
  dplyr::summarise(cases = sum(cases_unadjusted, na.rm = TRUE), .groups = "drop")
gender_df <- gender_df |>
  dplyr::mutate(gender = stringr::str_to_lower(stringr::str_trim(gender))) |>
 
  
  dplyr::mutate(gender = factor(gender, levels = gender_levels))
pB <- ggplot(gender_df|>na.omit(), aes(x = gender, y = cases, fill = gender)) +
  geom_col(show.legend = FALSE) +
  labs(x = "Gender", y = "Cases", 
       title    = paste0("Distribution of Cases by Gender"), 
        ) +  
  theme_minimal(base_size = 12) + 
  theme(    
    legend.position ="bottom",
    legend.text = element_text(size = 14),
    strip.text   = element_text(face = "bold", size = 16), 
            axis.title.x = element_text(size = 16, face = "bold"),
            axis.title.y = element_text(size = 16, face = "bold"),
            axis.text.x  = element_text(size = 14),
            axis.text.y  = element_text(size = 14),
            plot.margin  = margin(10, 20, 10, 20, "pt") 
            )+
  scale_fill_manual(values = colors_cema)

## C — Morbidity by year × method (long form)
morb_long <- ommaya_df %>%
  dplyr::filter(Year %in% YEARS) %>%
  dplyr::group_by(Year,disorder_type) %>%
  dplyr::summarise(
    dplyr::across(c(cases_unadjusted, method1_cases, method1b_cases, method2_cases,
                    method3_cases, method5_cases),
                  ~ sum(.x, na.rm = TRUE)),
    .groups = "drop"
  ) %>%
  tidyr::pivot_longer(-c(Year,disorder_type), names_to = "method_col", values_to = "cases") %>%
  dplyr::mutate(
    label = dplyr::recode(method_col,
                          case          = "Unadjusted",
                          method1_cases = "Method 1 (Facility weighting)",
                          method1b_cases     = "Method 1b (Level 4-6)",
                          method2_cases = "Method 2 (Catchment population)",
                          method3_cases = "Method 3 (Bed capacity)",
                          method5_cases  = "Method 5 (MOH 718 inpatient)"
    )
  )

pC <- ggplot(morb_long,aes(x = factor(Year), y = cases, fill = label)) +
  geom_col(position = "dodge") +
  scale_fill_manual(values = METHOD_PALETTE, name = "Method") +
  scale_y_continuous(labels = scales::comma) +
  labs(title = "C: Morbidity by Year & Method", x = "Year", y = "Cases") +
  theme_minimal(base_size = 9) +

  theme(
    legend.position =" ",
    legend.text = element_text(size = 12),
    
    strip.text   = element_text(face = "bold", size = 16), 
            axis.title.x = element_text(size = 16, face = "bold"),
            axis.title.y = element_text(size = 16, face = "bold"),
            axis.text.x  = element_text(size = 14),
            axis.text.y  = element_text(size = 14),
            plot.margin  = margin(10, 20, 10, 20, "pt") 
  )+
  scale_fill_manual(values = colors_cema)
  

## D — Mortality by year × method
mort_long <- ommaya_df %>%
  dplyr::filter(Year %in% YEARS) %>%
  dplyr::group_by(Year) %>%
  dplyr::summarise(
    dplyr::across(c(deaths_unadjusted, deaths_method1, deaths_method1b,
                    deaths_method2, deaths_method3, deaths_method5),
                  ~ sum(.x, na.rm = TRUE)),
    .groups = "drop"
  ) %>%
  tidyr::pivot_longer(-Year, names_to = "method_col", values_to = "value") %>%
  dplyr::mutate(
    label = dplyr::recode(method_col,
                          deaths_unadjusted          = "Unadjusted",
                          deaths_method1  = "Method 1 (Facility weighting)",
                          deaths_method1b = "Method 1b (Level 4-6 facility weighting)",
                          deaths_method2  = "Method 2 (Catchment population)",
                          deaths_method3  = "Method 3 (Bed capacity)",
                          deaths_method5   = "Method 5 (MOH 718 inpatient)"
    )
  )

pD <- ggplot(mort_long,
                      aes(x = factor(Year), y = value, fill = label)) +
  geom_col(position = "dodge") +
  scale_fill_manual(values = METHOD_PALETTE, name = "Method") +
  scale_y_continuous(labels = scales::comma) +
  labs(title = "D: Mortality by Year & Method", x = "Year", y = "Deaths") +
  theme_minimal(base_size = 9) +
  theme(   
    
    legend.position =" ",
           legend.text = element_text(size = 14),
    
    strip.text   = element_text(face = "bold", size = 16), 
            axis.title.x = element_text(size = 16, face = "bold"),
            axis.title.y = element_text(size = 16, face = "bold"),
            axis.text.x  = element_text(size = 14),
            axis.text.y  = element_text(size = 14),
            plot.margin  = margin(10, 20, 10, 20, "pt") 
  )+
  scale_fill_manual(values = colors_cema)

## E — DALYs by year × method
daly_long <- ommaya_df %>%
  dplyr::filter(Year %in% YEARS) %>%
  dplyr::group_by(Year) %>%
  dplyr::summarise(
    dplyr::across(c(DALYs_unadjusted, DALYs_mtd1, DALYs_mtd1b,
                    DALYs_mtd2, DALYs_mtd3, DALYs_mtd5),
                  ~ sum(.x, na.rm = TRUE)),
    .groups = "drop"
  ) %>%
  tidyr::pivot_longer(-Year, names_to = "method_col", values_to = "value") %>%
  dplyr::mutate(
    label = dplyr::recode(method_col,
                          DALYs_unadjusted = "Unadjusted",
                          DALYs_mtd1       = "Method 1 (Facility weighting)",
                          DALYs_mtd1b      = "Method 1b (Level 4-6)",
                          DALYs_mtd2       = "Method 2 (Catchment population)",
                          DALYs_mtd3       = "Method 3 (Bed capacity)",
                          DALYs_mtd5       = "Method 5 (MOH 718 inpatient)"
    )
  )

pE <- ggplot(daly_long,
                      aes(x = factor(Year), y = value, fill = label)) +
  geom_col(position = "dodge") +
  scale_fill_manual(values = METHOD_PALETTE, name = "Method") +
  scale_y_continuous(labels = scales::comma) +
  labs(title = "E: DALYs by Year & Method", x = "Year", y = "DALYs") +
  theme_minimal(base_size = 9) +
  theme(   
    legend.position ="bottom",
    legend.text = element_text(size =12),
    strip.text   = element_text(face = "bold", size = 16), 
            axis.title.x = element_text(size = 16, face = "bold"),
            axis.title.y = element_text(size = 16, face = "bold"),
            axis.text.x  = element_text(size = 14),
            axis.text.y  = element_text(size = 14),
            plot.margin  = margin(10, 20, 10, 20, "pt"
                                ) 
  )+
  scale_fill_manual(values = colors_cema)

p_summary <- (pB|pA) / (pC | pD | pE) +
  patchwork::plot_annotation(
    title    = paste0(INTERV_ID, "  :Summary Statistics"),
    
    theme    = theme(plot.title = element_text(face = "bold", size = 13))
  )

f <- "plots/INTERV-2025-12-27-0005_summary_statistics.png"
ggsave_safe(f, p_summary, width = 18, height = 14)
saved_files <- c(saved_files, f)

# ── 5. PREVALENCE MAPS + BARPLOTS ───────────────────────────────────────────── ================================
# =============================================================================
# 0. CHECK THAT ken_shp EXISTS
# =============================================================================
library(sf)
ken_shp <- st_read(
  "https://warehouse.cema.africa/api/v2/gis/shapefile/kenya-county-shapefiles/CKmbjJIQYe0"
)

# =============================================================================
# 1. plot_panel function (no transformations)
# =============================================================================
plot_panel <- function(shp, df_county, year_val, method_label, 
                       value_col, fill_title, color_scale = "inferno", 
                       title_prefix = "") {
  
  df_yr <- df_county %>% dplyr::filter(Year == year_val)
  
  shp_data <- shp %>%
    dplyr::left_join(df_yr, by = c("county" = "county"))
  
  if (nrow(df_yr) == 0 || all(is.na(shp_data[[value_col]]))) {
    return(
      ggplot() +
        geom_sf(data = shp, fill = "grey90", color = "white") +
        labs(title = paste(title_prefix, year_val, "- No data"),
             subtitle = method_label) +
        theme_void()
    )
  }
  
  p <- ggplot(shp_data) +
    geom_sf(aes(fill = !!sym(value_col)), color = "white", size = 0.2) +
    scale_fill_viridis_c(option = color_scale, na.value = "grey90", 
                         name = fill_title) +
    labs(title = paste(title_prefix, year_val),
         subtitle = method_label) +
    theme_void() +
    theme(legend.position = "right",
          plot.title = element_text(face = "bold", hjust = 0.5),
          plot.subtitle = element_text(hjust = 0.5))
  
  return(p)
}

# =============================================================================
# 2. Prepare data – only method 1b
# =============================================================================
daly_base <- ommaya_df %>%
  dplyr::filter(Year %in% YEARS) %>%
  dplyr::group_by(county, Year, disorder_type) %>%
  dplyr::summarise(
    pop_total    = sum(pop_total, na.rm = TRUE),
    cases_mtd1b  = sum(method1b_cases, na.rm = TRUE),
    dalys_mtd1b  = sum(DALYs_mtd1b, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(
    prev_mtd1b = as.numeric(cases_mtd1b / pop_total * 100000)
  ) %>%
  mutate(prev_mtd1b = ifelse(is.infinite(prev_mtd1b) | is.nan(prev_mtd1b), 
                             NA_real_, prev_mtd1b))

# Overall (sum over types)
daly_overall <- daly_base %>%
  dplyr::group_by(county, Year) %>%
  dplyr::summarise(
    pop_total    = sum(pop_total, na.rm = TRUE),
    cases_mtd1b  = sum(cases_mtd1b, na.rm = TRUE),
    dalys_mtd1b  = sum(dalys_mtd1b, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(
    prev_mtd1b = as.numeric(cases_mtd1b / pop_total * 100000),
    prev_mtd1b = ifelse(is.infinite(prev_mtd1b) | is.nan(prev_mtd1b), 
                        NA_real_, prev_mtd1b),
    disorder_type = "Overall"
  )

daly_plot_data <- dplyr::bind_rows(daly_base, daly_overall)

# =============================================================================
# 3. Define types to plot
# =============================================================================
types_to_plot <- c(unique(ommaya_df$disorder_type), "Overall")

if (!dir.exists("plots")) dir.create("plots")

# Helper to save safely
ggsave_safe <- function(filename, plot, ...) {
  tryCatch({
    ggsave(filename, plot, ...)
    message("Saved: ", filename)
  }, error = function(e) {
    warning("Could not save ", filename, ": ", e$message)
  })
}

# =============================================================================
# 4. Loop over types and years – generate individual maps + bar plots
# =============================================================================
for (type in types_to_plot) {
  
  df_type <- daly_plot_data %>% dplyr::filter(disorder_type == type)
  
  prev_year_plots <- list()
  daly_year_plots <- list()
  
  for (yr in YEARS) {
    
    # Prevalence map
    p_prev <- plot_panel(
      shp          = ken_shp,
      df_county    = df_type,
      year_val     = yr,
      method_label = "Method 1b",
      value_col    = "prev_mtd1b",
      fill_title   = "Prevalence (per 100k)",
      color_scale  = "viridis",
      title_prefix = paste0(type, " - Prevalence")
    )
    prev_year_plots[[as.character(yr)]] <- p_prev
    ggsave_safe(paste0("plots/", INTERV_ID, "_prev_", type, "_", yr, ".png"), 
                p_prev, width = 12, height = 15)
    
    # DALYs map
    p_daly <- plot_panel(
      shp          = ken_shp,
      df_county    = df_type,
      year_val     = yr,
      method_label = "Method 1b",
      value_col    = "dalys_mtd1b",
      fill_title   = "DALYs",
      color_scale  = "inferno",
      title_prefix = paste0(type, " - DALYs")
    )
    daly_year_plots[[as.character(yr)]] <- p_daly
    ggsave_safe(paste0("plots/", INTERV_ID, "_dalys_", type, "_", yr, ".png"), 
                p_daly, width = 12, height = 15)
    
    # Bar plot: top 20 counties by cases for that year
    cases_yr <- df_type %>%
      dplyr::filter(Year == yr) %>%
      dplyr::group_by(county) %>%
      dplyr::summarise(total_cases = sum(cases_mtd1b, na.rm = TRUE), .groups = "drop") %>%
      dplyr::arrange(desc(total_cases)) %>%
      dplyr::slice_max(total_cases, n = 20)
    
    p_bar <- ggplot(cases_yr, aes(x = reorder(county, total_cases), y = total_cases)) +
      geom_col(fill = "steelblue") +
      coord_flip() +
      labs(title = paste0(type, " — Cases (Method 1b) — ", yr),
           x = "County", y = "Total Cases") +
      theme_minimal() +
      theme(axis.text.y = element_text(size = 8))
    
    ggsave_safe(paste0("plots/", INTERV_ID, "_cases_", type, "_", yr, ".png"), 
                p_bar, width = 10, height = 12)
  }
  
  # Combined panels (all years)
  comb_prev <- patchwork::wrap_plots(prev_year_plots, ncol = 2) +
    patchwork::plot_annotation(
      title    = paste0(INTERV_ID, " — ", type, ": Prevalence (Method 1b) — All Years"),
      subtitle = DISEASE_LABEL
    )
  ggsave_safe(paste0("plots/", INTERV_ID, "_prev_", type, "_all_years.png"), 
              comb_prev, width = 22, height = 28)
  
  comb_daly <- patchwork::wrap_plots(daly_year_plots, ncol = 2) +
    patchwork::plot_annotation(
      title    = paste0(INTERV_ID, " — ", type, ": DALYs (Method 1b) — All Years"),
      subtitle = DISEASE_LABEL
    )
  ggsave_safe(paste0("plots/", INTERV_ID, "_dalys_", type, "_all_years.png"), 
              comb_daly, width = 22, height = 28)
}

# =============================================================================
# 5. Overall maps (summed over all years) for each type
# =============================================================================
for (type in types_to_plot) {
  
  df_overall <- daly_plot_data %>%
    dplyr::filter(disorder_type == type) %>%
    dplyr::group_by(county) %>%
    dplyr::summarise(
      total_cases  = sum(cases_mtd1b, na.rm = TRUE),
      total_dalys  = sum(dalys_mtd1b, na.rm = TRUE),
      total_pop    = sum(pop_total, na.rm = TRUE),
      .groups = "drop"
    ) %>%
    mutate(
      prev_overall = as.numeric(total_cases / total_pop * 100000),
      prev_overall = ifelse(is.infinite(prev_overall) | is.nan(prev_overall), 
                            NA_real_, prev_overall),
      Year = "All Years"
    )
  
  # Prevalence overall map
  p_prev_overall <- plot_panel(
    shp          = ken_shp,
    df_county    = df_overall,
    year_val     = "All Years",
    method_label = "Method 1b (Total)",
    value_col    = "prev_overall",
    fill_title   = "Prevalence (per 100k)",
    color_scale  = "viridis",
    title_prefix = paste0(type, " - Overall Prevalence")
  )
  ggsave_safe(paste0("plots/", INTERV_ID, "_prev_overall_", type, ".png"), 
              p_prev_overall, width = 12, height = 15)
  
  # DALYs overall map
  p_daly_overall <- plot_panel(
    shp          = ken_shp,
    df_county    = df_overall,
    year_val     = "All Years",
    method_label = "Method 1b (Total)",
    value_col    = "total_dalys",
    fill_title   = "DALYs",
    color_scale  = "inferno",
    title_prefix = paste0(type, " - Overall DALYs")
  )
  ggsave_safe(paste0("plots/", INTERV_ID, "_dalys_overall_", type, ".png"), 
              p_daly_overall, width = 12, height = 15)
}

message("All plots generated successfully. Check the 'plots' folder.")

### ======================================================================================

# ── 7. NATIONAL TREND LINES ───────────────────────────────────────────────────
if (exists("national_summary_ommaya") && nrow(national_summary_ommaya) > 0) {
  
  # Prevalence trend — expects columns Year + prevalence_* or build from totals
  nat_prev <- ommaya_df %>%
    dplyr::filter(Year %in% YEARS) %>%
    dplyr::group_by(Year) %>%
    dplyr::summarise(
      pop_total     = sum(pop_total,      na.rm = TRUE),
      case          = sum(case,           na.rm = TRUE),
      method1_cases = sum(method1_cases,  na.rm = TRUE),
      method_1b     = sum(method_1b,      na.rm = TRUE),
      method2_cases = sum(method2_cases,  na.rm = TRUE),
      method3_cases = sum(method3_cases,  na.rm = TRUE),
      moh718_cases  = sum(moh718_cases,   na.rm = TRUE),
      .groups = "drop"
    ) %>%
    dplyr::mutate(
      Unadjusted                      = safe_div(case,          pop_total, 0) * 1e5,
      `Method 1 (Facility weighting)` = safe_div(method1_cases, pop_total, 0) * 1e5,
      `Method 1b (Level 4-6)`         = safe_div(method_1b,     pop_total, 0) * 1e5,
      `Method 2 (Catchment population)` = safe_div(method2_cases, pop_total, 0) * 1e5,
      `Method 3 (Bed capacity)`        = safe_div(method3_cases, pop_total, 0) * 1e5,
      `Method 5 (MOH 718 inpatient)`   = safe_div(moh718_cases,  pop_total, 0) * 1e5
    ) %>%
    tidyr::pivot_longer(
      cols      = c(Unadjusted, starts_with("Method")),
      names_to  = "Method",
      values_to = "Prevalence_per_100k"
    )
  
  p_trend_prev <- ggplot(
    nat_prev,
    aes(x = Year, y = Prevalence_per_100k, colour = Method, group = Method)
  ) +
    geom_line(linewidth = 1) +
    geom_point(size = 2.5) +
    scale_colour_manual(values = METHOD_PALETTE) +
    scale_x_continuous(breaks = YEARS) +
    labs(
      title    = paste0(INTERV_ID, " — Ommaya: National Prevalence Trend (per 100k)"),
      subtitle = DISEASE_LABEL,
      x        = "Year", y = "Prevalence per 100,000", colour = "Method"
    ) +
    theme_minimal(base_size = 12) +
    theme(legend.position = "bottom")
  
  f <- paste0("plots/", INTERV_ID, "_national_prevalence_trend.png")
  ggsave_safe(f, p_trend_prev, width = 12, height = 7)
  saved_files <- c(saved_files, f)
  
  # DALYs trend
  nat_daly <- ommaya_df %>%
    dplyr::filter(Year %in% YEARS) %>%
    dplyr::group_by(Year) %>%
    dplyr::summarise(
      Unadjusted                        = sum(DALYs_unadjusted, na.rm = TRUE),
      `Method 1 (Facility weighting)`   = sum(DALYs_mtd1,       na.rm = TRUE),
      `Method 1b (Level 4-6)`           = sum(DALYs_mtd1b,      na.rm = TRUE),
      `Method 2 (Catchment population)` = sum(DALYs_mtd2,       na.rm = TRUE),
      `Method 3 (Bed capacity)`         = sum(DALYs_mtd3,       na.rm = TRUE),
      `Method 5 (MOH 718 inpatient)`    = sum(DALYs_mtd5,       na.rm = TRUE),
      .groups = "drop"
    ) %>%
    tidyr::pivot_longer(-Year, names_to = "Method", values_to = "DALYs")
  
  p_trend_daly <- ggplot(
    nat_daly,
    aes(x = Year, y = DALYs, colour = Method, group = Method)
  ) +
    geom_line(linewidth = 1) +
    geom_point(size = 2.5) +
    scale_colour_manual(values = METHOD_PALETTE) +
    scale_x_continuous(breaks = YEARS) +
    scale_y_continuous(labels = scales::comma) +
    labs(
      title    = paste0(INTERV_ID, " — Ommaya: National DALYs Trend"),
      subtitle = DISEASE_LABEL,
      x        = "Year", y = "DALYs", colour = "Method"
    ) +
    theme_minimal(base_size = 12) +
    theme(legend.position = "bottom")
  
  f <- paste0("plots/", INTERV_ID, "_national_dalys_trend.png")
  ggsave_safe(f, p_trend_daly, width = 12, height = 7)
  saved_files <- c(saved_files, f)
  
} else {
  message("⚠ national_summary_ommaya not found — skipping national trend plots.")
}

# ── 8. SAVED FILES MANIFEST ───────────────────────────────────────────────────
cat("\n", strrep("=", 72), "\n", sep = "")
cat("INTERV-2025-12-27-0005  |  Ommaya Visualization Block — Files Saved\n")
cat(strrep("=", 72), "\n")
for (fp in saved_files) {
  exists_flag <- if (file.exists(fp)) "✓" else "✗ (save failed)"
  cat(sprintf("  %s  %s\n", exists_flag, fp))
}
cat(strrep("-", 72), "\n")
cat(sprintf("  Total: %d file(s) targeted.\n", length(saved_files)))
cat(strrep("=", 72), "\n\n")

