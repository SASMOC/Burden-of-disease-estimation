
# la03.4 Chiari II malformation
# =============================================================================
# analyses/la03.4_chiari_II.R — Chiari II malformation Burden of Disease
# -----------------------------------------------------------------------------
# Disease       : Disorders related to length of gestation & fetal growth
# ICD-11 Code   : la03.4, Chiari II malformation
# Disability Wt : 0.079 (GBD 2019 — preterm birth complications)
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

# Now we have: dfs_df, population, weightings, moh_718_rate, pop_lookup,
#              facilities_df, icd_11, and all helper functions
# (safe_div, fix_county_names, fix_age_groups, aggregate_by_strata,
#  check_no_inf_nan, STRATA_KEYS, POP_KEYS).

# =============================================================================
# SECTION 1: DISEASE-SPECIFIC CONSTANTS
# =============================================================================

DISEASE_CODE  <- "la03"
DISEASE_LABEL <- "Chiari II malformation"
DW_la03       <- 0.067
OUTPUT_DIR  <- "Outputs"
OUTPUT_FILE <- file.path(
  OUTPUT_DIR,
  paste0("la03chiari_ii_malformation_", format(Sys.Date(), "%Y%m%d"), ".xlsx")
)

if (!dir.exists(OUTPUT_DIR)) dir.create(OUTPUT_DIR, recursive = TRUE)

# =============================================================================
# SECTION 2: FILTER la03 RECORDS
# =============================================================================

cat("\n[la] Filtering la03 records from cleaned dataset...\n")

la03 <- dfs_df |>
  filter(grepl(DISEASE_CODE, Final_Code, ignore.case = TRUE)) |>
  mutate(`Organisation unit code` = as.character(`Organisation unit code`)) |>
  left_join(facilities_df, by = c("Organisation unit code" = "code")) |>
  mutate(
    `Age years categorical` = fix_age_groups(`Age years categorical`),
    county                  = fix_county_names(county)
  )

cat("[la03] Records found:", nrow(la03), "\n")

# =============================================================================
# SECTION 3: AGGREGATE TO STRATA
# =============================================================================

la03_strata <- aggregate_by_strata(la03)

cat("[la03] Strata rows:", nrow(la03_strata), "\n")

# =============================================================================
# SECTION 4: METHOD 1 — Facility-Level Weighting
# =============================================================================

cat("[la03] Method 1 — facility weighting...\n")

mtd1 <- la03_strata |>
  left_join(
    weightings |> dplyr::select(county, `Keph level`, weights_by_facility),
    by = c("county", "keph_level_name" = "Keph level")
  ) |>
  mutate(
    cases_weighted = round(safe_div(cases, weights_by_facility), 0)
  ) |>
  group_by(county, gender, `Age years categorical`, Year,
           `M&MCCoD  Reporting Mode`) |>
  summarise(
    cases_total           = sum(cases,         na.rm = TRUE),
    estimated_cases_total = sum(cases_weighted, na.rm = TRUE),
    .groups = "drop"
  ) |>
  left_join(pop_lookup, by = POP_KEYS)

# =============================================================================
# SECTION 5: METHOD 2 — Catchment Population Weighting
# =============================================================================

cat("[la03] Method 2 — catchment population...\n")

mtd2 <- la03_strata |>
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
           `M&MCCoD  Reporting Mode`) |>
  summarise(
    cases_total           = sum(cases,         na.rm = TRUE),
    estimated_cases_total = sum(cases_weighted, na.rm = TRUE),
    .groups = "drop"
  ) |>
  left_join(pop_lookup, by = POP_KEYS)

# =============================================================================
# SECTION 6: METHOD 3 — Bed Capacity Weighting
# =============================================================================

cat("[la03] Method 3 — bed capacity...\n")

mtd3 <- la03_strata |>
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
           `M&MCCoD  Reporting Mode`) |>
  summarise(
    cases_total           = sum(cases,         na.rm = TRUE),
    estimated_cases_total = sum(cases_weighted, na.rm = TRUE),
    .groups = "drop"
  ) |>
  left_join(pop_lookup, by = POP_KEYS)

# =============================================================================
# SECTION 7: METHOD 1b — Level 4-6 Reporting Rate
# =============================================================================

cat("[la03] Method 1b — Level 4-6 facilities...\n")

mtd1b <- la03_strata |>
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
           `M&MCCoD  Reporting Mode`) |>
  summarise(
    cases_total           = sum(cases,         na.rm = TRUE),
    estimated_cases_total = sum(cases_weighted, na.rm = TRUE),
    .groups = "drop"
  ) |>
  left_join(pop_lookup, by = POP_KEYS) |>
  rename(level4_level6_method = estimated_cases_total)

# =============================================================================
# SECTION 8: METHOD 5 — MOH 718 Reporting Rate
# =============================================================================

cat("[la03] Method 5 — MOH 718 reporting rate...\n")

mtd5 <- la03_strata |>
  left_join(moh_718_rate, by = c("Year" = "year", "county")) |>
  mutate(
    cases_weighted = round(safe_div(cases, rate1 / 100), 0)
  ) |>
  group_by(county, gender, `Age years categorical`, Year,
           `M&MCCoD  Reporting Mode`) |>
  summarise(
    cases_total           = sum(cases,         na.rm = TRUE),
    estimated_cases_total = sum(cases_weighted, na.rm = TRUE),
    .groups = "drop"
  ) |>
  left_join(pop_lookup, by = POP_KEYS) |>
  rename(MOH_718_reporting_rate = estimated_cases_total)

# =============================================================================
# SECTION 9: COMBINE ALL METHODS
# =============================================================================

cat("[la03] Combining all methods...\n")

comb_data <- mtd1 |>
  left_join(
    mtd2 |> dplyr::select(-cases_total, -pop) |>
      rename(mtd2 = estimated_cases_total),
    by = STRATA_KEYS
  ) |>
  left_join(
    mtd3 |> dplyr::select(-cases_total, -pop) |>
      rename(mtd3 = estimated_cases_total),
    by = STRATA_KEYS
  ) |>
  left_join(
    mtd1b |> dplyr::select(-cases_total, -pop),
    by = STRATA_KEYS
  ) |>
  left_join(
    mtd5 |> dplyr::select(-cases_total, -pop),
    by = STRATA_KEYS
  )

message("\n=== la03 Annual Case Totals by Method ===")
comb_data |>
  group_by(Year) |>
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
# SECTION 10: MORBIDITY — PREVALENCE & YLD
# =============================================================================

cat("[la03] Computing prevalence and YLD...\n")

comb_data1 <- comb_data |>
  filter(`M&MCCoD  Reporting Mode` == "Morbidity") |>
  group_by(county, Year, gender, `Age years categorical`) |>
  summarise(
    pop_total     = sum(pop,                   na.rm = TRUE),
    case          = sum(cases_total,           na.rm = TRUE),
    method1_cases = sum(estimated_cases_total, na.rm = TRUE),
    method2_cases = sum(mtd2,                  na.rm = TRUE),
    method3_cases = sum(mtd3,                  na.rm = TRUE),
    method_1b     = sum(level4_level6_method,  na.rm = TRUE),
    moh718_cases  = sum(MOH_718_reporting_rate, na.rm = TRUE),
    .groups = "drop"
  ) |>
  mutate(
    # Prevalence per 100,000 — safe_div guards against zero/missing population
    prevalence_la03     = round(safe_div(case,          pop_total) * 1e5, 3),
    prevalence_method1  = round(safe_div(method1_cases, pop_total) * 1e5, 3),
    prevalence_method2  = round(safe_div(method2_cases, pop_total) * 1e5, 3),
    prevalence_method3  = round(safe_div(method3_cases, pop_total) * 1e5, 3),
    prevalence_method1b = round(safe_div(method_1b,     pop_total) * 1e5, 3),
    prevalence_moh718   = round(safe_div(moh718_cases,  pop_total) * 1e5, 3),
    
    # YLD = prevalence × disability weight (DW = 0.079)
    yld_la03        = prevalence_la03     * DW_la03,
    yld_mtd1        = prevalence_method1  * DW_la03,
    yld_mtd1_b      = prevalence_method1b * DW_la03,
    yld_mtd2        = prevalence_method2  * DW_la03,
    yld_mtd3        = prevalence_method3  * DW_la03,
    yld_mtd5_moh718 = prevalence_moh718   * DW_la03
  )

# =============================================================================
# SECTION 11: MORTALITY — YLL
# =============================================================================

cat("[la03] Computing YLL...\n")

comb_data2 <- comb_data |>
  filter(`M&MCCoD  Reporting Mode` == "Mortality") |>
  group_by(county, Year, gender, `Age years categorical`) |>
  summarise(
    deaths          = sum(cases_total,            na.rm = TRUE),
    method1_deaths  = sum(estimated_cases_total,  na.rm = TRUE),
    method2_deaths  = sum(mtd2,                   na.rm = TRUE),
    method3_deaths  = sum(mtd3,                   na.rm = TRUE),
    method_level4_6 = sum(level4_level6_method,   na.rm = TRUE),
    moh718_deaths   = sum(MOH_718_reporting_rate, na.rm = TRUE),
    .groups = "drop"
  ) |>
  left_join(
    population,
    by = c("county",
           "gender"                = "sex",
           "Age years categorical" = "age_group",
           "Year"                  = "year_le")
  ) |>
  mutate(
    yll          = deaths          * life_expectancy,
    yll_method1  = method1_deaths  * life_expectancy,
    yll_method1b = method_level4_6 * life_expectancy,
    yll_method2  = method2_deaths  * life_expectancy,
    yll_method3  = method3_deaths  * life_expectancy,
    yll_method5  = moh718_deaths   * life_expectancy
  )

# =============================================================================
# SECTION 12: BUILD la03_df — DALYs
# =============================================================================

cat("[la03] Building la03_df with DALYs...\n")

la03_df_complete <- comb_data1 |>
  left_join(
    comb_data2,
    by = c("county", "Year", "gender", "Age years categorical")
  ) |>
  mutate(
    # Replace any NA from missing join keys with 0 before DALY computation
    across(
      c(yll, yll_method1, yll_method1b, yll_method2, yll_method3, yll_method5,
        yld_la03, yld_mtd1, yld_mtd1_b, yld_mtd2, yld_mtd3, yld_mtd5_moh718),
      ~ replace_na(.x, 0)
    ),
    
    # DALYs = YLL + YLD
    DALYs_unadjusted = yll          + yld_la03,
    DALYs_mtd1       = yll_method1  + yld_mtd1,
    DALYs_mtd1b      = yll_method1b + yld_mtd1_b,
    DALYs_mtd2       = yll_method2  + yld_mtd2,
    DALYs_mtd3       = yll_method3  + yld_mtd3,
    DALYs_mtd5       = yll_method5  + yld_mtd5_moh718
  ) |>
  filter(Year != 2026)

# Validation
check_no_inf_nan(la03_df_complete, label = "la03_df")
message("[la03] la03_df rows: ", nrow(la03_df_complete))


#### =============================================


# -----------------------------------------------------------------------------
# 13. SUMMARY STATISTICS WITH 95% CI AND RATE-BASED DALYs
# -----------------------------------------------------------------------------

cat("\n[14] Computing summary statistics with 95% CI and rate-based DALYs...\n")

# Get total population
total_population <- la03_df_complete %>%
  pull(pop_total) %>%
  sum(na.rm = TRUE)

#' Compute comprehensive summary for a method with rate-based DALYs

compute_method_summary <- function(data, 
                                   case_col, death_col, 
                                   yld_col, yll_col, 
                                   daly_col, daly_rate_col, 
                                   method_name)  {
  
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
  compute_method_summary(la03_df_complete, 
                         "cases", "deaths",
                         "yld_unadjusted", "yll_unadjusted", 
                         "dalys_unadjusted", "daly_rate_unadjusted", 
                         "Unadjusted"),
  compute_method_summary(la03_df_complete, 
                         "method1_cases", "deaths_method1",
                         "yld_method1", "yll_method1", 
                         "dalys_method1", "daly_rate_method1", 
                         "Method 1 (Facility)"),
  compute_method_summary(la03_df_complete, 
                         "method2_cases", "deaths_method2",
                         "yld_method2", "yll_method2", 
                         "dalys_method2", "daly_rate_method2", 
                         "Method 2 (Catchment)"),
  compute_method_summary(la03_df_complete, 
                         "method3_cases", "deaths_method3",
                         "yld_method3", "yll_method3", 
                         "dalys_method3", "daly_rate_method3", 
                         "Method 3 (Bed Capacity)"),
  compute_method_summary(la03_df_complete, 
                         "method1b_cases", "deaths_method1b",
                         "yld_mtd1_b", "yll_method1b", 
                         "DALYs_mtd1b",
                         "Method 1b (Level 4-6)"),
  compute_method_summary(la03_df_complete, 
                         "moh718_cases", "moh718_deaths",
                         "yld_mtd5_moh718", "yll_mtd5", 
                         "DALYs_mtd5", 
                         "Method 5 (MOH 718)")
)

# -----------------------------------------------------------------------------
# 14. AGE-STANDARDIZED RATES
# -----------------------------------------------------------------------------

cat("\n[15] Computing age-standardized rates...\n")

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
  Unadjusted = compute_asr_all_methods(la03_df_complete, 
                                       "cases_unadjusted", "deaths_unadjusted", 
                                       "population_total"),
  Method1 = compute_asr_all_methods(la03_df_complete, 
                                    "method1_cases", "deaths_method1", 
                                    "population_total"),
  Method2 = compute_asr_all_methods(la03_df_complete, 
                                    "method2_cases", "deaths_method2", 
                                    "population_total"),
  Method3 = compute_asr_all_methods(la03_df_complete, 
                                    "method3_cases", "deaths_method3", 
                                    "population_total"),
  Method1b = compute_asr_all_methods(la03_df_complete, 
                                     "method1b_cases", "deaths_method1b", 
                                     "population_total"),
  Method5 = compute_asr_all_methods(la03_df_complete, 
                                    "method5_cases", "deaths_method5", 
                                    "population_total")
)

# Format ASR results
asr_summary <- tibble(
  Method = names(asr_results),
  `ASR Prevalence` = map_dbl(asr_results, ~ .x$asr_cases),
  `ASR Mortality` = map_dbl(asr_results, ~ .x$asr_deaths)
)

# -----------------------------------------------------------------------------
# 15. RATE-BASED DALY SUMMARY
# -----------------------------------------------------------------------------

cat("\n[16] Creating rate-based DALY summary...\n")

rate_daly_summary <- la03_df_complete %>%
  group_by(Year) %>%
  summarise(
    Population = sum(population_total, na.rm = TRUE),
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


la03_df_complete<- la03_df_complete|>
  mutate(
    `Intervention No`="INTERV-NRFH-2026-04-0013"
  )
national_summary<-national_summary|>
  mutate(
    `Intervention No`="INTERV-NRFH-2026-04-0013"
  )
annual_totals<-annual_totals|>
  mutate(
    `Intervention No`="INTERV-NRFH-2026-04-0013"
  )
summary_by_method<-summary_by_method|>
  mutate(
    `Intervention No`="INTERV-NRFH-2026-04-0013"
  ) 
asr_summary<-asr_summary|>
  mutate(
    
  )
rate_daly_summary<-rate_daly_summary|>
  mutate(
    `Intervention No`="INTERV-NRFH-2026-04-0013"
  )

icd_category_summary<-icd_category_summary|>
  mutate(
    `Intervention No`="INTERV-NRFH-2026-04-0013"
  )
# 16.1 Main results
write_sheet(wb, "High_Risk_ANC", la03_df_complete)
write_sheet(wb, "National_Summary", national_summary)
write_sheet(wb, "Annual_Totals", annual_totals)
write_sheet(wb, "Summary_by_Method", summary_by_method)
write_sheet(wb, "ASR_Summary", asr_summary)
write_sheet(wb, "Rate_DALY_Summary", rate_daly_summary)

# 16.2 ICD category-specific results
write_sheet(wb, "ICD_Category_Summary", icd_category_summary)

# 16.3 County-level summaries
county_summary <- la03_df_complete %>%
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
  arrange(desc(DALYs))|>
  mutate(
    `Intervention No`="INTERV-NRFH-2026-04-0013"
  )

write_sheet(wb, "County_Summary", county_summary)

# 16.4 Method comparison with rates
method_comparison <- la03_df_complete %>%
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
  mutate(
    `Intervention No`="INTERV-NRFH-2026-04-0013"
  )

write_sheet(wb, "Method_Comparison", method_comparison)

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
cat("High-Risk Antenatal Mothers - Level 6 Facilities Package - BURDEN OF DISEASE - FINAL SUMMARY\n")
cat(rep("=", 100), "\n\n", sep = "")

# Key findings
cat("📊 KEY FINDINGS:\n")
cat("  Disease:", DISEASE_CONFIG$label, "\n")
cat("  ICD-11:", DISEASE_CONFIG$icd11, "\n")
cat("  Disability Weight:", DISEASE_CONFIG$dw, "\n")
cat("  Total Records:", nrow(la03_df_raw), "\n")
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
cat("    ✓ la03_df_Complete - Full dataset with rates\n")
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
  View(la03_df_complete)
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
#                      paste0("la03_df_Workspace_", OUTPUT_CONFIG$date_stamp, ".RData")))

# =============================================================================
# END OF ANALYSIS - la03_df BURDEN OF DISEASE
# ============




##### =================================================






# =============================================================================
# SECTION 13: NATIONAL SUMMARY
# =============================================================================

cat("[la03] Building national summary...\n")

national_summary_la03 <- la03_df |>
  filter(!is.na(gender), !is.na(`Age years categorical`)) |>
  group_by(Year, gender, `Age years categorical`) |>
  summarise(
    # --- Population ---
    population_total      = sum(pop_total,         na.rm = TRUE),
    
    # --- Morbidity (cases) ---
    cases_unadjusted      = sum(case,              na.rm = TRUE),
    method1_cases         = sum(method1_cases,     na.rm = TRUE),
    method2_cases         = sum(method2_cases,     na.rm = TRUE),
    method3_cases         = sum(method3_cases,     na.rm = TRUE),
    method1b_cases        = sum(method_1b,         na.rm = TRUE),
    moh718_cases          = sum(moh718_cases,      na.rm = TRUE),
    
    # --- Prevalence per 100,000 (recomputed at national level) ---
    prevalence_unadjusted = round(safe_div(cases_unadjusted, population_total) * 1e5, 3),
    prevalence_method1    = round(safe_div(method1_cases,    population_total) * 1e5, 3),
    prevalence_method2    = round(safe_div(method2_cases,    population_total) * 1e5, 3),
    prevalence_method3    = round(safe_div(method3_cases,    population_total) * 1e5, 3),
    prevalence_method1b   = round(safe_div(method1b_cases,   population_total) * 1e5, 3),
    prevalence_moh718     = round(safe_div(moh718_cases,     population_total) * 1e5, 3),
    
    # --- YLD ---
    yld_unadjusted = sum(yld_la03,        na.rm = TRUE),
    yld_method1    = sum(yld_mtd1,        na.rm = TRUE),
    yld_method1b   = sum(yld_mtd1_b,      na.rm = TRUE),
    yld_method2    = sum(yld_mtd2,        na.rm = TRUE),
    yld_method3    = sum(yld_mtd3,        na.rm = TRUE),
    yld_moh718     = sum(yld_mtd5_moh718, na.rm = TRUE),
    
    # --- Mortality (deaths) ---
    deaths_unadjusted = sum(deaths,           na.rm = TRUE),
    method1_deaths    = sum(method1_deaths,   na.rm = TRUE),
    method2_deaths    = sum(method2_deaths,   na.rm = TRUE),
    method3_deaths    = sum(method3_deaths,   na.rm = TRUE),
    method1b_deaths   = sum(method_level4_6,  na.rm = TRUE),
    moh718_deaths     = sum(moh718_deaths,    na.rm = TRUE),
    
    # --- YLL ---
    yll_unadjusted = sum(yll,          na.rm = TRUE),
    yll_method1    = sum(yll_method1,  na.rm = TRUE),
    yll_method1b   = sum(yll_method1b, na.rm = TRUE),
    yll_method2    = sum(yll_method2,  na.rm = TRUE),
    yll_method3    = sum(yll_method3,  na.rm = TRUE),
    yll_moh718     = sum(yll_method5,  na.rm = TRUE),
    
    # --- DALYs ---
    DALYs_unadjusted = sum(DALYs_unadjusted, na.rm = TRUE),
    DALYs_method1    = sum(DALYs_mtd1,       na.rm = TRUE),
    DALYs_method1b   = sum(DALYs_mtd1b,      na.rm = TRUE),
    DALYs_method2    = sum(DALYs_mtd2,       na.rm = TRUE),
    DALYs_method3    = sum(DALYs_mtd3,       na.rm = TRUE),
    DALYs_moh718     = sum(DALYs_mtd5,       na.rm = TRUE),
    
    .groups = "drop"
  )

check_no_inf_nan(national_summary_la03, label = "national_summary_la03")

# =============================================================================
# SECTION 14: ANNUAL TOTALS (QUICK VIEW)
# =============================================================================

annual_totals <- national_summary_la03 |>
  group_by(Year) |>
  reframe(
    population        = sum(population_total),
    cases_unadjusted  = sum(cases_unadjusted),
    deaths_unadjusted = sum(deaths_unadjusted),
    DALYs_unadjusted  = round(sum(DALYs_unadjusted), 2),
    DALYs_method1     = round(sum(DALYs_method1),    2),
    DALYs_method1b    = round(sum(DALYs_method1b),   2),
    DALYs_method2     = round(sum(DALYs_method2),    2),
    DALYs_method3     = round(sum(DALYs_method3),    2),
    DALYs_moh718      = round(sum(DALYs_moh718),     2)
  )

message("\n=== la03 Annual Totals ===")
print(annual_totals)

# =============================================================================
# SECTION 15: EXPORT TO EXCEL
# =============================================================================

cat("\n[la03] Exporting to Excel...\n")

wb <- createWorkbook()

# --- Shared styles -----------------------------------------------------------
header_style <- createStyle(
  fgFill         = "#1A3C5E",
  fontColour     = "#FFFFFF",
  textDecoration = "bold",
  halign         = "center",
  valign         = "center",
  border         = "Bottom",
  borderColour   = "#FFFFFF",
  fontSize       = 11,
  fontName       = "Calibri",
  wrapText       = TRUE
)

num_style <- createStyle(
  numFmt = "0.000", halign = "center",
  fontName = "Calibri", fontSize = 10
)

int_style <- createStyle(
  numFmt = "#,##0", halign = "center",
  fontName = "Calibri", fontSize = 10
)

# Helper: write a formatted sheet
write_sheet <- function(wb, sheet_name, data_df) {
  
  addWorksheet(wb, sheetName = sheet_name, gridLines = FALSE)
  
  writeDataTable(
    wb          = wb,
    sheet       = sheet_name,
    x           = data_df,
    startRow    = 1,
    startCol    = 1,
    tableStyle  = "TableStyleMedium2",
    headerStyle = header_style,
    withFilter  = TRUE,
    bandedRows  = TRUE
  )
  
  num_cols <- grep(
    "prevalence|yld|yll|DALYs|life_expectancy|rate",
    names(data_df), ignore.case = TRUE
  )
  int_cols <- grep(
    "case|death|method|population|pop_total",
    names(data_df), ignore.case = TRUE
  )
  
  n_rows <- nrow(data_df)
  
  if (length(num_cols) > 0) {
    addStyle(wb, sheet = sheet_name, style = num_style,
             rows = seq_len(n_rows) + 1, cols = num_cols, gridExpand = TRUE)
  }
  if (length(int_cols) > 0) {
    addStyle(wb, sheet = sheet_name, style = int_style,
             rows = seq_len(n_rows) + 1, cols = int_cols, gridExpand = TRUE)
  }
  
  setColWidths(wb, sheet = sheet_name,
               cols = seq_along(names(data_df)), widths = "auto")
  freezePane(wb, sheet = sheet_name, firstRow = TRUE)
  
  invisible(wb)
}

# --- Sheets ------------------------------------------------------------------
write_sheet(wb, "la03 BoD (County)", la03_df)
write_sheet(wb, "National Summary",   national_summary_la03)
write_sheet(wb, "Annual Totals",      annual_totals)

# --- Metadata sheet ----------------------------------------------------------
addWorksheet(wb, sheetName = "Metadata", gridLines = FALSE)

metadata <- data.frame(
  Item = c(
    "Disease",
    "ICD-11 Code",
    "Analysis Type",
    "Disability Weight",
    "DW Source",
    "Methods Applied",
    "Data Source",
    "YLD Formula",
    "YLL Formula",
    "DALYs Formula",
    "Date Generated",
    "R Version",
    "Notes"
  ),
  Details = c(
    DISEASE_LABEL,
    toupper(DISEASE_CODE),
    "Burden of Disease — Cases, Prevalence, YLD, YLL, DALYs",
    as.character(DW_la03),
    "GBD 2019 — Preterm birth complications",
    paste(
      "M0 : Unadjusted tracker |",
      "M1 : Facility weighting (KEPH level) |",
      "M2 : Catchment population weighting |",
      "M3 : Bed capacity weighting |",
      "M1b: Level 4-6 reporting rate |",
      "M5 : MOH 718 inpatient reporting rate"
    ),
    "DHIS2 M&M Tracker only (No KHIS Aggregate used)",
    "Prevalence (per 100,000) × Disability Weight (0.079)",
    "Deaths × Remaining Life Expectancy (KNBS life tables)",
    "YLL + YLD",
    format(Sys.Date(), "%d %B %Y"),
    as.character(getRversion()),
    "Inf/NaN replaced with 0 via safe_div(). Year 2026 excluded. NA gender/age excluded from national summary."
  ),
  stringsAsFactors = FALSE
)

writeDataTable(
  wb          = wb,
  sheet       = "Metadata",
  x           = metadata,
  startRow    = 1,
  tableStyle  = "TableStyleLight1",
  withFilter  = FALSE,
  headerStyle = header_style
)

setColWidths(wb, sheet = "Metadata", cols = 1:2, widths = c(28, 95))
freezePane(wb, sheet = "Metadata", firstRow = TRUE)

# --- Save workbook -----------------------------------------------------------
saveWorkbook(wb, file = OUTPUT_FILE, overwrite = TRUE)

message("\n[la03] ✅ File saved successfully:\n  ", normalizePath(OUTPUT_FILE))

# =============================================================================
# SECTION 16: OPTIONAL — INTERACTIVE VIEW
# =============================================================================

if (interactive()) {
  View(la03_df)
  View(national_summary_la03)
  View(annual_totals)
}

# =============================================================================
# END OF SCRIPT — analyses/la03.14_fracture_frontal_sinus.R
# =============================================================================
saveRDS(la03,"la03.rds")
