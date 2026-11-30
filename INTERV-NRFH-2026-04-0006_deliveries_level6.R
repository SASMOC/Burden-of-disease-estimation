# =============================================================================
# INTERV-NRFH-2026-04-0006 BURDEN OF DISEASE ANALYSIS - Maternal Delivery Level 6
# =============================================================================
# DISEASE: Maternal Delivery level 6
# ICD-11: jb2 (delivery-related codes)
# DISABILITY WEIGHT: 0.051 (GBD 2019)
# RR FOR MORTALITY: 1 (GBD 2019)
# DATA SOURCE: DHIS2 M&M Tracker (Level 6 facilities) + KHIS Aggregate (MOH 711)
# METHOD: Method 0 (KHIS Aggregate) only - the only method implemented for
#         this Level-6-restricted analysis. Facility/catchment/bed-capacity/
#         MOH718 weighting methods (M1-M5) are not applicable here because the
#         tracker data is already restricted to a fixed, known set of Level 6
#         facilities rather than needing extrapolation across all facilities.
# =============================================================================

# -----------------------------------------------------------------------------
# 0. ENVIRONMENT SETUP & DEPENDENCIES
# -----------------------------------------------------------------------------

rm(list = ls())
gc()
Sys.setenv('R_MAX_VSIZE' =64000000000)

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
  code_pattern = "jb2",
  label = "Maternal Delivery level 6",
  icd11 = "jb2",
  dw = 0.051,
  rr = 1,
  year_start = 2022,
  year_end = 2025,
  dw_source = "GBD 2019",
  rr_source = "GBD 2019",
  methods = c("KHIS Aggregate")
)

# Output configuration
OUTPUT_CONFIG <- list(
  dir = "Outputs",
  prefix = "Maternal delivery level 6",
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
  paste0(fmt(est), " (", fmt(lo), " - ", fmt(hi), ")")
}
fmt_ci_p <- function(est, lo, hi) {
  paste0(fmt_p(est), " (", fmt_p(lo), " - ", fmt_p(hi), ")")
}
fmt_ci_n <- function(est, lo, hi) {
  paste0(fmt_n(est), " (", fmt_n(lo), " - ", fmt_n(hi), ")")
}

# -----------------------------------------------------------------------------
# 4. POPULATION LOOKUP
# -----------------------------------------------------------------------------

library(readxl)
life_expectancy <- fread("https://warehouse.cema.africa/api/v2/dataset/life-expenctancy/CKmbjJIQYe0?fmt=csv") %>%
  filter(sex == "female"& age_group %in% c("15-19", "20-24", "25-29", "30-34", "35-39", "40-44", "45-49"))

population<-copy(life_expectancy)
population1 <- population %>%
  group_by(county, year_le, age_group, sex) %>%
  summarise(
    pop = sum(population, na.rm = TRUE),
    life_expectancy = first(life_expectancy),  # Keep life expectancy
    .groups = "drop"
  ) %>%
  mutate(
    county = case_when(
      county == "Elgeyo-\n Marakwet" ~ "Elgeyo Marakwet",
      TRUE ~ county
    )
  )|>
  ungroup()

# National (all-county) reproductive-age female population, by year and age
# group - this is the denominator used for rates since Method 0 here is not
# county-stratified (KHIS aggregate delivery data is a national Level 6/5
# total, not broken down by county).
national_pop_age <- population1 %>%
  filter(sex == "female") %>%
  group_by(year_le, age_group) %>%
  summarise(
    population = sum(pop, na.rm = TRUE),
    life_expectancy = weighted.mean(life_expectancy, w = pop, na.rm = TRUE),
    .groups = "drop"
  )

national_pop_year <- national_pop_age %>%
  group_by(year_le) %>%
  summarise(population_total = sum(population, na.rm = TRUE), .groups = "drop")

# -----------------------------------------------------------------------------
# 5. DATA PREPARATION - Maternal Complications & Emergency Obs Care
# -----------------------------------------------------------------------------

cat("\n", rep("=", 100), "\n", sep = "")
cat("Maternal Complications & Emergency Obs Care - BURDEN OF DISEASE ANALYSIS\n")
cat(rep("=", 100), "\n\n", sep = "")

cat("[1] Maternal Complications & Emergency Obs Care records from DHIS2...\n")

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

# Extract Maternal_Complications records
Maternal_raw <- df_dfs %>%
  filter(Level3=="Delivery") %>%
  mutate(
    `Organisation unit code` = as.character(`Organisation unit code`),

    # Categorize by ICD code
    icd_category = case_when(

      grepl("ja24",    Final_Code, ignore.case = TRUE) ~ "ja24    - multiple delivery", #0.178
      grepl("jb23",  Final_Code, ignore.case = TRUE) ~ "ja23  - assisted single delivery",     #0.178
      grepl("ja21",    Final_Code, ignore.case = TRUE) ~ "ja21    - Single delivery by forceps or vacuum extractor",      #0.312
      grepl("jb20",    Final_Code, ignore.case = TRUE) ~ "jb20    - Single spontaneous delivery",
      grepl("jb22",Final_Code,ignore.case = TRUE)~"jb22 - Single delivery by caesarean section",#0.198

      TRUE ~ "other deliveries"
    ),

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
    `Age years categorical` = fix_age_groups(`Age years categorical`)
  ) %>%
  filter(
    `Age years categorical` %in% c("15-19", "20-24", "25-29", "30-34", "35-39", "40-44", "45-49")
  ) %>%
  filter(gender == "female") %>%
  filter(
    Year >= DISEASE_CONFIG$year_start,
    Year <= DISEASE_CONFIG$year_end
  ) %>%
  rename(
    keph_level_name = keph_level_name.x,
    county          = county.x
  )

cat("   Records found:", nrow(Maternal_raw), "\n")


# Display ICD code distribution
cat("\n[2] ICD-11 code distribution:\n")
Maternal_raw_del<-Maternal_raw %>%
  filter(`Organisation unit code`%in%c(

    ## organization unit codes for Maternal Complications & Emergency Obs Care
    "13023","24979","13076","13939","25045","15204"
  )
  )|>
  group_by(icd_category) %>%
  summarise(Count = n(), .groups = "drop") %>%
  arrange(desc(Count)) %>%
  mutate(
    proportions=(Count/sum(Count))
  )|>
ungroup()
print(Maternal_raw_del)

# Display age distribution
cat("\n[3] Age distribution:\n")
Maternal_raw %>%
  group_by(`Age years categorical`) %>%
  summarise(Count = n(), .groups = "drop") %>%
  print()

# Display reporting mode distribution
cat("\n[4] Reporting mode / ICD category distribution:\n")
Maternal_raw %>%
  group_by(`M&MCCoD  Reporting Mode`,icd_category,Level4) %>%
  summarise(Count = n(), .groups = "drop") %>%
  print()

# -----------------------------------------------------------------------------
# 6. KHIS AGGREGATE DATA TRIANGULATION (METHOD 0)
# -----------------------------------------------------------------------------

cat("\n[5] Loading KHIS aggregate data for triangulation...\n")

# 6a. Tracker summary by strata, restricted to the known Level 6 facilities
summary_Maternal__complication <-Maternal_raw %>%
  filter(`Organisation unit code`%in%c(

    ## organization unit codes for Maternal Complications & Emergency Obs Care
    "13023","24979","13076","13939","25045","15204"
  )
  )|>
  count(Year, county, gender, `Age years categorical`, `M&MCCoD  Reporting Mode`, icd_category) %>%
  ungroup() %>%
  arrange(`M&MCCoD  Reporting Mode`)

# 6b. County-level totals, pivoted wide by ICD category
county_summary <- summary_Maternal__complication %>%
  group_by(Year, county,icd_category,`M&MCCoD  Reporting Mode`) %>%
  summarise(cases = sum(n), .groups = "drop") %>%
  ungroup()|>
  pivot_wider(names_from =icd_category, values_from = cases, values_fill = 0)|>
  ungroup()

# 6c. KHIS aggregate with reporting rate
cat("   Reading KHIS Maternal complication data...\n")

population_denominator<-readxl::read_excel("DELIVERY_level6_HF.xls")

khis_agg <- population_denominator|>
  group_by(periodname)|>
  mutate(
    cases_khis=round(sum(estimated, na.rm = TRUE),0)
  )|>
  ungroup()|>
  distinct(periodname,
           cases_khis,.keep_all = TRUE)|>
  ## get the proportion of cs to the total, normal to total deliveries, assisted to overall, and spontaneous to overall
mutate(
  prop_cs_to_total=`MOH 711 Caesarian Sections`/`Total deliveries`,
  prop_assisted_to_total=`MOH 711 Assisted vaginal delivery`/`Total deliveries`,
  normal_to_total=`MOH 711 Normal Deliveries`/`Total deliveries`
)|>
## get the overall mean of the proportion
  mutate(
    mean_prop_cs_to_total=mean(prop_cs_to_total, na.rm = TRUE),
    mean_prop_assisted_to_total=mean(prop_assisted_to_total, na.rm = TRUE),
    mean_normal_to_total=mean(normal_to_total, na.rm = TRUE),

    total =sum(cases_khis)
  )|>
  ungroup()

# 6d. Merge tracker with aggregate to derive multiplying factor
Maternal__complication_data <- county_summary %>%
                    pivot_longer(
                        cols = -c(Year,county,`M&MCCoD  Reporting Mode`),
                        values_to = "cases",
                        names_to="mode of delivery"
                      )|>
  group_by(
    Year, `mode of delivery`,`M&MCCoD  Reporting Mode`
  )|>
  summarise(
    KHIS_tracker=sum(cases))|>
  ungroup()|>
  mutate(

    proportion=KHIS_tracker/sum(KHIS_tracker),
    .by=c(Year))|>
  left_join(khis_agg|>
              mutate(periodname=as.numeric( periodname)),
            by = c("Year"= "periodname"))|>
  ## Mutate estimated cases
  mutate(
    estimated_cases=round(proportion*cases_khis,0)
  )

# 6e. Distribute aggregate cases using tracker proportions
mtd0_est <- summary_Maternal__complication %>%
  group_by(Year,`Age years categorical`,`M&MCCoD  Reporting Mode`,icd_category )|>
  summarise(cases=sum(n))|>
  ungroup()|>
  mutate(
    total=sum(cases),
    proportions=cases/total,
    .by=c(Year)
  ) %>%
  ungroup() %>%
  left_join(Maternal__complication_data,
            by = c("Year","icd_category"="mode of delivery","M&MCCoD  Reporting Mode"
                   )) %>%
  mutate(estimated_cases = round(cases_khis* proportions, 0)) %>%
  ungroup() %>%
  dplyr::select(
    Year, `Age years categorical`, `M&MCCoD  Reporting Mode`,icd_category,
    KHIS_Tracker = cases,
    KHIS_Aggregate =cases_khis,
    estimated_cases
  )

cat("   KHIS triangulation complete\n")

# -----------------------------------------------------------------------------
# 7. MORBIDITY ANALYSIS (YLD) - Method 0 (KHIS Aggregate)
# -----------------------------------------------------------------------------

cat("\n[6] Computing morbidity (YLD)...\n")

morbidity_data <- mtd0_est %>%
  filter(`M&MCCoD  Reporting Mode` == "Morbidity") %>%
  rename(cases = estimated_cases) %>%
  left_join(national_pop_age %>% dplyr::select(-life_expectancy),
            by = c("Year" = "year_le", "Age years categorical" = "age_group")) %>%
  mutate(
    prevalence = round(safe_div(cases, population) * 1e5, 3),
    yld = cases * DISEASE_CONFIG$dw,
    yld_rate = prevalence * DISEASE_CONFIG$dw
  )

# -----------------------------------------------------------------------------
# 8. MORTALITY ANALYSIS (YLL) - Method 0 (KHIS Aggregate)
# -----------------------------------------------------------------------------

cat("\n[7] Computing mortality (YLL)...\n")

mortality_data <- mtd0_est %>%
  filter(`M&MCCoD  Reporting Mode` == "Mortality") %>%
  rename(deaths = estimated_cases) %>%
  left_join(national_pop_age,
            by = c("Year" = "year_le", "Age years categorical" = "age_group")) %>%
  mutate(
    mortality_rate = round(safe_div(deaths, population) * 1e5, 3),
    yll = deaths * life_expectancy,
    yll_rate = safe_div(deaths, population) * 1e5 * life_expectancy
  )

# -----------------------------------------------------------------------------
# 9. COMPLETE DATAFRAME (DALYs) - Method 0 (KHIS Aggregate)
# -----------------------------------------------------------------------------

cat("\n[8] Building complete dataframe with DALYs...\n")

khis_complete <- morbidity_data %>%
  dplyr::select(Year, `Age years categorical`, icd_category, population,
                KHIS_Tracker_cases = KHIS_Tracker, KHIS_Aggregate, cases,
                prevalence, yld, yld_rate) %>%
  full_join(
    mortality_data %>%
      dplyr::select(Year, `Age years categorical`, icd_category, life_expectancy,
                    KHIS_Tracker_deaths = KHIS_Tracker, deaths, mortality_rate, yll, yll_rate),
    by = c("Year", "Age years categorical", "icd_category")
  ) %>%
  mutate(across(where(is.numeric), ~ replace_na(.x, 0))) %>%
  mutate(
    dalys = yll + yld,
    daly_rate = yll_rate + yld_rate
  )

cat("   Complete dataset rows:", nrow(khis_complete), "\n")

# -----------------------------------------------------------------------------
# 10. NATIONAL SUMMARY (Year x ICD category)
# -----------------------------------------------------------------------------

cat("\n[9] Generating national summary...\n")

national_summary <- khis_complete %>%
  group_by(Year, icd_category) %>%
  summarise(
    cases = sum(cases, na.rm = TRUE),
    deaths = sum(deaths, na.rm = TRUE),
    yld = sum(yld, na.rm = TRUE),
    yll = sum(yll, na.rm = TRUE),
    dalys = sum(dalys, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  left_join(national_pop_year, by = c("Year" = "year_le")) %>%
  mutate(
    prevalence = round(safe_div(cases, population_total) * 1e5, 3),
    mortality_rate = round(safe_div(deaths, population_total) * 1e5, 3),
    daly_rate = round(safe_div(dalys, population_total) * 1e5, 3)
  )

# -----------------------------------------------------------------------------
# 11. ANNUAL TOTALS (Year only)
# -----------------------------------------------------------------------------

cat("\n[10] Computing annual totals...\n")

annual_totals <- national_summary %>%
  group_by(Year) %>%
  summarise(
    population = first(population_total),
    cases = sum(cases),
    deaths = sum(deaths),
    yld = sum(yld),
    yll = sum(yll),
    dalys = round(sum(dalys), 2),
    .groups = "drop"
  ) %>%
  mutate(
    prevalence = round(safe_div(cases, population) * 1e5, 3),
    mortality_rate = round(safe_div(deaths, population) * 1e5, 3),
    daly_rate = round(safe_div(dalys, population) * 1e5, 2)
  )

cat("\n=== Maternal Delivery Level 6 Annual Totals ===\n")
print(annual_totals)

# -----------------------------------------------------------------------------
# 11B. REGISTERED SERVICE-LEVEL DISTRIBUTION (Google Sheet classification)
# -----------------------------------------------------------------------------
# Applies the intervention's registered service split (the "estimated
# target" % in the classification sheet, e.g. "78.7% of the deliveries" for
# vacuum-disposable) to the KHIS-derived case totals. This is the intervention's
# own registered distribution, not a distribution derived from ICD coding -
# the sheet has no ICD Codes for these service lines.

cat("\n[10b] Applying registered service-level distribution from classification sheet...\n")

source(file.path("R", "06_service_classification.R"))

INTERVENTION_REF <- "INTERV-NRFH-2026-04-0006"

service_classification <- load_service_classification()

# Applied to the pooled 2022-2025 case total
total_cases_pooled <- sum(annual_totals$cases, na.rm = TRUE)
registered_service_distribution <- apply_registered_distribution(
  total_cases_pooled, service_classification, INTERVENTION_REF
)

# Applied per year, for the same breakdown by Year
registered_service_distribution_by_year <- purrr::map_dfr(
  seq_len(nrow(annual_totals)),
  function(i) {
    apply_registered_distribution(
      annual_totals$cases[i], service_classification, INTERVENTION_REF
    ) %>%
      mutate(Year = annual_totals$Year[i], .before = 1)
  }
)

cat("\nRegistered service-level distribution (pooled 2022-2025):\n")
print(registered_service_distribution)

# -----------------------------------------------------------------------------
# 12. SUMMARY STATISTICS WITH 95% CI (single method: KHIS Aggregate)
# -----------------------------------------------------------------------------

cat("\n[11] Computing summary statistics with 95% CI...\n")

# Pooled multi-year (person-years) population across the 2022-2025 study
# period, matching the convention used in the sibling disease scripts.
total_population <- national_pop_age %>%
  summarise(total = sum(population, na.rm = TRUE)) %>%
  pull(total)

compute_method_summary <- function(data, method_name) {
  total_cases <- sum(data$cases, na.rm = TRUE)
  total_deaths <- sum(data$deaths, na.rm = TRUE)
  total_yld <- sum(data$yld, na.rm = TRUE)
  total_yll <- sum(data$yll, na.rm = TRUE)
  total_dalys <- sum(data$dalys, na.rm = TRUE)

  ci_cases <- poisson_ci(total_cases)
  ci_deaths <- poisson_ci(total_deaths)
  ci_dalys <- poisson_ci(round(total_dalys))
  ci_yld <- poisson_ci(round(total_yld))
  ci_yll <- poisson_ci(round(total_yll))

  crude_prev <- safe_div(total_cases, total_population) * 1e5
  mortality_rate <- safe_div(total_deaths, total_population) * 1e5
  cfr <- safe_div(total_deaths, total_cases + total_deaths) * 100
  daly_rate <- safe_div(total_dalys, total_population) * 1e5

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
    PAF = fmt_ci_p(paf, paf_lo, paf_hi)
  )
}

summary_by_method <- compute_method_summary(khis_complete, "Method 0 (KHIS Aggregate)")

# -----------------------------------------------------------------------------
# 13. AGE-STANDARDIZED RATES (single method: KHIS Aggregate)
# -----------------------------------------------------------------------------

cat("\n[12] Computing age-standardized rates...\n")

asr_input <- khis_complete %>%
  group_by(`Age years categorical`) %>%
  summarise(
    cases = sum(cases, na.rm = TRUE),
    deaths = sum(deaths, na.rm = TRUE),
    population = sum(population, na.rm = TRUE),
    .groups = "drop"
  )

asr_summary <- tibble(
  Method = "Method 0 (KHIS Aggregate)",
  `ASR Prevalence` = compute_asr(asr_input, "cases", "population", "Age years categorical"),
  `ASR Mortality` = compute_asr(asr_input, "deaths", "population", "Age years categorical")
)

# -----------------------------------------------------------------------------
# 14. KHIS REPORTING DIAGNOSTIC
# -----------------------------------------------------------------------------

khis_reporting_diagnostic <- mtd0_est %>%
  group_by(Year) %>%
  summarise(
    KHIS_Total = sum(unique(KHIS_Aggregate), na.rm = TRUE),
    Tracker_Total = sum(KHIS_Tracker, na.rm = TRUE),
    Ratio = round(safe_div(KHIS_Total, Tracker_Total), 2),
    .groups = "drop"
  )

cat("\n[6b] KHIS reporting-completeness diagnostic:\n")
print(khis_reporting_diagnostic)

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
  "Maternity - Delivery Tariffs (Level 6)", "INTERV-NRFH-2026-04-0006"
)

add_intervention <- function(df) {
  df %>% crossing(intervention) %>% arrange(`Intervention No`) %>%
    dplyr::select(`Intervention No`, intervention_name, everything())
}

khis_complete1     <- khis_complete     %>% add_intervention()
national_summary1  <- national_summary  %>% add_intervention()
annual_totals1     <- annual_totals     %>% add_intervention()
summary_by_method1 <- summary_by_method %>% add_intervention()
asr_summary1       <- asr_summary       %>% add_intervention()
mtd0_est1          <- mtd0_est          %>% add_intervention()
khis_diagnostic1   <- khis_reporting_diagnostic %>% add_intervention()
registered_service_distribution1 <- registered_service_distribution %>% add_intervention()
registered_service_distribution_by_year1 <- registered_service_distribution_by_year %>% add_intervention()

# 15.1 Main results
write_sheet(wb, "Delivery_L6_Complete", khis_complete1)
write_sheet(wb, "National_Summary", national_summary1)
write_sheet(wb, "Annual_Totals", annual_totals1)
write_sheet(wb, "Summary_by_Method", summary_by_method1)
write_sheet(wb, "ASR_Summary", asr_summary1)
write_sheet(wb, "KHIS_Triangulation", mtd0_est1)
write_sheet(wb, "KHIS_Reporting_Diagnostic", khis_diagnostic1)
write_sheet(wb, "Registered_Service_Distribution", registered_service_distribution1)
write_sheet(wb, "Service_Distribution_ByYear", registered_service_distribution_by_year1)

# 15.2 Metadata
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
    "Population Basis",
    "KHIS Data Used",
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
    "DHIS2 M&M Tracker (Level 6 facilities) + KHIS Aggregate (MOH 711)",
    paste(DISEASE_CONFIG$methods, collapse = ", "),
    "Prevalence (per 100,000) x Disability Weight",
    "Deaths x Remaining Life Expectancy (KNBS)",
    "YLL + YLD",
    "Exact Mid-P Poisson (95% CI)",
    "Levin's Formula: P(RR-1)/[P(RR-1)+1]",
    "Direct Age-Standardization (weighted against this dataset's own observed national age population)",
    "National reproductive-age (15-49) female population - not county-stratified, as KHIS aggregate delivery data (MOH 711) is a national Level 5/6 total",
    "Yes - MOH 711 register data",
    format(Sys.Date(), "%d %B %Y"),
    as.character(getRversion()),
    ifelse(.Platform$OS.type == "windows", "Windows", "Unix/Linux")
  )
)

write_sheet(wb, "Metadata", metadata)

# 15.3 Save workbook
saveWorkbook(wb, file = OUTPUT_FILE, overwrite = TRUE)

cat("\n Excel file saved:\n  ", normalizePath(OUTPUT_FILE), "\n")

# -----------------------------------------------------------------------------
# 16. CONSOLE OUTPUT SUMMARY
# -----------------------------------------------------------------------------

cat("\n", rep("=", 100), "\n", sep = "")
cat("MATERNAL DELIVERY LEVEL 6 - BURDEN OF DISEASE - FINAL SUMMARY\n")
cat(rep("=", 100), "\n\n", sep = "")

# Key findings
cat("KEY FINDINGS:\n")
cat("  Disease:", DISEASE_CONFIG$label, "\n")
cat("  ICD-11:", DISEASE_CONFIG$icd11, "\n")
cat("  Disability Weight:", DISEASE_CONFIG$dw, "\n")
cat("  Total Tracker Records (Level 6):", nrow(summary_Maternal__complication), "\n")
cat("  Pooled Population (2022-2025 person-years):", fmt_n(total_population), "\n")
cat("  Time Period:", DISEASE_CONFIG$year_start, "-", DISEASE_CONFIG$year_end, "\n\n")

cat("ANNUAL AVERAGES (", DISEASE_CONFIG$year_start, "-", DISEASE_CONFIG$year_end, "):\n", sep = "")
annual_avg <- annual_totals %>%
  summarise(
    avg_cases = mean(cases, na.rm = TRUE),
    avg_deaths = mean(deaths, na.rm = TRUE),
    avg_dalys = mean(dalys, na.rm = TRUE)
  )
cat("  Avg Cases/Year:", fmt_n(round(annual_avg$avg_cases)), "\n")
cat("  Avg Deaths/Year:", fmt_n(round(annual_avg$avg_deaths)), "\n")
cat("  Avg DALYs/Year:", fmt_n(round(annual_avg$avg_dalys)), "\n\n")

cat("SUMMARY BY METHOD (with 95% CI):\n")
print(summary_by_method)

cat("\nKHIS TRIANGULATION SUMMARY:\n")
print(khis_reporting_diagnostic)

cat("\nOUTPUT FILES:\n")
cat("  ", normalizePath(OUTPUT_FILE), "\n\n")
cat("  Excel Sheets:\n")
cat("    - Delivery_L6_Complete - Full stratified dataset (Year x Age x ICD category)\n")
cat("    - National_Summary - National results by Year x ICD category\n")
cat("    - Annual_Totals - Yearly summary\n")
cat("    - Summary_by_Method - Method 0 (KHIS Aggregate) with 95% CI\n")
cat("    - ASR_Summary - Age-standardized rates\n")
cat("    - KHIS_Triangulation - KHIS aggregate comparison\n")
cat("    - KHIS_Reporting_Diagnostic - Tracker vs KHIS aggregate reporting ratio\n")
cat("    - Registered_Service_Distribution - Pooled case split by registered service (classification sheet)\n")
cat("    - Registered_Service_Distribution_Yr - Same split, by Year\n")
cat("    - Metadata - Analysis documentation\n")

cat("\n", rep("=", 100), "\n", sep = "")
cat("ANALYSIS COMPLETE - ", format(Sys.time(), "%Y-%m-%d %H:%M:%S"), "\n")
cat(rep("=", 100), "\n", sep = "")

# -----------------------------------------------------------------------------
# 17. OPTIONAL: INTERACTIVE VIEW
# -----------------------------------------------------------------------------

if (interactive()) {
  cat("\nInteractive view available:\n")
  View(khis_complete)
  View(national_summary)
  View(summary_by_method)
  View(mtd0_est)
}

# =============================================================================
# END OF ANALYSIS
# =============================================================================
