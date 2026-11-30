# =============================================================================
#INTERV-2026-03-26-0010- ARTHROPLASTY REVISION (HIP & KNEE) - BURDEN OF DISEASE ANALYSIS
# WITH COMPLETE RATE-BASED DALYs
# =============================================================================
# DISEASE: Arthroplasty Revision (Hip and Knee Joint Revision) 
# ICD-11: PK99.2, FC01.8, 1D01, NF0A, 8D6, 1B11, XH0324, 1D0
# DISABILITY WEIGHT: 0.165 (GBD 2019 - Osteoarthritis/Arthroplasty)
# RR FOR MORTALITY: 2.5 (GBD 2019)
# DATA SOURCE: DHIS2 M&M Tracker only (NO KHIS Aggregate)
# METHODS: M0 (Unadjusted), M1 (Facility), M2 (Catchment), M3 (Bed Capacity),
#          M1b (Level 4-6), M5 (MOH 718)
# =============================================================================

# -----------------------------------------------------------------------------
# 0. ENVIRONMENT SETUP & DEPENDENCIES
# -----------------------------------------------------------------------------

rm(list = ls())
gc()
intervention_code="INTERV-2026-03-26-0010"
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
source("master_aki_ckd.R")
# -----------------------------------------------------------------------------
# 2. DISEASE-SPECIFIC CONSTANTS
# -----------------------------------------------------------------------------

DISEASE_CONFIG <- list(
  code_pattern = "pk99\\.2|fc01\\.8|1d01|nf0a|8d6|1b11|xh0324|1d0",
  label = "Arthroplasty Revision (Hip & Knee) + Chiari Malformation",
  icd11 = "PK99.2, FC01.8,FC01.6,FA34.2",
  dw = 0.165,
  rr = 2.5,
  year_start = 2022,
  year_end = 2025,
  dw_source = "GBD 2019 — Osteoarthritis/Arthroplasty",
  rr_source = "GBD 2019",
  methods = c("Unadjusted", "M1_Facility", "M2_Catchment", 
              "M3_BedCapacity", "M1b_Level4-6", "M5_MOH718"),
  icd_categories = c(
    "PK99.2" = "Revision of prosthetic joint",
    "FC01.8" = "Other specified disorders of knee",
    "PK99.2 - Orthopaedic devices associated with injury or harm, prosthetic or other implants, materials or accessory devices",
    "FC01.8 - Postsurgical osteolysis",
    "FC01.6 - Fracture of bone following insertion of orthopaedic implant, joint prosthesis, or bone plate",
    "FA34.2- Recurrent instability joint (recurrent dislocation)",
     "FA00.0 (Primary osteoarthritis of hip)",
     "FA01.0 (Primary osteoarthritis of knee)",
    "FA20 (Rheumatoid arthritis)",
    "FB81 (Avascular Necrosis (AVN) / Osteonecrosis)",
       "FA00.1 (Post traumatic osteoarthritis of hip)",
       "FA01.1 (Post traumatic osteoarthritis of knee)",
        "NC72.2 (Fracture of neck of femur)",
        "LB74.0 (Developmental dysplasia of hip - ADULT PRESENTATION)",
  )
)

# Output configuration
OUTPUT_CONFIG <- list(
  dir = "Outputs",
  prefix = "Arthroplasty_Revision_Burden_of_Disease",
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

## Population data
population <-   fread("https://warehouse.cema.africa/api/v2/dataset/life-expenctancy/CKmbjJIQYe0?fmt=csv" )

population<-population|>
  mutate(
    age_group = case_when(
      age_group=="<1"~"0 - 1",
      age_group %in%c( "4-Jan","Jan-4") ~ "1-4",
      age_group %in%c( "9-May","May-9") ~ "5-9",
      age_group %in%c( "14-Oct","Oct-14" )~ "10-14",
      TRUE ~ age_group
      
    )
  )
# -----------------------------------------------------------------------------
# 4. POPULATION LOOKUP
# -----------------------------------------------------------------------------

# Shared population lookup
pop_lookup <- population %>%
  group_by(county, year_le, age_group, sex) %>%
  summarise(pop = sum(population, na.rm = TRUE), .groups = "drop") %>%
  mutate(
    county = case_when(
      county == "Elgeyo-\n Marakwet" ~ "Elgeyo Marakwet",
      TRUE ~ county
    )
  )
  
table(pop_lookup$age_group)
# Shared join keys
STRATA_KEYS <- c("county", "Year", "gender", "Age years categorical",
                 "M&MCCoD  Reporting Mode","icd_category","icd_group")

POP_KEYS <- c(
  "county",
  "Year" = "year_le",
  "Age years categorical" = "age_group",
  "gender" = "sex"
)

# -----------------------------------------------------------------------------
# 5. DATA PREPARATION - ARTHROPLASTY REVISION RECORDS
# -----------------------------------------------------------------------------

cat("\n", rep("=", 100), "\n", sep = "")
cat("ARTHROPLASTY REVISION - BURDEN OF DISEASE ANALYSIS\n")
cat(rep("=", 100), "\n\n", sep = "")

cat("[1] Extracting Arthroplasty Revision records from DHIS2...\n")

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
    `Age years categorical` = fix_age_groups(`Age years categorical`)
    # ,
    # county = fix_county_names(county.x),
    # keph_level_name = fix_keph_levels(keph_level_name.x)
  )


## ================================================================================
# Extract arthroplasty revision records
## ======================================================================================
arthroplasty_revision_raw <- df_dfs %>%
  
  ## These are all cases of the 
  filter(grepl("PK99.2|FC01.8|fc01.6|fa34.2|fa00.0|fb81|fa20|fa00.1|fa01.1|fa01.0|nc72.2|lb74.0",
               Final_Code, ignore.case = TRUE)) %>%
  mutate(
    `Organisation unit code` = as.character(`Organisation unit code`),
    # Categorize by ICD code
    icd_category = case_when(
      grepl("pk99.2", Final_Code, ignore.case = TRUE) ~ "PK99.2 - Orthopaedic devices associated\n with injury or harm, prosthetic or\n other implants, materials\n or accessory devices",
      grepl("fc01.8", Final_Code, ignore.case = TRUE) ~ "FC01.8 - Postsurgical osteolysis",
      grepl("fc01.6",Final_Code,ignore.case = TRUE)~"FC01.6 - Fracture of bone following\n insertion of orthopaedic implant,\n joint prosthesis, or bone plate",
      grepl("fa34.2",Final_Code,ignore.case = TRUE)~"FA34.2- Recurrent instability joint (recurrent dislocation)",
      grepl("fa00.0",Final_Code,ignore.case = TRUE)~"FA00.0 (Primary osteoarthritis of hip)",
      grepl("fa01.0",Final_Code,ignore.case = TRUE)~"FA01.0 (Primary osteoarthritis of knee)",
      grepl("fa20",Final_Code,ignore.case = TRUE)~"FA20 (Rheumatoid arthritis)",
      grepl("fb81",Final_Code,ignore.case = TRUE)~"FB81 (Avascular Necrosis (AVN) / Osteonecrosis)",
      grepl("fa00.1",Final_Code,ignore.case = TRUE)~"FA00.1 (Post traumatic osteoarthritis of hip)",
      grepl("fa01.1",Final_Code,ignore.case = TRUE)~"FA01.1 (Post traumatic osteoarthritis of knee)",
      grepl("nc72.2",Final_Code,ignore.case = TRUE)~"NC72.2 (Fracture of neck of femur)",
      grepl("lb74.0",Final_Code,ignore.case = TRUE)~"LB74.0 (Developmental dysplasia of hip - ADULT PRESENTATION)",
      TRUE ~ "Other  knee or hip conditions"
    ),
    `M&MCCoD  Reporting Mode` = case_when(
      `M&MCCoD  Reporting Mode` %in% c("Mortality", "Bid", "Unknown") ~ "Mortality",
      TRUE ~ `M&MCCoD  Reporting Mode`
    ),
    
    icd_group=case_when(
     Final_Code%in%c("pk99.2","fc01.8","fc01.6","fa34.2")~"need revision",
     TRUE~"conditions"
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
    county = fix_county_names(county.x),
    keph_level_name=keph_level_name.x
  ) %>%
  filter(
    Year >= DISEASE_CONFIG$year_start,
    Year <= DISEASE_CONFIG$year_end
  )

cat("   Records found:", nrow(arthroplasty_revision_raw), "\n")
table(arthroplasty_revision_raw$icd_group
      )



# Display ICD code distribution

cat("\n[2] ICD-11 code distribution:\n")
arthroplasty_revision_raw %>%
  group_by(Level4
           ) %>%
  summarise(Count = n(), .groups = "drop") %>%
  arrange(desc(Count)) %>%
  print()


# Display age distribution
cat("\n[3] Age distribution:\n")
arthroplasty_revision_raw %>%
  group_by(`Age years categorical`) %>%
  summarise(Count = n(), .groups = "drop") %>%
  print()

# Display gender distribution
cat("\n[4] Gender distribution:\n")
arthroplasty_revision_raw %>%
  group_by(gender) %>%
  summarise(Count = n(), .groups = "drop") %>%
  print()

# Display reporting mode distribution
cat("\n[5] Reporting mode distribution:\n")
arthroplasty_revision_raw %>%
  group_by(`M&MCCoD  Reporting Mode`) %>%
  summarise(Count = n(), .groups = "drop") %>%
  print()

### # -----------------------------------------------------------------------------
# 6. KHIS AGGREGATE DATA TRIANGULATION
# -----------------------------------------------------------------------------

cat("\n[4] Loading KHIS aggregate data for triangulation...\n")

# 6a. Tracker summary by strata
summary_arthroplasty_revision <- arthroplasty_revision_raw %>%
  count(Year, county, gender, `Age years categorical`, `M&MCCoD  Reporting Mode`,icd_category, icd_group
        ) %>%
  ungroup() %>%
  arrange(`M&MCCoD  Reporting Mode`)

# 6b. County-level totals
county_summary <- summary_arthroplasty_revision %>%
  group_by(Year, county, icd_group) %>%
  summarise(cases = sum(n), .groups = "drop") %>%
  ungroup()|>
  pivot_wider(
    names_from = icd_group, 
    values_from = cases
  )|>
  mutate(total_cases = rowSums(across(3:4), na.rm = TRUE))



county_summary|>View()






# 6c. KHIS aggregate with reporting rate
cat("   Reading KHIS arthroplasty data...\n")
khis_agg <- vroom(
  "Data for analysis HBTAP/arthroplasty_data.csv",
  show_col_types = FALSE
) %>%
  rename(rate1=`MOH 757 Orthopeadic Technology (Prosthetics & Orthotics) Summary\t\t\t\t\t\t\t\t\t\t\t\t\t\t\t - Reporting rate`)%>%
  mutate(
    arthroplasty = rowSums(across(3:6), na.rm = TRUE),
    county = gsub(" County$", "", county, perl = TRUE)
  ) %>%
  rename(periodid = year) %>%
  dplyr::select(periodid, county, arthroplasty, rate,rate1) %>%
  mutate(adjusted_cases = round(safe_div(arthroplasty, rate), 0),
         adjusted_cases1 = round(safe_div(arthroplasty, (rate1/100)), 0)
         )
View(khis_agg)




# 6d. Merge tracker with aggregate
arthroplasty_revision_data <- county_summary %>%
  left_join(khis_agg, by = c("county", "Year" = "periodid")) %>%
  mutate(mult_fac = safe_div(adjusted_cases, total_cases),
         mult_fac1a = safe_div(adjusted_cases1, total_cases))|>
  mutate(
    
    # 1. coerce ONCE up front — this is the single biggest fix
    mult_fac  = suppressWarnings(as.numeric(mult_fac)),
    mult_fac1a = suppressWarnings(as.numeric(mult_fac1a))  ) %>% 
  mutate(  
    # 2. county-level fallback, computed per row but NO grouping change
    county_med_1 = median( mult_fac1a, na.rm = TRUE, .by = "county"),
    mult_fac1_a = case_when(     
      is.na( mult_fac1a)  ~ county_med_1,
      mult_fac1a == 0~ county_med_1,
      TRUE~  mult_fac1a )
  )


View(arthroplasty_revision_data)
# 6e. Distribute aggregate cases using tracker proportions

propdata<-summary_arthroplasty_revision|>
mutate(
    proportion=n/sum(n),
    .by=c(county,Year))|>
  ungroup()|>dplyr::select(proportion)


## Merge the data with the proportions by appending a new column called proportion to indicate the contribution of cases in a given county over that year
summary_arthroplasty_revision1<-cbind(summary_arthroplasty_revision,propdata)

summary_arthroplasty_revision1 %>%
  mutate(Year = as.integer(Year)) %>%
  left_join(arthroplasty_revision_data %>% 
              mutate(Year = as.integer(Year)),
            by = c("county", "Year"))

mtd0_est <- summary_arthroplasty_revision1 %>%
  left_join(arthroplasty_revision_data, by = c("county", "Year")) %>%
  mutate(  
    
    estimated_cases = round(n * mult_fac1_a, 0) ,
    estimated_cases1= round(estimated_cases*proportion,0)
    
    ) %>%
  ungroup() %>%
 dplyr:: select(
    Year, county, gender, `Age years categorical`,
    `M&MCCoD  Reporting Mode`, icd_category, icd_group,
    KHIS_Tracker = n,
    KHIS_Aggregate = arthroplasty,
    KHIS_Aggregate_reporting_rate = rate,
    KHIS_Aggregate_adjusted_cases = adjusted_cases,
    multiplying_factor = mult_fac,
    estimated_cases,
    estimated_cases1
  ) %>%
  # filter(icd_category %in% c("FC01.8", "PK99.2")) %>%
  mutate(
    multiplying_factor = round(multiplying_factor, 2)
  ) %>%
  group_by(county) %>%
  mutate(
    KHIS_Aggregate_reporting_rate1=KHIS_Aggregate_reporting_rate , 
    KHIS_Aggregate_reporting_rate =
      paste0(KHIS_Aggregate_reporting_rate * 100, "%")
  ) %>%
  ungroup()


cat("   KHIS triangulation complete\n")
View(mtd0_est)



# -----------------------------------------------------------------------------
# 6. CASE ESTIMATION METHODS
# -----------------------------------------------------------------------------

cat("\n[6] Computing case estimates using all methods...\n")

# Helper to aggregate cases
aggregate_cases <- function(df) {
  df %>%
    group_by(county, Year, gender, keph_level_name,
             `Age years categorical`, `M&MCCoD  Reporting Mode`, 
             icd_category,icd_group) %>%
    summarise(cases = sum(number), .groups = "drop") %>%
    mutate(
      `M&MCCoD  Reporting Mode` = case_when(
        `M&MCCoD  Reporting Mode` %in% c("Mortality", "Bid", "Unknown") ~ "Mortality",
        TRUE ~ `M&MCCoD  Reporting Mode`
      )
    )
}

# 6a. Method 1 - Facility weighting
mtd1 <- arthroplasty_revision_raw %>%
  aggregate_cases() %>%
  left_join(
    weightings %>% dplyr::select(county, `Keph level`, weights_by_facility),
    by = c("county", "keph_level_name" = "Keph level")
  ) %>%
  mutate(cases_weighted = round(safe_div(cases, weights_by_facility), 0)) %>%
  group_by(county, gender, `Age years categorical`, Year, `M&MCCoD  Reporting Mode`, icd_category, icd_group) %>%
  summarise(
    cases_total = sum(cases, na.rm = TRUE),
    estimated_cases_total = sum(cases_weighted, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  left_join(pop_lookup, by = POP_KEYS)

# 6b. Method 2 - Catchment population
mtd2 <- arthroplasty_revision_raw %>%
  aggregate_cases() %>%
  left_join(
    weightings %>%
      dplyr::select(county, `Keph level`, weight_by_catchment_pop) %>%
      filter(!is.na(weight_by_catchment_pop)),
    by = c("county", "keph_level_name" = "Keph level")
  ) %>%
  mutate(cases_weighted = round(safe_div(cases, weight_by_catchment_pop), 0)) %>%
  group_by(county, gender, `Age years categorical`, Year, `M&MCCoD  Reporting Mode`, icd_category,icd_group) %>%
  summarise(
    cases_total = sum(cases, na.rm = TRUE),
    estimated_cases_total = sum(cases_weighted, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  left_join(pop_lookup, by = POP_KEYS)

# 6c. Method 3 - Bed capacity
mtd3 <- arthroplasty_revision_raw %>%
  aggregate_cases() %>%
  left_join(
    weightings %>%
      dplyr::select(county, weght_by_bedcapacity) %>%
      filter(!is.na(weght_by_bedcapacity)),
    by = "county"
  ) %>%
  mutate(cases_weighted = round(safe_div(cases, weght_by_bedcapacity), 0)) %>%
  group_by(county, gender, `Age years categorical`, Year, `M&MCCoD  Reporting Mode`,icd_category,icd_group) %>%
  summarise(
    cases_total = sum(cases, na.rm = TRUE),
    estimated_cases_total = sum(cases_weighted, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  left_join(pop_lookup, by = POP_KEYS)

# 6d. Method 1b - Level 4-6 reporting rate
mtd1b <- arthroplasty_revision_raw %>%
  aggregate_cases() %>%
  left_join(
    weightings %>%
      dplyr::select(county, `weights by_level_4_6`) %>%
      filter(!is.na(`weights by_level_4_6`)),
    by = "county"
  ) %>%
  mutate(cases_weighted = round(safe_div(cases, `weights by_level_4_6`), 0)) %>%
  group_by(county, gender, `Age years categorical`, Year, `M&MCCoD  Reporting Mode`,icd_category,icd_group) %>%
  summarise(
    cases_total = sum(cases, na.rm = TRUE),
    estimated_cases_total = sum(cases_weighted, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  left_join(pop_lookup, by = POP_KEYS) %>%
  rename(level4_level6_method = estimated_cases_total)

# 6e. Method 5 - MOH 718 reporting rate
mtd5 <- arthroplasty_revision_raw %>%
  aggregate_cases() %>%
  left_join(
    moh_718_rate,
    by = c("Year" = "year", "county")
  ) %>%
  mutate(cases_weighted = round(safe_div(cases, rate1 / 100), 0)) %>%
  group_by(county, gender, `Age years categorical`, Year, `M&MCCoD  Reporting Mode`,icd_category,icd_group) %>%
  summarise(
    cases_total = sum(cases, na.rm = TRUE),
    estimated_cases_total = sum(cases_weighted, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  left_join(pop_lookup, by = POP_KEYS) %>%
  rename(MOH_718_reporting_rate = estimated_cases_total)

# 6f. Combine all methods
combined_data <- mtd1 %>%
  left_join(
    mtd2 %>% dplyr::select(-cases_total, -pop) %>% rename(mtd2 = estimated_cases_total),
    by = STRATA_KEYS
  ) %>%
  left_join(
    mtd3 %>% dplyr::select(-cases_total, -pop) %>% rename(mtd3 = estimated_cases_total),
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
  left_join(mtd0_est, by = STRATA_KEYS)

# 6g. Annual totals by method
cat("\n[7] Annual case totals by method:\n")
combined_data %>%
  ## Filter cases that need only revisions : PK99.2; FC01.8
  filter(grepl("fc01.8|pk99.2|fc01.6|fa34.2",icd_category,ignore.case = T))|>

  group_by(Year) %>%
  summarise(
    Unadjusted = sum(cases_total, na.rm = TRUE),
    Method1 = sum(estimated_cases_total, na.rm = TRUE),
    Method2 = sum(mtd2, na.rm = TRUE),
    Method3 = sum(mtd3, na.rm = TRUE),
    Method1b = sum(level4_level6_method, na.rm = TRUE),
    Method5 = sum(MOH_718_reporting_rate, na.rm = TRUE),
    method_0=sum(estimated_cases,na.rm = T),
    .groups = "drop"
  ) %>%
  print()

## Summaries for the cases ============================================================


plot_data <- combined_data |>
  group_by(icd_group, Year) |>
  summarise(cases = sum(estimated_cases), .groups = "drop") |>
  pivot_wider(names_from = icd_group, values_from = cases, values_fill = 0) |>
  mutate(
    total        = rowSums(across(-Year)),
    need_rev_pct = `need revision` / total * 100
  )

ggplot(plot_data, aes(x = factor(Year))) +
  geom_col(aes(y = total),
           fill = "#27aae1", alpha = 0.7) +
  geom_line(aes(y = `need revision`, group = 1),
            colour = "#fe7501", linewidth = 1.2) +
  geom_point(aes(y = `need revision`),
             colour = "#fe7501", size = 3) +
  geom_text(aes(y = `need revision`, label = `need revision`),
            vjust = -0.8, size = 3.5) +
  labs(x = "Year", y = "Estimated cases",
       title = "Arthroplast cases Need revision (line plot) vs Total cases (bar graph) by year") +
  theme_minimal()+
  theme(
    plot.title = element_text(size = 16, face = "bold", hjust = 0.5),
    axis.title.x = element_text(size = 16, face = "bold"),
    axis.title.y = element_text(size = 16, face = "bold"),
    axis.text.x = element_text(size = 14),
    axis.text.y = element_text(size = 14),
    strip.text = element_text(size = 14, face = "bold"),
    legend.text = element_text(size = 14),
    legend.title = element_text(size=15)
    
    
  )

ggsave(
  filename = "plots/Athroplast revision.png",
  width = 12,
  height = 10,
  dpi = 300
)


# -----------------------------------------------------------------------------
# 7. ICD CATEGORY-SPECIFIC SUMMARY
# -----------------------------------------------------------------------------

cat("\n[8] Generating ICD category-specific summary...\n")

icd_category_summary <- combined_data %>%
  filter(icd_group=="need revision")%>%
  group_by(icd_category, Year) %>%
  summarise(
    Records = n(),
    Morbidity = sum(`M&MCCoD  Reporting Mode` == "Morbidity"),
    Mortality = sum(`M&MCCoD  Reporting Mode` == "Mortality"),
    total_cases_estimated=sum(estimated_cases),
    .groups = "drop"
  )



cat("\nICD category summary:\n")
print(icd_category_summary)


library(dplyr); library(ggplot2); library(stringr); library(forcats)

wrap_label <- function(x, width = 35) {
  ifelse(nchar(x) <= width, x,
         paste0(str_sub(x, 1, width), "\n", str_sub(x, width + 1)))
}

combined_data %>%
  filter(icd_group == "need revision") %>%
  group_by(icd_category) %>%
  summarise(cases = sum(estimated_cases, na.rm = TRUE), .groups = "drop") %>%
  slice_max(cases, n = 10) %>%
  mutate(
    icd_category_label = wrap_label(icd_category, width = 35),
    icd_category = fct_reorder(icd_category_label, cases)
  ) %>%
  ggplot(aes(x = icd_category, y = cases)) +
  geom_col(fill = "steelblue") +
  geom_text(aes(label = cases), hjust = 1, size = 4.5) +
  coord_flip() +
  labs(x = NULL, y = "Estimated cases that need a revision",
       title = "Top arthroplasty conditions that need a revision\ Time horizon (2022-2025") +
  theme_minimal() +
  theme(
    plot.title    = element_text(size = 16, face = "bold", hjust = 0.5),
    axis.title    = element_text(size = 16, face = "bold"),
    axis.text     = element_text(size = 14),
    strip.text    = element_text(size = 14, face = "bold"),
    legend.text   = element_text(size = 14),
    legend.title  = element_text(size = 15)
  )

ggsave(
  filename = "plots/Conditions that need revisions.png",
  height = 10,
  width = 12,
  dpi = 300
)


# -----------------------------------------------------------------------------
# 8. MORBIDITY ANALYSIS (YLD) WITH RATES
# -----------------------------------------------------------------------------

cat("\n[9] Computing morbidity (YLD) with rates...\n")

morbidity_data <- combined_data %>%
  filter(`M&MCCoD  Reporting Mode` == "Morbidity") %>%
  group_by(county, Year, gender, `Age years categorical`,icd_category,icd_group) %>%
  summarise(
    population_total = sum(pop, na.rm = TRUE),
    cases_unadjusted = sum(cases_total, na.rm = TRUE),
    method1_cases = sum(estimated_cases_total, na.rm = TRUE),
    method2_cases = sum(mtd2, na.rm = TRUE),
    method3_cases = sum(mtd3, na.rm = TRUE),
    method1b_cases = sum(level4_level6_method, na.rm = TRUE),
    method5_cases = sum(MOH_718_reporting_rate, na.rm = TRUE),
    method0_cases=sum(estimated_cases,na.rm = T),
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
    # YLD = Prevalence × Disability Weight (crude counts)
    yld_unadjusted_crude = cases_unadjusted * DISEASE_CONFIG$dw,
    yld_method1_crude = method1_cases * DISEASE_CONFIG$dw,
    yld_method2_crude = method2_cases * DISEASE_CONFIG$dw,
    yld_method3_crude = method3_cases * DISEASE_CONFIG$dw,
    yld_method1b_crude = method1b_cases * DISEASE_CONFIG$dw,
    yld_method5_crude = method5_cases * DISEASE_CONFIG$dw,
    yld_method0_crude = method0_cases * DISEASE_CONFIG$dw,
    # YLD = Prevalence × Disability Weight (rate-based)
    yld_unadjusted = prev_unadjusted * DISEASE_CONFIG$dw,
    yld_method1 = prev_method1 * DISEASE_CONFIG$dw,
    yld_method2 = prev_method2 * DISEASE_CONFIG$dw,
    yld_method3 = prev_method3 * DISEASE_CONFIG$dw,
    yld_method1b = prev_method1b * DISEASE_CONFIG$dw,
    yld_method5 = prev_method5 * DISEASE_CONFIG$dw,
    yld_method0 = prev_method0 * DISEASE_CONFIG$dw
  )

# -----------------------------------------------------------------------------
# 9. MORTALITY ANALYSIS (YLL) WITH RATES
# -----------------------------------------------------------------------------

cat("\n[10] Computing mortality (YLL) with rates...\n")

mortality_data <- combined_data %>%
  filter(`M&MCCoD  Reporting Mode` == "Mortality") %>%
  group_by(county, Year, gender, `Age years categorical`,icd_category,icd_group) %>%
  summarise(
    deaths_unadjusted = sum(cases_total, na.rm = TRUE),
    deaths_method1 = sum(estimated_cases_total, na.rm = TRUE),
    deaths_method2 = sum(mtd2, na.rm = TRUE),
    deaths_method3 = sum(mtd3, na.rm = TRUE),
    deaths_method1b = sum(level4_level6_method, na.rm = TRUE),
    deaths_method5 = sum(MOH_718_reporting_rate, na.rm = TRUE),
    deaths_method0 = sum(estimated_cases, na.rm = TRUE),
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
    yll_method0_crude = deaths_method0 * life_expectancy,
    # YLL = Deaths × Life Expectancy (rate-based)
    yll_unadjusted = safe_div(deaths_unadjusted, population) * 1e5 * life_expectancy,
    yll_method1 = safe_div(deaths_method1, population) * 1e5 * life_expectancy,
    yll_method2 = safe_div(deaths_method2, population) * 1e5 * life_expectancy,
    yll_method3 = safe_div(deaths_method3, population) * 1e5 * life_expectancy,
    yll_method1b = safe_div(deaths_method1b, population) * 1e5 * life_expectancy,
    yll_method5 = safe_div(deaths_method5, population) * 1e5 * life_expectancy,
    yll_method0 = safe_div(deaths_method0, population) * 1e5 * life_expectancy
  )

# -----------------------------------------------------------------------------
# 10. COMPLETE ARTHROPLASTY REVISION DATAFRAME (DALYs)
# -----------------------------------------------------------------------------

cat("\n[11] Building complete Arthroplasty Revision dataframe with DALYs...\n")

arthroplasty_revision_complete <- morbidity_data %>%
  full_join(
    mortality_data,
    by = c("county", "Year", "gender", "Age years categorical","icd_category","icd_group")
  ) %>%
  mutate(
    # Replace NAs with zeros
    across(where(is.numeric), ~ replace_na(.x, 0)),
    
    # Crude DALYs (YLL_crude + YLD_crude)
    dalys_unadjusted_crude = yll_unadjusted_crude + yld_unadjusted_crude,
    dalys_method1_crude = yll_method1_crude + yld_method1_crude,
    dalys_method2_crude = yll_method2_crude + yld_method2_crude,
    dalys_method3_crude = yll_method3_crude + yld_method3_crude,
    dalys_method1b_crude = yll_method1b_crude + yld_method1b_crude,
    dalys_method5_crude = yll_method5_crude + yld_method5_crude,
    dalys_method0_crude = yll_method0_crude + yld_method0_crude, 
    
    
    # Rate-based DALYs (YLL_rate + YLD_rate)
    dalys_unadjusted = yll_unadjusted + yld_unadjusted,
    dalys_method1 = yll_method1 + yld_method1,
    dalys_method2 = yll_method2 + yld_method2,
    dalys_method3 = yll_method3 + yld_method3,
    dalys_method1b = yll_method1b + yld_method1b,
    dalys_method5 = yll_method5 + yld_method5,
    dalys_method0 = yll_method0 + yld_method0,
    
    
    
    # DALY rates (per 100,000) - already rate-based
    daly_rate_unadjusted = dalys_unadjusted,
    daly_rate_method1 = dalys_method1,
    daly_rate_method2 = dalys_method2,
    daly_rate_method3 = dalys_method3,
    daly_rate_method1b = dalys_method1b,
    daly_rate_method5 = dalys_method5,
    daly_rate_method0 = dalys_method0
  ) %>%
  filter(!is.na(county))

cat("   Complete dataset rows:", nrow(arthroplasty_revision_complete), "\n")

# -----------------------------------------------------------------------------
# 11. NATIONAL SUMMARY WITH RATE-BASED DALYs
# -----------------------------------------------------------------------------

cat("\n[12] Generating national summary with rate-based DALYs...\n")

national_summary <- arthroplasty_revision_complete %>%
  filter(!is.na(gender), !is.na(`Age years categorical`)& icd_group=="need revision") %>%
  group_by(Year, gender, `Age years categorical`,icd_category) %>%
  summarise(
    # Population
    population_total = sum(population_total, na.rm = TRUE),
    
    # Cases
    cases_unadjusted = sum(cases_unadjusted, na.rm = TRUE),
    cases_method1 = sum(method1_cases, na.rm = TRUE),
    cases_method2 = sum(method2_cases, na.rm = TRUE),
    cases_method3 = sum(method3_cases, na.rm = TRUE),
    cases_method1b = sum(method1b_cases, na.rm = TRUE),
    cases_method5 = sum(method5_cases, na.rm = TRUE),
    cases_method0 = sum(method0_cases, na.rm=T),
    # Prevalence rates
    prev_unadjusted = round(safe_div(cases_unadjusted, population_total) * 1e5, 3),
    prev_method1 = round(safe_div(cases_method1, population_total) * 1e5, 3),
    prev_method2 = round(safe_div(cases_method2, population_total) * 1e5, 3),
    prev_method3 = round(safe_div(cases_method3, population_total) * 1e5, 3),
    prev_method1b = round(safe_div(cases_method1b, population_total) * 1e5, 3),
    prev_method5 = round(safe_div(cases_method5, population_total) * 1e5, 3),
    prev_method0 =round(safe_div(cases_method0, population_total)*1e5,3),
    # Deaths
    deaths_unadjusted = sum(deaths_unadjusted, na.rm = TRUE),
    deaths_method1 = sum(deaths_method1, na.rm = TRUE),
    deaths_method2 = sum(deaths_method2, na.rm = TRUE),
    deaths_method3 = sum(deaths_method3, na.rm = TRUE),
    deaths_method1b = sum(deaths_method1b, na.rm = TRUE),
    deaths_method5 = sum(deaths_method5, na.rm = TRUE),
    deaths_method0 = sum(deaths_method0, na.rm = TRUE),
    # Crude YLD
    yld_unadjusted_crude = sum(yld_unadjusted_crude, na.rm = TRUE),
    yld_method1_crude = sum(yld_method1_crude, na.rm = TRUE),
    yld_method2_crude = sum(yld_method2_crude, na.rm = TRUE),
    yld_method3_crude = sum(yld_method3_crude, na.rm = TRUE),
    yld_method1b_crude = sum(yld_method1b_crude, na.rm = TRUE),
    yld_method5_crude = sum(yld_method5_crude, na.rm = TRUE),
    yld_method0_crude = sum(yld_method0_crude, na.rm = TRUE),
    
    # Rate-based YLD
    yld_unadjusted = sum(yld_unadjusted, na.rm = TRUE),
    yld_method1 = sum(yld_method1, na.rm = TRUE),
    yld_method2 = sum(yld_method2, na.rm = TRUE),
    yld_method3 = sum(yld_method3, na.rm = TRUE),
    yld_method1b = sum(yld_method1b, na.rm = TRUE),
    yld_method5 = sum(yld_method5, na.rm = TRUE),
    yld_method0 = sum(yld_method0, na.rm = TRUE),
    # Crude YLL
    yll_unadjusted_crude = sum(yll_unadjusted_crude, na.rm = TRUE),
    yll_method1_crude = sum(yll_method1_crude, na.rm = TRUE),
    yll_method2_crude = sum(yll_method2_crude, na.rm = TRUE),
    yll_method3_crude = sum(yll_method3_crude, na.rm = TRUE),
    yll_method1b_crude = sum(yll_method1b_crude, na.rm = TRUE),
    yll_method5_crude = sum(yll_method5_crude, na.rm = TRUE),
    yll_method0_crude = sum(yll_method0_crude, na.rm = TRUE),
    
    # Rate-based YLL
    yll_unadjusted = sum(yll_unadjusted, na.rm = TRUE),
    yll_method1 = sum(yll_method1, na.rm = TRUE),
    yll_method2 = sum(yll_method2, na.rm = TRUE),
    yll_method3 = sum(yll_method3, na.rm = TRUE),
    yll_method1b = sum(yll_method1b, na.rm = TRUE),
    yll_method5 = sum(yll_method5, na.rm = TRUE),
    yll_method0 = sum(yll_method0, na.rm = TRUE),
    # Crude DALYs
    dalys_unadjusted_crude = sum(dalys_unadjusted_crude, na.rm = TRUE),
    dalys_method1_crude = sum(dalys_method1_crude, na.rm = TRUE),
    dalys_method2_crude = sum(dalys_method2_crude, na.rm = TRUE),
    dalys_method3_crude = sum(dalys_method3_crude, na.rm = TRUE),
    dalys_method1b_crude = sum(dalys_method1b_crude, na.rm = TRUE),
    dalys_method5_crude = sum(dalys_method5_crude, na.rm = TRUE),
    dalys_method0_crude = sum(dalys_method0_crude, na.rm = TRUE),
    # Rate-based DALYs
    dalys_unadjusted = sum(dalys_unadjusted, na.rm = TRUE),
    dalys_method1 = sum(dalys_method1, na.rm = TRUE),
    dalys_method2 = sum(dalys_method2, na.rm = TRUE),
    dalys_method3 = sum(dalys_method3, na.rm = TRUE),
    dalys_method1b = sum(dalys_method1b, na.rm = TRUE),
    dalys_method5 = sum(dalys_method5, na.rm = TRUE),
    dalys_method0 = sum(dalys_method0, na.rm = TRUE),
    
    # DALY rates (per 100,000)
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
# 12. ANNUAL TOTALS WITH RATE-BASED DALYs
# -----------------------------------------------------------------------------

cat("\n[13] Computing annual totals with rate-based DALYs...\n")

annual_totals <- national_summary %>%
  group_by(Year,icd_category) %>%
  summarise(
    # Population
    population = sum(population_total),
    
    # Cases
    cases_unadjusted = sum(cases_unadjusted),
    cases_method1 = sum(cases_method1),
    cases_method2 = sum(cases_method2),
    cases_method3 = sum(cases_method3),
    cases_method1b = sum(cases_method1b),
    cases_method5 = sum(cases_method5),
    
    # Deaths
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
    dalys_unadjusted = round(sum(dalys_unadjusted), 2),
    dalys_method1 = round(sum(dalys_method1), 2),
    dalys_method2 = round(sum(dalys_method2), 2),
    dalys_method3 = round(sum(dalys_method3), 2),
    dalys_method1b = round(sum(dalys_method1b), 2),
    dalys_method5 = round(sum(dalys_method5), 2),
    
    # DALY rates (per 100,000)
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
    `DALYs_Unadjusted_per100k` = daly_rate_unadjusted,
    `DALYs_Method1_per100k` = daly_rate_method1,
    `DALYs_Method2_per100k` = daly_rate_method2,
    `DALYs_Method3_per100k` = daly_rate_method3,
    `DALYs_Method1b_per100k` = daly_rate_method1b,
    `DALYs_Method5_per100k` = daly_rate_method5
  )

cat("\n=== Arthroplasty Revision Annual Totals ===\n")
print(annual_totals)

# -----------------------------------------------------------------------------
# 13. SUMMARY STATISTICS WITH 95% CI AND RATE-BASED DALYs
# -----------------------------------------------------------------------------

cat("\n[14] Computing summary statistics with 95% CI and rate-based DALYs...\n")

# Get total population
total_population <- arthroplasty_revision_complete %>%
  filter(icd_group!="conditions")|>
  # distinct(method0_cases)|>
  pull(method0_cases) %>%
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
  compute_method_summary(arthroplasty_revision_complete |>filter(icd_group!="conditions"), 
                         "cases_unadjusted", "deaths_unadjusted",
                         "yld_unadjusted", "yll_unadjusted", 
                         "dalys_unadjusted", "daly_rate_unadjusted", 
                         "Unadjusted"),
  compute_method_summary(arthroplasty_revision_complete|> filter(icd_group!="conditions"), 
                         "method1_cases", "deaths_method1",
                         "yld_method1", "yll_method1", 
                         "dalys_method1", "daly_rate_method1", 
                         "Method 1 (Facility)"),
  compute_method_summary(arthroplasty_revision_complete|>filter(icd_group!="conditions"), 
                         "method2_cases", "deaths_method2",
                         "yld_method2", "yll_method2", 
                         "dalys_method2", "daly_rate_method2", 
                         "Method 2 (Catchment)"),
  compute_method_summary(arthroplasty_revision_complete|>filter(icd_group!="conditions"), 
                         "method3_cases", "deaths_method3",
                         "yld_method3", "yll_method3", 
                         "dalys_method3", "daly_rate_method3", 
                         "Method 3 (Bed Capacity)"),
  compute_method_summary(arthroplasty_revision_complete|>filter(icd_group!="conditions"), 
                         "method1b_cases", "deaths_method1b",
                         "yld_method1b", "yll_method1b", 
                         "dalys_method1b", "daly_rate_method1b", 
                         "Method 1b (Level 4-6)"),
  compute_method_summary(arthroplasty_revision_complete|>filter(icd_group!="conditions"), 
                         "method5_cases", "deaths_method5",
                         "yld_method5", "yll_method5", 
                         "dalys_method5", "daly_rate_method5", 
                         "Method 5 (MOH 718)"),
  compute_method_summary(arthroplasty_revision_complete|>filter(icd_group!="conditions"), 
                         "method0_cases", "deaths_method0",
                         "yld_method0", "yll_method0", 
                         "dalys_method0", "daly_rate_method0", 
                         "Method 0 (KHIS aggregate adjusted for reporting rate)")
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
  Unadjusted = compute_asr_all_methods(arthroplasty_revision_complete|>filter(icd_group!="conditions"), 
                                       "cases_unadjusted", "deaths_unadjusted", 
                                       "population_total"),
  Method1 = compute_asr_all_methods(arthroplasty_revision_complete|>filter(icd_group!="conditions"), 
                                    "method1_cases", "deaths_method1", 
                                    "population_total"),
  Method2 = compute_asr_all_methods(arthroplasty_revision_complete|>filter(icd_group!="conditions"), 
                                    "method2_cases", "deaths_method2", 
                                    "population_total"),
  Method3 = compute_asr_all_methods(arthroplasty_revision_complete|>filter(icd_group!="conditions"), 
                                    "method3_cases", "deaths_method3", 
                                    "population_total"),
  Method1b = compute_asr_all_methods(arthroplasty_revision_complete|>filter(icd_group!="conditions"), 
                                     "method1b_cases", "deaths_method1b", 
                                     "population_total"),
  Method5 = compute_asr_all_methods(arthroplasty_revision_complete|>filter(icd_group!="conditions"), 
                                    "method5_cases", "deaths_method5", 
                                    "population_total"),
  Method0 = compute_asr_all_methods(arthroplasty_revision_complete|>filter(icd_group!="conditions"), 
                                    "method0_cases", "deaths_method0", 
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

rate_daly_summary <- arthroplasty_revision_complete %>%
  filter(icd_group!="conditions")|>
  group_by(Year) %>%
  summarise(
    Population = sum(method0_cases, na.rm = TRUE),
    `DALY Rate (Unadjusted)` = sum(daly_rate_unadjusted, na.rm = TRUE),
    `DALY Rate (Method 1)` = sum(daly_rate_method1, na.rm = TRUE),
    `DALY Rate (Method 2)` = sum(daly_rate_method2, na.rm = TRUE),
    `DALY Rate (Method 3)` = sum(daly_rate_method3, na.rm = TRUE),
    `DALY Rate (Method 1b)` = sum(daly_rate_method1b, na.rm = TRUE),
    `DALY Rate (Method 5)` = sum(daly_rate_method5, na.rm = TRUE),
    `DALY Rate (Method 0)` = sum(daly_rate_method0, na.rm = TRUE),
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


## Add the intervention number
arthroplasty_revision_complete<-arthroplasty_revision_complete|>
filter(icd_group!="conditions")|>
  mutate(
    `Intervention No`=intervention_code)
national_summary<-national_summary|>
  mutate(
    `Intervention No`=intervention_code
  )
annual_totals<-annual_totals|>  mutate(
  `Intervention No`=intervention_code
)

asr_summary<-asr_summary|>
  mutate(
  `Intervention No`=intervention_code
)
rate_daly_summary<-rate_daly_summary |>
  mutate(
  `Intervention No`=intervention_code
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






# 16.1 Main results
write_sheet(wb, "Arthroplasty_Revision_Complete", arthroplasty_revision_complete1<-rename_burden(arthroplasty_revision_complete)
              )
write_sheet(wb, "National_Summary", national_summary1<-rename_burden(national_summary))
write_sheet(wb, "Annual_Totals", annual_totals1<-rename_burden(annual_totals))
write_sheet(wb, "Summary_by_Method", summary_by_method1<-rename_burden(summary_by_method))
write_sheet(wb, "ASR_Summary", asr_summary1<-rename_burden(asr_summary))
write_sheet(wb, "Rate_DALY_Summary", rate_daly_summary1<-rename_burden(rate_daly_summary))

View(summary_by_method1)

# 16.2 ICD category-specific results

icd_category_summary<-icd_category_summary|>
  mutate(
    `Intervention No`=intervention_code
  )
  
write_sheet(wb, "ICD_Category_Summary", icd_category_summary<-rename_burden(icd_category_summary))

# 16.3 County-level summaries
county_summary <- arthroplasty_revision_complete %>%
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
  arrange(desc(DALYs))
  

write_sheet(wb, "County_Summary", county_summary1<-rename_burden(county_summary))

# 16.4 Method comparison with rates
method_comparison <- arthroplasty_revision_complete %>%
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
      `Intervention No`=intervention_code
    )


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
    "Cases × Disability Weight (0.165)",
    "Deaths × Life Expectancy (KNBS)",
    "YLL + YLD (Crude counts)",
    "Prevalence (per 100,000) × Disability Weight (0.165)",
    "Death Rate (per 100,000) × Life Expectancy",
    "YLL Rate + YLD Rate (per 100,000)",
    "Exact Mid-P Poisson (95% CI)",
    "Levin's Formula: P(RR-1)/[P(RR-1)+1]",
    "Direct Age-Standardization (pop_lookup reference)",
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
cat("ARTHROPLASTY REVISION - BURDEN OF DISEASE - FINAL SUMMARY\n")
cat(rep("=", 100), "\n\n", sep = "")

# Key findings
cat("📊 KEY FINDINGS:\n")
cat("  Disease:", DISEASE_CONFIG$label, "\n")
cat("  ICD-11:", DISEASE_CONFIG$icd11, "\n")
cat("  Disability Weight:", DISEASE_CONFIG$dw, "\n")
cat("  Total Records:", nrow(arthroplasty_revision_raw), "\n")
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
cat("    ✓ Arthroplasty_Revision_Complete - Full dataset with rates\n")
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
  View(arthroplasty_revision_complete)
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
#                      paste0("Arthroplasty_Revision_Workspace_", OUTPUT_CONFIG$date_stamp, ".RData")))

# =============================================================================
# END OF ANALYSIS - ARTHROPLASTY REVISION BURDEN OF DISEASE
# =============================================================================


## =================================================
## Begin Visualizations ==============


# ===========================================
## Do the visualizations for the prevalence and DALYS for each method having the maps of prevalence and Barplots for the cases estimated with map being side by side with the barplot for each method and each year and combined years then you should start with the overall summary statistices age distribution, gender, morbidity and mortalities  
ken_shp<-sf::st_read("kenya_shape_files/gadm41_KEN_1.shp")|>
  mutate(
    county=gsub(
      "-"," ",NAME_1
    )
    )

# Distribution of asthma by age and gender and reported facilities that people visited
pyramid_data <- arthroplasty_revision_complete1 %>%
group_by(gender,icd_category,
         `Age years categorical`,Year) %>%
  
  summarise(
    cases=sum(KHIS_aggregate_cases)
  )|>
  # get the sum of cases at KHIS aggregate 
  
  
  group_by(icd_category,`Age years categorical`) %>%
  mutate(percent = cases / sum(cases) * 100) %>%    # optional: percentage within age group
  ungroup()

# For a pyramid, we need positive values for females, negative for males
pyramid_plot <- pyramid_data %>%
  mutate(n_male   = ifelse(gender == "male",   cases, NA),
         n_female = ifelse(gender == "female",  -cases, NA))

# Plot using ggplot
ggplot(pyramid_plot|>
         filter(!is.na(`Age years categorical`)), aes(x = `Age years categorical`)) +
  geom_col(aes(y = n_male), fill = "skyblue", width = 0.7) +   # males to the left
  geom_col(aes(y = n_female), fill = "salmon", width = 0.7) +  # females to the right
  coord_flip() +                                 # horizontal bars
  labs(
    title = "Distribution of cases by age group and gender",
    x = "Age group", y = "Number of cases",
    caption = "Source: KHIS Agggragate 2024-2025"
  ) +
  scale_y_continuous(labels = abs) +             # remove minus signs on axis
  
  facet_wrap(~Year, scale ="free_x", ncol=1)+
  theme_minimal(base_size = 11) +
  theme(
    plot.title = element_text(face = "bold", size = 18),
    strip.text = element_text(face = "bold", size = 16),
    legend.position = "bottom",
    axis.title.x = element_text(size = 16, face = "bold"),
    axis.title.y = element_text(size=16, face = "bold"),
    axis.text.x = element_text(size=14),
    axis.text.y = element_text(size = 14)
    )


# 1. Compute national prevalence  per year=2025 (mean of county rates)
# ------------------------------------------------------------

# Single sf data frame, all years stacked so each layer can filter to its year.
# No pejoin of geometry between data frames; we draw ken_shp_norm twice — once
# for the outline, once for the fill.

plot_disease_year <- function(ken_shp,        # sf of all counties (47 polygons)
                              prev_df,        # plain tibble: Year, county, cases, prevalence
                              year_val,
                              cases_col,
                              prev_col,
                              national_prev_val,
                              title_prefix,
                              color_scale_option = "plasma") {
  
  cases_sym <- sym(cases_col); prev_sym <- sym(prev_col)
  
  # --- Bar plot data (no geometry needed) ---
  bar_yr <- prev_df |>
    filter(Year == year_val) |>
    mutate(bar_color = if_else(!!prev_sym > national_prev_val,
                               "#75aae1", "steelblue"),
           county    = fct_reorder(county, !!cases_sym))
  
  # --- Map: base + overlay pattern ---
  # 1. base = ken_shp with no fill (every county outlined)
  # 2. overlay = ken_shp |>\u00a0left_join(prev_df|>\u00a0filter(Year==year_val), by="county")
  #    \u2192 gives us the join *only for the choropleth fill*, never for prev_df itself.
  overlay_yr <- ken_shp |>
    left_join(prev_df |> filter(Year == year_val), by = "county") |>
    mutate(has_data = !is.na(!!prev_sym))
  
  p_bar <- ggplot(bar_yr, aes(x = county, y = !!cases_sym, fill = bar_color)) +
    geom_col(alpha = 0.8, width = 0.7) +
    scale_fill_identity() +
    coord_flip() +
    labs(title = paste(title_prefix, "— cases per county,", year_val),
         x = NULL, y = "Number of cases") +
    theme_minimal() +
    theme(panel.grid.major.y = element_blank(),
          panel.grid.minor    = element_blank(),
          plot.title          = element_text(hjust = 0.5, size = 12))
  
  p_map <- ggplot(overlay_yr) + 
    geom_sf(aes(geometry = geometry), fill = NA, color = "grey40", linewidth = 0.3) + 
    geom_sf(aes(fill = !!prev_sym, geometry = geometry),          color = "grey40", linewidth = 0.2) +  
    scale_fill_viridis_c(option = color_scale_option, na.value = "grey90", 
                         name = "Prevalence\nper 100,000") + 
    labs(title = paste(title_prefix, "— prevalence,", year_val)) +  theme_void() + 
    theme(plot.title  = element_text(hjust = 0.5, size = 12, 
                                     margin = margin(t = -8, b = 12)),
          legend.title = element_text(size = 10),  
          legend.text  = element_text(size = 9))
  
  p_bar + 
    p_map + 
    plot_layout(widths = c(0.4, 0.6),
                heights = c(15,15)) +
    plot_annotation(
      # title    = paste(title_prefix, "—", year_val),
      # subtitle = paste0("Grey counties have no data; red bars: prevalence > national avg (",
                        # round(national_prev_val, 3), "/100k)")
    )
}


# 1. Make prev_df a plain tibble \u2014 no geometry, ever.
prev_df <- arthroplasty_revision_complete1 |>
  group_by(Year, county) |>
  summarise(
    KHIS_aggregate_cases = sum(KHIS_aggregate_cases, na.rm = TRUE),
    prev_KHIS_aggregate  = safe_div(sum(KHIS_aggregate_cases),sum(population_total))*1e5,
    .groups = "drop"
  )

# 2. Clean shape file \u2014 keep one polygon per county, normalised county name.
county_alias <- c(
  "Nairobi City"    = "Nairobi",
  "Muranga"         = "Murang'a",
  "Trans Nzoia"     = "Trans Nzoia",
  "Tharaka Nithi"   = "Tharaka-Nithi",
  "Taita Taveta"    = "Taita-Taveta",
  "Elgeyo Marakwet" = "Keiyo Marakwet",
  "Keiyo Marakwet"  = "Elgeyo Marakwet",
  .default = unique(ken_shp$county)  # catches typos safely
)

ken_shp_norm <- ken_shp |>
  mutate(county = str_squish(str_trim(gsub("-", " ", NAME_1)))) |>
  mutate(county = recode(county, !!!county_alias)) |>
  group_by(county) |>
  summarise(geometry = sf::st_union(geometry), .groups = "drop") |>
  sf::st_as_sf() |>
  sf::st_make_valid()

# 3. National prevalence (no geometry)
national_prev <- arthroplasty_revision_complete1 |>
  group_by(Year) |>
  summarise(national_prev_100k = mean(prev_KHIS_aggregate, na.rm = TRUE),
            .groups = "drop")

# 4. Loop
dir.create("plots", showWarnings = FALSE)
unique_years <- sort(unique(prev_df$Year))

for (yr in unique_years) {
  nat_prev <- national_prev |>
    filter(Year == yr) |>
    pull(national_prev_100k)
  
  p_plot <- plot_disease_year(
    ken_shp           = ken_shp_norm,
    prev_df           = prev_df,
    year_val          = yr,
    cases_col         = "KHIS_aggregate_cases",
    prev_col          = "prev_KHIS_aggregate",
    national_prev_val = nat_prev,
    title_prefix      = "INTERV-2026-03-26-0010 — arthroplasty revision\n\n",
    color_scale_option = "plasma"
  )
  
  ggsave(paste0("plots/INTERV-2026-03-26-0010_", yr, ".png"),
         plot = p_plot, width = 12, height = 15, dpi = 300)
  cat("Saved plots/INTERV-2026-03-26-0010_", yr, ".png\n", sep = "")
}


## Overall (all‑years) plot =====================================================
overall_national_prev <- mean(national_prev$national_prev_100k, na.rm = TRUE)

overall_df <- prev_df |>
  group_by(county) |>
  summarise(
    KHIS_aggregate_cases = sum(KHIS_aggregate_cases, na.rm = TRUE),
    prev_KHIS_aggregate  = mean(prev_KHIS_aggregate, na.rm = TRUE),
    .groups = "drop"
  ) |>
  mutate(Year = "Overall")

p_overall <- plot_disease_year(
  ken_shp           = ken_shp_norm,
  prev_df           = overall_df,
  year_val          = "Overall",
  cases_col         = "KHIS_aggregate_cases",
  prev_col          = "prev_KHIS_aggregate",
  national_prev_val = overall_national_prev,
  title_prefix      = "INTERV-2026-03-26-0010 — arthroplasty revision\n\n",
  color_scale_option = "plasma"
)

ggsave("plots/INTERV-2026-03-26-0010_overall.png",
       p_overall, width = 12, height = 16, dpi = 300)

