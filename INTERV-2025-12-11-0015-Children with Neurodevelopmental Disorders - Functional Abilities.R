## INTERV-2025-12-11-0015-Children with Neurodevelopmental Disorders - Functional Abilities
## ICD-11 codes. 6a0[0-4] for children aged 0-14 years -Children (0–14 years) diagnosed with neurodevelopmental disorders requiring occupational therapy, including:
## Autism Spectrum Disorder,
## Developmental Motor Coordination Disorder,
## Developmental Learning Disorder,
## Disorders of Intellectual Development, and 
## Developmental Speech or Language Disorders.

# =============================================================================
# DISEASE: Mental health condition for the s
# ICD-11: 6a00,6a01,6a02,6a03,6a04
# DISABILITY WEIGHT: 0.324 (GBD 2019)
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

source("master_cleaning.R")

# -----------------------------------------------------------------------------
# 2. DISEASE-SPECIFIC CONSTANTS
# -----------------------------------------------------------------------------

DISEASE_CONFIG <- list(
  code_pattern = "6a0",
  label = "Neurodevelopmental",
  icd11 = "6a2",
  dw = c(0.778,0.588),
  rr = 1,
  year_start = 2022,
  year_end = 2025,
  dw_source = "GBD 2021",
  rr_source = "GBD 2021",
  methods = c("Unadjusted", "M1_Facility", "M2_Catchment", 
              "M3_BedCapacity", "M1b_Level4-6", "M5_MOH718","M0_KHIS_aggregate")
  
)

# Output configuration
OUTPUT_CONFIG <- list(
  dir = "Outputs",
  prefix = "Neurodevelopmental",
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
STRATA_KEYS <- c("county",
                 "Year",
                 "gender",
                 "Age years categorical",
                 "Level4",
                 "M&MCCoD  Reporting Mode"
                 )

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

# Create standardized data frame with all required columns


# -----------------------------------------------------------------------------
# 5. DATA PREPARATION - neurodevelopmental mental health disorders
# -----------------------------------------------------------------------------

## read the disability weights from warehouse
dw<- fread("https://warehouse.cema.africa/api/v2/dataset/gbd-disability-weights/CKmbjJIQYe0?fmt=csv")|>
  janitor::clean_names()

cat("neurodevelopmental mental health - BURDEN OF DISEASE ANALYSIS\n")

DW_FALLBACK_YEAR <- 2023L

dw_neurodevelopmental <- as_tibble(dw) %>%
  mutate(across(c(mean, lower, upper), as.numeric),
         year = as.integer(year)) %>%
  filter(grepl("Autism Spectrum|developmental disorders|cordination|language disorder|Speech|Intellectual|Attention deficit hyperactivity disorder|attention",
               sequela_name, ignore.case = TRUE)) %>%
  mutate(
    gbd_state = case_when(
      grepl("mild",   sequela_name, ignore.case = TRUE) ~ "mild",
      grepl("moderate",sequela_name, ignore.case = TRUE) ~ "moderate",
      grepl("severe",sequela_name, ignore.case = TRUE) ~ "severe"
    )
  ) %>%
  group_by(gbd_state) %>%
  arrange(gbd_state, desc(year)) %>%
  summarise(
    dw        = first(mean),
    dw_lower  = first(lower),
    dw_upper  = first(upper),
    dw_year   = first(year),
    .groups   = "drop"
  )

cat(rep("=", 100), "\n\n", sep = "")

cat("[1] neurodevelopmental  records from DHIS2...\n")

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

# Extract neurodevelopmental records
neurodevelopmental_raw <- df_dfs %>%
  filter(grepl(
    "6a00|6a01|6a02|6a03|6a04",
    Final_Code,
    ignore.case = TRUE
  )) %>%
  mutate(
    `Organisation unit code` = as.character(`Organisation unit code`),
    
    # Categorize by ICD code
    icd_category = case_when(
      grepl("6a00", Final_Code, ignore.case = T)~"6a00 -Disorders of intellectual development",
      grepl("6a01",    Final_Code, ignore.case = TRUE) ~ "6a01    - Developmental speech or language disorders", 
      grepl("6a02",  Final_Code, ignore.case = TRUE) ~ "6a02  - Autism spectrum disorder",                          
      grepl("6a04",    Final_Code, ignore.case = TRUE) ~ "6a04 -Developmental motor coordination disorder",      
      grepl("6a03",    Final_Code, ignore.case = TRUE) ~ "6a03    -  Developmental learning disorder",   
 
      TRUE ~ "Other neurodevelopmental disorders"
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
    Year >= DISEASE_CONFIG$year_start,
    Year <= DISEASE_CONFIG$year_end
  ) %>%
  mutate(gbd_state = case_when(    grepl("6a20|6a21|6a23|6a24", Final_Code, ignore.case = TRUE) ~ "acute",
                                   grepl( "6a22|6a2y|6a2z" , Final_Code,ignore.case=TRUE) ~ "residual",
                                   grepl("6a25",Final_Code ,ignore.case=TRUE)~ "acute",    TRUE 
                                   ~ NA_character_  )) |>
  
  left_join(dw_neurodevelopmental, by = c("gbd_state"))|>
  rename(
    keph_level_name = keph_level_name.x,
    county          = county.x
  )|>
  filter(`Age years`<15)

cat("   Records found:", nrow(neurodevelopmental_raw), "\n")  # FIX: removed extra closing )


# Display ICD code distribution
cat("\n[2] ICD-11 code distribution:\n")
neurodevelopmental_raw %>%
  group_by(gbd_state) %>%
  summarise(Count = n(), .groups = "drop") %>%
  arrange(desc(Count)) %>%
  pivot_wider(names_from = gbd_state, values_from = Count)

# Display age distribution
cat("\n[3] Age distribution:\n")
neurodevelopmental_raw %>%
  group_by(`Age years categorical`) %>%
  summarise(Count = n(), .groups = "drop") %>%
  print()

# Display gender distribution
cat("\n[4] Gender distribution:\n")
neurodevelopmental_raw %>%
  group_by(Level4) %>%
  summarise(Count = n(), .groups = "drop") %>%
  print()

# Display reporting mode distribution
cat("\n[5] Reporting mode distribution:\n")
neurodevelopmental_raw %>%
  group_by(`M&MCCoD  Reporting Mode`,Level4) %>%
  summarise(Count = n(), .groups = "drop") %>%
  print()

# -----------------------------------------------------------------------------
# 6. CASE ESTIMATION METHODS
# -----------------------------------------------------------------------------


# -----------------------------------------------------------------------------
# 6a. KHIS AGGREGATE DATA TRIANGULATION
# -----------------------------------------------------------------------------

cat("\n[3] Loading KHIS aggregate data for triangulation...\n")

# 6a. Tracker summary by strata
summary_neurodevelopmental <-neurodevelopmental_raw %>%
  count(Year,
        county,
        gender,
        `Age years categorical`,
        `M&MCCoD  Reporting Mode`,
        Level4
      ) %>%
  ungroup() %>%
  arrange(`M&MCCoD  Reporting Mode`
          )

# 6b. County-level totals (2022 onwards)
county_summary <- summary_neurodevelopmental %>%
  group_by(Year, county) %>%
  summarise(cases = sum(n), .groups = "drop") %>%
  ungroup()
# 6c. KHIS aggregate with reporting rate
cat("   Reading KHIS neurodevelopmental data...\n")


# population_1 <- population1 %>%
#   full_join(deliveries_clean, by = c("year_le" = "year", "county" = "county"))
rr <- fread(  "Reporting rates 711,Mental health and MOH 750.csv",
              header = TRUE)

reporting_rate<-rr|>pivot_longer(
  cols = -c(county,dataname),
  values_to = "rate",
  names_to = 'year'
)|>
  filter(between(year,2022,2026))
rm(rr)

population_denominator<-readr::read_csv("neurodevelopmental_data.csv")|>
  filter(between(periodid,2022,2025))|>
  rename(Year=periodid,
         county=organisationunitname)|>
  ungroup()|>
  mutate(county=gsub(" County","",county))|>
  
  mutate(
    ## Replace NAs in neurodevelopmental with new and old cases
    
    
    neurodevelopmental_disorder=case_when(is.na(`MOH_744A_No. of Neurodevelopmental / Developmental disorders`)~
                                            coalesce(`MOH 711 Rev 2020_Children under five years with delayed developmental milestones`,0)+
                                            coalesce(`MOH 515 Rev 2020_Children with delayed developmental milestones referred`,0)+
                                            coalesce(`MOH 750_No. of Pediatric Neuro Developmental Disorders`,0)+
                                            coalesce(`MOH 744 Learning Disorder`,0)+
                                            coalesce(`MOH 744 Intellectual Disability`,0)+
                                            coalesce(`MOH_755_No. of children with intellectual disabilities receiving therapeutic play services`,0)+
                                            coalesce(`NCPWD_SUMM_No. of persons with Intellectual Disability`,0)+
                                            coalesce(`MOH 744 Autism Spectrum Disorder`,0),
                                            TRUE~`MOH_744A_No. of Neurodevelopmental / Developmental disorders`)
   # 
   #                                          ,
   #  `MOH 744 neurodevelopmental`=case_when(is.na(`Mental_Neurodevelopmental disorders_1`)~coalesce(`Mental_Neurodevelopmental disorders_Revisit`,0)+
   #                                      coalesce(`Mental_Neurodevelopmental disorders_New`,0)+coalesce(`Mental_Neurodevelopmental disorders_New Visit`,0),
   #                                    TRUE~`Mental_Neurodevelopmental disorders_1`),
   #  
   #  autisim=case_when(
   #    is.na(Autism)~coalesce(
   #      `Autism New Cases`,0)+coalesce(`Autism Old Cases`,0), TRUE~coalesce(Autism)+coalesce(
   #        `Autism New Cases`,0)+coalesce(`Autism Old Cases`,0)
   #    ),
   #  total_autism=case_when(
   #    `MOH 744 Autism Spectrum Disorder`< autisim~autisim+
   #      coalesce(`MOH_755_No. of children with neuro-diversity conditions receiving therapeutic play services(ADHD, Autism)`,0)+
   #      coalesce(`NCPWD_SUMM_No. of persons with Autism Spectrum Disorders`,0),TRUE~coalesce(`MOH 744 Autism Spectrum Disorder`,0)+coalesce(`NCPWD_SUMM_No. of persons with Autism Spectrum Disorders`,0)
   #  ),
   #  total_autism=ifelse(
   #    total_autism<autisim,
   #    autisim,total_autism
   #  ),
   #  
   #  
   # intellectual_disorders=case_when(is.na(`MOH 744 Intellectual Disability`)~coalesce(`MOH_755_No. of children with intellectual disabilities receiving therapeutic play services`,0)+               
   # coalesce(`NCPWD_SUMM_No. of persons with Intellectual Disability`,0),
   # TRUE~`MOH 744 Intellectual Disability`),
   # total_intellectual_disorders=intellectual_disorders+`MOH 744 Intellectual Disability`+`NCPWD_SUMM_No. of persons with Intellectual Disability`,
   #  
   #  ## If missing  spectrum for neurodevelopmental replace with addition of MOH 711 Rev 
   #  khis_cases_agg = `MOH 744 neurodevelopmental`
   #  # khis_cases_agg = case_when(
   #  #   is.na(khis_cases_agg) ~ coalesce(
   #  #     `MOH 711 Rev 2020-neurodevelopmental and Pyschotic Disorder`, 0) +  
   #  #     coalesce(`MOH 744 neurodevelopmental`, 0),
   #  #   TRUE ~ khis_cases_agg
   #  # )
  )

names(population_denominator)

## Subset the neurodevelopmental population in the country

denominator<-population_denominator|>
  
  group_by(Year,county)|>
  reframe(total_cases1=sum(neurodevelopmental_disorder,na.rm = T))|>
  mutate(
    county=gsub(" County", "", county)
  )|>
  left_join(
    reporting_rate|>
      mutate(year=as.numeric(year))|>
      filter(grepl("2023",dataname)),
    by=c(
      "county","Year"="year"
    )
  )|>
  mutate(
    rate1=ifelse(
      rate>=1,rate/100,rate
    ),
    khis_adj=round(safe_div(
      total_cases1,rate1),0
)
  )

denominator|>
  group_by(Year,county)|>
  reframe(total=sum(total_cases1))|>
  pivot_wider(names_from = Year,
              values_from = total)|>View()
khis_agg <- copy(denominator)

## Mental health disorders in the country

mental_health<-vroom(
  "mental_health_data.csv.csv"
)|>
  mutate(
    khis_cases_agg_adj=round(`Mental Disorders`/(rate/100),0)
  )|>
  filter(between(periodid,2022,2025))|>
  mutate(
    total_cases_nation=sum(khis_cases_agg_adj),
    .by=c(periodid)
  )|>
  ungroup()|>
  mutate(
    county=gsub(" County","",organisationunitname)
  )|>
  dplyr:: select(
    Year=periodid,county,
    total_cases_nation,
    khis_cases_agg_adj
  )

dfaa<-mental_health|>
  left_join(
    khis_agg |>
      mutate(
        tot_cases_sch_psy=sum(total_cases1),
        .by = Year
      ),
    by=c("Year","county"
         
    )
  )|>
  mutate(
    prop=round(safe_div(tot_cases_sch_psy,total_cases_nation),4)
  )|>
  distinct(
    Year,prop
  )|>
  na.omit()


## Subjecting the proportion to the national mental health disorders

total_cases_estimated<-mental_health|>
  left_join(
    dfaa,
    by="Year"
  )|>
  dplyr::select(
    -total_cases_nation
  )|>
  mutate(
    Schizo_psy=round(prop*khis_cases_agg_adj)
  )

## Total estimated cases joined with with the KHIS aggregate 

khis_agg_est <- total_cases_estimated |>
  left_join(
    khis_agg,
    by = c("Year", "county")
  ) |>
  mutate(
    total_cases1 = case_when(
      is.na(total_cases1) | total_cases1 < Schizo_psy ~ Schizo_psy,
      TRUE ~ total_cases1
    )
  )|>
  ## Counter check the total_cases1 against all the mental health reported cases in each county. If it is greater than all mental health issue then  replace with the neurodevelopmental
  mutate(
    esti_cases_total=case_when(
      khis_cases_agg_adj<total_cases1|khis_cases_agg_adj/total_cases1<2~Schizo_psy,
      TRUE~ total_cases1
    ),
    county=case_when(county=="Muranga"~"Murang'a",TRUE~county)
  )


# 6d. Merge tracker with aggregate to derive multiplying factor
neurodevelopmental_data <- county_summary %>%
  left_join(khis_agg_est, by = c("county","Year")) %>%
  mutate(
    
    esti_cases_total1=rowSums(across(3:7)),
    
    mult_fac = safe_div(esti_cases_total,esti_cases_total1)
  )

# 6e. Distribute aggregate cases using tracker proportions

mtd0_est <- summary_neurodevelopmental %>%
  # filter(group_icd_category!="Total deliveries")|>
  mutate(
    total=sum(n),
    proportion=safe_div(n,total),
    .by=c(Year,county)
  ) %>%
  ungroup() %>%
  left_join(neurodevelopmental_data, by = c("county", "Year")) %>%
  mutate(estimated_cases = round(
    
    esti_cases_total1 * proportion,0)
  ) %>%
  ungroup() %>%
  dplyr::select(
    Year, county, gender, `Age years categorical`, `M&MCCoD  Reporting Mode`,Level4,
    # Level5,
    KHIS_Tracker = n,
    # KHIS_Aggregate = Schizo_psy,
    # preconception_cases=` neurodevelopmental`,
    KHIS_Aggregate_adjusted_cases =  esti_cases_total1,
    multiplying_factor = mult_fac,
    estimated_cases
  ) %>%
  mutate(
    
    multiplying_factor = round(multiplying_factor, 2),
    cases_adjusted=round(KHIS_Tracker*multiplying_factor)
  )


cat("   KHIS triangulation complete\n")

##### =======================================================================================

cat("\n[6] Computing case estimates using all methods...\n")

# Helper to aggregate cases
# Internal helper: aggregate cases by strata
aggregate_cases_pop <- function(df) {
  df %>%
    group_by(
      county,
      Year,
      gender,
      keph_level_name,
      `Age years categorical`,
      `M&MCCoD  Reporting Mode`,Level4
      # ,Level5
      ) %>%
    summarise(cases = sum(number),
              dw=mean(dw,na.rm=TRUE),
              .groups = "drop") %>%
    mutate(
      `M&MCCoD  Reporting Mode` = case_when(
        `M&MCCoD  Reporting Mode` %in% c("Mortality", "Bid", "Unknown") ~ "Mortality",
        TRUE ~ `M&MCCoD  Reporting Mode`
      )
    )
}

## methods

# 7a. Method 1 — Facility-level weighting
mtd1 <- neurodevelopmental_raw %>%
  aggregate_cases_pop() %>%
  left_join(
    weightings %>%
      dplyr::select(county, `Keph level`, weights_by_facility),
    by = c("county", "keph_level_name" = "Keph level")
  ) %>%
  mutate(
    cases_weighted = round(safe_div(cases, weights_by_facility), 0)
  ) %>%
  group_by(county, gender, `Age years categorical`, Year, `M&MCCoD  Reporting Mode`,Level4
           # ,Level5
           ) %>%
  summarise(
    cases_total = sum(cases, na.rm = TRUE),
    estimated_cases_total = sum(cases_weighted, na.rm = TRUE),
    dw=mean(dw,na.rm=TRUE),
    .groups = "drop"
  ) %>%
  left_join(khis_agg_est, by =c("Year","county"))

# 7b. Method 2 — Catchment population weighting
mtd2 <- neurodevelopmental_raw %>%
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
  group_by(county, gender, `Age years categorical`, Year, `M&MCCoD  Reporting Mode`,Level4
           # , Level5
           ) %>%
  summarise(
    cases_total = sum(cases, na.rm = TRUE),
    estimated_cases_total = sum(cases_weighted, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  left_join(khis_agg_est, by =c("Year","county"))

# 7c. Method 3 — Bed capacity weighting
mtd3 <- neurodevelopmental_raw %>%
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
  group_by(county, gender, `Age years categorical`, Year, `M&MCCoD  Reporting Mode`,Level4
           # ,Level5
           ) %>%
  summarise(
    cases_total = sum(cases, na.rm = TRUE),
    estimated_cases_total = sum(cases_weighted, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  left_join(khis_agg_est, by =c("Year","county"))

# 7d. Method 1b — Level 4-6 reporting rate
mtd1b <- neurodevelopmental_raw %>%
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
  group_by(county, gender, `Age years categorical`, Year, `M&MCCoD  Reporting Mode`,Level4
           # ,Level5
           ) %>%
  summarise(
    cases_total = sum(cases, na.rm = TRUE),
    estimated_cases_total = sum(cases_weighted, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  left_join(khis_agg_est, by =c("Year","county")) %>%
  rename(group_icd_category_level6_method = estimated_cases_total)

# 7e. Method 5 — MOH 718 reporting rate
mtd5 <- neurodevelopmental_raw %>%
  aggregate_cases_pop() %>%
  left_join(
    moh_718_rate,
    by = c("Year" = "year", "county")
  ) %>%
  mutate(
    cases_weighted = round(safe_div(cases, rate1 / 100), 0)
  ) %>%
  group_by(county, gender, `Age years categorical`, Year, `M&MCCoD  Reporting Mode`,Level4
           # ,Level5
           ) %>%
  summarise(
    cases_total = sum(cases, na.rm = TRUE),
    estimated_cases_total = sum(cases_weighted, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  left_join(khis_agg_est, by =c("Year","county")) %>%
  rename(MOH_718_reporting_rate = estimated_cases_total)

# 7f. Combine all methods
combined_data <- mtd1 %>%
  left_join(
    mtd2 %>% dplyr::select(-cases_total, -khis_cases_agg_adj,-prop,-Schizo_psy,-total_cases1,-esti_cases_total) %>%
      rename(mtd2 = estimated_cases_total),
    by = c("county" ,
           "Year"   ,
           "gender"  ,
           "Age years categorical"  ,
           "M&MCCoD  Reporting Mode",
           "Level4"
           # ,
           # "Level5"
    )
  ) %>%
  left_join(
    mtd3 %>% dplyr::select(-cases_total, -khis_cases_agg_adj,-prop,-Schizo_psy,-total_cases1,-esti_cases_total) %>%
      rename(mtd3 = estimated_cases_total),
    by = c("county" ,
           "Year"   ,
           "gender"  , 
           "Age years categorical"  ,
           "M&MCCoD  Reporting Mode",
           "Level4"
           # ,"Level5"
    )
  ) %>%
  left_join(
    mtd1b %>% dplyr::select(-cases_total, -khis_cases_agg_adj,-prop,-Schizo_psy,-total_cases1,-esti_cases_total),
    by = c("county" ,
           "Year"   ,
           "gender"  , 
           "Age years categorical"  ,
           "M&MCCoD  Reporting Mode",
           "Level4"
           # ,
           # "Level5"
           )
  ) %>%
  left_join(
    mtd5 %>% dplyr::select(-cases_total, -khis_cases_agg_adj,-prop,-Schizo_psy,-total_cases1,-esti_cases_total),
    by = c("county" , 
           "Year"   ,
           "gender"  ,
           "Age years categorical"  ,
           "M&MCCoD  Reporting Mode",
           "Level4"
           # ,
           # "Level5"
           )
  ) %>%
  left_join(mtd0_est, by = c("county" ,
                             "Year"   ,
                             "gender"  ,
                             "Age years categorical"  ,
                             "M&MCCoD  Reporting Mode",
                             "Level4"
                             # ,
                             # "Level5"
  ))

# 7g. Annual totals by method
cat("\n[5] Annual case totals by method:\n")
combined_data %>%
  group_by(Year,Level4
  ) %>%
  summarise(
    population=sum(unique(KHIS_Aggregate_adjusted_cases),na.rm = T),
    Unadjusted = sum(cases_total, na.rm = TRUE),
    Method1 = sum(estimated_cases_total, na.rm = TRUE),
    Method2 = sum(mtd2, na.rm = TRUE),
    Method3 = sum(mtd3, na.rm = TRUE),
    Method1b = sum(group_icd_category_level6_method, na.rm = TRUE),
    Method5 = sum(MOH_718_reporting_rate, na.rm = TRUE),
    KHIS = sum(estimated_cases, na.rm = TRUE),
    .groups = "drop"
  ) |>
  print()

# -----------------------------------------------------------------------------
# 8. MORBIDITY ANALYSIS (YLD)
# -----------------------------------------------------------------------------

cat("\n[6] Computing morbidity (YLD)...\n")

morbidity_data <- combined_data %>%
  filter(`M&MCCoD  Reporting Mode` == "Morbidity") %>%
  group_by(county, Year, gender, `Age years categorical`,Level4
           # ,Level5
           ) %>%
  summarise(
    # Population
    # Use distinct population - take the first value since it's repeated
    population_total = sum(unique(KHIS_Aggregate_adjusted_cases), na.rm = TRUE),
    cases_unadjusted = sum(cases_total, na.rm = TRUE),
    method1_cases = sum(estimated_cases_total, na.rm = TRUE),
    method2_cases = sum(mtd2, na.rm = TRUE),
    method3_cases = sum(mtd3, na.rm = TRUE),
    method1b_cases = sum(group_icd_category_level6_method, na.rm = TRUE),
    
    method5_cases=sum(MOH_718_reporting_rate, na.rm = T),
    
    method0_cases=sum(estimated_cases,na.rm=T),
    dw=mean(dw,na.rm=TRUE),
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
    # YLD = Prevalence × Disability Weight
    yld_unadjusted = cases_unadjusted * dw,
    yld_method1 = method1_cases * dw,
    yld_method2 = method2_cases * dw,
    yld_method3 = prev_method3 * dw,
    yld_method1b = method1b_cases * dw,
    yld_method5 = method5_cases * dw,
    yld_method0=method0_cases*dw,
    ## YLD prevalence rate
    yld_unadjusted_rate=prev_unadjusted*dw,
    yld_method1_rate=prev_method1*dw,
    yld_method2_rate=prev_method2*dw,
    yld_method3_rate=prev_method3*dw,
    yld_method1b_rate=prev_method1b*dw,
    yld_method5_rate=prev_method5*dw,
    yld_method0_rate=prev_method0*dw
  )




# -----------------------------------------------------------------------------
# 9. MORTALITY ANALYSIS (YLL)
# -----------------------------------------------------------------------------

cat("\n[7] Computing mortality (YLL)...\n")

## Read the life expectancy data and get the columns for computing the yll
library(readr)


life_expectancy <-   fread("https://warehouse.cema.africa/api/v2/dataset/life-expenctancy/CKmbjJIQYe0?fmt=csv" )
## Get the mortality data and compute the yll
mortality_data <- combined_data %>%
  filter(`M&MCCoD  Reporting Mode` == "Mortality") %>%
  group_by(county, Year, gender, `Age years categorical`,Level4
           # ,Level5
           ) %>%
  summarise(
    deaths_unadjusted = sum(cases_total, na.rm = TRUE),
    deaths_method1 = sum(estimated_cases_total, na.rm = TRUE),
    deaths_method2 = sum(mtd2, na.rm = TRUE),
    deaths_method3 = sum(mtd3, na.rm = TRUE),
    deaths_method1b = sum(group_icd_category_level6_method, na.rm = TRUE),
    deaths_method5 = sum(MOH_718_reporting_rate, na.rm = TRUE),
    
    # Population
    # Use distinct population - take the first value since it's repeated
    population = sum(unique(KHIS_Aggregate_adjusted_cases), na.rm = TRUE),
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
# 10. COMPLETE neurodevelopmentals DATAFRAME (DALYs)
# -----------------------------------------------------------------------------

cat("\n[8] Building complete neurodevelopmentals dataframe with DALYs...\n")

neurodevelopmentals_complete <- morbidity_data %>%
  full_join(
    mortality_data,
    by = c("county", "Year", "gender", "Age years categorical","population_total"="population","Level4"
           # ,"Level5"
           )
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

cat("   Complete dataset rows:", nrow(neurodevelopmentals_complete), "\n")

# -----------------------------------------------------------------------------
# 11. NATIONAL SUMMARY
# -----------------------------------------------------------------------------

cat("\n[9] Generating national summary...\n")
pop_data<-neurodevelopmentals_complete|>
  distinct(
    Year,county, population_total,.keep_all = T)|>
  dplyr::select(
    county,
    Year,
    population_total
  )|>
  group_by(Year)|>
  summarise(tt=sum(population_total))


national_summary <- neurodevelopmentals_complete %>%
  filter(!is.na(gender), !is.na(`Age years categorical`) ) %>%
  left_join(pop_data,by=c("Year"))|>
  
  group_by(Year, gender, `Age years categorical`,Level4) %>%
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

# -----------------------------------------------------------------------------
# 12. ANNUAL TOTALS
# -----------------------------------------------------------------------------

cat("\n[10] Computing annual totals...\n")

annual_totals <- national_summary %>%
  
  group_by(Year,Level4) %>%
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

## filter for the neurodevelopmentals  Respiratory distress of newborn totals for the year
cat("\n=== neurodevelopmentals Annual Totals ===\n")


## Annula totals for the neurodevelopmentals  
neurodevelopmentals_annual_totals<-annual_totals|>
  mutate(neurodevelopmentals_total=cases_unadjusted+deaths_unadjusted)



neurodevelopmentals_to_cases<-neurodevelopmentals_annual_totals|>
  dplyr::select(Year,neurodevelopmentals_total,population, deaths_unadjusted,cases_unadjusted)|>
  mutate(
    proportions_cases=neurodevelopmentals_total/population,
    prop_deaths_to_cases=deaths_unadjusted/neurodevelopmentals_total,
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
# total_population <- neurodevelopmentals_complete %>%
#   filter(!is.na(group_icd_category)) %>%
#   group_by(Year) %>%
#   pull(population_total) %>%
#   sum(na.rm = TRUE)*0.5

## Total population across all years
total_population <- neurodevelopmentals_complete %>%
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
  
  compute_method_summary(neurodevelopmentals_complete, "cases_unadjusted", "deaths_unadjusted",
                         "yld_unadjusted", "yll_unadjusted", "dalys_unadjusted",
                         "daly_rate_unadjusted", "Unadjusted"),
  
  compute_method_summary(neurodevelopmentals_complete, "cases_unadjusted", "deaths_unadjusted",
                         "yld_unadjusted", "yll_unadjusted", "dalys_unadjusted",
                         "daly_rate_unadjusted", "Unadjusted"),
  compute_method_summary(neurodevelopmentals_complete, "method1_cases", "deaths_method1",
                         "yld_method1", "yll_method1", "dalys_method1",
                         "daly_rate_method1", "Method 1 (Facility)"),
  compute_method_summary(neurodevelopmentals_complete, "method2_cases", "deaths_method2",
                         "yld_method2", "yll_method2", "dalys_method2",
                         "daly_rate_method2", "Method 2 (Catchment)"),
  compute_method_summary(neurodevelopmentals_complete, "method3_cases", "deaths_method3",
                         "yld_method3", "yll_method3", "dalys_method3",
                         "daly_rate_method3", "Method 3 (Bed Capacity)"),
  compute_method_summary(neurodevelopmentals_complete, "method1b_cases", "deaths_method1b",
                         "yld_method1b", "yll_method1b", "dalys_method1b",
                         "daly_rate_method1b", "Method 1b (Level 4-6)"),
  compute_method_summary(neurodevelopmentals_complete, "method5_cases", "deaths_method5",
                         "yld_method5", "yll_method5", "dalys_method5",
                         "daly_rate_method5", "Method 5 (MOH 718)"),
  compute_method_summary(neurodevelopmentals_complete, "method0_cases", "deaths_method0",
                         "yld_method0", "yll_method0", "dalys_method0",
                         "daly_rate_method0", "Method 0 KHIS Aggregate")
)

# -----------------------------------------------------------------------------
# 14. AGE-STANDARDIZED RATES
# -----------------------------------------------------------------------------

cat("\n[12] Computing age-standardized rates...\n")

#' Compute ASR for all methods
compute_asr_all_methods <- function(data, case_col,khis_col, death_col, pop_col) {
  
  # ASR for cases
  asr_cases <- data %>%
    group_by(`Age years categorical`,Level4) %>%
    summarise(
      cases = sum(.data[[case_col]], na.rm = TRUE),
      khis_agg=sum(.data[[khis_co]], na.rm = TRUE),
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
  Unadjusted = compute_asr_all_methods(neurodevelopmentals_complete, "cases_unadjusted", "deaths_unadjusted", "population_total"),
  Method1 = compute_asr_all_methods(neurodevelopmentals_complete, "method1_cases", "deaths_method1", "population_total"),
  Method2 = compute_asr_all_methods(neurodevelopmentals_complete, "method2_cases", "deaths_method2", "population_total"),
  Method3 = compute_asr_all_methods(neurodevelopmentals_complete, "method3_cases", "deaths_method3", "population_total"),
  Method1b = compute_asr_all_methods(neurodevelopmentals_complete, "method1b_cases", "deaths_method1b", "population_total"),
  Method5 = compute_asr_all_methods(neurodevelopmentals_complete, "method5_cases", "deaths_method5", "population_total"),
  Method0 = compute_asr_all_methods(neurodevelopmentals_complete, "method0_cases", "deaths_method0", "population_total")
)

# Format ASR results
asr_summary <- tibble(
  Method = names(asr_results),
  `ASR Prevalence` = map_dbl(asr_results, ~ .x$asr_cases),
  `ASR Mortality` = map_dbl(asr_results, ~ .x$asr_deaths)
)



## Compute by level of disease. =============================


## lEVEL 4 SUMMARY

## ================================================================

# =============================================================================
# 1. CLEAN DATA – convert all numeric columns
# =============================================================================


# =============================================================================
# 0. LOAD REQUIRED PACKAGES
# =============================================================================
library(dplyr)
library(purrr)      # for map_dbl
library(tidyr)      # for pivot_longer (optional, used in diagnostic)

# =============================================================================
# 1. ROBUST DATA CLEANING (auto-detects population column)
# =============================================================================

#' Clean a vector to numeric (handles factors, commas, spaces)
clean_to_numeric <- function(x) {
  if (is.factor(x)) x <- as.character(x)
  x <- gsub("[^0-9.-]", "", x)   # remove everything except digits, minus, decimal
  as.numeric(x)
}

# ---- Detect population column ----
pop_candidates <- grep("pop", names(neurodevelopmentals_complete), value = TRUE, ignore.case = TRUE)
if (length(pop_candidates) == 0) {
  warning("No column containing 'pop' found. Please specify the correct population column name in pop_col.")
  pop_col_name <- NULL   # will be handled later
} else {
  # Use the first match (you may want to choose the most appropriate)
  pop_col_name <- pop_candidates[1]
  message("Using population column: ", pop_col_name)
}

# ---- Identify all columns that might be used (cases, deaths, yld, yll, dalys, daly_rate) ----
used_pattern <- "^(cases|deaths|yld|yll|dalys|daly_rate)"
used_cols <- grep(used_pattern, names(neurodevelopmentals_complete), value = TRUE)

# Combine with population column (if found)
all_cols_to_clean <- c(pop_col_name, used_cols)
all_cols_to_clean <- all_cols_to_clean[!is.na(all_cols_to_clean)]   # remove NULL/NA

# ---- Apply cleaning only to columns that actually exist ----
if (length(all_cols_to_clean) > 0) {
  neurodevelopmentals_complete <- neurodevelopmentals_complete %>%
    mutate(across(any_of(all_cols_to_clean), clean_to_numeric))
}

# Optional: check which columns are still non-numeric (for debugging)
# non_numeric <- neurodevelopmentals_complete %>%
#   select(any_of(all_cols_to_clean)) %>%
#   summarise(across(everything(), ~ !is.numeric(.))) %>%
#   pivot_longer(everything(), names_to = "column", values_to = "not_numeric") %>%
#   filter(not_numeric)
# if (nrow(non_numeric) > 0) {
#   warning("Some columns could not be converted to numeric: ",
#           paste(non_numeric$column, collapse = ", "))
# }

# =============================================================================
# 2. FUNCTION: compute summary by Level4 (with KHIS)
# =============================================================================

#' Compute comprehensive summary for a method, grouped by Level4
#'
#' @param data          Data frame
#' @param group_col     Grouping column (default: "Level4")
#' @param pop_col       Name of the population column (must exist in data)
#' @param case_col      Main case column
#' @param death_col     Main death column
#' @param case_khis_col KHIS case column
#' @param death_khis_col KHIS death column
#' @param yld_col       YLD column
#' @param yll_col       YLL column
#' @param daly_col      DALY column
#' @param daly_rate_col DALY rate column
#' @param method_name   Label for the method
#'
#' @return A tibble with one row per group and method.
#' @export
#'
compute_method_summary_by_level4 <- function(data, 
                                             group_col = "Level4",
                                             pop_col = "population",
                                             case_col, death_col,
                                             case_khis_col, death_khis_col,
                                             yld_col, yll_col, 
                                             daly_col, daly_rate_col,
                                             method_name) {
  
  # Check that pop_col exists
  if (!pop_col %in% names(data)) {
    stop("Population column '", pop_col, "' not found in data. Please specify the correct pop_col.")
  }
  
  # Group by the specified column and compute totals for each group
  grouped <- data %>%
    group_by(!!sym(group_col)) %>%
    summarise(
      total_population = sum(!!sym(pop_col), na.rm = TRUE),
      total_cases = sum(!!sym(case_col), na.rm = TRUE),
      total_khis_cases = sum(!!sym(case_khis_col), na.rm = TRUE),
      total_deaths = sum(!!sym(death_col), na.rm = TRUE),
      total_khis_deaths = sum(!!sym(death_khis_col), na.rm = TRUE),
      total_yld = sum(!!sym(yld_col), na.rm = TRUE),
      total_yll = sum(!!sym(yll_col), na.rm = TRUE),
      total_dalys = sum(!!sym(daly_col), na.rm = TRUE),
      total_daly_rate = sum(!!sym(daly_rate_col), na.rm = TRUE),
      .groups = "drop"
    )
  
  # Compute confidence intervals for each group
  grouped <- grouped %>%
    rowwise() %>%
    mutate(
      ci_cases = list(poisson_ci(total_cases)),
      ci_deaths = list(poisson_ci(total_deaths)),
      ci_khis_cases = list(poisson_ci(total_khis_cases)),
      ci_khis_deaths = list(poisson_ci(total_khis_deaths)),
      ci_dalys = list(poisson_ci(round(total_dalys))),
      ci_yld = list(poisson_ci(round(total_yld))),
      ci_yll = list(poisson_ci(round(total_yll)))
    ) %>%
    ungroup()
  
  # Extract CI bounds
  grouped <- grouped %>%
    mutate(
      cases_lo = map_dbl(ci_cases, "lo"),
      cases_hi = map_dbl(ci_cases, "hi"),
      cases_khis_lo = map_dbl(ci_khis_cases, "lo"),
      cases_khis_hi = map_dbl(ci_khis_cases, "hi"),
      deaths_lo = map_dbl(ci_deaths, "lo"),
      deaths_hi = map_dbl(ci_deaths, "hi"),
      deaths_khis_lo = map_dbl(ci_khis_deaths, "lo"),
      deaths_khis_hi = map_dbl(ci_khis_deaths, "hi"),
      dalys_lo = map_dbl(ci_dalys, "lo"),
      dalys_hi = map_dbl(ci_dalys, "hi"),
      yld_lo = map_dbl(ci_yld, "lo"),
      yld_hi = map_dbl(ci_yld, "hi"),
      yll_lo = map_dbl(ci_yll, "lo"),
      yll_hi = map_dbl(ci_yll, "hi")
    )
  
  # Compute rates and their CIs
  grouped <- grouped %>%
    mutate(
      # Main prevalence
      crude_prev = safe_div(total_cases, total_population) * 1e5,
      prev_lo = safe_div(cases_lo, total_population) * 1e5,
      prev_hi = safe_div(cases_hi, total_population) * 1e5,
      
      # KHIS prevalence
      crude_khis_prev = safe_div(total_khis_cases, total_population) * 1e5,
      khis_prev_lo = safe_div(cases_khis_lo, total_population) * 1e5,
      khis_prev_hi = safe_div(cases_khis_hi, total_population) * 1e5,
      
      # Main mortality
      mortality_rate = safe_div(total_deaths, total_population) * 1e5,
      mort_lo = safe_div(deaths_lo, total_population) * 1e5,
      mort_hi = safe_div(deaths_hi, total_population) * 1e5,
      
      # KHIS mortality
      mortality_khis_rate = safe_div(total_khis_deaths, total_population) * 1e5,
      khis_mort_lo = safe_div(deaths_khis_lo, total_population) * 1e5,
      khis_mort_hi = safe_div(deaths_khis_hi, total_population) * 1e5,
      
      # CFR (main and KHIS)
      cfr = safe_div(total_deaths, total_cases + total_deaths) * 100,
      cfr_khis = safe_div(total_khis_deaths, total_khis_cases + total_khis_deaths) * 100,
      
      # DALY rate (per 100k)
      daly_rate = safe_div(total_dalys, total_population),
      daly_rate_lo = safe_div(dalys_lo, total_population) * 1e5,
      daly_rate_hi = safe_div(dalys_hi, total_population) * 1e5,
      
      # PAF using Levin's formula
      paf = levin_paf(total_cases, total_population, DISEASE_CONFIG$rr),
      paf_lo = levin_paf(cases_lo, total_population, DISEASE_CONFIG$rr),
      paf_hi = levin_paf(cases_hi, total_population, DISEASE_CONFIG$rr)
    )
  
  # Format and return results
  grouped %>%
    mutate(
      Method = method_name,
      Cases = fmt_ci_n(total_cases, cases_lo, cases_hi),
      Deaths = fmt_ci_n(total_deaths, deaths_lo, deaths_hi),
      Cases_KHIS = fmt_ci_n(total_khis_cases, cases_khis_lo, cases_khis_hi),
      Deaths_KHIS = fmt_ci_n(total_khis_deaths, deaths_khis_lo, deaths_khis_hi),
      YLD = fmt_ci_n(total_yld, yld_lo, yld_hi),
      YLL = fmt_ci_n(total_yll, yll_lo, yll_hi),
      DALYs = fmt_ci_n(total_dalys, dalys_lo, dalys_hi),
      `DALY Rate (per 100k)` = fmt_ci(daly_rate, daly_rate_lo, daly_rate_hi),
      Prevalence = fmt_ci(crude_prev, prev_lo, prev_hi),
      `Prevalence_KHIS` = fmt_ci(crude_khis_prev, khis_prev_lo, khis_prev_hi),
      Mortality = fmt_ci(mortality_rate, mort_lo, mort_hi),
      `Mortality_KHIS` = fmt_ci(mortality_khis_rate, khis_mort_lo, khis_mort_hi),
      CFR = fmt_ci_p(cfr, 
                     safe_div(deaths_lo, total_cases + total_deaths) * 100,
                     safe_div(deaths_hi, total_cases + total_deaths) * 100),
      `CFR_KHIS` = fmt_ci_p(cfr_khis,
                            safe_div(deaths_khis_lo, total_khis_cases + total_khis_deaths) * 100,
                            safe_div(deaths_khis_hi, total_khis_cases + total_khis_deaths) * 100),
      PAF = fmt_ci_p(paf, paf_lo, paf_hi),
      `Total DALY Rate` = total_daly_rate
    ) %>%
   dplyr:: select(!!sym(group_col), Method, Cases, Deaths, Cases_KHIS, Deaths_KHIS,
           YLD, YLL, DALYs, `DALY Rate (per 100k)`,
           Prevalence, `Prevalence_KHIS`, Mortality, `Mortality_KHIS`,
           CFR, `CFR_KHIS`, PAF, `Total DALY Rate`)
}

# =============================================================================
# 3. COMPUTE SUMMARIES FOR ALL METHODS
#    → IMPORTANT: set pop_col to the ACTUAL population column name in your data
# =============================================================================

# ---- If your population column is named "Population" (capital P), use pop_col = "Population" ----
# ---- If it's "pop" or something else, adjust accordingly ----
# The automatic detection found a candidate, but we still need to pass it explicitly.

# For example, if the detected name is "Population":
pop_col_actual <- pop_col_name   # from the detection above (or manually set)

summary_by_method_level4 <- bind_rows(
  
  # Unadjusted
  compute_method_summary_by_level4(
    data = neurodevelopmentals_complete,
    group_col = "Level4",
    pop_col = pop_col_actual,          # <--- use the detected name
    case_col = "cases_unadjusted",
    death_col = "deaths_unadjusted",
    case_khis_col = "cases_unadjusted",
    death_khis_col = "deaths_unadjusted",
    yld_col = "yld_unadjusted",
    yll_col = "yll_unadjusted",
    daly_col = "dalys_unadjusted",
    daly_rate_col = "daly_rate_unadjusted",
    method_name = "Unadjusted"
  ),
  
  # Method 1 (Facility)
  compute_method_summary_by_level4(
    data = neurodevelopmentals_complete,
    group_col = "Level4",
    pop_col = pop_col_actual,
    case_col = "method1_cases",
    death_col = "deaths_method1",
    case_khis_col = "method1_cases",
    death_khis_col = "deaths_method1",
    yld_col = "yld_method1",
    yll_col = "yll_method1",
    daly_col = "dalys_method1",
    daly_rate_col = "daly_rate_method1",
    method_name = "Method 1 (Facility)"
  ),
  
  # Method 2 (Catchment)
  compute_method_summary_by_level4(
    data = neurodevelopmentals_complete,
    group_col = "Level4",
    pop_col = pop_col_actual,
    case_col = "method2_cases",
    death_col = "deaths_method2",
    case_khis_col = "method2_cases",
    death_khis_col = "deaths_method2",
    yld_col = "yld_method2",
    yll_col = "yll_method2",
    daly_col = "dalys_method2",
    daly_rate_col = "daly_rate_method2",
    method_name = "Method 2 (Catchment)"
  ),
  
  # Method 3 (Bed Capacity)
  compute_method_summary_by_level4(
    data = neurodevelopmentals_complete,
    group_col = "Level4",
    pop_col = pop_col_actual,
    case_col = "method3_cases",
    death_col = "deaths_method3",
    case_khis_col = "method3_cases",
    death_khis_col = "deaths_method3",
    yld_col = "yld_method3",
    yll_col = "yll_method3",
    daly_col = "dalys_method3",
    daly_rate_col = "daly_rate_method3",
    method_name = "Method 3 (Bed Capacity)"
  ),
  
  # Method 1b (Level 4-6)
  compute_method_summary_by_level4(
    data = neurodevelopmentals_complete,
    group_col = "Level4",
    pop_col = pop_col_actual,
    case_col = "method1b_cases",
    death_col = "deaths_method1b",
    case_khis_col = "method1b_cases",
    death_khis_col = "deaths_method1b",
    yld_col = "yld_method1b",
    yll_col = "yll_method1b",
    daly_col = "dalys_method1b",
    daly_rate_col = "daly_rate_method1b",
    method_name = "Method 1b (Level 4-6)"
  ),
  
  # Method 5 (MOH 718)
  compute_method_summary_by_level4(
    data = neurodevelopmentals_complete,
    group_col = "Level4",
    pop_col = pop_col_actual,
    case_col = "method5_cases",
    death_col = "deaths_method5",
    case_khis_col = "method5_cases",
    death_khis_col = "deaths_method5",
    yld_col = "yld_method5",
    yll_col = "yll_method5",
    daly_col = "dalys_method5",
    daly_rate_col = "daly_rate_method5",
    method_name = "Method 5 (MOH 718)"
  ),
  
  # Method 0
  compute_method_summary_by_level4(
    data = neurodevelopmentals_complete,
    group_col = "Level4",
    pop_col = pop_col_actual,
    case_col = "method0_cases",
    death_col = "deaths_method0",
    case_khis_col = "method0_cases",
    death_khis_col = "deaths_method0",
    yld_col = "yld_method0",
    yll_col = "yll_method0",
    daly_col = "dalys_method0",
    daly_rate_col = "daly_rate_method0",
    method_name = "Method 0"
  )
)

# =============================================================================
# 4. VIEW THE FINAL SUMMARY
# =============================================================================

print(summary_by_method_level4)



## --------+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++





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
  "Children with Neurodevelopmental Disorders - Functional Abilities", "INTERV-2025-12-11-0015"
  
)
neurodevelopmentals_complete1<-neurodevelopmentals_complete|>
  
  dplyr::select( everything()) |>
  crossing( intervention) |>   # This creates the cross product
  arrange(`Intervention No`) |>
  dplyr::select(`Intervention No`, intervention_name, everything())|>
  mutate(
    prop=cases_unadjusted/sum(cases_unadjusted),
    .by = c(Year,county),
    population_complications=round(population_total * prop)
  )
national_summary1<-national_summary|>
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


summary_by_method_level4_a<-summary_by_method_level4|>dplyr::select( everything()) |>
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
write_sheet(wb, "neurodev_Complete", neurodevelopmentals_complete2<-rename_burden(neurodevelopmentals_complete1))

write_sheet(wb,"Neuradevelopmental_by_category",summary_by_method_level4_a<-rename_burden(summary_by_method_level4_a))
write_sheet(wb, "National_Summary", national_summary1<-rename_burden( national_summary1))
write_sheet(wb, "Annual_Totals", annual_totals1<-rename_burden(annual_totals1))
write_sheet(wb, "Summary_by_Method", summary_by_method1<-rename_burden(summary_by_method1))
write_sheet(wb, "ASR_Summary", asr_summary1<-rename_burden(asr_summary1))

# 15.2 County-level summaries
county_summary <- neurodevelopmentals_complete1 %>%
  
  group_by(county,Year,Level4) %>%
  summarise(
    # Population
    # Use distinct population - take the first value since it's repeated
    population_total = first(population_total, na.rm = TRUE),
    Cases = sum(cases_unadjusted, na.rm = TRUE),
    cases_KHIS_aggregate=sum(method0_cases, na.rm = TRUE),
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
method_comparison <- neurodevelopmentals_complete %>%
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
write_sheet(wb, "Method_Comparison1", method_comparison<-rename_burden(method_comparison))

# 15.4 KHIS triangulation results
mtd0_est<-mtd0_est|>
  dplyr::select( everything()) |>
  crossing(intervention) |>   # This creates the cross product
  arrange(`Intervention No`) |>
  dplyr::select(`Intervention No`, intervention_name, everything())
write_sheet(wb, "KHIS_Triang", mtd0_est0<-rename_burden(mtd0_est))

## Subset for the neurodevelopmentals 
mtd0_est1<-mtd0_est

write_sheet(wb, "KHIS_Triangulation_data1", mtd0_est<-rename_burden(mtd0_est))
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
    DISEASE_CONFIG$dw,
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
cat("neurodevelopmentals - BURDEN OF DISEASE - FINAL SUMMARY\n")
cat(rep("=", 100), "\n\n", sep = "")

# Key findings
cat("📊 KEY FINDINGS:\n")
cat("  Disease:", DISEASE_CONFIG$label, "\n")
cat("  ICD-11:", DISEASE_CONFIG$icd11, "\n")
cat("  Disability Weight:", dw, "\n")
cat("  Total Records:", nrow(summary_neurodevelopmentals), "\n")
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
cat("    ✓ neurodevelopmentals_Complete - Full dataset\n")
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
  View(neurodevelopmentals_complete)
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
#                      paste0("neurodevelopmentals_Workspace_", OUTPUT_CONFIG$date_stamp, ".RData")))

# -----------------------------------------------------------------------------
# 16. SAVE R ENVIRONMENT (Optional)
# -----------------------------------------------------------------------------

# Uncomment to save workspace
# save.image(file.path(OUTPUT_CONFIG$dir, 
#                      paste0("neurodevelopmentals_Workspace_", OUTPUT_CONFIG$date_stamp, ".RData")))

# =============================================================================
# END OF ANALYSIS
# =============================================================================

