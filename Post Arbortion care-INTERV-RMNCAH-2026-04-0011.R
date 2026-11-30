# =============================================================================
# INTERV-RMNCAH-2026-04-0011	Post-Abortion Care (PAC) – Medical and Surgical
# =============================================================================
# DISEASE: Post-Abortion Care (PAC) – Medical and Surgical
# ICD-11: ja00,ja00.0,ja00.00,ja00.01,ja00.1,ja00.10,ja00.11,ja00.2,ja00.20,ja00.21,ja00.3,ja03,ja05.*
# DISABILITY WEIGHT:  (GBD 2019)
# RR FOR MORTALITY: 3.0 (GBD 2019)
# DATA SOURCE: DHIS2 M&M Tracker + KHIS Aggregate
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

# -----------------------------------------------------------------------------
# 2. DISEASE-SPECIFIC CONSTANTS
# -----------------------------------------------------------------------------
DISEASE_CONFIG <- list(
  code_pattern = "ja00,ja00.0,ja00.00,ja00.01,ja00.1,ja00.10,ja00.11,ja00.2,ja00.20,ja00.21,ja00.3,ja03,ja05",
  label        = "Post-Abortion Care (PAC) – Medical and Surgical",
  icd11        = "ja00,ja00.0,ja00.00,ja00.01,ja00.1,ja00.10,ja00.11,ja00.2,ja00.20,ja00.21,ja00.3,ja03,ja05",
  dw           = 0.051,    
  rr           = 1.0,
  year_start   = 2022,
  year_end     = 2025,
  dw_source    = "GBD 2019",
  rr_source    = "GBD 2019",
  methods      = c("Unadjusted", "M1_Facility", "M2_Catchment",
                   "M3_BedCapacity", "M1b_Level4-6", "M5_MOH718","Method0")
)

OUTPUT_CONFIG <- list(
  dir        = "Outputs",
  prefix     = "Post_Abortion_Care",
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

# CEMA brand color palette -- use for all plots in this project
colors_cema <- c(
  "#27aae1",
  "#fe7501",
  "#084887",
  "#efca08",
  "#497048",
  "#006d77"
)
cema_palette <- function(n) {
  if (n <= length(colors_cema)) colors_cema[seq_len(n)] else grDevices::colorRampPalette(colors_cema)(n)
}

# -----------------------------------------------------------------------------
# 4. POPULATION LOOKUP
# -----------------------------------------------------------------------------
population <- fread(
  "https://warehouse.cema.africa/api/v2/dataset/life-expenctancy/CKmbjJIQYe0?fmt=csv"
)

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
                 "M&MCCoD  Reporting Mode","icd_category")

POP_KEYS <- c(
  "county",
  "Year" = "year_le",
  "Age years categorical" = "age_group",
  "gender" = "sex"
)

# -----------------------------------------------------------------------------
# 5. DATA PREPARATION - PAC
# -----------------------------------------------------------------------------
cat("[1] Post-Abortion Care records from DHIS2...\n")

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
  )

### PAC
pac_raw <- df_dfs %>%
  filter(grepl(
    "ja00|ja03|ja05",
    Final_Code, ignore.case = TRUE)) %>%
  mutate(
    `Organisation unit code` = as.character(`Organisation unit code`),
    icd_category = case_when(
      # First catch the specific codes
      grepl("ja00.00", Final_Code, ignore.case = TRUE) ~ "ja00.00 - Spontaneous abortion, incomplete, with infection",
      grepl("ja00.01", Final_Code, ignore.case = TRUE) ~ "ja00.01 -Spontaneous abortion, incomplete, with haemorrhage",
      grepl("ja00.10", Final_Code, ignore.case = TRUE) ~ "ja00.10-Induced abortion, incomplete, with infection",
      grepl("ja00.11", Final_Code, ignore.case = TRUE) ~ "ja00.11-Induced abortion, incomplete, with haemorrhage",
      grepl("ja00.20", Final_Code, ignore.case = TRUE) ~ "ja00.20 -Unspecified abortion, incomplete, with infection",
      grepl("ja00.21", Final_Code, ignore.case = TRUE) ~ "ja00.21 -Unspecified abortion, incomplete, with haemorrhage",
      grepl("ja00.0", Final_Code, ignore.case = TRUE) ~ "ja00.0 - Spontaneous abortion",           # catches plain ja00.0
      grepl("ja00.1", Final_Code, ignore.case = TRUE) ~ "ja00.1- Induced abortion",
      grepl("ja00.2", Final_Code, ignore.case = TRUE) ~ "ja00.2 - Unspecified abortion",
      grepl("ja00.3", Final_Code, ignore.case = TRUE) ~ "ja00.3 -Failed attempted abortion",
      grepl("ja05.0", Final_Code, ignore.case = TRUE) ~"ja05.0-Genital tract or pelvic infection following abortion, ectopic or molar pregnancy",
      grepl("ja05.1", Final_Code, ignore.case = TRUE) ~"ja05.1-Delayed or excessive haemorrhage following abortion, ectopic or molar pregnancy",
      grepl("ja05.2", Final_Code, ignore.case = TRUE) ~"ja05.2- Embolism following abortion, ectopic or molar pregnancy",
      grepl("ja05.3", Final_Code, ignore.case = TRUE) ~"ja05.3- Shock following abortion, ectopic or molar pregnancy",
      grepl("ja05.4", Final_Code, ignore.case = TRUE) ~"ja05.4- Renal failure following abortion, ectopic or molar pregnancy",
      grepl("ja05.5", Final_Code, ignore.case = TRUE) ~"ja05.5-Metabolic disorders following abortion, ectopic or molar pregnancy",
      grepl("ja05.6", Final_Code, ignore.case = TRUE) ~"ja05.6- Damage to pelvic organs and tissues following abortion, ectopic or molar pregnancy",
      grepl("ja05.7", Final_Code, ignore.case = TRUE) ~"ja05.7- Other venous complications following abortion, ectopic or molar pregnancy",
      grepl("ja05.y", Final_Code, ignore.case = TRUE) ~"ja05.y-Other specified complications following abortion, ectopic or molar pregnancy",
      grepl("ja05.z", Final_Code, ignore.case = TRUE) ~"ja05.z-Complications following abortion, ectopic or molar pre",
      grepl("ja03", Final_Code, ignore.case = TRUE) ~ "ja03 - Missed abortion",
      grepl("ja00", Final_Code, ignore.case = TRUE) ~ "ja00 - Abortion (unspecified subtype)",
      TRUE ~ "post abortion care"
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
      # ---- Most specific first ----
      str_detect(Final_Code, "ja00.00") ~ 0.20,   # Spontaneous abortion, incomplete, with infection
      str_detect(Final_Code, "ja00.01") ~ 0.25,   # Spontaneous abortion, incomplete, with haemorrhage
      str_detect(Final_Code, "ja00.10") ~ 0.20,   # Induced abortion, incomplete, with infection
      str_detect(Final_Code, "ja00.11") ~ 0.25,   # Induced abortion, incomplete, with haemorrhage
      str_detect(Final_Code, "ja00.20") ~ 0.20,   # Unspecified abortion, incomplete, with infection
      str_detect(Final_Code, "ja00.21") ~ 0.25,   # Unspecified abortion, incomplete, with haemorrhage
      # ---- Then broader / less severe ----
      str_detect(Final_Code, "ja00.0")  ~ 0.10,   # Spontaneous abortion (uncomplicated)
      str_detect(Final_Code, "ja00.1")  ~ 0.10,   # Induced abortion (uncomplicated)
      str_detect(Final_Code, "ja00.2")  ~ 0.10,   # Unspecified abortion (uncomplicated)
      str_detect(Final_Code, "ja00.3")  ~ 0.10,   # Failed attempted abortion,
      str_detect(Final_Code, "ja05.00") ~ 0.20,   # Other specified pregnancy loss, incomplete, with infection
      str_detect(Final_Code, "ja05.01") ~ 0.25,   # Other specified pregnancy loss, incomplete, with haemorrhage
      str_detect(Final_Code, "ja05.10") ~ 0.20,   # (other modifier)
      str_detect(Final_Code, "ja05.11") ~ 0.25,   # (other modifier)
      str_detect(Final_Code,"ja05.20") ~ 0.20,
      str_detect(Final_Code, "ja05.21") ~ 0.25,
      str_detect(Final_Code, "ja05.0")  ~ 0.10,   # Other specified pregnancy loss (uncomplicated)
      str_detect(Final_Code, "ja05.1")  ~ 0.10,
      str_detect(Final_Code, "ja05.2")  ~ 0.10,
      str_detect(Final_Code, "ja05.3")  ~ 0.10,
      str_detect(Final_Code, "ja05.4")  ~ 0.10,
      str_detect(Final_Code, "ja05.5")  ~ 0.10,
      str_detect(Final_Code, "ja05.6")  ~ 0.10,
      str_detect(Final_Code, "ja05.7")  ~ 0.10,
      str_detect(Final_Code, "ja05.y")  ~ 0.10,   # Other specified pregnancy loss, NEC
      str_detect(Final_Code, "ja05.z")  ~ 0.10,   # Other specified pregnancy loss, unspecified
      str_detect(Final_Code, "ja05")    ~ 0.10,
      str_detect(Final_Code, "ja03")    ~ 0.10,   # Missed abortion (uncomplicated; no distinct GBD entry, using base abortion tier)
      str_detect(Final_Code, "ja00")    ~ 0.10,   # Abortion, unspecified subtype (bare JA00; base uncomplicated tier)
      TRUE ~ NA_real_
    )
  ) %>%
  rename(
    keph_level_name = keph_level_name.x, 
    county = county.x
  )|>
  mutate(
    Level6a=case_when(is.na(Level6)~Level5,
                      is.na(Level5)~Level4, 
                      TRUE~Level6))

cat("   Records found:", nrow(pac_raw), "\n")

# -----------------------------------------------------------------------------
# 6. KHIS AGGREGATE DATA TRIANGULATION
# -----------------------------------------------------------------------------
summary_pac_cases <- pac_raw|>
  count(Year, county, gender, `Age years categorical`, `M&MCCoD  Reporting Mode`,dw,icd_category) %>%
  ungroup() %>%
  arrange(`M&MCCoD  Reporting Mode`)

county_summary <- summary_pac_cases %>%
  group_by(Year, county) %>%
  summarise(cases = sum(n), .groups = "drop")

## Read the KHIS Aggregate data ===============================================
cat("\n[3] Loading KHIS aggregate data for triangulation...\n")

abortion_cases <-readxl::read_excel("abortion_khis_data.xls") |>
  rename(year = periodname, county = organisationunitname) |>
  mutate(
    county = gsub(" County", "", county),
    county = case_when(county == "Muranga" ~ "Murang'a", TRUE ~ county)
  ) |>
  dplyr::select(
    year, county, Abortion, pac = `Estimated post abortion`,
    estimated_pregnancies = `Estimated Number of Pregnant Women`,
    pac_to_pregnancies = `Estimated post abortion cases of the total pregnancies`
  ) 

pac_imputation <- abortion_cases %>%
  filter(between(year, 2022, 2024)) %>%
  group_by(county) %>%
  summarise(pac_to_pregnancies_mean = mean(pac_to_pregnancies, na.rm = TRUE),
            .groups = "drop")

abortion_cases_khis<-abortion_cases|>
  left_join(pac_imputation, by = "county") |>
  mutate(
    pac_to_pregnancies = case_when(
      year %in%c( 2025,2026) ~ pac_to_pregnancies_mean,
      TRUE ~ pac_to_pregnancies
    )
  ) |>
  mutate(estim_pac = round(estimated_pregnancies * (pac_to_pregnancies / 100), 0)) |>
  dplyr::select(-pac_to_pregnancies_mean)

khis_agg <- abortion_cases_khis
names(abortion_cases_khis)

pac_data <- county_summary %>%
  dplyr::left_join(
    khis_agg|>
      mutate(year=as.integer(year)),by = c("county", "Year"="year"))%>%
  dplyr::mutate(
    mult_fac = safe_div(estim_pac, cases)
  )

## The paper from APHRC 2024 report on the PAC cases in KENYA https://aphrc.org/wp-content/uploads/2025/05/KAS-Report-_Online-Version.pdf
APHRC_2023<-792694

total_estim_pac_2023 <- sum(pac_data$estim_pac[pac_data$Year == 2023], na.rm = TRUE)
aphrc_scaling_factor <- APHRC_2023 / total_estim_pac_2023

mtd0_est <- summary_pac_cases %>%
  dplyr::mutate(
    total = sum(n, na.rm = TRUE),
    proportion = safe_div(n, total),
    .by = c(Year, county)
  ) %>%
  dplyr::ungroup() %>%
  dplyr::left_join(pac_data, by = c("county", "Year")) %>%
  dplyr::mutate(
    estimated_cases = round(estim_pac * proportion, 0),
    aphrc_to_khis = aphrc_scaling_factor,
    APHRC_to_KHIS = round(estimated_cases * aphrc_scaling_factor,0)
  ) %>%
  dplyr::select(
    Year, county, gender, `Age years categorical`,
    `M&MCCoD  Reporting Mode`, estimated_cases,
    icd_category, dw,
    KHIS_Tracker = n,
    KHIS_Aggregate_abortions = Abortion,
    KHIS_Aggregate_pac_estimate = estim_pac,
    multiplying_factor = mult_fac,
    APHRC_to_KHIS
  ) %>%
  dplyr::mutate(
    multiplying_factor = round(multiplying_factor, 2)
  )

cat("   KHIS triangulation complete\n")
if (interactive()) View(mtd0_est)

khis_reporting_diagnostic <- mtd0_est %>%
  distinct(Year, county, KHIS_Aggregate_abortions,KHIS_Aggregate_pac_estimate,estimated_cases) %>%
  left_join(
    summary_pac_cases %>%
      group_by(Year, county) %>%
      summarise(Tracker_Total_County = sum(n), .groups = "drop"),
    by = c("Year", "county")
  ) %>%
  group_by(Year) %>%
  summarise(
    KHIS_Total = sum(KHIS_Aggregate_abortions, na.rm = TRUE),
    KHIS_Total_pac_estimate = sum(KHIS_Aggregate_pac_estimate, na.rm = TRUE),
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
    group_by(county, Year, gender, keph_level_name, dw,
             `Age years categorical`, `M&MCCoD  Reporting Mode`, icd_category) %>%
    summarise(cases = sum(number), .groups = "drop") %>%
    mutate(
      `M&MCCoD  Reporting Mode` = case_when(
        `M&MCCoD  Reporting Mode` %in% c("Mortality", "Bid", "Unknown") ~ "Mortality",
        TRUE ~ `M&MCCoD  Reporting Mode`
      )
    )
}

mtd1 <- pac_raw %>%
  aggregate_cases_pop() %>%
  left_join(weightings %>% dplyr::select(county, `Keph level`, weights_by_facility),
            by = c("county", "keph_level_name" = "Keph level")) %>%
  mutate(cases_weighted = round(safe_div(cases, weights_by_facility), 0)) %>%
  group_by(county, gender, `Age years categorical`, Year, `M&MCCoD  Reporting Mode`,icd_category,dw) %>%
  summarise(cases_total = sum(cases, na.rm = TRUE), estimated_cases_total = sum(cases_weighted, na.rm = TRUE), .groups = "drop") %>%
  left_join(khis_agg|>
              dplyr::mutate(year =as.numeric(year)),
            by = c("Year" = "year", "county"))

mtd2 <- pac_raw %>%
  aggregate_cases_pop() %>%
  left_join(weightings %>% dplyr::select(county, `Keph level`, weight_by_catchment_pop) %>% filter(!is.na(weight_by_catchment_pop)),
            by = c("county", "keph_level_name" = "Keph level")) %>%
  mutate(cases_weighted = round(safe_div(cases, weight_by_catchment_pop), 0)) %>%
  group_by(county, gender, `Age years categorical`, Year, `M&MCCoD  Reporting Mode`,icd_category,dw) %>%
  summarise(cases_total = sum(cases, na.rm = TRUE), estimated_cases_total = sum(cases_weighted, na.rm = TRUE), .groups = "drop") %>%
  left_join(khis_agg|>
              dplyr::mutate(year =as.numeric(year)),
            by = c("Year" = "year", "county"))

mtd3 <- pac_raw %>%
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
  group_by(county, gender, `Age years categorical`, Year, `M&MCCoD  Reporting Mode`,icd_category,dw) %>%
  summarise(
    cases_total = sum(cases, na.rm = TRUE),
    estimated_cases_total = sum(cases_weighted, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  left_join(khis_agg |> dplyr::mutate(year = as.numeric(year)), by =c("Year"="year","county"))|>
  rename(mtd3=estimated_cases_total)

mtd1b <- pac_raw %>%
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
  group_by(county, gender, `Age years categorical`, Year, `M&MCCoD  Reporting Mode`,icd_category,dw) %>%
  summarise(
    cases_total = sum(cases, na.rm = TRUE),
    estimated_cases_total = sum(cases_weighted, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  left_join(khis_agg |> dplyr::mutate(year = as.numeric(year)), by =c("Year"="year","county")) %>%
  rename(mtd1b = estimated_cases_total)

mtd5 <- pac_raw %>%
  aggregate_cases_pop() %>%
  left_join(
    moh_718_rate,
    by = c("Year" = "year", "county")
  ) %>%
  mutate(
    cases_weighted = round(safe_div(cases, rate1 / 100), 0)
  ) %>%
  group_by(county, gender, `Age years categorical`, Year, `M&MCCoD  Reporting Mode`,icd_category,dw) %>%
  summarise(
    cases_total = sum(cases, na.rm = TRUE),
    estimated_cases_total = sum(cases_weighted, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  left_join(khis_agg |> dplyr::mutate(year = as.numeric(year)), by =c("Year"="year","county")) %>%
  rename(mtd5 = estimated_cases_total)

combined_data <- mtd1 %>%
  left_join(mtd2 %>% dplyr::select(-cases_total,-Abortion,-estimated_pregnancies,-estim_pac,-pac_to_pregnancies,-pac) %>% rename(mtd2 = estimated_cases_total),
            by = c("county","Year","gender","Age years categorical","M&MCCoD  Reporting Mode","icd_category","dw")) %>%
  left_join(mtd3 %>%
              dplyr::select(-cases_total,-Abortion,-estimated_pregnancies,-estim_pac,-pac_to_pregnancies,-pac ),
            by= c("county","Year","gender","Age years categorical","M&MCCoD  Reporting Mode","icd_category","dw"))|>
  left_join(mtd1b %>% dplyr::select(-cases_total,-Abortion,-estimated_pregnancies,-estim_pac,-pac_to_pregnancies,-pac),
            by = c("county","Year","gender","Age years categorical","M&MCCoD  Reporting Mode","icd_category","dw")) %>%
  left_join(mtd5 %>% dplyr::select(-cases_total,-Abortion,-estimated_pregnancies,-estim_pac,-pac_to_pregnancies,-pac),
            by = c("county","Year","gender","Age years categorical","M&MCCoD  Reporting Mode","icd_category","dw")) %>%
  left_join(mtd0_est, by = c("county","Year","gender","Age years categorical","M&MCCoD  Reporting Mode","icd_category","dw"))

cat("\n[5] Annual case totals by method:\n")

pop_tt<-combined_data|>
  distinct(county,Year,KHIS_Aggregate_pac_estimate)|>
  arrange(KHIS_Aggregate_pac_estimate)|>
  pull(KHIS_Aggregate_pac_estimate)

total_tt<-combined_data %>%
  group_by(Year,icd_category) %>%
  summarise(
    Unadjusted = sum(cases_total, na.rm = TRUE),
    Method1 = sum(estimated_cases_total, na.rm = TRUE),
    Method2 = sum(mtd2, na.rm = TRUE),
    Method3 = sum(mtd3, na.rm = TRUE),
    Method1b = sum(mtd1b, na.rm = TRUE),
    Method5 = sum(mtd5, na.rm = TRUE),
    method0 = sum(estimated_cases, na.rm = TRUE),
    dw=mean(dw,na.rm=TRUE),
    .groups = "drop")

# -----------------------------------------------------------------------------
# 8. MORBIDITY ANALYSIS (YLD)
# -----------------------------------------------------------------------------
cat("\n[6] Computing morbidity (YLD)...\n")

DW <- DISEASE_CONFIG$dw
DW <- mean(combined_data$dw, na.rm = TRUE)

morbidity_data <- combined_data %>%
  filter(`M&MCCoD  Reporting Mode` == "Morbidity") %>%
  group_by(county, Year, gender, `Age years categorical`,icd_category) %>%
  summarise(
    population_total = sum(estim_pac, na.rm = TRUE),
    cases_unadjusted = sum(cases_total, na.rm = TRUE),
    method1_cases = sum(estimated_cases_total, na.rm = TRUE),
    method2_cases = sum(mtd2, na.rm = TRUE),
    method3_cases = sum(mtd3, na.rm = TRUE),
    method1b_cases = sum(mtd1b, na.rm = TRUE),
    method5_cases = sum(mtd5, na.rm = TRUE),
    method0_cases = sum(estimated_cases, na.rm = TRUE),
    cases_aphrc = sum(APHRC_to_KHIS, na.rm = TRUE),
    .groups = "drop"
  )%>%
  mutate(
    prev_unadjusted = round(safe_div(cases_unadjusted, population_total) * 1e5, 3),
    prev_method1 = round(safe_div(method1_cases, population_total) * 1e5, 3),
    prev_method2 = round(safe_div(method2_cases, population_total) * 1e5, 3),
    prev_method3 = round(safe_div(method3_cases, population_total) * 1e5, 3),
    prev_method1b = round(safe_div(method1b_cases, population_total) * 1e5, 3),
    prev_method5 = round(safe_div(method5_cases, population_total) * 1e5, 3),
    prev_method0 = round(safe_div(method0_cases, population_total) * 1e5, 3),
    prev_aphrc = round(safe_div(cases_aphrc, population_total) * 1e5, 3),
    yld_unadjusted = cases_unadjusted * DW,
    yld_method1     = method1_cases * DW,
    yld_method2     = method2_cases * DW,
    yld_method3     = method3_cases * DW,
    yld_method1b    = method1b_cases * DW,
    yld_method5     = method5_cases * DW,
    yld_method0     = method0_cases * DW,
    yld_aphrc       = cases_aphrc * DW,
    yld_unadjusted_rate = prev_unadjusted * DW,
    yld_method1_rate    = prev_method1 * DW,
    yld_method2_rate    = prev_method2 * DW,
    yld_method3_rate    = prev_method3 * DW,
    yld_method1b_rate   = prev_method1b * DW,
    yld_method5_rate    = prev_method5 * DW,
    yld_method0_rate    = prev_method0 * DW,
    yld_aphrc_rate      = prev_aphrc * DW
  )

# -----------------------------------------------------------------------------
# 9. MORTALITY ANALYSIS (YLL)
# -----------------------------------------------------------------------------
cat("\n[7] Computing mortality (YLL)...\n")

life_expectancy <- fread("https://warehouse.cema.africa/api/v2/dataset/life-expenctancy/CKmbjJIQYe0?fmt=csv") %>%
  filter(sex == "female")

mortality_data <- combined_data %>%
  filter(`M&MCCoD  Reporting Mode` == "Mortality") %>%
  group_by(county, Year, gender, `Age years categorical`,icd_category) %>%
  summarise(
    deaths_unadjusted = sum(cases_total, na.rm = TRUE),
    deaths_method1 = sum(estimated_cases_total, na.rm = TRUE),
    deaths_method2 = sum(mtd2, na.rm = TRUE),
    deaths_method3 = sum(mtd3, na.rm = TRUE),
    deaths_method1b = sum(mtd1b, na.rm = TRUE),
    deaths_method5 = sum(mtd5, na.rm = TRUE),
    population = sum(estim_pac, na.rm = TRUE),
    deaths_method0 = sum(estimated_cases, na.rm = TRUE),
    deaths_aphrc = sum(APHRC_to_KHIS, na.rm = TRUE),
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
    yll_aphrc = deaths_aphrc * life_expectancy,
    yll_rate_unadjusted = safe_div(deaths_unadjusted, population) * 1e5 * life_expectancy,
    yll_rate_method1 = safe_div(deaths_method1, population) * 1e5 * life_expectancy,
    yll_rate_method2 = safe_div(deaths_method2, population) * 1e5 * life_expectancy,
    yll_rate_method3 = safe_div(deaths_method3, population) * 1e5 * life_expectancy,
    yll_rate_method1b = safe_div(deaths_method1b, population) * 1e5 * life_expectancy,
    yll_rate_method5 = safe_div(deaths_method5, population) * 1e5 * life_expectancy,
    yll_rate_method0 = safe_div(deaths_method0, population) * 1e5 * life_expectancy,
    yll_rate_aphrc = safe_div(deaths_aphrc, population) * 1e5 * life_expectancy
  )

# -----------------------------------------------------------------------------
# 10. COMPLETE PAC DATAFRAME (DALYs)
# -----------------------------------------------------------------------------
cat("\n[8] Building complete PAC dataframe with DALYs...\n")

pac_complete <- morbidity_data %>%
  full_join(
    mortality_data,
    by = c("county","Year","gender","Age years categorical","population_total"="population","icd_category")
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
    dalys_aphrc       = yll_aphrc + yld_aphrc,
    daly_rate_unadjusted = yll_rate_unadjusted + yld_unadjusted_rate,
    daly_rate_method1     = yll_rate_method1 + yld_method1_rate,
    daly_rate_method2     = yll_rate_method2 + yld_method2_rate,
    daly_rate_method3     = yll_rate_method3 + yld_method3_rate,
    daly_rate_method1b    = yll_rate_method1b + yld_method1b_rate,
    daly_rate_method5     = yll_rate_method5 + yld_method5_rate,
    daly_rate_method0     = yll_rate_method0 + yld_method0_rate,
    daly_rate_aphrc       = yll_rate_aphrc + yld_aphrc_rate
  ) %>%
  filter(!is.na(county))

cat("   Complete dataset rows:", nrow(pac_complete), "\n")

# -----------------------------------------------------------------------------
# 11. NATIONAL SUMMARY
# -----------------------------------------------------------------------------
cat("\n[9] Generating national summary...\n")

pop_data <- pac_complete %>%
  distinct(Year, county, .keep_all = TRUE) %>%
  dplyr::select(county, Year, population_total,icd_category) %>%
  group_by(Year) %>%
  summarise(tt = sum(population_total))

national_summary <- pac_complete %>%
  filter(!is.na(gender), !is.na(`Age years categorical`)) %>%
  group_by(Year, gender, `Age years categorical`,icd_category) %>%
  summarise(
    population_total = sum(unique(population_total), na.rm = TRUE),
    cases_unadjusted = sum(cases_unadjusted, na.rm = TRUE),
    cases_method1 = sum(method1_cases, na.rm = TRUE),
    cases_method2 = sum(method2_cases, na.rm = TRUE),
    cases_method3 = sum(method3_cases, na.rm = TRUE),
    cases_method1b = sum(method1b_cases, na.rm = TRUE),
    cases_method5 = sum(method5_cases, na.rm = TRUE),
    cases_method0 = sum(method0_cases),
    cases_aphrc = sum(cases_aphrc, na.rm = TRUE),
    prev_unadjusted = round(safe_div(cases_unadjusted, population_total) * 1e5, 3),
    prev_method1 = round(safe_div(cases_method1, population_total) * 1e5, 3),
    prev_method2 = round(safe_div(cases_method2, population_total) * 1e5, 3),
    prev_method3 = round(safe_div(cases_method3, population_total) * 1e5, 3),
    prev_method1b = round(safe_div(cases_method1b, population_total) * 1e5, 3),
    prev_method5 = round(safe_div(cases_method5, population_total) * 1e5, 3),
    prev_method0 = round(safe_div(cases_method0, population_total) * 1e5, 3),
    prev_aphrc = round(safe_div(cases_aphrc, population_total) * 1e5, 3),
    deaths_unadjusted = sum(deaths_unadjusted, na.rm = TRUE),
    deaths_method1 = sum(deaths_method1, na.rm = TRUE),
    deaths_method2 = sum(deaths_method2, na.rm = TRUE),
    deaths_method3 = sum(deaths_method3, na.rm = TRUE),
    deaths_method1b = sum(deaths_method1b, na.rm = TRUE),
    deaths_method5 = sum(deaths_method5, na.rm = TRUE),
    deaths_method0 = sum(deaths_method0, na.rm = TRUE),
    deaths_aphrc = sum(deaths_aphrc, na.rm = TRUE),
    yld_unadjusted = sum(yld_unadjusted, na.rm = TRUE),
    yld_method1 = sum(yld_method1, na.rm = TRUE),
    yld_method2 = sum(yld_method2, na.rm = TRUE),
    yld_method3 = sum(yld_method3, na.rm = TRUE),
    yld_method1b = sum(yld_method1b, na.rm = TRUE),
    yld_method5 = sum(yld_method5, na.rm = TRUE),
    yld_method0 = sum(yld_method0, na.rm = TRUE),
    yld_aphrc = sum(yld_aphrc, na.rm = TRUE),
    yll_unadjusted = sum(yll_unadjusted, na.rm = TRUE),
    yll_method1 = sum(yll_method1, na.rm = TRUE),
    yll_method2 = sum(yll_method2, na.rm = TRUE),
    yll_method3 = sum(yll_method3, na.rm = TRUE),
    yll_method1b = sum(yll_method1b, na.rm = TRUE),
    yll_method5 = sum(yll_method5, na.rm = TRUE),
    yll_method0 = sum(yll_method0, na.rm = TRUE),
    yll_aphrc = sum(yll_aphrc, na.rm = TRUE),
    dalys_unadjusted = sum(dalys_unadjusted, na.rm = TRUE),
    dalys_method1 = sum(dalys_method1, na.rm = TRUE),
    dalys_method2 = sum(dalys_method2, na.rm = TRUE),
    dalys_method3 = sum(dalys_method3, na.rm = TRUE),
    dalys_method1b = sum(dalys_method1b, na.rm = TRUE),
    dalys_method5 = sum(dalys_method5, na.rm = TRUE),
    dalys_method0 = sum(dalys_method0, na.rm = TRUE),
    dalys_aphrc = sum(dalys_aphrc, na.rm = TRUE),
    daly_rate_unadjusted = sum(daly_rate_unadjusted, na.rm = TRUE),
    daly_rate_method1 = sum(daly_rate_method1, na.rm = TRUE),
    daly_rate_method2 = sum(daly_rate_method2, na.rm = TRUE),
    daly_rate_method3 = sum(daly_rate_method3, na.rm = TRUE),
    daly_rate_method1b = sum(daly_rate_method1b, na.rm = TRUE),
    daly_rate_method5 = sum(daly_rate_method5, na.rm = TRUE),
    daly_rate_method0 = sum(daly_rate_method0, na.rm = TRUE),
    daly_rate_aphrc = sum(daly_rate_aphrc, na.rm = TRUE),
    .groups = "drop"
  )

# -----------------------------------------------------------------------------
# 12. ANNUAL TOTALS
# -----------------------------------------------------------------------------
cat("\n[10] Computing annual totals...\n")

annual_totals <- national_summary %>%
  group_by(Year,icd_category) %>%
  summarise(
    cases_unadjusted = sum(cases_unadjusted), cases_method1 = sum(cases_method1),
    cases_method2 = sum(cases_method2), cases_method3 = sum(cases_method3),
    cases_method1b = sum(cases_method1b), cases_method5 = sum(cases_method5),
    cases_method0 = sum(cases_method0), cases_aphrc = sum(cases_aphrc),
    deaths_unadjusted = sum(deaths_unadjusted), deaths_method1 = sum(deaths_method1),
    deaths_method2 = sum(deaths_method2), deaths_method3 = sum(deaths_method3),
    deaths_method1b = sum(deaths_method1b), deaths_method5 = sum(deaths_method5),
    deaths_method0 = sum(deaths_method0), deaths_aphrc = sum(deaths_aphrc),
    dalys_unadjusted = round(sum(dalys_unadjusted), 2), dalys_method1 = round(sum(dalys_method1), 2),
    dalys_method2 = round(sum(dalys_method2), 2), dalys_method3 = round(sum(dalys_method3), 2),
    dalys_method1b = round(sum(dalys_method1b), 2), dalys_method5 = round(sum(dalys_method5), 2),
    dalys_method0 = round(sum(dalys_method0), 2), dalys_aphrc = round(sum(dalys_aphrc), 2),
    daly_rate_unadjusted = round(sum(daly_rate_unadjusted), 2), daly_rate_method1 = round(sum(daly_rate_method1), 2),
    daly_rate_method2 = round(sum(daly_rate_method2), 2), daly_rate_method3 = round(sum(daly_rate_method3), 2),
    daly_rate_method1b = round(sum(daly_rate_method1b), 2), daly_rate_method5 = round(sum(daly_rate_method5), 2),
    daly_rate_method0 = round(sum(daly_rate_method0), 2), daly_rate_aphrc = round(sum(daly_rate_aphrc), 2),
    .groups = "drop"
  ) %>%
  left_join(
    pac_complete %>%
      group_by(Year) %>%
      summarise(population = sum(unique(population_total))),
    by = "Year"
  ) 

cat("\n=== Post-Abortion Care Annual Totals ===\n")
print(annual_totals)

pac_annual_totals <- annual_totals %>%
  mutate(pac_totals = cases_unadjusted + deaths_unadjusted)

pac_to_cases <- pac_annual_totals %>%
  dplyr::select(Year, pac_totals, population, deaths_unadjusted, cases_unadjusted) %>%
  mutate(
    proportions_cases = pac_totals / population,
    prop_deaths_to_cases = deaths_unadjusted / pac_totals,
    deaths_to_cases_overall = deaths_unadjusted / population
  ) %>%
  ungroup() %>%
  dplyr::select(Year, proportions_cases, prop_deaths_to_cases, deaths_to_cases_overall)

# -----------------------------------------------------------------------------
# 13. SUMMARY STATISTICS WITH 95% CI
# -----------------------------------------------------------------------------
cat("\n[11] Computing summary statistics with 95% CI...\n")

total_population_pooled_2022_2025 <- pac_complete %>%
  distinct(county, Year, population_total) %>%
  summarise(total = sum(population_total, na.rm = TRUE)) %>%
  pull(total)

total_population <- total_population_pooled_2022_2025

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

pac_only <- pac_complete

summary_by_method <- bind_rows(
  compute_method_summary(pac_only, "cases_unadjusted", "deaths_unadjusted",
                         "yld_unadjusted", "yll_unadjusted", "dalys_unadjusted", "daly_rate_unadjusted", "Unadjusted"),
  compute_method_summary(pac_only, "method1_cases", "deaths_method1",
                         "yld_method1", "yll_method1", "dalys_method1", "daly_rate_method1", "Method 1 (Facility)"),
  compute_method_summary(pac_only, "method2_cases", "deaths_method2",
                         "yld_method2", "yll_method2", "dalys_method2", "daly_rate_method2", "Method 2 (Catchment)"),
  compute_method_summary(pac_only, "method3_cases", "deaths_method3",
                         "yld_method3", "yll_method3", "dalys_method3", "daly_rate_method3", "Method 3 (Bed Capacity)"),
  compute_method_summary(pac_only, "method1b_cases", "deaths_method1b",
                         "yld_method1b", "yll_method1b", "dalys_method1b", "daly_rate_method1b", "Method 1b (Level 4-6)"),
  compute_method_summary(pac_only, "method5_cases", "deaths_method5",
                         "yld_method5", "yll_method5", "dalys_method5", "daly_rate_method5", "Method 5 (MOH 718)"),
  compute_method_summary(pac_only, "method0_cases", "deaths_method0",
                         "yld_method0", "yll_method0", "dalys_method0", "daly_rate_method0", "Method 0 KHIS Aggregate")
)
if (interactive()) View(summary_by_method)

# -----------------------------------------------------------------------------
# 13b. SUMMARY BY METHOD AND DALYs FOR EACH ICD_CATEGORY (complete breakdown)
# -----------------------------------------------------------------------------
cat("\n[11b] Computing summary by method and DALYs for each icd_category...\n")

#' Human-readable label matching the master intervention-tracking sheet where
#' available; falls back to the script's own icd_category description.
master_condition_labels <- c(
  "ja00.0 - Spontaneous abortion" = "Spontaneous abortion",
  "ja00.00 - Spontaneous abortion, incomplete, with infection" =
    "Spontaneous abortion, incomplete, complicated by genital tract or pelvic infection",
  "ja00.2 - Unspecified abortion" = "Unspecified abortion",
  "ja00.20 -Unspecified abortion, incomplete, with infection" =
    "Unspecified abortion, incomplete, complicated by genital tract or pelvic infection",
  "ja00.3 -Failed attempted abortion" = "Failed attempted abortion",
  "ja00.11-Induced abortion, incomplete, with haemorrhage" =
    "Induced abortion, incomplete, complicated by delayed or excessive haemorrhage"
)

compute_method_summary_by_icd <- function(icd_val) {
  icd_data <- pac_only |> filter(icd_category == icd_val)

  bind_rows(
    compute_method_summary(icd_data, "cases_unadjusted", "deaths_unadjusted",
                           "yld_unadjusted", "yll_unadjusted", "dalys_unadjusted",
                           "daly_rate_unadjusted", "Unadjusted"),
    compute_method_summary(icd_data, "method1_cases", "deaths_method1",
                           "yld_method1", "yll_method1", "dalys_method1",
                           "daly_rate_method1", "Method 1 (Facility)"),
    compute_method_summary(icd_data, "method2_cases", "deaths_method2",
                           "yld_method2", "yll_method2", "dalys_method2",
                           "daly_rate_method2", "Method 2 (Catchment)"),
    compute_method_summary(icd_data, "method3_cases", "deaths_method3",
                           "yld_method3", "yll_method3", "dalys_method3",
                           "daly_rate_method3", "Method 3 (Bed Capacity)"),
    compute_method_summary(icd_data, "method1b_cases", "deaths_method1b",
                           "yld_method1b", "yll_method1b", "dalys_method1b",
                           "daly_rate_method1b", "Method 1b (Level 4-6)"),
    compute_method_summary(icd_data, "method5_cases", "deaths_method5",
                           "yld_method5", "yll_method5", "dalys_method5",
                           "daly_rate_method5", "Method 5 (MOH 718)"),
    compute_method_summary(icd_data, "method0_cases", "deaths_method0",
                           "yld_method0", "yll_method0", "dalys_method0",
                           "daly_rate_method0", "Method 0 (KHIS Aggregate)"),
    compute_method_summary(icd_data, "cases_aphrc", "deaths_aphrc",
                           "yld_aphrc", "yll_aphrc", "dalys_aphrc",
                           "daly_rate_aphrc", "APHRC-scaled")
  ) |>
    mutate(
      icd_category = icd_val,
      Condition = coalesce(master_condition_labels[icd_val], icd_val),
      .before = Method
    )
}

icd_categories_list <- pac_only |> distinct(icd_category) |> pull(icd_category)
summary_by_method_icd <- map_dfr(icd_categories_list, compute_method_summary_by_icd)

cat("   ICD categories summarised:", length(icd_categories_list), "\n")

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
  Unadjusted = compute_asr_all_methods(pac_only, "cases_unadjusted", "deaths_unadjusted", "population_total"),
  Method1    = compute_asr_all_methods(pac_only, "method1_cases", "deaths_method1", "population_total"),
  Method2    = compute_asr_all_methods(pac_only, "method2_cases", "deaths_method2", "population_total"),
  Method3    = compute_asr_all_methods(pac_only, "method3_cases", "deaths_method3", "population_total"),
  Method1b   = compute_asr_all_methods(pac_only, "method1b_cases", "deaths_method1b", "population_total"),
  Method5    = compute_asr_all_methods(pac_only, "method5_cases", "deaths_method5", "population_total"),
  Method0    = compute_asr_all_methods(pac_only, "method0_cases", "deaths_method0", "population_total")
)

asr_summary <- tibble(
  Method = names(asr_results),
  `ASR Prevalence` = map_dbl(asr_results, ~ .x$asr_cases),
  `ASR Mortality`   = map_dbl(asr_results, ~ .x$asr_deaths)
)

# =============================================================================
# PROPORTIONS BY ABORTION TYPE
# =============================================================================
cat("\n[Proportions] Computing proportions by abortion type...\n")

pac_raw_prop <- pac_raw %>%
  mutate(
    abortion_type = case_when(
      grepl("incomplete", icd_category, ignore.case = TRUE) ~ "Incomplete abortion",
      grepl("Failed attempted", icd_category, ignore.case = TRUE) ~ "Failed attempted abortion",
      grepl("complications", icd_category, ignore.case = TRUE) ~ "Complications following abortion",
      grepl("missed", icd_category, ignore.case = TRUE) ~ "Missed abortion",
      grepl("unspecified subtype", icd_category, ignore.case = TRUE) ~ "Abortion, subtype unspecified",
      TRUE ~ "Complete abortion"
    )
  )

raw_prop <- pac_raw_prop %>%
  group_by(abortion_type) %>%
  summarise(
    Records = n(),
    .groups = "drop"
  ) %>%
  mutate(Records_Pct = round(Records / sum(Records) * 100, 1))

total_cases <- sum(pac_complete$cases_unadjusted, na.rm = TRUE)
total_deaths <- sum(pac_complete$deaths_unadjusted, na.rm = TRUE)
total_dalys <- sum(pac_complete$dalys_unadjusted, na.rm = TRUE)

raw_deaths <- pac_raw_prop %>%
  filter(`M&MCCoD  Reporting Mode` == "Mortality") %>%
  group_by(abortion_type) %>%
  summarise(raw_deaths = n(), .groups = "drop")

prop_summary <- raw_prop %>%
  left_join(raw_deaths, by = "abortion_type") %>%
  mutate(
    raw_deaths = ifelse(is.na(raw_deaths), 0, raw_deaths),
    estimated_cases = round(total_cases * Records_Pct / 100),
    estimated_deaths = round(total_deaths * (raw_deaths / sum(raw_deaths, na.rm = TRUE)) * 100) / 100, 
    estimated_dalys = round(total_dalys * Records_Pct / 100)
  ) %>%
  mutate(
    Case_Pct_Formatted = paste0(Records_Pct, "%"),
    Death_Pct_Formatted = paste0(round(raw_deaths / sum(raw_deaths, na.rm = TRUE) * 100, 1), "%"),
    DALY_Pct_Formatted = paste0(Records_Pct, "%")
  ) %>%
  dplyr::select(abortion_type, Records, Records_Pct, estimated_cases, estimated_deaths, estimated_dalys,
                Case_Pct_Formatted, Death_Pct_Formatted, DALY_Pct_Formatted)

cat("\nProportions by abortion type:\n")
print(prop_summary)

# `intervention`/`add_intervention()` defined here (not in the Excel-export
# section below) because the Visualizations section needs `add_intervention()`
# for its Plots_Index sheet before the Excel-export section runs.
intervention <- tribble(
  ~intervention_name, ~`Intervention No`,
  "Post-Abortion Care (PAC) – Medical and Surgical","INTERV-RMNCAH-2026-04-0011"
)

add_intervention <- function(df) {
  df %>% crossing(intervention) %>% arrange(`Intervention No`) %>%
    dplyr::select(`Intervention No`, intervention_name, everything())
}

# =============================================================================
# VISUALIZATIONS
# =============================================================================
cat("\n[Visualizations] Generating plots...\n")

# Create a subfolder for plots
plot_dir <- file.path(OUTPUT_CONFIG$dir, "Plots")
if (!dir.exists(plot_dir)) dir.create(plot_dir, recursive = TRUE)

# 1. Time series of cases, deaths, DALYs (unadjusted)
ts_data <- annual_totals %>%
  group_by(Year) %>%
  summarise(
    Cases = sum(cases_unadjusted),
    Deaths = sum(deaths_unadjusted),
    DALYs = sum(dalys_unadjusted),
    .groups = "drop"
  ) %>%
  pivot_longer(cols = c(Cases, Deaths, DALYs), names_to = "Metric", values_to = "Count")

p1 <- ggplot(ts_data, aes(x = Year, y = Count, color = Metric, group = Metric)) +
  geom_line(size = 1.2) +
  geom_point(size = 2.5) +
  scale_y_continuous(labels = comma) +
  scale_color_manual(values = cema_palette(length(unique(ts_data$Metric)))) +
  labs(
    title = "Annual Trends in PAC Burden (Unadjusted)",
    x = "Year", y = "Count",
    color = "Metric"
  ) +
  theme_minimal() +
  theme(legend.position = "bottom")

ggsave(file.path(plot_dir, "1_Time_Series.png"), p1, width = 8, height = 5, dpi = 300)

# 2. Method comparison bar chart (latest year)
# NOTE: computed here (not in section 15.3 below) because it's needed for this
# plot before the Excel-export section runs; section 15.3 reuses this object.
method_comparison <- pac_complete %>%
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
  )

latest_year <- max(annual_totals$Year)
method_comp <- method_comparison %>%
  filter(Year == latest_year) %>%
  pivot_longer(cols = starts_with("DALYs_"), names_to = "Method", values_to = "DALYs") %>%
  mutate(Method = str_replace(Method, "DALYs_", ""))

p2 <- ggplot(method_comp, aes(x = reorder(Method, -DALYs), y = DALYs, fill = Method)) +
  geom_col() +
  geom_text(aes(label = comma(DALYs)), vjust = -0.3, size = 3.5) +
  scale_y_continuous(labels = comma) +
  scale_fill_manual(values = cema_palette(length(unique(method_comp$Method)))) +
  labs(
    title = paste("DALYs by Estimation Method (", latest_year, ")", sep = ""),
    x = "Method", y = "DALYs"
  ) +
  theme_minimal() +
  theme(legend.position = "none", axis.text.x = element_text(angle = 45, hjust = 1))

ggsave(file.path(plot_dir, "2_Method_Comparison.png"), p2, width = 8, height = 5, dpi = 300)

# 3. Age distribution (from national_summary)
age_data <- national_summary %>%
  group_by(`Age years categorical`) %>%
  summarise(Cases = sum(cases_unadjusted), .groups = "drop") %>%
  mutate(Age = factor(`Age years categorical`, levels = c("15-19","20-24","25-29","30-34","35-39","40-44","45-49")))

p3 <- ggplot(age_data, aes(x = Age, y = Cases, fill = Age)) +
  geom_col() +
  geom_text(aes(label = comma(Cases)), vjust = -0.3, size = 3.5) +
  scale_y_continuous(labels = comma) +
  scale_fill_manual(values = cema_palette(length(unique(age_data$Age)))) +
  labs(
    title = "Age Distribution of PAC Cases (Unadjusted)",
    x = "Age Group", y = "Number of Cases"
  ) +
  theme_minimal() +
  theme(legend.position = "none")

ggsave(file.path(plot_dir, "3_Age_Distribution.png"), p3, width = 8, height = 5, dpi = 300)

# 4. Proportions bar chart
prop_plot_data <- prop_summary %>%
  mutate(abortion_type = factor(abortion_type, levels = abortion_type[order(Records_Pct)]))

p4 <- ggplot(prop_plot_data, aes(x = abortion_type, y = Records_Pct, fill = abortion_type)) +
  geom_col(width = 0.7) +
  geom_text(aes(label = paste0(Records_Pct, "%  (", comma(Records), ")")),
            hjust = -0.05, size = 3.5) +
  coord_flip() +
  scale_y_continuous(labels = function(x) paste0(x, "%"), expand = expansion(mult = c(0, 0.25))) +
  scale_fill_manual(values = cema_palette(length(unique(prop_plot_data$abortion_type)))) +
  labs(
    title = "Proportion of PAC Cases by Type",
    x = NULL, y = "Share of cases"
  ) +
  theme_minimal() +
  theme(legend.position = "none")

ggsave(file.path(plot_dir, "4_Proportions_Bar.png"), p4, width = 7, height = 5, dpi = 300)

# Optionally, create a combined plot with patchwork and save
combined_plot <- (p1 + p2) / (p3 + p4) +
  plot_annotation(title = "Post-Abortion Care Burden Overview",
                  subtitle = paste("Years", DISEASE_CONFIG$year_start, "-", DISEASE_CONFIG$year_end))
ggsave(file.path(plot_dir, "Combined_Overview.png"), combined_plot, width = 14, height = 10, dpi = 300)

cat("   Plots saved to:", normalizePath(plot_dir), "\n")

# Add a sheet in Excel listing the plots
plot_list <- data.frame(
  Plot = c("Time Series", "Method Comparison", "Age Distribution", "Proportions Bar", "Combined Overview"),
  Filename = c("1_Time_Series.png", "2_Method_Comparison.png", "3_Age_Distribution.png", "4_Proportions_Bar.png", "Combined_Overview.png")
)
plot_list <- plot_list %>% add_intervention()

# We'll write this as a new sheet in the workbook later.

# =============================================================================
# 15. EXPORT TO EXCEL
# =============================================================================
cat("\n[13] Exporting results to Excel...\n")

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

pac_complete1 <- pac_only %>% add_intervention()
national_summary1  <- national_summary %>% add_intervention()
annual_totals1      <- annual_totals %>% add_intervention()
summary_by_method1  <- summary_by_method %>% add_intervention()
summary_by_method_icd1 <- summary_by_method_icd %>% add_intervention()
asr_summary1        <- asr_summary %>% add_intervention()

pac_complete1<-rename_burden(pac_complete1)
national_summary1<-rename_burden(national_summary1)
annual_totals1 <-rename_burden(annual_totals1 )
summary_by_method1<-rename_burden(summary_by_method1)
summary_by_method_icd1<-rename_burden(summary_by_method_icd1)
asr_summary1<-rename_burden( asr_summary1)

write_sheet(wb, "pac_complete", pac_complete1)
write_sheet(wb, "National_Summary", national_summary1)
write_sheet(wb, "Annual_Totals", annual_totals1)
write_sheet(wb, "Summary_by_Method", summary_by_method1)
write_sheet(wb, "Summary_by_Method_ICD", summary_by_method_icd1)
write_sheet(wb, "ASR_Summary", asr_summary1)

# 15.2 County-level summaries
county_summary <- pac_complete1 %>%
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

# 15.3 Method comparison (computed earlier, before the Visualizations section)
method_comparison <- method_comparison %>%
  add_intervention()
method_comparison<-rename_burden(method_comparison)
write_sheet(wb, "Method_Comparison", method_comparison)

# 15.4 KHIS triangulation results
mtd0_est_export <- mtd0_est %>% add_intervention()
mtd0_est_export<-rename_burden(mtd0_est_export)
write_sheet(wb, "KHIS_Triangulation", mtd0_est_export)

khis_diagnostic_export <- khis_reporting_diagnostic %>% add_intervention()
khis_diagnostic_export<-rename_burden(khis_diagnostic_export)
write_sheet(wb, "KHIS_Reporting_Diagnostic", khis_diagnostic_export)

# 15.5 Proportions sheet
prop_summary_export <- prop_summary %>% add_intervention()
prop_summary_export <- rename_burden(prop_summary_export)
write_sheet(wb, "Proportions", prop_summary_export)

# 15.6 Plots sheet (listing of image files)
plot_list_export <- plot_list %>% rename_burden()
write_sheet(wb, "Plots_Index", plot_list_export)

# 15.7 Metadata
metadata <- tibble(
  Parameter = c(
    "Disease","ICD-11 Code","Disability Weight","DW Source","Relative Risk (RR)","RR Source",
    "Time Period","Data Source","Methods Applied","YLD Formula","YLL Formula","DALYs Formula",
    "CI Method","PAF Method","Standardization","Rate Population Basis","KHIS Data Used",
    "Date Generated","R Version","Platform",
    "Proportions Note"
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
    ifelse(.Platform$OS.type == "windows", "Windows", "Unix/Linux"),
    "Proportions are based on the available ICD-11 categories. Detailed sub-categories (Complete vs Incomplete by gestational age and MUE/SUE) are not encoded in the ICD codes used."
  )
)
write_sheet(wb, "Metadata", metadata)

saveWorkbook(wb, file = OUTPUT_FILE, overwrite = TRUE)
cat("\n✅ Excel file saved:\n  ", normalizePath(OUTPUT_FILE), "\n")

# -----------------------------------------------------------------------------
# 16. CONSOLE OUTPUT SUMMARY
# -----------------------------------------------------------------------------
cat("\n", rep("=", 100), "\n", sep = "")
cat("Post-Abortion Care - BURDEN OF DISEASE - FINAL SUMMARY\n")
cat(rep("=", 100), "\n\n", sep = "")
print(annual_totals)
print(khis_reporting_diagnostic)
cat("\nProportions summary:\n")
print(prop_summary)

cat("\n📁 OUTPUT FILES:\n")
cat("  Excel:", normalizePath(OUTPUT_FILE), "\n")
cat("  Plots:", normalizePath(plot_dir), "\n")
cat("    - 1_Time_Series.png\n")
cat("    - 2_Method_Comparison.png\n")
cat("    - 3_Age_Distribution.png\n")
cat("    - 4_Proportions_Bar.png\n")
cat("    - Combined_Overview.png\n")
cat("\n  Excel Sheets (new):\n")
cat("    ✓ Plots_Index - Lists the generated plot files\n")

cat("\n", rep("=", 100), "\n", sep = "")
cat("✅ ANALYSIS COMPLETE - ", format(Sys.time(), "%Y-%m-%d %H:%M:%S"), "\n")
cat(rep("=", 100), "\n", sep = "")

if (interactive()) {
  View(pac_complete)
  View(national_summary)
  View(summary_by_method)
  View(prop_summary)
}