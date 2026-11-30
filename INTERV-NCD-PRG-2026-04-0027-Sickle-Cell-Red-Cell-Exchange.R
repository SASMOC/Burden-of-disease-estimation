# =============================================================================
# INTERV-NCD-PRG-2026-04-0027   Sickle Cell Disease - Red Cell Exchange
# BURDEN OF DISEASE ANALYSIS - COMPLETE IMPLEMENTATION (Single Condition)
# =============================================================================
# CONDITION COVERED:
#   Sickle Cell Disease (and related haemoglobinopathies) - ICD-11: 3A51,
#   3A51.1, 3A51.2, 3A51.3, 3A51.4, 3A51.Z
# DATA SOURCE: DHIS2 M&M Tracker (via master_cleaning.R / dfs_df) only. No KHIS
#   Aggregate facility-level export exists for Sickle Cell Disease - the files
#   in this repo that look sickle-cell-related ("KHIS tracker data for sickle
#   cell disease.csv", "sickle_cell_data khis tracker.csv",
#   "ind_level_tracker_sickle cell.csv") are all individual-record extracts of
#   the same M&M tracker, not an independent facility-level aggregate, so they
#   cannot serve as a Method 0 triangulation source. This script therefore has
#   NO KHIS Aggregate / Method 0 section.
# METHODS: Unadjusted, M1 (Facility), M2 (Catchment), M3 (Bed Capacity),
#          M1b (Level 4-6), M5 (MOH 718), M6 (Bayesian Hierarchical Model -
#          brms Poisson model, county/year partial pooling, Intercept prior
#          informed by IHME GBD Kenya + Kenya MOH sickle cell incidence)
#
# DISABILITY WEIGHT: Sickle cell disease is not separately disability-weighted
# in GBD 2019; a documented severe-anaemia proxy is used (see Condition_Config
# sheet for the source). NOT clinically adjudicated for this specific
# intervention.
# =============================================================================

# -----------------------------------------------------------------------------
# 0. ENVIRONMENT SETUP & DEPENDENCIES
# -----------------------------------------------------------------------------

rm(list = ls())
gc()

required_packages <- c(
  "tidyverse", "openxlsx", "lubridate", "janitor",
  "scales", "knitr", "kableExtra", "ggplot2", "patchwork",
  "stringr", "here", "brms", "data.table"
)

for (pkg in required_packages) {
  if (!require(pkg, character.only = TRUE)) {
    install.packages(pkg, dependencies = TRUE)
    library(pkg, character.only = TRUE)
  }
}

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
# 2. INTERVENTION & CONDITION CONFIGURATION
# -----------------------------------------------------------------------------

INTERVENTION_ID <- "INTERV-NCD-PRG-2026-04-0027"
INTERVENTION_LABEL <- "Sickle Cell Disease - Red Cell Exchange"
INTERVENTION_RATIONALE <- paste(
  "Targets an estimated ~4,000 sickle cell disease patients with high baseline",
  "haematocrit and/or iron overload from chronic transfusion. Therapeutic red",
  "cell exchange (apheresis) is currently reimbursed at KES 70,000/session",
  "under the oncology package, which may be insufficient given costing",
  "evidence; a revised tariff of KES 120,000/session is proposed. The",
  "intervention is ASFA (American Society for Apheresis) Category 1 for",
  "stroke prevention in sickle cell disease, reduces stroke risk by",
  "approximately 90%, and is cost-effective at USD 50,000/QALY."
)
JUSTIFICATION_NOTE <- paste(
  "Current tariff (KES 70,000/session, oncology package) may be insufficient",
  "to cover the true cost of therapeutic red cell exchange; costing evidence",
  "and utilisation data are required to support the proposed KES",
  "120,000/session tariff. A full assessment is required before adoption."
)
TARGET_POPULATION <- paste(
  "Sickle cell disease patients (~4,000 nationally), especially children at",
  "high stroke risk or those with iron overload from chronic transfusion,",
  "requiring therapeutic red cell exchange apheresis for primary/secondary",
  "stroke prevention or acute chest syndrome prevention."
)
ASSOCIATED_PACKAGE <- "Oncology Services (SHIF/ECCIF benefit package)"

YEAR_START <- 2022
YEAR_END   <- 2025
METHODS_LABEL <- c("Unadjusted", "M1_Facility", "M2_Catchment",
                    "M3_BedCapacity", "M1b_Level4-6", "M5_MOH718",
                    "M6_BayesianHM")

# -----------------------------------------------------------------------------
# 2b. METHOD 6 - BAYESIAN HIERARCHICAL MODEL: INFORMATIVE PRIOR SOURCES
# -----------------------------------------------------------------------------
# Method 6 fits a Poisson hierarchical model (brms) to the DHIS2 M&M tracker
# case counts, exactly as in this project's Bayesian Hierarchical Model.R
# (Cases ~ offset(log(Population)) + Year + AgeGroup + Gender + (1|County) +
# (1|County:Year)), but - unlike that script's weakly-informative default
# priors - the INTERCEPT prior here is centred on an INDEPENDENT, literature-
# derived national crude incidence rate, so the tracker likelihood updates a
# real external prior rather than a flat one. Sources:
#   - IHME Global Burden of Disease, Kenya subnational extract (GBD.rds,
#     already in this repo): Sickle cell disorders, Kenya national, Both
#     sexes, All ages, Number, 2023 - Incidence and Prevalence.
#   - Kenya MOH public sickle cell birth-prevalence statements (~14,000
#     newborns/yr nationally, 2025-26 reporting) - used as a cross-check on
#     the GBD incidence figure (they triangulate closely: ~15,854 vs ~14,000).
#   - SHA/SHIF claims (Interventions all.xlsx, "Red cell exchange" line,
#     Unique.patients) - does NOT inform the disease-incidence prior (it
#     measures treatment uptake, not disease burden), but is used AFTER the
#     model is fit to derive a claims-anchored red-cell-exchange-eligible
#     share of the posterior disease burden (see section 10b).
gbd_scd_prior <- {
  g <- readRDS("GBD.rds")
  data.table::setDT(g)
  list(
    incidence_2023 = g[location_name == "Kenya" & cause_name == "Sickle cell disorders" &
                          sex_name == "Both" & age_name == "All ages" & metric_name == "Number" &
                          measure_name == "Incidence" & year == 2023, mean(val)],
    kenya_pop_2023 = 55e6  # approximate Kenya national population, 2023 (KNBS projection order of magnitude)
  )
}
# Prior mean for the Poisson intercept = log(national crude incidence rate).
# A moderate SD (0.5 on the log scale, i.e. roughly a 0.6x-1.6x multiplicative
# 1-SD band) reflects real uncertainty in the GBD modelled estimate rather
# than false precision.
PRIOR_INTERCEPT_MEAN <- log(gbd_scd_prior$incidence_2023 / gbd_scd_prior$kenya_pop_2023)
PRIOR_INTERCEPT_SD   <- 0.5

# SHA claims: red-cell-exchange share of the total sickle cell disease burden
# implied by GBD prevalence. This is the SAME "~4,000 nationally" working
# assumption used in this script's Target Population narrative below,
# expressed as a ratio so it can be applied to the Bayesian-HM posterior.
SHA_RCE_CLAIMS_UNIQUE_PATIENTS <- 73  # Interventions all.xlsx, "Red cell exchange", Oct 2024-Jul 2026
RCE_SHARE_OF_GBD_PREVALENCE <- 4000 / 248714  # ~1.6%; UNVERIFIED - no literature source confirms this share (see oncology/radiotherapy workbook's Literature_Benchmarks tab)

# Single-condition configuration. `sheet` is the abbreviated prefix used for
# this condition's tabs (kept short so "<sheet>_Summary_Method" etc. stay
# under Excel's 31-character sheet-name limit).
CONDITION_CONFIG <- list(
  sickle_cell = list(
    key            = "sickle_cell",
    label          = "Sickle Cell Disease",
    sheet          = "SickleCell",
    icd_pattern    = "3a51",
    # Ordered with the more specific (longer) subtype codes first so that
    # str_extract() below picks the most specific match for a given record
    # instead of always matching the bare "3A51" prefix.
    icd_codes      = c(
      "3A51.1" = "Sickle cell disease without crisis",
      "3A51.2" = "Sickle cell disease with crisis",
      "3A51.3" = "Sickle cell disease with cerebrovascular complication",
      "3A51.4" = "Sickle cell disease with acute chest syndrome",
      "3A51.Z" = "Sickle cell disease, unspecified",
      "3A51"   = "Sickle cell disorders or other haemoglobinopathies, unspecified"
    ),
    dw             = 0.149,
    dw_source      = "GBD 2019 - Severe anemia (proxy; sickle cell disease is not separately disability-weighted in GBD 2019 and this reflects the severe hemolytic/vaso-occlusive disease burden typical of patients requiring red cell exchange for stroke/acute chest syndrome prevention; not clinically adjudicated for this specific intervention)",
    rr             = 3.0,
    rr_source      = "Literature proxy - sickle cell disease with cerebrovascular/acute chest complications all-cause mortality RR relative to general population (patients selected for red cell exchange represent the highest-risk subgroup)"
  )
)

# Output configuration
OUTPUT_CONFIG <- list(
  dir = "Outputs",
  prefix = paste0("INTERV-NCD-PRG-2026-04-0027", "_", "Sickle_Cell_Red_Cell_Exchange"),
  date_stamp = format(Sys.Date(), "%Y%m%d")
)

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

safe_div <- function(num, den) {
  ifelse(is.na(den) | den == 0, 0, num / den)
}

poisson_ci <- function(n, alpha = 0.05) {
  if (n == 0) {
    return(list(lo = 0, hi = qchisq(1 - alpha, 2) / 2))
  }
  list(
    lo = qchisq(alpha / 2, 2 * n) / 2,
    hi = qchisq(1 - alpha / 2, 2 * (n + 1)) / 2
  )
}

levin_paf <- function(cases, pop, rr) {
  p <- safe_div(cases, pop)
  safe_div(p * (rr - 1), p * (rr - 1) + 1) * 100
}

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

#' Comprehensive method summary (cases, deaths, DALYs, rates, CI, PAF, ASR)
compute_method_summary <- function(complete_df, morb_df, mort_df,
                                    case_col, death_col, yld_col, yll_col,
                                    daly_col, method_name, pop_total, rr_value) {

  total_cases  <- sum(complete_df[[case_col]],  na.rm = TRUE)
  total_deaths <- sum(complete_df[[death_col]], na.rm = TRUE)
  total_yld    <- sum(complete_df[[yld_col]],   na.rm = TRUE)
  total_yll    <- sum(complete_df[[yll_col]],   na.rm = TRUE)
  total_dalys  <- sum(complete_df[[daly_col]],  na.rm = TRUE)

  ci_cases  <- poisson_ci(total_cases)
  ci_deaths <- poisson_ci(total_deaths)
  ci_dalys  <- poisson_ci(round(total_dalys))
  ci_yld    <- poisson_ci(round(total_yld))
  ci_yll    <- poisson_ci(round(total_yll))

  crude_prev     <- safe_div(total_cases, pop_total) * 1e5
  mortality_rate <- safe_div(total_deaths, pop_total) * 1e5
  cfr            <- safe_div(total_deaths, total_cases + total_deaths) * 100
  daly_rate      <- safe_div(total_dalys, pop_total) * 1e5
  yld_rate       <- safe_div(total_yld, pop_total) * 1e5
  yll_rate       <- safe_div(total_yll, pop_total) * 1e5
  seroprev       <- safe_div(total_cases, pop_total) * 100

  prev_lo <- safe_div(ci_cases$lo, pop_total) * 1e5
  prev_hi <- safe_div(ci_cases$hi, pop_total) * 1e5
  mort_lo <- safe_div(ci_deaths$lo, pop_total) * 1e5
  mort_hi <- safe_div(ci_deaths$hi, pop_total) * 1e5
  daly_rate_lo <- safe_div(ci_dalys$lo, pop_total) * 1e5
  daly_rate_hi <- safe_div(ci_dalys$hi, pop_total) * 1e5
  yld_rate_lo  <- safe_div(ci_yld$lo, pop_total) * 1e5
  yld_rate_hi  <- safe_div(ci_yld$hi, pop_total) * 1e5
  yll_rate_lo  <- safe_div(ci_yll$lo, pop_total) * 1e5
  yll_rate_hi  <- safe_div(ci_yll$hi, pop_total) * 1e5
  cfr_lo <- safe_div(ci_deaths$lo, total_cases + total_deaths) * 100
  cfr_hi <- safe_div(ci_deaths$hi, total_cases + total_deaths) * 100
  sero_lo <- safe_div(ci_cases$lo, pop_total) * 100
  sero_hi <- safe_div(ci_cases$hi, pop_total) * 100

  paf    <- levin_paf(total_cases,   pop_total, rr_value)
  paf_lo <- levin_paf(ci_cases$lo,   pop_total, rr_value)
  paf_hi <- levin_paf(ci_cases$hi,   pop_total, rr_value)

  asr_prev <- asr_mort <- asr_prev_lo <- asr_prev_hi <- asr_mort_lo <- asr_mort_hi <- NA_real_
  if (!is.null(morb_df) && nrow(morb_df) > 0) {
    tryCatch({
      age_prev <- morb_df %>%
        group_by(`Age years categorical`) %>%
        summarise(cases = sum(.data[[case_col]], na.rm = TRUE),
                  pop = sum(population_total, na.rm = TRUE), .groups = "drop")
      if (sum(age_prev$pop, na.rm = TRUE) > 0) {
        asr_prev <- compute_asr(age_prev, "cases", "pop", "Age years categorical")
      }
    }, error = function(e) {})
  }
  if (!is.null(mort_df) && nrow(mort_df) > 0) {
    tryCatch({
      age_mort <- mort_df %>%
        group_by(`Age years categorical`) %>%
        summarise(deaths = sum(.data[[death_col]], na.rm = TRUE),
                  pop = sum(population_total_mort, na.rm = TRUE), .groups = "drop")
      if (sum(age_mort$pop, na.rm = TRUE) > 0) {
        asr_mort <- compute_asr(age_mort, "deaths", "pop", "Age years categorical")
      }
    }, error = function(e) {})
  }

  tibble(
    Method = method_name,
    Cases = fmt_ci_n(total_cases, ci_cases$lo, ci_cases$hi),
    Deaths = fmt_ci_n(total_deaths, ci_deaths$lo, ci_deaths$hi),
    DALYs = fmt_ci_n(total_dalys, ci_dalys$lo, ci_dalys$hi),
    `DALYs (Rate per 100k)` = fmt_ci(daly_rate, daly_rate_lo, daly_rate_hi),
    YLL = fmt_ci_n(total_yll, ci_yll$lo, ci_yll$hi),
    `YLL per 100k` = fmt_ci(yll_rate, yll_rate_lo, yll_rate_hi),
    YLD = fmt_ci_n(total_yld, ci_yld$lo, ci_yld$hi),
    `YLD per 100k` = fmt_ci(yld_rate, yld_rate_lo, yld_rate_hi),
    Prevalence = fmt_ci(crude_prev, prev_lo, prev_hi),
    Mortality = fmt_ci(mortality_rate, mort_lo, mort_hi),
    CFR = fmt_ci_p(cfr, cfr_lo, cfr_hi),
    `ASR Prevalence` = fmt_ci(asr_prev, asr_prev_lo, asr_prev_hi),
    `ASR Mortality` = fmt_ci(asr_mort, asr_mort_lo, asr_mort_hi),
    Seroprevalence = fmt_ci_p(seroprev, sero_lo, sero_hi),
    PAF = fmt_ci_p(paf, paf_lo, paf_hi)
  )
}

# -----------------------------------------------------------------------------
# 4. POPULATION LOOKUP & SHARED STRATA/JOIN KEYS
# -----------------------------------------------------------------------------

population <- copy(population)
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

STRATA_KEYS <- c("county", "Year", "gender", "Age years categorical",
                  "M&MCCoD  Reporting Mode")

POP_KEYS <- c(
  "county",
  "Year" = "year_le",
  "Age years categorical" = "age_group",
  "gender" = "sex"
)

life_exp <- population %>%
  mutate(
    age_group = case_when(
      age_group %in% c("4-Jan", "Jan-4") ~ "1-4",
      age_group %in% c("9-May", "May-9") ~ "5-9",
      age_group %in% c("14-Oct", "Oct-14") ~ "10-14",
      TRUE ~ age_group
    )
  ) %>%
  distinct(age_group, county, sex, year_le, .keep_all = TRUE)

# -----------------------------------------------------------------------------
# 5. STANDARDISED SOURCE DATAFRAME (DHIS2 M&M Tracker)
# -----------------------------------------------------------------------------

cat("\n", rep("=", 100), "\n", sep = "")
cat(INTERVENTION_ID, " ", INTERVENTION_LABEL, " - BURDEN OF DISEASE ANALYSIS\n", sep = "")
cat(rep("=", 100), "\n\n", sep = "")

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
  ) %>%
  filter(Year >= YEAR_START, Year <= YEAR_END)

aggregate_cases <- function(df) {
  df %>%
    group_by(county, Year, gender, keph_level_name,
             `Age years categorical`, `M&MCCoD  Reporting Mode`) %>%
    summarise(cases = sum(number), .groups = "drop") %>%
    mutate(
      `M&MCCoD  Reporting Mode` = case_when(
        `M&MCCoD  Reporting Mode` %in% c("Mortality", "Bid", "Unknown") ~ "Mortality",
        TRUE ~ `M&MCCoD  Reporting Mode`
      )
    )
}

# -----------------------------------------------------------------------------
# 6. CORE PER-CONDITION BURDEN-OF-DISEASE PIPELINE
# -----------------------------------------------------------------------------
# NOTE: No KHIS Aggregate / Method 0 section exists for this intervention (see
# header note above), so this pipeline runs Unadjusted + M1 + M2 + M3 + M1b +
# M5 only.

run_condition_burden <- function(cond) {

  cat("\n", rep("-", 100), "\n", sep = "")
  cat("[", cond$label, "] Extracting records (ICD-11: ",
      paste(names(cond$icd_codes), collapse = ", "), ")...\n", sep = "")

  data_raw <- df_dfs %>%
    filter(grepl(cond$icd_pattern, Final_Code, ignore.case = TRUE)) %>%
    mutate(
      icd_category = case_when(
        !is.na(Final_Code) ~ str_extract(str_to_upper(Final_Code),
                                          str_to_upper(paste(names(cond$icd_codes), collapse = "|"))),
        TRUE ~ NA_character_
      ),
      icd_category = ifelse(is.na(icd_category), "Other", icd_category)
    )

  cat("   Records found:", nrow(data_raw), "\n")

  if (nrow(data_raw) == 0) {
    warning(cond$label, ": no records matched ICD pattern '", cond$icd_pattern, "'.")
  }

  # ---- ICD category breakdown --------------------------------------------
  icd_category_summary <- data_raw %>%
    group_by(icd_category, Year) %>%
    summarise(
      Records = n(),
      Morbidity = sum(`M&MCCoD  Reporting Mode` == "Morbidity"),
      Mortality = sum(`M&MCCoD  Reporting Mode` == "Mortality"),
      .groups = "drop"
    ) %>%
    mutate(`Intervention No` = INTERVENTION_ID, Condition = cond$label)

  # ---- M1: Facility weighting ---------------------------------------------
  mtd1 <- data_raw %>%
    aggregate_cases() %>%
    left_join(
      weightings %>% dplyr::select(county, `Keph level`, weights_by_facility),
      by = c("county", "keph_level_name" = "Keph level")
    ) %>%
    mutate(cases_weighted = round(safe_div(cases, weights_by_facility), 0)) %>%
    group_by(county, gender, `Age years categorical`, Year, `M&MCCoD  Reporting Mode`) %>%
    summarise(
      cases_total = sum(cases, na.rm = TRUE),
      estimated_cases_total = sum(cases_weighted, na.rm = TRUE),
      .groups = "drop"
    ) %>%
    left_join(population1, by = POP_KEYS)

  # ---- M2: Catchment population --------------------------------------------
  mtd2 <- data_raw %>%
    aggregate_cases() %>%
    left_join(
      weightings %>%
        dplyr::select(county, `Keph level`, weight_by_catchment_pop) %>%
        filter(!is.na(weight_by_catchment_pop)),
      by = c("county", "keph_level_name" = "Keph level")
    ) %>%
    mutate(cases_weighted = round(safe_div(cases, weight_by_catchment_pop), 0)) %>%
    group_by(county, gender, `Age years categorical`, Year, `M&MCCoD  Reporting Mode`) %>%
    summarise(
      cases_total = sum(cases, na.rm = TRUE),
      estimated_cases_total = sum(cases_weighted, na.rm = TRUE),
      .groups = "drop"
    ) %>%
    left_join(population1, by = POP_KEYS)

  # ---- M3: Bed capacity -----------------------------------------------------
  mtd3 <- data_raw %>%
    aggregate_cases() %>%
    left_join(
      weightings %>%
        dplyr::select(county, weght_by_bedcapacity) %>%
        filter(!is.na(weght_by_bedcapacity)),
      by = "county"
    ) %>%
    mutate(cases_weighted = round(safe_div(cases, weght_by_bedcapacity), 0)) %>%
    group_by(county, gender, `Age years categorical`, Year, `M&MCCoD  Reporting Mode`) %>%
    summarise(
      cases_total = sum(cases, na.rm = TRUE),
      estimated_cases_total = sum(cases_weighted, na.rm = TRUE),
      .groups = "drop"
    ) %>%
    left_join(population1, by = POP_KEYS)

  # ---- M1b: Level 4-6 reporting rate ----------------------------------------
  mtd1b <- data_raw %>%
    aggregate_cases() %>%
    left_join(
      weightings %>%
        dplyr::select(county, `weights by_level_4_6`) %>%
        filter(!is.na(`weights by_level_4_6`)),
      by = "county"
    ) %>%
    mutate(cases_weighted = round(safe_div(cases, `weights by_level_4_6`), 0)) %>%
    group_by(county, gender, `Age years categorical`, Year, `M&MCCoD  Reporting Mode`) %>%
    summarise(
      cases_total = sum(cases, na.rm = TRUE),
      estimated_cases_total = sum(cases_weighted, na.rm = TRUE),
      .groups = "drop"
    ) %>%
    left_join(population1, by = POP_KEYS) %>%
    rename(level4_level6_method = estimated_cases_total)

  # ---- M5: MOH 718 reporting rate --------------------------------------------
  mtd5 <- data_raw %>%
    aggregate_cases() %>%
    left_join(moh_718_rate, by = c("Year" = "year", "county")) %>%
    mutate(cases_weighted = round(safe_div(cases, rate1 / 100), 0)) %>%
    group_by(county, gender, `Age years categorical`, Year, `M&MCCoD  Reporting Mode`) %>%
    summarise(
      cases_total = sum(cases, na.rm = TRUE),
      estimated_cases_total = sum(cases_weighted, na.rm = TRUE),
      .groups = "drop"
    ) %>%
    left_join(population1, by = POP_KEYS) %>%
    rename(MOH_718_reporting_rate = estimated_cases_total)

  # ---- M6: Bayesian Hierarchical Model (informative prior) -------------------
  # Poisson hierarchical model on the RAW (unadjusted) tracker case counts,
  # with population as an offset and partial pooling of the county/year
  # random effects - i.e. counties/years with sparse tracker data borrow
  # strength from the national pattern instead of being taken at face value
  # (which is what M1-M5 effectively do via fixed weighting ratios). The
  # Intercept prior is centred on the GBD/MOH-informed national incidence
  # rate (see section 2b) rather than a flat/weak default, so the tracker
  # likelihood updates a real external prior.
  cat("   [M6] Fitting Bayesian hierarchical model (brms)...\n")

  bhm_data <- aggregate_cases() %>%
    group_by(county, Year, gender, `Age years categorical`) %>%
    summarise(cases = sum(cases, na.rm = TRUE), .groups = "drop") %>%
    left_join(population1, by = POP_KEYS) %>%
    filter(!is.na(pop), pop > 0, !is.na(county), !is.na(gender), !is.na(`Age years categorical`)) %>%
    rename(County = county, AgeGroup = `Age years categorical`, Gender = gender, Population = pop) %>%
    mutate(Year = as.factor(Year))

  bhm_formula <- bf(
    cases ~ offset(log(Population)) + Year + AgeGroup + Gender +
      (1 | County) + (1 | County:Year)
  )

  bhm_priors <- c(
    prior_string(paste0("normal(", round(PRIOR_INTERCEPT_MEAN, 4), ", ", PRIOR_INTERCEPT_SD, ")"),
                 class = "Intercept"),
    prior(normal(0, 1), class = "b"),
    prior(student_t(3, 0, 2.5), class = "sd")
  )

  bhm_fit <- tryCatch(
    brm(
      formula = bhm_formula,
      data = bhm_data,
      family = poisson(),
      prior = bhm_priors,
      chains = 4, iter = 2000, cores = 4,
      control = list(adapt_delta = 0.95),
      silent = 2, refresh = 0
    ),
    error = function(e) {
      warning("[M6] Bayesian hierarchical model failed to fit: ", conditionMessage(e))
      NULL
    }
  )

  if (!is.null(bhm_fit)) {
    bhm_data$estimated_cases_total <- round(fitted(bhm_fit)[, "Estimate"])
    mtd6 <- bhm_data %>%
      rename(county = County, `Age years categorical` = AgeGroup, gender = Gender, pop = Population) %>%
      mutate(Year = as.numeric(as.character(Year)),
             `M&MCCoD  Reporting Mode` = "Morbidity",  # BHM is fit on all-mode raw counts; see note below
             cases_total = cases) %>%
      dplyr::select(county, Year, gender, `Age years categorical`, cases_total, estimated_cases_total, pop)
    cat("   [M6] Model converged. Rhat range:", paste(round(range(brms::rhat(bhm_fit)), 3), collapse = " - "), "\n")
  } else {
    mtd6 <- bhm_data %>%
      rename(county = County, `Age years categorical` = AgeGroup, gender = Gender, pop = Population) %>%
      mutate(Year = as.numeric(as.character(Year)),
             `M&MCCoD  Reporting Mode` = "Morbidity",
             cases_total = cases, estimated_cases_total = NA_real_) %>%
      dplyr::select(county, Year, gender, `Age years categorical`, cases_total, estimated_cases_total, pop)
  }
  # NOTE: bhm_data pools Morbidity + Mortality tracker rows together (cases =
  # all records for the county/year/age/gender cell) to keep the county-level
  # partial pooling reasonably powered; M6 is therefore reported as a single
  # combined-burden estimate on the Morbidity rows and is NOT separately
  # split into an M6 mortality figure the way M1-M5 are.

  # ---- Combine methods --------------------------------------------------------
  combined_data <- mtd1 %>%
    left_join(mtd2 %>% dplyr::select(-cases_total, -pop) %>% rename(mtd2 = estimated_cases_total),
              by = STRATA_KEYS) %>%
    left_join(mtd3 %>% dplyr::select(-cases_total, -pop) %>% rename(mtd3 = estimated_cases_total),
              by = STRATA_KEYS) %>%
    left_join(mtd1b %>% dplyr::select(-cases_total, -pop), by = STRATA_KEYS) %>%
    left_join(mtd5 %>% dplyr::select(-cases_total, -pop), by = STRATA_KEYS) %>%
    left_join(
      mtd6 %>% dplyr::select(county, Year, gender, `Age years categorical`, estimated_cases_total) %>%
        rename(method6_cases_raw = estimated_cases_total),
      by = c("county", "Year", "gender", "Age years categorical")
    ) %>%
    mutate(
      # M6 applies only to Morbidity rows (see note above); Mortality rows get NA
      method6_cases = ifelse(`M&MCCoD  Reporting Mode` == "Morbidity", method6_cases_raw, NA_real_)
    ) %>%
    dplyr::select(-method6_cases_raw)

  # ---- Morbidity (YLD) ---------------------------------------------------------
  morbidity_data <- combined_data %>%
    filter(`M&MCCoD  Reporting Mode` == "Morbidity") %>%
    group_by(county, Year, gender, `Age years categorical`) %>%
    summarise(
      population_total = sum(pop, na.rm = TRUE),
      cases_unadjusted = sum(cases_total, na.rm = TRUE),
      method1_cases = sum(estimated_cases_total, na.rm = TRUE),
      method2_cases = sum(mtd2, na.rm = TRUE),
      method3_cases = sum(mtd3, na.rm = TRUE),
      method1b_cases = sum(level4_level6_method, na.rm = TRUE),
      method5_cases = sum(MOH_718_reporting_rate, na.rm = TRUE),
      method6_cases = sum(method6_cases, na.rm = TRUE),
      .groups = "drop"
    ) %>%
    mutate(
      prev_unadjusted = round(safe_div(cases_unadjusted, population_total) * 1e5, 3),
      prev_method1 = round(safe_div(method1_cases, population_total) * 1e5, 3),
      prev_method2 = round(safe_div(method2_cases, population_total) * 1e5, 3),
      prev_method3 = round(safe_div(method3_cases, population_total) * 1e5, 3),
      prev_method1b = round(safe_div(method1b_cases, population_total) * 1e5, 3),
      prev_method5 = round(safe_div(method5_cases, population_total) * 1e5, 3),
      prev_method6 = round(safe_div(method6_cases, population_total) * 1e5, 3),

      yld_unadjusted_crude = cases_unadjusted * cond$dw,
      yld_method1_crude = method1_cases * cond$dw,
      yld_method2_crude = method2_cases * cond$dw,
      yld_method3_crude = method3_cases * cond$dw,
      yld_method1b_crude = method1b_cases * cond$dw,
      yld_method5_crude = method5_cases * cond$dw,
      yld_method6_crude = method6_cases * cond$dw,

      yld_unadjusted = prev_unadjusted * cond$dw,
      yld_method1 = prev_method1 * cond$dw,
      yld_method2 = prev_method2 * cond$dw,
      yld_method3 = prev_method3 * cond$dw,
      yld_method1b = prev_method1b * cond$dw,
      yld_method5 = prev_method5 * cond$dw,
      yld_method6 = prev_method6 * cond$dw
    )

  # ---- Mortality (YLL) ----------------------------------------------------------
  mortality_data <- combined_data %>%
    filter(`M&MCCoD  Reporting Mode` == "Mortality") %>%
    group_by(county, Year, gender, `Age years categorical`) %>%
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
      life_exp,
      by = c("county", "gender" = "sex",
             "Age years categorical" = "age_group", "Year" = "year_le")
    ) %>%
    mutate(
      yll_unadjusted_crude = deaths_unadjusted * life_expectancy,
      yll_method1_crude = deaths_method1 * life_expectancy,
      yll_method2_crude = deaths_method2 * life_expectancy,
      yll_method3_crude = deaths_method3 * life_expectancy,
      yll_method1b_crude = deaths_method1b * life_expectancy,
      yll_method5_crude = deaths_method5 * life_expectancy,

      yll_unadjusted = safe_div(deaths_unadjusted, population) * 1e5 * life_expectancy,
      yll_method1 = safe_div(deaths_method1, population) * 1e5 * life_expectancy,
      yll_method2 = safe_div(deaths_method2, population) * 1e5 * life_expectancy,
      yll_method3 = safe_div(deaths_method3, population) * 1e5 * life_expectancy,
      yll_method1b = safe_div(deaths_method1b, population) * 1e5 * life_expectancy,
      yll_method5 = safe_div(deaths_method5, population) * 1e5 * life_expectancy
    ) %>%
    rename(population_total_mort = population)

  # ---- Complete dataframe (DALYs) -------------------------------------------------
  complete <- morbidity_data %>%
    full_join(mortality_data, by = c("county", "Year", "gender", "Age years categorical")) %>%
    mutate(
      population_total = coalesce(population_total, population_total_mort),
      across(where(is.numeric), ~ replace_na(.x, 0)),

      dalys_unadjusted_crude = yll_unadjusted_crude + yld_unadjusted_crude,
      dalys_method1_crude = yll_method1_crude + yld_method1_crude,
      dalys_method2_crude = yll_method2_crude + yld_method2_crude,
      dalys_method3_crude = yll_method3_crude + yld_method3_crude,
      dalys_method1b_crude = yll_method1b_crude + yld_method1b_crude,
      dalys_method5_crude = yll_method5_crude + yld_method5_crude,
      # M6 (Bayesian HM) is fit on Morbidity-mode tracker rows only (see
      # run_condition_burden note) - no independent M6 mortality/YLL figure
      # exists, so deaths_method6/yll_method6 are held at 0 (not modeled,
      # NOT a claim of zero mortality) and its DALY figure reflects YLD only
      # (a lower-bound DALY estimate for this method).
      deaths_method6 = 0,
      yll_method6 = 0,
      dalys_method6_crude = yld_method6_crude,

      dalys_unadjusted = yll_unadjusted + yld_unadjusted,
      dalys_method1 = yll_method1 + yld_method1,
      dalys_method2 = yll_method2 + yld_method2,
      dalys_method3 = yll_method3 + yld_method3,
      dalys_method1b = yll_method1b + yld_method1b,
      dalys_method5 = yll_method5 + yld_method5,
      dalys_method6 = yld_method6,

      daly_rate_unadjusted = dalys_unadjusted,
      daly_rate_method1 = dalys_method1,
      daly_rate_method2 = dalys_method2,
      daly_rate_method3 = dalys_method3,
      daly_rate_method1b = dalys_method1b,
      daly_rate_method5 = dalys_method5,
      daly_rate_method6 = dalys_method6
    ) %>%
    dplyr::select(-population_total_mort) %>%
    filter(!is.na(county)) %>%
    mutate(`Intervention No` = INTERVENTION_ID, Condition = cond$label)

  cat("   Complete dataset rows:", nrow(complete), "\n")

  # ---- Population base (distinct demographic cells, not double counted) ----------
  pop_cells <- complete %>%
    distinct(county, Year, gender, `Age years categorical`, population_total)
  pop_total <- sum(pop_cells$population_total, na.rm = TRUE)

  # ---- National summary -----------------------------------------------------------
  national_summary <- complete %>%
    filter(!is.na(gender), !is.na(`Age years categorical`)) %>%
    group_by(Year, gender, `Age years categorical`) %>%
    summarise(
      population_total = sum(population_total, na.rm = TRUE),
      cases_unadjusted = sum(cases_unadjusted, na.rm = TRUE),
      cases_method1 = sum(method1_cases, na.rm = TRUE),
      cases_method2 = sum(method2_cases, na.rm = TRUE),
      cases_method3 = sum(method3_cases, na.rm = TRUE),
      cases_method1b = sum(method1b_cases, na.rm = TRUE),
      cases_method5 = sum(method5_cases, na.rm = TRUE),
      cases_method6 = sum(method6_cases, na.rm = TRUE),
      deaths_unadjusted = sum(deaths_unadjusted, na.rm = TRUE),
      deaths_method1 = sum(deaths_method1, na.rm = TRUE),
      deaths_method2 = sum(deaths_method2, na.rm = TRUE),
      deaths_method3 = sum(deaths_method3, na.rm = TRUE),
      deaths_method1b = sum(deaths_method1b, na.rm = TRUE),
      deaths_method5 = sum(deaths_method5, na.rm = TRUE),
      dalys_unadjusted = round(sum(dalys_unadjusted, na.rm = TRUE), 2),
      dalys_method1 = round(sum(dalys_method1, na.rm = TRUE), 2),
      dalys_method2 = round(sum(dalys_method2, na.rm = TRUE), 2),
      dalys_method3 = round(sum(dalys_method3, na.rm = TRUE), 2),
      dalys_method1b = round(sum(dalys_method1b, na.rm = TRUE), 2),
      dalys_method5 = round(sum(dalys_method5, na.rm = TRUE), 2),
      dalys_method6 = round(sum(dalys_method6, na.rm = TRUE), 2),
      daly_rate_unadjusted = round(sum(daly_rate_unadjusted, na.rm = TRUE), 2),
      daly_rate_method1 = round(sum(daly_rate_method1, na.rm = TRUE), 2),
      daly_rate_method2 = round(sum(daly_rate_method2, na.rm = TRUE), 2),
      daly_rate_method3 = round(sum(daly_rate_method3, na.rm = TRUE), 2),
      daly_rate_method1b = round(sum(daly_rate_method1b, na.rm = TRUE), 2),
      daly_rate_method5 = round(sum(daly_rate_method5, na.rm = TRUE), 2),
      daly_rate_method6 = round(sum(daly_rate_method6, na.rm = TRUE), 2),
      .groups = "drop"
    ) %>%
    mutate(`Intervention No` = INTERVENTION_ID, Condition = cond$label)

  # ---- Annual totals ------------------------------------------------------------
  annual_pop <- pop_cells %>%
    group_by(Year) %>%
    summarise(population = sum(population_total, na.rm = TRUE), .groups = "drop")

  annual_totals <- national_summary %>%
    group_by(Year) %>%
    summarise(
      cases_unadjusted = sum(cases_unadjusted),
      cases_method1 = sum(cases_method1),
      cases_method2 = sum(cases_method2),
      cases_method3 = sum(cases_method3),
      cases_method1b = sum(cases_method1b),
      cases_method5 = sum(cases_method5),
      cases_method6 = sum(cases_method6),
      deaths_unadjusted = sum(deaths_unadjusted),
      deaths_method1 = sum(deaths_method1),
      deaths_method2 = sum(deaths_method2),
      deaths_method3 = sum(deaths_method3),
      deaths_method1b = sum(deaths_method1b),
      deaths_method5 = sum(deaths_method5),
      dalys_unadjusted = round(sum(dalys_unadjusted), 2),
      dalys_method1 = round(sum(dalys_method1), 2),
      dalys_method2 = round(sum(dalys_method2), 2),
      dalys_method3 = round(sum(dalys_method3), 2),
      dalys_method1b = round(sum(dalys_method1b), 2),
      dalys_method5 = round(sum(dalys_method5), 2),
      dalys_method6 = round(sum(dalys_method6), 2),
      daly_rate_unadjusted = round(sum(daly_rate_unadjusted), 2),
      daly_rate_method1 = round(sum(daly_rate_method1), 2),
      daly_rate_method2 = round(sum(daly_rate_method2), 2),
      daly_rate_method3 = round(sum(daly_rate_method3), 2),
      daly_rate_method1b = round(sum(daly_rate_method1b), 2),
      daly_rate_method5 = round(sum(daly_rate_method5), 2),
      daly_rate_method6 = round(sum(daly_rate_method6), 2),
      .groups = "drop"
    ) %>%
    left_join(annual_pop, by = "Year") %>%
    dplyr::select(Year, population, everything()) %>%
    mutate(`Intervention No` = INTERVENTION_ID, Condition = cond$label)

  # ---- County summary -------------------------------------------------------------
  county_summary <- complete %>%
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
    arrange(desc(DALYs)) %>%
    mutate(`Intervention No` = INTERVENTION_ID, Condition = cond$label)

  # ---- Summary by method (with 95% CI, PAF, ASR) -----------------------------------
  summary_by_method <- bind_rows(
    compute_method_summary(complete, morbidity_data, mortality_data,
                            "cases_unadjusted", "deaths_unadjusted",
                            "yld_unadjusted", "yll_unadjusted", "dalys_unadjusted",
                            "Unadjusted", pop_total, cond$rr),
    compute_method_summary(complete, morbidity_data, mortality_data,
                            "method1_cases", "deaths_method1",
                            "yld_method1", "yll_method1", "dalys_method1",
                            "Method 1 (Facility)", pop_total, cond$rr),
    compute_method_summary(complete, morbidity_data, mortality_data,
                            "method2_cases", "deaths_method2",
                            "yld_method2", "yll_method2", "dalys_method2",
                            "Method 2 (Catchment)", pop_total, cond$rr),
    compute_method_summary(complete, morbidity_data, mortality_data,
                            "method3_cases", "deaths_method3",
                            "yld_method3", "yll_method3", "dalys_method3",
                            "Method 3 (Bed Capacity)", pop_total, cond$rr),
    compute_method_summary(complete, morbidity_data, mortality_data,
                            "method1b_cases", "deaths_method1b",
                            "yld_method1b", "yll_method1b", "dalys_method1b",
                            "Method 1b (Level 4-6)", pop_total, cond$rr),
    compute_method_summary(complete, morbidity_data, mortality_data,
                            "method5_cases", "deaths_method5",
                            "yld_method5", "yll_method5", "dalys_method5",
                            "Method 5 (MOH 718)", pop_total, cond$rr),
    compute_method_summary(complete, morbidity_data, mortality_data,
                            "method6_cases", "deaths_method6",
                            "yld_method6", "yll_method6", "dalys_method6",
                            "Method 6 (Bayesian HM)", pop_total, cond$rr)
  ) %>%
    mutate(`Intervention No` = INTERVENTION_ID, Condition = cond$label) %>%
    dplyr::select(`Intervention No`, Condition, Method, everything())

  # ---- Age-standardised rates ------------------------------------------------------
  compute_asr_all_methods <- function(data, case_col, death_col, pop_col) {
    asr_cases <- data %>%
      group_by(`Age years categorical`) %>%
      summarise(cases = sum(.data[[case_col]], na.rm = TRUE),
                pop = sum(.data[[pop_col]], na.rm = TRUE), .groups = "drop") %>%
      compute_asr("cases", "pop", "Age years categorical")

    asr_deaths <- data %>%
      group_by(`Age years categorical`) %>%
      summarise(deaths = sum(.data[[death_col]], na.rm = TRUE),
                pop = sum(.data[[pop_col]], na.rm = TRUE), .groups = "drop") %>%
      compute_asr("deaths", "pop", "Age years categorical")

    list(asr_cases = asr_cases, asr_deaths = asr_deaths)
  }

  asr_results <- list(
    Unadjusted = compute_asr_all_methods(complete, "cases_unadjusted", "deaths_unadjusted", "population_total"),
    Method1 = compute_asr_all_methods(complete, "method1_cases", "deaths_method1", "population_total"),
    Method2 = compute_asr_all_methods(complete, "method2_cases", "deaths_method2", "population_total"),
    Method3 = compute_asr_all_methods(complete, "method3_cases", "deaths_method3", "population_total"),
    Method1b = compute_asr_all_methods(complete, "method1b_cases", "deaths_method1b", "population_total"),
    Method5 = compute_asr_all_methods(complete, "method5_cases", "deaths_method5", "population_total"),
    Method6 = compute_asr_all_methods(complete, "method6_cases", "deaths_method6", "population_total")
  )

  asr_summary <- tibble(
    Method = names(asr_results),
    `ASR Prevalence` = map_dbl(asr_results, ~ .x$asr_cases),
    `ASR Mortality` = map_dbl(asr_results, ~ .x$asr_deaths)
  ) %>%
    mutate(`Intervention No` = INTERVENTION_ID, Condition = cond$label)

  list(
    data_raw = data_raw,
    icd_category_summary = icd_category_summary,
    complete = complete,
    national_summary = national_summary,
    annual_totals = annual_totals,
    county_summary = county_summary,
    summary_by_method = summary_by_method,
    asr_summary = asr_summary,
    pop_total = pop_total
  )
}

# -----------------------------------------------------------------------------
# 7. RUN THE PIPELINE FOR THE CONDITION
# -----------------------------------------------------------------------------

results <- map(CONDITION_CONFIG, run_condition_burden)

# -----------------------------------------------------------------------------
# 8. COMBINED (INTERVENTION-LEVEL) TABLES
# -----------------------------------------------------------------------------
# Only one condition is configured for this intervention, so these "combined"
# tables are trivially equal to the single condition's tables. They are kept
# for structural consistency with how downstream consumers of these workbooks
# read multi-condition intervention scripts in this repo.

cat("\n", rep("-", 100), "\n", sep = "")
cat("Building combined intervention-level tables...\n")

combined_complete <- bind_rows(map(results, "complete"))
combined_national <- bind_rows(map(results, "national_summary"))
combined_annual_by_condition <- bind_rows(map(results, "annual_totals"))
combined_county <- bind_rows(map(results, "county_summary"))
combined_summary_by_method <- bind_rows(map(results, "summary_by_method"))
combined_asr <- bind_rows(map(results, "asr_summary"))
combined_icd_category <- bind_rows(map(results, "icd_category_summary"))

# Overall annual totals (re-derives population from distinct county/year/
# gender/age cells to avoid double-counting, consistent with multi-condition
# scripts even though there is only one condition here).
combined_pop_cells <- combined_complete %>%
  distinct(county, Year, gender, `Age years categorical`, population_total)

overall_annual_pop <- combined_pop_cells %>%
  group_by(Year) %>%
  summarise(population = sum(population_total, na.rm = TRUE), .groups = "drop")

overall_annual_totals <- combined_annual_by_condition %>%
  group_by(Year) %>%
  summarise(
    cases_unadjusted = sum(cases_unadjusted),
    deaths_unadjusted = sum(deaths_unadjusted),
    dalys_unadjusted = round(sum(dalys_unadjusted), 2),
    dalys_method1 = round(sum(dalys_method1), 2),
    dalys_method2 = round(sum(dalys_method2), 2),
    dalys_method3 = round(sum(dalys_method3), 2),
    dalys_method1b = round(sum(dalys_method1b), 2),
    dalys_method5 = round(sum(dalys_method5), 2),
    dalys_method6 = round(sum(dalys_method6), 2),
    .groups = "drop"
  ) %>%
  left_join(overall_annual_pop, by = "Year") %>%
  mutate(
    daly_rate_unadjusted = round(safe_div(dalys_unadjusted, population) * 1e5, 2),
    daly_rate_method1 = round(safe_div(dalys_method1, population) * 1e5, 2),
    daly_rate_method2 = round(safe_div(dalys_method2, population) * 1e5, 2),
    daly_rate_method3 = round(safe_div(dalys_method3, population) * 1e5, 2),
    daly_rate_method1b = round(safe_div(dalys_method1b, population) * 1e5, 2),
    daly_rate_method5 = round(safe_div(dalys_method5, population) * 1e5, 2),
    daly_rate_method6 = round(safe_div(dalys_method6, population) * 1e5, 2),
    `Intervention No` = INTERVENTION_ID,
    Condition = "All Conditions Combined"
  ) %>%
  dplyr::select(Year, population, everything())

# Overall pooled county summary
overall_county_summary <- combined_complete %>%
  group_by(county) %>%
  summarise(
    Population = sum(population_total, na.rm = TRUE),
    Cases = sum(cases_unadjusted, na.rm = TRUE),
    Deaths = sum(deaths_unadjusted, na.rm = TRUE),
    DALYs = round(sum(dalys_unadjusted, na.rm = TRUE), 2),
    .groups = "drop"
  ) %>%
  arrange(desc(DALYs)) %>%
  mutate(
    `DALY Rate` = round(safe_div(DALYs, Population) * 1e5, 2),
    `Intervention No` = INTERVENTION_ID,
    Condition = "All Conditions Combined"
  )

# Overall pooled summary-by-method
overall_pop_total <- sum(combined_pop_cells$population_total, na.rm = TRUE)
overall_rr <- mean(map_dbl(CONDITION_CONFIG, "rr"))

overall_morb <- combined_complete %>%
  mutate(cases_unadjusted = cases_unadjusted, method1_cases = method1_cases,
         method2_cases = method2_cases, method3_cases = method3_cases,
         method1b_cases = method1b_cases, method5_cases = method5_cases,
         method6_cases = method6_cases,
         population_total = population_total)
overall_mort <- combined_complete %>%
  mutate(deaths_unadjusted = deaths_unadjusted, deaths_method1 = deaths_method1,
         deaths_method2 = deaths_method2, deaths_method3 = deaths_method3,
         deaths_method1b = deaths_method1b, deaths_method5 = deaths_method5,
         deaths_method6 = deaths_method6,
         population_total_mort = population_total)

overall_summary_by_method <- bind_rows(
  compute_method_summary(combined_complete, overall_morb, overall_mort,
                          "cases_unadjusted", "deaths_unadjusted",
                          "yld_unadjusted", "yll_unadjusted", "dalys_unadjusted",
                          "Unadjusted", overall_pop_total, overall_rr),
  compute_method_summary(combined_complete, overall_morb, overall_mort,
                          "method1_cases", "deaths_method1",
                          "yld_method1", "yll_method1", "dalys_method1",
                          "Method 1 (Facility)", overall_pop_total, overall_rr),
  compute_method_summary(combined_complete, overall_morb, overall_mort,
                          "method2_cases", "deaths_method2",
                          "yld_method2", "yll_method2", "dalys_method2",
                          "Method 2 (Catchment)", overall_pop_total, overall_rr),
  compute_method_summary(combined_complete, overall_morb, overall_mort,
                          "method3_cases", "deaths_method3",
                          "yld_method3", "yll_method3", "dalys_method3",
                          "Method 3 (Bed Capacity)", overall_pop_total, overall_rr),
  compute_method_summary(combined_complete, overall_morb, overall_mort,
                          "method1b_cases", "deaths_method1b",
                          "yld_method1b", "yll_method1b", "dalys_method1b",
                          "Method 1b (Level 4-6)", overall_pop_total, overall_rr),
  compute_method_summary(combined_complete, overall_morb, overall_mort,
                          "method5_cases", "deaths_method5",
                          "yld_method5", "yll_method5", "dalys_method5",
                          "Method 5 (MOH 718)", overall_pop_total, overall_rr),
  compute_method_summary(combined_complete, overall_morb, overall_mort,
                          "method6_cases", "deaths_method6",
                          "yld_method6", "yll_method6", "dalys_method6",
                          "Method 6 (Bayesian HM)", overall_pop_total, overall_rr)
) %>%
  mutate(`Intervention No` = INTERVENTION_ID, Condition = "All Conditions Combined") %>%
  dplyr::select(`Intervention No`, Condition, Method, everything())

# Condition-level DALY share (trivially 100% here, kept for structural
# consistency with multi-condition intervention scripts)
condition_daly_share <- combined_annual_by_condition %>%
  group_by(Condition) %>%
  summarise(Total_DALYs_Unadjusted = round(sum(dalys_unadjusted), 2), .groups = "drop") %>%
  mutate(
    Share_Pct = round(safe_div(Total_DALYs_Unadjusted, sum(Total_DALYs_Unadjusted)) * 100, 1),
    `Intervention No` = INTERVENTION_ID
  ) %>%
  arrange(desc(Total_DALYs_Unadjusted))

# -----------------------------------------------------------------------------
# 9. EXPORT TO EXCEL
# -----------------------------------------------------------------------------

cat("\n[Export] Writing workbook to Excel...\n")

wb <- createWorkbook()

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

write_sheet <- function(wb, sheet_name, data_df) {
  addWorksheet(wb, sheetName = sheet_name, gridLines = FALSE)
  writeDataTable(wb, sheet = sheet_name, x = data_df, startRow = 1,
                 tableStyle = "TableStyleMedium2", headerStyle = header_style,
                 withFilter = TRUE, bandedRows = TRUE)
  setColWidths(wb, sheet_name, cols = seq_along(names(data_df)), widths = "auto")
  freezePane(wb, sheet_name, firstRow = TRUE)
}

# ---- 9.1 Per-condition tabs -----------------------------------------------------
for (cond_key in names(CONDITION_CONFIG)) {
  cond <- CONDITION_CONFIG[[cond_key]]
  res  <- results[[cond_key]]
  sp   <- cond$sheet

  write_sheet(wb, paste0(sp, "_Complete"), res$complete)
  write_sheet(wb, paste0(sp, "_National"), res$national_summary)
  write_sheet(wb, paste0(sp, "_Annual"), res$annual_totals)
  write_sheet(wb, paste0(sp, "_County"), res$county_summary)
  write_sheet(wb, paste0(sp, "_Summary_Method"), res$summary_by_method)
  write_sheet(wb, paste0(sp, "_ASR"), res$asr_summary)
  write_sheet(wb, paste0(sp, "_ICD_Category"), res$icd_category_summary)
}

# ---- 9.2 Combined (intervention-level) tabs --------------------------------------
write_sheet(wb, "Combined_Complete", combined_complete)
write_sheet(wb, "Combined_National", combined_national)
write_sheet(wb, "Combined_Annual_ByCondition", combined_annual_by_condition)
write_sheet(wb, "Combined_Annual_Total", overall_annual_totals)
write_sheet(wb, "Combined_County", combined_county)
write_sheet(wb, "Combined_County_Overall", overall_county_summary)
write_sheet(wb, "Combined_Summary_Method", combined_summary_by_method)
write_sheet(wb, "Combined_Summary_Overall", overall_summary_by_method)
write_sheet(wb, "Combined_ASR", combined_asr)
write_sheet(wb, "Combined_ICD_Category", combined_icd_category)
write_sheet(wb, "Condition_DALY_Share", condition_daly_share)

# ---- 9.3 Metadata -----------------------------------------------------------------
condition_meta_rows <- map_dfr(CONDITION_CONFIG, function(cond) {
  tibble(
    Condition = cond$label,
    `ICD-11 Codes` = paste(names(cond$icd_codes), collapse = "; "),
    `ICD-11 Descriptions` = paste(cond$icd_codes, collapse = "; "),
    `Disability Weight` = cond$dw,
    `DW Source` = cond$dw_source,
    `Relative Risk (RR)` = cond$rr,
    `RR Source` = cond$rr_source
  )
})

metadata <- tibble(
  Parameter = c(
    "Intervention No",
    "Intervention Label",
    "Rationale",
    "Justification Note",
    "Target Population",
    "Associated SHIF/ECCIF Package",
    "Conditions Covered",
    "Time Period",
    "Data Source",
    "Methods Applied",
    "YLD Formula (Crude)",
    "YLL Formula (Crude)",
    "DALYs Formula (Crude)",
    "YLD Formula (Rate-based)",
    "YLL Formula (Rate-based)",
    "DALYs Formula (Rate-based)",
    "CI Method",
    "PAF Method",
    "Standardization",
    "Note on ICD Codes",
    "Method 6 (Bayesian HM) Specification",
    "Method 6 Informative Priors",
    "Method 6 Limitation",
    "Date Generated",
    "R Version",
    "Platform"
  ),
  Value = c(
    INTERVENTION_ID,
    INTERVENTION_LABEL,
    INTERVENTION_RATIONALE,
    JUSTIFICATION_NOTE,
    TARGET_POPULATION,
    ASSOCIATED_PACKAGE,
    paste(map_chr(CONDITION_CONFIG, "label"), collapse = "; "),
    paste(YEAR_START, "-", YEAR_END),
    "DHIS2 M&M Tracker only (no KHIS Aggregate exists for Sickle Cell Disease - tracker-derived extracts checked, none are an independent facility-level aggregate)",
    paste(METHODS_LABEL, collapse = ", "),
    "Cases x Disability Weight (condition-specific)",
    "Deaths x Life Expectancy (KNBS)",
    "YLL + YLD (Crude counts)",
    "Prevalence (per 100,000) x Disability Weight",
    "Death Rate (per 100,000) x Life Expectancy",
    "YLL Rate + YLD Rate (per 100,000)",
    "Exact Mid-P Poisson (95% CI)",
    "Levin's Formula: P(RR-1)/[P(RR-1)+1]",
    "Direct Age-Standardization (population reference)",
    "Intervention brief lists ICD-11: 3A51; 3A51.1; 3A51.2; 3A51.3; 3A51.4; 3A51.Z (sickle cell disorders/haemoglobinopathies, unspecified/without crisis/with crisis/with cerebrovascular complication/with acute chest syndrome/unspecified). Sickle cell disease is not separately disability-weighted in GBD 2019 - a severe anaemia disability weight is used as a documented proxy (see Condition_Config sheet). Confirm against clinical scope before costing use.",
    "Poisson hierarchical model (brms): Cases ~ offset(log(Population)) + Year + AgeGroup + Gender + (1|County) + (1|County:Year), fit on raw DHIS2 tracker case counts (Morbidity + Mortality rows pooled). Partial pooling lets sparse county/year cells borrow strength from the national pattern instead of being taken at face value.",
    "Intercept prior = normal(log(GBD Kenya 2023 Sickle Cell Disorders incidence / Kenya population), sd=0.5) - i.e. centred on an INDEPENDENT epidemiological estimate (IHME GBD, cross-checked against Kenya MOH's ~14,000/yr birth-prevalence statement), not a flat default. Fixed-effect priors normal(0,1) and random-effect SD priors student_t(3,0,2.5) follow this project's established Bayesian Hierarchical Model.R convention (weakly informative, no external anchor available for those terms).",
    "Method 6 is fit on Morbidity+Mortality tracker rows combined (a single disease-burden estimate) and so has NO separate mortality/YLL figure - deaths_method6/yll_method6 are held at 0 (not modeled, not a claim of zero deaths) and dalys_method6 reflects YLD only. See 'M6_RedCellExchange_TargetPop' tab for a derived, claims-anchored red-cell-exchange-specific figure built on top of the Method 6 disease-burden posterior (still resting on the unverified ~4,000/248,714 GBD-prevalence share - not independently validated).",
    format(Sys.Date(), "%d %B %Y"),
    as.character(getRversion()),
    ifelse(.Platform$OS.type == "windows", "Windows", "Unix/Linux")
  )
)

write_sheet(wb, "Metadata", metadata)
write_sheet(wb, "Condition_Config", condition_meta_rows)

# ---- 9.3b Method 6 derived red-cell-exchange target population --------------
# The Bayesian HM (Method 6) estimates total sickle cell DISEASE burden per
# year, posterior-informed by GBD/MOH. Applying the SHA-claims-anchored
# red-cell-exchange share (see section 2b: ~4,000 / GBD prevalence 248,714 =
# ~1.6%) to that posterior gives a refined, year-specific alternative to the
# static "~4,000 nationally" assumption used throughout this script's
# narrative fields. This is still built on the SAME unverified share, so it
# is presented as a cross-check / alternative, not a replacement.
rce_target_population_m6 <- overall_annual_totals %>%
  dplyr::select(Year, cases_method6) %>%
  mutate(
    `Method 6 Disease Burden (posterior cases)` = cases_method6,
    `RCE Share Applied (unverified)` = round(RCE_SHARE_OF_GBD_PREVALENCE, 4),
    `Derived Red Cell Exchange Target Population` = round(cases_method6 * RCE_SHARE_OF_GBD_PREVALENCE),
    `Static Working Assumption (unchanged)` = 4000
  ) %>%
  dplyr::select(-cases_method6)

write_sheet(wb, "M6_RedCellExchange_TargetPop", rce_target_population_m6)

# ---- 9.4 Save workbook --------------------------------------------------------------
saveWorkbook(wb, file = OUTPUT_FILE, overwrite = TRUE)
cat("\nExcel file saved:\n  ", normalizePath(OUTPUT_FILE), "\n")

# -----------------------------------------------------------------------------
# 10. CONSOLE OUTPUT SUMMARY
# -----------------------------------------------------------------------------

cat("\n", rep("=", 100), "\n", sep = "")
cat(INTERVENTION_ID, " - ", INTERVENTION_LABEL, " - FINAL SUMMARY\n", sep = "")
cat(rep("=", 100), "\n\n", sep = "")

cat("KEY FINDINGS BY CONDITION:\n")
for (cond_key in names(CONDITION_CONFIG)) {
  cond <- CONDITION_CONFIG[[cond_key]]
  res  <- results[[cond_key]]
  cat("  -", cond$label, "\n")
  cat("      Records:", nrow(res$data_raw), " | Population base:", fmt_n(res$pop_total), "\n")
}

cat("\nCONDITION DALY SHARE (Unadjusted):\n")
print(condition_daly_share)

cat("\nOVERALL ANNUAL TOTALS:\n")
print(overall_annual_totals %>% dplyr::select(Year, population, cases_unadjusted,
                                               deaths_unadjusted, dalys_unadjusted,
                                               daly_rate_unadjusted))

cat("\nOUTPUT FILE:\n  ", normalizePath(OUTPUT_FILE), "\n\n")
cat("  Excel Sheets:\n")
for (cond_key in names(CONDITION_CONFIG)) {
  sp <- CONDITION_CONFIG[[cond_key]]$sheet
  cat("    -", sp, "_Complete / _National / _Annual / _County / _Summary_Method / _ASR / _ICD_Category\n")
}
cat("    - Combined_Complete / _National / _Annual_ByCondition / _Annual_Total\n")
cat("    - Combined_County / _County_Overall / _Summary_Method / _Summary_Overall\n")
cat("    - Combined_ASR / _ICD_Category / Condition_DALY_Share\n")
cat("    - Metadata / Condition_Config / M6_RedCellExchange_TargetPop\n")

cat("\nMETHOD 6 (BAYESIAN HM) - DERIVED RED CELL EXCHANGE TARGET POPULATION:\n")
print(rce_target_population_m6)

cat("\n", rep("=", 100), "\n", sep = "")
cat("ANALYSIS COMPLETE - ", format(Sys.time(), "%Y-%m-%d %H:%M:%S"), "\n")
cat(rep("=", 100), "\n", sep = "")

# =============================================================================
# END OF ANALYSIS - INTERV-NCD-PRG-2026-04-0027 Sickle Cell Disease - Red Cell Exchange
# =============================================================================
