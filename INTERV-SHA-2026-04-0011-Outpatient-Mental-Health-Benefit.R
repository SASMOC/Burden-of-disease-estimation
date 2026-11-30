# =============================================================================
# INTERV-SHA-2026-04-0011   Outpatient Mental Health Benefit - Counselling,
#                            Psychotherapy, Psychiatric Follow-Up Care and
#                            Medication Management
# BURDEN OF DISEASE / UTILIZATION ANALYSIS - COMPLETE IMPLEMENTATION (Multi-Group)
# =============================================================================
# GROUPS COVERED (confirmed column mapping against mental_health_outpatients.xls):
#   1. Outpatient Mental Health First Visit       <- "Total new Outpatients with
#      mental health conditions (<5 and >5 Yrs)"
#   2. Outpatient Mental Health Psychiatric Follow-Up Visit <- "MOH 711 Mental
#      Health Referrals"
#   3. Outpatient Mental Health Psychotherapy Follow-Up <- "total psychotherapy"
#      (MOH 744 Individual Psychotherapy + MOH 744 Group Psychotherapy)
#   4. Outpatient Mental Health OT Follow-Up       <- "MOH 750_No. of patients
#      attendance"
#
# DATA SOURCE: "mental_health_outpatients.xls" - a KHIS aggregate export, county x
# year granularity (47 counties, 2022-2026). Unlike the DHIS2 M&M tracker used
# elsewhere in this project, this source has NO facility/KEPH-level, age, gender,
# or mortality dimension - it is a pure county-year outpatient-visit-count
# aggregate. This forces several documented departures from the standard template:
#
#   - M1 (Facility) / M2 (Catchment): the `weightings` table's
#     weights_by_facility/weight_by_catchment_pop columns are genuinely
#     KEPH-level-specific (Level 2-6 differ within a county), but this source has
#     no facility/KEPH-level breakdown to apply them correctly. A county-level
#     BLENDED weight (weighted mean across KEPH levels, weighted by
#     `facility_reported`) is used as a documented proxy instead of the standard
#     facility-specific weighting used elsewhere in this project.
#   - M3 (Bed Capacity) / M1b (Level 4-6) / M5 (MOH 718): these weights are
#     already single per-county(-year) constants in `weightings`/`moh_718_rate`
#     (verified - identical across KEPH-level rows for a given county), so they
#     apply directly with no proxy needed, exactly as in other scripts.
#   - YLL / Mortality: this source has no death counts for any of the four
#     groups (pure outpatient visit counts), so no YLL, CFR, or mortality rate
#     is computed. DALYs = YLD only, documented explicitly throughout.
#   - ASR (age-standardisation): not computable - no age breakdown exists in
#     this county-year aggregate. Omitted (no ASR sheet), rather than a
#     misleading placeholder.
#   - PAF: omitted for the same reason as CFR/mortality - Levin's formula is
#     defined in terms of attributable *mortality* risk, which has no meaning
#     without death data here.
#
# DISABILITY WEIGHTS: no GBD sequela corresponds to "outpatient visit type" -
# these are service-utilization categories spanning a range of mental and
# behavioural conditions, not a single diagnosis. Each group's DW is a
# documented severity-tier proxy (see Condition_Config sheet), reflecting the
# typical clinical severity/functional impairment implied by that visit type
# (e.g. OT follow-up implies more severe functional impairment than a routine
# psychotherapy follow-up). NOT clinically adjudicated for this specific
# intervention - confirm against programme scope before costing use.
# =============================================================================

# -----------------------------------------------------------------------------
# 0. ENVIRONMENT SETUP & DEPENDENCIES
# -----------------------------------------------------------------------------

rm(list = ls())
gc()

required_packages <- c(
  "tidyverse", "openxlsx", "lubridate", "janitor",
  "scales", "knitr", "kableExtra", "ggplot2", "patchwork",
  "stringr", "here", "readxl"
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
# 2. INTERVENTION & GROUP CONFIGURATION
# -----------------------------------------------------------------------------

INTERVENTION_ID <- "INTERV-SHA-2026-04-0011"
INTERVENTION_LABEL <- "Outpatient Mental Health Benefit - Counselling, Psychotherapy, Psychiatric Follow-Up Care and Medication Management"
INTERVENTION_RATIONALE <- paste(
  "Outpatient mental health service package covering first-contact assessment,",
  "psychiatric follow-up/medication management, psychotherapy follow-up, and",
  "occupational therapy (OT) follow-up, reported via KHIS aggregate (MOH 711/",
  "MOH 744/MOH 750 forms)."
)
TARGET_POPULATION <- paste(
  "Outpatients presenting with mental health conditions requiring first assessment,",
  "ongoing psychiatric medication management, psychotherapy, or occupational",
  "therapy follow-up at KHIS-reporting facilities nationally."
)

YEAR_START <- 2022
YEAR_END   <- 2025
METHODS_LABEL <- c("Unadjusted", "M1_Facility (county-blended proxy)",
                    "M2_Catchment (county-blended proxy)", "M3_BedCapacity",
                    "M1b_Level4-6", "M5_MOH718",
                    "M0_KHIS_Aggregate (Psychotherapy Follow-Up only, MOH 744 reporting rate)")

# One entry per outpatient-visit group. `source_col` is the cleaned column name
# built in Section 5 below (see header comment for the confirmed KHIS-column
# mapping). `sheet` is the abbreviated prefix used for that group's tabs.
CONDITION_CONFIG <- list(
  first_visit = list(
    key         = "first_visit",
    label       = "Outpatient Mental Health First Visit",
    sheet       = "FirstVisit",
    source_col  = "first_visit",
    khis_col    = "Total new Outpatients with mental health conditions (<5 and >5 Yrs)",
    dw          = 0.145,
    dw_source   = "GBD 2019 - Mental disorders, moderate (proxy; a first-contact assessment visit spans undifferentiated severity, so a moderate-tier disability weight is used as a documented proxy - not clinically adjudicated)",
    rr          = NA_real_,
    rr_source   = "Not applicable - no mortality data in this source (see header note)"
  ),
  psychiatric_followup = list(
    key         = "psychiatric_followup",
    label       = "Outpatient Mental Health Psychiatric Follow-Up Visit",
    sheet       = "PsychFollowup",
    source_col  = "psychiatric_followup",
    khis_col    = "MOH 711 Mental Health Referrals",
    dw          = 0.17,
    dw_source   = "GBD 2019 - Mental disorders, moderate-severe (proxy; psychiatric follow-up/medication-management visits imply an established diagnosis under active pharmacological management, typically more severe than a first-contact visit - not clinically adjudicated)",
    rr          = NA_real_,
    rr_source   = "Not applicable - no mortality data in this source (see header note)"
  ),
  psychotherapy_followup = list(
    key         = "psychotherapy_followup",
    label       = "Outpatient Mental Health Psychotherapy Follow-Up",
    sheet       = "PsychotherapyFU",
    source_col  = "psychotherapy_followup",
    khis_col    = "total psychotherapy (MOH 744 Individual + Group Psychotherapy)",
    dw          = 0.1,
    dw_source   = "GBD 2019 - Mental disorders, mild-moderate (proxy; talk-therapy-only follow-up without a medication-management component typically implies milder functional impairment than psychiatric follow-up - not clinically adjudicated)",
    rr          = NA_real_,
    rr_source   = "Not applicable - no mortality data in this source (see header note)"
  ),
  ot_followup = list(
    key         = "ot_followup",
    label       = "Outpatient Mental Health OT Follow-Up",
    sheet       = "OTFollowup",
    source_col  = "ot_followup",
    khis_col    = "MOH 750_No. of patients attendance",
    dw          = 0.35,
    dw_source   = "GBD 2019 - Mental disorders, severe (proxy; occupational-therapy follow-up implies functional/rehabilitative impairment consistent with a severe-tier disability weight - not clinically adjudicated)",
    rr          = NA_real_,
    rr_source   = "Not applicable - no mortality data in this source (see header note)"
  )
)

# Output configuration
OUTPUT_CONFIG <- list(
  dir = "Outputs",
  prefix = paste0("INTERV-SHA-2026-04-0011", "_", "Outpatient_Mental_Health_Benefit"),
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

fmt_n <- function(x) formatC(round(x, 0), format = "f", digits = 0, big.mark = ",")
fmt_r <- function(x) formatC(round(x, 2), format = "f", digits = 2)
fmt_ci <- function(est, lo, hi, fmt = fmt_r) {
  paste0(fmt(est), " (", fmt(lo), " - ", fmt(hi), ")")
}
fmt_ci_n <- function(est, lo, hi) {
  paste0(fmt_n(est), " (", fmt_n(lo), " - ", fmt_n(hi), ")")
}

#' Utilization-burden method summary (cases, DALYs=YLD, rates, 95% CI).
#' No mortality/YLL/CFR/PAF/ASR - this data source has no death or age
#' breakdown (see header note).
compute_method_summary_util <- function(complete_df, case_col, dw, method_name, pop_total) {

  total_cases <- sum(complete_df[[case_col]], na.rm = TRUE)
  ci_cases <- poisson_ci(total_cases)

  total_yld <- total_cases * dw
  ci_yld    <- poisson_ci(round(total_yld))

  crude_prev <- safe_div(total_cases, pop_total) * 1e5
  prev_lo <- safe_div(ci_cases$lo, pop_total) * 1e5
  prev_hi <- safe_div(ci_cases$hi, pop_total) * 1e5

  yld_rate    <- safe_div(total_yld, pop_total) * 1e5
  yld_rate_lo <- safe_div(ci_yld$lo, pop_total) * 1e5
  yld_rate_hi <- safe_div(ci_yld$hi, pop_total) * 1e5

  tibble(
    Method = method_name,
    Visits = fmt_ci_n(total_cases, ci_cases$lo, ci_cases$hi),
    `Visits (Rate per 100k)` = fmt_ci(crude_prev, prev_lo, prev_hi),
    `DALYs (=YLD)` = fmt_ci_n(total_yld, ci_yld$lo, ci_yld$hi),
    `DALYs Rate per 100k` = fmt_ci(yld_rate, yld_rate_lo, yld_rate_hi)
  )
}

# -----------------------------------------------------------------------------
# 4. POPULATION LOOKUP (county x Year, all ages/genders combined)
# -----------------------------------------------------------------------------
# This source has no age/gender breakdown, so the population denominator is
# collapsed to county x Year (summed across the full population table).

pop_county_year <- population %>%
  mutate(
    county = case_when(
      county == "Elgeyo-\n Marakwet" ~ "Elgeyo Marakwet",
      TRUE ~ county
    )
  ) %>%
  group_by(county, year_le) %>%
  summarise(population_total = sum(population, na.rm = TRUE), .groups = "drop") %>%
  rename(Year = year_le)

# -----------------------------------------------------------------------------
# 4b. COUNTY-LEVEL WEIGHTS (M1-M5), BLENDING KEPH LEVELS WHERE NEEDED
# -----------------------------------------------------------------------------
# weght_by_bedcapacity and `weights by_level_4_6` are already single per-county
# constants (verified identical across KEPH-level rows) - used directly.
# weights_by_facility and weight_by_catchment_pop genuinely vary by KEPH level;
# since this source has no facility/KEPH-level breakdown, a `facility_reported`
# -weighted mean across KEPH levels is used as a documented county-level proxy.

county_weights <- weightings %>%
  group_by(county) %>%
  summarise(
    facility_weight_blended  = safe_div(sum(weights_by_facility * facility_reported, na.rm = TRUE),
                                         sum(facility_reported, na.rm = TRUE)),
    catchment_weight_blended = safe_div(sum(weight_by_catchment_pop * facility_reported, na.rm = TRUE),
                                         sum(facility_reported, na.rm = TRUE)),
    bedcapacity_weight       = first(na.omit(weght_by_bedcapacity)),
    level46_weight           = first(na.omit(`weights by_level_4_6`)),
    .groups = "drop"
  )

cat("\n[4b] County-level blended weights built for", nrow(county_weights), "counties.\n")

# -----------------------------------------------------------------------------
# 5. LOAD KHIS AGGREGATE SOURCE (mental_health_outpatients.xls)
# -----------------------------------------------------------------------------

cat("\n", rep("=", 100), "\n", sep = "")
cat(INTERVENTION_ID, " ", INTERVENTION_LABEL, " - BURDEN OF DISEASE ANALYSIS\n", sep = "")
cat(rep("=", 100), "\n\n", sep = "")

cat("[5] Loading KHIS aggregate source (mental_health_outpatients.xls)...\n")

mh_raw <- read_excel("mental_health_outpatients.xls")

mh_source <- mh_raw %>%
  transmute(
    Year = as.integer(Year),
    county = fix_county_names(county),
    first_visit             = `Total new Outpatients with mental health conditions (<5 and >5 Yrs)`,
    psychiatric_followup    = `MOH 711 Mental Health Referrals`,
    psychotherapy_followup  = `total psychotherapy`,
    ot_followup              = `MOH 750_No. of patients attendance`,
    reported_prevalence_pct = `new outpatients with mental health conditions as percentage  of the total population (%)`
  ) %>%
  filter(Year >= YEAR_START, Year <= YEAR_END)

cat("   Source rows (", YEAR_START, "-", YEAR_END, "):", nrow(mh_source), "| Counties:", n_distinct(mh_source$county), "\n")

# -----------------------------------------------------------------------------
# 5b. KHIS-REPORTED PREVALENCE CROSS-CHECK (First Visit group only)
# -----------------------------------------------------------------------------
# mental_health_outpatients.xls also reports "new outpatients with mental
# health conditions as percentage of the total population (%)" per
# county-year - i.e. an independent, already-computed prevalence estimate for
# the First Visit group specifically. This is a PERCENTAGE (0-1.06 observed
# range, e.g. 0.26 = 0.26%), so it is divided by 100 to get the true decimal
# proportion before being multiplied by population - dividing a percentage by
# 100 to recover the proportion it represents, not a repeat of the earlier
# Share_Pct bug (that one was a broken aggregation, this is a unit
# conversion). The resulting KHIS-implied case count is compared against the
# raw "Total new Outpatients..." count used as First Visit's Unadjusted cases,
# as an independent triangulation check.
# -----------------------------------------------------------------------------

first_visit_khis_check <- mh_source %>%
  left_join(pop_county_year, by = c("county", "Year")) %>%
  transmute(
    Year, county,
    Reported_Prevalence_Pct = reported_prevalence_pct,
    Reported_Prevalence_Proportion = reported_prevalence_pct / 100,
    Population = population_total,
    KHIS_Implied_Cases = round(reported_prevalence_pct / 100 * population_total, 0),
    Tracker_Reported_Cases = first_visit,
    Ratio_KHIS_to_Tracker = round(safe_div(KHIS_Implied_Cases, Tracker_Reported_Cases), 2),
    `Intervention No` = INTERVENTION_ID
  )

cat("   First Visit KHIS-reported-prevalence cross-check built for", nrow(first_visit_khis_check), "county-year rows.\n")
cat("   National-level check (2022-2025):\n")
print(
  first_visit_khis_check %>%
    group_by(Year) %>%
    summarise(
      KHIS_Implied_Cases = sum(KHIS_Implied_Cases, na.rm = TRUE),
      Tracker_Reported_Cases = sum(Tracker_Reported_Cases, na.rm = TRUE),
      .groups = "drop"
    ) %>%
    mutate(Ratio = round(safe_div(KHIS_Implied_Cases, Tracker_Reported_Cases), 2))
)

# -----------------------------------------------------------------------------
# 5c. MOH 744-SPECIFIC REPORTING RATE (Psychotherapy Follow-Up Method 5)
# -----------------------------------------------------------------------------
# "Reporting rates 711,Mental health and MOH 750.csv" carries a "Mental Health
# Reporting Summary Version 2023 - Reporting rate" row - the reporting-
# completeness rate for the specific tool that feeds MOH 744 (Individual +
# Group Psychotherapy, i.e. this script's Psychotherapy Follow-Up group). The
# 2023 column is 0% for every one of the 47 counties (confirmed directly from
# the source file), so it cannot be used on its own as a Method-5 divisor for
# 2023 specifically. Per instruction, the PER-COUNTY MEAN reporting rate
# across all available years (2017-2026) is used instead as a single blended
# rate applied uniformly across years - low (median ~0.13%, national mean
# ~0.70%, 3 counties at exactly 0%) reflecting genuinely very low uptake of
# this newly-introduced reporting tool, not a data error. This replaces the
# generic MOH 718 rate (used for the other three groups) for Method 5 in the
# Psychotherapy Follow-Up group ONLY, since it is the tool-specific
# completeness rate for that exact data stream.
# -----------------------------------------------------------------------------

cat("\n[5c] Loading MOH 744-specific reporting rate for Psychotherapy Follow-Up Method 5...\n")

mh744_reporting_rate <- read_csv("Reporting rates 711,Mental health and MOH 750.csv", show_col_types = FALSE) %>%
  filter(dataname == "Mental Health Reporting Summary Version 2023 - Reporting rate") %>%
  pivot_longer(cols = as.character(2017:2026), names_to = "year", values_to = "rate") %>%
  mutate(county = fix_county_names(county)) %>%
  group_by(county) %>%
  summarise(mh744_rate_mean = mean(rate, na.rm = TRUE), .groups = "drop")

cat("   Per-county mean MOH 744 reporting rate built for", nrow(mh744_reporting_rate), "counties",
    "(national mean:", round(mean(mh744_reporting_rate$mh744_rate_mean), 3), "%,",
    sum(mh744_reporting_rate$mh744_rate_mean == 0), "counties at exactly 0%).\n")

# -----------------------------------------------------------------------------
# 6. CORE PER-GROUP UTILIZATION/BURDEN PIPELINE
# -----------------------------------------------------------------------------

run_group_burden <- function(cond) {

  cat("\n", rep("-", 100), "\n", sep = "")
  cat("[", cond$label, "] Building county-year utilization series (KHIS column: '", cond$khis_col, "')...\n", sep = "")

  data_raw <- mh_source %>%
    transmute(county, Year, cases = .data[[cond$source_col]]) %>%
    filter(!is.na(cases))

  cat("   County-year records:", nrow(data_raw), "| Total visits:", fmt_n(sum(data_raw$cases, na.rm = TRUE)), "\n")

  if (nrow(data_raw) == 0) {
    warning(cond$label, ": no records found for source column '", cond$source_col, "'.")
  }

  # ---- Combine county-year cases with population + weights + reporting rate ----
  # Method 5 uses the generic MOH 718 rate for all four groups, as everywhere
  # else in this project. Method 0 (KHIS Aggregate) is an ADDITIONAL,
  # group-specific column - present only for Psychotherapy Follow-Up - using
  # the MOH 744-specific reporting rate (Section 5c) to adjust this group's
  # own KHIS aggregate count, matching the "Method 0 (KHIS Aggregate)"
  # convention used throughout this project (a triangulation source that
  # isn't present for every condition/group).
  has_khis_group <- cond$key == "psychotherapy_followup"

  complete <- data_raw %>%
    left_join(pop_county_year, by = c("county", "Year")) %>%
    left_join(county_weights, by = "county") %>%
    left_join(moh_718_rate %>% dplyr::select(Year = year, county, rate1), by = c("Year", "county")) %>%
    left_join(mh744_reporting_rate, by = "county") %>%
    mutate(
      cases_unadjusted = cases,
      cases_method1  = round(safe_div(cases, facility_weight_blended), 0),
      cases_method2  = round(safe_div(cases, catchment_weight_blended), 0),
      cases_method3  = round(safe_div(cases, bedcapacity_weight), 0),
      cases_method1b = round(safe_div(cases, level46_weight), 0),
      cases_method5  = round(safe_div(cases, rate1 / 100), 0),
      cases_method0  = if (has_khis_group) round(safe_div(cases, mh744_rate_mean / 100), 0) else NA_real_,

      yld_unadjusted = cases_unadjusted * cond$dw,
      yld_method1    = cases_method1 * cond$dw,
      yld_method2    = cases_method2 * cond$dw,
      yld_method3    = cases_method3 * cond$dw,
      yld_method1b   = cases_method1b * cond$dw,
      yld_method5    = cases_method5 * cond$dw,
      yld_method0    = cases_method0 * cond$dw,

      dalys_unadjusted = yld_unadjusted,
      dalys_method1    = yld_method1,
      dalys_method2    = yld_method2,
      dalys_method3    = yld_method3,
      dalys_method1b   = yld_method1b,
      dalys_method5    = yld_method5,
      dalys_method0    = yld_method0,

      `Intervention No` = INTERVENTION_ID,
      Group = cond$label
    ) %>%
    filter(!is.na(county))

  pop_cells <- complete %>% distinct(county, Year, population_total)
  pop_total <- sum(pop_cells$population_total, na.rm = TRUE)

  # ---- Annual totals ----------------------------------------------------------
  annual_pop <- pop_cells %>% group_by(Year) %>% summarise(population = sum(population_total, na.rm = TRUE), .groups = "drop")

  annual_totals <- complete %>%
    group_by(Year) %>%
    summarise(
      cases_unadjusted = sum(cases_unadjusted, na.rm = TRUE),
      cases_method1  = sum(cases_method1, na.rm = TRUE),
      cases_method2  = sum(cases_method2, na.rm = TRUE),
      cases_method3  = sum(cases_method3, na.rm = TRUE),
      cases_method1b = sum(cases_method1b, na.rm = TRUE),
      cases_method5  = sum(cases_method5, na.rm = TRUE),
      cases_method0  = sum(cases_method0, na.rm = TRUE),
      dalys_unadjusted = round(sum(dalys_unadjusted, na.rm = TRUE), 2),
      dalys_method1    = round(sum(dalys_method1, na.rm = TRUE), 2),
      dalys_method2    = round(sum(dalys_method2, na.rm = TRUE), 2),
      dalys_method3    = round(sum(dalys_method3, na.rm = TRUE), 2),
      dalys_method1b   = round(sum(dalys_method1b, na.rm = TRUE), 2),
      dalys_method5    = round(sum(dalys_method5, na.rm = TRUE), 2),
      dalys_method0    = round(sum(dalys_method0, na.rm = TRUE), 2),
      .groups = "drop"
    ) %>%
    left_join(annual_pop, by = "Year") %>%
    mutate(
      daly_rate_unadjusted = round(safe_div(dalys_unadjusted, population) * 1e5, 2),
      daly_rate_method1    = round(safe_div(dalys_method1, population) * 1e5, 2),
      daly_rate_method2    = round(safe_div(dalys_method2, population) * 1e5, 2),
      daly_rate_method3    = round(safe_div(dalys_method3, population) * 1e5, 2),
      daly_rate_method1b   = round(safe_div(dalys_method1b, population) * 1e5, 2),
      daly_rate_method5    = round(safe_div(dalys_method5, population) * 1e5, 2),
      daly_rate_method0    = round(safe_div(dalys_method0, population) * 1e5, 2),
      `Intervention No` = INTERVENTION_ID, Group = cond$label
    ) %>%
    dplyr::select(Year, population, everything())

  # ---- County summary -----------------------------------------------------------
  county_summary <- complete %>%
    group_by(county) %>%
    summarise(
      Population = sum(population_total, na.rm = TRUE),
      Visits = sum(cases_unadjusted, na.rm = TRUE),
      DALYs = round(sum(dalys_unadjusted, na.rm = TRUE), 2),
      `DALY Rate` = round(safe_div(sum(dalys_unadjusted, na.rm = TRUE),
                                    sum(population_total, na.rm = TRUE)) * 1e5, 2),
      .groups = "drop"
    ) %>%
    arrange(desc(Visits)) %>%
    mutate(`Intervention No` = INTERVENTION_ID, Group = cond$label)

  # ---- Summary by method (with 95% CI) -----------------------------------------
  summary_by_method <- bind_rows(
    compute_method_summary_util(complete, "cases_unadjusted", cond$dw, "Unadjusted", pop_total),
    compute_method_summary_util(complete, "cases_method1", cond$dw, "Method 1 (Facility, county-blended proxy)", pop_total),
    compute_method_summary_util(complete, "cases_method2", cond$dw, "Method 2 (Catchment, county-blended proxy)", pop_total),
    compute_method_summary_util(complete, "cases_method3", cond$dw, "Method 3 (Bed Capacity)", pop_total),
    compute_method_summary_util(complete, "cases_method1b", cond$dw, "Method 1b (Level 4-6)", pop_total),
    compute_method_summary_util(complete, "cases_method5", cond$dw, "Method 5 (MOH 718)", pop_total)
  )

  if (has_khis_group) {
    summary_by_method <- bind_rows(
      summary_by_method,
      compute_method_summary_util(complete, "cases_method0", cond$dw, "Method 0 (KHIS Aggregate, MOH 744 reporting rate)", pop_total)
    )
  }

  summary_by_method <- summary_by_method %>%
    mutate(`Intervention No` = INTERVENTION_ID, Group = cond$label) %>%
    dplyr::select(`Intervention No`, Group, Method, everything())

  cat("   Complete dataset rows:", nrow(complete), "| Population base:", fmt_n(pop_total), "\n")

  list(
    data_raw = data_raw,
    complete = complete,
    annual_totals = annual_totals,
    county_summary = county_summary,
    summary_by_method = summary_by_method,
    pop_total = pop_total
  )
}

# -----------------------------------------------------------------------------
# 6b. TRACKER-BASED "MENTAL HEALTH CONDITIONS" PIPELINE (DHIS2 M&M Tracker)
# -----------------------------------------------------------------------------
# The four groups above (Section 6) are visit-TYPE counts from the KHIS
# aggregate (mental_health_outpatients.xls) - the tracker (dfs_df) has no
# visit-type dimension at all, only ICD-11-coded diagnosis events, so it
# cannot be split into "first visit vs follow-up" the way the KHIS aggregate
# can. Instead, this section runs the SAME standard Unadjusted+M1-M5 tracker
# pipeline used throughout this project (full age/gender/mortality/YLL/ASR -
# unlike the KHIS-aggregate groups above, the tracker DOES report deaths for
# these ICD codes: 1,326 Mortality-mode records found) for ICD-11 codes 6A-6E
# ("Mental, behavioural or neurodevelopmental disorders" chapter) as ONE
# combined "Mental Health Conditions" condition - an independent,
# diagnosis-based reference total, shown alongside (not blended into) the
# four KHIS-aggregate visit-type groups in the Distribution_Summary sheet.
# -----------------------------------------------------------------------------

cat("\n[6b] Building tracker-based 'Mental Health Conditions' pipeline (ICD-11 6A-6E)...\n")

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

df_dfs_mh <- dfs_df %>%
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

aggregate_cases_mh <- function(df) {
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

poisson_ci_full <- poisson_ci  # already defined identically in Section 3, reused here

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

MH_TRACKER_DW <- 0.15
MH_TRACKER_DW_SOURCE <- "GBD 2019 - blended proxy across the ICD-11 6A-6E 'Mental, behavioural or neurodevelopmental disorders' chapter (schizophrenia, mood, anxiety, substance use, etc. combined) - a single composite weight standing in for a very heterogeneous group of conditions, not clinically adjudicated"
MH_TRACKER_RR <- 2.0
MH_TRACKER_RR_SOURCE <- "Literature proxy - excess all-cause mortality risk among people with mental/behavioural disorders relative to the general population"

#' Full method summary (cases, deaths, DALYs, rates, CI, PAF, ASR) - identical
#' to the standard compute_method_summary() used throughout this project.
compute_method_summary_full <- function(complete_df, morb_df, mort_df,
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

  crude_prev     <- safe_div(total_cases, pop_total) * 1e5
  mortality_rate <- safe_div(total_deaths, pop_total) * 1e5
  cfr            <- safe_div(total_deaths, total_cases + total_deaths) * 100
  daly_rate      <- safe_div(total_dalys, pop_total) * 1e5

  prev_lo <- safe_div(ci_cases$lo, pop_total) * 1e5
  prev_hi <- safe_div(ci_cases$hi, pop_total) * 1e5
  mort_lo <- safe_div(ci_deaths$lo, pop_total) * 1e5
  mort_hi <- safe_div(ci_deaths$hi, pop_total) * 1e5
  daly_rate_lo <- safe_div(ci_dalys$lo, pop_total) * 1e5
  daly_rate_hi <- safe_div(ci_dalys$hi, pop_total) * 1e5
  cfr_lo <- safe_div(ci_deaths$lo, total_cases + total_deaths) * 100
  cfr_hi <- safe_div(ci_deaths$hi, total_cases + total_deaths) * 100

  paf    <- levin_paf(total_cases, pop_total, rr_value)
  paf_lo <- levin_paf(ci_cases$lo, pop_total, rr_value)
  paf_hi <- levin_paf(ci_cases$hi, pop_total, rr_value)

  asr_prev <- asr_mort <- NA_real_
  if (!is.null(morb_df) && nrow(morb_df) > 0) {
    tryCatch({
      age_prev <- morb_df %>%
        group_by(`Age years categorical`) %>%
        summarise(cases = sum(.data[[case_col]], na.rm = TRUE),
                  pop = sum(population_total, na.rm = TRUE), .groups = "drop")
      if (sum(age_prev$pop, na.rm = TRUE) > 0) asr_prev <- compute_asr(age_prev, "cases", "pop", "Age years categorical")
    }, error = function(e) {})
  }
  if (!is.null(mort_df) && nrow(mort_df) > 0) {
    tryCatch({
      age_mort <- mort_df %>%
        group_by(`Age years categorical`) %>%
        summarise(deaths = sum(.data[[death_col]], na.rm = TRUE),
                  pop = sum(population_total_mort, na.rm = TRUE), .groups = "drop")
      if (sum(age_mort$pop, na.rm = TRUE) > 0) asr_mort <- compute_asr(age_mort, "deaths", "pop", "Age years categorical")
    }, error = function(e) {})
  }

  tibble(
    Method = method_name,
    Cases = fmt_ci_n(total_cases, ci_cases$lo, ci_cases$hi),
    Deaths = fmt_ci_n(total_deaths, ci_deaths$lo, ci_deaths$hi),
    DALYs = fmt_ci_n(total_dalys, ci_dalys$lo, ci_dalys$hi),
    `DALYs (Rate per 100k)` = fmt_ci(daly_rate, daly_rate_lo, daly_rate_hi),
    Prevalence = fmt_ci(crude_prev, prev_lo, prev_hi),
    Mortality = fmt_ci(mortality_rate, mort_lo, mort_hi),
    CFR = paste0(fmt_r(cfr), "% (", fmt_r(cfr_lo), "% - ", fmt_r(cfr_hi), "%)"),
    `ASR Prevalence` = fmt_ci(asr_prev, NA_real_, NA_real_),
    `ASR Mortality` = fmt_ci(asr_mort, NA_real_, NA_real_),
    PAF = paste0(fmt_r(paf), "% (", fmt_r(paf_lo), "% - ", fmt_r(paf_hi), "%)")
  )
}

data_raw_mh_tracker <- df_dfs_mh %>%
  filter(grepl("^6a|^6b|^6c|^6d|^6e", Final_Code, ignore.case = TRUE)) %>%
  mutate(
    icd_category = str_extract(str_to_upper(Final_Code), "^6[A-E]"),
    icd_category = ifelse(is.na(icd_category), "Other", icd_category)
  )

cat("   Tracker records matching ICD-11 6A-6E:", nrow(data_raw_mh_tracker), "\n")

mh_icd_category_summary <- data_raw_mh_tracker %>%
  group_by(icd_category, Year) %>%
  summarise(
    Records = n(),
    Morbidity = sum(`M&MCCoD  Reporting Mode` == "Morbidity"),
    Mortality = sum(`M&MCCoD  Reporting Mode` == "Mortality"),
    .groups = "drop"
  ) %>%
  mutate(`Intervention No` = INTERVENTION_ID, Condition = "Mental Health Conditions (Tracker)")

mtd1_mh <- data_raw_mh_tracker %>%
  aggregate_cases_mh() %>%
  left_join(weightings %>% dplyr::select(county, `Keph level`, weights_by_facility),
            by = c("county", "keph_level_name" = "Keph level")) %>%
  mutate(cases_weighted = round(safe_div(cases, weights_by_facility), 0)) %>%
  group_by(county, gender, `Age years categorical`, Year, `M&MCCoD  Reporting Mode`) %>%
  summarise(cases_total = sum(cases, na.rm = TRUE), estimated_cases_total = sum(cases_weighted, na.rm = TRUE), .groups = "drop") %>%
  left_join(population1, by = POP_KEYS)

mtd2_mh <- data_raw_mh_tracker %>%
  aggregate_cases_mh() %>%
  left_join(weightings %>% dplyr::select(county, `Keph level`, weight_by_catchment_pop) %>% filter(!is.na(weight_by_catchment_pop)),
            by = c("county", "keph_level_name" = "Keph level")) %>%
  mutate(cases_weighted = round(safe_div(cases, weight_by_catchment_pop), 0)) %>%
  group_by(county, gender, `Age years categorical`, Year, `M&MCCoD  Reporting Mode`) %>%
  summarise(cases_total = sum(cases, na.rm = TRUE), estimated_cases_total = sum(cases_weighted, na.rm = TRUE), .groups = "drop") %>%
  left_join(population1, by = POP_KEYS)

mtd3_mh <- data_raw_mh_tracker %>%
  aggregate_cases_mh() %>%
  left_join(weightings %>% dplyr::select(county, weght_by_bedcapacity) %>% filter(!is.na(weght_by_bedcapacity)), by = "county") %>%
  mutate(cases_weighted = round(safe_div(cases, weght_by_bedcapacity), 0)) %>%
  group_by(county, gender, `Age years categorical`, Year, `M&MCCoD  Reporting Mode`) %>%
  summarise(cases_total = sum(cases, na.rm = TRUE), estimated_cases_total = sum(cases_weighted, na.rm = TRUE), .groups = "drop") %>%
  left_join(population1, by = POP_KEYS)

mtd1b_mh <- data_raw_mh_tracker %>%
  aggregate_cases_mh() %>%
  left_join(weightings %>% dplyr::select(county, `weights by_level_4_6`) %>% filter(!is.na(`weights by_level_4_6`)), by = "county") %>%
  mutate(cases_weighted = round(safe_div(cases, `weights by_level_4_6`), 0)) %>%
  group_by(county, gender, `Age years categorical`, Year, `M&MCCoD  Reporting Mode`) %>%
  summarise(cases_total = sum(cases, na.rm = TRUE), estimated_cases_total = sum(cases_weighted, na.rm = TRUE), .groups = "drop") %>%
  left_join(population1, by = POP_KEYS) %>%
  rename(level4_level6_method = estimated_cases_total)

mtd5_mh <- data_raw_mh_tracker %>%
  aggregate_cases_mh() %>%
  left_join(moh_718_rate, by = c("Year" = "year", "county")) %>%
  mutate(cases_weighted = round(safe_div(cases, rate1 / 100), 0)) %>%
  group_by(county, gender, `Age years categorical`, Year, `M&MCCoD  Reporting Mode`) %>%
  summarise(cases_total = sum(cases, na.rm = TRUE), estimated_cases_total = sum(cases_weighted, na.rm = TRUE), .groups = "drop") %>%
  left_join(population1, by = POP_KEYS) %>%
  rename(MOH_718_reporting_rate = estimated_cases_total)

combined_data_mh <- mtd1_mh %>%
  left_join(mtd2_mh %>% dplyr::select(-cases_total, -pop) %>% rename(mtd2 = estimated_cases_total), by = STRATA_KEYS) %>%
  left_join(mtd3_mh %>% dplyr::select(-cases_total, -pop) %>% rename(mtd3 = estimated_cases_total), by = STRATA_KEYS) %>%
  left_join(mtd1b_mh %>% dplyr::select(-cases_total, -pop), by = STRATA_KEYS) %>%
  left_join(mtd5_mh %>% dplyr::select(-cases_total, -pop), by = STRATA_KEYS)

morbidity_data_mh <- combined_data_mh %>%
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
    .groups = "drop"
  ) %>%
  mutate(
    prev_unadjusted = round(safe_div(cases_unadjusted, population_total) * 1e5, 3),
    prev_method1 = round(safe_div(method1_cases, population_total) * 1e5, 3),
    prev_method2 = round(safe_div(method2_cases, population_total) * 1e5, 3),
    prev_method3 = round(safe_div(method3_cases, population_total) * 1e5, 3),
    prev_method1b = round(safe_div(method1b_cases, population_total) * 1e5, 3),
    prev_method5 = round(safe_div(method5_cases, population_total) * 1e5, 3),
    yld_unadjusted = prev_unadjusted * MH_TRACKER_DW,
    yld_method1 = prev_method1 * MH_TRACKER_DW,
    yld_method2 = prev_method2 * MH_TRACKER_DW,
    yld_method3 = prev_method3 * MH_TRACKER_DW,
    yld_method1b = prev_method1b * MH_TRACKER_DW,
    yld_method5 = prev_method5 * MH_TRACKER_DW
  )

mortality_data_mh <- combined_data_mh %>%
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
  left_join(life_exp, by = c("county", "gender" = "sex", "Age years categorical" = "age_group", "Year" = "year_le")) %>%
  mutate(
    yll_unadjusted = safe_div(deaths_unadjusted, population) * 1e5 * life_expectancy,
    yll_method1 = safe_div(deaths_method1, population) * 1e5 * life_expectancy,
    yll_method2 = safe_div(deaths_method2, population) * 1e5 * life_expectancy,
    yll_method3 = safe_div(deaths_method3, population) * 1e5 * life_expectancy,
    yll_method1b = safe_div(deaths_method1b, population) * 1e5 * life_expectancy,
    yll_method5 = safe_div(deaths_method5, population) * 1e5 * life_expectancy
  ) %>%
  rename(population_total_mort = population)

complete_mh <- morbidity_data_mh %>%
  full_join(mortality_data_mh, by = c("county", "Year", "gender", "Age years categorical")) %>%
  mutate(
    population_total = coalesce(population_total, population_total_mort),
    across(where(is.numeric), ~ replace_na(.x, 0)),
    dalys_unadjusted = yll_unadjusted + yld_unadjusted,
    dalys_method1 = yll_method1 + yld_method1,
    dalys_method2 = yll_method2 + yld_method2,
    dalys_method3 = yll_method3 + yld_method3,
    dalys_method1b = yll_method1b + yld_method1b,
    dalys_method5 = yll_method5 + yld_method5,
    daly_rate_unadjusted = dalys_unadjusted,
    daly_rate_method1 = dalys_method1,
    daly_rate_method2 = dalys_method2,
    daly_rate_method3 = dalys_method3,
    daly_rate_method1b = dalys_method1b,
    daly_rate_method5 = dalys_method5,
    `Intervention No` = INTERVENTION_ID, Condition = "Mental Health Conditions (Tracker)"
  ) %>%
  dplyr::select(-population_total_mort) %>%
  filter(!is.na(county))

mh_pop_cells <- complete_mh %>% distinct(county, Year, gender, `Age years categorical`, population_total)
mh_pop_total <- sum(mh_pop_cells$population_total, na.rm = TRUE)

mh_national_summary <- complete_mh %>%
  filter(!is.na(gender), !is.na(`Age years categorical`)) %>%
  group_by(Year, gender, `Age years categorical`) %>%
  summarise(
    population_total = sum(population_total, na.rm = TRUE),
    cases_unadjusted = sum(cases_unadjusted, na.rm = TRUE),
    deaths_unadjusted = sum(deaths_unadjusted, na.rm = TRUE),
    dalys_unadjusted = round(sum(dalys_unadjusted, na.rm = TRUE), 2),
    .groups = "drop"
  ) %>%
  mutate(`Intervention No` = INTERVENTION_ID, Condition = "Mental Health Conditions (Tracker)")

mh_annual_pop <- mh_pop_cells %>% group_by(Year) %>% summarise(population = sum(population_total, na.rm = TRUE), .groups = "drop")

mh_annual_totals <- complete_mh %>%
  group_by(Year) %>%
  summarise(
    cases_unadjusted = sum(cases_unadjusted, na.rm = TRUE),
    cases_method1 = sum(method1_cases, na.rm = TRUE),
    cases_method2 = sum(method2_cases, na.rm = TRUE),
    cases_method3 = sum(method3_cases, na.rm = TRUE),
    cases_method1b = sum(method1b_cases, na.rm = TRUE),
    cases_method5 = sum(method5_cases, na.rm = TRUE),
    deaths_unadjusted = sum(deaths_unadjusted, na.rm = TRUE),
    dalys_unadjusted = round(sum(dalys_unadjusted, na.rm = TRUE), 2),
    dalys_method1 = round(sum(dalys_method1, na.rm = TRUE), 2),
    dalys_method2 = round(sum(dalys_method2, na.rm = TRUE), 2),
    dalys_method3 = round(sum(dalys_method3, na.rm = TRUE), 2),
    dalys_method1b = round(sum(dalys_method1b, na.rm = TRUE), 2),
    dalys_method5 = round(sum(dalys_method5, na.rm = TRUE), 2),
    .groups = "drop"
  ) %>%
  left_join(mh_annual_pop, by = "Year") %>%
  mutate(
    daly_rate_unadjusted = round(safe_div(dalys_unadjusted, population) * 1e5, 2),
    `Intervention No` = INTERVENTION_ID, Condition = "Mental Health Conditions (Tracker)"
  ) %>%
  dplyr::select(Year, population, everything())

mh_county_summary <- complete_mh %>%
  group_by(county) %>%
  summarise(
    Population = sum(population_total, na.rm = TRUE),
    Cases = sum(cases_unadjusted, na.rm = TRUE),
    Deaths = sum(deaths_unadjusted, na.rm = TRUE),
    DALYs = round(sum(dalys_unadjusted, na.rm = TRUE), 2),
    `DALY Rate` = round(safe_div(sum(dalys_unadjusted, na.rm = TRUE), sum(population_total, na.rm = TRUE)) * 1e5, 2),
    .groups = "drop"
  ) %>%
  arrange(desc(DALYs)) %>%
  mutate(`Intervention No` = INTERVENTION_ID, Condition = "Mental Health Conditions (Tracker)")

mh_summary_by_method <- bind_rows(
  compute_method_summary_full(complete_mh, morbidity_data_mh, mortality_data_mh, "cases_unadjusted", "deaths_unadjusted", "yld_unadjusted", "yll_unadjusted", "dalys_unadjusted", "Unadjusted", mh_pop_total, MH_TRACKER_RR),
  compute_method_summary_full(complete_mh, morbidity_data_mh, mortality_data_mh, "method1_cases", "deaths_method1", "yld_method1", "yll_method1", "dalys_method1", "Method 1 (Facility)", mh_pop_total, MH_TRACKER_RR),
  compute_method_summary_full(complete_mh, morbidity_data_mh, mortality_data_mh, "method2_cases", "deaths_method2", "yld_method2", "yll_method2", "dalys_method2", "Method 2 (Catchment)", mh_pop_total, MH_TRACKER_RR),
  compute_method_summary_full(complete_mh, morbidity_data_mh, mortality_data_mh, "method3_cases", "deaths_method3", "yld_method3", "yll_method3", "dalys_method3", "Method 3 (Bed Capacity)", mh_pop_total, MH_TRACKER_RR),
  compute_method_summary_full(complete_mh, morbidity_data_mh, mortality_data_mh, "method1b_cases", "deaths_method1b", "yld_method1b", "yll_method1b", "dalys_method1b", "Method 1b (Level 4-6)", mh_pop_total, MH_TRACKER_RR),
  compute_method_summary_full(complete_mh, morbidity_data_mh, mortality_data_mh, "method5_cases", "deaths_method5", "yld_method5", "yll_method5", "dalys_method5", "Method 5 (MOH 718)", mh_pop_total, MH_TRACKER_RR)
) %>%
  mutate(`Intervention No` = INTERVENTION_ID, Condition = "Mental Health Conditions (Tracker)") %>%
  dplyr::select(`Intervention No`, Condition, Method, everything())

cat("   Tracker-based Mental Health Conditions - Complete dataset rows:", nrow(complete_mh), "| Population base:", fmt_n(mh_pop_total), "\n")

# -----------------------------------------------------------------------------
# 7. RUN THE PIPELINE FOR EACH GROUP
# -----------------------------------------------------------------------------

results <- map(CONDITION_CONFIG, run_group_burden)

# -----------------------------------------------------------------------------
# 8. COMBINED (INTERVENTION-LEVEL) TABLES ACROSS ALL FOUR GROUPS
# -----------------------------------------------------------------------------

cat("\n", rep("-", 100), "\n", sep = "")
cat("Building combined intervention-level tables across all groups...\n")

combined_complete <- bind_rows(map(results, "complete"))
combined_annual_by_group <- bind_rows(map(results, "annual_totals"))
combined_county <- bind_rows(map(results, "county_summary"))
combined_summary_by_method <- bind_rows(map(results, "summary_by_method"))

combined_pop_cells <- combined_complete %>% distinct(county, Year, population_total)

overall_annual_pop <- combined_pop_cells %>%
  group_by(Year) %>%
  summarise(population = sum(population_total, na.rm = TRUE), .groups = "drop")

# Overall annual totals across ALL four groups combined. Population is
# re-derived from distinct county/year cells across the union of all four
# groups' complete data, to avoid quadruple-counting the general population
# when the same county-year reports more than one group.
overall_annual_totals <- combined_annual_by_group %>%
  group_by(Year) %>%
  summarise(
    cases_unadjusted = sum(cases_unadjusted),
    dalys_unadjusted = round(sum(dalys_unadjusted), 2),
    dalys_method1 = round(sum(dalys_method1), 2),
    dalys_method2 = round(sum(dalys_method2), 2),
    dalys_method3 = round(sum(dalys_method3), 2),
    dalys_method1b = round(sum(dalys_method1b), 2),
    dalys_method5 = round(sum(dalys_method5), 2),
    .groups = "drop"
  ) %>%
  left_join(overall_annual_pop, by = "Year") %>%
  mutate(
    daly_rate_unadjusted = round(safe_div(dalys_unadjusted, population) * 1e5, 2),
    `Intervention No` = INTERVENTION_ID,
    Group = "All Groups Combined"
  ) %>%
  dplyr::select(Year, population, everything())

overall_county_summary <- combined_complete %>%
  group_by(county) %>%
  summarise(
    Population = sum(population_total, na.rm = TRUE),
    Visits = sum(cases_unadjusted, na.rm = TRUE),
    DALYs = round(sum(dalys_unadjusted, na.rm = TRUE), 2),
    .groups = "drop"
  ) %>%
  arrange(desc(Visits)) %>%
  mutate(
    `DALY Rate` = round(safe_div(DALYs, Population) * 1e5, 2),
    `Intervention No` = INTERVENTION_ID,
    Group = "All Groups Combined"
  )

overall_pop_total <- sum(combined_pop_cells$population_total, na.rm = TRUE)
overall_dw <- mean(map_dbl(CONDITION_CONFIG, "dw"))  # blended DW across groups (see Metadata)

overall_summary_by_method <- bind_rows(
  compute_method_summary_util(combined_complete, "cases_unadjusted", overall_dw, "Unadjusted", overall_pop_total),
  compute_method_summary_util(combined_complete, "cases_method1", overall_dw, "Method 1 (Facility, county-blended proxy)", overall_pop_total),
  compute_method_summary_util(combined_complete, "cases_method2", overall_dw, "Method 2 (Catchment, county-blended proxy)", overall_pop_total),
  compute_method_summary_util(combined_complete, "cases_method3", overall_dw, "Method 3 (Bed Capacity)", overall_pop_total),
  compute_method_summary_util(combined_complete, "cases_method1b", overall_dw, "Method 1b (Level 4-6)", overall_pop_total),
  compute_method_summary_util(combined_complete, "cases_method5", overall_dw, "Method 5 (MOH 718)", overall_pop_total)
) %>%
  mutate(`Intervention No` = INTERVENTION_ID, Group = "All Groups Combined") %>%
  dplyr::select(`Intervention No`, Group, Method, everything())

# Group-level DALY share (which visit type drives most of the intervention burden)
# NOTE: Share_Pct must be computed via a separate `Grand_Total` column first
# (not safe_div(x, sum(x)) inline) - dplyr's mutate() correctly recycles a
# scalar sum() into a same-length column, but wrapping that scalar sum() in
# safe_div()'s ifelse() collapses the result to length 1 (ifelse()'s output
# length follows its `test` arg, not its `yes`/`no` args), which then silently
# recycles the FIRST row's ratio across every row - a subtle bug found and
# fixed elsewhere in this project (see INTERV-HIV-PRG-2026-04-0006's
# cd4_stage_summary fix).
group_daly_share <- combined_annual_by_group %>%
  group_by(Group) %>%
  summarise(Total_DALYs_Unadjusted = round(sum(dalys_unadjusted), 2), .groups = "drop") %>%
  mutate(
    Grand_Total = sum(Total_DALYs_Unadjusted),
    Share_Pct = round(Total_DALYs_Unadjusted / Grand_Total * 100, 1),
    `Intervention No` = INTERVENTION_ID
  ) %>%
  dplyr::select(-Grand_Total) %>%
  arrange(desc(Total_DALYs_Unadjusted))

# Group-level visit share (utilization distribution - the "distribution across
# the four groups" this script was built to answer)
group_visit_share <- combined_annual_by_group %>%
  group_by(Group) %>%
  summarise(Total_Visits = sum(cases_unadjusted), .groups = "drop") %>%
  mutate(
    Grand_Total = sum(Total_Visits),
    Share_Pct = round(Total_Visits / Grand_Total * 100, 1),
    `Intervention No` = INTERVENTION_ID
  ) %>%
  dplyr::select(-Grand_Total) %>%
  arrange(desc(Total_Visits))

# ---- Distribution_Summary: both data lenses side by side ------------------------
# KHIS aggregate (mental_health_outpatients.xls) gives visit-TYPE-level case
# counts for the four groups; the tracker (dfs_df, ICD-11 6A-6E) gives a
# single diagnosis-based reference total for "Mental Health Conditions"
# overall - the two are NOT the same quantity (service visits vs. diagnosed
# condition events) and are shown side by side, not summed together.
distribution_summary <- bind_rows(
  group_visit_share %>%
    transmute(Source = "KHIS Aggregate (visit type)", Group = Group,
              Cases = Total_Visits, Share_Pct = Share_Pct),
  tibble(
    Source = "Tracker (ICD-11 6A-6E)",
    Group = "Mental Health Conditions (all, undifferentiated by visit type)",
    Cases = sum(mh_annual_totals$cases_unadjusted),
    Share_Pct = NA_real_
  )
) %>%
  mutate(`Intervention No` = INTERVENTION_ID)

cat("\n[Distribution Summary] KHIS aggregate (by visit type) vs. tracker (by ICD-11 condition):\n")
print(distribution_summary)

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

# ---- 9.1 Per-group tabs --------------------------------------------------------
for (cond_key in names(CONDITION_CONFIG)) {
  cond <- CONDITION_CONFIG[[cond_key]]
  res  <- results[[cond_key]]
  sp   <- cond$sheet

  write_sheet(wb, paste0(sp, "_Complete"), res$complete)
  write_sheet(wb, paste0(sp, "_Annual"), res$annual_totals)
  write_sheet(wb, paste0(sp, "_County"), res$county_summary)
  write_sheet(wb, paste0(sp, "_Summary_Method"), res$summary_by_method)
}

# ---- 9.2 Combined (intervention-level) tabs --------------------------------------
write_sheet(wb, "Combined_Complete", combined_complete)
write_sheet(wb, "Combined_Annual_ByGroup", combined_annual_by_group)
write_sheet(wb, "Combined_Annual_Total", overall_annual_totals)
write_sheet(wb, "Combined_County", combined_county)
write_sheet(wb, "Combined_County_Overall", overall_county_summary)
write_sheet(wb, "Combined_Summary_Method", combined_summary_by_method)
write_sheet(wb, "Combined_Summary_Overall", overall_summary_by_method)
write_sheet(wb, "Group_DALY_Share", group_daly_share)
write_sheet(wb, "Group_Visit_Share", group_visit_share)
write_sheet(wb, "FirstVisit_KHIS_Prev_Check", first_visit_khis_check)
write_sheet(wb, "Distribution_Summary", distribution_summary)

# ---- 9.2b Tracker-based "Mental Health Conditions" tabs (Section 6b) -------------
write_sheet(wb, "MHTracker_Complete", complete_mh)
write_sheet(wb, "MHTracker_National", mh_national_summary)
write_sheet(wb, "MHTracker_Annual", mh_annual_totals)
write_sheet(wb, "MHTracker_County", mh_county_summary)
write_sheet(wb, "MHTracker_Summary_Method", mh_summary_by_method)
write_sheet(wb, "MHTracker_ICD_Category", mh_icd_category_summary)

# ---- 9.3 Metadata -----------------------------------------------------------------
condition_meta_rows <- map_dfr(CONDITION_CONFIG, function(cond) {
  tibble(
    Group = cond$label,
    `KHIS Source Column` = cond$khis_col,
    `Disability Weight` = cond$dw,
    `DW Source` = cond$dw_source,
    `Relative Risk (RR)` = ifelse(is.na(cond$rr), "N/A", as.character(cond$rr)),
    `RR Source` = cond$rr_source
  )
})

metadata <- tibble(
  Parameter = c(
    "Intervention No",
    "Intervention Label",
    "Rationale",
    "Target Population",
    "Groups Covered",
    "Time Period",
    "Data Source",
    "Methods Applied",
    "YLD Formula",
    "DALYs Formula",
    "CI Method",
    "Note on Methods 1/2",
    "Note on Mortality/YLL/CFR/PAF/ASR",
    "Note on Disability Weights",
    "First Visit KHIS Prevalence Cross-Check",
    "Tracker-Based Mental Health Conditions (Section 6b)",
    "Psychotherapy Follow-Up Method 0 (KHIS Aggregate) Source",
    "Date Generated",
    "R Version",
    "Platform"
  ),
  Value = c(
    INTERVENTION_ID,
    INTERVENTION_LABEL,
    INTERVENTION_RATIONALE,
    TARGET_POPULATION,
    paste(map_chr(CONDITION_CONFIG, "label"), collapse = "; "),
    paste(YEAR_START, "-", YEAR_END),
    "mental_health_outpatients.xls (KHIS aggregate, county x year granularity) - see 'KHIS Source Column' in Condition_Config for the confirmed column-to-group mapping",
    paste(METHODS_LABEL, collapse = ", "),
    "Visits x Disability Weight (group-specific)",
    "= YLD (no YLL component - see 'Note on Mortality' row)",
    "Exact Mid-P Poisson (95% CI)",
    "weights_by_facility/weight_by_catchment_pop are genuinely KEPH-level-specific in the source `weightings` table, but mental_health_outpatients.xls has no facility/KEPH-level breakdown to apply them correctly. A county-level blended weight (facility_reported-weighted mean across KEPH levels 2-6) is used as a documented proxy for Methods 1 and 2 only - Methods 3, 1b, and 5 use their standard county(-year)-level weights directly, unaffected.",
    "This source has no death/mortality counts for any of the four visit-type groups (pure outpatient visit counts), so no YLL, mortality rate, or CFR is computed - DALYs = YLD only. PAF and ASR are also omitted: Levin's PAF formula is defined in terms of attributable mortality risk (no meaning without death data), and age-standardisation requires an age breakdown this county-year aggregate does not have.",
    "No GBD sequela corresponds to 'outpatient visit type' - these are service-utilization categories spanning a range of mental/behavioural conditions, not a single diagnosis. Each group's DW is a documented severity-tier proxy reflecting the typical clinical severity/functional impairment implied by that visit type. NOT clinically adjudicated - confirm against programme scope before costing use.",
    "mental_health_outpatients.xls separately reports 'new outpatients with mental health conditions as percentage of the total population (%)' per county-year - an independent, already-computed First Visit prevalence estimate. This is a PERCENTAGE (0-1.06 observed range), so it is divided by 100 to get the true decimal proportion before being multiplied by population to derive KHIS_Implied_Cases. See FirstVisit_KHIS_Prev_Check sheet for the county-year comparison against the raw tracker-reported First Visit count.",
    paste0("The KHIS aggregate (mental_health_outpatients.xls) gives visit-TYPE-level case counts for the four groups above, but the DHIS2 M&M tracker has no visit-type dimension at all - only ICD-11-coded diagnosis events - so it cannot be split into 'first visit vs follow-up' the way the KHIS aggregate can. Section 6b instead runs the SAME standard Unadjusted+M1-M5 tracker pipeline used throughout this project (full age/gender/mortality/YLL/ASR, DW=", MH_TRACKER_DW, ", RR=", MH_TRACKER_RR, ") for ICD-11 codes 6A-6E ('Mental, behavioural or neurodevelopmental disorders') as ONE combined 'Mental Health Conditions' reference total - shown alongside, not blended into, the four KHIS-aggregate groups (see Distribution_Summary and MHTracker_* sheets)."),
    "Reporting rates 711,Mental health and MOH 750.csv's 'Mental Health Reporting Summary Version 2023 - Reporting rate' row is the tool-specific completeness rate for MOH 744 (Individual + Group Psychotherapy), i.e. this script's Psychotherapy Follow-Up group. Its 2023 column is 0% for every county, so the PER-COUNTY MEAN across all available years (2017-2026) is used instead - national mean ~0.70%, median ~0.13%, 3 counties (Laikipia, Mandera, Narok) at exactly 0%. This is genuinely low uptake of a newly-introduced reporting tool, not a data error. Following this project's established convention, this is reported as 'Method 0 (KHIS Aggregate)' - an ADDITIONAL, group-specific triangulation column present only for Psychotherapy Follow-Up - rather than folded into Method 5, which stays the generic MOH 718 rate for all four groups. Because the MOH 744 reporting rate is so low, Method 0's implied case count for this group is extremely large (see FirstVisit/PsychotherapyFU_Summary_Method sheets) - shown transparently, not capped, since it is a direct and correctly-computed consequence of the source reporting rate, even though it is not plausible as a literal visit count.",
    format(Sys.Date(), "%d %B %Y"),
    as.character(getRversion()),
    ifelse(.Platform$OS.type == "windows", "Windows", "Unix/Linux")
  )
)

write_sheet(wb, "Metadata", metadata)
write_sheet(wb, "Condition_Config", condition_meta_rows)

# ---- 9.4 Save workbook --------------------------------------------------------------
saveWorkbook(wb, file = OUTPUT_FILE, overwrite = TRUE)
cat("\nExcel file saved:\n  ", normalizePath(OUTPUT_FILE), "\n")

# -----------------------------------------------------------------------------
# 10. CONSOLE OUTPUT SUMMARY
# -----------------------------------------------------------------------------

cat("\n", rep("=", 100), "\n", sep = "")
cat(INTERVENTION_ID, " - ", INTERVENTION_LABEL, " - FINAL SUMMARY\n", sep = "")
cat(rep("=", 100), "\n\n", sep = "")

cat("KEY FINDINGS BY GROUP:\n")
for (cond_key in names(CONDITION_CONFIG)) {
  cond <- CONDITION_CONFIG[[cond_key]]
  res  <- results[[cond_key]]
  cat("  -", cond$label, "\n")
  cat("      County-year records:", nrow(res$data_raw), " | Population base:", fmt_n(res$pop_total), "\n")
}

cat("\nVISIT DISTRIBUTION ACROSS THE FOUR GROUPS (Unadjusted, ", YEAR_START, "-", YEAR_END, "):\n", sep = "")
print(group_visit_share)

cat("\nGROUP DALY SHARE (Unadjusted):\n")
print(group_daly_share)

cat("\nOVERALL ANNUAL TOTALS (All Groups Combined):\n")
print(overall_annual_totals %>% dplyr::select(Year, population, cases_unadjusted,
                                               dalys_unadjusted, daly_rate_unadjusted))

cat("\nOUTPUT FILE:\n  ", normalizePath(OUTPUT_FILE), "\n\n")
cat("  Excel Sheets:\n")
for (cond_key in names(CONDITION_CONFIG)) {
  sp <- CONDITION_CONFIG[[cond_key]]$sheet
  cat("    -", sp, "_Complete / _Annual / _County / _Summary_Method\n")
}
cat("    - Combined_Complete / _Annual_ByGroup / _Annual_Total\n")
cat("    - Combined_County / _County_Overall / _Summary_Method / _Summary_Overall\n")
cat("    - Group_DALY_Share / Group_Visit_Share\n")
cat("    - Metadata / Condition_Config\n")

cat("\n", rep("=", 100), "\n", sep = "")
cat("ANALYSIS COMPLETE - ", format(Sys.time(), "%Y-%m-%d %H:%M:%S"), "\n")
cat(rep("=", 100), "\n", sep = "")

# =============================================================================
# END OF ANALYSIS - INTERV-SHA-2026-04-0011 Outpatient Mental Health Benefit
# =============================================================================
