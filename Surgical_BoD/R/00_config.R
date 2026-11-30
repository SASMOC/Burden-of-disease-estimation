# =============================================================================
# 00_config.R - settings, packages, small helpers
# =============================================================================

suppressMessages({
  library(tidyverse); library(readxl); library(data.table); library(openxlsx)
  library(scales); library(sf); library(spdep)
})
options(scipen = 999, dplyr.summarise.inform = FALSE, warn = 1)

# Profile: "main" = the 534 interventions in unique_interventions (pipeline mapping);
#          "package" (--package) = the selected surgical package in the Google Sheet,
#          tabs "Specialized Surgeries" and "Major Surgeries", with human-entered
#          conditions and ICD-11 codes.
PROFILE <- if ("--package" %in% commandArgs(trailingOnly = TRUE)) "package" else
  if ("--conditions" %in% commandArgs(trailingOnly = TRUE)) "conditions" else "main"

CFG <- list(
  years          = 2022:2025,
  workbook       = "exploded_surgeries_per_patient.xlsx",
  sheet          = "unique_interventions",
  ranked_sheet   = "All Surgeries Ranked",
  shapefile      = "kenya_shape_files/gadm41_KEN_1.shp",
  sha3           = "SHA3.parquet",
  sha_surgical   = "Surgical_BoD/inputs/sha19_surgical_claims.csv",   # optional SHA-19 claims extract
  weights_csv    = "Data for analysis HBTAP/Burden of Disease Analysis - facilityweights.csv",
  dw_url         = "http://warehouse.cema.africa/api/v2/dataset/gbd-disability-weights/CKmbjJIQYe0?fmt=csv",
  dw_rounds      = c(2023, 2021, 2019),     # latest round with the health state is used
  sha_months     = 22,                      # SHA surgical claims window Oct 2024 - Jul 2026
  sha3_months    = 9,                       # SHA3.parquet window 29 Mar - 28 Dec 2025
  run_bayes      = TRUE,
  bayes_min      = 20,                      # min tracker cases for the INLA model (else Poisson-Gamma)
  bayes_min_deaths = 5,                     # min tracker deaths for the INLA model (else Poisson-Gamma)
  bayes_samples  = 1000,
  bayes_fixed_prec = 0.01,                  # fixed-effect prior N(0, 10^2) (weakly informative)
  bayes_max_ratio  = 2,                     # plausibility guard: posterior total vs 2 x (observed adjusted count + 10); failed fits are retried 3 times
  paf_rr_default = 2.0,                     # relative risk used in Levin's PAF unless set per condition
  # triangulation: take the source with the most cases among these (KHIS aggregate used when supplied);
  # claims are shown beside every method for comparison but are not triangulation candidates
  tri_sources    = c("M1b_Level4_6", "Bayesian", "KHIS_aggregate"),
  bayes_threads  = Sys.getenv("BAYES_THREADS", "4:1"),
  update_workbook = TRUE,
  input_dir      = "Surgical_BoD/inputs",
  cache_dir      = "Surgical_BoD/cache",
  out_dir        = file.path("Outputs", paste0("Surgical_BoD_", format(Sys.Date(), "%Y%m%d"))),
  tag            = "",
  icd_list       = "icd11_cleaned_fixed_codes.xlsx",
  gsheet_id      = "1EmgLfYlBImLqNlokllVF0K5PekiGWWdQ",
  gsheet_tabs    = c("Specialized Surgeries", "Major Surgeries"),
  pkg_fallback   = TRUE,   # rows without human codes use the pipeline mapping, flagged
  condition_level = FALSE  # one group per (intervention, ICD-11 code); TRUE in --package
)
if (PROFILE == "conditions") {   # main mapping, one result per condition (ICD-11 code) too
  CFG$condition_level <- TRUE
  CFG$update_workbook <- FALSE
  CFG$out_dir <- file.path("Outputs", paste0("Surgical_BoD_Conditions_", format(Sys.Date(), "%Y%m%d")))
}
if (PROFILE == "package") {
  CFG$tag <- "_package"
  CFG$update_workbook <- FALSE
  CFG$condition_level <- TRUE
  CFG$out_dir <- file.path("Outputs", paste0("Surgical_Package_BoD_", format(Sys.Date(), "%Y%m%d")))
}
for (d in c(CFG$input_dir, CFG$cache_dir, file.path(CFG$cache_dir, "bayes"), CFG$out_dir))
  dir.create(d, showWarnings = FALSE, recursive = TRUE)

# Seven methods: the six tracker-weighting methods + the Bayesian hierarchical model
METHODS     <- c("Unadjusted", "M1_Facility", "M2_Catchment", "M3_BedCapacity", "M1b_Level4_6", "M5_MOH718")
ADJ_METHODS <- METHODS[-1]
N_YEARS     <- length(CFG$years)

log_step <- function(...) cat(sprintf("\n[%s] %s\n", format(Sys.time(), "%H:%M:%S"), paste0(...)))
sdiv <- function(n, d) ifelse(is.na(d) | d == 0, 0, n / d)          # same as safe_div
ckey <- function(x) str_to_lower(str_replace_all(x, "[^A-Za-z]", ""))  # county join key

# Population table labels were mangled by Excel (e.g. "4-Jan" = 1-4)
fix_pop_age <- function(a) case_when(
  a == "<1" ~ "0 - 1", a == "4-Jan" ~ "1-4", a == "9-May" ~ "5-9", a == "14-Oct" ~ "10-14", TRUE ~ a)
# Tracker age groups (same as fix_age_groups in R/01_helpers.R)
fix_trk_age <- function(x) case_when(
  x %in% c("1-2", "3-4") ~ "1-4", x == "<1" ~ "0 - 1",
  x %in% c("80-84", "85-89", "90-94", "95+") ~ "80+", TRUE ~ x)
age_band <- function(a) case_when(
  a %in% c("0 - 1", "1-4") ~ "00-04", a %in% c("5-9", "10-14") ~ "05-14",
  a %in% c("15-19", "20-24", "25-29") ~ "15-29", a %in% c("30-34", "35-39", "40-44") ~ "30-44",
  a %in% c("45-49", "50-54", "55-59") ~ "45-59", !is.na(a) ~ "60+")
