# =============================================================================
# Mental Health / NDD Target Population - Consolidated Triangulation
# =============================================================================
# For the 9 services requested (NDD x5 shared services, LAI 1st/2nd Gen
# Antipsychotic, Naltrexone Implants, DSA Rehabilitation, Outpatient MH x4),
# pulls the already-computed, most-recent TARGET POPULATION (2025) from each
# service's own authoritative workbook - using the SAME methodology already
# established in this project (Method 0 = KHIS Aggregate triangulation, where
# it exists and is plausible; Unadjusted/raw KHIS-aggregate count otherwise,
# per Outputs/Mental_Health_Interventions_by_Service_20260828.xlsx's own
# documented basis) - then adds an independent SHA CLAIMS cross-check
# (distinct patients, Mar 2025-Jan 2026, ~10 months, annualised x1.2), the
# same "Method 6" cross-check used in Target_Population_Benchmark.R for
# HIV/TB.
#
# FIX APPLIED: INTERV-2026-03-25-0012 (LAI 1st Generation Antipsychotic) had
# NO usable output (empty workbook, flagged in the 28 Aug consolidated sheet)
# - its script was re-run today (2026-09-02) and now has a real KHIS
# Aggregate figure (see Outputs/Schizophrenia_20260902.xlsx).
#
# FIX APPLIED: the 28 Aug sheet's ICD-11 codes for the 5 NDD services were a
# copy-paste of the Schizophrenia/psychotic-disorder range (6A20-6A25) -
# corrected here to the actual NDD chapter (6A00-6A0Z), matching the
# Level4 categories in the NDD workbook itself (Autism spectrum disorder,
# Disorders of intellectual development, Developmental speech/language
# disorders, Developmental learning disorder, Developmental motor
# coordination disorder).
# =============================================================================

suppressMessages({
  library(dplyr); library(tidyr); library(openxlsx); library(arrow); library(stringr)
})

setwd(".")

# -----------------------------------------------------------------------------
# 1. AUTHORITATIVE TARGET POPULATION (2025) PER SERVICE - READ FROM SOURCE
# -----------------------------------------------------------------------------

cat("[1] Reading authoritative 2025 target populations from source workbooks...\n")

# 1a. NDD - combined total (no per-service split exists in tracker data - all
#     5 NDD services below share this same population-in-need base)
ndd_annual <- read.xlsx("Outputs/Neurodevelopmental_20260818.xlsx", sheet = "Annual_Totals")
names(ndd_annual) <- make.names(names(ndd_annual))
ndd_2025 <- ndd_annual %>% filter(Year == 2025)
NDD_TARGET_2025 <- sum(ndd_2025$cases_KHIS_aggregate, na.rm = TRUE)
cat("   NDD (KHIS Aggregate, 2025):", NDD_TARGET_2025, "\n")

# 1b. LAI 1st Generation Antipsychotic - FIXED TODAY (script re-run; the
#     28-Aug consolidated sheet had this flagged as data-unavailable)
lai1_annual <- read.xlsx("Outputs/Schizophrenia_20260902.xlsx", sheet = "Annual_Totals")
names(lai1_annual) <- make.names(names(lai1_annual))
lai1_2025 <- lai1_annual %>% filter(Year == 2025)
LAI1_TARGET_2025 <- sum(lai1_2025$cases_KHIS_aggregate, na.rm = TRUE)
cat("   LAI 1st Gen Antipsychotic (KHIS Aggregate, 2025, freshly re-run):", LAI1_TARGET_2025, "\n")

# 1c. LAI 2nd Generation Antipsychotic - from the 28-Aug consolidated sheet
#     (Method 0 KHIS Aggregate, 2025 total = 35,674; client-supplied
#     32.72% new / 67.28% follow-up split)
LAI2_TOTAL_2025 <- 35674
LAI2_NEW_2025 <- 11673
LAI2_FOLLOWUP_2025 <- 24001

# 1d. Naltrexone Implants / 1e. DSA Rehabilitation - from the 28-Aug sheet
NALTREXONE_TARGET_2025 <- 2956
DSA_TARGET_2025 <- 75048

# 1f-i. Outpatient MH x4 - from the 28-Aug sheet (source IS the KHIS
#      aggregate mental_health_outpatients.xls directly - Unadjusted figure
#      here already equals the raw KHIS-aggregate-reported count)
MH_FIRST_VISIT_2025 <- 194405
MH_PSYCH_FOLLOWUP_2025 <- 33133
MH_PSYCHOTHERAPY_FOLLOWUP_2025 <- 6111   # Method 0 KHIS Agg (5,018,748) is a known artifact - excluded
MH_OT_FOLLOWUP_2025 <- 437743            # Non-stationary series (reporting rollout) - see caveat

# -----------------------------------------------------------------------------
# 2. SHA CLAIMS CROSS-CHECK (Method 6 style, same as Target_Population_
#    Benchmark.R) - distinct patients by ICD-11 code, Mar 2025-Jan 2026
# -----------------------------------------------------------------------------

cat("\n[2] Querying SHA3.parquet for distinct-patient claims cross-check...\n")

claims_dir <- list.files(".", pattern = "^claims data", full.names = TRUE, include.dirs = TRUE)
claims_dir <- claims_dir[dir.exists(claims_dir)]
sha_path <- file.path(claims_dir, "SHA3.parquet")
ds <- open_dataset(sha_path)

date_range <- ds %>% summarise(min_d = min(created_date, na.rm = TRUE),
                                max_d = max(created_date, na.rm = TRUE)) %>% collect()
MONTHS_COVERED <- 10   # 2025-03-29 to 2026-01-26, verified above
ANNUALISATION_FACTOR <- 12 / MONTHS_COVERED

sha_patterns <- tribble(
  ~service_group, ~pattern,
  "NDD (all 5 services)",                          "(?i)6a0",
  "LAI 1st Generation Antipsychotic",              "(?i)6a2",
  "LAI 2nd Generation Antipsychotic",               "(?i)6a20",
  "Naltrexone Implants",                            "(?i)6c40\\.2",
  "Rehabilitation package for drug and substance",  "(?i)6c4[0-9a-f]",
  "Outpatient MH (all mental/behavioural, chapter 06 ceiling)", "(?i)(^|,)\\s*6[a-e0-9]"
)

sha_results <- sha_patterns %>%
  rowwise() %>%
  mutate(
    distinct_patients_10mo = { p <- pattern
      ds %>% filter(str_detect(icd_codes, p)) %>%
        summarise(n = n_distinct(national_id)) %>% collect() %>% pull(n) },
    claim_lines_10mo = { p <- pattern
      ds %>% filter(str_detect(icd_codes, p)) %>% summarise(n = n()) %>% collect() %>% pull(n) }
  ) %>%
  ungroup() %>%
  mutate(annualised_patients = round(distinct_patients_10mo * ANNUALISATION_FACTOR))

cat("   SHA claims window:", as.character(date_range$min_d), "to", as.character(date_range$max_d),
    "(", MONTHS_COVERED, "months, annualisation x", round(ANNUALISATION_FACTOR, 2), ")\n")
print(as.data.frame(sha_results %>% dplyr::select(-pattern)))

# -----------------------------------------------------------------------------
# 3. CONSOLIDATED DELIVERABLE - EXACTLY THE 9 REQUESTED SERVICES
# -----------------------------------------------------------------------------

cat("\n[3] Building consolidated deliverable table...\n")

sha_lookup <- setNames(sha_results$annualised_patients, sha_results$service_group)
sha_raw_lookup <- setNames(sha_results$distinct_patients_10mo, sha_results$service_group)

deliverable <- tribble(
  ~`#`, ~`Service`, ~`Ref No`, ~`ICD-11 Codes`, ~`Target Population (2025)`, ~`Method Used`,
  ~`SHA Claims - Distinct Patients (10mo, Mar 2025-Jan 2026)`, ~`SHA Claims - Annualised`,
  ~`Ratio (SHA / Target Pop.)`, ~`KHIS Aggregate Triangulation`, ~`Notes`,

  1, "Training children with neurodevelopmental disorders to achieve functional abilities",
  "INTERV-2025-12-11-0015", "6A00-6A0Z (Neurodevelopmental disorders)", NDD_TARGET_2025,
  "Method 0 (KHIS Aggregate), 2025",
  sha_raw_lookup["NDD (all 5 services)"], sha_lookup["NDD (all 5 services)"],
  round(sha_lookup["NDD (all 5 services)"] / NDD_TARGET_2025, 4),
  "KHIS Aggregate IS the Method 0 basis (own triangulation vs Unadjusted tracker built into the NDD workbook's KHIS_Triang sheet)",
  "Shares the combined NDD population-in-need total - no visit-type (training/review/therapy/OT) split exists in tracker data; only a diagnosis-subtype split does (autism, intellectual development disorders, speech/language, learning, motor coordination). ICD codes corrected from a copy-paste error (was mislabelled 6A20-6A25 in the 28-Aug sheet).",

  2, "Children with NDD Functional Abilities Psychiatric Review",
  "INTERV-2025-12-11-0015", "6A00-6A0Z (Neurodevelopmental disorders)", NDD_TARGET_2025,
  "Method 0 (KHIS Aggregate), 2025",
  sha_raw_lookup["NDD (all 5 services)"], sha_lookup["NDD (all 5 services)"],
  round(sha_lookup["NDD (all 5 services)"] / NDD_TARGET_2025, 4),
  "Same NDD KHIS Aggregate base as row 1",
  "Same population-in-need base as row 1 - see Note there.",

  3, "Children with NDD for psychotherapy follow-up",
  "INTERV-2025-12-11-0015", "6A00-6A0Z (Neurodevelopmental disorders)", NDD_TARGET_2025,
  "Method 0 (KHIS Aggregate), 2025",
  sha_raw_lookup["NDD (all 5 services)"], sha_lookup["NDD (all 5 services)"],
  round(sha_lookup["NDD (all 5 services)"] / NDD_TARGET_2025, 4),
  "Same NDD KHIS Aggregate base as row 1",
  "Same population-in-need base as row 1 - see Note there.",

  4, "Children with NDD for OT follow-up costing",
  "INTERV-2025-12-11-0015", "6A00-6A0Z (Neurodevelopmental disorders)", NDD_TARGET_2025,
  "Method 0 (KHIS Aggregate), 2025",
  sha_raw_lookup["NDD (all 5 services)"], sha_lookup["NDD (all 5 services)"],
  round(sha_lookup["NDD (all 5 services)"] / NDD_TARGET_2025, 4),
  "Same NDD KHIS Aggregate base as row 1",
  "Same population-in-need base as row 1 - see Note there.",

  5, "Neurodevelopmental disorders first time",
  "INTERV-2025-12-11-0015", "6A00-6A0Z (Neurodevelopmental disorders)", NDD_TARGET_2025,
  "Method 0 (KHIS Aggregate), 2025",
  sha_raw_lookup["NDD (all 5 services)"], sha_lookup["NDD (all 5 services)"],
  round(sha_lookup["NDD (all 5 services)"] / NDD_TARGET_2025, 4),
  "Same NDD KHIS Aggregate base as row 1",
  "This is the underlying diagnosis population reported directly (first-contact NDD diagnosis) - same figure as rows 1-4 since no visit-type split exists.",

  6, "Outpatient Long-Acting Injectable (LAI) - 1st Generation Monthly Antipsychotic",
  "INTERV-2026-03-25-0012", "6A20-6A2Z (Schizophrenia and other primary psychotic disorders)",
  LAI1_TARGET_2025, "Method 0 (KHIS Aggregate), 2025 - FIXED 2026-09-02 (script previously produced an empty output; re-run today)",
  sha_raw_lookup["LAI 1st Generation Antipsychotic"], sha_lookup["LAI 1st Generation Antipsychotic"],
  round(sha_lookup["LAI 1st Generation Antipsychotic"] / LAI1_TARGET_2025, 4),
  "KHIS Aggregate (schizophrenia_data.csv) vs Unadjusted tracker: 2025 ratio 11.6x (KHIS >> tracker) - see KHIS_Triangulation sheet in Outputs/Schizophrenia_20260902.xlsx",
  "1st vs 2nd generation LAI is a drug-formulary distinction, not a separate ICD-11 diagnosis - both draw on the same schizophrenia/psychotic-disorder population. No client-supplied new/follow-up split exists yet for 1st Gen (unlike 2nd Gen's 32.72%/67.28%).",

  7, "Outpatient Long-Acting Injectable (LAI) - 2nd Generation Monthly Antipsychotic",
  "INTERV-2026-03-25-0013", "6A20 (Schizophrenia)", LAI2_TOTAL_2025,
  "Method 0 (KHIS Aggregate), 2025 total, split 32.72% new / 67.28% follow-up (client-supplied)",
  sha_raw_lookup["LAI 2nd Generation Antipsychotic"], sha_lookup["LAI 2nd Generation Antipsychotic"],
  round(sha_lookup["LAI 2nd Generation Antipsychotic"] / LAI2_TOTAL_2025, 4),
  "Method 0 (KHIS Aggregate) is the primary basis - see Outputs for INTERV-2026-03-25-0013",
  paste0("New visits: ", LAI2_NEW_2025, "; Follow-up visits: ", LAI2_FOLLOWUP_2025, " (32.72%/67.28% of the ", LAI2_TOTAL_2025, " total)."),

  8, "Naltrexone Implants",
  "INTERV-2026-03-25-0014 / INTERV-SHA-2026-08-0010", "6C40.2 (Alcohol dependence)",
  NALTREXONE_TARGET_2025, "Method 0 (KHIS Aggregate), 2025",
  sha_raw_lookup["Naltrexone Implants"], sha_lookup["Naltrexone Implants"],
  round(sha_lookup["Naltrexone Implants"] / NALTREXONE_TARGET_2025, 4),
  "Method 0 (KHIS Aggregate) is the primary basis",
  "SHA claims volume is minimal (14 patients/10mo) - naltrexone implants remain a low-volume, largely non-SHA-billed intervention nationally, consistent with the small KHIS-aggregate target itself.",

  9, "Rehabilitation package for drug and substance",
  "INTERV-2026-03-25-0015", "6C40-6C4F (Disorders due to substance use)", DSA_TARGET_2025,
  "Method 0 (KHIS Aggregate), 2025",
  sha_raw_lookup["Rehabilitation package for drug and substance"], sha_lookup["Rehabilitation package for drug and substance"],
  round(sha_lookup["Rehabilitation package for drug and substance"] / DSA_TARGET_2025, 4),
  "Method 0 (KHIS Aggregate) is the primary basis",
  "SHA claims (642 patients/10mo, ~770/yr) capture roughly 1% of the KHIS-aggregate-derived population in need - substance-use rehabilitation remains predominantly outside SHA billing.",

  10, "Outpatient MH First Visit",
  "INTERV-SHA-2026-04-0011", "Not ICD-coded - KHIS aggregate visit-type data (MOH 744)",
  MH_FIRST_VISIT_2025, "Unadjusted tracker basis, 2025 (source IS the KHIS aggregate mental_health_outpatients.xls directly - no separate Method 0 layer)",
  sha_raw_lookup["Outpatient MH (all mental/behavioural, chapter 06 ceiling)"],
  sha_lookup["Outpatient MH (all mental/behavioural, chapter 06 ceiling)"],
  round(sha_lookup["Outpatient MH (all mental/behavioural, chapter 06 ceiling)"] / MH_FIRST_VISIT_2025, 4),
  "This service's KHIS-reported First-Visit prevalence (%) was independently cross-checked against the raw tracker count in the source script's FirstVisit_KHIS_Prev_Check sheet",
  "SHA claims figure here is a broad ceiling (ALL mental/behavioural-coded claims, chapter 6), not First-Visit-specific - SHA has no visit-type distinction (First Visit vs Follow-up), only diagnosis codes.",

  11, "Outpatient MH Occupational Therapy Follow Up",
  "INTERV-SHA-2026-04-0011", "Not ICD-coded - KHIS aggregate visit-type data (MOH 750)",
  MH_OT_FOLLOWUP_2025, "Unadjusted tracker basis, 2025 (no Method 0 exists for this group)",
  sha_raw_lookup["Outpatient MH (all mental/behavioural, chapter 06 ceiling)"],
  sha_lookup["Outpatient MH (all mental/behavioural, chapter 06 ceiling)"],
  round(sha_lookup["Outpatient MH (all mental/behavioural, chapter 06 ceiling)"] / MH_OT_FOLLOWUP_2025, 4),
  "Same broad chapter-6 SHA ceiling as row 10 (no OT-specific claims category exists)",
  "CAUTION: this series grew >500x from 2022 (842) to 2025 (437,743) - very likely a KHIS reporting-system rollout artifact, not true incidence growth. Treat the 2025 figure as provisional pending confirmation.",

  12, "Outpatient MH Psychiatric Follow Up",
  "INTERV-SHA-2026-04-0011", "Not ICD-coded - KHIS aggregate visit-type data (MOH 711)",
  MH_PSYCH_FOLLOWUP_2025, "Unadjusted tracker basis, 2025 (no Method 0 exists for this group)",
  sha_raw_lookup["Outpatient MH (all mental/behavioural, chapter 06 ceiling)"],
  sha_lookup["Outpatient MH (all mental/behavioural, chapter 06 ceiling)"],
  round(sha_lookup["Outpatient MH (all mental/behavioural, chapter 06 ceiling)"] / MH_PSYCH_FOLLOWUP_2025, 4),
  "Same broad chapter-6 SHA ceiling as row 10",
  "MOH 711 Mental Health Referrals-based; no diagnosis-level breakdown available in this KHIS aggregate source.",

  13, "Outpatient MH Psychotherapy Follow Up",
  "INTERV-SHA-2026-04-0011", "Not ICD-coded - KHIS aggregate visit-type data (MOH 744)",
  MH_PSYCHOTHERAPY_FOLLOWUP_2025, "Unadjusted tracker basis, 2025 (Method 0/KHIS-Aggregate figure of 5,018,748 is a known artifact - near-zero MOH 744 reporting rate inflates the denominator - EXCLUDED)",
  sha_raw_lookup["Outpatient MH (all mental/behavioural, chapter 06 ceiling)"],
  sha_lookup["Outpatient MH (all mental/behavioural, chapter 06 ceiling)"],
  round(sha_lookup["Outpatient MH (all mental/behavioural, chapter 06 ceiling)"] / MH_PSYCHOTHERAPY_FOLLOWUP_2025, 4),
  "Same broad chapter-6 SHA ceiling as row 10 - genuinely useful here since it FAR exceeds the flagged 5,018,748 KHIS Method-0 artifact, confirming that figure is implausible",
  "Do not use the KHIS Aggregate (Method 0) figure for this row - use the Unadjusted tracker count (6,111) instead, per the source workbook's own flag."
)

cat("\nConsolidated deliverable table (", nrow(deliverable), "rows):\n")
print(as.data.frame(deliverable %>% dplyr::select(`#`, Service, `Target Population (2025)`,
                                                    `SHA Claims - Annualised`, `Ratio (SHA / Target Pop.)`)))

# -----------------------------------------------------------------------------
# 3b. CLIENT-SUPPLIED BENCHMARK ESTIMATES (Google Sheet: HTA Budget Impact
#     Analysis workbook, tab gid=1753262424) + EBP Ideal Calculations.xlsx
# -----------------------------------------------------------------------------
# Same discipline as Target_Population_Benchmark.R: external benchmark
# figures are hardcoded here with full source citations, not re-fetched live
# on every run. Values transcribed directly from the client's own sheet
# (fetched 2026-09-03) - see the "Source" column for exact cell provenance.
# -----------------------------------------------------------------------------

cat("\n[3b] Adding client-supplied benchmark estimates (Google Sheet + EBP Ideal Calculations)...\n")

client_benchmarks <- tribble(
  ~Service, ~`Client Sheet - Estimated`, ~`Client Sheet - Expert Opinion`, ~`Client Sheet - NCPWD`, ~`Client Sheet - KHDSS (9.1% Prevalence)`, ~`Source Note`,

  "Training children with neurodevelopmental disorders to achieve functional abilities",
  260014, 507342, 352727, NA_real_,
  "Google Sheet 1oTP93...gid=1753262424, row 1. KHDSS column header present but this specific row's cell was blank in the source (no figure filled in by client for this exact row).",

  "Children with NDD Functional Abilities Psychiatric Review",
  57255, 111717, 77670, 124610,
  "Google Sheet, row 2 (Annual Patient figures also used directly in that row's own Budget Impact Analysis block).",

  "Children with NDD for psychotherapy follow-up",
  72752, 141954, 98693, 158337,
  "Google Sheet, row 3.",

  "Children with NDD for OT follow-up costing",
  88405, 172497, 119928, 192404,
  "Google Sheet, row 4.",

  "Neurodevelopmental disorders first time",
  41602, 81174, 56436, 90543,
  "Google Sheet, row 5.",

  "Outpatient Long-Acting Injectable (LAI) - 1st Generation Monthly Antipsychotic",
  22049, NA_real_, NA_real_, NA_real_,
  "Google Sheet: 'Estimated target population :22049'. Single-method estimate only (no Expert opinion/NCPWD/KHDSS alternative given for this service).",

  "Outpatient Long-Acting Injectable (LAI) - 2nd Generation Monthly Antipsychotic",
  3108, NA_real_, NA_real_, NA_real_,
  "Google Sheet: 'Estimated target population:(3,108)'. NOTE: this is far below both this project's KHIS Aggregate figure (35,674) and even the 1st-Gen client estimate (22,049) above, despite 2nd-Gen being the narrower ICD-11 subset (6A20 only, vs 1st-Gen's broader 6A20-6A2Z) - worth reconciling with the client directly, since narrower diagnostic scope would not normally imply a ~7x SMALLER population than the broader 1st-Gen scope.",

  "Naltrexone Implants",
  1582, NA_real_, NA_real_, NA_real_,
  "Google Sheet: 'Estimated target population (1,582)'. A separate, more detailed row further down the same sheet (under a different block) shows population estimate '6,328 (6,173-6,486)' alongside case/death/DALY figures matching this project's own KHIS Tracker & KHIS Aggregate methodology - the 1,582 headline figure and the 6,328 detailed-row figure appear to be two different quantities (e.g. annual vs a different aggregation window) from the same underlying source; flagged for client clarification rather than assumed.",

  "Rehabilitation package for drug and substance",
  79462, NA_real_, NA_real_, NA_real_,
  "Google Sheet: 'Estimated target population (317,846) for the four years: 79,462' (i.e. 317,846/4-year total, averaged to an annual figure) plus 'NACADA Report 2022 (1 in 6 Use DSA)' cited as an alternative method - NO computed number given for the NACADA method in the source sheet (the ratio is cited without a stated base population), so it is reported here as a citation only, not converted to a figure, to avoid guessing NACADA's own population denominator."
)

# EBP Ideal Calculations.xlsx - a DIFFERENT, broader SHIF benefit-package
# costing model (used across ALL disease areas, not just this project's
# KHIS/tracker BoD pipeline). Its one DIRECTLY relevant population figure for
# DSA is on the "SHIF" sheet: "Rehabilitation package for substance use
# disorder" - cost-per-case-treated basis, "Expected admissions from
# substance use disorder" = 5,282 (NHIF historical claims data), adjusted by
# the model's own 90% disease-burden-target-coverage parameter (Parameters
# sheet, row 1) => 4,753.8. This is INPATIENT ADMISSIONS specifically
# (narrower scope than "population in need of the rehabilitation package"
# used elsewhere in this project), not a rescaled version of the same
# quantity - reported as its own distinct benchmark, not blended in.
EBP_DSA_NHIF_ADMISSIONS_RAW <- 5282
EBP_DSA_COVERAGE_TARGET <- 0.90
EBP_DSA_NHIF_ADMISSIONS_ADJUSTED <- round(EBP_DSA_NHIF_ADMISSIONS_RAW * EBP_DSA_COVERAGE_TARGET, 1)
cat("   EBP Ideal Calculations - DSA inpatient rehab admissions (NHIF-based):",
    EBP_DSA_NHIF_ADMISSIONS_RAW, "raw ->", EBP_DSA_NHIF_ADMISSIONS_ADJUSTED,
    "at", EBP_DSA_COVERAGE_TARGET * 100, "% coverage target\n")

deliverable <- deliverable %>%
  left_join(client_benchmarks, by = "Service") %>%
  mutate(
    `EBP Ideal Calc. - DSA Inpatient Admissions (NHIF-based, 90% coverage)` =
      if_else(Service == "Rehabilitation package for drug and substance",
              EBP_DSA_NHIF_ADMISSIONS_ADJUSTED, NA_real_)
  )

cat("\n[3b] Client benchmark comparison (Target Pop. vs Client Sheet 'Estimated' figure):\n")
print(as.data.frame(deliverable %>%
  dplyr::select(`#`, Service, `Target Population (2025)`, `Client Sheet - Estimated`) %>%
  mutate(Ratio_This_Project_vs_Client = round(`Target Population (2025)` / `Client Sheet - Estimated`, 2))))

# -----------------------------------------------------------------------------
# 3c. VALUES TO FILL INTO THE CLIENT'S GOOGLE SHEET (blank AND incorrect cells)
# -----------------------------------------------------------------------------
# Re-checked against the LIVE sheet on 2026-09-03 (it had been edited since
# the first check). As of this check, the client's sheet has "Annual Patient"
# rows that are either still BLANK or contain a value inconsistent with the
# sheet's own header text:
#   - INTERV-2026-03-25-0015 (Rehabilitation package for drug and substance):
#     Annual Patient = 437 - INCONSISTENT with this same row's own header
#     cell, which reads "Estimated target population (317,846) for the four
#     years: 79,462". 437 does not match 79,462, this project's KHIS
#     Aggregate figure (75,048), or any other value seen anywhere in this
#     analysis - flagged as a likely data-entry error, not a deliberate
#     alternate estimate.
#   - INTERV-SHA-2026-08-0011: Outpatient MH First Visit / OT Follow Up /
#     Psychiatric Follow Up / Psychotherapy Follow Up - still BLANK
#   - INTERV-SHA-2026-08-0010: LAI 2nd Generation "First Visit" and
#     "First Visit - follow up" (the umbrella-reference retag of
#     INTERV-2026-03-25-0013) - still BLANK
# This tool has no write access to the live Google Sheet (Google Sheets is
# not an authorised/connected service in this session) - these are the exact
# values to paste into those cells, using the SAME methodology already used
# elsewhere in that same sheet for the retagged rows.
# -----------------------------------------------------------------------------

sheet_fill_values <- tribble(
  ~`Sheet Row (as labelled in source)`, ~`Ref No (in sheet)`, ~`Cell`, ~`Current Value in Sheet (2026-09-03)`, ~Status, ~`Value to Enter`, ~`Basis`,

  "Rehabilitation package for drug and substance", "INTERV-2026-03-25-0015", "Annual Patient",
  "437", "LIKELY ERROR - inconsistent with this row's own header text",
  79462, "Matches this row's OWN header cell ('...for the four years: 79,462') and is close to this project's independently-computed KHIS Aggregate figure (75,048, 0.94x) - see row 9 of Target_Pop_Triangulation sheet",

  "Outpatient MH First Visit", "INTERV-SHA-2026-08-0011", "Annual Patient",
  "(blank)", "BLANK",
  MH_FIRST_VISIT_2025, "Unadjusted tracker basis (= raw KHIS aggregate count), 2025 - see row 10 of Target_Pop_Triangulation sheet",

  "Outpatient MH Occupational Therapy Follow Up", "INTERV-SHA-2026-08-0011", "Annual Patient",
  "(blank)", "BLANK",
  MH_OT_FOLLOWUP_2025, "Unadjusted tracker basis, 2025 - CAUTION: non-stationary series, see Note in row 11",

  "Outpatient MH Psychiatric Follow Up", "INTERV-SHA-2026-08-0011", "Annual Patient",
  "(blank)", "BLANK",
  MH_PSYCH_FOLLOWUP_2025, "Unadjusted tracker basis, 2025 - see row 12",

  "Outpatient MH Psychotherapy Follow Up", "INTERV-SHA-2026-08-0011", "Annual Patient",
  "(blank)", "BLANK",
  MH_PSYCHOTHERAPY_FOLLOWUP_2025, "Unadjusted tracker basis, 2025 (Method 0/KHIS-Aggregate figure of 5,018,748 is a known artifact - do not use) - see row 13",

  "Outpatient Long-Acting Injectable (LAI) - 2nd Generation Monthly Antipsychotic First Visit",
  "INTERV-SHA-2026-08-0010", "Annual Patient",
  "(blank)", "BLANK",
  LAI2_NEW_2025, "32.72% of the 2025 KHIS Aggregate total (35,674) - client-supplied new/follow-up split, same as INTERV-2026-03-25-0013",

  "Outpatient Long-Acting Injectable (LAI) - 2nd Generation Monthly Antipsychotic First Visit - follow up",
  "INTERV-SHA-2026-08-0010", "Annual Patient",
  "(blank)", "BLANK",
  LAI2_FOLLOWUP_2025, "67.28% of the 2025 KHIS Aggregate total (35,674) - client-supplied new/follow-up split, same as INTERV-2026-03-25-0013"
)

cat("\n[3c] Values to fill/correct in the client's Google Sheet:\n")
print(as.data.frame(sheet_fill_values %>% dplyr::select(`Sheet Row (as labelled in source)`, Status, `Value to Enter`)))

# -----------------------------------------------------------------------------
# 4. EXPORT TO EXCEL
# -----------------------------------------------------------------------------

cat("\n[4] Exporting to Excel...\n")

OUTPUT_FILE <- file.path("Outputs", paste0("Mental_Health_NDD_Target_Population_Triangulation_",
                                            format(Sys.Date(), "%Y%m%d"), ".xlsx"))

wb <- createWorkbook()
header_style <- createStyle(fgFill = "#1A3C5E", fontColour = "#FFFFFF", textDecoration = "bold",
                             halign = "center", valign = "center", wrapText = TRUE,
                             fontSize = 11, fontName = "Calibri")

write_sheet <- function(wb, sheet_name, data_df) {
  addWorksheet(wb, sheetName = sheet_name, gridLines = FALSE)
  writeDataTable(wb, sheet = sheet_name, x = data_df, tableStyle = "TableStyleMedium2",
                 headerStyle = header_style, withFilter = TRUE, bandedRows = TRUE)
  setColWidths(wb, sheet_name, cols = seq_along(names(data_df)), widths = "auto")
  freezePane(wb, sheet_name, firstRow = TRUE)
}

write_sheet(wb, "Target_Pop_Triangulation", deliverable)
write_sheet(wb, "Client_Benchmarks", client_benchmarks)
write_sheet(wb, "Fill_Into_Client_Sheet", sheet_fill_values)
write_sheet(wb, "SHA_Claims_Query_Detail", sha_results %>%
              transmute(Service_Group = service_group, ICD_Pattern = pattern,
                        Distinct_Patients_10mo = distinct_patients_10mo,
                        Claim_Lines_10mo = claim_lines_10mo,
                        Annualised_Patients = annualised_patients))

metadata <- tibble(
  Parameter = c("Scope", "Target Population Basis", "SHA Claims Window", "SHA Claims Method",
                "KHIS Aggregate Sources", "Data Fix Applied", "ICD Code Correction",
                "Date generated"),
  Value = c(
    "9 mental health / NDD services requested (NDD counted once, shared across its 5 listed services)",
    "Method 0 (KHIS Aggregate) where it exists and is plausible; Unadjusted/raw KHIS-aggregate tracker count otherwise (flagged per row) - same basis as Outputs/Mental_Health_Interventions_by_Service_20260828.xlsx",
    paste0(as.character(date_range$min_d), " to ", as.character(date_range$max_d), " (~", MONTHS_COVERED, " months)"),
    "Distinct national_id per icd_codes pattern match in SHA3.parquet, annualised x1.2 - same 'Method 6' cross-check as Target_Population_Benchmark.R",
    "schizophrenia_data.csv (LAI 1st/2nd Gen), mental_health_outpatients.xls (Outpatient MH x4), KHIS tracker/aggregate triangulation built into the NDD and DSA workbooks",
    "INTERV-2026-03-25-0012 (LAI 1st Generation Antipsychotic) previously had an empty output workbook - re-run on 2026-09-02, now has a real KHIS Aggregate figure (37,388 cases, 2025)",
    "NDD ICD-11 codes corrected from 6A20-6A25 (a copy-paste of the Schizophrenia range) to 6A00-6A0Z (the actual Neurodevelopmental Disorders chapter)",
    format(Sys.Date(), "%d %B %Y")
  )
)

metadata <- bind_rows(metadata, tibble(
  Parameter = c("Client Benchmark Source", "EBP Ideal Calculations Source", "Google Sheets Write Access"),
  Value = c(
    "Google Sheet 1oTP93vogBBDrcm8idZGAZajLvW37yTHW, tab gid=1753262424 (HTA Budget Impact Analysis workbook) - fetched read-only via CSV export, 2026-09-03. Provides alternate Estimated/Expert-opinion/NCPWD/KHDSS-based target populations for NDD and single-method estimates for LAI 1st/2nd Gen, Naltrexone, DSA.",
    "claims data/EBP Ideal Calculations.xlsx (SHIF sheet) - a separate, broader benefit-package costing model spanning all disease areas. Its DSA figure (NHIF-claims-based inpatient rehab admissions, 5,282 raw / 4,753.8 at 90% coverage) is a narrower-scope benchmark (admissions, not population-in-need) - see Client_Benchmarks sheet.",
    "NOT available in this session - Google Sheets has no authorised connector here, so the blank cells identified in the client's sheet could not be written directly. See Fill_Into_Client_Sheet sheet for the exact values to paste in manually."
  )
))
write_sheet(wb, "Metadata", metadata)

saveWorkbook(wb, OUTPUT_FILE, overwrite = TRUE)

cat("\n", rep("=", 100), "\n", sep = "")
cat("SAVED:", normalizePath(OUTPUT_FILE), "\n")
cat(rep("=", 100), "\n\n", sep = "")
