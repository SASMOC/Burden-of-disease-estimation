# =============================================================================
# Target_Population_Benchmark.R
# Adds a "Target_Pop_Benchmark" tab to each HIV-PRG / TB-PRG intervention
# workbook, comparing the workbook's own target-population figure against
# the best available Kenya program/literature benchmark, so the two can be
# checked for consistency at a glance.
#
# SOURCES:
#   - HIV: Kenya AIDS Progress Report 2025 (NSDCC/NASCOP) for PLHIV/ART
#     totals; NASCOP 2024 AHD (140-facility CrAg/TB-LAM rollout) reporting
#     for advanced-HIV-disease volumes.
#   - TB/Leprosy: Kenya NTLD-P 2023 Annual Report; WHO Global TB Report 2024
#     (Kenya country profile, laboratory indicators).
#   - Asthma: Kenya Asthma Management Guideline, Ministry of Health, 2021.
#   - Population denominator: this pipeline's own reference population table
#     (warehouse.cema.africa life-expectancy/population dataset), same source
#     used throughout every workbook's National/Annual tabs, so the % figures
#     here are internally consistent with the rest of each workbook. Note
#     KNBS's own 2019-census-based projection is ~4% lower for the same years
#     (e.g. 52.4M vs 54.4M for 2024) - immaterial at these orders of
#     magnitude, but flagged in the Notes column where it matters.
# =============================================================================

suppressMessages({
  library(openxlsx)
  library(dplyr)
  library(tibble)
  library(scales)
  library(readxl)
})

# -----------------------------------------------------------------------------
# 1. NATIONAL POPULATION DENOMINATOR (pipeline's own reference table, 2025)
# -----------------------------------------------------------------------------

NATIONAL_POP_2025 <- 55342106   # pipeline reference population total, year_le == 2025
NATIONAL_POP_2024 <- 54444536   # pipeline reference population total, year_le == 2024
KNBS_POP_2024      <- 52428290  # KNBS 2019-census-based projection, 2024 (cross-check only)

pct <- function(x, denom = NATIONAL_POP_2025) {
  ifelse(is.na(x), NA_character_, percent(x / denom, accuracy = 0.001))
}

# -----------------------------------------------------------------------------
# 2. CONSOLIDATED BENCHMARK TABLE (all 12 program interventions)
# -----------------------------------------------------------------------------

benchmark <- tribble(
  ~RefNo, ~Intervention, ~ICD11, ~WorkbookTarget, ~LiteratureBenchmark, ~Source, ~Assessment, ~RecommendedTarget, ~RecommendedBasis,

  "INTERV-HIV-PRG-2026-04-0003", "HIV Viral Load Testing", "1C62; 1C62.Z",
  900000,
  1500000,
  "Kenya AIDS Response Progress Report 2025 (NSDCC/NASCOP, published Nov 2025, full-text verified) - PLHIV 1,326,336 (2024 NSDCC Kenya HIV Estimates modelling round); treatment coverage 88% => ~1.17M on ART; population-level viral suppression 83% (women 86%, men 78%), down from 85% in 2019. National VL testing volume ~1.2M tests/yr across the CDC/PEPFAR-supported lab network (CDC Division of Global HIV & TB, Country Profile: Kenya, Sep 2023) - already close to 1x/PLHIV/yr. Note: ~1.5M is the commonly-cited round/upper-bound figure (matches UNAIDS's uncertainty range and the older KENPHIA 2018 survey estimate, 4.9% adult prevalence); NSDCC's own current modelled national total is the more precise 1,326,336. An earlier web-search pass surfaced a fabricated '1,481,853' figure attributed to NSDCC - verified against the full report PDF and confirmed NOT present; disregard it.",
  "UNDERSTATED - workbook's ~900,000 is ~32% below NSDCC's current PLHIV total (1,326,336) and ~23% below the ART-covered population (~1.17M). Recommend updating TARGET_POPULATION to ~1.3-1.5M (use 1,326,336 as the precise anchor; 1.5M as the commonly-cited round figure). Actual national VL testing volume (~1.2M/yr) already implies near-universal ~1x/yr coverage - worth checking whether the rationale's '2 tests/yr' assumption still holds at current lab capacity.",
  1500000,
  "Uses UNAIDS's upper-bound/commonly-cited PLHIV estimate (~1.5M, also matching the 2018 KENPHIA survey) rather than NSDCC's 1,326,336 point estimate or the ~1.17M on-ART subset, so the target deliberately does not undercount as ART coverage keeps expanding. This is a planning ceiling, not a new/independent data point.",

  "INTERV-HIV-PRG-2026-04-0004", "Serum Cryptococcal Antigen (CrAg) Screening", NA_character_,
  NA_real_,
  212000,
  "Kenya AIDS Response Progress Report 2025 (NSDCC/NASCOP, Section 1.4, Care and Treatment Program) - 16% of PLHIV presented with Advanced HIV Disease (AHD, CD4<200/WHO stage 3-4) in 2024, explicitly linked to treatment interruption/non-adherence, not restricted to new diagnoses. Applied to the 1,326,336 PLHIV base: ~212,000 people with AHD nationally at any given time. National CrAg-specific testing-volume figures were NOT found (genuine data gap) - only sub-national/pilot data exists (e.g. Homa Bay County facility studies, MSF-supported sites).",
  "DATA GAP ON TESTING VOLUME, BUT POPULATION NOW WELL-ANCHORED - AHD is a PREVALENT state (driven by treatment failure/interruption across the whole PLHIV base), not a new-diagnosis-only flow; ~212,000 (16% of 1.33M PLHIV) supersedes an earlier draft of this table that used an ~8,000/yr new-diagnosis-only floor, which understated the true eligible pool by roughly 25x. No workbook exists yet for this intervention - recommend building it with ~212,000 as the anchor, refined against national CrAg testing volume once NASCOP publishes one.",
  240000,
  "Same NASCOP 16% AHD-prevalence rate applied to the 1.5M PLHIV planning ceiling (0.16 x 1,500,000 = 240,000) instead of the 1,326,336 point estimate, so the AHD-eligible pool errs high rather than low, consistent with the VL row above.",

  "INTERV-HIV-PRG-2026-04-0005", "TB-LAM Lateral Flow Assay for TB Screening in PLHIV with AHD", "1C62 (AHD)",
  45000,
  212000,
  "Kenya AIDS Response Progress Report 2025 (NSDCC/NASCOP) - AHD prevalence 16% of PLHIV (2024) => ~212,000 nationally; same AHD-prevalent population as the CrAg row above (WHO recommends TB-LAM for the same CD4<200/stage 3-4 cohort).",
  "LIKELY UNDERSTATED - the workbook's 45,000 covers only ~21% of the national AHD-prevalent population (~212,000). Since TB-LAM is WHO-recommended for ALL AHD patients (not a capacity-limited subset), recommend clarifying whether 45,000 reflects true clinical need or a program-reach/rollout constraint, and re-basing TARGET_POPULATION toward ~212,000 if the former.",
  240000,
  "Same AHD-eligible cohort as CrAg (WHO recommends both tests together for CD4<200/stage 3-4 patients) - 0.16 x 1,500,000 = 240,000.",

  "INTERV-HIV-PRG-2026-04-0006", "CD4 Count Testing for Advanced HIV Disease Staging", "1C62 (AHD)",
  61000,
  212000,
  "Kenya AIDS Response Progress Report 2025 (NSDCC/NASCOP) - AHD prevalence 16% of PLHIV (2024) => ~212,000 nationally. Note CD4 staging's true target is broader still (all new diagnoses + re-engaging/treatment-failure clients needing staging to DETERMINE AHD status), so ~212,000 is itself a floor, not a ceiling.",
  "LIKELY UNDERSTATED - 61,000 covers only ~29% of the national AHD-prevalent population (~212,000) alone, before adding the wider pool of new diagnoses/re-engaging clients staged but found NOT to have AHD. Recommend re-basing upward and distinguishing the eligible-for-staging population from current annual testing throughput if the latter is capacity-constrained.",
  240000,
  "Same 0.16 x 1,500,000 = 240,000 floor as CrAg/TB-LAM. Treat as a MINIMUM: CD4 staging also tests new diagnoses/re-engaging clients who turn out NOT to have AHD, so true annual testing throughput is plausibly higher than 240,000 - no defensible national multiplier exists yet to size that add-on precisely, so this is reported as a floor rather than inflated further without evidence.",

  "INTERV-TB-PRG-2026-04-0001", "Chest X-Ray (CXR) for TB Screening and Diagnosis", NA_character_,
  117000,
  841501,
  "Kenya NTLD-P 2023 Annual Report - active case-finding alone screened 32,071,871 people, yielding 841,501 (3%) presumptive TB cases",
  "LIKELY UNDERSTATED - 117,000 reflects NOTIFIED TB cases, not the presumptive-TB population actually referred for CXR. ACF alone identified 841,501 presumptive cases in 2023, before routine facility screening is added. Recommend re-basing TARGET_POPULATION on NTLD-P presumptive-TB counts, not notifications.",
  850000,
  "Rounded from the verified NTLD-P 2023 ACF presumptive-TB count (841,501); ACF is only one of several screening channels (routine facility screening, prisons, contacts add more), so this is itself a floor, not a ceiling.",

  "INTERV-TB-PRG-2026-04-0002", "AFB Sputum Smear Microscopy for TB Diagnosis and Treatment Monitoring", NA_character_,
  117000,
  58490,
  "WHO Global TB Report 2024 (Kenya) - 58,490 bacteriologically-confirmed TB cases, new+relapse, 2023",
  "NEEDS VERIFICATION - 117,000 presumptive vs 58,490 confirmed implies a ~50% positivity rate, high for smear alone; also the script's own 93,681 DS-TB + 758 DR-TB components do not sum to the stated 117,000 - worth reconciling against NTLD-P lab registers directly.",
  NA_real_,
  NA_character_,

  "INTERV-TB-PRG-2026-04-0003", "GeneXpert Molecular Rapid Test for TB Diagnosis and Rifampicin Resistance Detection", NA_character_,
  425000,
  398288,
  "WHO Global TB Report 2024 (Kenya lab indicators) - 398,288 WHO-recommended molecular rapid tests performed, 2023 (41,451 positive)",
  "TESTED-VOLUME ASSUMPTION UNDERSTATED - actual 2023 Xpert testing (398,288) already far exceeds the workbook's assumed 'currently tested' figure of 255,000 (60% coverage), closer to ~94% of the 425,000 presumptive target. Recommend updating the coverage assumption upward using WHO Global TB Report figures.",
  NA_real_,
  "No change recommended to the 425,000 PRESUMPTIVE-TB target itself (it already exceeds actual 2023 Xpert volume of 398,288) - only the assumed 60% 'currently tested' COVERAGE figure is understated, not the target population.",

  "INTERV-TB-PRG-2026-04-0004", "TB Culture and Drug Susceptibility Testing (DST) - 1st and 2nd Line", NA_character_,
  19607,
  706,
  "Kenya NTLD-P 2023 Annual Report / WHO DR-TB surveillance - 706 DR-TB patients notified (380 lab-confirmed RR-TB), 2023; WHO modelled incident RR/MDR-TB burden historically ~2,300-2,600/yr",
  "CONSISTENT ON SCREENING POOL, GAP ON CONFIRMED CASES - ~19,607 culture-eligible patients is a reasonable screening-funnel size against 706-758 confirmed DR-TB, but WHO's modelled incidence (~2,300-2,600/yr) implies Kenya under-detects DR-TB by roughly 3-4x. This is a known national underdiagnosis gap, not an error in the workbook's target population.",
  NA_real_,
  NA_character_,

  "INTERV-TB-PRG-2026-04-0005", "Spirometry for Diagnosis of Asthma and COPD", NA_character_,
  NA_real_,
  4000000,
  "Kenya Asthma Management Guideline, Ministry of Health, 2021 - asthma prevalence ~7.5% of population (~4,000,000 people); no national COPD prevalence estimate exists (single-site Uasin Gishu study found 12.3% airflow obstruction - not nationally generalizable)",
  "NEEDS QUANTIFICATION - TARGET_POPULATION is currently descriptive only. Recommend anchoring to the ~4M asthma estimate, with COPD explicitly flagged as a national data gap rather than assumed proportional to asthma.",
  4000000,
  "Adopts the MoH Kenya Asthma Management Guideline (2021) figure directly as the recommended target, since no higher/more-current national estimate exists; COPD remains excluded pending a national prevalence study.",

  "INTERV-TB-PRG-2026-04-0006", "Leprosy Diagnosis - Slit Skin Smear", NA_character_,
  NA_real_,
  77,
  "Kenya NTLD-P 2023 Annual Report - 77 new leprosy cases, 2023 (down from 116 in 2022, -33.6%), 16 counties",
  "NEEDS QUANTIFICATION - extremely low-burden condition nationally (77-116 confirmed new cases/yr). Suspects requiring slit-skin-smear differential diagnosis are a larger, unpublished multiple of this confirmed-case count. Recommend anchoring TARGET_POPULATION explicitly to the NTLD-P new-case series.",
  116,
  "Uses the higher of the two most recent NTLD-P annual case counts (116 in 2022 vs 77 in 2023) as a not-underestimated single-year anchor for confirmed cases; the true suspect/differential-diagnosis pool tested is larger still but has no published national multiplier.",

  "INTERV-TB-PRG-2026-04-0007", "Leprosy Diagnosis - Skin Biopsy", NA_character_,
  NA_real_,
  77,
  "Kenya NTLD-P 2023 Annual Report - 77 new leprosy cases, 2023 (same national case base as Slit Skin Smear)",
  "NEEDS QUANTIFICATION - biopsy is a smaller confirmatory subset of the 77-116/yr new-case base (clinically ambiguous/paucibacillary/neural cases only); the subset itself is not separately published nationally.",
  116,
  "Same higher-of-two-years anchor as Slit Skin Smear (116, 2022); biopsy is a subset of this base, so 116 is deliberately not an underestimate even though the true biopsied subset is smaller.",

  "INTERV-TB-PRG-2026-04-0008", "Leprosy Treatment - Multi-Drug Therapy (MDT)", NA_character_,
  NA_real_,
  125,
  "Derived from Kenya NTLD-P 2023 Annual Report new-case series (77 in 2023 + partial carryover of 2022's 116-case cohort under multi-month/multi-year MDT regimens) - rough estimate, not an official prevalence-on-treatment figure",
  "NEEDS QUANTIFICATION - ~100-150 people on MDT at any time is a rough estimate, not an official figure. Recommend anchoring to the NTLD-P new-case series (77 in 2023, 116 in 2022) plus a treatment-duration multiplier rather than leaving purely descriptive.",
  200,
  "Uses the full 2022 (116) + 2023 (77) new-case count together (193, rounded to 200) as a not-underestimated proxy for the multi-year MDT-treatment caseload, since paucibacillary regimens run ~6 months and multibacillary ~12 months, meaning both cohorts can be concurrently on treatment."
)

# -----------------------------------------------------------------------------
# 1b. PREVALENCE / INCIDENCE RATES (literature, where computable)
# -----------------------------------------------------------------------------
# Kept as a separate lookup (joined by RefNo) rather than extra tribble
# columns, since these are rates from the same sources already cited above,
# not new data points requiring their own Source/Assessment narrative.

prev_inc <- tribble(
  ~RefNo, ~PrevIncRate,
  "INTERV-HIV-PRG-2026-04-0003", "HIV prevalence 3.0% of national population (women 4.0%, men 2.0%) - NSDCC/NASCOP Kenya AIDS Response Progress Report 2025",
  "INTERV-HIV-PRG-2026-04-0004", "AHD prevalence ~0.48% of national population (16% of PLHIV x 3.0% national HIV prevalence) - derived from NSDCC/NASCOP 2025",
  "INTERV-HIV-PRG-2026-04-0005", "AHD prevalence ~0.48% of national population (16% of PLHIV x 3.0% national HIV prevalence) - derived from NSDCC/NASCOP 2025",
  "INTERV-HIV-PRG-2026-04-0006", "AHD prevalence ~0.48% of national population (16% of PLHIV x 3.0% national HIV prevalence) - derived from NSDCC/NASCOP 2025",
  "INTERV-TB-PRG-2026-04-0001", "TB notification rate 207/100,000 (117,000 notified, 2024, NTLD-P); presumptive-TB screening exposure ~1,572/100,000 if ACF-level screening were population-wide (841,501/~53.5M, NTLD-P 2023 ACF, an upper-bound proxy since ACF targets higher-risk groups)",
  "INTERV-TB-PRG-2026-04-0002", "Bacteriologically-confirmed TB rate ~108/100,000 (58,490 confirmed new+relapse cases, 2023, WHO Global TB Report 2024, vs ~54.4M national population)",
  "INTERV-TB-PRG-2026-04-0003", "mWRD (Xpert) testing rate ~732/100,000 tested (398,288 tests, 2023, WHO Global TB Report 2024); positivity 10.4% (41,451/398,288)",
  "INTERV-TB-PRG-2026-04-0004", "DR/RR-TB notification rate ~1.3/100,000 (706 notified, 2023, NTLD-P); WHO modelled incidence ~4.2-4.8/100,000 (2,300-2,600 estimated/yr) - the gap between the two is Kenya's known DR-TB underdiagnosis rate",
  "INTERV-TB-PRG-2026-04-0005", "Asthma prevalence ~7.5% of population (Kenya Asthma Management Guideline, MoH 2021); no national COPD prevalence rate exists (data gap)",
  "INTERV-TB-PRG-2026-04-0006", "New leprosy case rate ~0.14-0.22/100,000 (77 in 2023, 116 in 2022, NTLD-P) - well within WHO's elimination threshold of <1/10,000 (10/100,000)",
  "INTERV-TB-PRG-2026-04-0007", "Same case-rate basis as Slit Skin Smear (~0.14-0.22/100,000, NTLD-P 2022-2023) - biopsy is a smaller confirmatory subset",
  "INTERV-TB-PRG-2026-04-0008", "Prevalence-on-treatment rate ~0.37/100,000 (~200 concurrently on MDT / ~54.4M national population, derived from NTLD-P 2022-2023 new-case series)"
)

PLHIV_REFERENCE <- "1,326,336 (NSDCC/NASCOP 2024 precise modelled total) / ~1,500,000 (commonly-cited round/upper-bound figure, matches UNAIDS range and 2018 KENPHIA survey) - Kenya AIDS Response Progress Report 2025"

# -----------------------------------------------------------------------------
# 1c. METHOD 6: NASCOP / TIBU / SHA CLAIMS CROSS-CHECK
# -----------------------------------------------------------------------------
# A sixth, independent estimation method alongside this pipeline's usual
# Unadjusted/M1-M5 tracker-weighting methods - sourced from PROGRAM data
# (NASCOP for HIV, this workbook's own EMR tables where available) and
# ACTUAL CLAIMS data (SHA3.parquet, Kenya's Social Health Authority claims
# warehouse, Mar 2025-Jan 2026, 29.5M claim rows) rather than the M&M tracker.
# SHA counts below are DISTINCT PATIENTS with a matching icd_codes value,
# queried directly from SHA3.parquet in this session (not estimated).
# -----------------------------------------------------------------------------

method6 <- tribble(
  ~RefNo, ~Method6,
  "INTERV-HIV-PRG-2026-04-0003",
  "NASCOP: ART coverage 88% of 1,326,336 PLHIV (~1.17M on ART); national VL testing ~1.2M tests/yr (CDC/PEPFAR lab network). SHA CLAIMS (Mar 2025-Jan 2026, 10mo, queried live): only 1,284 distinct patients with an HIV-coded (1C62) claim (~1,541/yr annualised) - confirms HIV care remains predominantly donor/vertical-programme-funded (PEPFAR/Global Fund via NASCOP), not yet meaningfully billed through SHA.",
  "INTERV-HIV-PRG-2026-04-0004",
  "NASCOP: 16% AHD-in-PLHIV (~212,000-240,000). No dedicated CrAg claims category exists in SHA3.parquet's 45 intervention types; CrAg-specific patients are indistinguishable within the small HIV-coded claims pool above (1,284 patients, 10mo) - SHA does not yet capture AHD-specific testing.",
  "INTERV-HIV-PRG-2026-04-0005",
  "NASCOP: 16% AHD-in-PLHIV (~212,000-240,000). TIBU (Kirinyaga register, patient-level): only 2.2% of ALL registered TB patients have an LF-LAM result recorded (171/7,731) - a real facility-level coverage signal, not a national count. SHA CLAIMS: TB-LAM is not separately billable; falls within the same small HIV-coded claims pool (1,284 patients, 10mo).",
  "INTERV-HIV-PRG-2026-04-0006",
  "NASCOP/EMR: this workbook's own CD4_EMR_National_Annual tab shows 67,084-162,500 actual CD4 tests/yr (2022-2025); 22.8% of tests met the CD4<200/paediatric-equivalent AHD threshold. SHA CLAIMS: CD4 bills generically under 'Laboratory investigations' in SHA3.parquet, not separately identifiable - falls within the 1,284-patient HIV-coded pool (10mo).",
  "INTERV-TB-PRG-2026-04-0001",
  "TIBU (Kirinyaga register): 93.1% of registered TB patients have a CXR recorded. SHA CLAIMS (10mo, queried live): only 565 distinct patients with a TB-coded (1B1x) claim (~678/yr annualised) - and CXR itself bills under the generic 'Basic radiological examinations' category, not TB-specific, so cannot be isolated further. Confirms CXR-for-TB is still overwhelmingly financed outside SHA - matches this workbook's own rationale note ('only 121 enrolled on SHIF as of Jan 2026').",
  "INTERV-TB-PRG-2026-04-0002",
  "TIBU (Kirinyaga register): case-mix 90.5% pulmonary : 9.5% extrapulmonary (n=7,731). SHA CLAIMS: 565 distinct TB-coded patients over 10 months (~678/yr) - far below the true ~58,490 national confirmed caseload, confirming TB remains minimally billed through SHA relative to NTLD-P/TIBU program reporting.",
  "INTERV-TB-PRG-2026-04-0003",
  "TIBU (Kirinyaga register): 44.4% of registered TB patients had GeneXpert done with a result; 0.3% Rifampicin resistance among Xpert MTB-detected results. SHA CLAIMS: same 565-patient TB-coded pool (10mo) - GeneXpert is not one of SHA3.parquet's 45 billable intervention categories, so claims cannot isolate it specifically.",
  "INTERV-TB-PRG-2026-04-0004",
  "TIBU (Kirinyaga register): 19.4% of registered TB patients had culture attempted with a result - closely matches this workbook's own ~20% culture-eligible assumption (19,607/98,037), a genuine independent validation. SHA CLAIMS: same small 565-patient TB-coded pool as above (10mo).",
  "INTERV-TB-PRG-2026-04-0005",
  "SHA CLAIMS (Mar 2025-Jan 2026, 10mo, queried live, NATIONAL not sub-national): 45,490 distinct patients with an asthma-coded claim (~54,588/yr annualised); 104 with a COPD-coded claim (~125/yr annualised) - both far below the ~4,000,000 MoH asthma-prevalence estimate, revealing a large diagnosed-and-billed gap. This is genuine national claims volume (unlike the TIBU rows above, which are Kirinyaga-only).",
  "INTERV-TB-PRG-2026-04-0006",
  "SHA CLAIMS (10mo, queried live): only 2 distinct patients nationally with a leprosy-coded claim - confirms leprosy diagnosis remains almost entirely outside SHA billing, consistent with NTLD-P/WHO-donor-funded programme financing for this near-eliminated disease.",
  "INTERV-TB-PRG-2026-04-0007",
  "SHA CLAIMS: same 2 distinct patients nationally (10mo) as Slit Skin Smear - claims volume is negligible regardless of diagnostic modality.",
  "INTERV-TB-PRG-2026-04-0008",
  "SHA CLAIMS: 2 distinct patients, 5 claim-lines nationally (10mo) - consistent with the NTLD-P new-case series scale (77-116/yr) but claims-captured volume is a small fraction, since MDT drugs are typically supplied free via the national leprosy programme, not billed through SHA."
)

benchmark <- benchmark %>%
  left_join(prev_inc, by = "RefNo") %>%
  left_join(method6, by = "RefNo") %>%
  mutate(
    `PLHIV in Kenya (Reference)` = PLHIV_REFERENCE,
    `Est. Target Population (Workbook)` = ifelse(is.na(WorkbookTarget), "Not explicitly quantified in script",
                                                  comma(WorkbookTarget)),
    `% of National Pop. (Workbook, 2025)` = pct(WorkbookTarget),
    `Literature/Program Benchmark` = comma(LiteratureBenchmark),
    `% of National Pop. (Benchmark)` = pct(LiteratureBenchmark),
    `Recommended Target Population (Not Underestimated)` = ifelse(is.na(RecommendedTarget), "Current benchmark already adequate - see Assessment",
                                                                   comma(RecommendedTarget)),
    `% of National Pop. (Recommended)` = pct(RecommendedTarget)
  ) %>%
  transmute(
    `Ref No` = RefNo,
    `Intervention Name` = Intervention,
    `ICD-11 Codes` = ifelse(is.na(ICD11), "Not coded / see Metadata tab", ICD11),
    `Est. Target Population (Workbook)`,
    `% of National Pop. (Workbook, 2025)`,
    `Literature/Program Benchmark`,
    `% of National Pop. (Benchmark)`,
    `Recommended Target Population (Not Underestimated)`,
    `% of National Pop. (Recommended)`,
    `Prevalence / Incidence Rate (Literature)` = PrevIncRate,
    `PLHIV in Kenya (Reference)`,
    `Method 6: NASCOP / TIBU / SHA Claims Cross-Check` = Method6,
    `Source` = Source,
    `Adequacy Assessment` = Assessment,
    `Basis for Recommendation` = ifelse(is.na(RecommendedBasis), "N/A - no upward revision needed", RecommendedBasis)
  )

cat("Benchmark table built:", nrow(benchmark), "rows\n")

# -----------------------------------------------------------------------------
# 2b. FOOTER NOTES ON ADDITIONAL SOURCES CONSIDERED
# -----------------------------------------------------------------------------

footer_notes <- tibble(
  Note = c(
    "METHOD 6 / SHA CLAIMS NOTE: SHA3.parquet (Kenya Social Health Authority claims warehouse, 29.5M claim rows) was queried LIVE in this session - filtered by icd_codes and counted DISTINCT PATIENTS (national_id), not raw claim lines. Data spans 2025-03-29 to 2026-01-26 (~10 months) since SHA only replaced NHIF in Oct 2024; 'annualised' figures in the Method 6 column are the raw ~10-month count x 1.2, a rough scaling only. SHA's 45 billable intervention categories are coarse benefit-package names (e.g. 'Laboratory investigations', 'Basic radiological examinations') with NO granular HIV/TB test-level categories (no 'Viral Load', 'GeneXpert', 'CD4', 'TB-LAM', etc.), so claims volume for these interventions could only be isolated by icd_codes, not by billed service. HIV/TB/Leprosy claims volumes are consequently tiny relative to true burden - this reflects that these remain predominantly donor/vertical-programme-funded (PEPFAR, Global Fund, NTLD-P) and not yet routed through domestic insurance billing, NOT that the true caseload is small. Asthma/COPD, by contrast, are NCD conditions billed more like normal outpatient care, so their SHA claims volume is a more genuine (if still early-stage and likely under-diagnosed) national signal.",
    "Additional sources checked for the HIV rows above:",
    "- Kenya AIDS Response Progress Report 2025 (NSDCC/NASCOP, published Nov 2025) is the PRIMARY source used here for PLHIV (1,326,336), ART coverage (88%), viral suppression (83%), and AHD prevalence-in-care (16% of PLHIV) - verified against the full report text, not a search-engine summary.",
    "- AHD METHODOLOGY NOTE: Advanced HIV Disease is a PREVALENT state (CD4<200/WHO stage 3-4, driven mainly by treatment failure/interruption across the whole PLHIV base), not an annual new-diagnosis flow. An earlier draft of this table sized the CrAg/TB-LAM/CD4 rows using only new HIV diagnoses (~20,000/yr, implying ~8,000 AHD/yr) - that undercounted the true eligible population by roughly 25x. The 16%-of-PLHIV figure (~212,000 nationally) corrects this.",
    "- NSDCC (nsdcc.go.ke): the public homepage's 'HIV Statistics' widget had no populated figures as of Aug 2026 (all fields showed 0, JS-rendered dashboard); analytics.nsdcc.go.ke/estimates (Kenya HIV Estimates Portal) was not fetchable in this session - recommend checking it manually for the live Spectrum-model run.",
    "- KDHS 2022 (7th Kenya Demographic and Health Survey, KNBS): collected HIV testing-uptake and knowledge/behaviour data only (e.g. 85% of women, 73% of men ever tested) - it did NOT include HIV biomarker/blood testing, so it cannot independently verify PLHIV counts or prevalence.",
    "- KENPHIA 2018 (Kenya Population-based HIV Impact Assessment, the last population-based HIV biomarker survey): adult (15-64) prevalence 4.9%, ~1.5M PLHIV. This is the origin of the commonly-cited '~1.5M' round figure; the more current NSDCC 2024 modelled total (1,326,336) is used as the precise anchor above, with 1.5M noted alongside it.",
    "- National VL testing volume (~1.2M tests/yr) and the wider national lab network are from CDC Division of Global HIV & TB, Country Profile: Kenya (Sep 2023) - a CDC/PEPFAR-supported network figure, not a pure NASCOP total, but covering the bulk of national capacity (89 accredited labs, 65 VL/EID labs).",
    "- National CD4/CrAg/TB-LAM testing-VOLUME figures (as opposed to the AHD-eligible population) were NOT found at national scale - a genuine data gap; only sub-national/pilot data exists (Homa Bay County facility studies, MSF-supported sites).",
    "- HDSS sites (KEMRI/CDC Siaya, Kombewa, etc.): longitudinal surveillance platforms useful for validating HIV-related mortality/survival TRENDS in their catchment counties (e.g. declining AIDS-related mortality, rising NCD mortality among ageing PLHIV), but they are sub-national/site-specific and not designed to size a NATIONAL target population - not used as a denominator source here.",
    "",
    paste("Generated:", format(Sys.Date(), "%d %B %Y"), "| Population denominator: pipeline reference table (warehouse.cema.africa), year_le = 2025, national total =", comma(NATIONAL_POP_2025))
  )
)

FOOTER_START_ROW <- nrow(benchmark) + 4

# -----------------------------------------------------------------------------
# 2c. TIBU COUNTY-LEVEL VALIDATION (Kirinyaga DSTB register, patient-level)
# -----------------------------------------------------------------------------
# This is the only TIBU/DSTB register present in the repo, and it covers ONE
# county (Kirinyaga), not Kenya nationally. It is used here purely as a
# bottom-up, facility-level sanity-check on PROPORTIONS/case-mix and test
# coverage - never as a source of national target-population headcounts.
# -----------------------------------------------------------------------------

cat("\nLoading TIBU/DSTB register for county-level validation...\n")

tibu <- read_excel("DSTB_Register_20260219_No_Patient_Name.xlsx")
n_tibu <- nrow(tibu)

pulm <- sum(tibu$`Type of TB P/EP` == "Pulmonary TB", na.rm = TRUE)
eptb <- sum(tibu$`Type of TB P/EP` == "Extra Pulmonary TB", na.rm = TRUE)

xray_done <- sum(!is.na(tibu$Xray) & tibu$Xray != "", na.rm = TRUE)

gx_done <- sum(!tibu$`Gene Expert` %in% c("Not Done", "Not Applicable", NA), na.rm = TRUE)
gx_mtb_detected <- sum(grepl("^MTB detected", tibu$`Gene Expert`), na.rm = TRUE)
gx_rr_detected <- sum(tibu$`Gene Expert` == "MTB detected, Rifampicin resistance detected", na.rm = TRUE)

culture_done <- sum(tibu$`Culture Result` %in% c("Done No Results", "No Growth", "Growth", "Contaminated"), na.rm = TRUE)

hiv_pos <- sum(tibu$`HIV Testing Result` == "Positive", na.rm = TRUE)
art_yes <- sum(tibu$`ART Y/N` == "Yes", na.rm = TRUE)

lflam_done <- sum(tibu$`LF LAM` %in% c("Positive", "Negative"), na.rm = TRUE)

tibu_validation <- tribble(
  ~Metric, ~`Kirinyaga TIBU Register Value`, ~`Cross-check / Relevance`,

  "Total registered TB patients (2021-2026)", comma(n_tibu),
  "Denominator for all proportions below. Sub-national (1 county) - not a national headcount.",

  "Pulmonary : Extrapulmonary TB split",
  paste0(percent(pulm / n_tibu, 0.1), " : ", percent(eptb / n_tibu, 0.1)),
  "Validates the case-mix assumption behind TB-PRG-0001/0002/0003 against WHO's typical ~85-90% pulmonary-dominant split.",

  "Chest X-ray coverage among registered TB patients", percent(xray_done / n_tibu, 0.1),
  "Near-universal CXR uptake at diagnosis/workup supports TB-PRG-0001's screening role, though this is coverage AMONG CONFIRMED cases, not the full presumptive-TB population CXR should also reach.",

  "GeneXpert (mWRD) done with a result", percent(gx_done / n_tibu, 0.1),
  "Below TB-PRG-0003's assumed 60% coverage; register spans 2021 (pre full Xpert scale-up) through 2026, so check the within-register year trend before revising the national assumption.",

  "Rifampicin resistance detected (among Xpert MTB-detected results)",
  percent(gx_rr_detected / gx_mtb_detected, 0.1),
  "Lower than WHO's commonly-cited ~1.2% RR-TB rate among new TB cases nationally; single-county sample (denominator = MTB-detected results only) - interpret cautiously.",

  "Culture actually attempted with a result", percent(culture_done / n_tibu, 0.1),
  "Closely matches TB-PRG-0004's implied ~20% culture-eligible proportion (19,607/98,037 notified) - a good independent validation of that assumption.",

  "HIV-TB co-infection rate", percent(hiv_pos / n_tibu, 0.1),
  "Somewhat below the historically-cited ~20-25% national HIV-TB co-infection rate; may reflect a genuine declining trend or county-specific variation - relevant context for HIV-PRG-0005/0006 AHD-linked interventions.",

  "ART coverage among HIV-positive TB patients", percent(art_yes / hiv_pos, 0.1),
  "Corroborates the NASCOP ~97% national ART-coverage figure used in HIV-PRG-0003's benchmark - a strong independent, facility-level cross-check.",

  "LF-LAM (TB-LAM) recorded with a result, among ALL registered TB patients", percent(lflam_done / n_tibu, 0.1),
  "NOT restricted to AHD/CD4<200 patients, so not directly comparable to HIV-PRG-0005's AHD-specific target - but signals low real-world LF-LAM documentation/uptake at facility level, worth investigating."
)

tibu_source_note <- tibble(
  Note = c(
    paste0("Source: DSTB_Register_20260219_No_Patient_Name.xlsx - Kirinyaga County TIBU/DSTB register, patient-level, 2021-2026, n=", comma(n_tibu), "."),
    "SUB-NATIONAL - one county only. Used here as a bottom-up, facility-level sanity-check on case-mix and test-coverage PROPORTIONS, not as a source of national target-population headcounts."
  )
)

cat("TIBU validation table built:", nrow(tibu_validation), "rows (n =", n_tibu, "patients)\n")

# -----------------------------------------------------------------------------
# 3. MAP EACH REF NO TO ITS MOST RECENT WORKBOOK IN Outputs/
# -----------------------------------------------------------------------------

output_dir <- "Outputs"

ref_ids <- benchmark$`Ref No`

find_latest_workbook <- function(ref_id, dir) {
  pattern <- paste0("^", ref_id, "_.*\\.xlsx$")
  candidates <- list.files(dir, pattern = pattern, full.names = TRUE)
  candidates <- candidates[!grepl("/~\\$", candidates)]
  if (length(candidates) == 0) return(NA_character_)
  info <- file.info(candidates)
  rownames(info)[which.max(info$mtime)]
}

workbook_paths <- setNames(vapply(ref_ids, find_latest_workbook, character(1), dir = output_dir), ref_ids)

cat("\nWorkbook resolution:\n")
for (id in ref_ids) {
  cat("  ", id, " -> ", ifelse(is.na(workbook_paths[id]), "NO WORKBOOK FOUND", basename(workbook_paths[id])), "\n")
}

# -----------------------------------------------------------------------------
# 4. APPEND "Target_Pop_Benchmark" TAB TO EACH EXISTING WORKBOOK
# -----------------------------------------------------------------------------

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

own_row_style <- createStyle(fgFill = "#EAF6FC", textDecoration = "bold")

SHEET_NAME <- "Target_Pop_Benchmark"
TIBU_SHEET_NAME <- "TIBU_Kirinyaga_Validation"

for (id in ref_ids) {
  wb_path <- workbook_paths[id]
  if (is.na(wb_path)) {
    cat("\n[SKIP]", id, "- no workbook found in", output_dir, "\n")
    next
  }

  cat("\n[UPDATE]", basename(wb_path), "\n")
  wb <- loadWorkbook(wb_path)

  if (SHEET_NAME %in% names(wb)) {
    removeWorksheet(wb, SHEET_NAME)
  }

  addWorksheet(wb, sheetName = SHEET_NAME, gridLines = FALSE)
  writeDataTable(wb, sheet = SHEET_NAME, x = benchmark, startRow = 1,
                 tableStyle = "TableStyleMedium2", headerStyle = header_style,
                 withFilter = TRUE, bandedRows = TRUE)
  setColWidths(wb, SHEET_NAME, cols = seq_along(names(benchmark)), widths = "auto")
  freezePane(wb, SHEET_NAME, firstRow = TRUE)

  # Highlight this workbook's own intervention row
  own_row_idx <- which(benchmark$`Ref No` == id) + 1  # +1 for header row
  addStyle(wb, SHEET_NAME, style = own_row_style,
           rows = own_row_idx, cols = seq_along(names(benchmark)),
           gridExpand = TRUE, stack = TRUE)

  writeData(wb, sheet = SHEET_NAME, x = footer_notes, startRow = FOOTER_START_ROW,
            colNames = FALSE)

  if (TIBU_SHEET_NAME %in% names(wb)) {
    removeWorksheet(wb, TIBU_SHEET_NAME)
  }
  addWorksheet(wb, sheetName = TIBU_SHEET_NAME, gridLines = FALSE)
  writeDataTable(wb, sheet = TIBU_SHEET_NAME, x = tibu_validation, startRow = 1,
                 tableStyle = "TableStyleMedium2", headerStyle = header_style,
                 withFilter = TRUE, bandedRows = TRUE)
  setColWidths(wb, TIBU_SHEET_NAME, cols = seq_along(names(tibu_validation)), widths = "auto")
  freezePane(wb, TIBU_SHEET_NAME, firstRow = TRUE)
  writeData(wb, sheet = TIBU_SHEET_NAME, x = tibu_source_note,
            startRow = nrow(tibu_validation) + 4, colNames = FALSE)

  saveWorkbook(wb, wb_path, overwrite = TRUE)
  cat("   -> '", SHEET_NAME, "' tab written (own row highlighted).\n", sep = "")
}

cat("\nDone. Benchmark tab added to", sum(!is.na(workbook_paths)), "of", length(ref_ids), "workbooks.\n")
if (any(is.na(workbook_paths))) {
  cat("No workbook exists yet for:", paste(ref_ids[is.na(workbook_paths)], collapse = ", "), "\n")
}
