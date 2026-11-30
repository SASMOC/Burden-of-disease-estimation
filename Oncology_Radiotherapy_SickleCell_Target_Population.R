# =============================================================================
# Oncology_Radiotherapy_SickleCell_Target_Population.R
# Target population summary for 13 SHA/SHIF oncology, radiotherapy and sickle
# cell benefit-package line items:
#   INTERV-NRFH-2026-04-0014, 0015, 0016, 0018, 0019
#   INTERV-NCD-PRG-2026-04-0013, 0014, 0015, 0016, 0017, 0018, 0019, 0027
#
# DATA SOURCE: "Interventions all.xlsx" (sheet "I1 All interventions") - SHA
# claims extract, Unique.patients = the summary number of unique patients
# claiming that intervention over the extract's full activity window
# (First.month-Last.month, mostly Oct 2024 - Jul 2026). This is the only data
# source in the project with these exact granular procedure-level names; the
# KHIS aggregate cancer/radiotherapy exports (2022-2025) only carry coarse
# totals (e.g. "number of clients who received radiotherapy") and cannot be
# split by modality (3DCRT/IMRT/VMAT/SBRT/Brachytherapy) or by these specific
# diagnostic/administration line items.
#
# METHOD: Unique.patients per matched SHA line item = "Overall" target
# population. Average target population = Overall / 4, spread across the
# project's standard 4-year reporting window (2022-2025).
#
# CAVEAT: SHA/SHIF claims only exist from late 2024 onward, so there is no
# actual 4-year claims history for these line items - "Overall" is the
# observed cumulative summary count from the available claims window, and the
# 4-year average is that count divided evenly by 4, not an annual trend.
# Several categories share the same underlying SHA claims line as another
# category (flagged in Notes) or have no matching claims line at all
# (Radioactive Iodine Treatment; Nuclear Medicine uses a PET/PSMA-PET/Bone
# scan proxy) - both are flagged rather than guessed.
# =============================================================================

suppressMessages({
  library(openxlsx)
  library(dplyr)
  library(tidyr)
  library(purrr)
})

colors_cema <- c("#27aae1", "#fe7501", "#084887", "#efca08", "#497048", "#006d77")

YEAR_START <- 2022
YEAR_END   <- 2025
YEARS      <- YEAR_START:YEAR_END

# -----------------------------------------------------------------------------
# 1. LOAD SOURCE DATA
# -----------------------------------------------------------------------------

iv <- read.xlsx("Interventions all.xlsx", sheet = "I1 All interventions") %>%
  as_tibble()

ut <- read.xlsx("Aggregated_utilization_data_Jul2025-Jun2026-services.xlsx", sheet = 1) %>%
  as_tibble() %>%
  rename(
    ut_unique_patients_12mo = `Number.of.unique.patients.receiving.intervention.(12.month.period)`,
    ut_encounters_12mo = `Total.encounters.per.intervention.(12.month.period)`
  )

lookup_service <- function(name) {
  row <- iv %>% filter(Intervention.name == name)
  if (nrow(row) == 0) {
    return(tibble(
      Intervention.name = name, First.month = NA, Last.month = NA,
      Months.with.activity = NA_real_, Claims = NA_real_, Unique.patients = NA_real_
    ))
  }
  row %>% dplyr::select(Intervention.name, First.month, Last.month,
                         Months.with.activity, Claims, Unique.patients)
}

# -----------------------------------------------------------------------------
# 2. CATEGORY -> SHA LINE-ITEM MAPPING
# -----------------------------------------------------------------------------
# `services` lists the exact SHA claims Intervention.name(s) that make up each
# reported sub-service row. `note` documents match quality / caveats.

CATEGORIES <- list(
  list(ref = "INTERV-NRFH-2026-04-0014", intervention = "Oncology - CyberKnife / SBRT Planning",
       rows = list(list(service = "CyberKnife / SBRT Planning", match = "SBRT/SBRS",
                         note = "No separate CyberKnife or 'planning' line in SHA claims; SBRT/SBRS is the closest matching claims line item."))),

  list(ref = "INTERV-NRFH-2026-04-0015", intervention = "Oncology - Brachytherapy Sessions",
       rows = list(
         list(service = "Unsealed Brachytherapy", match = "Brachytherapy",
              note = "SHA claims carry a single combined 'Brachytherapy' line - not split by Unsealed/Intracavitary/Interstitial. Same underlying claims line as INTERV-NCD-PRG-2026-04-0016."),
         list(service = "Sealed Brachytherapy - Intracavitary", match = "Brachytherapy",
              note = "Same combined 'Brachytherapy' claims line as above - do not sum the three subtype rows, they are not independently reported."),
         list(service = "Sealed Brachytherapy - Interstitial", match = "Brachytherapy",
              note = "Same combined 'Brachytherapy' claims line as above - do not sum the three subtype rows, they are not independently reported.")
       )),

  list(ref = "INTERV-NRFH-2026-04-0016", intervention = "Oncology - Chemo Port Insertion",
       rows = list(list(service = "Chemoport Insertion", match = "Chemo port insertion", note = "Direct match."))),

  list(ref = "INTERV-NRFH-2026-04-0018", intervention = "Oncology Diagnostics - Non-Guided Biopsy",
       rows = list(
         list(service = "Non-guided Biopsy", match = c(
           "Operative Hysteroscopy: Biopsy", "Direct laryngoscopy and biopsy",
           "Diagnostic Laparoscopy + biopsy",
           "Examination under anaesthesia and biopsy of nasopharynx, ears, and nose",
           "Open bone biopsy", "Lid tumour Excision biopsy",
           "Conjunctival Incision biopsy (including histopathology)",
           "EUA Diagnostic for Oro-facial / Biopsy", "Needle biopsy: liver",
           "Hirschsprung's disease procedure - Laparotomy, biopsy, colostomy",
           "Lid tumour Incision biopsy", "Bone marrow trephine biopsy",
           "Thoracoscopy/Mediastinoscopy with biopsy", "D & C + Cone biopsy",
           "Brain Biopsy procedure", "Cervical lymph node biopsy",
           "Myocardial Biopsy", "Lymph node biopsy", "Skin biopsy",
           "biopsy of lesion of penis"
         ), note = "No single 'Non-guided Biopsy' SHA claims line exists; aggregated from 19 individually-coded non-image-guided biopsy procedures (sum of Unique.patients across all of them - not de-duplicated for patients who had more than one biopsy type)."),
         list(service = "Guided Biopsy", match = c(
           "Ultrasound-guided breast/prostate biopsies",
           "Ultrasound-guided abdominal and peripheral biopsies",
           "CT guided ling biopsy"
         ), note = "No single 'Guided Biopsy' SHA claims line exists; aggregated from 3 image-guided biopsy procedures. Ultrasound/CT-guided drainage procedures (not biopsies) were excluded.")
       )),

  list(ref = "INTERV-NRFH-2026-04-0019", intervention = "Oncology Diagnostics - Flow Cytometry, Tumour Markers, FNA Cytology",
       rows = list(
         list(service = "Flow Cytometry", match = "Flow cytometry (for diagnosis of leukaemia patients) per marker", note = "Direct match."),
         list(service = "Tumour Markers", match = "Tumour markers (immunoassay / individual antibody test e.g. CA125, CA19-9, CA15-3, PSA, etc)", note = "Direct match."),
         list(service = "FNA Cytology", match = "Cytology (performance of FNA procedure)", note = "Direct match.")
       )),

  list(ref = "INTERV-NCD-PRG-2026-04-0013", intervention = "Radiotherapy - 3D Conformal Radiotherapy (3DCRT) Treatment Package",
       rows = list(list(service = "Radiotherapy 3DCRT", match = "Radiotherapy",
                         note = "SHA claims do not separately code radiotherapy delivery technique (3DCRT vs IMRT vs VMAT); the generic 'Radiotherapy' claims line is the only available proxy and is shared with INTERV-NCD-PRG-2026-04-0014 below - do not sum the two."))),

  list(ref = "INTERV-NCD-PRG-2026-04-0014", intervention = "Radiotherapy - IMRT/VMAT Treatment Package",
       rows = list(
         list(service = "IMRT", match = "Radiotherapy", note = "Same generic 'Radiotherapy' claims line as 3DCRT (INTERV-NCD-PRG-2026-04-0013) and SBRT/SBRS package - not separately coded by technique."),
         list(service = "VMAT", match = "Radiotherapy", note = "Same generic 'Radiotherapy' claims line as 3DCRT (INTERV-NCD-PRG-2026-04-0013) - not separately coded by technique.")
       )),

  list(ref = "INTERV-NCD-PRG-2026-04-0015", intervention = "Radiotherapy - SBRT/SBRS/IGRT Treatment Package",
       rows = list(
         list(service = "SBRT", match = "SBRT/SBRS", note = "Direct match (combined SBRT/SBRS claims line)."),
         list(service = "SRS", match = "SBRT/SBRS", note = "Same combined SBRT/SBRS claims line as SBRT above - do not double count."),
         list(service = "IGRT", match = NA_character_, note = "No matching SHA claims line item identified for IGRT specifically.")
       )),

  list(ref = "INTERV-NCD-PRG-2026-04-0016", intervention = "Brachytherapy - Intracavitary, Interstitial and Unsealed",
       rows = list(
         list(service = "Unsealed Brachytherapy", match = "Brachytherapy", note = "Same combined 'Brachytherapy' claims line as INTERV-NRFH-2026-04-0015 - these two Ref Nos appear to reference the same underlying clinical service from different benefit packages; do not sum across both Ref Nos."),
         list(service = "Sealed Brachytherapy - Intracavitary", match = "Brachytherapy", note = "Same combined 'Brachytherapy' claims line - see above."),
         list(service = "Sealed Brachytherapy - Interstitial", match = "Brachytherapy", note = "Same combined 'Brachytherapy' claims line - see above.")
       )),

  list(ref = "INTERV-NCD-PRG-2026-04-0017", intervention = "Radioactive Iodine Treatment",
       rows = list(list(service = "Radioactive Iodine Treatment", match = NA_character_,
                         note = "No matching SHA claims line item identified (searched for 'Iodine', 'Radioactive', 'I-131', 'RAI' - no hits)."))),

  list(ref = "INTERV-NCD-PRG-2026-04-0018", intervention = "Chemotherapy Administration Costs",
       rows = list(list(service = "Chemotherapy administration", match = "Chemotherapy administration",
                         note = "Direct match. Distinct from 'Chemotherapy medicines' (drug dispensing, 48,027 unique patients) which is a different SHA claims line and NOT included here."))),

  list(ref = "INTERV-NCD-PRG-2026-04-0019", intervention = "Nuclear Medicine and Imaging Costs",
       rows = list(list(service = "Nuclear Medicine and Imaging", match = c("PET SCAN", "PSMA PET SCAN", "Bone scan"),
                         note = "No single 'Nuclear Medicine' SHA claims line exists; proxy = sum of PET SCAN + PSMA PET SCAN + Bone scan, the only nuclear-medicine imaging modalities identifiable in claims data. Needs SME confirmation of scope (e.g. thyroid/renal scans, if billed, are not separately identifiable)."))),

  list(ref = "INTERV-NCD-PRG-2026-04-0027", intervention = "Sickle Cell Disease - Red Cell Exchange",
       rows = list(list(service = "Automated Red Cell Exchange", match = "Red cell exchange", note = "Direct match.")))
)

# -----------------------------------------------------------------------------
# 3. BUILD PER-SERVICE TABLE
# -----------------------------------------------------------------------------

build_row <- function(ref, intervention, service, match, note) {
  if (length(match) == 1 && is.na(match)) {
    return(tibble(
      `Ref No` = ref, `Intervention Name` = intervention, Service = service,
      `Matched SHA Claims Line(s)` = NA_character_,
      `Claims Window` = NA_character_,
      `Overall Target Population` = NA_real_,
      Notes = note
    ))
  }
  matched <- map_dfr(match, lookup_service)
  overall <- sum(matched$Unique.patients, na.rm = TRUE)
  window <- matched %>%
    filter(!is.na(First.month)) %>%
    summarise(lo = min(First.month), hi = max(Last.month)) %>%
    mutate(lbl = paste(lo, "-", hi)) %>%
    pull(lbl)
  tibble(
    `Ref No` = ref, `Intervention Name` = intervention, Service = service,
    `Matched SHA Claims Line(s)` = paste(match, collapse = "; "),
    `Claims Window` = ifelse(length(window) == 0, NA_character_, window),
    `Overall Target Population` = overall,
    Notes = note
  )
}

service_table <- map_dfr(CATEGORIES, function(cat) {
  map_dfr(cat$rows, function(r) build_row(cat$ref, cat$intervention, r$service, r$match, r$note))
}) %>%
  mutate(
    `Average Target Population (/4 yrs)` = round(`Overall Target Population` / length(YEARS), 1)
  )

for (y in YEARS) {
  service_table[[paste0("Year_", y, "_Target_Population")]] <-
    service_table$`Average Target Population (/4 yrs)`

}

cat("\n=== Per-service target population table ===\n")
print(as.data.frame(service_table[, c("Ref No", "Service", "Matched SHA Claims Line(s)",
                                       "Overall Target Population", "Average Target Population (/4 yrs)")]))

# -----------------------------------------------------------------------------
# 4. CATEGORY-LEVEL SUMMARY (one row per Ref No)
# -----------------------------------------------------------------------------
# For categories whose rows share the same underlying claims line (flagged in
# Notes - Brachytherapy subtypes, 3DCRT/IMRT/VMAT, SBRT/SRS), the category
# total is the DISTINCT underlying claims-line total, not a sum of the rows
# (which would double count). For categories with independent claims lines
# (e.g. Flow Cytometry/Tumour Markers/FNA; Guided/Non-guided Biopsy) the rows
# are summed.

category_summary <- map_dfr(CATEGORIES, function(cat) {
  matches <- unique(unlist(lapply(cat$rows, function(r) if (length(r$match) == 1 && is.na(r$match)) NA else r$match)))
  matches <- matches[!is.na(matches)]
  if (length(matches) == 0) {
    overall <- NA_real_
  } else {
    overall <- map_dfr(matches, lookup_service) %>% pull(Unique.patients) %>% sum(na.rm = TRUE)
  }
  tibble(
    `Ref No` = cat$ref,
    `Intervention Name` = cat$intervention,
    `Distinct SHA Claims Lines Used` = paste(matches, collapse = "; "),
    `Overall Target Population (4-yr window)` = overall,
    `Average Target Population per Year` = round(overall / length(YEARS), 1)
  )
})

cat("\n=== Category-level summary (one row per Ref No, de-duplicated) ===\n")
print(as.data.frame(category_summary))

# -----------------------------------------------------------------------------
# 4b. LITERATURE / EPIDEMIOLOGICAL BENCHMARKS (GLOBOCAN, IHME/GBD, WHO, IAEA)
# -----------------------------------------------------------------------------
# Independent, non-claims estimates of the true underlying target population,
# used to sanity-check the SHA claims figures above (which only reflect ~22
# months of a still-maturing insurance scheme and are expected to
# undercount true need). Sourced via literature search (GLOBOCAN 2022 IARC
# Kenya Fact Sheet; IHME GBD Kenya subnational extract already in this repo,
# GBD.rds; IAEA/Lancet Oncology Commission radiotherapy-need benchmark; IAEA
# "Radiotherapy resources in Africa" 2021 Kenya capacity analysis; Kenya MOH
# National Cancer Control Program regional-centre chemotherapy data, PLOS
# Glob Public Health 2023; Kenya MOH sickle cell birth-prevalence statements).
# All figures below are ANNUAL unless stated otherwise.

# GBD Kenya sickle cell disorders, 2023 (pulled locally from GBD.rds)
gbd_scd <- {
  library(data.table)
  g <- readRDS("GBD.rds"); setDT(g)
  list(
    incidence_2023 = round(g[location_name == "Kenya" & cause_name == "Sickle cell disorders" &
                                sex_name == "Both" & age_name == "All ages" & metric_name == "Number" &
                                measure_name == "Incidence" & year == 2023, mean(val)]),
    prevalence_2023 = round(g[location_name == "Kenya" & cause_name == "Sickle cell disorders" &
                                 sex_name == "Both" & age_name == "All ages" & metric_name == "Number" &
                                 measure_name == "Prevalence" & year == 2023, mean(val)])
  )
}

literature_benchmarks <- tribble(
  ~`Ref No`, ~`Intervention Name`, ~`Literature Benchmark (annual, approx.)`, ~`Source`, ~Caveat,

  "INTERV-NRFH-2026-04-0014", "Oncology - CyberKnife / SBRT Planning",
  "No technique-specific Kenya benchmark found",
  "n/a",
  "Falls within the general radiotherapy-need ceiling (~22,363-26,836/yr, see NCD-PRG-2026-04-0013/0014 below); no published split for stereotactic technique specifically.",

  "INTERV-NRFH-2026-04-0015", "Oncology - Brachytherapy Sessions",
  "~5,845 (proxy: new cervical cancer cases/yr)",
  "GLOBOCAN 2022 IARC Kenya Fact Sheet",
  "Brachytherapy is a standard boost for cervical cancer radiotherapy; used as an upper-bound proxy since brachytherapy also treats some other sites. Not a direct 'sessions needed' estimate.",

  "INTERV-NRFH-2026-04-0016", "Oncology - Chemo Port Insertion",
  "No Kenya-specific benchmark found",
  "n/a",
  "Bounded above by the chemotherapy patient volume proxy (~10,550/yr treated at regional cancer centres, see NCD-PRG-2026-04-0018); no published % of chemo patients receiving a port.",

  "INTERV-NRFH-2026-04-0018", "Oncology Diagnostics - Non-Guided Biopsy",
  "~44,726 (proxy ceiling: all new cancer cases/yr)",
  "GLOBOCAN 2022 IARC Kenya Fact Sheet",
  "Most cancer diagnoses require some form of biopsy; this is a national ceiling across all biopsy types combined (guided + non-guided), not specific to either sub-category.",

  "INTERV-NRFH-2026-04-0019", "Oncology Diagnostics - Flow Cytometry, Tumour Markers, FNA Cytology",
  "Flow cytometry proxy: ~1,729/yr (leukaemia new cases); Tumour markers/FNA proxy: ~44,726/yr (all cancer sites)",
  "GLOBOCAN 2022 IARC Kenya Fact Sheet",
  "Flow cytometry is primarily indicated for haematological malignancies; tumour markers/FNA apply more broadly across solid tumours, so the all-sites figure is a loose ceiling, not a tight estimate.",

  "INTERV-NCD-PRG-2026-04-0013", "Radiotherapy - 3D Conformal Radiotherapy (3DCRT) Treatment Package",
  "~22,363-26,836/yr (50-60% of all new cancer cases)",
  "IAEA/Lancet Oncology Commission global RT-need benchmark applied to GLOBOCAN 2022 Kenya incidence (44,726/yr)",
  "Global benchmark, not Kenya-specific, and not split by delivery technique (3DCRT vs IMRT/VMAT/SBRT share this same ceiling - see IAEA Kenya capacity note below).",

  "INTERV-NCD-PRG-2026-04-0014", "Radiotherapy - IMRT/VMAT Treatment Package",
  "~22,363-26,836/yr (50-60% of all new cancer cases)",
  "IAEA/Lancet Oncology Commission global RT-need benchmark applied to GLOBOCAN 2022 Kenya incidence",
  "Same overall radiotherapy-need ceiling as 3DCRT above - no Kenya literature splits demand by technique.",

  "INTERV-NCD-PRG-2026-04-0015", "Radiotherapy - SBRT/SBRS/IGRT Treatment Package",
  "No technique-specific Kenya benchmark found",
  "n/a",
  "Falls within the same general radiotherapy-need ceiling above; IAEA Kenya capacity analysis (2021, using 2020 data) found only 13 megavoltage units nationally against ~51,905 cancer cases that year, with a projected need of 99 units for 77,894 cases by 2030 - i.e. true unmet need for ALL radiotherapy techniques (including SBRT) is far larger than SHA-claims-observed volumes.",

  "INTERV-NCD-PRG-2026-04-0016", "Brachytherapy - Intracavitary, Interstitial and Unsealed",
  "~5,845 (proxy: new cervical cancer cases/yr)",
  "GLOBOCAN 2022 IARC Kenya Fact Sheet",
  "Same cervical-cancer proxy as INTERV-NRFH-2026-04-0015 above (these two Ref Nos reference the same underlying clinical service).",

  "INTERV-NCD-PRG-2026-04-0017", "Radioactive Iodine Treatment",
  "No patient-volume figure found",
  "n/a",
  "Literature confirms Kenya nuclear medicine capacity is real but nascent and concentrated in 1-2 centres (Aga Khan Univ. Hospital Nairobi PET/CT since 2018; KUTRRH Integrated Molecular Imaging Centre since 2021) - no published national treatment-volume figure exists for I-131 specifically.",

  "INTERV-NCD-PRG-2026-04-0018", "Chemotherapy Administration Costs",
  "~10,550/yr treated at regional cancer centres (2021 data); true national figure higher",
  "Kenya MOH National Cancer Control Program regional-centre decentralization study, PLOS Global Public Health (pgph.0002402), 2021 data published 2023",
  "Regional cancer centres ONLY - excludes Kenyatta National Hospital, KUTRRH, Moi Teaching & Referral Hospital and the private sector, so this materially understates true national chemotherapy volume.",

  "INTERV-NCD-PRG-2026-04-0019", "Nuclear Medicine and Imaging Costs",
  "No patient-volume figure found",
  "n/a",
  "Same capacity-only evidence as Radioactive Iodine above (PET/CT since 2018 AKUH; KUTRRH IMIC since 2021 with 2 PET-CT + SPECT-CT + cyclotron) - no published national utilization volume.",

  "INTERV-NCD-PRG-2026-04-0027", "Sickle Cell Disease - Red Cell Exchange",
  paste0("Birth prevalence ~14,000/yr (Kenya MOH); IHME GBD Kenya 2023: incidence ~", gbd_scd$incidence_2023,
         "/yr, prevalence (all ages living with SCD) ~", gbd_scd$prevalence_2023,
         "; red cell exchange candidate subset: no published figure"),
  "Kenya MOH public statements (2025-26 reporting); IHME Global Burden of Disease, Kenya subnational extract (GBD.rds, local); no source found for the exchange-candidate subset",
  "The MOH ~14,000/yr birth-prevalence figure and the independently-computed IHME incidence figure (~15,854/yr) triangulate reasonably well. However, the '~4,000 nationally' red-cell-exchange-candidate figure used in this project's existing INTERV-NCD-PRG-2026-04-0027 script is an UNVERIFIED assumption - no literature source was found supporting or refining it."
)

cat("\n=== Literature/epidemiological benchmarks ===\n")
print(as.data.frame(literature_benchmarks[, c("Ref No", "Literature Benchmark (annual, approx.)", "Source")]))

# -----------------------------------------------------------------------------
# 4c. PLAUSIBLE (BURDEN-ADJUSTED) TARGET POPULATION
# -----------------------------------------------------------------------------
# The claims-based "Overall Target Population" in section 3 almost certainly
# UNDERSTATES true burden: SHA/SHIF has <2 years of claims history and Kenya's
# oncology/radiotherapy treatment CAPACITY (13 megavoltage units nationally,
# IAEA 2021) is far below epidemiological need, so claims cannot exceed what
# capacity can deliver. This section derives a single defensible "plausible"
# annual target population per category by ANCHORING TOTAL VOLUME to the
# literature ceiling from section 4b, while PRESERVING THE CLAIMS-OBSERVED MIX
# across sub-services/techniques (the best available real-world signal of how
# demand splits across techniques, even though its absolute level is
# capacity-suppressed). Where no literature ceiling exists (Radioactive
# Iodine, Nuclear Medicine), no plausible estimate is derived - the claims
# figure is retained as a floor and a data-gap flag is set, rather than
# inventing an unsupported number. All formulas and source constants are
# shown explicitly below so every figure is traceable and can be challenged /
# revised as better Kenya-specific evidence becomes available.

# ---- Literature constants (see section 4b for citations) --------------------
LIT <- list(
  globocan_all_sites   = 44726,   # GLOBOCAN 2022 IARC Kenya - all-site new cancer cases/yr
  globocan_cervix      = 5845,    # GLOBOCAN 2022 - cervical cancer new cases/yr
  globocan_leukaemia   = 1729,    # GLOBOCAN 2022 - leukaemia new cases/yr
  rt_need_share_lo     = 0.50,    # IAEA/Lancet Oncology Commission benchmark
  rt_need_share_hi     = 0.60,
  chemo_treated_share  = 10550/15275  # Kenya MOH regional-centre study: share of TREATED patients who received chemo
)
LIT$rt_need_mid <- LIT$globocan_all_sites * mean(c(LIT$rt_need_share_lo, LIT$rt_need_share_hi))
LIT$chemo_need_ceiling <- round(LIT$globocan_all_sites * LIT$chemo_treated_share)

# ---- Claims-observed volumes used to build technique/service mixes ----------
claims_rt_generic   <- lookup_service("Radiotherapy")$Unique.patients
claims_sbrt         <- lookup_service("SBRT/SBRS")$Unique.patients
claims_brachy       <- lookup_service("Brachytherapy")$Unique.patients
claims_chemo_admin  <- lookup_service("Chemotherapy administration")$Unique.patients
claims_chemoport    <- lookup_service("Chemo port insertion")$Unique.patients
claims_guided       <- category_summary %>% filter(`Ref No` == "INTERV-NRFH-2026-04-0018") %>%
  pull(`Overall Target Population (4-yr window)`)  # combined guided+non-guided; split below
guided_rows   <- service_table %>% filter(`Ref No` == "INTERV-NRFH-2026-04-0018" & Service == "Guided Biopsy")
nonguided_rows<- service_table %>% filter(`Ref No` == "INTERV-NRFH-2026-04-0018" & Service == "Non-guided Biopsy")
claims_guided_n    <- guided_rows$`Overall Target Population`
claims_nonguided_n <- nonguided_rows$`Overall Target Population`

# Radiotherapy technique mix (generic RT + SBRT/SBRS + Brachytherapy), scaled to literature ceiling
rt_related_claims_total <- sum(claims_rt_generic, claims_sbrt, claims_brachy, na.rm = TRUE)
rt_scale <- LIT$rt_need_mid / rt_related_claims_total
plausible_rt_generic <- round(claims_rt_generic * rt_scale)
plausible_sbrt       <- round(claims_sbrt * rt_scale)
plausible_brachy     <- round(claims_brachy * rt_scale)

# Biopsy mix (guided vs non-guided), scaled to all-site cancer incidence ceiling
biopsy_total_claims <- claims_guided_n + claims_nonguided_n
plausible_guided_biopsy    <- round(LIT$globocan_all_sites * claims_guided_n / biopsy_total_claims)
plausible_nonguided_biopsy <- round(LIT$globocan_all_sites * claims_nonguided_n / biopsy_total_claims)

# Chemo port insertion: claims-observed ratio to chemo administration, applied to the chemo need ceiling
chemoport_ratio <- claims_chemoport / claims_chemo_admin
plausible_chemoport <- round(LIT$chemo_need_ceiling * chemoport_ratio)

plausible_target <- tribble(
  ~`Ref No`, ~`Plausible Target Population (annual)`, ~`Derivation Formula`, ~`Confidence`,

  "INTERV-NRFH-2026-04-0014", plausible_sbrt,
  "Claims SBRT/SBRS share of RT-related claims x literature RT-need ceiling",
  "Medium - shares CyberKnife/SBRT Planning's estimate with NCD-PRG-2026-04-0015's SBRT row (same underlying technique)",

  "INTERV-NRFH-2026-04-0015", plausible_brachy,
  "Claims Brachytherapy share of RT-related claims x literature RT-need ceiling",
  "Medium - technique-level split (Unsealed/Intracavitary/Interstitial) not resolvable from claims data",

  "INTERV-NRFH-2026-04-0016", plausible_chemoport,
  "Claims Chemoport:ChemoAdmin ratio x literature-anchored chemotherapy-need ceiling",
  "Medium - assumes the claims-observed port-insertion rate per chemo patient is a reasonable clinical constant",

  "INTERV-NRFH-2026-04-0018", plausible_nonguided_biopsy + plausible_guided_biopsy,
  "Claims guided:non-guided mix applied to GLOBOCAN all-site cancer incidence (sum of the two sub-rows below)",
  "Medium - see per-technique split in the tab",

  "INTERV-NRFH-2026-04-0019", NA_real_,
  "See per-service rows in tab (Flow Cytometry anchored to leukaemia incidence; Tumour Markers/FNA use claims figure - no defensible site-specific ceiling identified)",
  "Low/Mixed - only Flow Cytometry has a literature anchor",

  "INTERV-NCD-PRG-2026-04-0013", plausible_rt_generic,
  "Claims generic-Radiotherapy share of RT-related claims x literature RT-need ceiling",
  "Medium - SHA claims do not separately code 3DCRT vs IMRT/VMAT, so this figure is shared with NCD-PRG-2026-04-0014 (do not sum)",

  "INTERV-NCD-PRG-2026-04-0014", plausible_rt_generic,
  "Same derivation as NCD-PRG-2026-04-0013 (shared claims line - not separately resolvable)",
  "Medium - shared with 0013, do not sum",

  "INTERV-NCD-PRG-2026-04-0015", plausible_sbrt,
  "Claims SBRT/SBRS share of RT-related claims x literature RT-need ceiling",
  "Medium - IGRT not separately resolvable; shares figure with NRFH-2026-04-0014",

  "INTERV-NCD-PRG-2026-04-0016", plausible_brachy,
  "Same derivation as NRFH-2026-04-0015 (shared claims line - not separately resolvable)",
  "Medium - shared with NRFH-2026-04-0015, do not sum",

  "INTERV-NCD-PRG-2026-04-0017", NA_real_,
  "No literature ceiling identified (no Kenya thyroid-cancer/hyperthyroidism I-131 volume published) - insufficient basis to derive a plausible number",
  "Data gap - claims floor (0) is the only available figure; recommend primary data collection",

  "INTERV-NCD-PRG-2026-04-0018", LIT$chemo_need_ceiling,
  "Kenya MOH regional-centre chemo-treated share (69.1%) applied to GLOBOCAN all-site cancer incidence",
  "Medium-High - empirically grounded % from a real Kenya study, applied to national incidence",

  "INTERV-NCD-PRG-2026-04-0019", NA_real_,
  "No literature ceiling identified (no Kenya nuclear-medicine utilisation volume published) - insufficient basis to derive a plausible number",
  "Data gap - claims floor (PET+PSMA-PET+Bone scan = 19,615) is the only available figure; recommend primary data collection",

  "INTERV-NCD-PRG-2026-04-0027", 4000,
  "Existing project working assumption retained (~4,000 nationally) - NOT independently derivable from literature; GBD Kenya prevalence (248,714) and MOH birth-prevalence (~14,000/yr) describe the much larger total sickle cell disease population, not the red-cell-exchange-eligible subset",
  "Unverified - flagged, not changed; no published source confirms or refines this figure (see Literature_Benchmarks tab)"
)

cat("\n=== Plausible (burden-adjusted) target population ===\n")
print(as.data.frame(plausible_target))

plausible_target <- plausible_target %>%
  mutate(
    `Plausible Overall (4-yr, x4)` = round(`Plausible Target Population (annual)` * length(YEARS)),
  )

# ---- Per-service plausible figures, for the per-Ref-No tabs -----------------
plausible_service <- tribble(
  ~`Ref No`, ~Service, ~`Plausible Target Population (annual)`,
  "INTERV-NRFH-2026-04-0014", "CyberKnife / SBRT Planning", plausible_sbrt,
  "INTERV-NRFH-2026-04-0015", "Unsealed Brachytherapy", plausible_brachy,
  "INTERV-NRFH-2026-04-0015", "Sealed Brachytherapy - Intracavitary", plausible_brachy,
  "INTERV-NRFH-2026-04-0015", "Sealed Brachytherapy - Interstitial", plausible_brachy,
  "INTERV-NRFH-2026-04-0016", "Chemoport Insertion", plausible_chemoport,
  "INTERV-NRFH-2026-04-0018", "Non-guided Biopsy", plausible_nonguided_biopsy,
  "INTERV-NRFH-2026-04-0018", "Guided Biopsy", plausible_guided_biopsy,
  "INTERV-NRFH-2026-04-0019", "Flow Cytometry", LIT$globocan_leukaemia,
  "INTERV-NRFH-2026-04-0019", "Tumour Markers", NA_real_,
  "INTERV-NRFH-2026-04-0019", "FNA Cytology", NA_real_,
  "INTERV-NCD-PRG-2026-04-0013", "Radiotherapy 3DCRT", plausible_rt_generic,
  "INTERV-NCD-PRG-2026-04-0014", "IMRT", plausible_rt_generic,
  "INTERV-NCD-PRG-2026-04-0014", "VMAT", plausible_rt_generic,
  "INTERV-NCD-PRG-2026-04-0015", "SBRT", plausible_sbrt,
  "INTERV-NCD-PRG-2026-04-0015", "SRS", plausible_sbrt,
  "INTERV-NCD-PRG-2026-04-0015", "IGRT", NA_real_,
  "INTERV-NCD-PRG-2026-04-0016", "Unsealed Brachytherapy", plausible_brachy,
  "INTERV-NCD-PRG-2026-04-0016", "Sealed Brachytherapy - Intracavitary", plausible_brachy,
  "INTERV-NCD-PRG-2026-04-0016", "Sealed Brachytherapy - Interstitial", plausible_brachy,
  "INTERV-NCD-PRG-2026-04-0017", "Radioactive Iodine Treatment", NA_real_,
  "INTERV-NCD-PRG-2026-04-0018", "Chemotherapy administration", LIT$chemo_need_ceiling,
  "INTERV-NCD-PRG-2026-04-0019", "Nuclear Medicine and Imaging", NA_real_,
  "INTERV-NCD-PRG-2026-04-0027", "Automated Red Cell Exchange", 4000
)

service_table <- service_table %>%
  left_join(plausible_service, by = c("Ref No", "Service")) %>%
  dplyr::select(
    `Ref No`, `Intervention Name`, Service, `Matched SHA Claims Line(s)`, `Claims Window`,
    `Overall Target Population`, `Average Target Population (/4 yrs)`,
    `Plausible Target Population (annual)`,
    starts_with("Year_"), Notes
  )

# -----------------------------------------------------------------------------
# 5. EXPORT TO EXCEL - ONE TAB PER Ref No + SUMMARY + METHODOLOGY NOTES
# -----------------------------------------------------------------------------

wb <- createWorkbook()

header_style <- createStyle(
  fgFill = "#1A3C5E", fontColour = "#FFFFFF", textDecoration = "bold",
  halign = "center", valign = "center", wrapText = TRUE,
  fontSize = 11, fontName = "Calibri"
)

write_sheet <- function(wb, sheet_name, df) {
  addWorksheet(wb, sheet_name, gridLines = FALSE)
  writeDataTable(wb, sheet_name, as.data.frame(df), tableStyle = "TableStyleMedium2",
                 headerStyle = header_style, withFilter = TRUE, bandedRows = TRUE)
  setColWidths(wb, sheet_name, cols = seq_along(names(df)), widths = "auto")
  freezePane(wb, sheet_name, firstRow = TRUE)
}

# Summary tab first (claims-based figures + literature cross-check + plausible burden-adjusted estimate)
summary_with_lit <- category_summary %>%
  left_join(
    literature_benchmarks %>%
      dplyr::select(`Ref No`, `Literature Benchmark (annual, approx.)`, `Source`) %>%
      rename(`Literature Benchmark Source` = Source),
    by = "Ref No"
  ) %>%
  left_join(
    plausible_target %>%
      dplyr::select(`Ref No`, `Plausible Target Population (annual)`,
                     `Plausible Overall (4-yr, x4)`, `Derivation Formula`, Confidence),
    by = "Ref No"
  )
write_sheet(wb, "Summary", summary_with_lit)

# Full literature benchmarks detail tab
write_sheet(wb, "Literature_Benchmarks", literature_benchmarks)

# Full plausible (burden-adjusted) target population detail tab
write_sheet(wb, "Plausible_Target_Population", plausible_target)

# One tab per Ref No
short_name <- function(ref) {
  s <- gsub("INTERV-", "", ref)
  substr(s, 1, 28)
}

for (cat in CATEGORIES) {
  tab_df <- service_table %>% filter(`Ref No` == cat$ref) %>%
    dplyr::select(-`Ref No`)
  write_sheet(wb, short_name(cat$ref), tab_df)
}

# Methodology / notes tab
methodology <- tibble(
  Parameter = c(
    "Data Source (claims)", "Target Population Definition", "Claims Window",
    "4-Year Averaging Method", "Key Caveat", "Categories With No Matching Claims Line",
    "Categories Sharing an Underlying Claims Line",
    "Literature/Epidemiological Cross-Check", "Literature Data Sources",
    "How To Read The Literature Gap",
    "Plausible (Burden-Adjusted) Target Population", "Plausible Estimate Method",
    "Plausible Estimate Data Gaps", "Date Generated"
  ),
  Value = c(
    "Interventions all.xlsx, sheet 'I1 All interventions' (SHA/SHIF claims extract)",
    "Unique.patients = the summary number of unique patients claiming that SHA benefit line item over the extract's activity window",
    "Mostly Oct 2024 - Jul 2026 (~22 months); varies by line item, see 'Claims Window' column on each tab",
    "Average Target Population = Overall Target Population / 4, spread evenly across the project's standard 2022-2025 reporting window",
    "SHA/SHIF claims only exist from late 2024 onward - there is no actual 4-year claims history for these line items. 'Overall' is the observed cumulative summary count from the available claims window, not a real 4-year total; the /4 average is an even split, not an annual trend.",
    "Radioactive Iodine Treatment (INTERV-NCD-PRG-2026-04-0017) - no match found",
    "Brachytherapy subtypes (INTERV-NRFH-2026-04-0015 and INTERV-NCD-PRG-2026-04-0016 share one 'Brachytherapy' claims line); 3DCRT/IMRT/VMAT (INTERV-NCD-PRG-2026-04-0013/0014 share one generic 'Radiotherapy' claims line); SBRT/SRS (within INTERV-NCD-PRG-2026-04-0015 share one 'SBRT/SBRS' claims line)",
    "See 'Literature_Benchmarks' tab and the 'Literature Benchmark' column on the Summary tab. Independent GLOBOCAN/IHME-GBD/IAEA/WHO/MOH figures are compared against the claims-based target population for each category as a sanity check.",
    "GLOBOCAN 2022 IARC Kenya Fact Sheet (cancer incidence/deaths by site); IHME Global Burden of Disease, Kenya subnational extract (GBD.rds, already in this repo - sickle cell disorders incidence/prevalence); IAEA/Lancet Oncology Commission radiotherapy-need benchmark (50-60% of cancer patients); IAEA 'Radiotherapy resources in Africa' 2021 (Kenya capacity analysis, 2020 data); Kenya MOH National Cancer Control Program regional-centre chemotherapy study, PLOS Global Public Health 2023; Kenya MOH public sickle cell birth-prevalence statements (2025-26)",
    "For every radiotherapy/oncology category, the literature benchmark is far larger than the SHA claims figure (e.g. ~22,000-27,000/yr radiotherapy need vs 422-13,686 observed in claims). This gap is EXPECTED, not an error: it reflects (a) SHIF/SHA is a still-maturing scheme with under 2 years of claims history and incomplete enrolment/uptake, and (b) Kenya's radiotherapy/oncology treatment CAPACITY (13 megavoltage units nationally per IAEA 2021) is far below true epidemiological need, so claims cannot exceed what capacity can actually deliver. Treat the literature figures as the aspirational/epidemiological ceiling and the claims figures as the current realised-utilisation floor.",
    "See 'Plausible_Target_Population' tab and the 'Plausible Target Population' column on the Summary and per-Ref-No tabs. This is a single defensible burden-adjusted annual estimate per category, intended to correct for the claims data's understatement of true target population.",
    "Total volume is anchored to the literature ceiling (section above) while the CLAIMS-OBSERVED MIX across sub-services/techniques is preserved (e.g. the claims-observed split between generic Radiotherapy / SBRT-SBRS / Brachytherapy, or between guided/non-guided biopsy) - this scales up the realistic technique mix to the epidemiologically plausible total, rather than assuming an even split. See 'Derivation Formula' column for the exact calculation per category.",
    "Radioactive Iodine Treatment and Nuclear Medicine and Imaging Costs have NO plausible estimate - no Kenya-specific literature volume was found for either, so inventing a number was avoided; the claims figure (0 and 19,615 respectively) is the only available figure, flagged as a data gap requiring primary data collection (e.g. a national nuclear medicine registry or specialist working group). The Sickle Cell Red Cell Exchange 'plausible' figure (~4,000) is the project's PRE-EXISTING working assumption, retained unchanged because no literature source was found to confirm or revise it - it remains unverified.",
    format(Sys.Date(), "%d %B %Y")
  )
)
write_sheet(wb, "Methodology_Notes", methodology)

OUTPUT_FILE <- file.path("Outputs", paste0("Oncology_Radiotherapy_SickleCell_Target_Population_",
                                            format(Sys.Date(), "%Y%m%d"), ".xlsx"))
if (!dir.exists("Outputs")) dir.create("Outputs")
saveWorkbook(wb, OUTPUT_FILE, overwrite = TRUE)
cat("\nSaved:", normalizePath(OUTPUT_FILE), "\n")
