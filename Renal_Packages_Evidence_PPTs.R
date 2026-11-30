# =============================================================================
# Data-only evidence PowerPoint per Renal-category intervention, matching the
# same template used for the 5 Maternal packages (see R/09_intervention_ppt.R
# and Maternal_Packages_Evidence_PPTs.R). Figures are from
# Outputs/AKI_CKD_Master_Consolidated_Report_20260813.xlsx (Executive_Summary,
# Age_Band_All) and the regenerated per-intervention maps in
# Outputs/Plots/Renal_By_Intervention/. Method 1b (Level 4-6 weighted) DALYs
# are used throughout for consistency with the maternal decks; the underlying
# workbook also has Unadjusted/M1/M2/M3/M5/KHIS-Aggregate for comparison.
#
# NOTE ON COVERAGE: two additional standalone scripts exist in this project
# (run_CKD_INTERV-2025-11-04-0002.R - "abo_incompatible" cascade, and
# run_CKD_INTERV-2026-03-23-0005.R - a second "transplant_all" cascade) that
# were NOT part of the consolidated report and have not been run to
# completion (blocked by the master_aki_ckd.R pipeline issue reported
# earlier). They are not covered here.
# =============================================================================

source(file.path("R", "09_intervention_ppt.R"))
dir.create("Outputs/PPTs", showWarnings = FALSE, recursive = TRUE)

MAP_DIR <- "Outputs/Plots/Renal_By_Intervention"

RENAL_METHODOLOGY_TEXT <- paste(
  "County-level case, death, and DALY estimates use Method 1b (Level 4-6",
  "facility reporting-rate weighting), for consistency with the maternal",
  "evidence decks produced earlier. The underlying consolidated workbook",
  "also reports Unadjusted, Facility, Catchment, Bed-capacity, and MOH 718",
  "reporting-rate methods for comparison."
)

# -----------------------------------------------------------------------------
# 1. Acute Kidney Injury (AKI) Benefit Package | INTERV-2026-03-04-0001
# -----------------------------------------------------------------------------
build_intervention_ppt(
  output_path = "Outputs/PPTs/INTERV-2026-03-04-0001_AKI_Benefit_Package.pptx",
  intervention_name = "Acute Kidney Injury (AKI) Benefit Package",
  intervention_code = "INTERV-2026-03-04-0001",
  context_text = paste(
    "This intervention covers acute kidney injury (ICD-11 GB60), including",
    "acute haemodialysis and acute peritoneal dialysis for both child (under",
    "13 years) and adult patients."
  ),
  methodology_text = RENAL_METHODOLOGY_TEXT,
  summary_table = data.frame(
    Metric = c("Total Cases (2022-2025)", "Total Deaths", "Total DALYs (Method 1b)"),
    Value = c("4,309", "2,809", "220,844"),
    check.names = FALSE
  ),
  demographics_text = paste(
    "Adults account for the majority of cases (3,557 of 4,309, 82.5%) and",
    "DALYs (53,012), but children under 13 years carry a disproportionate",
    "DALY burden per case (754 cases producing 19,122 DALYs - roughly 25.4",
    "DALYs per child case versus 14.9 per adult case), reflecting the",
    "greater years of life lost when AKI affects a child."
  ),
  map_image_path = file.path(MAP_DIR, "AKI_Benefit_Package/02_Prevalence_DALYs_Maps.png"),
  data_source_text = STANDARD_DATA_SOURCE_TEXT
)

# -----------------------------------------------------------------------------
# 2. Updating SHA Input in CKD Treatments and Management | INTERV-2025-12-15-0001
# -----------------------------------------------------------------------------
build_intervention_ppt(
  output_path = "Outputs/PPTs/INTERV-2025-12-15-0001_CKD_SHA_Input_Update.pptx",
  intervention_name = "Updating SHA Input in Chronic Kidney Disease Treatments and Management",
  intervention_code = "INTERV-2025-12-15-0001",
  context_text = paste(
    "This intervention covers advanced chronic kidney disease (ICD-11 GB61 /",
    "QB63.0), including chronic haemodialysis and chronic peritoneal",
    "dialysis for both child and adult patients."
  ),
  methodology_text = RENAL_METHODOLOGY_TEXT,
  summary_table = data.frame(
    Metric = c("Total Cases (2022-2025)", "Total Deaths", "Total DALYs (Method 1b)"),
    Value = c("3,623", "1,069", "80,908"),
    check.names = FALSE
  ),
  demographics_text = paste(
    "Adults account for 98.8% of cases (3,579 of 3,623) and 76.4% of DALYs",
    "(24,095 of 31,529 among cases with a known age band); children under 13",
    "years, though a small share of cases (53), carry a disproportionately",
    "high 1,504 DALYs, again reflecting greater years of life lost per",
    "paediatric case."
  ),
  map_image_path = file.path(MAP_DIR, "CKD_SHA_Input_Update/02_Prevalence_DALYs_Maps.png"),
  data_source_text = STANDARD_DATA_SOURCE_TEXT
)

# -----------------------------------------------------------------------------
# 3. Renal - Haemodialysis Tariff | INTERV-NRFH-2026-04-0007
# -----------------------------------------------------------------------------
build_intervention_ppt(
  output_path = "Outputs/PPTs/INTERV-NRFH-2026-04-0007_Haemodialysis_Tariff.pptx",
  intervention_name = "Renal - Haemodialysis Tariff",
  intervention_code = "INTERV-NRFH-2026-04-0007",
  context_text = paste(
    "This intervention covers the haemodialysis cascade specifically:",
    "chronic haemodialysis maintenance and start-of-treatment sessions, for",
    "both child (under 13 years) and adult patients."
  ),
  methodology_text = RENAL_METHODOLOGY_TEXT,
  summary_table = data.frame(
    Metric = c("Total Cases (2022-2025)", "Total Deaths", "Total DALYs (Method 1b)"),
    Value = c("9", "0", "13"),
    check.names = FALSE
  ),
  demographics_text = paste(
    "All 9 identified cases are adults. Case volume identified specifically",
    "under the haemodialysis-only cascade filter is small relative to the",
    "broader CKD management intervention above, which captures a wider set",
    "of advanced-CKD ICD-11 codes rather than haemodialysis-coded records",
    "alone."
  ),
  map_image_path = file.path(MAP_DIR, "Haemodialysis_Tariff/02_Prevalence_DALYs_Maps.png"),
  data_source_text = STANDARD_DATA_SOURCE_TEXT
)

# -----------------------------------------------------------------------------
# 4. Renal - Peritoneal Dialysis (PD) | INTERV-NRFH-2026-04-0008
# -----------------------------------------------------------------------------
build_intervention_ppt(
  output_path = "Outputs/PPTs/INTERV-NRFH-2026-04-0008_Peritoneal_Dialysis.pptx",
  intervention_name = "Renal - Peritoneal Dialysis (PD)",
  intervention_code = "INTERV-NRFH-2026-04-0008",
  context_text = paste(
    "This intervention covers chronic peritoneal dialysis maintenance and",
    "start-of-treatment sessions, for both child and adult patients."
  ),
  methodology_text = RENAL_METHODOLOGY_TEXT,
  summary_table = data.frame(
    Metric = c("Total Cases (2022-2025)", "Total Deaths", "Total DALYs"),
    Value = c("0", "0", "0"),
    check.names = FALSE
  ),
  demographics_text = paste(
    "No modality-specific peritoneal dialysis records were identified in the",
    "DHIS2 M&M tracker for 2022-2025, despite a dedicated cascade filter",
    "existing for this modality. This may reflect low peritoneal dialysis",
    "utilisation relative to haemodialysis in Kenya, incomplete", "modality-level",
    "coding in the tracker, or both - it should not be read as zero", "underlying",
    "clinical need."
  ),
  map_image_path = file.path(MAP_DIR, "Peritoneal_Dialysis/02_Prevalence_DALYs_Maps.png"),
  data_source_text = STANDARD_DATA_SOURCE_TEXT
)

# -----------------------------------------------------------------------------
# 5. Increase Dialysis Sessions to 3/wk + Medication | INTERV-2025-11-05-0002
# -----------------------------------------------------------------------------
build_intervention_ppt(
  output_path = "Outputs/PPTs/INTERV-2025-11-05-0002_Dialysis_Sessions_Increase.pptx",
  intervention_name = "Increase Number of Covered Dialysis Sessions to Three Per Week and Provide Medication",
  intervention_code = "INTERV-2025-11-05-0002",
  context_text = paste(
    "This intervention proposes increasing SHA-covered dialysis sessions",
    "from two to three per week, alongside associated medication coverage,",
    "for the haemodialysis patient population."
  ),
  methodology_text = RENAL_METHODOLOGY_TEXT,
  summary_table = data.frame(
    Metric = c("Total Cases (2022-2025)", "Total Deaths", "Total DALYs (Method 1b)"),
    Value = c("9", "0", "13"),
    check.names = FALSE
  ),
  demographics_text = paste(
    "This intervention shares the same haemodialysis cascade definition as",
    "the Haemodialysis Tariff intervention above, and shows the same case,",
    "death, and DALY totals - all 9 identified cases are adults."
  ),
  map_image_path = file.path(MAP_DIR, "Dialysis_Sessions_Increase/02_Prevalence_DALYs_Maps.png"),
  data_source_text = STANDARD_DATA_SOURCE_TEXT
)

# -----------------------------------------------------------------------------
# 6. Transplant Services | INTERV-NRFH-2026-04-0009
# -----------------------------------------------------------------------------
build_intervention_ppt(
  output_path = "Outputs/PPTs/INTERV-NRFH-2026-04-0009_Transplant_Services.pptx",
  intervention_name = "Transplant Services",
  intervention_code = "INTERV-NRFH-2026-04-0009",
  context_text = paste(
    "This intervention covers the full kidney transplant cascade: living",
    "and deceased donor evaluation, recipient evaluation and surgery",
    "(including high-mismatch and highly-immunised cases), paediatric",
    "transplant, and donor nephrectomy."
  ),
  methodology_text = RENAL_METHODOLOGY_TEXT,
  summary_table = data.frame(
    Metric = c("Total Cases (2022-2025)", "Total Deaths", "Total DALYs (Method 1b)"),
    Value = c("38", "5", "863"),
    check.names = FALSE
  ),
  demographics_text = paste(
    "Adults account for 86.8% of cases (33 of 38) and 63.3% of DALYs (113 of",
    "178); children under 13 years, while a smaller share of cases (5),",
    "carry 65 DALYs - again disproportionate to their case share, reflecting",
    "greater years of life lost per paediatric transplant-cascade case."
  ),
  map_image_path = file.path(MAP_DIR, "Transplant_Services/02_Prevalence_DALYs_Maps.png"),
  data_source_text = STANDARD_DATA_SOURCE_TEXT
)

# -----------------------------------------------------------------------------
# 7. Drug Allocation: Immunosuppressants | INTERV-2025-11-04-0008
# -----------------------------------------------------------------------------
build_intervention_ppt(
  output_path = "Outputs/PPTs/INTERV-2025-11-04-0008_Immunosuppressant_Drug_Allocation.pptx",
  intervention_name = "Drug Allocation: Immunosuppressants for Renal Transplant Patients",
  intervention_code = "INTERV-2025-11-04-0008",
  context_text = paste(
    "This intervention covers immunosuppressant drug provision for kidney",
    "transplant recipients, using the same transplant-cascade patient",
    "population as Transplant Services above."
  ),
  methodology_text = RENAL_METHODOLOGY_TEXT,
  summary_table = data.frame(
    Metric = c("Total Cases (2022-2025)", "Total Deaths", "Total DALYs (Method 1b)"),
    Value = c("38", "5", "863"),
    check.names = FALSE
  ),
  demographics_text = paste(
    "This intervention shares the same transplant-cascade definition and",
    "patient population as Transplant Services (INTERV-NRFH-2026-04-0009):",
    "adults account for 86.8% of cases and 63.3% of DALYs, with children",
    "under 13 years carrying a disproportionate DALY share relative to case",
    "count."
  ),
  map_image_path = file.path(MAP_DIR, "Immunosuppressant_Drug_Allocation/02_Prevalence_DALYs_Maps.png"),
  data_source_text = STANDARD_DATA_SOURCE_TEXT
)

# -----------------------------------------------------------------------------
# 8. Post-Kidney Transplant Scope | INTERV-SHA-2026-04-0006
# -----------------------------------------------------------------------------
build_intervention_ppt(
  output_path = "Outputs/PPTs/INTERV-SHA-2026-04-0006_Post_Transplant_Scope.pptx",
  intervention_name = "Post-Kidney Transplant Scope",
  intervention_code = "INTERV-SHA-2026-04-0006",
  context_text = paste(
    "This intervention covers post-transplant follow-up care: post-kidney-",
    "transplant follow-up for recipients and post-kidney-donation follow-up",
    "for living donors."
  ),
  methodology_text = RENAL_METHODOLOGY_TEXT,
  summary_table = data.frame(
    Metric = c("Total Cases (2022-2025)", "Total Deaths", "Total DALYs (Method 1b)"),
    Value = c("2", "1", "321"),
    check.names = FALSE
  ),
  demographics_text = paste(
    "Case volume is very small (2 cases identified in the tracker for",
    "2022-2025), split between 2 adult cases (1.14 DALYs) and 1 child death",
    "(62.5 DALYs from that single case) - the DALY total is dominated by",
    "that one paediatric death given the many years of life lost."
  ),
  map_image_path = file.path(MAP_DIR, "Post_Transplant_Scope/02_Prevalence_DALYs_Maps.png"),
  data_source_text = STANDARD_DATA_SOURCE_TEXT
)

cat("\nAll 8 Renal package evidence PPTs generated.\n")
