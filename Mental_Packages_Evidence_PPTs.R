# =============================================================================
# Data-only evidence PowerPoint per Mental-category intervention, matching the
# same template used for Maternal and Renal (see R/09_intervention_ppt.R).
# Figures are absolute Cases/Visits and DALYs (not per-100k rates - see
# Mental_Packages_Cases_DALYs_Maps.R for why the population denominators in
# these source files were not usable). ECT is excluded: no valid output file
# exists for it anywhere in this project (all 3 "Electroconvulsive Therapy"-
# named files actually contain other interventions' data).
# =============================================================================

source(file.path("R", "09_intervention_ppt.R"))
dir.create("Outputs/PPTs", showWarnings = FALSE, recursive = TRUE)

MENTAL_METHODOLOGY_TEXT <- paste(
  "Case and death counts are drawn directly from the DHIS2 M&M tracker",
  "(2022-2025) county summaries. Absolute counts (Cases/Visits and DALYs)",
  "are reported rather than per-100,000 rates: the population denominators",
  "recorded in these specific source files were found to be unreliable",
  "(implausibly small in the LAI files, implausibly large in the Outpatient",
  "Mental Health Benefit file), so rates computed from them would be",
  "misleading rather than corrected."
)

# -----------------------------------------------------------------------------
# 1. Children with Neurodevelopmental Disorders | INTERV-2025-12-11-0015
# -----------------------------------------------------------------------------
build_intervention_ppt(
  output_path = "Outputs/PPTs/INTERV-2025-12-11-0015_Neurodevelopmental_Disorders.pptx",
  intervention_name = "Children with Neurodevelopmental Disorders - Functional Abilities",
  intervention_code = "INTERV-2025-12-11-0015",
  context_text = paste(
    "This intervention covers functional-abilities support for children",
    "with neurodevelopmental disorders: autism spectrum disorder, disorders",
    "of intellectual development, developmental speech/language disorders,",
    "developmental learning disorder, and developmental motor coordination",
    "disorder."
  ),
  methodology_text = MENTAL_METHODOLOGY_TEXT,
  summary_table = data.frame(
    Metric = c("Total Cases (2022-2025)", "Total Deaths", "Total DALYs"),
    Value = c("78", "2", "0.8"),
    check.names = FALSE
  ),
  demographics_text = paste(
    "Autism spectrum disorder accounts for the largest share of identified",
    "cases (52 of 78, 66.7%), followed by disorders of intellectual",
    "development (20 cases, 25.6%). The remaining three conditions",
    "(developmental speech/language, learning, and motor coordination",
    "disorders) together account for fewer than 8% of cases. Case counts",
    "identified in the tracker are small overall, concentrated in Nyeri and",
    "Uasin Gishu counties."
  ),
  map_image_path = "Outputs/Plots/Neurodevelopmental_Disorders/02_Cases_DALYs_Maps.png",
  data_source_text = STANDARD_DATA_SOURCE_TEXT
)

# -----------------------------------------------------------------------------
# 2. Rehabilitation Package for Drug and Substance Abuse (DSA) | INTERV-2026-03-25-0015
# -----------------------------------------------------------------------------
build_intervention_ppt(
  output_path = "Outputs/PPTs/INTERV-2026-03-25-0015_Rehabilitation_DSA.pptx",
  intervention_name = "Rehabilitation Package for Drug and Substance Abuse (DSA)",
  intervention_code = "INTERV-2026-03-25-0015",
  context_text = paste(
    "This intervention covers rehabilitation for substance use disorders",
    "across 18 distinct substance categories, from alcohol and cannabis to",
    "opioids, cocaine, and synthetic cannabinoids."
  ),
  methodology_text = MENTAL_METHODOLOGY_TEXT,
  summary_table = data.frame(
    Metric = c("Total Cases (2022-2025)", "Total Deaths", "Total DALYs"),
    Value = c("13,677", "693", "23,826"),
    check.names = FALSE
  ),
  demographics_text = paste(
    "Alcohol use disorder dominates the caseload (8,370 of 13,677 cases,",
    "61.2%, and 22,309 of 23,826 DALYs, 93.6%), far ahead of unspecified",
    "psychoactive substance use (2,495 cases) and unspecified substance use",
    "(1,301 cases). Cannabis (407 cases), multiple specified substances (588",
    "cases), and opioids (53 cases, but a disproportionate 21.1 DALYs per",
    "case) round out the next tier."
  ),
  map_image_path = "Outputs/Plots/Rehabilitation_DSA/02_Cases_DALYs_Maps.png",
  data_source_text = STANDARD_DATA_SOURCE_TEXT
)

# -----------------------------------------------------------------------------
# 3. Naltrexone Implants | INTERV-2026-03-25-0014
# -----------------------------------------------------------------------------
build_intervention_ppt(
  output_path = "Outputs/PPTs/INTERV-2026-03-25-0014_Naltrexone_Implants.pptx",
  intervention_name = "Naltrexone Implants",
  intervention_code = "INTERV-2026-03-25-0014",
  context_text = paste(
    "This intervention covers naltrexone implant therapy, an alternative",
    "high-cost intervention for opioid and alcohol dependence management,",
    "targeting the same substance-use-disorder population as the DSA",
    "Rehabilitation Package."
  ),
  methodology_text = MENTAL_METHODOLOGY_TEXT,
  summary_table = data.frame(
    Metric = c("Total Cases (2022-2025)", "Total Deaths", "Total DALYs"),
    Value = c("7,914", "398", "13,402"),
    check.names = FALSE
  ),
  demographics_text = paste(
    "This intervention draws on the same underlying substance-use-disorder",
    "tracker records as the DSA Rehabilitation Package (INTERV-2026-03-25-",
    "0015), covering a subset of that same population with 7,914 cases",
    "identified, 58% of the Rehabilitation Package's case count, and a",
    "similar geographic concentration (Baringo and neighbouring counties)."
  ),
  map_image_path = "Outputs/Plots/Naltrexone_Implants/02_Cases_DALYs_Maps.png",
  data_source_text = STANDARD_DATA_SOURCE_TEXT
)

# -----------------------------------------------------------------------------
# 4. Outpatient LAI - 1st Generation Monthly Antipsychotic | INTERV-2026-03-25-0012
# -----------------------------------------------------------------------------
build_intervention_ppt(
  output_path = "Outputs/PPTs/INTERV-2026-03-25-0012_LAI_1st_Generation_Antipsychotic.pptx",
  intervention_name = "Outpatient Long-Acting Injectable (LAI) - 1st Generation Monthly Antipsychotic",
  intervention_code = "INTERV-2026-03-25-0012",
  context_text = paste(
    "This intervention covers first-generation long-acting injectable",
    "antipsychotic medication for outpatients with schizophrenia and other",
    "primary psychotic disorders, including acute and transient psychotic",
    "disorder."
  ),
  methodology_text = MENTAL_METHODOLOGY_TEXT,
  summary_table = data.frame(
    Metric = c("Total Cases (2022-2025)", "Total Deaths", "Total DALYs"),
    Value = c("13,633", "106", "12,380"),
    check.names = FALSE
  ),
  demographics_text = paste(
    "Case volume is substantial (13,633 identified cases) relative to the",
    "small number of deaths (106), consistent with schizophrenia and",
    "related psychotic disorders being predominantly chronic, non-fatal",
    "conditions with a high morbidity (YLD) burden rather than mortality",
    "burden."
  ),
  map_image_path = "Outputs/Plots/LAI_1st_Generation_Antipsychotic/02_Cases_DALYs_Maps.png",
  data_source_text = STANDARD_DATA_SOURCE_TEXT
)

# -----------------------------------------------------------------------------
# 5. Outpatient LAI - 2nd Generation Monthly Antipsychotic | INTERV-2026-03-25-0013
# -----------------------------------------------------------------------------
build_intervention_ppt(
  output_path = "Outputs/PPTs/INTERV-2026-03-25-0013_LAI_2nd_Generation_Antipsychotic.pptx",
  intervention_name = "Outpatient Long-Acting Injectable (LAI) - 2nd Generation Monthly Antipsychotic",
  intervention_code = "INTERV-2026-03-25-0013",
  context_text = paste(
    "This intervention covers second-generation long-acting injectable",
    "antipsychotic medication for outpatients with schizophrenia and other",
    "primary psychotic disorders - the second-generation counterpart to the",
    "1st Generation LAI intervention above."
  ),
  methodology_text = MENTAL_METHODOLOGY_TEXT,
  summary_table = data.frame(
    Metric = c("Total Cases (2022-2025)", "Total Deaths", "Total DALYs"),
    Value = c("6,653", "52", "6,209"),
    check.names = FALSE
  ),
  demographics_text = paste(
    "Case volume (6,653) is roughly half that of the 1st Generation LAI",
    "intervention (13,633), which may reflect lower current second-",
    "generation antipsychotic uptake or coding patterns in the tracker",
    "rather than a smaller eligible population, since both interventions",
    "target the same underlying schizophrenia/psychotic-disorder cohort."
  ),
  map_image_path = "Outputs/Plots/LAI_2nd_Generation_Antipsychotic/02_Cases_DALYs_Maps.png",
  data_source_text = STANDARD_DATA_SOURCE_TEXT
)

# -----------------------------------------------------------------------------
# 6. Outpatient Mental Health Benefit | INTERV-SHA-2026-04-0011
# -----------------------------------------------------------------------------
build_intervention_ppt(
  output_path = "Outputs/PPTs/INTERV-SHA-2026-04-0011_Outpatient_Mental_Health_Benefit.pptx",
  intervention_name = "Outpatient Mental Health Benefit - Counselling, Psychotherapy, Psychiatric Follow-Up Care and Medication Management",
  intervention_code = "INTERV-SHA-2026-04-0011",
  context_text = paste(
    "This intervention covers the full outpatient mental health care",
    "pathway: first visits, psychiatric follow-up, psychotherapy follow-up,",
    "and occupational-therapy (OT) follow-up."
  ),
  methodology_text = MENTAL_METHODOLOGY_TEXT,
  summary_table = data.frame(
    Metric = c("Total Visits (2022-2025)", "Total DALYs"),
    Value = c("1,654,334", "390,812"),
    check.names = FALSE
  ),
  demographics_text = paste(
    "First visits (732,785, 44.3%) and OT follow-up (731,551, 44.2%)",
    "together account for nearly 90% of all outpatient mental health visits,",
    "with psychiatric follow-up (135,939, 8.2%) and psychotherapy follow-up",
    "(54,059, 3.3%) making up the remainder. This suggests the outpatient",
    "mental health workload is concentrated in initial contact and",
    "occupational-therapy-based follow-up rather than psychiatrist-led or",
    "psychotherapy-led follow-up specifically."
  ),
  map_image_path = "Outputs/Plots/Outpatient_Mental_Health_Benefit/02_Cases_DALYs_Maps.png",
  data_source_text = STANDARD_DATA_SOURCE_TEXT
)

cat("\nAll 6 Mental package evidence PPTs generated (ECT excluded).\n")
