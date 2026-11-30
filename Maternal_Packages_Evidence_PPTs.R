# =============================================================================
# Data-only evidence PowerPoint per Maternal-category intervention/package.
# Uses figures already computed and verified earlier this session (Method 1b
# / KHIS-triangulated case counts, existing Excel outputs, existing maps).
# See R/09_intervention_ppt.R for the slide template and layout.
# =============================================================================

source(file.path("R", "09_intervention_ppt.R"))
dir.create("Outputs/PPTs", showWarnings = FALSE, recursive = TRUE)

# -----------------------------------------------------------------------------
# 1. Maternity - Delivery Tariffs (Level 6)  |  INTERV-NRFH-2026-04-0006
# -----------------------------------------------------------------------------
build_intervention_ppt(
  output_path = "Outputs/PPTs/INTERV-NRFH-2026-04-0006_Delivery_Level6.pptx",
  intervention_name = "Maternity - Delivery Tariffs (Level 6)",
  intervention_code = "INTERV-NRFH-2026-04-0006",
  context_text = paste(
    "This intervention covers the delivery tariff applied at Level 6 (tertiary)",
    "facilities, encompassing both spontaneous vaginal delivery (SVD) and",
    "caesarean section (CS), restricted to the six Level 6 facility codes",
    "identified in the DHIS2 facility register."
  ),
  methodology_text = paste(
    "National-level estimates use Method 0 (KHIS Aggregate triangulation)",
    "against the MOH 711 register, the only method applicable here since Level",
    "6 represents a fixed, known set of facilities rather than requiring",
    "extrapolation. County-level delivery-type breakdowns use Method 1b",
    "(Level 4-6 reporting-rate weighting)."
  ),
  summary_table = data.frame(
    Metric = c("Cases", "Deaths", "YLD", "YLL", "DALYs", "DALY Rate (per 100k)",
               "Prevalence (per 100k)", "Mortality (per 100k)", "CFR"),
    Value = c("114,490 (113,828 - 115,155)", "172 (147 - 200)", "5,839 (5,690 - 5,991)",
              "7,707 (7,536 - 7,881)", "13,546 (13,319 - 13,776)", "14.39 (14.15 - 14.64)",
              "121.63 (120.93 - 122.34)", "0.18 (0.16 - 0.21)", "0.15% (0.13% - 0.17%)"),
    check.names = FALSE
  ),
  demographics_text = paste(
    "The target population is women of reproductive age (15-49 years)",
    "delivering at Level 6 facilities. By ICD-11 delivery type, spontaneous",
    "vaginal delivery accounts for 64.0% of Level 6 deliveries and caesarean",
    "section 29.8% (Method 1b), with the remaining share split across assisted",
    "and multiple deliveries. Level 6 facilities are concentrated in a small",
    "number of counties (Uasin Gishu, Kisumu, Nyeri, Nairobi), so case volumes",
    "are geographically concentrated by design rather than by underlying",
    "population risk."
  ),
  map_image_path = "Outputs/Plots/Maternal_Delivery_Level6/02_Prevalence_DALYs_Maps.png",
  distribution_image_path = "Outputs/Plots/Maternal_Delivery_Level6/Distribution.png",
  data_source_text = STANDARD_DATA_SOURCE_TEXT
)

# -----------------------------------------------------------------------------
# 2. Maternal Complication Management  |  INTERV-RMNCAH-2026-04-0006
# -----------------------------------------------------------------------------
build_intervention_ppt(
  output_path = "Outputs/PPTs/INTERV-RMNCAH-2026-04-0006_Maternal_Complications.pptx",
  intervention_name = "Maternal Complication Management - Blood Transfusion, PPH, Pre-eclampsia/Eclampsia, Sepsis",
  intervention_code = "INTERV-RMNCAH-2026-04-0006",
  context_text = paste(
    "This intervention covers four life-threatening obstetric complications:",
    "pre-eclampsia, eclampsia, postpartum haemorrhage (PPH), and puerperal",
    "sepsis, requiring emergency blood transfusion and specialised", "intervention."
  ),
  methodology_text = paste(
    "Case counts use Method 1b (Level 4-6 reporting-rate weighting), applied",
    "per condition individually rather than distributed proportionally from an",
    "aggregate total, so each condition's estimate reflects its own facility-",
    "reporting pattern."
  ),
  summary_table = data.frame(
    Metric = c("Pre-eclampsia", "Postpartum haemorrhage (PPH)", "Puerperal sepsis", "Eclampsia",
               "Total (4 conditions)"),
    Cases = c("20,560", "11,477", "5,571", "5,402", "43,010"),
    check.names = FALSE
  ),
  demographics_text = paste(
    "Pre-eclampsia is the leading condition by case volume (47.8% of the four",
    "conditions combined), followed by postpartum haemorrhage (26.7%),",
    "puerperal sepsis (13.0%), and eclampsia (12.6%). All four conditions",
    "occur among women of reproductive age (15-49 years) presenting at",
    "delivery or in the immediate postpartum period."
  ),
  map_image_path = "Outputs/Plots/Maternal_Conditions/02_Prevalence_DALYs_Maps.png",
  distribution_image_path = "Outputs/Plots/Maternal_Conditions/Distribution.png",
  data_source_text = STANDARD_DATA_SOURCE_TEXT
)

# -----------------------------------------------------------------------------
# 3. Anti-D Serum & Blood Thinner for Expectant Women  |  INTERV-2026-03-30-0005
# -----------------------------------------------------------------------------
build_intervention_ppt(
  output_path = "Outputs/PPTs/INTERV-2026-03-30-0005_AntiD_BloodThinner.pptx",
  intervention_name = "Anti-D Serum and Blood Thinner for Expectant Women",
  intervention_code = "INTERV-2026-03-30-0005",
  context_text = paste(
    "This intervention covers two distinct clinical needs: Anti-D",
    "immunoglobulin for Rhesus-negative pregnant women (preventing", "isoimmunisation",
    "and haemolytic disease of the newborn), and blood thinners", "(oral and injectable)",
    "for pregnancy-related thromboembolic conditions."
  ),
  methodology_text = paste(
    "Case counts use Method 1b (Level 4-6 reporting-rate weighting), computed",
    "per ICD-11 condition."
  ),
  summary_table = data.frame(
    ICD_Condition = c("JA61.3 - Deep phlebothrombosis in pregnancy",
                       "JB41.1 - Deep phlebothrombosis in the puerperium",
                       "JB42.2 - Obstetric blood-clot embolism",
                       "JA86.0 - Red cell antibodies (Rh incompatibility)",
                       "NE80.2 - Rh incompatibility reaction",
                       "KA84 - Haemolytic disease of fetus/newborn"),
    Cases = c("1,457", "391", "104", "95", "38", "35"),
    check.names = FALSE
  ),
  demographics_text = paste(
    "Blood-thinner indications (oral: 87.2%, injectable: 4.9% of the combined",
    "total) substantially outnumber Anti-D Serum indications (10.9% - Rh",
    "incompatibility and haemolytic disease combined) in the tracker data.",
    "All conditions occur among pregnant women of reproductive age."
  ),
  map_image_path = "Outputs/Plots/Anti-D_Serum/02_Prevalence_DALYs_Maps.png",
  distribution_image_path = "Outputs/Plots/Anti-D_Serum/Distribution.png",
  data_source_text = STANDARD_DATA_SOURCE_TEXT
)

# -----------------------------------------------------------------------------
# 4. Preconception Care Package  |  INTERV-RMNCAH-2026-04-0001
# -----------------------------------------------------------------------------
build_intervention_ppt(
  output_path = "Outputs/PPTs/INTERV-RMNCAH-2026-04-0001_Preconception_Care.pptx",
  intervention_name = "Preconception Care Package",
  intervention_code = "INTERV-RMNCAH-2026-04-0001",
  context_text = paste(
    "This intervention covers 14 conditions relevant to preconception health",
    "optimisation for women of reproductive age: nutritional deficiencies",
    "(folate, iron), vaccine-preventable disease (tetanus), chronic disease",
    "(diabetes, hypertension, thyroid disease), sickle cell disease, venous",
    "thromboembolism, and infectious/parasitic disease complicating",
    "pregnancy."
  ),
  methodology_text = paste(
    "Case counts use Method 1b (Level 4-6 reporting-rate weighting), computed",
    "per condition using the complete ICD-11 code set present in the tracker",
    "for this intervention (14 conditions), not a curated subset."
  ),
  summary_table = data.frame(
    Condition = c("Hypertension (general)", "Infectious/parasitic diseases in pregnancy",
                  "Deep Vein Thrombosis (general)", "Sickle Cell", "Diabetes Mellitus (general)",
                  "Folate deficiency anaemia", "Thyroid Disease", "Deep phlebothrombosis in pregnancy",
                  "Pre-existing hypertension in pregnancy/puerperium",
                  "Acquired iron deficiency anaemia", "Pre-existing diabetes in pregnancy",
                  "Obstetrical tetanus", "Subinvolution of uterus", "Nutritional deficiency (general)"),
    Cases = c("10,408", "8,783", "5,694", "4,712", "3,043", "2,470", "2,064", "1,448",
              "552", "144", "70", "66", "17", "3"),
    check.names = FALSE
  ),
  demographics_text = paste(
    "Hypertension (general) is the leading condition (26.4% of cases across",
    "all 14 conditions), followed by infectious/parasitic diseases complicating",
    "pregnancy (22.3%) and deep vein thrombosis (14.4%). The three leading",
    "conditions together account for over 60% of the total preconception-care",
    "burden identified in the tracker."
  ),
  map_image_path = "Outputs/Plots/Preconception_Care/02_Prevalence_DALYs_Maps.png",
  distribution_image_path = "Outputs/Plots/Preconception_Care/Distribution.png",
  data_source_text = STANDARD_DATA_SOURCE_TEXT
)

# -----------------------------------------------------------------------------
# 5. Post-Abortion Care (PAC)  |  INTERV-RMNCAH-2026-04-0011
# -----------------------------------------------------------------------------
build_intervention_ppt(
  output_path = "Outputs/PPTs/INTERV-RMNCAH-2026-04-0011_Post_Abortion_Care.pptx",
  intervention_name = "Post-Abortion Care (PAC) - Medical and Surgical",
  intervention_code = "INTERV-RMNCAH-2026-04-0011",
  context_text = paste(
    "This intervention covers medical and surgical management of women",
    "presenting with incomplete, unsafe, or complicated spontaneous or",
    "induced abortion, requiring evacuation of retained products of", "conception."
  ),
  methodology_text = paste(
    "Case counts use KHIS-triangulated Method 0 estimates (DHIS2 M&M tracker",
    "combined with KHIS aggregate register data), 2022-2025."
  ),
  summary_table = data.frame(
    Abortion_Type = c("Complete abortion", "Incomplete abortion",
                      "Failed attempted abortion", "Complications following abortion"),
    Estimated_Cases = c("51,631 (98.3%)", "735 (1.4%)", "105 (0.2%)", "53 (0.1%)"),
    check.names = FALSE
  ),
  demographics_text = paste(
    "Complete abortion accounts for the overwhelming majority of PAC cases",
    "(98.3%), with incomplete abortion, failed attempted abortion, and",
    "abortion complications together representing under 2% of the caseload.",
    "The classification sheet distinguishes further sub-types by gestational",
    "age and procedure (manual/surgical uterine evacuation, with or without",
    "general anaesthesia), but the tracker data does not carry that level of",
    "procedural detail - only the aggregate abortion-type split shown here",
    "is directly derivable from it."
  ),
  map_image_path = "Outputs/Plots/Post_Abortion_Care/02_Prevalence_DALYs_Maps.png",
  distribution_image_path = "Outputs/Plots/Post_Abortion_Care/Distribution.png",
  data_source_text = STANDARD_DATA_SOURCE_TEXT
)

cat("\nAll 5 maternal package evidence PPTs generated.\n")
