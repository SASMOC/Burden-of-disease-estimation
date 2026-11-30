# =============================================================================
# INTERV-HIV-PRG-2026-04-0005 -- TB-LAM Urine Dipstick Screening
# One-year target population summary (NASCOP-sourced AHD proportion applied
# to the project's standard national PLHIV estimate)
#
# WHO 2019 LF-LAM policy screening-eligible population, in order of how much
# of it this analysis can quantify from data available in this project:
#   1. PLHIV with Advanced HIV Disease (CD4<200 cells/mm3 or WHO clinical
#      stage 3/4) -- quantified below.
#   2. HIV-positive inpatients who are seriously ill, and HIV-positive
#      patients (any CD4) who cannot produce sputum or who are
#      sputum-smear-negative -- these are clinical/encounter-level triggers,
#      not a separately tracked national headcount in any Kenya dataset in
#      this project (KHIS/DHIS2 does not code "unable to produce sputum" or
#      inpatient acuity as a stand-alone indicator). WHO guidance already
#      treats groups 1 and 2 as overlapping/inclusive eligibility criteria
#      for the SAME urine LAM test at the SAME encounter, not two
#      populations to sum -- so group 2 is reported qualitatively only,
#      to avoid fabricating a second national count with no source.
# =============================================================================

library(readr)
library(dplyr)
library(stringr)
library(openxlsx)

SUMMARY_YEAR <- 2025L   # most recent complete year in Proportion_PLHIV.csv
AHD_PROPORTION <- 0.16  # share of PLHIV presenting with Advanced HIV Disease (population-based)
AHD_SOURCE <- "NSDCC/NASCOP Kenya AIDS Response Progress Report 2025 (as cited in INTERV-HIV-PRG-2026-04-0005-TB-LAM-AHD-Screening.R, this project's full multi-year TB-LAM analysis)"

# NASCOP/EMR-derived CD4 staging, from Outputs/INTERV-HIV-PRG-2026-04-0006_CD4_Count_AHD_Staging_20260823.xlsx
# (sheet CD4_Stage_By_Year), adults age_band == ">=6 years". Staging bands follow the CDC
# CD4-based system: Stage 1 (CD4>=500), Stage 2 (CD4 200-499), Stage 3/AIDS (CD4<200) --
# this project's script does not separately track CDC Stage 0 (recent primary infection) or
# AIDS-defining-opportunistic-infection-without-low-CD4 cases, since it stages purely off the
# EMR CD4 lab value, not clinical/diagnosis codes.
cd4_stage_wb <- "Outputs/INTERV-HIV-PRG-2026-04-0006_CD4_Count_AHD_Staging_20260823.xlsx"
cd4_by_year <- read.xlsx(cd4_stage_wb, sheet = "CD4_Stage_By_Year")
cd4_adult_year <- cd4_by_year %>%
  filter(Year == SUMMARY_YEAR, grepl("6 years", age_band), !grepl("Children", age_band))
cd4_tested_total <- sum(cd4_adult_year$Tests)
stage3_tests <- sum(cd4_adult_year$Tests[cd4_adult_year$cd4_stage == "Stage 3"])
CD4_STAGE3_PROPORTION <- stage3_tests / cd4_tested_total  # empirical, among CD4-tested adults

cat("=== INTERV-HIV-PRG-2026-04-0005: TB-LAM AHD screening, ", SUMMARY_YEAR, " summary ===\n\n", sep = "")

## --- 1. National PLHIV, summary year -------------------------------------
plhiv <- read_csv("Proportion_PLHIV.csv", show_col_types = FALSE)

plhiv_year <- plhiv %>% filter(Year == SUMMARY_YEAR)
national_plhiv <- sum(plhiv_year$PLHIV, na.rm = TRUE)

cat("[1] National PLHIV, ", SUMMARY_YEAR, " (Proportion_PLHIV.csv, this project's standard\n", sep = "")
cat("    PLHIV source -- see INTERV-HIV-PRG-2026-04-0005 script notes for why this KHIS-\n")
cat("    derived registry total, not the raw HIV_data.zip EMR headcount, is used):\n")
cat("    ", format(national_plhiv, big.mark = ","), "\n\n", sep = "")

## --- 2a. Population-based AHD proportion (published NASCOP report figure) -
ahd_population <- round(national_plhiv * AHD_PROPORTION)

cat("[2a] Advanced HIV Disease (CD4<200 or WHO stage 3/4), POPULATION-based estimate:\n")
cat("    ", AHD_PROPORTION * 100, "% of PLHIV, per ", AHD_SOURCE, "\n", sep = "")
cat("    Estimated AHD / TB-LAM urine-dipstick-screening-eligible population,\n")
cat("    ", SUMMARY_YEAR, ": ", format(ahd_population, big.mark = ","), "\n\n", sep = "")

## --- 2b. NASCOP EMR CD4-testing-based proportion (CDC-style Stage 3, CD4<200) ---
stage3_population <- round(national_plhiv * CD4_STAGE3_PROPORTION)

cat("[2b] CD4<200 (CDC Stage 3/AIDS), NASCOP EMR CD4-TESTING-based estimate:\n")
cat("    ", round(CD4_STAGE3_PROPORTION * 100, 1), "% of CD4-tested adults were Stage 3 (CD4<200) in ",
    SUMMARY_YEAR, "\n", sep = "")
cat("    (", format(stage3_tests, big.mark = ","), " of ", format(cd4_tested_total, big.mark = ","),
    " staged adult CD4 tests), from ", cd4_stage_wb, " sheet CD4_Stage_By_Year\n", sep = "")
cat("    Applied to national PLHIV: ", format(stage3_population, big.mark = ","), "\n", sep = "")
cat("    CAVEAT: this is a proportion among PLHIV who RECEIVED a CD4 test, not a random sample of\n")
cat("    all PLHIV -- CD4 testing in Kenya is largely clinically triggered (new diagnosis, suspected\n")
cat("    treatment failure, symptomatic illness), so the tested subgroup likely skews sicker than the\n")
cat("    full PLHIV population; most stable on-ART patients no longer get routine CD4 monitoring per\n")
cat("    WHO 2016 test-and-treat guidance. This is why [2b] (", round(CD4_STAGE3_PROPORTION*100,1),
    "%) runs higher than [2a]'s\n", sep = "")
cat("    population-representative NASCOP report figure (", AHD_PROPORTION*100, "%) -- both are legitimate\n", sep = "")
cat("    NASCOP-sourced numbers answering slightly different questions, not a contradiction to resolve\n")
cat("    by picking one; report both, headline on 2a for population planning purposes.\n\n")

## --- 3. County breakdown for the summary year ------------------------------
county_summary <- plhiv_year %>%
  group_by(county = County) %>%
  summarise(PLHIV = sum(PLHIV, na.rm = TRUE), .groups = "drop") %>%
  mutate(
    Estimated_AHD_population_based_16pct = round(PLHIV * AHD_PROPORTION),
    Estimated_Stage3_CD4lt200_testing_based = round(PLHIV * CD4_STAGE3_PROPORTION)
  ) %>%
  arrange(desc(PLHIV))

cat("[3] County breakdown (top 10 by PLHIV):\n")
print(head(county_summary, 10))

## --- 4. Write a compact one-year summary output ----------------------------
out <- tibble(
  Metric = c(
    "Summary year",
    "National PLHIV (Proportion_PLHIV.csv)",
    "[2a] AHD proportion, population-based (CD4<200 or WHO stage 3/4)",
    "[2a] AHD proportion source",
    "[2a] Estimated PLHIV with AHD -- population-based (headline for planning)",
    "[2b] CD4<200 (CDC Stage 3/AIDS) proportion, NASCOP EMR CD4-testing-based",
    "[2b] CD4 staging system used (this project's CD4 script, adults >=6yr)",
    "[2b] CD4 tests staged, adults, this year (denominator for 2b)",
    "[2b] Estimated PLHIV with CD4<200 -- testing-based (upper/clinically-selected estimate)",
    "[2b] Caveat on testing-based estimate",
    "Seriously ill / cannot produce sputum / smear-negative PLHIV (any CD4)",
    "Screening protocol scope note"
  ),
  Value = c(
    as.character(SUMMARY_YEAR),
    format(national_plhiv, big.mark = ","),
    paste0(AHD_PROPORTION * 100, "%"),
    AHD_SOURCE,
    format(ahd_population, big.mark = ","),
    paste0(round(CD4_STAGE3_PROPORTION * 100, 1), "%"),
    "CDC CD4-based system: Stage 1 CD4>=500, Stage 2 CD4 200-499, Stage 3/AIDS CD4<200 (adults >=6yr); this project's EMR pipeline does not separately track CDC Stage 0 recent-infection or AIDS-defining-OI-without-low-CD4 cases -- staged purely off the CD4 lab value",
    format(cd4_tested_total, big.mark = ","),
    format(stage3_population, big.mark = ","),
    "Proportion among PLHIV who RECEIVED a CD4 test (clinically triggered: new diagnosis, suspected treatment failure, symptomatic), not a random sample of all PLHIV -- likely skews sicker than the full PLHIV population, since stable on-ART patients no longer get routine CD4 monitoring per WHO 2016 test-and-treat guidance. [2a] and [2b] are both legitimate NASCOP-sourced figures answering different questions (population prevalence vs. among-tested prevalence), not a discrepancy to resolve by picking one",
    "Not separately quantifiable from Kenya national data in this project (no KHIS/DHIS2 field codes inpatient acuity or sputum-production status); per WHO 2019 LF-LAM policy this group overlaps with, rather than adds to, the AHD headcount above -- same urine LAM test, same encounter, not a second population to sum",
    "\"Screened with urine LAM dipstick at each encounter\" describes WHO's recommended screening frequency/protocol for this eligible population, not a separate population multiplier -- no encounter-frequency data source exists in this project to convert the headcount above into an annual encounter volume"
  )
)

dir.create("Outputs", showWarnings = FALSE)
stamp <- format(Sys.Date(), "%Y%m%d")
out_csv <- file.path("Outputs", paste0("INTERV-HIV-PRG-2026-04-0005_TB-LAM_AHD_OneYear_Summary_", stamp, ".csv"))
write_csv(out, out_csv)

county_out_csv <- file.path("Outputs", paste0("INTERV-HIV-PRG-2026-04-0005_TB-LAM_AHD_OneYear_CountyBreakdown_", stamp, ".csv"))
write_csv(county_summary, county_out_csv)

cat("\nSaved:\n -", out_csv, "\n -", county_out_csv, "\n")
