# Final consolidation of Cancer_case_estimates.xlsx: Summary and Source_comparison rebuilt on the
# method-adjusted tracker (2023-2025, excl. 2022 ICD-11 roll-out), a refreshed Notes sheet, a Contents sheet,
# and a logical sheet order. Run after all other Cancer_*.R scripts.
suppressMessages({library(dplyr); library(tidyr); library(openxlsx)})
wbf <- "Cancer_case_estimates.xlsx"
o <- readRDS("Cache/cancer_tracker_methods_by_year.rds"); yrs <- 2023:2025
adj <- c("M1_Facility", "M1b_Level4_6", "M2_Catchment", "M3_BedCapacity")
un <- o %>% filter(Year %in% yrs, method == "Unadjusted") %>% group_by(cancer) %>% summarise(un_c = round(mean(cases)), un_d = round(mean(deaths)), .groups = "drop")
ad <- o %>% filter(Year %in% yrs, method %in% adj) %>% group_by(cancer, Year) %>% summarise(c = median(cases), d = median(deaths), .groups = "drop") %>%
  group_by(cancer) %>% summarise(ad_c = round(mean(c)), ad_d = round(mean(d)), .groups = "drop")
old <- read.xlsx(wbf, "Source_comparison", sep.names = " ")[1:5, ]
base <- tribble(~cancer, ~Cancer, ~g_c, ~g_d, ~g_p, ~gbd, ~kn, ~kr,
  "Breast", "Breast", 5822, 2882, 13271, 72437, 2234, 12907, "Cervical", "Cervical", 4294, 2606, 11794, 57204, 1700, 7635,
  "Prostate", "Prostate", 3601, 2199, 6198, 11810, 1238, 8026, "Colorectal", "Colorectal", 2525, 1481, 5232, 9569, 522, 2513,
  "Liver", "Liver", 658, 594, 951, 1713, 187, 515) %>%
  left_join(un, "cancer") %>% left_join(ad, "cancer") %>%
  left_join(old %>% transmute(Cancer, sha_dx = c(8724, 3283, 9038, 2117, 340)[match(Cancer, c("Breast", "Cervical", "Prostate", "Colorectal", "Liver"))], sha_tx = as.numeric(`SHA treatment patients (12 mo)`)), "Cancer") %>%
  mutate(lower = pmax(kn, ad_c), prev_t = round(ad_c * g_p / g_c))
tot <- function(d) bind_rows(d, d %>% summarise(across(where(is.numeric), ~ sum(.x, na.rm = TRUE))) %>% mutate(Cancer = "Total (five cancers)"))

# ---- Summary ----------------------------------------------------------------------------------
summ <- tot(base) %>% transmute(Cancer,
  `Estimated new cases per year (GLOBOCAN 2024, central)` = g_c,
  `Lower bound (higher of adjusted tracker and KHIS new)` = lower,
  `Estimated deaths per year (GLOBOCAN 2024)` = g_d,
  `5-year prevalent cases (GLOBOCAN 2024)` = g_p, `IHME GBD 2023 prevalence` = gbd,
  `KHIS new cases 2025` = kn, `KHIS revisit cases 2025` = kr, `Revisits per new case` = round(kr / kn, 1),
  `Tracker cases, unadjusted (avg 2023-25)` = un_c, `Tracker cases, method-adjusted (avg 2023-25)` = ad_c,
  `Tracker deaths, method-adjusted (avg 2023-25)` = ad_d, `Prevalent cases, tracker-based` = prev_t,
  `KHIS new as share of GLOBOCAN` = round(kn / g_c, 2), `Adjusted tracker as share of GLOBOCAN cases` = round(ad_c / g_c, 2),
  `Adjusted tracker deaths as share of GLOBOCAN deaths` = round(ad_d / g_d, 2))
summ$Assessment <- c("Tracker adjusted reaches 38% of GLOBOCAN; breast is largely managed outside inpatient care",
  "Adjusted tracker reaches 79%; consistent with GLOBOCAN", "Adjusted tracker reaches 56%; under-reporting likely",
  "Adjusted tracker reaches 72%; consistent with GLOBOCAN", "Adjusted tracker reaches 86%; closest match, deaths 93%", "Adjusted tracker reaches 59% of cases and 31% of deaths")[c(1, 2, 3, 4, 5, 6)]
# order: Breast, Cervical, Prostate, Colorectal, Liver as in base
print(as.data.frame(summ[, 1:6]))

# ---- Source comparison ------------------------------------------------------------------------
cmp <- tot(base) %>% transmute(Cancer,
  `GLOBOCAN 2024 new cases` = g_c, `GLOBOCAN 2024 deaths` = g_d, `GLOBOCAN 5-yr prevalence` = g_p, `IHME GBD 2023 prevalence` = gbd,
  `KHIS/DHIS2 new cases 2025` = kn, `KHIS/DHIS2 revisit cases 2025` = kr, `KHIS/DHIS2 new + revisit 2025` = kn + kr,
  `Tracker cases, unadjusted` = un_c, `Tracker cases, method-adjusted` = ad_c, `Tracker deaths, method-adjusted` = ad_d,
  `SHA oncology claims patients (annualised)` = sha_dx, `SHA treatment patients (12 mo)` = sha_tx)
cmp$`SHA oncology claims patients (annualised)`[6] <- sum(cmp$`SHA oncology claims patients (annualised)`[1:5]); cmp$`SHA treatment patients (12 mo)`[6] <- sum(cmp$`SHA treatment patients (12 mo)`[1:5])
pct <- cmp %>% mutate(across(c(`KHIS/DHIS2 new cases 2025`, `KHIS/DHIS2 new + revisit 2025`, `Tracker cases, unadjusted`, `Tracker cases, method-adjusted`,
    `SHA oncology claims patients (annualised)`, `SHA treatment patients (12 mo)`), ~ round(.x / `GLOBOCAN 2024 new cases`, 2))) %>%
  dplyr::select(Cancer, `KHIS/DHIS2 new cases 2025`, `KHIS/DHIS2 new + revisit 2025`, `Tracker cases, unadjusted`, `Tracker cases, method-adjusted`,
                `SHA oncology claims patients (annualised)`, `SHA treatment patients (12 mo)`)
cnotes <- data.frame(Source = c("GLOBOCAN 2024", "IHME GBD 2023", "KHIS/DHIS2", "Tracker (KHIS line-list)", "SHA claims / utilization", "Chemotherapy and radiotherapy"),
  Note = c("Modelled national incidence, deaths and 5-year prevalence (IARC). Central estimate.",
    "Prevalence for all durations (longer window than GLOBOCAN), so higher by design. Incidence, deaths and DALYs not yet available.",
    "Facility-reported. Revisits are repeat visits, not patients. New-case elements began 2024.",
    "Hospital ICD-11 line-list, 2023-2025 average (2022 excluded: ICD-11 roll-out year). Adjusted = median of facility, level 4-6, catchment and bed-capacity methods; M5 (MOH 718) excluded as an upper outlier.",
    "SHA oncology claims extract (CEMA warehouse): distinct patients Jan-Oct 2025 x1.2; the earlier SHA3.parquet extract had almost no site-coded cancer. Treatment = patients on cancer-specific services (utilization workbook), counted once per service.",
    "Generic oncology services (all cancers): see Treatment_national, Treatment_county and Treatment_facilities."))

# ---- Notes ---------------------------------------------------------------------------------------
notes <- data.frame(Item = c("Estimate", "Lower bound", "Tracker adjustment", "2022", "Annual basis", "Sex split", "Age profile", "County split", "Revisits",
    "Death adjustment", "Prevalence", "Treatments", "Limits", "Sources"),
  Description = c(
    "Central annual new cases = GLOBOCAN 2024 Kenya (35,867 all-cancer cases, 22,888 deaths; five cancers 16,900 cases, 9,762 deaths).",
    "Higher of the method-adjusted tracker average (2023-2025) and DHIS2/KHIS new cases 2025. Five-cancer total 10,029 (59% of GLOBOCAN).",
    "Tracker cases and deaths scaled by facility, level 4-6, catchment and bed-capacity reporting weights (R/10_auto_update_bod.R); each year's median across the four methods, averaged over 2023-2025. M5 (MOH 718) and the Bayesian fit are shown on Tracker_methods but not used centrally.",
    "2022 is excluded: ICD-11 was rolled out in Kenya in 2022, so few cases were reported with an ICD-11 code. 2026 is a partial year (4 months).",
    "GLOBOCAN is published for one year; it is held flat for 2022-2026 when compared with annual reported data.",
    "DHIS2/KHIS new cases by sex, 2025 (national).", "Tracker morbidity records, age profile within sex, 2023-2025.",
    "Mean of tracker county share and older KHIS aggregate county share (new + revisit); facility location, not residence.",
    "Revisits are repeat visits, not patients; shown for context only.",
    "Tracker deaths per case (0.19-0.36) are well below GLOBOCAN (0.50-0.61) except liver (about 0.9): hospital deaths are under-captured. Net survivors = cases minus deaths.",
    "Tracker-based prevalent cases = adjusted cases x GLOBOCAN prevalence per annual case. GBD counts a longer post-diagnosis window than GLOBOCAN's 5 years.",
    "KHIS treatment extracts (data-cancer-treatments.xls, data-facility-county-cancer.xls): all cancers; fields change in 2024; MOH 746 reporting rate fell to 27% in 2025 and 16% in 2026, so recent counts may be incomplete.",
    "Tracker is hospital-only; KHIS new-case reporting began 2024; SHA claims rarely carry a site code; IHME GBD incidence, deaths and DALYs still needed.",
    "GLOBOCAN 2024 Kenya fact sheet (IARC); IHME GBD 2023 Results Tool export; KHIS/DHIS2 aggregate; KHIS tracker (Cache/bod_store.rds); SHA3.parquet and aggregated utilization; Population per county, sex, age group.csv."))

# ---- contents ------------------------------------------------------------------------------------
contents <- tribble(~Sheet, ~What_it_holds,
  "Summary", "One row per cancer: GLOBOCAN central estimate, lower bound, deaths, prevalence, KHIS, adjusted tracker",
  "Source_comparison", "Side-by-side: GLOBOCAN, IHME GBD, DHIS2/KHIS (new, revisit), tracker, SHA claims and treatment",
  "Triangulation_1_mortality", "Step 1: tracker deaths by every method vs KNBS facility cancer deaths (reporting rate and method calibration)",
  "Triangulation_2_morbidity", "Step 2: tracker cases by every method vs DHIS2/KHIS aggregate new cases",
  "Triangulation_3_all_estimates", "Step 3: all method outputs beside GLOBOCAN, KNBS, KHIS, SHA, IHME; deaths scaled for community deaths",
  "Seven_source_comparison", "Seven data sets side by side: GLOBOCAN, IHME GBD, DHIS2/KHIS, tracker, SHA, KHIS treatment data, KNBS CRVS; counter-checks",
  "SHA_onc_types", "SHA oncology claims (CEMA warehouse): all 139 cancer types with patients, sex, age, ICD-11 concordance and cost",
  "SHA_onc_vs_GLOBOCAN", "SHA oncology patients by mapped GLOBOCAN site: ranks, rank correlation, patients per 100 new and prevalent cases",
  "SHA_onc_five_cancers", "Five cancers in SHA claims vs GLOBOCAN, tracker, KHIS, IHME; age, sex and entry rate",
  "SHA_onc_county", "SHA oncology patients by county of residence and provider county, with rates per 100,000",
  "SHA_onc_facility_cost", "SHA oncology patients by facility level and ownership, status, monthly trend, cost, top intervention codes",
  "SHA_onc_quality", "Counter-checks of cancer types and data quality in the SHA oncology claims",
  "SHA_onc_charts", "Charts for the SHA oncology claims analysis",
  "Charts", "Charts for the triangulation steps",
  "KNBS_comparison", "KNBS Vital Statistics Report 2024: registered cancer deaths, death-registration completeness, tracker counter-check, county completeness",
  "By_year", "GLOBOCAN estimate with KHIS and tracker counts, 2022-2026",
  "Tracker_avg_2023_2025", "Method-adjusted tracker cases and deaths, 2023-2025 average (excl. 2022)",
  "Tracker_methods_by_year", "Tracker cases, deaths and years of life lost by year under each method",
  "Tracker_methods", "Four-year engine run (2022-2025) by method, incl. Bayesian",
  "Tracker_methods_by_code", "Same by ICD-11 code",
  "Prevalence_deaths_summary", "Death-adjusted cases, net survivors and prevalent cases vs GLOBOCAN and IHME",
  "Methods_deaths_adjusted", "All methods per cancer: deaths per case, implied cases, prevalence",
  "Treatment_national", "Chemotherapy, radiotherapy, referrals and precancer treatments by year; age-sex profile",
  "Treatment_trends", "Treatments per 100 GLOBOCAN cases and radiotherapy shortfall",
  "Stage_at_diagnosis", "Stage 1-4 and unstaged patients, 2024-2026",
  "Treatment_county", "Chemotherapy and radiotherapy by county, 2025 and 2023-2026",
  "Treatment_facilities", "Facilities delivering treatment, top facilities",
  "By_sex", "Estimated cases by sex", "By_age", "Estimated cases by age group", "By_county", "Estimated cases by county with rates per 100,000",
  "All_cancers_Kenya", "All 32 GLOBOCAN cancer sites ranked", "Top5_by_sex", "Leading cancers by sex",
  "All_cancers_KHIS", "KHIS cancer types ranked by new + revisit cases", "IHME_GBD", "IHME GBD 2023 prevalence vs GLOBOCAN",
  "SHA_proxy_detail", "SHA services used as treatment proxies", "Notes", "Methods, definitions and limits")

wb <- loadWorkbook(wbf); hs <- createStyle(textDecoration = "bold", fgFill = "#D9E2F3", wrapText = TRUE)
for (n in c("Summary", "Source_comparison", "Notes", "Contents")) if (n %in% names(wb)) removeWorksheet(wb, n)
addWorksheet(wb, "Summary"); writeData(wb, "Summary", summ, headerStyle = hs); setColWidths(wb, "Summary", 1:ncol(summ), 18); setColWidths(wb, "Summary", ncol(summ), 70); setRowHeights(wb, "Summary", 1, 62); freezePane(wb, "Summary", firstRow = TRUE, firstActiveCol = 2)
addWorksheet(wb, "Source_comparison"); writeData(wb, "Source_comparison", cmp, headerStyle = hs)
writeData(wb, "Source_comparison", "As a share of GLOBOCAN 2024 new cases", startRow = nrow(cmp) + 3); writeData(wb, "Source_comparison", pct, startRow = nrow(cmp) + 4, headerStyle = hs)
writeData(wb, "Source_comparison", cnotes, startRow = 2 * nrow(cmp) + 8, headerStyle = hs); setColWidths(wb, "Source_comparison", 1:ncol(cmp), 18); setRowHeights(wb, "Source_comparison", 1, 62)
addWorksheet(wb, "Notes"); writeData(wb, "Notes", notes, headerStyle = hs); setColWidths(wb, "Notes", 1, 22); setColWidths(wb, "Notes", 2, 140)
addWorksheet(wb, "Contents"); writeData(wb, "Contents", contents, headerStyle = hs); setColWidths(wb, "Contents", 1, 30); setColWidths(wb, "Contents", 2, 110)
ord <- c("Contents", contents$Sheet[contents$Sheet != "Notes"][contents$Sheet[contents$Sheet != "Notes"] %in% names(wb)], "Notes")
ord <- unique(c(ord, setdiff(names(wb), ord)))
worksheetOrder(wb) <- match(ord, names(wb))
activeSheet(wb) <- 1
saveWorkbook(wb, wbf, overwrite = TRUE)
cat(paste(names(loadWorkbook(wbf)), collapse = " | "), "\n")
