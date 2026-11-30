# Side-by-side comparison of cancer cases across sources: GLOBOCAN, DHIS2/KHIS (new + revisit),
# KHIS tracker (df_dfs), SHA claims (diagnosis-coded) and SHA utilization (treatment proxies).
suppressMessages({library(dplyr); library(tidyr); library(openxlsx)})
wbf <- "Cancer_case_estimates.xlsx"
nat <- read.xlsx(wbf, "Summary", sep.names = " ") %>% filter(Cancer != "Total (five cancers)")
cancers <- nat$Cancer

# --- SHA claims, diagnosis-coded (SHA3.parquet, 10 months Mar 2025-Jan 2026, annualised x1.2) -----
sha <- readRDS("Cache/sha_cancer_claims.rds") %>% group_by(cancer) %>%
  summarise(sha_dx_patients_10mo = n_distinct(national_id), .groups = "drop") %>%
  mutate(sha_dx_patients_annual = round(sha_dx_patients_10mo * 1.2))

# --- SHA utilization (Jul 2025-Jun 2026): cancer-specific treatment proxies --------------------------
u <- read.xlsx("Aggregated_utilization_data_Jul2025-Jun2026-services.xlsx", 1)
names(u) <- c("icd", "service", "patients", "encounters")
proxy <- tribble(~cancer, ~service,
  "Breast", "Radical Mastectomy (to include lymph nodes clearance)",
  "Breast", "Segmental resection of breast under general anesthesia for oncology cases",
  "Breast", "Simple Mastectomy",
  "Cervical", "Wertheim",
  "Cervical", "Brachytherapy",
  "Prostate", "Radical prostatectomy", "Prostate", "Radical prostatectomy (laparoscopic)",
  "Prostate", "Bilateral orchidectomy", "Prostate", "SBRT/SBRS",
  "Colorectal", "Hemicolectomy", "Colorectal", "Abdominoperineal resection (APR-tumor)",
  "Colorectal", "Transverse Colectomy", "Colorectal", "Exteriorization of caecum",
  "Liver", "Flush Aortogram/Renal Artery/Hepatic (with embolization material and microcatheter")
pd_ <- proxy %>% left_join(u %>% group_by(service) %>% summarise(icd = first(icd), patients = sum(patients),
        encounters = sum(encounters), .groups = "drop") %>% mutate(service = trimws(service)), "service") %>%
  mutate(patients = ifelse(is.na(patients), 0, patients))
# services with truncated names: match by prefix
miss <- pd_$service[pd_$patients == 0]
for (m in miss) { r <- u %>% filter(startsWith(trimws(service), substr(m, 1, 8))); if (nrow(r)) pd_$patients[pd_$service == m] <- sum(r$patients) }
sha_util <- pd_ %>% group_by(cancer) %>% summarise(sha_treatment_proxy_patients = sum(patients), .groups = "drop")
generic <- u %>% filter(service %in% c("Chemotherapy medicines", "Radiotherapy", "Chemotherapy administration")) %>%
  group_by(service) %>% summarise(patients = sum(patients), encounters = sum(encounters), .groups = "drop")

# --- Tracker, all malignant (2A-2D) -------------------------------------------------------
b <- readRDS("Cache/bod_store.rds")
tall <- b %>% filter(grepl("^2[a-d]", tolower(Final_Code)), Year %in% 2023:2025) %>% count(mode)
all_morb <- round(tall$n[tall$mode == "Morbidity"] / 3); all_death <- round(tall$n[tall$mode == "Mortality"] / 3)

cmp <- nat %>% transmute(Cancer,
    `GLOBOCAN 2024 new cases` = `Estimated new cases per year (GLOBOCAN 2024, central)`,
    `GLOBOCAN 2024 deaths` = `Estimated deaths per year (GLOBOCAN 2024)`,
    `GLOBOCAN 5-yr prevalence` = `5-year prevalent cases (GLOBOCAN 2024)`,
    `KHIS/DHIS2 new cases 2025` = `KHIS new cases 2025`,
    `KHIS/DHIS2 revisit cases 2025` = `KHIS revisit cases 2025`,
    `KHIS/DHIS2 new + revisit 2025` = `KHIS new cases 2025` + `KHIS revisit cases 2025`,
    `Tracker morbidity (avg/yr 2023-25)` = `Tracker morbidity (avg/yr 2023-25)`,
    `Tracker deaths (avg/yr 2023-25)` = `Tracker deaths (avg/yr 2023-25)`) %>%
  left_join(sha %>% transmute(Cancer = cancer, `SHA claims, dx-coded patients (annualised)` = sha_dx_patients_annual), "Cancer") %>%
  left_join(sha_util %>% transmute(Cancer = cancer, `SHA utilization, cancer-specific treatment patients (12 mo)` = sha_treatment_proxy_patients), "Cancer") %>%
  left_join(data.frame(Cancer = c("Breast", "Cervical", "Prostate", "Colorectal", "Liver"),
    `IHME GBD 2023 prevalence (all durations)` = c(72437, 57204, 11810, 9569, 1713), check.names = FALSE), "Cancer")
allrow <- data.frame(Cancer = "All cancers",
    `GLOBOCAN 2024 new cases` = 35867, `GLOBOCAN 2024 deaths` = 22888, `GLOBOCAN 5-yr prevalence` = 76165,
    `KHIS/DHIS2 new cases 2025` = NA, `KHIS/DHIS2 revisit cases 2025` = NA, `KHIS/DHIS2 new + revisit 2025` = 67965,
    `Tracker morbidity (avg/yr 2023-25)` = all_morb, `Tracker deaths (avg/yr 2023-25)` = all_death,
    `SHA claims, dx-coded patients (annualised)` = NA,
    `SHA utilization, cancer-specific treatment patients (12 mo)` = NA,
    `IHME GBD 2023 prevalence (all durations)` = 238841, check.names = FALSE)
cmp <- bind_rows(cmp, allrow)
pct <- cmp %>% mutate(across(-c(Cancer, `GLOBOCAN 2024 new cases`, `GLOBOCAN 2024 deaths`, `GLOBOCAN 5-yr prevalence`),
        ~ round(.x / `GLOBOCAN 2024 new cases`, 2))) %>% select(-`GLOBOCAN 2024 deaths`, -`GLOBOCAN 5-yr prevalence`)
print(as.data.frame(cmp)); print(generic)

notes <- data.frame(Source = c("GLOBOCAN 2024", "KHIS/DHIS2", "Tracker (df_dfs)", "SHA claims (diagnosis-coded)",
  "SHA utilization", "All-cancer row", "Generic oncology services"),
  Note = c("Modelled national incidence/deaths/5-yr prevalence (IARC). Population-based reference.",
   "Facility-reported MOH registers. Revisits are repeat visits, not patients. New-case elements began 2024.",
   "Hospital M&M and morbidity line-list, ICD-11 coded; hospital-only so a floor. All-cancer = ICD-11 2A-2D.",
   "SHA3.parquet, 29.5M claims, Apr-Oct 2025 months present; distinct patients with cancer ICD-11 code; x1.2 to annualise. Almost no cancer claims carry a site diagnosis code, so this is a very low floor.",
   "Aggregated SHA utilization Jul 2025-Jun 2026. Sum of distinct-patient counts for cancer-specific surgery/brachytherapy/SBRT services; patients on more than one service are counted more than once.",
   "KHIS new + revisit = sum of all KHIS-reported cancer types (2025).",
   paste0("Not site-specific (coded 2C82.Z): chemotherapy medicines ", generic$patients[generic$service == "Chemotherapy medicines"],
          " patients, radiotherapy ", generic$patients[generic$service == "Radiotherapy"], ", chemotherapy administration ",
          generic$patients[generic$service == "Chemotherapy administration"],
          " - closest to GLOBOCAN 5-yr prevalence (76,165): patients under active treatment.")))

wb <- loadWorkbook(wbf); hs <- createStyle(textDecoration = "bold", fgFill = "#D9E2F3", wrapText = TRUE)
for (n in c("Source_comparison", "SHA_proxy_detail")) if (n %in% names(wb)) removeWorksheet(wb, n)
addWorksheet(wb, "Source_comparison"); writeData(wb, "Source_comparison", cmp, headerStyle = hs)
writeData(wb, "Source_comparison", "As a share of GLOBOCAN 2024 new cases", startRow = nrow(cmp) + 3)
writeData(wb, "Source_comparison", pct, startRow = nrow(cmp) + 4, headerStyle = hs)
writeData(wb, "Source_comparison", notes, startRow = 2 * nrow(cmp) + 8, headerStyle = hs)
setColWidths(wb, "Source_comparison", 1:ncol(cmp), 18); setRowHeights(wb, "Source_comparison", 1, 60)
addWorksheet(wb, "SHA_proxy_detail"); writeData(wb, "SHA_proxy_detail", pd_ %>% select(cancer, icd, service, patients, encounters), headerStyle = hs)
writeData(wb, "SHA_proxy_detail", generic, startRow = nrow(pd_) + 4, headerStyle = hs); setColWidths(wb, "SHA_proxy_detail", 1:5, "auto")
worksheetOrder(wb) <- c(length(names(wb)) - 1, seq_len(length(names(wb)) - 2), length(names(wb)))
saveWorkbook(wb, wbf, overwrite = TRUE)
