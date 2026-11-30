# Total cancer cases from the three Kenyan sources using ONLY observed or directly computed values (no conversion factors, no medians of mixed bases).
suppressMessages({library(tidyverse); library(data.table); library(openxlsx)}); options(width = 200)
source("R/00_setup.R"); source("R/01_helpers.R"); source("R/04_load_reference.R"); source("R/10_auto_update_bod.R")
# ---- 1. KHIS tracker, all cancer ICD-11 codes (2A-2D), by year -----------------------------------------------------------------------------
store <- readRDS(BOD_STORE); years <- 2023:2025; r <- bod_reference(years)
rec <- store %>% filter(Year %in% years, !is.na(county), !is.na(Final_Code), grepl("^2[a-d]", tolower(Final_Code))) %>% mutate(cond = tolower(substr(Final_Code, 1, 4)))
raw <- store %>% filter(Year %in% years, grepl("^2[a-d]", tolower(Final_Code)), mode == "Morbidity") %>% count(Year, name = "Raw tracker cases (unadjusted, all counties)")
res <- map_dfr(years, function(y) bod_classical(copy(rec[rec$Year == y, ]), r, y) %>% mutate(Year = y))
tk <- res %>% group_by(Year, method) %>% summarise(cases = round(sum(cases)), .groups = "drop") %>% pivot_wider(names_from = method, values_from = cases)
tk <- tk %>% left_join(raw, "Year"); print(as.data.frame(tk))
# ---- 2. KHIS aggregate: the "total new cancer patients" indicator and the five site-specific new-case elements ----------------------------
x <- readxl::read_excel("data-khis-aggregate-ca.xls"); n <- grep("^Total number of new cancer patients", names(x)); f <- grep("(Breast|Colorectal|Cervical|Liver|Prostate) Cancer New", names(x))
ag <- tibble(Year = as.integer(x$periodname), `KHIS aggregate: total new cancer patients (all cancers)` = rowSums(sapply(x[n], as.numeric), na.rm = TRUE),
             `KHIS aggregate: new cases, five cancers only` = rowSums(sapply(x[f], as.numeric), na.rm = TRUE)) %>% filter(Year >= 2020); print(as.data.frame(ag))
# ---- 3. SHA oncology claims: observed patients ------------------------------------------------------------------------------------------
src <- Sys.getenv("ONC_CLAIMS_CSV"); stopifnot(nzchar(src))
d <- fread(src, select = c("cr_id", "admission_date", "status", "icd_codes")); d[, `:=`(ad = as.Date(admission_date, "%d/%m/%Y"), icd4 = tolower(substr(icd_codes, 1, 4)))]
d <- d[!status %in% c("REJECTED", "DECLINE") & !is.na(ad)]; d[, ym := format(ad, "%Y-%m")]
dm <- d[ym >= "2025-01" & ym <= "2025-10"]
obs <- tibble(Measure = c("Distinct patients, Jan-Oct 2025 (observed)", "  of which ICD-11 chapter 2A-2D coded", "First-time patients Jul 2025", "First-time patients Aug 2025", "First-time patients Sep 2025"),
  Value = c(uniqueN(dm$cr_id), uniqueN(dm[grepl("^2[a-d]", icd4)]$cr_id), {p <- d[, .(ym = min(ym)), by = cr_id]; sum(p$ym == "2025-07")}, sum(p$ym == "2025-08"), sum(p$ym == "2025-09")))
print(as.data.frame(obs))
saveRDS(list(tk = tk, ag = ag, obs = obs), "Cache/cancer_total_observed.rds")
notes <- tibble(Note = c(
 "Every number is observed or directly computed from the source; no conversion factors, imputed values or medians across different bases are used.",
 "KHIS tracker: events in Morbidity mode for ICD-11 chapter 2A-2D codes. 'Raw' is the unadjusted count; the method columns scale each year with the BoD engine (Unadjusted, M1 Facility, M1b Level 4-6, M2 Catchment, M3 Bed capacity, M5 MOH 718). 2022 excluded (ICD-11 roll-out); 2026 is a partial year.",
 "KHIS aggregate (data-khis-aggregate-ca.xls): the all-cancer 'total new cancer patients' indicator is complete to 2023 and falls from 2024 as reporting moved to site-specific elements (so 8,425 in 2024 and 1,913 in 2025 reflect a retired indicator, not fewer cancers). The five-cancer new-case elements only begin in 2024.",
 "SHA claims: patients are those with an approved claim (status not REJECTED/DECLINE) in the Jan-Oct 2025 window. They include people already in treatment, so they are not all new diagnoses; first-time patients per month are the nearest new-case measure.",
 "These sources count different things (hospital events scaled by method; reported new patients; claimed patients) and different years, so they are shown side by side rather than averaged."))
wb <- loadWorkbook("Cancer_case_estimates.xlsx"); hs <- createStyle(textDecoration = "bold", fgFill = "#D9E2F3", wrapText = TRUE)
for (s in c("Total_cases_3_sources", "Total_cases_observed")) if (s %in% names(wb)) removeWorksheet(wb, s)
s <- "Total_cases_observed"; addWorksheet(wb, s)
writeData(wb, s, "Total cancer cases, all cancers: observed values by source (no assumptions)", startRow = 1)
writeData(wb, s, "KHIS tracker (adjusted by BoD methods)", startRow = 3); writeData(wb, s, tk, startRow = 4, headerStyle = hs)
writeData(wb, s, "KHIS aggregate (DHIS2)", startRow = 10); writeData(wb, s, ag, startRow = 11, headerStyle = hs)
writeData(wb, s, "SHA oncology claims", startRow = 20); writeData(wb, s, obs, startRow = 21, headerStyle = hs)
writeData(wb, s, "GLOBOCAN 2024 (reference)", startRow = 29); writeData(wb, s, data.frame(Measure = c("New cases", "Deaths", "5-year prevalence"), Value = c(35867, 22888, 76165)), startRow = 30, headerStyle = hs)
writeData(wb, s, "Method and caveats", startRow = 36); writeData(wb, s, notes, startRow = 37, headerStyle = hs); setColWidths(wb, s, 1:10, c(62, rep(18, 9)))
ord <- names(wb); neworder <- append(setdiff(ord, s), s, after = match("Oncology_classes", ord)); worksheetOrder(wb) <- match(neworder, ord)
saveWorkbook(wb, "Cancer_case_estimates.xlsx", overwrite = TRUE)
