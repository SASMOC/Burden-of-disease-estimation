# Cases classified to each cancer type (ICD-11 4-character code), observed/directly computed values only.
suppressMessages({library(tidyverse); library(data.table); library(openxlsx)}); options(width = 200)
o <- readRDS("Cache/cancer_oncology_classes.rds"); tk <- o$tk
store <- readRDS("Cache/bod_store.rds")
raw <- store %>% filter(Year %in% 2023:2025, mode == "Morbidity", grepl("^2[a-d]", tolower(Final_Code))) %>% mutate(cond = tolower(substr(Final_Code, 1, 4))) %>% count(cond, name = "n") %>% mutate(tracker_raw_per_year = round(n / 3)) %>% dplyr::select(-n)
src <- Sys.getenv("ONC_CLAIMS_CSV"); stopifnot(nzchar(src))
d <- fread(src, select = c("cr_id", "admission_date", "status", "icd_codes", "specific_cancer")); d[, `:=`(ad = as.Date(admission_date, "%d/%m/%Y"), icd4 = tolower(substr(icd_codes, 1, 4)))]
d <- d[!status %in% c("REJECTED", "DECLINE") & !is.na(ad) & grepl("^2[a-d]", icd4)]; d[, ym := format(ad, "%Y-%m")]
lab <- d[, .N, by = .(icd4, specific_cancer)][order(icd4, -N)][, .(claims_label = specific_cancer[1]), by = icd4]
dm <- d[ym >= "2025-01" & ym <= "2025-10"]; pat <- dm[, .(claims_patients = uniqueN(cr_id)), by = icd4]
fp <- d[, .(ym = min(ym)), by = .(cr_id, icd4)][ym %in% c("2025-07", "2025-08", "2025-09"), .N, by = icd4][, .(icd4, claims_first_time_per_year = round(N / 3 * 12))]
five <- c("2c6z" = "Breast", "2c77" = "Cervical", "2c82" = "Prostate")
type <- full_join(tk %>% transmute(icd4 = cond, tracker_adjusted = round(tk_cases), tracker_adj_deaths = round(tk_deaths)), raw %>% rename(icd4 = cond), "icd4") %>%
  full_join(as_tibble(lab), "icd4") %>% full_join(as_tibble(pat), "icd4") %>% full_join(as_tibble(fp), "icd4") %>% mutate(across(where(is.numeric), ~ replace_na(.x, 0)))
type <- type %>% mutate(claims_label = ifelse(is.na(claims_label), "(no claims label; code only)", claims_label), `Cancer type (SHA claims label)` = claims_label) %>% arrange(desc(tracker_adjusted + claims_patients))
tot <- tibble(`ICD-11 code` = "TOTAL", `Cancer type (SHA claims label)` = "All cancer codes", `Tracker raw cases a year (2023-25)` = sum(type$tracker_raw_per_year), `Tracker adjusted cases a year` = sum(type$tracker_adjusted),
  `Tracker adjusted deaths a year` = sum(type$tracker_adj_deaths), `SHA patients Jan-Oct 2025` = NA, `SHA first-time patients a year` = sum(type$claims_first_time_per_year))
res <- type %>% transmute(`ICD-11 code` = toupper(icd4), `Cancer type (SHA claims label)`, `Tracker raw cases a year (2023-25)` = tracker_raw_per_year, `Tracker adjusted cases a year` = tracker_adjusted,
  `Tracker adjusted deaths a year` = tracker_adj_deaths, `SHA patients Jan-Oct 2025` = claims_patients, `SHA first-time patients a year` = claims_first_time_per_year) %>% bind_rows(tot)
print(as.data.frame(head(res, 30)))
notes <- tibble(Note = c("One row per ICD-11 4-character cancer code (chapter 2A-2D). Type names are the most frequent SHA claims label for that code.",
  "Tracker adjusted = median of M1, M1b, M2, M3 per year, averaged over 2023-2025; raw = unadjusted tracker cases a year. SHA patients = distinct patients with an approved claim Jan-Oct 2025 (a patient with several codes appears in each). First-time patients = first appearance in Jul-Sep 2025, averaged, x12.",
  "KHIS aggregate has new cases only for breast, cervical, prostate, colorectal and liver (2025: 2,234 / 1,700 / 1,238 / 522 / 187); the other types are not reported by type, so there is no aggregate column here.",
  "Rows with a blank claims label have tracker events but no claims. Tracker rows with raw cases but zero adjusted are codes the engine could not weight."))
wb <- loadWorkbook("Cancer_case_estimates.xlsx"); hs <- createStyle(textDecoration = "bold", fgFill = "#D9E2F3", wrapText = TRUE); s <- "Cases_by_cancer_type"
if (s %in% names(wb)) removeWorksheet(wb, s); addWorksheet(wb, s)
writeData(wb, s, "Cases classified to each cancer type (ICD-11 code), by source", startRow = 1); writeData(wb, s, res, startRow = 2, headerStyle = hs)
writeData(wb, s, notes, startRow = nrow(res) + 5, headerStyle = hs); setColWidths(wb, s, 1:7, c(12, 46, rep(18, 5))); freezePane(wb, s, firstActiveRow = 3, firstActiveCol = 3)
ord <- names(wb); neworder <- append(setdiff(ord, s), s, after = match("Total_cases_observed", ord)); worksheetOrder(wb) <- match(neworder, ord)
saveWorkbook(wb, "Cancer_case_estimates.xlsx", overwrite = TRUE); cat("rows:", nrow(res), "\n")
