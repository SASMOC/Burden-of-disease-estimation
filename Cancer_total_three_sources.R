# Total cancer cases a year from the three Kenyan data sources: KHIS tracker (adjusted), KHIS aggregate (DHIS2) and SHA oncology claims.
# Categories follow the KHIS aggregate reporting groups so that all three sources can be set side by side.
suppressMessages({library(tidyverse); library(data.table); library(openxlsx)}); options(width = 200)
o <- readRDS("Cache/cancer_oncology_classes.rds"); tk <- o$tk; vpn <- o$vpn
cat_of <- function(code) {  # lower-case ICD-11 4-character code -> KHIS aggregate group
  case_when(grepl("^2c6", code) ~ "Breast", grepl("^2c77", code) ~ "Cervical", grepl("^2c82", code) ~ "Prostate", grepl("^2b9[0-2]", code) ~ "Colorectal",
            grepl("^2c12", code) ~ "Liver", grepl("^2b70", code) ~ "Oesophagus", grepl("^2b72", code) ~ "Stomach", grepl("^2c73", code) ~ "Ovary",
            grepl("^2b6|^2c23|^2c20", code) ~ "Head and neck", grepl("^2a[2-9]|^2b[23]", code) ~ "Haematological", grepl("^2c25", code) ~ "Lung",
            grepl("^2c3", code) ~ "Skin", TRUE ~ "Other cancers")
}
lv <- c("Breast", "Cervical", "Prostate", "Colorectal", "Liver", "Oesophagus", "Stomach", "Ovary", "Head and neck", "Haematological", "Lung", "Skin", "Other cancers")
# 1. KHIS tracker, adjusted (median of M1, M1b, M2, M3; 2023-2025 average)
t1 <- tk %>% mutate(cat = cat_of(cond)) %>% group_by(cat) %>% summarise(tracker_adjusted = round(sum(tk_cases)), .groups = "drop")
# 2. KHIS aggregate: new cases 2025 where reported separately, otherwise (new + revisit visits) / visits per new case
khis <- tribble(~cat, ~visits, ~new, "Breast", 15141, 2234, "Cervical", 9335, 1700, "Prostate", 9264, 1238, "Colorectal", 3035, 522, "Liver", 702, 187,
  "Oesophagus", 7531, NA, "Stomach", 2410, NA, "Ovary", 1041, NA, "Head and neck", 3319, NA, "Haematological", 2469, NA, "Lung", 92, NA, "Skin", 71, NA, "Other cancers", 13555, NA)
t2 <- khis %>% mutate(khis_aggregate = round(ifelse(is.na(new), visits / vpn, new)), khis_basis = ifelse(is.na(new), "implied from visits", "new cases reported")) %>% dplyr::select(cat, khis_aggregate, khis_basis, khis_visits_2025 = visits)
# 3. SHA oncology claims: entry rate (patients first seen per month, Jul-Sep 2025, x12) and annualised patients (x12/10), by ICD-11 category
src <- Sys.getenv("ONC_CLAIMS_CSV"); stopifnot(nzchar(src))
d <- fread(src, select = c("cr_id", "admission_date", "status", "icd_codes")); d[, `:=`(ad = as.Date(admission_date, "%d/%m/%Y"), icd4 = tolower(substr(icd_codes, 1, 4)))]
d <- d[!status %in% c("REJECTED", "DECLINE") & !is.na(ad) & grepl("^2[a-d]", icd4)]; d[, `:=`(ym = format(ad, "%Y-%m"), cat = cat_of(icd4))]
ent <- function(x) { p <- x[, .(ym = min(ym)), by = cr_id]; mean(c(sum(p$ym == "2025-07"), sum(p$ym == "2025-08"), sum(p$ym == "2025-09"))) * 12 }
t3 <- d[, .(claims_entry = round(ent(.SD)), claims_patients = round(uniqueN(cr_id) * 12 / 10)), by = cat] %>% as_tibble()
tot3 <- tibble(claims_entry = round(ent(d)), claims_patients = round(uniqueN(d$cr_id) * 12 / 10))
tab <- tibble(cat = lv) %>% left_join(t1, "cat") %>% left_join(t2, "cat") %>% left_join(t3, "cat") %>% mutate(across(where(is.numeric), ~ replace_na(.x, 0)))
tab <- tab %>% rowwise() %>% mutate(combined_median = round(median(c(tracker_adjusted, khis_aggregate, claims_entry))), low = min(tracker_adjusted, khis_aggregate, claims_entry),
  high = max(tracker_adjusted, khis_aggregate, claims_entry), mean_of_three = round(mean(c(tracker_adjusted, khis_aggregate, claims_entry)))) %>% ungroup()
tot <- tibble(cat = "TOTAL (sum of groups; claims = distinct patients)", tracker_adjusted = sum(tab$tracker_adjusted), khis_aggregate = sum(tab$khis_aggregate), khis_basis = "",
  khis_visits_2025 = sum(tab$khis_visits_2025), claims_entry = tot3$claims_entry, claims_patients = tot3$claims_patients,
  combined_median = round(median(c(sum(tab$tracker_adjusted), sum(tab$khis_aggregate), tot3$claims_entry))), low = min(sum(tab$tracker_adjusted), sum(tab$khis_aggregate), tot3$claims_entry),
  high = max(sum(tab$tracker_adjusted), sum(tab$khis_aggregate), tot3$claims_entry), mean_of_three = round(mean(c(sum(tab$tracker_adjusted), sum(tab$khis_aggregate), tot3$claims_entry))))
glob <- tibble(cat = c("Breast", "Cervical", "Prostate", "Colorectal", "Liver", "Oesophagus", "Stomach", "Ovary", "Head and neck", "Haematological", "Lung", "Skin", "Other cancers"),
               globocan = c(5822, 4294, 3601, 2525, 658, 2532, 1296, 857, 2443, 3311, 1017, 485, NA))
tab <- tab %>% left_join(glob, "cat"); tot$globocan <- 35867
final <- bind_rows(tab, tot) %>% transmute(`Cancer group` = cat, `KHIS tracker (adjusted)` = tracker_adjusted, `KHIS aggregate` = khis_aggregate, `Aggregate basis` = khis_basis,
  `SHA claims entry rate` = claims_entry, `SHA claims patients (annualised)` = claims_patients, `Combined (median of 3)` = combined_median, Low = low, High = high, `Mean of 3` = mean_of_three, `GLOBOCAN new cases` = globocan)
print(as.data.frame(final))
cat("\nCombined total as share of GLOBOCAN:", round(100 * tot$combined_median / 35867), "% (median); sum of group medians:", sum(tab$combined_median), "\n")
saveRDS(list(final = final, tab = tab, tot = tot), "Cache/cancer_total_three_sources.rds")
notes <- tibble(Note = c(
  "KHIS tracker: ICD-11 chapter 2 events (2A-2D) in Morbidity mode, scaled by the BoD methods (median of M1, M1b, M2, M3), 2023-2025 yearly average (2022 excluded: ICD-11 roll-out).",
  "KHIS aggregate (DHIS2): new cases for 2025 where reported separately (breast, cervical, prostate, colorectal, liver); other groups are new + revisit visits divided by 5.8 (median visits per new case of the five cancers), so they are indicative.",
  "SHA claims: entry rate = patients first appearing in the claims per month (Jul-Sep 2025) x 12; patients (annualised) = distinct patients in Jan-Oct 2025 x 12/10. The entry rate is the closer proxy for new cases.",
  "Combined = median of the three sources per group (Low and High are the min and max). A group with no source (e.g. claims for liver codes not present) enters as zero, which pulls the median down; read the range with it.",
  "The total adds the groups for the tracker and the aggregate; for claims it is the distinct-patient count, because one patient can appear in several groups.",
  "KHIS aggregate reporting began in 2024 and is incomplete (new cases are 21-40% of GLOBOCAN for the five cancers), so it is the floor of the three; the tracker covers reporting facilities only.",
  "Tracker 'Other cancers' includes ill-defined and unspecified neoplasm codes (2D), so the tracker total is not a pure count of confirmed primary cancers."))
wb <- loadWorkbook("Cancer_case_estimates.xlsx"); hs <- createStyle(textDecoration = "bold", fgFill = "#D9E2F3", wrapText = TRUE)
if ("Total_cases_3_sources" %in% names(wb)) removeWorksheet(wb, "Total_cases_3_sources"); addWorksheet(wb, "Total_cases_3_sources")
writeData(wb, "Total_cases_3_sources", "Total cancer cases a year: KHIS tracker + KHIS aggregate + SHA claims", startRow = 1)
writeData(wb, "Total_cases_3_sources", final, startRow = 2, headerStyle = hs)
writeData(wb, "Total_cases_3_sources", "Method and caveats", startRow = nrow(final) + 5); writeData(wb, "Total_cases_3_sources", notes, startRow = nrow(final) + 6, headerStyle = hs)
setColWidths(wb, "Total_cases_3_sources", 1:11, c(44, rep(16, 10))); freezePane(wb, "Total_cases_3_sources", firstActiveRow = 3, firstActiveCol = 2)
ord <- names(wb); neworder <- append(setdiff(ord, "Total_cases_3_sources"), "Total_cases_3_sources", after = match("Oncology_classes", ord)); worksheetOrder(wb) <- match(neworder, ord)
saveWorkbook(wb, "Cancer_case_estimates.xlsx", overwrite = TRUE); cat("workbook updated\n")
