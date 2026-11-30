# Triangulated cases by cancer type: the larger of tracker (adjusted), SHA claims first-time patients and KHIS aggregate new cases (2025).
suppressMessages({library(tidyverse); library(data.table); library(openxlsx)}); options(width = 200)
tk <- readRDS("Cache/cancer_oncology_classes.rds")$tk
grp_of <- function(c) case_when(grepl("^2c6", c) ~ "Breast cancer", grepl("^2c77", c) ~ "Cervical cancer", grepl("^2c82", c) ~ "Prostate cancer", grepl("^2b9[0-2]", c) ~ "Colorectal cancer", grepl("^2c12", c) ~ "Liver cancer", TRUE ~ toupper(c))
khis <- tibble(unit = c("Breast cancer", "Cervical cancer", "Prostate cancer", "Colorectal cancer", "Liver cancer"), khis_new_2025 = c(2234, 1700, 1238, 522, 187))
src <- Sys.getenv("ONC_CLAIMS_CSV"); stopifnot(nzchar(src))
d <- fread(src, select = c("cr_id", "admission_date", "status", "icd_codes", "specific_cancer")); d[, `:=`(ad = as.Date(admission_date, "%d/%m/%Y"), icd4 = tolower(substr(icd_codes, 1, 4)))]
d <- d[!status %in% c("REJECTED", "DECLINE") & !is.na(ad) & grepl("^2[a-d]", icd4)]; d[, `:=`(ym = format(ad, "%Y-%m"), unit = grp_of(icd4))]
lab <- d[!unit %in% khis$unit, .N, by = .(unit, specific_cancer)][order(unit, -N)][, .(label = specific_cancer[1]), by = unit]
fp <- d[, .(ym = min(ym)), by = .(cr_id, unit)][ym %in% c("2025-07", "2025-08", "2025-09"), .N, by = unit][, .(unit, sha_first_time = round(N / 3 * 12))]
t1 <- tk %>% mutate(unit = grp_of(cond)) %>% group_by(unit) %>% summarise(tracker = round(sum(tk_cases)), tracker_deaths = round(sum(tk_deaths)), .groups = "drop")
x <- full_join(t1, as_tibble(fp), "unit") %>% left_join(khis, "unit") %>% left_join(as_tibble(lab), "unit") %>% mutate(across(c(tracker, sha_first_time, tracker_deaths), ~ replace_na(.x, 0)))
x <- x %>% rowwise() %>% mutate(triangulated = max(tracker, sha_first_time, khis_new_2025, na.rm = TRUE),
  source_used = c("Tracker", "SHA claims", "KHIS aggregate")[which.max(c(tracker, sha_first_time, replace_na(khis_new_2025, -1)))]) %>% ungroup() %>%
  mutate(`Cancer type` = ifelse(unit %in% khis$unit, unit, ifelse(is.na(label), paste("ICD-11", unit, "(no claims label)"), paste0(label, " (", unit, ")")))) %>% arrange(desc(triangulated))
tot <- x %>% summarise(across(c(tracker, sha_first_time, khis_new_2025, triangulated), ~ sum(.x, na.rm = TRUE)))
res <- bind_rows(x %>% transmute(`Cancer type`, `Tracker adjusted` = tracker, `SHA first-time patients a year` = sha_first_time, `KHIS aggregate new 2025` = khis_new_2025, `TRIANGULATED (larger)` = triangulated, `Source used` = source_used),
  tibble(`Cancer type` = "TOTAL", `Tracker adjusted` = tot$tracker, `SHA first-time patients a year` = tot$sha_first_time, `KHIS aggregate new 2025` = tot$khis_new_2025, `TRIANGULATED (larger)` = tot$triangulated))
print(as.data.frame(head(res, 25))); cat("types:", nrow(x), " total triangulated:", tot$triangulated, "\n"); print(table(x$source_used)); print(as.data.frame(x %>% filter(unit %in% khis$unit) %>% dplyr::select(unit, tracker, sha_first_time, khis_new_2025, triangulated)))
notes <- tibble(Note = c("Rule applied: for each cancer type the triangulated cases are the largest of the adjusted tracker, SHA first-time patients (Jul-Sep 2025 x 12) and, where reported, KHIS aggregate new cases 2025.",
  "Breast, cervical, prostate, colorectal and liver are compared as groups (all their ICD-11 codes together) because KHIS aggregate reports them only at that level; all other types are per ICD-11 code.",
  "Taking the larger value always favours the highest source, so the total is an upper-leaning figure. Known inflators: SHA hypopharyngeal (catch-all for head and neck) and prostate (benign procedures may be coded as cancer).",
  "SHA first-time patients are patients first seen in the claims; they can include people diagnosed earlier but new to SHA, so they are not guaranteed to be incident cases. KHIS aggregate 2025 reporting is incomplete."))
wb <- loadWorkbook("Cancer_case_estimates.xlsx"); hs <- createStyle(textDecoration = "bold", fgFill = "#D9E2F3", wrapText = TRUE); s <- "Triangulated_max"
if (s %in% names(wb)) removeWorksheet(wb, s); addWorksheet(wb, s)
writeData(wb, s, "Triangulated cases a year by cancer type: larger of tracker, SHA claims and KHIS aggregate", startRow = 1); writeData(wb, s, res, startRow = 2, headerStyle = hs)
writeData(wb, s, notes, startRow = nrow(res) + 5, headerStyle = hs); setColWidths(wb, s, 1:6, c(52, 16, 18, 18, 18, 16)); freezePane(wb, s, firstActiveRow = 3, firstActiveCol = 2)
ord <- names(wb); neworder <- append(setdiff(ord, s), s, after = match("Cases_by_cancer_type", ord)); worksheetOrder(wb) <- match(neworder, ord)
saveWorkbook(wb, "Cancer_case_estimates.xlsx", overwrite = TRUE)
saveRDS(x, "Cache/cancer_triangulated_max.rds")
