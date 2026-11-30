# IHME GBD 2023 check on the three-source totals. IHME gives prevalence only (no incidence), so it is compared on prevalence and, via the GLOBOCAN
# incidence:prevalence ratio, converted to implied annual new cases.
suppressMessages({library(tidyverse); library(openxlsx)}); options(width = 200)
r <- readRDS("Cache/cancer_total_three_sources.rds")$tab
ih <- tibble(cat = c("Breast", "Cervical", "Prostate", "Colorectal", "Liver"), ihme_prev = c(72436.76, 57204.28, 11809.85, 9569.14, 1712.74),
             g_inc = c(5822, 4294, 3601, 2525, 658), g_prev = c(13271, 11794, 6198, 5232, 951))
x <- ih %>% left_join(r %>% dplyr::select(cat, tracker_adjusted, khis_aggregate, claims_entry, combined_median), "cat") %>%
  mutate(ihme_implied_new = round(ihme_prev * g_inc / g_prev), ihme_prev_per_globocan_prev = round(ihme_prev / g_prev, 1), ihme_prev_per_combined_case = round(ihme_prev / combined_median, 1))
tot <- x %>% summarise(across(c(ihme_prev, g_inc, g_prev, tracker_adjusted, khis_aggregate, claims_entry, combined_median, ihme_implied_new), sum)) %>% mutate(cat = "Five cancers", ihme_prev_per_globocan_prev = round(ihme_prev / g_prev, 1), ihme_prev_per_combined_case = round(ihme_prev / combined_median, 1))
all <- tibble(cat = "All cancers (IHME 238,841; GLOBOCAN 35,867 / 76,165)", ihme_prev = 238840.95, g_inc = 35867, g_prev = 76165, ihme_implied_new = round(238840.95 * 35867 / 76165), ihme_prev_per_globocan_prev = round(238840.95 / 76165, 1))
out <- bind_rows(x, tot, all) %>% transmute(`Cancer group` = cat, `IHME 2023 prevalence` = round(ihme_prev), `GLOBOCAN 5-yr prevalence` = g_prev, `IHME / GLOBOCAN prevalence` = ihme_prev_per_globocan_prev,
  `IHME-implied new cases` = ihme_implied_new, `GLOBOCAN new cases` = g_inc, `KHIS tracker (adjusted)` = tracker_adjusted, `KHIS aggregate` = khis_aggregate, `SHA claims entry` = claims_entry, `Combined (median of 3)` = combined_median)
print(as.data.frame(out))
wb <- loadWorkbook("Cancer_case_estimates.xlsx"); s <- "Total_cases_3_sources"; hs <- createStyle(textDecoration = "bold", fgFill = "#D9E2F3", wrapText = TRUE)
r0 <- 30; writeData(wb, s, "IHME GBD 2023 check (prevalence only; converted to implied new cases with the GLOBOCAN incidence:prevalence ratio)", startRow = r0)
writeData(wb, s, out, startRow = r0 + 1, headerStyle = hs)
writeData(wb, s, data.frame(Note = c("IHME reports prevalence (all ages, both sexes, 2023) and no incidence, so it cannot be set directly beside new cases.",
  "IHME prevalence is about 4 times the GLOBOCAN 5-year prevalence for the five cancers (and 3.1 times for all cancers): IHME counts people living with cancer over a longer period, so the implied new cases are an upper bound, not an estimate.",
  "Use IHME for the relative burden by site (breast and cervical dominate) and as a ceiling; the three Kenyan sources and GLOBOCAN are closer to annual new cases.")), startRow = r0 + 12, headerStyle = hs)
saveWorkbook(wb, "Cancer_case_estimates.xlsx", overwrite = TRUE)
