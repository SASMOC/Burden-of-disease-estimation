# Tracker method-adjusted averages excluding 2022 (ICD-11 roll-out year, under-reported).
suppressMessages({library(dplyr); library(tidyr); library(openxlsx)})
o <- readRDS("Cache/cancer_tracker_methods_by_year.rds")
adj <- c("M1_Facility", "M1b_Level4_6", "M2_Catchment", "M3_BedCapacity")
yr_med <- function(m) o %>% filter(method %in% adj) %>% group_by(cancer, Year) %>%
  summarise(v = median(.data[[m]]), .groups = "drop")
glob <- tribble(~Cancer, ~gc, ~gd, "Breast", 5822, 2882, "Cervical", 4294, 2606, "Prostate", 3601, 2199, "Colorectal", 2525, 1481, "Liver", 658, 594)
mk <- function(m, g) {
  un <- o %>% filter(method == "Unadjusted", Year %in% 2023:2025) %>% group_by(cancer) %>% summarise(Unadjusted_avg = round(mean(.data[[m]])), .groups = "drop")
  ad <- yr_med(m) %>% filter(Year %in% 2023:2025) %>% group_by(cancer) %>% summarise(Adjusted_median_avg = round(mean(v)), Lowest_year = min(v), Highest_year = max(v), .groups = "drop")
  r <- left_join(un, ad, "cancer") %>% rename(Cancer = cancer) %>% left_join(glob %>% dplyr::select(Cancer, GLOBOCAN = all_of(g)), "Cancer")
  r <- bind_rows(r, r %>% summarise(Cancer = "Five cancers", across(-Cancer, sum)))
  r %>% mutate(`Adjusted as share of GLOBOCAN` = round(Adjusted_median_avg / GLOBOCAN, 2))
}
cases <- mk("cases", "gc"); deaths <- mk("deaths", "gd")
print(as.data.frame(cases)); print(as.data.frame(deaths))
notes <- data.frame(Note = c("2022 excluded: ICD-11 was rolled out in Kenya in 2022, so few cases were reported with an ICD-11 code that year. It is a ramp-up year, not a low-burden year.",
  "2023-2025 = three full years after roll-out. Adjusted median = median of M1, M1b, M2 and M3 each year, then averaged. 2026 is a partial year (4 months) and is excluded.",
  "The BoD engine window (2022-2025) therefore understates annual cases; 2023-2025 is the better window for cancers."))
wb <- loadWorkbook("Cancer_case_estimates.xlsx"); hs <- createStyle(textDecoration = "bold", fgFill = "#D9E2F3", wrapText = TRUE)
if ("Tracker_avg_2023_2025" %in% names(wb)) removeWorksheet(wb, "Tracker_avg_2023_2025")
addWorksheet(wb, "Tracker_avg_2023_2025")
writeData(wb, "Tracker_avg_2023_2025", "Cases a year, 2023-2025 average (excl. 2022 ICD-11 roll-out year)", startRow = 1); writeData(wb, "Tracker_avg_2023_2025", cases, startRow = 2, headerStyle = hs)
writeData(wb, "Tracker_avg_2023_2025", "Deaths a year, 2023-2025 average", startRow = 11); writeData(wb, "Tracker_avg_2023_2025", deaths, startRow = 12, headerStyle = hs)
writeData(wb, "Tracker_avg_2023_2025", notes, startRow = 21, headerStyle = hs); setColWidths(wb, "Tracker_avg_2023_2025", 1:8, 22)
# flag 2022 on the by-year sheet
if ("Tracker_methods_by_year" %in% names(wb)) writeData(wb, "Tracker_methods_by_year", "NOTE: 2022 = ICD-11 roll-out year; few cases were coded and reported. Use 2023-2025 (see Tracker_avg_2023_2025).", startRow = 40, startCol = 1)
saveWorkbook(wb, "Cancer_case_estimates.xlsx", overwrite = TRUE)
