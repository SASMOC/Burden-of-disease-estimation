# Tracker cancer cases/deaths by YEAR under the BoD methods (reuses bod_classical from R/10_auto_update_bod.R).
suppressMessages({library(tidyverse); library(data.table); library(openxlsx)})
source("R/00_setup.R"); source("R/01_helpers.R"); source("R/04_load_reference.R"); source("R/10_auto_update_bod.R")

store <- readRDS(BOD_STORE)
years <- 2022:2026
r <- bod_reference(years)
site <- function(code) case_when(grepl("^2c82", code) ~ "Prostate", grepl("^2c6", code) ~ "Breast", grepl("^2b9[0-2]", code) ~ "Colorectal",
                                 grepl("^2c12", code) ~ "Liver", grepl("^2c77", code) ~ "Cervical")
rec <- store %>% filter(Year %in% years, !is.na(county), !is.na(Final_Code), !is.na(site(Final_Code))) %>%
  mutate(cond = substr(Final_Code, 1, 4), cancer = site(Final_Code))
months <- store %>% filter(Year == 2026, !is.na(DateTime)) %>% summarise(m = n_distinct(format(DateTime, "%m"))) %>% pull(m)
cat("2026 months of data:", months, "\n")

res <- map_dfr(years, function(y) {
  cl <- bod_classical(copy(rec[rec$Year == y, ]), r, y)
  cl %>% mutate(Year = y, cancer = site(cond))
})
out <- res %>% group_by(cancer, Year, method) %>%
  summarise(cases = round(sum(cases)), deaths = round(sum(deaths)), yll = round(sum(yll)), .groups = "drop")
meth <- c("Unadjusted", "M1_Facility", "M1b_Level4_6", "M2_Catchment", "M3_BedCapacity", "M5_MOH718")
wide <- function(m) out %>% dplyr::select(cancer, Year, method, v = all_of(m)) %>% pivot_wider(names_from = method, values_from = v) %>%
  dplyr::select(Cancer = cancer, Year, all_of(meth)) %>% arrange(Cancer, Year) %>%
  rowwise() %>% mutate(`Adjusted median (M1, M1b, M2, M3)` = median(c(M1_Facility, M1b_Level4_6, M2_Catchment, M3_BedCapacity))) %>% ungroup() %>%
  mutate(Note = ifelse(Year == 2026, paste0("partial year (", months, " months)"), ""))
cases <- wide("cases"); deaths <- wide("deaths"); yll <- wide("yll")
options(width = 220); print(as.data.frame(cases)); print(as.data.frame(deaths))

tot <- function(d) d %>% group_by(Year) %>% summarise(across(c(all_of(meth), `Adjusted median (M1, M1b, M2, M3)`), sum), .groups = "drop") %>% mutate(Cancer = "Five cancers", .before = 1)
glob <- data.frame(Cancer = c("Breast", "Cervical", "Prostate", "Colorectal", "Liver"), GLOBOCAN_cases = c(5822, 4294, 3601, 2525, 658), GLOBOCAN_deaths = c(2882, 2606, 2199, 1481, 594))
notes <- data.frame(Note = c("Annual tracker cases (Morbidity mode) and deaths (Mortality mode) scaled by each method, computed one calendar year at a time with bod_classical() from R/10_auto_update_bod.R.",
  "Adjusted median = median of M1 Facility, M1b Level 4-6, M2 Catchment and M3 Bed capacity. M5 (MOH 718) is shown but is an upper outlier.",
  "2026 is a partial year. The Bayesian model is not refit by year.", "Reference weights for 2026 reuse the latest year available in the reference tables."))
wb <- loadWorkbook("Cancer_case_estimates.xlsx"); hs <- createStyle(textDecoration = "bold", fgFill = "#D9E2F3", wrapText = TRUE)
if ("Tracker_methods_by_year" %in% names(wb)) removeWorksheet(wb, "Tracker_methods_by_year")
addWorksheet(wb, "Tracker_methods_by_year")
writeData(wb, "Tracker_methods_by_year", "Cases by year (tracker morbidity, method-adjusted)", startRow = 1); writeData(wb, "Tracker_methods_by_year", bind_rows(cases, tot(cases) %>% mutate(Note = "")), startRow = 2, headerStyle = hs)
r2 <- 2 + nrow(cases) + 6
writeData(wb, "Tracker_methods_by_year", "Deaths by year (tracker mortality, method-adjusted)", startRow = r2); writeData(wb, "Tracker_methods_by_year", bind_rows(deaths, tot(deaths) %>% mutate(Note = "")), startRow = r2 + 1, headerStyle = hs)
r3 <- r2 + nrow(deaths) + 7
writeData(wb, "Tracker_methods_by_year", "Years of life lost by year", startRow = r3); writeData(wb, "Tracker_methods_by_year", yll, startRow = r3 + 1, headerStyle = hs)
writeData(wb, "Tracker_methods_by_year", glob, startRow = r3 + nrow(yll) + 4, headerStyle = hs)
writeData(wb, "Tracker_methods_by_year", notes, startRow = r3 + nrow(yll) + 12, headerStyle = hs)
setColWidths(wb, "Tracker_methods_by_year", 1:11, 16)
saveWorkbook(wb, "Cancer_case_estimates.xlsx", overwrite = TRUE)
saveRDS(out, "Cache/cancer_tracker_methods_by_year.rds")
