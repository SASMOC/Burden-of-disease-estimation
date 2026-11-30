# Tracker-based cancer cases and deaths adjusted by the seven BoD methods (R/10_auto_update_bod.R),
# read from the engine's latest run in Cache/bod_estimates_history.rds, compared with GLOBOCAN 2024.
suppressMessages({library(dplyr); library(tidyr); library(openxlsx)})
h <- readRDS("Cache/bod_estimates_history.rds")
x <- h %>% mutate(code = tolower(icd_code),
    cancer = case_when(grepl("^2c82", code) ~ "Prostate", grepl("^2c6", code) ~ "Breast", grepl("^2b9[0-2]", code) ~ "Colorectal",
                       grepl("^2c12", code) ~ "Liver", grepl("^2c77", code) ~ "Cervical")) %>%
  filter(!is.na(cancer), run_time == max(run_time), metric %in% c("cases", "deaths", "yll"))
window <- unique(x$window)
meth <- c("Unadjusted", "M1_Facility", "M1b_Level4_6", "M2_Catchment", "M3_BedCapacity", "M5_MOH718", "Bayesian")
by_code <- x %>% select(cancer, icd_code, condition, method, metric, estimate) %>%
  mutate(estimate = round(estimate)) %>% pivot_wider(names_from = c(metric, method), values_from = estimate, names_sep = " | ")

tot <- x %>% group_by(cancer, method, metric) %>% summarise(v = round(sum(estimate, na.rm = TRUE)), .groups = "drop") %>%
  mutate(v = ifelse(method == "Bayesian" & ((cancer == "Colorectal" & metric == "cases") | (cancer == "Prostate" & metric == "deaths")), NA, v))
wide <- function(m) tot %>% filter(metric == m) %>% select(-metric) %>% pivot_wider(names_from = method, values_from = v) %>%
  select(Cancer = cancer, all_of(meth))
glob <- tribble(~Cancer, ~gc, ~gd, "Breast", 5822, 2882, "Cervical", 4294, 2606, "Prostate", 3601, 2199, "Colorectal", 2525, 1481, "Liver", 658, 594)
cases <- wide("cases") %>% left_join(glob %>% select(Cancer, `GLOBOCAN 2024 new cases` = gc), "Cancer")
deaths <- wide("deaths") %>% left_join(glob %>% select(Cancer, `GLOBOCAN 2024 deaths` = gd), "Cancer")
yll <- wide("yll")
adj <- c("M1_Facility", "M1b_Level4_6", "M2_Catchment", "M3_BedCapacity")
rng <- function(d, g) d %>% rowwise() %>% mutate(`Adjusted range (M1, M1b, M2, M3) low` = min(c_across(all_of(adj))),
    `Adjusted range high` = max(c_across(all_of(adj))), `Adjusted median` = median(c_across(all_of(adj)))) %>% ungroup() %>%
  mutate(`Median as share of GLOBOCAN` = round(`Adjusted median` / .data[[g]], 2))
cases <- rng(cases, "GLOBOCAN 2024 new cases"); deaths <- rng(deaths, "GLOBOCAN 2024 deaths")
print(as.data.frame(cases), right = FALSE); print(as.data.frame(deaths), right = FALSE)

notes <- data.frame(Note = c(
  paste0("Annual average over the engine window ", window, "; latest run ", format(max(h$run_time)), ". Tracker events (df_dfs / Cache/bod_store.rds), ICD-11 codes grouped to site."),
  "Unadjusted = raw tracker counts. M1 = cases / facility reporting weight; M1b = level 4-6 weight; M2 = catchment-population weight; M3 = bed-capacity weight; M5 = MOH 718 inpatient reporting rate; Bayesian = INLA BYM2 model on M1-adjusted counts (R/10_auto_update_bod.R).",
  "Bayesian colorectal cases (about 2e27) is a diverged fit and Bayesian prostate deaths (0) is implausible against 404 under M1; both are blanked and should be refit.",
  "M5_MOH718 inflates cases 4-11x over unadjusted (e.g. breast 7,702, cervical 10,996) because its weight is the MOH 718 reporting rate; treat as an upper outlier, not a central estimate.",
  "DALYs and YLD are not given: config/disability_weights.csv has no cancer entries, so the engine returns zero. YLL is shown instead.",
  "Cases = tracker Morbidity-mode events scaled by each method; deaths = Mortality-mode events scaled likewise."))
wb <- loadWorkbook("Cancer_case_estimates.xlsx"); hs <- createStyle(textDecoration = "bold", fgFill = "#D9E2F3", wrapText = TRUE)
for (n in c("Tracker_methods", "Tracker_methods_by_code")) if (n %in% names(wb)) removeWorksheet(wb, n)
addWorksheet(wb, "Tracker_methods")
writeData(wb, "Tracker_methods", "Cases a year (tracker morbidity, method-adjusted)", startRow = 1); writeData(wb, "Tracker_methods", cases, startRow = 2, headerStyle = hs)
writeData(wb, "Tracker_methods", "Deaths a year (tracker mortality, method-adjusted)", startRow = 10); writeData(wb, "Tracker_methods", deaths, startRow = 11, headerStyle = hs)
writeData(wb, "Tracker_methods", "Years of life lost a year", startRow = 19); writeData(wb, "Tracker_methods", yll, startRow = 20, headerStyle = hs)
writeData(wb, "Tracker_methods", notes, startRow = 28, headerStyle = hs); setColWidths(wb, "Tracker_methods", 1:15, 16)
addWorksheet(wb, "Tracker_methods_by_code"); writeData(wb, "Tracker_methods_by_code", by_code, headerStyle = hs); setColWidths(wb, "Tracker_methods_by_code", 1:ncol(by_code), 16)
saveWorkbook(wb, "Cancer_case_estimates.xlsx", overwrite = TRUE)
