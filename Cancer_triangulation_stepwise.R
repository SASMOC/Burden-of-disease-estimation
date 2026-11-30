# Stepwise triangulation. Step 1: tracker mortality (all methods) vs KNBS vital statistics.
# Step 2: tracker morbidity (all methods) vs DHIS2/KHIS aggregate. Step 3: every method's output vs GLOBOCAN, IHME GBD, SHA, KHIS treatment.
suppressMessages({library(tidyverse); library(data.table); library(openxlsx); library(readxl)})
source("R/00_setup.R"); source("R/01_helpers.R"); source("R/04_load_reference.R"); source("R/10_auto_update_bod.R")
dp <- dplyr::select
meth <- c("Unadjusted", "M1_Facility", "M1b_Level4_6", "M2_Catchment", "M3_BedCapacity", "M5_MOH718")
adjm <- c("M1_Facility", "M1b_Level4_6", "M2_Catchment", "M3_BedCapacity")
years <- 2022:2025
store <- readRDS(BOD_STORE); r <- bod_reference(years)
rec <- store %>% filter(Year %in% years, !is.na(county), !is.na(Final_Code), grepl("^2[a-d]", Final_Code)) %>% mutate(cond = substr(Final_Code, 1, 4))
res <- map_dfr(years, function(y) bod_classical(copy(rec[rec$Year == y, ]), r, y) %>% mutate(Year = y))
all_ <- res %>% group_by(Year, method) %>% summarise(cases = round(sum(cases)), deaths = round(sum(deaths)), .groups = "drop")
adj_ <- all_ %>% filter(method %in% adjm) %>% group_by(Year) %>% summarise(cases = round(median(cases)), deaths = round(median(deaths)), .groups = "drop") %>% mutate(method = "Adjusted median (M1,M1b,M2,M3)")
all_ <- bind_rows(all_, adj_)
five <- readRDS("Cache/cancer_tracker_methods_by_year.rds") %>% group_by(Year, method) %>% summarise(cases = sum(cases), deaths = sum(deaths), .groups = "drop") %>% filter(Year %in% years)
five_adj <- five %>% filter(method %in% adjm) %>% group_by(Year) %>% summarise(cases = round(median(cases)), deaths = round(median(deaths)), .groups = "drop") %>% mutate(method = "Adjusted median (M1,M1b,M2,M3)")
five <- bind_rows(five, five_adj)
# Bayesian (engine window average 2022-2025, per ICD code, sum over malignant codes; diverged fits excluded)
h <- readRDS("Cache/bod_estimates_history.rds") %>% filter(run_time == max(run_time), method == "Bayesian", grepl("^2[a-d]", tolower(icd_code)), metric %in% c("cases", "deaths"))
bay <- h %>% filter(estimate < 1e6) %>% group_by(metric) %>% summarise(v = round(sum(estimate)), n = n(), .groups = "drop")
bay_excl <- h %>% filter(estimate >= 1e6) %>% nrow()
cat("Bayesian all-malignant:", paste(bay$metric, bay$v), "| excluded diverged:", bay_excl, "\n")

# ---------------- Step 1: mortality vs KNBS ---------------------------------------------------------------------
knbs_fac <- c(`2022` = 5653, `2023` = 7699, `2024` = 8954); knbs_reg <- c(`2023` = 17200, `2024` = 19014); knbs_adj <- c(`2023` = 38137, `2024` = 42442)
m1 <- all_ %>% filter(Year %in% 2022:2024) %>% dplyr::select(Year, method, deaths) %>% pivot_wider(names_from = Year, values_from = deaths, names_prefix = "Tracker deaths ")
m1 <- m1 %>% mutate(`Ratio to KNBS facility 2022` = round(`Tracker deaths 2022` / knbs_fac["2022"], 2), `Ratio to KNBS facility 2023` = round(`Tracker deaths 2023` / knbs_fac["2023"], 2),
  `Ratio to KNBS facility 2024` = round(`Tracker deaths 2024` / knbs_fac["2024"], 2),
  `Mean absolute gap to KNBS facility (%)` = round(100 * rowMeans(cbind(abs(`Ratio to KNBS facility 2022` - 1), abs(`Ratio to KNBS facility 2023` - 1), abs(`Ratio to KNBS facility 2024` - 1))), 0),
  `Ratio to KNBS registered 2024` = round(`Tracker deaths 2024` / knbs_reg["2024"], 2)) %>%
  mutate(method = factor(method, c(meth, "Adjusted median (M1,M1b,M2,M3)"))) %>% arrange(method) %>% rename(Method = method)
m1_ref <- tibble(Method = c("KNBS facility cancer deaths", "KNBS registered (facility + community)", "KNBS scaled by completeness"),
  `Tracker deaths 2022` = c(knbs_fac["2022"], NA, NA), `Tracker deaths 2023` = c(knbs_fac["2023"], knbs_reg["2023"], knbs_adj["2023"]), `Tracker deaths 2024` = c(knbs_fac["2024"], knbs_reg["2024"], knbs_adj["2024"]))
print(as.data.frame(m1 %>% dplyr::select(Method, `Tracker deaths 2022`, `Tracker deaths 2023`, `Tracker deaths 2024`, `Mean absolute gap to KNBS facility (%)`)))
best_m <- m1 %>% filter(Method %in% meth) %>% arrange(`Mean absolute gap to KNBS facility (%)`) %>% slice(1)
cat("Closest single method to KNBS facility deaths:", as.character(best_m$Method), best_m$`Mean absolute gap to KNBS facility (%)`, "%\n")
# five-cancer deaths by method and share of all-cancer deaths
sh <- five %>% dplyr::select(Year, method, five_deaths = deaths) %>% left_join(all_ %>% dplyr::select(Year, method, all_deaths = deaths), c("Year", "method")) %>%
  filter(Year %in% 2023:2025, method %in% c(meth, "Adjusted median (M1,M1b,M2,M3)")) %>% mutate(share = round(100 * five_deaths / all_deaths, 1)) %>% dplyr::select(Year, method, five_deaths, all_deaths, share)

# ---------------- Step 2: morbidity vs DHIS2/KHIS aggregate ----------------------------------------------------------
kh_all <- tibble(Year = 2022:2024, `KHIS aggregate: all-cancer new patients (MOH 515/706D)` = c(14052, 15265, 8425))
kh_site <- tibble(Year = 2024:2025, `KHIS aggregate: five-cancer new cases` = c(2195, 5881))
m2a <- all_ %>% filter(Year %in% 2022:2024) %>% dplyr::select(Year, method, cases) %>% left_join(kh_all, "Year") %>%
  mutate(Ratio = round(cases / `KHIS aggregate: all-cancer new patients (MOH 515/706D)`, 2)) %>% dplyr::select(-`KHIS aggregate: all-cancer new patients (MOH 515/706D)`) %>%
  pivot_wider(names_from = Year, values_from = c(cases, Ratio), names_glue = "{.value} {Year}") %>% 
  mutate(method = factor(method, c(meth, "Adjusted median (M1,M1b,M2,M3)"))) %>% arrange(method) %>% rename(Method = method)
m2a <- m2a %>% dplyr::select(Method, `cases 2022`, `cases 2023`, `cases 2024`, `Ratio 2022`, `Ratio 2023`, `Ratio 2024`)
m2b <- five %>% filter(Year %in% 2024:2025) %>% dplyr::select(Year, method, cases) %>% left_join(kh_site, "Year") %>% mutate(Ratio = round(cases / `KHIS aggregate: five-cancer new cases`, 2)) %>% dplyr::select(-`KHIS aggregate: five-cancer new cases`) %>%
  pivot_wider(names_from = Year, values_from = c(cases, Ratio), names_glue = "{.value} {Year}") %>% mutate(method = factor(method, c(meth, "Adjusted median (M1,M1b,M2,M3)"))) %>% arrange(method) %>% rename(Method = method) %>%
  dplyr::select(Method, `cases 2024`, `cases 2025`, `Ratio 2024`, `Ratio 2025`)
print(as.data.frame(m2a)); print(as.data.frame(m2b))

# ---------------- Step 3: all method outputs vs other estimates -----------------------------------------------------------
avg <- function(d, y, v) d %>% filter(Year %in% y) %>% group_by(method) %>% summarise(v = round(mean(.data[[v]])), .groups = "drop")
mm <- c(meth, "Adjusted median (M1,M1b,M2,M3)")
mort_all <- avg(all_, 2023:2024, "deaths"); mort_five <- avg(five, 2023:2025, "deaths"); morb_all <- avg(all_, 2023:2025, "cases"); morb_five <- avg(five, 2023:2025, "cases")
step3 <- tibble(Method = mm) %>% left_join(mort_all %>% rename(Method = method, `Deaths, all cancers (2023-24 avg)` = v), "Method") %>% left_join(mort_five %>% rename(Method = method, `Deaths, five cancers (2023-25 avg)` = v), "Method") %>%
  left_join(morb_all %>% rename(Method = method, `Cases, all cancers (2023-25 avg)` = v), "Method") %>% left_join(morb_five %>% rename(Method = method, `Cases, five cancers (2023-25 avg)` = v), "Method")
step3 <- bind_rows(step3, tibble(Method = "Bayesian (engine window 2022-25, converged fits)", `Deaths, all cancers (2023-24 avg)` = bay$v[bay$metric == "deaths"], `Cases, all cancers (2023-25 avg)` = bay$v[bay$metric == "cases"]))
refs <- tibble(Method = c("GLOBOCAN 2024", "KNBS facility cancer deaths (2023-24 avg)", "KNBS registered cancer deaths (2023-24 avg)", "KNBS scaled by completeness (2023-24 avg)", "DHIS2/KHIS aggregate new cases (five cancers 2025; all-cancer 2023)", "SHA treatment patients (five cancers) / chemotherapy patients (all)", "KHIS treatment: chemotherapy patients 2025", "IHME GBD 2023 (prevalence only)"),
  `Deaths, all cancers (2023-24 avg)` = c(22888, 8327, 18107, 40290, NA, NA, NA, NA), `Deaths, five cancers (2023-25 avg)` = c(9762, NA, NA, NA, NA, NA, NA, NA),
  `Cases, all cancers (2023-25 avg)` = c(35867, NA, NA, NA, 15265, 80262, 28909, NA), `Cases, five cancers (2023-25 avg)` = c(16900, NA, NA, NA, 5881, 6190, NA, NA))
step3_full <- bind_rows(step3, refs)
# bridge from facility to all deaths: KNBS facility share of registered cancer deaths (2023-24) = 8,327 / 18,107
fac_share <- 8327 / 18107
step3_full$`Deaths, all cancers, scaled for community deaths (÷ KNBS facility share 46.0%)` <- ifelse(step3_full$Method %in% c(mm, "Bayesian (engine window 2022-25, converged fits)"), round(step3_full$`Deaths, all cancers (2023-24 avg)` / fac_share), NA)
gl <- list(); for (cn in names(step3_full)[-1]) { gref <- if (grepl("scaled for community", cn)) step3_full[[2]][step3_full$Method == "GLOBOCAN 2024"] else step3_full[[cn]][step3_full$Method == "GLOBOCAN 2024"]; step3_full[[paste0(cn, " | % of GLOBOCAN")]] <- round(100 * step3_full[[cn]] / gref) }
print(as.data.frame(step3_full[, 1:5]))
saveRDS(list(all_ = all_, five = five, m1 = m1, m2a = m2a, m2b = m2b, step3 = step3_full, bay = bay, sh = sh), "Cache/cancer_triangulation_stepwise.rds")

# ---------------- workbook ------------------------------------------------------------------------------------------------------
wb <- loadWorkbook("Cancer_case_estimates.xlsx"); hs <- createStyle(textDecoration = "bold", fgFill = "#D9E2F3", wrapText = TRUE)
for (n in c("Triangulation_1_mortality", "Triangulation_2_morbidity", "Triangulation_3_all_estimates")) if (n %in% names(wb)) removeWorksheet(wb, n)
n1 <- data.frame(Note = c("Step 1. Tracker mortality (Mortality-mode events, ICD-11 2A-2D malignant, all cancers) scaled by each method, compared with KNBS facility cancer deaths (like-for-like: the tracker records facility deaths).",
  "KNBS Kenya Vital Statistics Report 2024: facility cancer deaths 5,653 (2022), 7,699 (2023), 8,954 (2024); registered incl. community 17,200 (2023), 19,014 (2024); scaled by death-registration completeness 38,137 and 42,442 (45.1% and 44.8%).",
  "2022 = ICD-11 roll-out year (low coding). A ratio near 1.0 means the method reproduces KNBS facility deaths. Bayesian is the engine window average and is shown in Triangulation_3.",
  paste0("Closest single method over 2022-2024: ", as.character(best_m$Method), " (mean absolute gap ", best_m$`Mean absolute gap to KNBS facility (%)`, "%).")))
addWorksheet(wb, "Triangulation_1_mortality"); w <- "Triangulation_1_mortality"
writeData(wb, w, "Step 1: tracker mortality by method vs KNBS (all cancers)", startRow = 1); writeData(wb, w, m1, startRow = 2, headerStyle = hs)
writeData(wb, w, "KNBS reference deaths", startRow = 12); writeData(wb, w, m1_ref, startRow = 13, headerStyle = hs)
writeData(wb, w, "Five cancers' share of all-cancer deaths by method (GLOBOCAN: 42.6%)", startRow = 19); writeData(wb, w, sh, startRow = 20, headerStyle = hs)
writeData(wb, w, n1, startRow = 20 + nrow(sh) + 3, headerStyle = hs); setColWidths(wb, w, 1:12, 22)
n2 <- data.frame(Note = c("Step 2. Tracker morbidity (Morbidity-mode events) scaled by each method, compared with the DHIS2/KHIS aggregate new-case counts.",
  "All cancers 2022-2024: KHIS 'Total number of new cancer patients' (age-banded MOH 515/706D element, phased out after 2023, so 2024 is low). Five cancers 2024-2025: site-specific new cases (reporting began 2024, so 2024 is partial).",
  "KHIS aggregate new cases are facility-reported and under-reported; ratios above 1 mean the tracker method recovers more cases than KHIS captured."))
addWorksheet(wb, "Triangulation_2_morbidity"); w <- "Triangulation_2_morbidity"
writeData(wb, w, "Step 2a: all cancers, tracker cases by method vs KHIS aggregate", startRow = 1); writeData(wb, w, m2a, startRow = 2, headerStyle = hs); writeData(wb, w, kh_all, startRow = 12, headerStyle = hs)
writeData(wb, w, "Step 2b: five cancers, tracker cases by method vs KHIS aggregate site-specific new cases", startRow = 18); writeData(wb, w, m2b, startRow = 19, headerStyle = hs); writeData(wb, w, kh_site, startRow = 29, headerStyle = hs)
writeData(wb, w, n2, startRow = 34, headerStyle = hs); setColWidths(wb, w, 1:9, 24)
n3 <- data.frame(Note = c("Step 3. Every method's output beside the other estimates. Percent columns are relative to GLOBOCAN 2024 for the same measure.",
  "Mortality: methods are validated against KNBS in Step 1; morbidity against DHIS2/KHIS in Step 2; both are then placed beside GLOBOCAN, SHA, KHIS treatment and IHME GBD (prevalence only; incidence and deaths not yet exported).",
  "Bayesian: engine window average 2022-2025 over converged ICD codes; diverged fits (value above 1,000,000) are excluded."))
addWorksheet(wb, "Triangulation_3_all_estimates"); w <- "Triangulation_3_all_estimates"
writeData(wb, w, "Step 3: all methods and sources side by side", startRow = 1); writeData(wb, w, step3_full, startRow = 2, headerStyle = hs); writeData(wb, w, n3, startRow = nrow(step3_full) + 5, headerStyle = hs)
setColWidths(wb, w, 1, 62); setColWidths(wb, w, 2:12, 18)
saveWorkbook(wb, "Cancer_case_estimates.xlsx", overwrite = TRUE)
