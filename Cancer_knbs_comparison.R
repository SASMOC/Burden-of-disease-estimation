# Counter-check of cancer deaths against the KNBS Kenya Vital Statistics Report 2024 (CRVS), with the
# death-registration completeness (reporting rate) factored in. Source: knbs.or.ke/wp-content/uploads/2025/06/Kenya-Vital-Statistics-Report-2024.pdf
suppressMessages({library(tidyverse); library(data.table); library(openxlsx)})
source("R/00_setup.R"); source("R/01_helpers.R"); source("R/04_load_reference.R"); source("R/10_auto_update_bod.R")

# ---- KNBS Vital Statistics Report 2024 (transcribed from Tables 3.7-3.9, 6.1-6.3, 6.29) ------------
fac <- tribble(~Year, ~Male, ~Female, ~Both, 2020, 3049, 3029, 6078, 2021, 2899, 2844, 5743, 2022, 2679, 2974, 5653, 2023, 3758, 3940, 7699, 2024, 4456, 4498, 8954)
com <- tribble(~Year, ~Male, ~Female, ~Both, 2023, 4961, 4540, 9501, 2024, 5322, 4738, 10060)
comp <- tribble(~Year, ~Registered_Male, ~Registered_Female, ~Registered_Total, ~Expected_Total, ~Comp_Male, ~Comp_Female, ~Comp_Total,
  2020, 104832, 80553, 185385, 438095, 42.5, 42.1, 42.3, 2021, 131599, 100345, 231944, 443252, 52.9, 51.6, 52.3,
  2022, 120357, 92853, 213210, 448249, 47.9, 47.1, 47.6, 2023, 115506, 90221, 205727, 455814, 45.5, 44.6, 45.1, 2024, 115242, 91173, 206415, 460585, 45.0, 44.5, 44.8)
caused <- tribble(~Year, ~Facility_cause_coded, ~Community_cause_coded, 2023, 112845, 92880, 2024, 113379, 93038)  # deaths with a cause (Tables 6.1, 6.29)
glob_d <- c(Male = 9327, Female = 13561, Both = 22888)
reg <- full_join(fac %>% rename_with(~ paste0("Facility_", .x), -Year), com %>% rename_with(~ paste0("Community_", .x), -Year), "Year") %>%
  left_join(comp, "Year") %>% left_join(caused, "Year") %>% filter(Year %in% 2023:2024) %>%
  mutate(Registered_cancer_Male = Facility_Male + Community_Male, Registered_cancer_Female = Facility_Female + Community_Female, Registered_cancer_Both = Facility_Both + Community_Both,
         Cancer_share_of_cause_coded_deaths = round(100 * Registered_cancer_Both / (Facility_cause_coded + Community_cause_coded), 2),
         Completeness_adj_Male = round(Registered_cancer_Male / (Comp_Male / 100)), Completeness_adj_Female = round(Registered_cancer_Female / (Comp_Female / 100)),
         Completeness_adj_Both = round(Registered_cancer_Both / (Comp_Total / 100)),
         Cancer_share_of_expected_deaths_GLOBOCAN = round(100 * 22888 / Expected_Total, 2))
print(as.data.frame(reg %>% dplyr::select(Year, Registered_cancer_Both, Comp_Total, Completeness_adj_Both, Cancer_share_of_cause_coded_deaths, Cancer_share_of_expected_deaths_GLOBOCAN)))

# ---- tracker: all malignant (ICD-11 2A-2D) deaths, method-adjusted, by year -----------------------------
store <- readRDS(BOD_STORE); years <- 2022:2025
r <- bod_reference(years)
rec <- store %>% filter(Year %in% years, !is.na(county), !is.na(Final_Code), grepl("^2[a-d]", Final_Code)) %>% mutate(cond = substr(Final_Code, 1, 4))
res <- map_dfr(years, function(y) bod_classical(copy(rec[rec$Year == y, ]), r, y) %>% mutate(Year = y))
adjm <- c("M1_Facility", "M1b_Level4_6", "M2_Catchment", "M3_BedCapacity")
trk <- res %>% group_by(Year, method) %>% summarise(cases = sum(cases), deaths = sum(deaths), .groups = "drop")
trk_y <- trk %>% filter(method %in% adjm) %>% group_by(Year) %>% summarise(Tracker_adj_deaths = round(median(deaths)), Tracker_adj_cases = round(median(cases)), .groups = "drop") %>%
  left_join(trk %>% filter(method == "Unadjusted") %>% transmute(Year, Tracker_unadj_deaths = round(deaths), Tracker_unadj_cases = round(cases)), "Year") %>%
  left_join(fac %>% transmute(Year, KNBS_facility_cancer_deaths = Both), "Year") %>%
  mutate(Tracker_adj_to_KNBS_facility = round(Tracker_adj_deaths / KNBS_facility_cancer_deaths, 2), Tracker_unadj_to_KNBS_facility = round(Tracker_unadj_deaths / KNBS_facility_cancer_deaths, 2))
print(as.data.frame(trk_y))
# five cancers' share of all-cancer deaths: tracker vs GLOBOCAN
five <- readRDS("Cache/cancer_tracker_methods_by_year.rds") %>% filter(method %in% adjm, Year %in% 2023:2025) %>% group_by(cancer, Year) %>% summarise(d = median(deaths), .groups = "drop") %>% group_by(Year) %>% summarise(five = sum(d))
share <- trk_y %>% filter(Year %in% 2023:2025) %>% left_join(five, "Year") %>% mutate(Five_cancer_share_of_all_cancer_deaths_tracker = round(100 * five / Tracker_adj_deaths, 1))
print(as.data.frame(share %>% dplyr::select(Year, Tracker_adj_deaths, five, Five_cancer_share_of_all_cancer_deaths_tracker)))
# sex and age counter-checks (tracker all-malignant unadjusted deaths)
mm <- store %>% filter(Year %in% 2023:2025, grepl("^2[a-d]", Final_Code), mode == "Mortality")
sexs <- mm %>% filter(gender %in% c("male", "female")) %>% count(gender) %>% mutate(share = round(100 * n / sum(n), 1))
age <- mm %>% mutate(a = case_when(age_group %in% c("30-34", "35-39", "40-44", "45-49") ~ "30-49", age_group %in% c("50-54", "55-59") ~ "50-59", age_group %in% c("60-64", "65-69", "70-74", "75-79", "80+") ~ "60+", TRUE ~ "<30")) %>% count(a) %>% mutate(share = round(100 * n / sum(n), 1))
print(sexs); print(age)
# ---- county: completeness vs tracker cancer deaths -------------------------------------------------------
cc <- readRDS("Cache/knbs_county_completeness_2024.rds") %>% mutate(key = gsub("[^a-z]", "", tolower(county)), key = ifelse(key == "nairobicity", "nairobi", key))
tc <- store %>% filter(Year %in% 2023:2025, grepl("^2[a-d]", Final_Code), mode == "Mortality", !is.na(county)) %>% mutate(key = gsub("[^a-z]", "", tolower(county)), key = ifelse(key == "nairobicity", "nairobi", key)) %>% count(key, name = "tracker_cancer_deaths_3yr")
pop <- read.csv("Population per county,sex,age group.csv") %>% filter(year == 2025) %>% group_by(county) %>% summarise(pop = sum(population), .groups = "drop") %>% mutate(key = gsub("[^a-z]", "", tolower(gsub("-\n", "-", county))), key = ifelse(key == "nairobicity", "nairobi", key))
ct <- cc %>% left_join(tc, "key") %>% left_join(pop %>% dplyr::select(key, pop), "key") %>% mutate(tracker_cancer_deaths_3yr = replace_na(tracker_cancer_deaths_3yr, 0), per100k_yr = round(1e5 * tracker_cancer_deaths_3yr / 3 / pop, 2))
rho <- cor(ct$completeness, ct$per100k_yr, method = "spearman"); cat("Spearman completeness vs tracker cancer deaths per 100k:", round(rho, 2), "\n")
hi <- ct %>% filter(completeness >= 50) ; lo <- ct %>% filter(completeness < 25)
cat("counties >=50% completeness:", nrow(hi), "mean tracker deaths/100k", round(mean(hi$per100k_yr), 2), "| <25%:", nrow(lo), round(mean(lo$per100k_yr), 2), "\n")
saveRDS(list(reg = reg, trk_y = trk_y, share = share, sexs = sexs, age = age, ct = ct, rho = rho), "Cache/cancer_knbs_comparison.rds")

# ---- workbook ------------------------------------------------------------------------------------------------
T1 <- reg %>% transmute(Year, `KNBS facility cancer deaths` = Facility_Both, `KNBS community cancer deaths` = Community_Both, `Registered cancer deaths` = Registered_cancer_Both,
  `Male registered` = Registered_cancer_Male, `Female registered` = Registered_cancer_Female, `Death registration completeness (%)` = Comp_Total,
  `Completeness-adjusted cancer deaths` = Completeness_adj_Both, `Completeness-adjusted male` = Completeness_adj_Male, `Completeness-adjusted female` = Completeness_adj_Female,
  `Cancer share of cause-coded registered deaths (%)` = Cancer_share_of_cause_coded_deaths, `Cancer share of expected deaths implied by GLOBOCAN (%)` = Cancer_share_of_expected_deaths_GLOBOCAN)
T2 <- tibble(`Source / adjustment` = c("KNBS registered cancer deaths, 2024 (facility + community)", "KNBS registered, scaled by 44.8% completeness (upper bound)", "GLOBOCAN 2024 deaths", "Tracker all-cancer deaths, method-adjusted, 2024 (hospital)", "KNBS facility cancer deaths, 2024"),
  `Cancer deaths` = c(19014, 42442, 22888, trk_y$Tracker_adj_deaths[trk_y$Year == 2024], 8954),
  `Share of GLOBOCAN` = round(c(19014, 42442, 22888, trk_y$Tracker_adj_deaths[trk_y$Year == 2024], 8954) / 22888, 2))
T3 <- ct %>% transmute(Code = code, County = county, `Registered deaths 2024` = registered, `Expected deaths 2024` = expected, `Completeness (%)` = completeness, `Tracker cancer deaths 2023-25` = tracker_cancer_deaths_3yr, `Tracker cancer deaths per 100,000 a year` = per100k_yr) %>% arrange(desc(`Completeness (%)`))
notes <- data.frame(Note = c("Source: Kenya National Bureau of Statistics, Kenya Vital Statistics Report 2024 (Tables 3.7-3.9, 6.1-6.3, 6.29). Registered deaths are those registered within 6 months, by year of registration; causes for community deaths are lay-reported.",
  "Reporting rate = death registration completeness = registered / expected deaths (expected = age-specific mortality rates x projected population): 44.8% nationally in 2024 (45.0% male, 44.5% female); 6.8% (Mandera) to 91.5% (Uasin Gishu) by county.",
  "KNBS reports cancer overall, not by site, so the five cancers are compared through all-cancer totals, sex, age and shares.",
  "Scaling registered cancer deaths by completeness (42,442) overshoots GLOBOCAN (22,888): cancer is 9.2% of registered cause-coded deaths but about 5.0% of expected deaths in GLOBOCAN, so registration is selective for cancer deaths (certified, known diagnosis). Use registered (19,014) and completeness-adjusted (42,442) as the bracket.",
  "Counter-check of the tracker: the method-adjusted tracker (facility, level 4-6, catchment, bed-capacity weights) should reproduce KNBS facility cancer deaths if the weights correct for non-reporting facilities.",
  "Tracker all-cancer = ICD-11 2A-2D (malignant). Tracker years 2022-2025; 2022 is the ICD-11 roll-out year."))
wb <- loadWorkbook("Cancer_case_estimates.xlsx"); hs <- createStyle(textDecoration = "bold", fgFill = "#D9E2F3", wrapText = TRUE)
if ("KNBS_comparison" %in% names(wb)) removeWorksheet(wb, "KNBS_comparison")
addWorksheet(wb, "KNBS_comparison")
writeData(wb, "KNBS_comparison", "KNBS Vital Statistics Report 2024: registered cancer deaths and completeness", startRow = 1); writeData(wb, "KNBS_comparison", T1, startRow = 2, headerStyle = hs)
writeData(wb, "KNBS_comparison", "Cancer deaths 2024: KNBS, GLOBOCAN and tracker", startRow = 6); writeData(wb, "KNBS_comparison", T2, startRow = 7, headerStyle = hs)
writeData(wb, "KNBS_comparison", "Counter-check: tracker (method-adjusted) vs KNBS facility cancer deaths", startRow = 15); writeData(wb, "KNBS_comparison", trk_y, startRow = 16, headerStyle = hs)
writeData(wb, "KNBS_comparison", "Five cancers' share of all-cancer deaths in the tracker (GLOBOCAN: 42.6%)", startRow = 23); writeData(wb, "KNBS_comparison", share %>% dplyr::select(Year, Tracker_adj_deaths, five, Five_cancer_share_of_all_cancer_deaths_tracker), startRow = 24, headerStyle = hs)
writeData(wb, "KNBS_comparison", "Tracker all-cancer deaths by sex and age, 2023-25 (unadjusted)", startRow = 30); writeData(wb, "KNBS_comparison", sexs, startRow = 31, headerStyle = hs); writeData(wb, "KNBS_comparison", age, startRow = 31, startCol = 6, headerStyle = hs)
writeData(wb, "KNBS_comparison", paste0("County death registration completeness (KNBS 2024) vs tracker cancer deaths per 100,000; Spearman rho = ", round(rho, 2)), startRow = 38)
writeData(wb, "KNBS_comparison", T3, startRow = 39, headerStyle = hs); writeData(wb, "KNBS_comparison", notes, startRow = 39 + nrow(T3) + 3, headerStyle = hs)
setColWidths(wb, "KNBS_comparison", 1:12, 20)
saveWorkbook(wb, "Cancer_case_estimates.xlsx", overwrite = TRUE)
