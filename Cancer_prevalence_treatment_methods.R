# Prevalent cases, treatment trends and a death-adjusted comparison across all tracker methods,
# benchmarked to GLOBOCAN 2024, IHME GBD 2023 and DHIS2/KHIS. Run after Cancer_tracker_methods_by_year.R.
suppressMessages({library(dplyr); library(tidyr); library(openxlsx); library(ggplot2)})
colors_cema <- c("#27aae1", "#fe7501", "#084887", "#efca08", "#497048", "#006d77")

o <- readRDS("Cache/cancer_tracker_methods_by_year.rds")
meth <- c("Unadjusted", "M1_Facility", "M1b_Level4_6", "M2_Catchment", "M3_BedCapacity", "M5_MOH718")
yrs <- 2023:2025                                   # 2022 = ICD-11 roll-out year, 2026 partial
glob <- tribble(~cancer, ~g_inc, ~g_death, ~g_prev5, ~gbd_prev, ~khis_new,
  "Breast", 5822, 2882, 13271, 72437, 2234, "Cervical", 4294, 2606, 11794, 57204, 1700,
  "Prostate", 3601, 2199, 6198, 11810, 1238, "Colorectal", 2525, 1481, 5232, 9569, 522, "Liver", 658, 594, 951, 1713, 187) %>%
  mutate(MIR_glob = g_death / g_inc, duration_glob = g_prev5 / g_inc)

# ---- A. Method comparison with death adjustment ----------------------------------------------
a <- o %>% filter(Year %in% yrs, method %in% meth) %>% group_by(cancer, method) %>%
  summarise(cases = mean(cases), deaths = mean(deaths), net_survivors_yr = mean(cases - deaths),
            cum_net_survivors_2023_25 = sum(cases - deaths), .groups = "drop") %>%
  left_join(glob, "cancer") %>%
  mutate(MIR_method = deaths / cases,
         cases_implied_by_deaths = deaths / MIR_glob,                 # incidence implied by the method's deaths at GLOBOCAN MIR
         prevalent_via_duration = cases * duration_glob,               # method incidence x GLOBOCAN prevalence/incidence
         prevalent_via_net = cum_net_survivors_2023_25,                # survivors accumulated 2023-25 (lower bound)
         cases_share_of_globocan = cases / g_inc, prevalent_share_of_globocan5 = prevalent_via_duration / g_prev5,
         prevalent_share_of_gbd = prevalent_via_duration / gbd_prev) %>%
  mutate(across(where(is.numeric) & !matches("share|MIR|duration"), round), across(matches("share|MIR|duration"), ~ round(.x, 2))) %>%
  mutate(method = factor(method, meth)) %>% arrange(cancer, method)
a_out <- a %>% transmute(Cancer = cancer, Method = method, `Cases a year` = cases, `Deaths a year` = deaths,
  `Deaths per case (method)` = MIR_method, `Deaths per case (GLOBOCAN)` = round(MIR_glob, 2),
  `Cases implied by deaths at GLOBOCAN ratio` = cases_implied_by_deaths,
  `Net survivors a year (cases - deaths)` = net_survivors_yr, `Net survivors accumulated 2023-25` = prevalent_via_net,
  `Prevalent cases (cases x GLOBOCAN duration)` = prevalent_via_duration,
  `Share of GLOBOCAN cases` = cases_share_of_globocan, `Share of GLOBOCAN 5-yr prevalence` = prevalent_share_of_globocan5,
  `Share of GBD prevalence` = prevalent_share_of_gbd)
bench <- glob %>% transmute(Cancer = cancer, `GLOBOCAN new cases` = g_inc, `GLOBOCAN deaths` = g_death, `GLOBOCAN deaths per case` = round(MIR_glob, 2),
  `GLOBOCAN 5-yr prevalence` = g_prev5, `GLOBOCAN prevalence per annual case (years)` = round(duration_glob, 1),
  `IHME GBD 2023 prevalence` = gbd_prev, `KHIS new cases 2025` = khis_new)

# summary: adjusted median across M1, M1b, M2, M3
adjm <- c("M1_Facility", "M1b_Level4_6", "M2_Catchment", "M3_BedCapacity")
# adjusted = each year's median across M1, M1b, M2, M3, then averaged over 2023-25 (same basis as Tracker_avg_2023_2025)
adjy <- o %>% filter(Year %in% yrs, method %in% adjm) %>% group_by(cancer, Year) %>% summarise(cases = median(cases), deaths = median(deaths), .groups = "drop") %>%
  group_by(cancer) %>% summarise(cases = round(mean(cases)), deaths = round(mean(deaths)), .groups = "drop")
sm <- adjy %>% left_join(glob, "cancer") %>% mutate(implied = round(deaths / MIR_glob), net = cases - deaths, prev = round(cases * duration_glob)) %>%
  transmute(Cancer = cancer, `Adjusted cases (median M1,M1b,M2,M3)` = cases, `Adjusted deaths` = deaths,
    `Cases implied by deaths` = implied, `Net survivors a year` = net, `Prevalent cases, tracker-based` = prev,
    `GLOBOCAN 5-yr prevalence` = g_prev5, `IHME GBD prevalence` = gbd_prev, `GLOBOCAN new cases` = g_inc)
sm <- bind_rows(sm, sm %>% summarise(Cancer = "Five cancers", across(-Cancer, sum)))
print(as.data.frame(sm)); print(as.data.frame(a_out %>% filter(Method %in% c("Unadjusted", "M1_Facility", "M5_MOH718")) %>% dplyr::select(1:8)))

# ---- B. Treatments over years (user-supplied KHIS treatment series) ---------------------------
tr <- read.xlsx("Outputs/cancer_treatment_totals_by_year.xlsx", "Totals by year")
tr$Year <- as.integer(sub(" .*", "", tr$Year))
tt <- tr %>% mutate(`Precancer treatments (LEEP + cryo + thermo)` = rowSums(across(c(LEEP, Cryotherapy, Thermocoagulation)), na.rm = TRUE),
    `Chemotherapy per 100 GLOBOCAN new cases (all cancers)` = round(100 * Chemotherapy / 35867, 1),
    `Radiotherapy per 100 GLOBOCAN new cases (all cancers)` = round(100 * Radiotherapy / 35867, 1),
    `Radiotherapy shortfall vs 50% of new cases` = pmax(0, round(0.5 * 35867 - Radiotherapy)),
    `Series note` = case_when(Year >= 2024 ~ "Chemo/radiotherapy now from total-by-sex fields; not comparable with earlier years",
                              Year == 2026 ~ "partial year", TRUE ~ "age-disaggregated fields"))
cerv <- o %>% filter(cancer == "Cervical", method %in% adjm) %>% group_by(Year) %>% summarise(cervical_cases_adj = median(cases), .groups = "drop")
tt <- tt %>% left_join(cerv, "Year") %>% mutate(`Precancer treatments per adjusted cervical case` = round(`Precancer treatments (LEEP + cryo + thermo)` / cervical_cases_adj, 1)) %>% dplyr::select(-cervical_cases_adj)
tt$`Series note`[tt$Year == 2026] <- "partial year; chemo/radiotherapy total-by-sex fields"
print(as.data.frame(tt %>% dplyr::select(1:6, 8, 9)))
cw <- read.xlsx("Outputs/cancer_treatments_county_facility.xlsx", "County_wide")
chemo25 <- cw %>% transmute(County = sub(" County$", "", ou), `Chemotherapy 2025` = Chemotherapy_2025, `Chemotherapy 2023` = Chemotherapy_2023) %>%
  arrange(desc(`Chemotherapy 2025`)) %>% mutate(`Share of 2025 (%)` = round(100 * `Chemotherapy 2025` / sum(`Chemotherapy 2025`), 1))

# ---- plots (CEMA palette) ----------------------------------------------------------------------
p1 <- tt %>% filter(Year >= 2020) %>% dplyr::select(Year, Chemotherapy, Radiotherapy) %>% pivot_longer(-Year) %>%
  ggplot(aes(Year, value, colour = name)) + geom_line(linewidth = 1.2) + geom_point(size = 2.5) +
  geom_vline(xintercept = 2023.5, linetype = "dashed", colour = "grey40") +
  annotate("text", x = 2023.55, y = 31000, label = "2024: reporting fields change", hjust = 0, size = 3.5, colour = "grey30") +
  scale_colour_manual(values = colors_cema[c(1, 2)], name = NULL) + scale_x_continuous(breaks = 2020:2026) +
  scale_y_continuous(labels = scales::comma) + labs(title = "Chemotherapy and radiotherapy patients reported to KHIS", subtitle = "2026 is a partial year", x = NULL, y = "Patients") +
  theme_minimal(base_size = 13) + theme(legend.position = "top")
ggsave("Outputs/cancer_treatments_over_years.png", p1, width = 9, height = 5, dpi = 200, bg = "white")
pd <- a %>% mutate(method = factor(method, meth)) %>% dplyr::select(cancer, method, cases)
p2 <- ggplot(pd, aes(method, cases, fill = method)) + geom_col(width = 0.7) + facet_wrap(~cancer, scales = "free_y", nrow = 1) +
  geom_hline(data = glob %>% transmute(cancer, g = g_inc), aes(yintercept = g), colour = "#084887", linewidth = 1, linetype = "dashed") +
  scale_fill_manual(values = rep(colors_cema, 2)[1:6], guide = "none") + scale_y_continuous(labels = scales::comma) +
  labs(title = "Tracker cases by method vs GLOBOCAN (dashed), 2023–2025 average", x = NULL, y = "Cases a year") +
  theme_minimal(base_size = 11) + theme(axis.text.x = element_text(angle = 60, hjust = 1))
ggsave("Outputs/cancer_cases_by_method.png", p2, width = 12, height = 5, dpi = 200, bg = "white")

# ---- workbook ------------------------------------------------------------------------------------
notes <- data.frame(Note = c(
  "Tracker cases and deaths: 2023-2025 average (2022 = ICD-11 roll-out year, excluded; 2026 partial). Methods as in R/10_auto_update_bod.R.",
  "Deaths adjustment 1 - cases implied by deaths: method deaths / GLOBOCAN deaths-per-case. Hospital deaths are only a fraction of community cancer deaths, so this is a lower view except for liver where the two agree.",
  "Deaths adjustment 2 - net survivors: cases minus deaths, i.e. people added to the living-with-cancer pool each year; accumulated over 2023-25 it is a lower bound for prevalent cases.",
  "Prevalent cases: method cases x GLOBOCAN prevalence-per-annual-case (years). GLOBOCAN counts 5-year prevalence; IHME GBD counts a longer post-diagnosis window, so GBD is higher.",
  "Treatments: KHIS national extract (data-cancer-treatments.xls) via Outputs/cancer_treatment_totals_by_year.xlsx. Chemotherapy and radiotherapy are all cancers, patients not courses; fields change in 2024 so 2024+ is not comparable with earlier years. LEEP/cryotherapy = MOH 711 + MOH 746 combined.",
  "Radiotherapy need benchmark: 50% of new cases (IAEA/Lancet Oncology Commission 50-60% range, as used in Oncology_Radiotherapy_SickleCell_Target_Population.R)."))
wb <- loadWorkbook("Cancer_case_estimates.xlsx"); hs <- createStyle(textDecoration = "bold", fgFill = "#D9E2F3", wrapText = TRUE)
for (n in c("Prevalence_deaths_summary", "Methods_deaths_adjusted", "Treatment_trends")) if (n %in% names(wb)) removeWorksheet(wb, n)
addWorksheet(wb, "Prevalence_deaths_summary"); writeData(wb, "Prevalence_deaths_summary", "Cases, deaths and prevalent cases after death adjustment (tracker, 2023-2025 average)", startRow = 1)
writeData(wb, "Prevalence_deaths_summary", sm, startRow = 2, headerStyle = hs); writeData(wb, "Prevalence_deaths_summary", "Benchmarks", startRow = 11)
writeData(wb, "Prevalence_deaths_summary", bench, startRow = 12, headerStyle = hs); writeData(wb, "Prevalence_deaths_summary", notes, startRow = 20, headerStyle = hs)
setColWidths(wb, "Prevalence_deaths_summary", 1:9, 20)
addWorksheet(wb, "Methods_deaths_adjusted"); writeData(wb, "Methods_deaths_adjusted", a_out, headerStyle = hs); setColWidths(wb, "Methods_deaths_adjusted", 1:13, 17)
addWorksheet(wb, "Treatment_trends"); writeData(wb, "Treatment_trends", tt, headerStyle = hs)
writeData(wb, "Treatment_trends", "Chemotherapy by county (KHIS)", startRow = nrow(tt) + 4); writeData(wb, "Treatment_trends", chemo25, startRow = nrow(tt) + 5, headerStyle = hs)
setColWidths(wb, "Treatment_trends", 1:14, 18)
saveWorkbook(wb, "Cancer_case_estimates.xlsx", overwrite = TRUE)
