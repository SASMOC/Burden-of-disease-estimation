# Final workbook: estimated cases per cancer, anchored on GLOBOCAN 2024 (held flat each year)
# and triangulated against tracker (df_dfs) and DHIS2/KHIS new/revisit data.
# Run Cancer_triangulation_cases.R and Cancer_cases_by_year.R first.
suppressMessages({library(dplyr); library(tidyr); library(openxlsx)})

tri <- "Cancer_triangulated_cases.xlsx"
nat <- read.xlsx(tri, "National_triangulation")
cty <- read.xlsx(tri, "By_county"); sex <- read.xlsx(tri, "By_sex"); age <- read.xlsx(tri, "By_age")
yr  <- read.xlsx("Cancer_cases_by_year.xlsx", "By_year_cancer")

# prettify county labels from the population file
pl <- read.csv("Population per county,sex,age group.csv") %>% distinct(county) %>%
  mutate(county = gsub("-\n", "-", county), key = gsub("[^a-z]", "", tolower(county)),
         key = ifelse(key == "nairobicity", "nairobi", key))
cty$county <- pl$county[match(cty$county, pl$key)]
cty <- cty %>% rename(population_2025 = pop2025, estimated_cases = cases,
                      cases_lower = cases_lower, cases_upper = cases_upper,
                      cases_per_100k = per100k)

prev5 <- c(Breast = 13271, Cervical = 11794, Prostate = 6198, Colorectal = 5232, Liver = 951)
summary <- nat %>% transmute(
  Cancer = cancer,
  `Estimated new cases per year (GLOBOCAN 2024, central)` = central,
  `Plausible lower bound (best reported source)` = lower,
  `Estimated deaths per year (GLOBOCAN 2024)` = globocan_deaths,
  `5-year prevalent cases (GLOBOCAN 2024)` = prev5[cancer],
  `KHIS new cases 2025` = khis_new_2025, `KHIS revisit cases 2025` = khis_revisit_2025,
  `Revisits per new case` = khis_revisits_per_new,
  `Tracker morbidity (avg/yr 2023-25)` = tracker_morb_annual,
  `Tracker deaths (avg/yr 2023-25)` = tracker_deaths_annual,
  `KHIS new as share of estimate` = khis_new_to_globocan,
  `Tracker as share of estimate` = tracker_to_globocan,
  `Tracker deaths as share of GLOBOCAN deaths` = tracker_death_to_globocan,
  Assessment = flag)
summary <- bind_rows(summary, summary %>% summarise(Cancer = "Total (five cancers)",
  across(where(is.numeric) & !matches("share|Revisits per"), sum)))

by_year <- yr %>% mutate(estimated_new_cases = c(Breast = 5822, Cervical = 4294, Colorectal = 2525,
                                                  Liver = 658, Prostate = 3601)[cancer]) %>%
  mutate(khis_new_as_share_of_estimate = round(khis_new / estimated_new_cases, 2)) %>%
  select(cancer, year, estimated_new_cases, khis_new, khis_revisit, tracker_morbidity,
         tracker_mortality, khis_new_as_share_of_estimate)

notes <- data.frame(Item = c("Estimate", "Annual basis", "Lower bound", "Sex split", "Age profile",
  "County split", "Revisits", "Limits", "Sources"),
  Description = c(
  "Central estimate of annual new cases = GLOBOCAN 2024 Kenya (35,867 all-cancer new cases, 22,888 deaths; five cancers = 16,900 cases, 9,762 deaths).",
  "GLOBOCAN is published for one year; it is held flat for 2022-2026 so it can be compared with annual reported data.",
  "Higher of DHIS2/KHIS new cases (2025) and tracker morbidity (2023-25 average). Reported data are under-reporting (21-40% of GLOBOCAN).",
  "DHIS2/KHIS new cases by sex, 2025 (national).",
  "Tracker (df_dfs) morbidity records, age profile within sex, 2023-2025.",
  "Mean of tracker county share and older KHIS aggregate county share (new + revisit combined); facility location, not residence. Independent of age/sex.",
  "Revisits are repeat visits, not patients; they are shown for context and not used to estimate cases.",
  "Tracker is hospital-only; KHIS new-case elements began 2024 so growth reflects reporting roll-out; 2026 is a partial year; tracker sex-coding errors removed by using KHIS sex split.",
  "GLOBOCAN 2024 Kenya fact sheet (IARC); KHIS/DHIS2 aggregate (data-khis-aggregate-ca.xls, Cancer_types reported_KHIS_aggregate.xls); KHIS Tracker line-list (Cache/bod_store.rds); Population per county, sex, age group.csv. IHME/GBD not included (no cancer causes in GBD.rds)."))

wb <- createWorkbook(); hs <- createStyle(textDecoration = "bold", fgFill = "#D9E2F3", wrapText = TRUE)
add <- function(name, df) { addWorksheet(wb, name); writeData(wb, name, df, headerStyle = hs)
  setColWidths(wb, name, seq_len(ncol(df)), "auto"); freezePane(wb, name, firstRow = TRUE) }
add("Summary", summary); add("By_year", by_year)
add("By_sex", sex %>% rename(estimated_cases = cases)); add("By_age", age %>% rename(estimated_cases = cases))
add("By_county", cty); add("Notes", notes)
setColWidths(wb, "Notes", 2, 120); setColWidths(wb, "Summary", 14, 70)
saveWorkbook(wb, "Cancer_case_estimates.xlsx", overwrite = TRUE)
print(as.data.frame(summary[, 1:6])); print(head(cty, 4))
