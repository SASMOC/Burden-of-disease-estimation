# Cancer treatments tied to case estimates: national series (data-cancer-treatments.xls), county and
# facility series (data-facility-county-cancer.xls), stage at diagnosis, referrals and access.
suppressMessages({library(readxl); library(dplyr); library(tidyr); library(openxlsx); library(stringr)})
dl <- path.expand("~/Downloads/")
# ---------------- national ----------------
x <- read_excel(paste0(dl, "data-cancer-treatments.xls")); nm <- names(x)
g <- function(p) rowSums(x[, grepl(p, nm), drop = FALSE], na.rm = TRUE)
nat <- data.frame(Year = as.integer(x$periodname), `MOH 746 reporting rate (%)` = x[[3]], check.names = FALSE,
  `Chemotherapy (age-sex fields)` = g("^Number of clients who had chemotherapy"), `Chemotherapy (total-by-sex fields)` = g("^Total number of patients who had chemotherapy"),
  `Radiotherapy (age-sex fields)` = g("^Number of clients who received radiotherapy"), `Radiotherapy (total-by-sex fields)` = g("^Total number of patients who  received radiotherapy"),
  `Chemotherapy referred in` = g("referred for Chemotherapy  Referred in"), `Chemotherapy referred out` = g("referred for Chemotherapy  Referred out"),
  `Radiotherapy referred in` = g("referred for Radiotherapy  Referred in"), `Radiotherapy referred out` = g("referred for Radiotherapy  Referred out"),
  `Other cancer treatment` = g("other cancer treatment"),
  LEEP = g("^Number of clients treated using LEEP$"), Cryotherapy = g("^Number of clients treated using Cryotherapy$"), Thermocoagulation = g("^Number of clients treated using Thermocoagulation$"))
nat <- nat %>% mutate(`Chemotherapy used` = ifelse(Year >= 2024, `Chemotherapy (total-by-sex fields)`, `Chemotherapy (age-sex fields)`),
                      `Radiotherapy used` = ifelse(Year >= 2024, `Radiotherapy (total-by-sex fields)`, `Radiotherapy (age-sex fields)`))
nat <- nat %>% left_join(tibble(Year = 2017:2023), "Year")
stage <- data.frame(Year = as.integer(x$periodname), `Stage 1` = g("Stage 1"), `Stage 2` = g("Stage 2"), `Stage 3` = g("Stage 3"), `Stage 4` = g("Stage 4"), Unstaged = g("without a cancer staging"), check.names = FALSE) %>%
  filter(Year >= 2024) %>% mutate(Staged = `Stage 1` + `Stage 2` + `Stage 3` + `Stage 4`, `Stage 3-4 share of staged (%)` = round(100 * (`Stage 3` + `Stage 4`) / Staged, 1),
                                  `Stage 1-2 share of staged (%)` = round(100 * (`Stage 1` + `Stage 2`) / Staged, 1), `Unstaged share of all (%)` = round(100 * Unstaged / (Staged + Unstaged), 1))
# chemo / radiotherapy age-sex profile (age-sex fields, 2021-2023)
as_ <- function(p) { cols <- nm[grepl(p, nm)]; tibble(col = cols, n = colSums(x[x$periodname %in% 2021:2023, cols], na.rm = TRUE)) %>%
  mutate(age = str_match(col, "(< ?10|10- ?19|20- ?29|30- ?39|40- ?49|50- ?59|60- ?69|70\\+) Yrs")[, 2], sex = ifelse(grepl("Female", col), "Female", "Male")) }
agesex <- bind_rows(as_("^Number of clients who had chemotherapy") %>% mutate(tx = "Chemotherapy"), as_("^Number of clients who received radiotherapy") %>% mutate(tx = "Radiotherapy")) %>%
  group_by(tx, age, sex) %>% summarise(patients_2021_2023 = sum(n), .groups = "drop")
# ---------------- county / facility ----------------
f <- read_excel(paste0(dl, "data-facility-county-cancer.xls")) %>% mutate(Period = as.integer(Period), is_county = grepl(" County$", `Organisation unit`))
rx_ca <- "^Number of clients who had chemotherapy\\s?\\.\\s?(<|\\d).*Yrs"; rx_ct <- "^Total number of patients who had chemotherapy\\s?\\.(Female|Male)$"
rx_ra <- "^Number of clients who received radiotherapy\\s?\\.\\s?(<|\\d).*Yrs"; rx_rt <- "^Total number of patients who  received radiotherapy \\.(Female|Male)$"
tag <- function(d) case_when(grepl(rx_ca, d) ~ "chemo_agesex", grepl(rx_ct, d) ~ "chemo_total", grepl(rx_ra, d) ~ "rt_agesex", grepl(rx_rt, d) ~ "rt_total", TRUE ~ NA_character_)
ff <- f %>% mutate(tag = tag(Data)) %>% filter(!is.na(tag))
unit_year <- ff %>% group_by(ou = `Organisation unit`, is_county, Period, tag) %>% summarise(v = sum(Value, na.rm = TRUE), .groups = "drop") %>%
  pivot_wider(names_from = tag, values_from = v, values_fill = 0) %>%
  mutate(chemo = ifelse(Period >= 2024, chemo_total, chemo_agesex), radio = ifelse(Period >= 2024, rt_total, rt_agesex))
cty <- unit_year %>% filter(is_county) %>% mutate(County = sub(" County$", "", ou))
pop <- read.csv("Population per county,sex,age group.csv") %>% filter(year == 2025) %>% group_by(County = county) %>% summarise(pop = sum(population), .groups = "drop") %>%
  mutate(County = gsub("-\n", "-", County), key = gsub("[^a-z]", "", tolower(County)), key = ifelse(key == "nairobicity", "nairobi", key))
cty <- cty %>% mutate(key = gsub("[^a-z]", "", tolower(County))) %>% left_join(pop %>% dplyr::select(key, pop), "key")
county_tab <- function(y) cty %>% filter(Period == y) %>% transmute(County, Chemotherapy = chemo, Radiotherapy = radio, `Chemo per 100,000` = round(1e5 * chemo / pop, 1),
  `Share of chemotherapy (%)` = round(100 * chemo / sum(chemo), 1), `Share of radiotherapy (%)` = round(100 * radio / sum(radio), 1)) %>% arrange(desc(Chemotherapy))
c25 <- county_tab(2025); c24 <- county_tab(2024)
cty_wide <- cty %>% filter(Period %in% 2023:2026) %>% dplyr::select(County, Period, chemo, radio) %>% pivot_wider(names_from = Period, values_from = c(chemo, radio), values_fill = 0)
fac <- unit_year %>% filter(!is_county, Period >= 2021) %>% group_by(Period) %>%
  summarise(`Facilities reporting chemotherapy` = sum(chemo > 0), `Facilities reporting radiotherapy` = sum(radio > 0),
            `Top 5 facilities' share of chemotherapy (%)` = round(100 * sum(sort(chemo, TRUE)[1:5]) / sum(chemo), 1), .groups = "drop")
topfac25 <- unit_year %>% filter(!is_county, Period == 2025) %>% arrange(desc(chemo)) %>% transmute(Facility = ou, Chemotherapy = chemo, Radiotherapy = radio) %>% head(15)
topfac_rt <- unit_year %>% filter(!is_county, Period %in% 2023:2025) %>% group_by(Facility = ou) %>% summarise(`Radiotherapy 2023-2025` = sum(radio), .groups = "drop") %>% arrange(desc(`Radiotherapy 2023-2025`)) %>% head(10)
zero <- cty %>% filter(Period == 2025) %>% summarise(counties_with_chemo = sum(chemo > 0), counties_with_radio = sum(radio > 0), n = n())
options(width = 200)
print(nat %>% dplyr::select(Year, `MOH 746 reporting rate (%)`, `Chemotherapy used`, `Radiotherapy used`, `Chemotherapy referred out`, `Radiotherapy referred out`))
print(stage); print(fac); print(zero); print(head(c25, 8)); print(topfac25 %>% head(6)); print(topfac_rt %>% head(5))
print(agesex %>% group_by(tx) %>% mutate(share = round(100 * patients_2021_2023 / sum(patients_2021_2023), 1)) %>% arrange(tx, age, sex), n = 40)
wb <- loadWorkbook("Cancer_case_estimates.xlsx"); hs <- createStyle(textDecoration = "bold", fgFill = "#D9E2F3", wrapText = TRUE)
for (n in c("Treatment_national", "Stage_at_diagnosis", "Treatment_county", "Treatment_facilities")) if (n %in% names(wb)) removeWorksheet(wb, n)
nt <- data.frame(Note = c("Sources: data-cancer-treatments.xls (national) and data-facility-county-cancer.xls (county and facility), KHIS/DHIS2.",
  "Chemotherapy/radiotherapy: age-sex fields to 2023, total-by-sex fields from 2024 (not comparable across the change; 2024 reports both). 'Used' = age-sex to 2023, total from 2024.",
  "MOH 746 reporting rate is 100% for 2021-2024 but 26.8% in 2025 and 15.7% in 2026: later-year treatment counts may be incomplete.",
  "Patients counted per reporting period, all cancers; no site split. 2026 is a partial year."))
addWorksheet(wb, "Treatment_national"); writeData(wb, "Treatment_national", nat, headerStyle = hs)
writeData(wb, "Treatment_national", "Chemotherapy and radiotherapy by age and sex, 2021-2023 (age-sex fields)", startRow = nrow(nat) + 4)
writeData(wb, "Treatment_national", agesex, startRow = nrow(nat) + 5, headerStyle = hs)
writeData(wb, "Treatment_national", nt, startRow = nrow(nat) + 5 + nrow(agesex) + 3, headerStyle = hs); setColWidths(wb, "Treatment_national", 1:18, 16)
addWorksheet(wb, "Stage_at_diagnosis"); writeData(wb, "Stage_at_diagnosis", stage, headerStyle = hs); setColWidths(wb, "Stage_at_diagnosis", 1:11, 18)
addWorksheet(wb, "Treatment_county"); writeData(wb, "Treatment_county", "Chemotherapy and radiotherapy patients by county, 2025", startRow = 1); writeData(wb, "Treatment_county", c25, startRow = 2, headerStyle = hs)
writeData(wb, "Treatment_county", "By county 2023-2026", startRow = 1, startCol = 9); writeData(wb, "Treatment_county", cty_wide, startRow = 2, startCol = 9, headerStyle = hs); setColWidths(wb, "Treatment_county", 1:18, 16)
addWorksheet(wb, "Treatment_facilities"); writeData(wb, "Treatment_facilities", fac, headerStyle = hs)
writeData(wb, "Treatment_facilities", "Top 15 facilities by chemotherapy, 2025", startRow = nrow(fac) + 4); writeData(wb, "Treatment_facilities", topfac25, startRow = nrow(fac) + 5, headerStyle = hs)
writeData(wb, "Treatment_facilities", "Top 10 facilities by radiotherapy, 2023-2025", startRow = nrow(fac) + 23); writeData(wb, "Treatment_facilities", topfac_rt, startRow = nrow(fac) + 24, headerStyle = hs); setColWidths(wb, "Treatment_facilities", 1:5, 34)
saveWorkbook(wb, "Cancer_case_estimates.xlsx", overwrite = TRUE)
saveRDS(list(nat = nat, stage = stage, fac = fac, c25 = c25, zero = zero, topfac25 = topfac25, topfac_rt = topfac_rt, agesex = agesex), "Cache/cancer_treatment_analysis.rds")
